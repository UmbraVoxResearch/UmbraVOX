{-# LANGUAGE CPP #-}
-- SPDX-License-Identifier: Apache-2.0
-- | @umbravox bootstrap keygen|sign@: make a signer key and sign a bootstrap
-- manifest from a plain text description.  Headless: no identity store, no
-- network.  The signer key is its own file (mode 0600, never overwritten)
-- and is used for nothing else.
module UmbraVox.Runtime.BootstrapSign
    ( bootstrapUsage
    , createSignerKey
    , loadSignerKey
    , parseDescription
    , signDescription
    , runBootstrapCommand
    ) where

import Control.Exception (IOException, try)
import Control.Monad (foldM)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as C8
import Data.Char (isDigit, isSpace)
import Data.List (dropWhileEnd)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word64)
import System.IO (hClose, hPutStr, hPutStrLn, stderr)
#ifndef mingw32_HOST_OS
import Data.Bits ((.&.))
import System.Posix.Files (fileMode, getFileStatus)
import System.Posix.IO (OpenFileFlags(..), OpenMode(..), defaultFileFlags, fdToHandle, openFd)
#else
import System.Directory (doesFileExist)
#endif

import qualified UmbraVox.Crypto.Generated.FFI.Ed25519Extended as Ed25519FFI
import UmbraVox.Crypto.Random (initCSPRNG, randomBytes)
import UmbraVox.Identity.Bootstrap
import UmbraVox.Identity.Card (encodeContactCard, parseContactCardURI)
import UmbraVox.Identity.Pin (toHex)
import UmbraVox.Network.DHT.Service (decodeHex)
import UmbraVox.Network.LiveRelay.Protocol (RelayEntry(..), parseRelayEntry)

bootstrapUsage :: String
bootstrapUsage = unlines
    [ "usage: umbravox bootstrap keygen --key-file PATH"
    , "       umbravox bootstrap sign --key-file PATH --list PATH"
    , "  keygen  make a signer key (mode 0600; an existing file is never overwritten)."
    , "          Keep it offline: whoever holds it can sign lists your users accept."
    , "  sign    print the umbravox://bootstrap link of the list described in --list:"
    , "            sequence = 1            (higher for every new list)"
    , "            lifetime_days = 90      (1 to 400)"
    , "            label = NAME            (optional, 64 characters)"
    , "            peer = HOST:PORT#KEY OPERATOR    (up to 16; [..]:PORT for IPv6)"
    , "            relay = HOST:PORT#KEY OPERATOR   (up to 8)"
    , "            card = umbravox://card#...       (optional public project card)"
    , "          Lines starting with # are comments."
    ]

-- | Make a signer key; 'Right' is its public key.  Fails if the file exists.
createSignerKey :: FilePath -> IO (Either String ByteString)
createSignerKey path = do
    initCSPRNG
    secret <- randomBytes 32
    r <- try (writeSecret (toHex secret ++ "\n"))
    case r of
        Left (e :: IOException) -> pure (Left ("bootstrap: cannot create key file: " ++ show e))
        Right () -> Right <$> Ed25519FFI.ed25519PublicKey secret
  where
#ifndef mingw32_HOST_OS
    writeSecret s = do
        fd <- openFd path WriteOnly defaultFileFlags { creat = Just 0o600, exclusive = True }
        h <- fdToHandle fd
        hPutStr h s
        hClose h
#else
    writeSecret s = do
        exists <- doesFileExist path
        if exists then ioError (userError "file exists") else writeFile path s
#endif

-- | The secret of a signer key file, refused unless only its owner reads it.
loadSignerKey :: FilePath -> IO (Either String ByteString)
loadSignerKey path = do
    r <- try $ do
        private <- ownerOnly
        raw <- BS.readFile path
        pure (private, raw)
    pure $ case r of
        Left (e :: IOException) -> Left ("bootstrap: cannot read key file: " ++ show e)
        Right (False, _) -> Left ("bootstrap: key file " ++ path ++ " must be mode 0600")
        Right (True, raw) -> case decodeHex (C8.unpack (C8.takeWhile (not . isSpace) raw)) of
            Just secret | BS.length secret == 32 -> Right secret
            _ -> Left ("bootstrap: key file " ++ path ++ " is malformed")
  where
#ifndef mingw32_HOST_OS
    ownerOnly = do
        st <- getFileStatus path
        pure (fileMode st .&. 0o077 == 0)
#else
    ownerOnly = pure True
#endif

-- | The list of a description, without signer and times; the second value is
-- its lifetime in seconds.
parseDescription :: String -> IO (Either String (Manifest, Word64))
parseDescription text = do
    r <- foldM step (Right (empty, Nothing, Nothing)) (zip [1 :: Int ..] (lines text))
    pure $ case r of
        Left e -> Left e
        Right (_, Nothing, _) -> Left "bootstrap: sequence is missing"
        Right (_, _, Nothing) -> Left "bootstrap: lifetime_days is missing"
        Right (m, Just n, Just days) -> Right (m { mfSequence = n }, days * 86400)
  where
    empty = Manifest BS.empty 0 0 0 "" [] [] Nothing
    step (Left e) _ = pure (Left e)
    step (Right acc) (n, raw) = case trim raw of
        "" -> pure (Right acc)
        '#' : _ -> pure (Right acc)
        line -> do
            let (k, rest) = break (== '=') line
                bad = Left ("bootstrap: line " ++ show n ++ " is not understood")
            r <- if null rest then pure Nothing else field acc (trim k) (trim (drop 1 rest))
            pure (maybe bad Right r)
    field (m, s, d) key v = case key of
        "sequence" | Nothing <- s -> pure ((\x -> (m, Just x, d)) <$> number v)
        "lifetime_days" | Nothing <- d -> pure $ do
            x <- number v
            if x >= 1 && x <= 400 then Just (m, s, Just x) else Nothing
        "label" -> pure (Just (m { mfLabel = v }, s, d))
        "peer" -> pure ((\e -> (m { mfPeers = mfPeers m ++ [e] }, s, d)) <$> entry v)
        "relay" -> pure ((\e -> (m { mfRelays = mfRelays m ++ [e] }, s, d)) <$> entry v)
        "card" | Nothing <- mfCard m -> do
            card <- parseContactCardURI v
            pure ((\b -> (m { mfCard = Just b }, s, d)) <$> (card >>= encodeContactCard))
        _ -> pure Nothing
    number v
        | not (null v) && length v <= 18 && all isDigit v = Just (read v :: Word64)
        | otherwise = Nothing
    entry v = do
        let (spec, operator) = break isSpace v
        RelayEntry host port key <- parseRelayEntry spec
        pure (Entry host (fromIntegral port) key (trim operator))
    trim = dropWhileEnd isSpace . dropWhile isSpace

-- | The link of the described list, issued at @now@.
signDescription :: ByteString -> Word64 -> String -> IO (Either String String)
signDescription secret now text = do
    described <- parseDescription text
    case described of
        Left e -> pure (Left e)
        Right (m, lifetime) -> do
            signed <- signManifest secret m { mfIssued = now, mfExpires = now + lifetime }
            pure $ maybe (Left refused) Right (signed >>= manifestLink)
  where
    refused = "bootstrap: the list is refused: it needs a peer or relay, addresses that are not loopback,"
        ++ " link-local or multicast, none twice, short printable names, at most 16 peers, 8 relays"
        ++ " and 3000 bytes"

-- | The subcommand's work; 'Right' is what goes to standard output, 'Left'
-- the exit status after the message went to standard error.
runBootstrapCommand :: [String] -> IO (Either Int String)
runBootstrapCommand args = case args of
    ["keygen", "--key-file", key] ->
        createSignerKey key >>= either failed (\public -> do
            ident <- signerId public
            pure (Right ("Signer key written to " ++ key ++ "\nSigner ID: " ++ toHex ident)))
    ["sign", "--key-file", key, "--list", list] ->
        loadSignerKey key >>= either failed (\secret -> do
            text <- try (readFile list >>= \t -> length t `seq` pure t)
            case text of
                Left (e :: IOException) -> failed ("bootstrap: cannot read the list: " ++ show e)
                Right t -> do
                    now <- floor <$> getPOSIXTime
                    signDescription secret now t >>= either failed (pure . Right))
    _ -> hPutStr stderr bootstrapUsage >> pure (Left 2)
  where
    failed e = hPutStrLn stderr e >> pure (Left 1)
