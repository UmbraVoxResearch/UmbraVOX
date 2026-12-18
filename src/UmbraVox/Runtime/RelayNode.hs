-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CPP #-}
-- | Public relay mode (T04 package 1, item 4; owner decision 2026-12-16,
-- doc/recovery/T04-RELAY-OPTIONS.md section 13, doc/recovery/LIVE-RELAY.md).
--
-- @umbravox relay --key-file PATH [--port N] [--host H]@ runs the same
-- program as a headless relay for anyone who configured its entry.  It
-- never unlocks or opens the identity store, loads no contacts and starts
-- no chat: a public relay takes connections from strangers, so a flaw in
-- the relay code must not reach a person's identity or conversations.  Its
-- only secret is its relay key, kept in its own file (mode 0600, created
-- exclusively; a file readable by others, malformed or of the wrong length
-- refuses the start, and an existing key is never overwritten).  It is
-- announced nowhere: users reach it by its printed entry.
module UmbraVox.Runtime.RelayNode
    ( RelayNodeConfig(..)
    , parseRelayArgs
    , relayNodeUsage
    , parseRelayArgsWith
    , loadOrCreateRelayKey
    , startRelayNode
    , runRelayNode
    ) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (forever)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.Char (isSpace)
import System.Directory (doesFileExist)
import System.IO (hClose, hPutStr)
#ifndef mingw32_HOST_OS
import Data.Bits ((.&.))
import System.Posix.Files (fileMode, getFileStatus)
import System.Posix.IO (OpenFileFlags(..), OpenMode(..), defaultFileFlags, fdToHandle, openFd)
#else
import System.Directory (emptyPermissions, setOwnerReadable, setOwnerWritable, setPermissions)
#endif

import UmbraVox.Crypto.Random (initCSPRNG)
import UmbraVox.Network.DHT.Service (decodeHex, encodeHex)
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), genNodeIdentity, mkNodeIdentity)
import UmbraVox.Network.LiveRelay.Protocol (RelayEntry(..), renderRelayEntry)
import UmbraVox.Network.LiveRelay.Server

data RelayNodeConfig = RelayNodeConfig
    { rnPort    :: !Int
    , rnKeyFile :: !FilePath
    , rnHost    :: !String     -- ^ host printed in the entry
    } deriving stock (Eq, Show)

relayNodeUsage :: String
relayNodeUsage = unlines
    [ "usage: umbravox relay [--config FILE | --data DIR] --key-file PATH [--port N] [--host HOST]"
    , "  Runs a public relay (headless; no identity store, contacts or chat)."
    , "  --key-file  the relay key (created 0600 if missing; never overwritten)"
    , "  --port      TCP port (default 7855)"
    , "  --host      host shown in the printed entry (default <host>)"
    , "  relay_key_file, relay_port and relay_host in the configuration file"
    , "  (umbravox config init --role relay) give the same, the switches win."
    ]

-- | Parse the arguments after @relay@; the key file is required.
parseRelayArgs :: [String] -> Either String RelayNodeConfig
parseRelayArgs = parseRelayArgsWith (7855, Nothing, "<host>")

-- | 'parseRelayArgs' over defaults (port, key file, host): the
-- configuration file's relay_port, relay_key_file and relay_host (S2).
parseRelayArgsWith :: (Int, Maybe FilePath, String) -> [String] -> Either String RelayNodeConfig
parseRelayArgsWith = go
  where
    go (port, mKey, host) [] = case mKey of
        Nothing -> Left "relay: --key-file is required"
        Just key -> Right (RelayNodeConfig port key host)
    go (_, k, h) ("--port" : v : rest) = case reads v of
        [(p, "")] | p >= 1 && p <= 65535 -> go (p, k, h) rest
        _ -> Left ("relay: bad port " ++ v)
    go (p, _, h) ("--key-file" : v : rest)
        | null v = Left "relay: empty key file path"
        | otherwise = go (p, Just v, h) rest
    go (p, k, _) ("--host" : v : rest)
        | null v || any isSpace v = Left "relay: bad host"
        | otherwise = go (p, k, v) rest
    go _ (a : _) = Left ("relay: unknown or incomplete argument " ++ a)

-- | Load the relay key, or create it when the file does not exist.
loadOrCreateRelayKey :: FilePath -> IO (Either String DHTNodeIdentity)
loadOrCreateRelayKey path = do
    exists <- doesFileExist path
    if exists then load else create
  where
    load = do
        permsOk <- ownerOnly
        if not permsOk
            then pure (Left ("relay: key file " ++ path ++ " must be mode 0600"))
            else do
                raw <- BS.readFile path
                let hex = C8.unpack (C8.takeWhile (not . isSpace) raw)
                case decodeHex hex of
                    Just sec | BS.length sec == 32 && length hex == 64 -> do
                        m <- mkNodeIdentity sec
                        pure (maybe (Left "relay: key file holds an invalid key") Right m)
                    _ -> pure (Left ("relay: key file " ++ path ++ " is malformed"))
    create = do
        ident <- genNodeIdentity
        r <- try (writeSecret (encodeHex (niSecret ident) ++ "\n"))
        pure $ case r of
            Left (e :: SomeException) -> Left ("relay: cannot create key file: " ++ show e)
            Right () -> Right ident
#ifndef mingw32_HOST_OS
    ownerOnly = do
        st <- getFileStatus path
        pure (fileMode st .&. 0o077 == 0)
    writeSecret s = do
        fd <- openFd path WriteOnly defaultFileFlags { creat = Just 0o600, exclusive = True }
        h <- fdToHandle fd
        hPutStr h s
        hClose h
#else
    ownerOnly = pure True
    writeSecret s = do
        writeFile path s
        setPermissions path (setOwnerWritable True (setOwnerReadable True emptyPermissions))
#endif

-- | Start a public relay; returns the service and its entry.
startRelayNode :: RelayNodeConfig -> IO (Either String (RelayService, RelayEntry))
startRelayNode cfg = do
    eIdent <- loadOrCreateRelayKey (rnKeyFile cfg)
    case eIdent of
        Left e -> pure (Left e)
        Right ident -> do
            rs <- newRelayServer ident RelayPublic defaultRelayLimits
            r <- startRelayService rs (rnPort cfg)
            pure (fmap (\svc -> (svc, RelayEntry (rnHost cfg) (rnPort cfg) (niPublic ident))) r)

-- | Run until the process is stopped.  Prints the entry for the operator.
runRelayNode :: RelayNodeConfig -> IO (Either String ())
runRelayNode cfg = do
    initCSPRNG
    r <- startRelayNode cfg
    case r of
        Left e -> pure (Left e)
        Right (_, entry) -> do
            putStrLn ("Relay entry: " ++ renderRelayEntry entry)
            putStrLn "Public relay running (no identity store, no contacts, no chat)."
            forever (threadDelay (3600 * 1000000))
