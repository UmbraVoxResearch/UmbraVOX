-- SPDX-License-Identifier: Apache-2.0
-- | The portable identity-key payload of the keys dialog: the private and
-- public keys as hex, and its numeric form for the QR code.
--
-- This is the codec of the private key export and import, which the strict
-- profile does not offer (D03-B: no portable identity;
-- 'UmbraVox.App.Capabilities.CapIdentityExport').  It stays for
-- development builds; nothing in the strict profile renders or dispatches
-- it.
module UmbraVox.TUI.IdentityPayload
    ( encodeIdentityHex
    , encodeIdentityNumeric
    , decodeIdentityHex
    ) where

import Data.Char (toLower)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import UmbraVox.Crypto.SecureBytes (fromByteString, toByteString)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))

-- | The payload: Ed25519 secret, Ed25519 public, X25519 secret, X25519
-- public (128 bytes), lower-case hex.
encodeIdentityHex :: IdentityKey -> IO String
encodeIdentityHex ik = do
    edSec <- toByteString (ikEd25519Secret ik)
    xSec  <- toByteString (ikX25519Secret ik)
    let bytes = BS.concat
            [ edSec
            , ikEd25519Public ik
            , xSec
            , ikX25519Public ik
            ]
    pure $ C8.unpack (hexLower bytes)
  where
    hexLower = BS.concatMap (\b -> BS.pack [hexNibble (b `div` 16), hexNibble (b `mod` 16)])
    hexNibble n
        | n < 10 = 48 + n
        | otherwise = 87 + n

-- | The hex payload as digit pairs (0 followed by a digit, 1 followed by
-- a letter a..f), for manual entry.
encodeIdentityNumeric :: String -> String
encodeIdentityNumeric = concatMap enc
  where
    enc c
        | c >= '0' && c <= '9' = ['0', c]
        | c >= 'a' && c <= 'f' = ['1', toEnum (fromEnum '0' + fromEnum c - fromEnum 'a')]
        | c >= 'A' && c <= 'F' = enc (toEnum (fromEnum c + 32))
        | otherwise = "99"

-- | Read a payload written by 'encodeIdentityHex' or
-- 'encodeIdentityNumeric'.  Anything that is not 128 bytes after decoding
-- is refused.
decodeIdentityHex :: String -> IO (Maybe IdentityKey)
decodeIdentityHex input = do
    let compact = filter (/= ' ') input
        mBytes = do
            hexText <- if allDigits compact && even (length compact)
                then decodeIdentityNumeric compact
                else Just (map toLower compact)
            hexToBytes hexText
    case mBytes of
        Nothing -> pure Nothing
        Just bytes
            | BS.length bytes /= 128 -> pure Nothing
            | otherwise -> do
                sbEdSecret <- fromByteString (BS.take 32 bytes)
                sbXSecret  <- fromByteString (BS.take 32 (BS.drop 64 bytes))
                pure $ Just IdentityKey
                    { ikEd25519Secret = sbEdSecret
                    , ikEd25519Public = BS.take 32 (BS.drop 32 bytes)
                    , ikX25519Secret  = sbXSecret
                    , ikX25519Public  = BS.drop 96 bytes
                    }
  where
    allDigits = all (\c -> c >= '0' && c <= '9')

hexToBytes :: String -> Maybe BS.ByteString
hexToBytes [] = Just BS.empty
hexToBytes [_] = Nothing
hexToBytes (a:b:rest) = do
    hi <- nibble a
    lo <- nibble b
    tailBs <- hexToBytes rest
    pure (BS.cons (fromIntegral (hi * 16 + lo)) tailBs)
  where
    nibble c
        | c >= '0' && c <= '9' = Just (fromEnum c - fromEnum '0')
        | c >= 'a' && c <= 'f' = Just (10 + fromEnum c - fromEnum 'a')
        | otherwise = Nothing

decodeIdentityNumeric :: String -> Maybe String
decodeIdentityNumeric [] = Just []
decodeIdentityNumeric [_] = Nothing
decodeIdentityNumeric (a:b:rest) = do
    ch <- case a of
        '0' | b >= '0' && b <= '9' -> Just b
        '1' | b >= '0' && b <= '5' -> Just (toEnum (fromEnum 'a' + fromEnum b - fromEnum '0'))
        _ -> Nothing
    tailTxt <- decodeIdentityNumeric rest
    pure (ch : tailTxt)

