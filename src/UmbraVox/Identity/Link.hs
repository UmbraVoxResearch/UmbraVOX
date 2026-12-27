-- SPDX-License-Identifier: Apache-2.0
-- | The @umbravox://@ link codec (owner decisions D22-03 and D22-20).
--
-- One written form per payload:
--
-- > "umbravox://" kind "#" base64url(payload)
--
-- base64url is RFC 4648 section 5 without padding, with the unused bits of
-- the last character zero.  The standard is doc/URI-FORMAT.md.  This module
-- only encodes bytes: a decoded payload is untrusted input of its kind's own
-- parser, which checks structure and signature.
module UmbraVox.Identity.Link
    ( LinkKind (..)
    , LinkError (..)
    , linkKindName
    , linkMaxPayload
    , encodeLink
    , parseLink
    , decodeLinkAs
    , cleanPastedLink
    ) where

import Control.Monad (unless, when)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.Char (chr, ord)
import Data.List (stripPrefix)
import Data.Word (Word8)

data LinkKind
    = LinkBootstrap
    | LinkCard
    | LinkEntry      -- ^ an entry code
    deriving stock (Eq, Show, Enum, Bounded)

data LinkError
    = LinkNotALink      -- ^ no @umbravox://kind#@ at the start
    | LinkUnknownKind
    | LinkWrongKind     -- ^ a valid kind, but not the one asked for
    | LinkEmpty
    | LinkTooLong
    | LinkBadEncoding   -- ^ not the canonical base64url of any bytes
    deriving stock (Eq, Show)

linkKindName :: LinkKind -> String
linkKindName kind = case kind of
    LinkBootstrap -> "bootstrap"
    LinkCard -> "card"
    LinkEntry -> "entry"

-- | The most payload bytes of a kind.  A bootstrap link at its limit is 4022
-- characters, inside the 4096 an input field takes.
linkMaxPayload :: LinkKind -> Int
linkMaxPayload kind = case kind of
    LinkBootstrap -> 3000
    LinkCard -> 854
    LinkEntry -> 1600

scheme :: String
scheme = "umbravox://"

-- | The link of a payload; 'Nothing' if it is empty or over the kind's limit.
encodeLink :: LinkKind -> ByteString -> Maybe String
encodeLink kind payload
    | BS.null payload || BS.length payload > linkMaxPayload kind = Nothing
    | otherwise =
        Just (scheme ++ linkKindName kind ++ "#" ++ encodeBase64Url (BS.unpack payload))

-- | Strict: the string is exactly the one written form of its payload.
parseLink :: String -> Either LinkError (LinkKind, ByteString)
parseLink raw = do
    afterScheme <- maybe (Left LinkNotALink) Right (stripPrefix scheme raw)
    let (name, rest) = break (== '#') (take (longestKind + 1) afterScheme)
    when (null rest) $
        Left (if length name > longestKind then LinkUnknownKind else LinkNotALink)
    kind <- case [ k | k <- [minBound .. maxBound], linkKindName k == name ] of
        (k : _) -> Right k
        [] -> Left LinkUnknownKind
    let text = drop (length name + 1) afterScheme
        maxChars = (linkMaxPayload kind * 4 + 2) `div` 3
    when (null text) $ Left LinkEmpty
    -- Bounded before decoding, whatever the length of the input.
    unless (null (drop maxChars text)) $ Left LinkTooLong
    bytes <- maybe (Left LinkBadEncoding) Right (decodeBase64Url text)
    unless (encodeBase64Url bytes == text) $ Left LinkBadEncoding
    pure (kind, BS.pack bytes)
  where
    longestKind = maximum (map (length . linkKindName) [minBound .. maxBound])

-- | 'parseLink' for a caller that takes one kind only.
decodeLinkAs :: LinkKind -> String -> Either LinkError ByteString
decodeLinkAs want raw = do
    (kind, payload) <- parseLink raw
    unless (kind == want) $ Left LinkWrongKind
    pure payload

-- | What an input field does with pasted text before 'parseLink' (D22-20):
-- line breaks and spaces are removed, and nothing else.
cleanPastedLink :: String -> String
cleanPastedLink = filter (\c -> c /= ' ' && c /= '\r' && c /= '\n')

encodeBase64Url :: [Word8] -> String
encodeBase64Url = go
  where
    go (a : b : c : rest) = quad 4 a b c ++ go rest
    go [a, b] = quad 3 a b 0
    go [a] = quad 2 a 0 0
    go [] = ""
    quad :: Int -> Word8 -> Word8 -> Word8 -> String
    quad n a b c =
        let v = fromIntegral a `shiftL` 16 .|. fromIntegral b `shiftL` 8
                    .|. fromIntegral c :: Int
        in take n [ digit ((v `shiftR` s) .&. 63) | s <- [18, 12, 6, 0] ]
    digit i
        | i < 26 = chr (ord 'A' + i)
        | i < 52 = chr (ord 'a' + i - 26)
        | i < 62 = chr (ord '0' + i - 52)
        | i == 62 = '-'
        | otherwise = '_'

-- | 'Nothing' for a character outside the alphabet or a length no byte string
-- has.  Unused bits are ignored here; 'parseLink' rejects them by encoding
-- the result again.
decodeBase64Url :: String -> Maybe [Word8]
decodeBase64Url text = mapM value text >>= go
  where
    go (a : b : c : d : rest) = (bytes 3 [a, b, c, d] ++) <$> go rest
    go [a, b, c] = Just (bytes 2 [a, b, c, 0])
    go [a, b] = Just (bytes 1 [a, b, 0, 0])
    go [_] = Nothing
    go [] = Just []
    bytes n sextets =
        let v = foldl (\acc x -> acc `shiftL` 6 .|. x) 0 sextets :: Int
        in take n [ fromIntegral (v `shiftR` s) | s <- [16, 8, 0] ]
    value ch
        | ch >= 'A' && ch <= 'Z' = Just (ord ch - ord 'A')
        | ch >= 'a' && ch <= 'z' = Just (ord ch - ord 'a' + 26)
        | ch >= '0' && ch <= '9' = Just (ord ch - ord '0' + 52)
        | ch == '-' = Just 62
        | ch == '_' = Just 63
        | otherwise = Nothing
