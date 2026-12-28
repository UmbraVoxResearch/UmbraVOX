-- SPDX-License-Identifier: Apache-2.0
-- | The @relay_helpers@ option: the other relays a relay names in HELPERS_ARE.
--
-- Comma-separated entries @address:port#key@, optionally followed by
-- @#announcekey@ (both keys 64 hex digits).  An IPv6 address is in brackets.
-- Names are refused: the message carries addresses.
module UmbraVox.Network.LiveRelay.HelperList
    ( helperListMax
    , parseHelperList
    ) where

import Data.Bits (shiftR)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.Char (isSpace)
import Data.List (dropWhileEnd, nub)

import UmbraVox.Identity.HostClass (RawClass(..), classifyRaw, parseIPv4, parseIPv6)
import UmbraVox.Network.DHT.Service (decodeHex)
import UmbraVox.Network.LiveRelay.Protocol (HelperEntry(..), RelayEntry(..), parseRelayEntry)
import UmbraVox.Protocol.Encoding (splitOn)

helperListMax :: Int
helperListMax = 64

-- | All entries or the first error; an empty value is an empty list.
parseHelperList :: String -> Either String [HelperEntry]
parseHelperList raw
    | null (trim raw) = Right []
    | length items > helperListMax =
        Left ("relay_helpers: at most " ++ show helperListMax ++ " entries")
    | otherwise = traverse parseItem (zip [1 :: Int ..] items) >>= unique
  where
    items = map trim (splitOn ',' raw)

parseItem :: (Int, String) -> Either String HelperEntry
parseItem (n, item) = either (Left . at) Right $ case splitOn '#' item of
    [address, key] -> entryOf address key Nothing
    [address, key, announce] -> announceKey announce >>= entryOf address key
    _ -> Left malformed
  where
    at why = "relay_helpers: entry " ++ show n ++ ": " ++ why

malformed :: String
malformed = "not address:port#key or address:port#key#announcekey"

announceKey :: String -> Either String (Maybe ByteString)
announceKey hex = case decodeHex hex of
    Just k | length hex == 64 && BS.length k == 32 ->
        Right (if BS.all (== 0) k then Nothing else Just k)
    _ -> Left "the announce key is not 64 hex digits"

entryOf :: String -> String -> Maybe ByteString -> Either String HelperEntry
entryOf address key announce = do
    e <- maybe (Left malformed) Right (parseRelayEntry (address ++ "#" ++ key))
    bytes <- addressBytes (reHost e)
    Right (HelperEntry bytes (fromIntegral (rePort e)) (reKey e) announce)

-- | 4 or 16 bytes of a numeric address that other computers can use.
addressBytes :: String -> Either String ByteString
addressBytes host = case (parseIPv4 host, parseIPv6 host) of
    (Just octets, _) -> usable (map fromIntegral octets)
    (_, Just groups) -> usable (concatMap pair groups)
    _ -> Left "the address must be numeric; names are not accepted here"
  where
    pair g = [fromIntegral (g `shiftR` 8), fromIntegral g]
    usable bytes
        | classifyRaw host `elem` [RawPublic, RawLocal] = Right (BS.pack bytes)
        | otherwise = Left "this address cannot be used by other computers"

unique :: [HelperEntry] -> Either String [HelperEntry]
unique es
    | length (nub (map heRelayKey es)) == length es = Right es
    | otherwise = Left "relay_helpers: a relay key is listed twice"

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace
