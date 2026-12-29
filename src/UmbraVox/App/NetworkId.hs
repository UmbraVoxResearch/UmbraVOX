-- SPDX-License-Identifier: Apache-2.0
-- | Which network this computer is on, without asking anybody: the
-- hardware address of the default gateway (Linux, IPv4).  'Nothing' when
-- that does not tell one network from another: a point-to-point link has
-- none, and redundant routers use addresses fixed by their standard.
-- Nothing is helped then.  The result is only ever stored as a keyed hash.
module UmbraVox.App.NetworkId
    ( readNetworkFacts
    , networkFacts
    ) where

import Control.Exception (IOException, evaluate, try)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as C8
import Data.Char (toLower)
import Data.List (intercalate, isPrefixOf, sortOn)
import Data.Maybe (listToMaybe, mapMaybe)
import Numeric (readHex)

readNetworkFacts :: IO (Maybe ByteString)
readNetworkFacts = networkFacts <$> readTable "/proc/net/route" <*> readTable "/proc/net/arp"

readTable :: FilePath -> IO String
readTable path = either (\(_ :: IOException) -> "") id <$> try load
  where
    load = readFile path >>= \text -> evaluate (length text) >> pure text

-- | From the text of the route and ARP tables.
networkFacts :: String -> String -> Maybe ByteString
networkFacts routes arp = do
    (iface, gateway) <- defaultRoute routes
    address <- if gateway == "00000000" then Nothing else dotted gateway >>= hardwareAddress arp iface
    if shared (map toLower address) then Nothing else Just (C8.pack ("gw:" ++ address))

-- | VRRP, HSRP and HSRP version 2: the same in every network that uses one.
shared :: String -> Bool
shared address = any (`isPrefixOf` address)
    ["00:00:5e:00:01:", "00:00:5e:00:02:", "00:00:0c:07:ac:", "00:00:0c:9f:f"]

-- | (interface, gateway) of the default route with the lowest metric.
defaultRoute :: String -> Maybe (String, String)
defaultRoute = listToMaybe . map snd . sortOn fst . mapMaybe (row . words) . lines
  where
    row (iface : "00000000" : gateway : _ : _ : _ : metric : "00000000" : _) =
        Just (read0 metric, (iface, gateway))
    row _ = Nothing
    read0 :: String -> Int
    read0 m = case reads m of
        [(n, "")] -> n
        _ -> maxBound

-- | The kernel writes the address as a little-endian hexadecimal word.
dotted :: String -> Maybe String
dotted hex = case readHex hex :: [(Integer, String)] of
    [(n, "")] -> Just (intercalate "." [ show ((n `div` (256 ^ i)) `mod` 256) | i <- [0 :: Int .. 3] ])
    _ -> Nothing

hardwareAddress :: String -> String -> String -> Maybe String
hardwareAddress arp iface ip = listToMaybe (mapMaybe (row . words) (lines arp))
  where
    row [address, _, flags, mac, _, device]
        | address == ip && device == iface && flags /= "0x0" && mac /= "00:00:00:00:00:00" = Just mac
    row _ = Nothing
