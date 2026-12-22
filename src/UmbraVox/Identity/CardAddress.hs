-- SPDX-License-Identifier: Apache-2.0
-- | What kind of address a contact card names (owner decision 2026-12-22,
-- as D22-19 for bootstrap lists): a local one is shown marked and unticked
-- and is used only when the user ticks it; an unspecified, multicast or
-- loopback one is refused.  Host names are judged as names, without a
-- lookup; what they resolve to is checked when they are dialled
-- ('publicDialHost').
module UmbraVox.Identity.CardAddress
    ( HostClass(..)
    , classifyHost
    , refusedCardHost
    , publicDialHost
    , guardedCardHost
    , recordRelayRoutes
    ) where

import Control.Exception (IOException, try)
import Data.Bits ((.&.))
import Data.Char (digitToInt, isDigit, isHexDigit, toLower)
import Data.List (isPrefixOf, isSuffixOf, stripPrefix)
import Data.Maybe (catMaybes, listToMaybe)
import qualified Network.Socket as NS

import UmbraVox.App.Options (Options(..), currentOptions)
import UmbraVox.Network.LiveRelay.Protocol (RelayEntry(..))

data HostClass
    = HostRefused   -- ^ unspecified, multicast, reserved or malformed numeric
    | HostLoopback
    | HostLocal     -- ^ private, unique-local, link-local, shared, @.local@
    | HostPublic
    | HostName
    deriving stock (Eq, Show)

classifyHost :: String -> HostClass
classifyHost raw
    | ':' `elem` host = maybe HostRefused classify6 (parse6 host)
    | Just octets <- parse4 host = classify4 octets
    | numericTail = HostRefused  -- "127.1", "0x7f.1": a resolver reads an address
    | host == "localhost" || ".localhost" `isSuffixOf` host = HostLoopback
    | ".local" `isSuffixOf` host = HostLocal
    | null host = HostRefused
    | otherwise = HostName
  where
    host = reverse (dropWhile (== '.') (reverse (map toLower raw)))
    lastLabel = reverse (takeWhile (/= '.') (reverse host))
    numericTail = not (null lastLabel) && (all isDigit lastLabel || "0x" `isPrefixOf` lastLabel)

splitOn :: Char -> String -> [String]
splitOn c s = case break (== c) s of
    (a, []) -> [a]
    (a, _ : rest) -> a : splitOn c rest

parse4 :: String -> Maybe [Int]
parse4 s = case mapM octet (splitOn '.' s) of
    Just os@[_, _, _, _] -> Just os
    _ -> Nothing
  where
    octet p
        | null p || length p > 3 || not (all isDigit p) = Nothing
        | length p > 1 && "0" `isPrefixOf` p = Nothing
        | otherwise = let n = read p :: Int in if n <= 255 then Just n else Nothing

classify4 :: [Int] -> HostClass
classify4 [a, b, _, _]
    | a == 0 || a >= 224 = HostRefused
    | a == 127 = HostLoopback
    | a == 10 || (a == 100 && b >= 64 && b <= 127) || (a == 169 && b == 254) = HostLocal
    | (a == 172 && b >= 16 && b <= 31) || (a == 192 && b == 168) = HostLocal
    | otherwise = HostPublic
classify4 _ = HostRefused

-- | The eight groups of an IPv6 literal, a trailing dotted quad included.
parse6 :: String -> Maybe [Int]
parse6 s = case breakDouble s of
    Nothing -> groups s >>= \g -> if length g == 8 then Just g else Nothing
    Just (l, r) -> do
        left <- groups l
        right <- groups r
        let missing = 8 - length left - length right
        if missing < 1 then Nothing else Just (left ++ replicate missing 0 ++ right)
  where
    groups "" = Just []
    groups part = concat <$> mapM hexGroup (splitOn ':' part)
    hexGroup g
        | '.' `elem` g = parse4 g >>= pair
        | null g || length g > 4 || not (all isHexDigit g) = Nothing
        | otherwise = Just [foldl (\n d -> n * 16 + digitToInt d) 0 g]
    pair [a, b, c, d] = Just [a * 256 + b, c * 256 + d]
    pair _ = Nothing

-- | Split at the first @::@.
breakDouble :: String -> Maybe (String, String)
breakDouble = go ""
  where
    go acc rest
        | Just after <- stripPrefix "::" rest = Just (reverse acc, after)
        | (c : cs) <- rest = go (c : acc) cs
        | otherwise = Nothing

classify6 :: [Int] -> HostClass
classify6 g@[a, b, c, _, _, f, x, y]
    | all (== 0) g = HostRefused
    | g == [0, 0, 0, 0, 0, 0, 0, 1] = HostLoopback
    -- Addresses that carry an IPv4 one are judged by it: mapped,
    -- compatible, NAT64 and 6to4.
    | take 5 g == replicate 5 0 && (f == 0xffff || f == 0) = carried x y
    | a == 0x64 && b == 0xff9b && take 4 (drop 2 g) == replicate 4 0 = carried x y
    | a == 0x64 && b == 0xff9b && c == 1 = HostLocal
    | a == 0x2002 = carried b c
    | a == 0x2001 && b == 0 = HostRefused  -- Teredo
    | a .&. 0xff00 == 0xff00 = HostRefused
    -- fe80::/10 and the old site-local fec0::/10.
    | a .&. 0xfe00 == 0xfc00 || a .&. 0xff80 == 0xfe80 = HostLocal
    | otherwise = HostPublic
  where
    carried h l = classify4 [h `div` 256, h `mod` 256, l `div` 256, l `mod` 256]
classify6 _ = HostRefused

loopbackAllowed :: IO Bool
loopbackAllowed = (== Just True) . optAllowLoopback <$> currentOptions

-- | A host no card may carry.
refusedCardHost :: String -> IO Bool
refusedCardHost host = case classifyHost host of
    HostRefused -> pure True
    HostLoopback -> not <$> loopbackAllowed
    _ -> pure False

-- | The numeric address to dial for a host name from a card: one it
-- resolves to that is public (loopback where allowed).  A name must not
-- reach a local address the user never ticked.
publicDialHost :: String -> IO (Maybe String)
publicDialHost name = do
    allow <- loopbackAllowed
    found <- try (NS.getAddrInfo (Just hints) (Just name) Nothing)
    numeric <- case found of
        Left (_ :: IOException) -> pure []
        Right infos -> catMaybes <$> mapM numericHost infos
    let fine h = case classifyHost h of
            HostPublic -> True
            HostLoopback -> allow
            _ -> False
    pure (listToMaybe (filter fine numeric))
  where
    hints = NS.defaultHints { NS.addrSocketType = NS.Stream }
    numericHost info = fst <$> NS.getNameInfo [NS.NI_NUMERICHOST] True False (NS.addrAddress info)

-- | What to dial for a card's host.  @guard@ throws when nothing may be
-- dialled now; it runs before anything else, so no name is looked up then.
guardedCardHost :: IO () -> (String -> IO (Maybe String)) -> String -> IO String
guardedCardHost guard resolve h = do
    guard
    refused <- refusedCardHost h
    if refused then nothing "is not an address to dial"
    else if classifyHost h /= HostName then pure h
    else resolve h >>= maybe (nothing "has no public address") pure
  where
    nothing why = ioError (userError (h ++ " " ++ why))

-- | The relays of a card request.  One the user configured (host, port and
-- key) is used as it is.  Any other was named by the card owner's record:
-- it is used only while @open@ allows a dial, never at a local or refused
-- host, and a name only at the public address it resolves to.
recordRelayRoutes :: IO Bool -> (String -> IO (Maybe String)) -> [RelayEntry] -> [RelayEntry] -> IO [RelayEntry]
recordRelayRoutes open resolve configured = fmap catMaybes . mapM route
  where
    route relay
        | relay `elem` configured = pure (Just relay)
        | otherwise = open >>= \allowed -> if allowed then named relay else pure Nothing
    named relay = do
        let h = reHost relay
        refused <- refusedCardHost h
        case classifyHost h of
            _ | refused -> pure Nothing
            HostLocal -> pure Nothing
            HostName -> fmap (\n -> relay { reHost = n }) <$> resolve h
            _ -> pure (Just relay)
