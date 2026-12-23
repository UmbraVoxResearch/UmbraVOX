-- SPDX-License-Identifier: Apache-2.0
-- | What a host string is, for every place that decides whether to show,
-- tick or dial one (bootstrap lists and contact cards).  Which classes a
-- format refuses or ticks is its own rule; the reading of addresses is one.
module UmbraVox.Identity.HostClass
    ( RawClass(..)
    , classifyRaw
    , literalClass
    , parseIPv4
    , parseIPv6
    ) where

import Control.Monad (guard)
import Data.Bits (shiftR, (.&.))
import Data.Char (digitToInt, isDigit, isHexDigit, toLower)
import Data.List (isPrefixOf, isSuffixOf)

import UmbraVox.Protocol.Encoding (splitOn)

data RawClass
    = RawRefused    -- ^ unspecified, multicast, reserved or malformed numeric
    | RawLoopback
    | RawLinkLocal
    | RawLocal      -- ^ private, unique-local, shared, @.local@
    | RawPublic
    | RawName
    deriving stock (Eq, Show)

-- | Any host: case and trailing dots do not matter.
classifyRaw :: String -> RawClass
classifyRaw raw
    | Just c <- literalClass host = c
    | numericTail = RawRefused  -- "127.1", "0x7f.1": a resolver reads an address
    | host == "localhost" || ".localhost" `isSuffixOf` host = RawLoopback
    | ".local" `isSuffixOf` host = RawLocal
    | null host = RawRefused
    | otherwise = RawName
  where
    host = reverse (dropWhile (== '.') (reverse (map toLower raw)))
    lastLabel = reverse (takeWhile (/= '.') (reverse host))
    numericTail = not (null lastLabel) && (all isDigit lastLabel || "0x" `isPrefixOf` lastLabel)

-- | The class of an IP literal as written; 'Nothing' for what is no literal.
-- Anything with a colon is one, refused when it does not parse.
literalClass :: String -> Maybe RawClass
literalClass host
    | ':' `elem` host = Just (maybe RawRefused class6 (parseIPv6 host))
    | otherwise = class4 <$> parseIPv4 host

-- | A canonical dotted quad.
parseIPv4 :: String -> Maybe [Int]
parseIPv4 s = case splitOn '.' s of
    parts@[_, _, _, _] -> mapM octet parts
    _ -> Nothing
  where
    octet p = do
        guard (not (null p) && length p <= 3 && all isDigit p)
        guard (p == "0" || take 1 p /= "0")
        let n = read p :: Int
        guard (n <= 255)
        pure n

class4 :: [Int] -> RawClass
class4 [a, b, _, _]
    | a == 0 || a >= 224 = RawRefused
    | a == 127 = RawLoopback
    | a == 169 && b == 254 = RawLinkLocal
    | a == 10 || (a == 172 && b >= 16 && b <= 31) || (a == 192 && b == 168)
        || (a == 100 && b >= 64 && b <= 127) = RawLocal
    | otherwise = RawPublic
class4 _ = RawRefused

-- | The eight groups of an IPv6 literal (lower case; @::@ and a dotted tail
-- allowed).
parseIPv6 :: String -> Maybe [Int]
parseIPv6 s = do
    guard (length s <= 45)
    case breakGap s of
        Nothing -> do
            gs <- groups True s
            guard (length gs == 8)
            pure gs
        Just (l, r) -> do
            guard (breakGap r == Nothing)
            ls <- groups False l
            rs <- groups True r
            let fill = 8 - length ls - length rs
            guard (fill >= 1)
            pure (ls ++ replicate fill 0 ++ rs)
  where
    breakGap (':' : ':' : rest) = Just ("", rest)
    breakGap (c : rest) = fmap (\(l, r) -> (c : l, r)) (breakGap rest)
    breakGap "" = Nothing
    groups _ "" = Just []
    groups tailMayBeV4 part = go (splitOn ':' part)
      where
        go [q] | tailMayBeV4, '.' `elem` q = do
            [a, b, c, d] <- parseIPv4 q
            pure [a * 256 + b, c * 256 + d]
        go (g : rest) = do
            guard (not (null g) && length g <= 4 && all isHexDigit g && map toLower g == g)
            (foldl (\n c -> n * 16 + digitToInt c) 0 g :) <$> (if null rest then Just [] else go rest)
        go [] = Just []

-- | An address that carries an IPv4 address (mapped, NAT64, 6to4) is classed
-- as that address.
class6 :: [Int] -> RawClass
class6 gs@[a, b, c, d, e, f, g, h]
    | all (== 0) gs = RawRefused
    | gs == [0, 0, 0, 0, 0, 0, 0, 1] = RawLoopback
    | take 6 gs == [0, 0, 0, 0, 0, 0xffff] = v4 g h
    | take 6 gs == [0x64, 0xff9b, 0, 0, 0, 0] = v4 g h
    | a == 0x2002 = v4 b c
    | a == 0x2001 && b == 0 = RawRefused                       -- Teredo
    | a == 0x64 && b == 0xff9b && c == 1 = RawLocal            -- local-use NAT64
    | all (== 0) [a, b, c, d, e, f] = RawRefused               -- IPv4-compatible
    | a .&. 0xff00 == 0xff00 = RawRefused                      -- multicast
    | a .&. 0xffc0 == 0xfe80 = RawLinkLocal
    | a .&. 0xfe00 == 0xfc00 || a .&. 0xffc0 == 0xfec0 = RawLocal
    | otherwise = RawPublic
  where
    v4 x y = class4 [x `shiftR` 8, x .&. 255, y `shiftR` 8, y .&. 255]
class6 _ = RawRefused
