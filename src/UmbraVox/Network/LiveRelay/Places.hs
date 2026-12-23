-- SPDX-License-Identifier: Apache-2.0
-- | Connection places of a live relay (finding WF-05; limits and reasons:
-- @doc/recovery/LIVE-RELAY.md@, "Limits").  Pure counting.
--
-- Every connection is accepted into the base pool.  Once it has sent its
-- first message and is parked or joined, it may move to the surplus pool,
-- which is how one address (many clients behind a NAT) holds more than the
-- base limit.  An address keeps its first identified connections in the
-- base pool, so a user alone behind an address takes no surplus, and leaves
-- 'plHandshakeReserve' base places that only new connections can take.
module UmbraVox.Network.LiveRelay.Places
    ( PlaceLimits(..)
    , Place(..)
    , Places
    , noPlaces
    , takePlace
    , identifyPlace
    , releasePlace
    , fitPlaces
    , spareDescriptors
    , poolCounts
    , addressKey
    , publishSource
    , SourceAddress(..)
    , parseSource
    ) where

import qualified Data.Map.Strict as Map
import Data.Char (isDigit)
import Data.List (intercalate)
import Numeric (readHex)

data PlaceLimits = PlaceLimits
    { plBaseTotal        :: !Int  -- ^ base pool, all addresses
    , plBasePerAddress   :: !Int  -- ^ base places of one address
    , plSurplusTotal     :: !Int  -- ^ surplus pool, all addresses
    , plSurplusPerAddress :: !Int -- ^ surplus places of one address
    , plHandshakeReserve :: !Int  -- ^ base places identified ones leave free
    } deriving stock (Eq, Show)

-- | The place one connection holds.
data Place
    = Unidentified   -- ^ base pool, no accepted first message yet
    | InBase         -- ^ base pool, parked or joined
    | InSurplus      -- ^ surplus pool, parked or joined
    deriving stock (Eq, Show)

-- | Counts of the places taken.  A connection count of zero is not kept,
-- so no address stays in memory once its connections have ended.
data Places = Places
    { psBase        :: !Int
    , psSurplus     :: !Int
    , psBaseAddr    :: !(Map.Map String Int)  -- ^ all base places
    , psHeldAddr    :: !(Map.Map String Int)  -- ^ 'InBase' only
    , psSurplusAddr :: !(Map.Map String Int)
    } deriving stock (Eq, Show)

noPlaces :: Places
noPlaces = Places 0 0 Map.empty Map.empty Map.empty

-- | (base places taken, surplus places taken).
poolCounts :: Places -> (Int, Int)
poolCounts ps = (psBase ps, psSurplus ps)

of_ :: String -> Map.Map String Int -> Int
of_ = Map.findWithDefault 0

add, remove :: String -> Map.Map String Int -> Map.Map String Int
add a = Map.insertWith (+) a 1
remove = Map.update (\c -> if c <= 1 then Nothing else Just (c - 1))

-- | A base place for a new connection from @addr@, or 'Nothing'.
takePlace :: PlaceLimits -> String -> Places -> Maybe Places
takePlace lim addr ps
    | psBase ps >= plBaseTotal lim || of_ addr (psBaseAddr ps) >= plBasePerAddress lim = Nothing
    | otherwise = Just ps { psBase = psBase ps + 1, psBaseAddr = add addr (psBaseAddr ps) }

-- | An 'Unidentified' connection was parked or joined.  It stays in the
-- base pool while the address leaves the handshake reserve free there;
-- beyond that it moves to the surplus pool; with no surplus place it keeps
-- the base place it has.
identifyPlace :: PlaceLimits -> String -> Places -> (Place, Places)
identifyPlace lim addr ps
    | of_ addr (psHeldAddr ps) < plBasePerAddress lim - plHandshakeReserve lim = stay
    | psSurplus ps >= plSurplusTotal lim
      || of_ addr (psSurplusAddr ps) >= plSurplusPerAddress lim = stay
    | otherwise = (InSurplus, ps
        { psBase = psBase ps - 1, psBaseAddr = remove addr (psBaseAddr ps)
        , psSurplus = psSurplus ps + 1, psSurplusAddr = add addr (psSurplusAddr ps) })
  where
    stay = (InBase, ps { psHeldAddr = add addr (psHeldAddr ps) })

releasePlace :: String -> Place -> Places -> Places
releasePlace addr place ps = case place of
    Unidentified -> base
    InBase -> base { psHeldAddr = remove addr (psHeldAddr ps) }
    InSurplus -> ps { psSurplus = psSurplus ps - 1, psSurplusAddr = remove addr (psSurplusAddr ps) }
  where
    base = ps { psBase = psBase ps - 1, psBaseAddr = remove addr (psBaseAddr ps) }

-- | Descriptors the pools leave for everything else the process has open.
spareDescriptors :: Int
spareDescriptors = 256

-- | The pools reduced to fit @descriptors@ open files: the surplus first.
fitPlaces :: Int -> PlaceLimits -> PlaceLimits
fitPlaces descriptors lim = lim
    { plBaseTotal = base, plSurplusTotal = min (plSurplusTotal lim) (room - base) }
  where
    room = max 0 (descriptors - spareDescriptors)
    base = min (plBaseTotal lim) room

-- | A source address parsed from a transport's text: @tcp:host:port@ (the
-- prefix optional), IPv6 in brackets.
data SourceAddress
    = SourceV4 !String         -- ^ dotted, also when mapped into IPv6
    | SourceV6 ![String]       -- ^ eight groups
    | SourceUnknown

-- | The one parser behind 'addressKey' and 'publishSource'.
parseSource :: String -> SourceAddress
parseSource info
    | [a, b, c, d, e, f, g, h] <- groups host =
        if all (== "0000") [a, b, c, d, e] && f == "ffff"
            then maybe SourceUnknown (SourceV4 . dotted) (traverse hexByte (pairs g ++ pairs h))
            else SourceV6 [a, b, c, d, e, f, g, h]
    | isIPv4 host = SourceV4 host
    | otherwise = SourceUnknown
  where
    bare = if take 4 info == "tcp:" then drop 4 info else info
    host = filter (\c -> c /= '[' && c /= ']') (reverse (drop 1 (dropWhile (/= ':') (reverse bare))))
    groups s = case break (== ':') s of
        (x, _ : rest) -> x : groups rest
        (x, []) -> [x]
    pairs (x : y : rest) = [x, y] : pairs rest
    pairs rest = [rest | not (null rest)]
    hexByte s = case readHex s of
        [(n, "")] | n <= (255 :: Int) -> Just n
        _ -> Nothing
    dotted = intercalate "." . map show
    isIPv4 s = case splitDots s of
        parts@[_, _, _, _] -> all isByte parts
        _ -> False
    isByte p = not (null p) && length p <= 3 && all isDigit p && read p <= (255 :: Int)
    splitDots s = case break (== '.') s of
        (x, _ : rest) -> x : splitDots rest
        (x, []) -> [x]

-- | What a source address is counted under for connection places: the
-- whole IPv4 address (also mapped into IPv6), an IPv6 address by its /64,
-- since one subscriber holds at least that much.  Anything else is the one
-- source "unknown".
addressKey :: String -> String
addressKey info = case parseSource info of
    SourceV4 v4 -> v4
    SourceV6 parts -> intercalate ":" (take 4 parts) ++ "::/64"
    SourceUnknown -> "unknown"

-- | What a source address is counted under for publications: as
-- 'addressKey', but an IPv6 address by its /48.  Anything else is the one
-- source "unknown", never unlimited.
publishSource :: String -> String
publishSource info = case parseSource info of
    SourceV4 v4 -> v4
    SourceV6 parts -> intercalate ":" (take 3 parts) ++ "::/48"
    SourceUnknown -> "unknown"
