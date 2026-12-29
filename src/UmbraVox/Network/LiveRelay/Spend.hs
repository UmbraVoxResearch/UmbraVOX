-- SPDX-License-Identifier: Apache-2.0
-- | What circuits of a live relay may send: a pace in bytes per second and
-- bytes per day.  Pure; the caller gives the time in seconds.
module UmbraVox.Network.LiveRelay.Spend
    ( Pace(..)
    , Bucket
    , takeBytes
    , DayBytes(..)
    , unlimitedDay
    , DayUse
    , noDayUse
    , DayState(..)
    , dayState
    , useBytes
    ) where

import Data.ByteString (ByteString)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Word (Word64)

data Pace = Pace
    { paPerSecond :: !Int  -- ^ bytes, more than zero
    , paBurst     :: !Int
    } deriving stock (Eq, Show)

-- | Tokens left (negative: owed) and when; 'Nothing' is a full bucket.
type Bucket = Maybe (Double, Double)

-- | Take @n@ bytes; the seconds to wait before sending them.
takeBytes :: Pace -> Double -> Int -> Bucket -> (Bucket, Double)
takeBytes pace now n bucket = (Just (left, max now at), max 0 (negate left / rate))
  where
    rate = fromIntegral (paPerSecond pace)
    burst = fromIntegral (paBurst pace)
    (tokens, at) = fromMaybe (burst, now) bucket
    left = min burst (tokens + max 0 (now - at) * rate) - fromIntegral n

-- | Bytes a day, in and out together; 'maxBound' is no limit.
data DayBytes = DayBytes
    { dbAll    :: !Int
    , dbSource :: !Int  -- ^ of one source address
    } deriving stock (Eq, Show)

unlimitedDay :: DayBytes
unlimitedDay = DayBytes maxBound maxBound

data DayUse = DayUse !Word64 !Int !(Map.Map ByteString Int)

noDayUse :: DayUse
noDayUse = DayUse 0 0 Map.empty

-- | 'NoNew' (from 80 %): no new parks or joins.  'Stopped': nothing until
-- the next day.
data DayState = Open | NoNew | Stopped
    deriving stock (Eq, Ord, Show)

today :: Double -> DayUse -> DayUse
today now use@(DayUse day _ _)
    | day == d = use
    | otherwise = DayUse d 0 Map.empty
  where
    d = floor (now / 86400)

level :: Int -> Int -> DayState
level limit used
    | limit == maxBound = Open
    | used >= limit = Stopped
    | used >= limit - limit `div` 5 = NoNew
    | otherwise = Open

dayState :: DayBytes -> Double -> ByteString -> DayUse -> DayState
dayState lim now source use = max (level (dbAll lim) total) (level (dbSource lim) own)
  where
    DayUse _ total sources = today now use
    own = Map.findWithDefault 0 source sources

-- | Count @n@ bytes for each of @ends@ (in from one, out to the other);
-- 'False' when that goes over a limit.  Sources are kept only when they are
-- limited.
useBytes :: DayBytes -> Double -> [ByteString] -> Int -> DayUse -> (DayUse, Bool)
useBytes lim now ends n use = (DayUse day total' sources', within)
  where
    DayUse day total sources = today now use
    total' = total + n * length ends
    sources'
        | dbSource lim == maxBound = sources
        | otherwise = foldr (\s m -> Map.insertWith (+) s n m) sources ends
    within = total' <= dbAll lim && all (\s -> Map.findWithDefault 0 s sources' <= dbSource lim) ends
