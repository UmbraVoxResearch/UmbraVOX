-- SPDX-License-Identifier: Apache-2.0
-- | What the two dial-back checks share: the DHT's self-announcement
-- ("UmbraVox.Network.DHT.SelfAnnounce") and the live relay's REACH
-- ("UmbraVox.Network.LiveRelay.Reach").  Each dials only the source address
-- of the asking connection, within bounds, and answers every failure at the
-- same deadline.
module UmbraVox.Network.DialBack
    ( userPortOk
    , unmapAddress
    , rawHost
    , CheckBounds(..)
    , roomForCheck
    , provedWithin
    ) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, try)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.List (intercalate)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import Numeric (showHex)
import System.Timeout (timeout)

-- | Not a system port.
userPortOk :: Int -> Bool
userPortOk p = p >= 1024 && p <= 65535

-- | An IPv4 address mapped into IPv6 as the IPv4 address; any other as it is.
unmapAddress :: ByteString -> ByteString
unmapAddress raw
    | BS.length raw == 16, BS.take 12 raw == BS.replicate 10 0 <> BS.pack [0xff, 0xff] = BS.drop 12 raw
    | otherwise = raw

-- | The literal of a raw address of 4 or 16 bytes (a mapped one as IPv4).
rawHost :: ByteString -> String
rawHost raw
    | BS.length plain == 16 = intercalate ":" (map (`showHex` "") (words16 plain))
    | otherwise = intercalate "." (map show (BS.unpack plain))
  where
    plain = unmapAddress raw
    words16 s
        | BS.length s < 2 = []
        | otherwise = (fromIntegral (BS.index s 0) * 256 + fromIntegral (BS.index s 1) :: Int)
            : words16 (BS.drop 2 s)

-- | Bounds of the checks, per asking source and in all.
data CheckBounds = CheckBounds
    { cbSourceAtOnce  :: !Int
    , cbPerSource     :: !Int     -- ^ per 'cbSourceSeconds'
    , cbSourceSeconds :: !Word64
    , cbAtOnce        :: !Int
    , cbInAll         :: !Int     -- ^ per 'cbInAllSeconds'
    , cbInAllSeconds  :: !Word64
    } deriving stock (Eq, Show)

-- | Whether one more check of a source fits: @past@ holds time and source of
-- earlier checks, @running@ those under way, @mine@ picks the source.
roomForCheck :: CheckBounds -> Word64 -> [(Word64, s)] -> [s] -> (s -> Bool) -> Bool
roomForCheck b now past running mine =
    length running < cbAtOnce b
        && length (filter mine running) < cbSourceAtOnce b
        && length (filter (mine . snd) (within (cbSourceSeconds b))) < cbPerSource b
        && length (within (cbInAllSeconds b)) < cbInAll b
  where
    within seconds = filter (\(t, _) -> now < t + seconds) past

-- | Run a check within @us@ microseconds.  A proof is answered at once;
-- anything else (no, an exception, no end) at the deadline, so its kind
-- cannot be told from the time.
provedWithin :: Int -> IO Bool -> IO Bool
provedWithin us check = do
    start <- getMonotonicTimeNSec
    r <- timeout us (try check)
    case r :: Maybe (Either SomeException Bool) of
        Just (Right True) -> pure True
        _ -> do
            end <- getMonotonicTimeNSec
            let spent = fromIntegral ((end - start) `div` 1000)
            threadDelay (max 0 (us - spent))
            pure False
