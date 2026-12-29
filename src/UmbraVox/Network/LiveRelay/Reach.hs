-- SPDX-License-Identifier: Apache-2.0
-- | REACH: whether a relay can be reached at the address it asks from, and the
-- helpers a relay lists for HELPERS (doc/recovery/LIVE-RELAY.md, "REACH").
--
-- The relay dials the source address of the asking connection and no other,
-- at the port named, with a fresh key, and expects there the static key the
-- asker's own handshake showed.
module UmbraVox.Network.LiveRelay.Reach
    ( Reach
    , newReach
    , setAddressRule
    , publicAddress
    , checkReach
    , Share(..)
    , shareMax
    , listHelper
    , unlistHelper
    , helpersNow
    , mixShares
    ) where

import Control.Concurrent.MVar (MVar, modifyMVar_, newMVar, readMVar)
import Control.Exception (bracket)
import Control.Monad (mfilter, when)
import Data.Bits ((.&.))
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.Function (on)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (delete, isPrefixOf, nubBy, transpose)
import qualified Data.Map.Strict as Map
import Data.Word (Word16, Word64, Word8)

import UmbraVox.Identity.HostClass (RawClass(..), classifyRaw)
import UmbraVox.Network.DHT.NodeExchange (randomSample)
import UmbraVox.Network.DialBack
import UmbraVox.Network.LiveRelay.Client (relayProves)
import UmbraVox.Network.LiveRelay.Protocol

-- | Where a listed helper was learnt, besides the operator's list.
data Share = FromReach | FromRelay
    deriving stock (Eq, Ord, Show)

-- | Most entries of one 'Share'.
shareMax :: Int
shareMax = 24

-- | Checks made (time, source) and under way (source).
data Checks = Checks ![(Word64, ByteString)] ![ByteString]

data Reach = ReachState
    { rcRule   :: !(IORef (ByteString -> Bool))
    , rcChecks :: !(IORef Checks)
    , rcListed :: !(MVar (Map.Map (Share, ByteString) (Double, HelperEntry)))
      -- ^ by relay key, with the time the entry ends
    }

newReach :: IO Reach
newReach = ReachState <$> newIORef publicAddress <*> newIORef (Checks [] []) <*> newMVar Map.empty

-- | Which source addresses may be dialled ('publicAddress' unless replaced,
-- which only tests do).
setAddressRule :: Reach -> (ByteString -> Bool) -> IO ()
setAddressRule = writeIORef . rcRule

-- | An address of the public Internet, raw, 4 or 16 bytes and not mapped.
publicAddress :: ByteString -> Bool
publicAddress raw = BS.length raw `elem` [4, 16]
    && classifyRaw (rawHost raw) == RawPublic
    && not (specialPrefix (BS.unpack raw))

-- | Special ranges 'classifyRaw' counts as public: documentation,
-- benchmarking and protocol assignments, all IPv6 outside 2000::/3, 6to4.
specialPrefix :: [Word8] -> Bool
specialPrefix bytes@[a, b, _, _] =
    any (`isPrefixOf` bytes) [[192, 0, 0], [192, 0, 2], [192, 88, 99], [198, 51, 100], [203, 0, 113]]
        || (a == 198 && b .&. 0xfe == 18)
specialPrefix bytes@(a : b : c : _) =
    a .&. 0xe0 /= 0x20
        || any (`isPrefixOf` bytes) [[0x20, 0x02], [0x20, 0x01, 0x0d, 0xb8]]
        || (a == 0x20 && b == 0x01 && c < 2)
        || (a == 0x3f && b == 0xff && c < 0x10)
specialPrefix _ = True

-- | The address to list when the asker is reached there and shows @key@;
-- 'Nothing' for every failure, always at the deadline.  @source@ is what the
-- asker is counted under.
checkReach
    :: Reach -> CheckBounds -> Int      -- ^ deadline in microseconds
    -> Double                           -- ^ now in seconds
    -> ByteString                       -- ^ source
    -> Maybe ByteString                 -- ^ the asker's address as the transport saw it
    -> ByteString -> Word16             -- ^ the asker's static key and the port named
    -> IO (Maybe ByteString)
checkReach reach bounds us now source peer key port = do
    rule <- readIORef (rcRule reach)
    let target = mfilter (\a -> userPortOk (fromIntegral port) && rule a) (unmapAddress <$> peer)
    proved <- provedWithin us (maybe (pure False) dial target)
    pure (if proved then target else Nothing)
  where
    at = floor now :: Word64
    dial addr = bracket admit release $ \admitted ->
        if admitted
            then relayProves (RelayEntry (rawHost addr) (fromIntegral port) key)
            else pure False
    admit = atomicModifyIORef' (rcChecks reach) (admitCheck bounds at source)
    release admitted = when admitted $ atomicModifyIORef' (rcChecks reach)
        (\(Checks past running) -> (Checks past (delete source running), ()))

admitCheck :: CheckBounds -> Word64 -> ByteString -> Checks -> (Checks, Bool)
admitCheck bounds now source (Checks past running)
    | roomForCheck bounds now recent running (== source) =
        (Checks ((now, source) : recent) (source : running), True)
    | otherwise = (Checks recent running, False)
  where
    keep = max (cbSourceSeconds bounds) (cbInAllSeconds bounds)
    recent = filter (\(t, _) -> now < t + keep) past

-- | List a helper until @until@.  Ended entries go; when the share is full, a
-- random one of the same share goes.
listHelper :: Reach -> Share -> Double -> Double -> HelperEntry -> IO ()
listHelper reach share now until_ entry = modifyMVar_ (rcListed reach) $ \table -> do
    let name = (share, heRelayKey entry)
        live = Map.filter ((> now) . fst) table
        others = [ k | k <- Map.keys live, fst k == share, k /= name ]
    gone <- if length others >= shareMax then randomSample 1 others else pure []
    pure (Map.insert name (until_, entry) (foldr Map.delete live gone))

-- | Take a helper off the list before its end.
unlistHelper :: Reach -> Share -> ByteString -> IO ()
unlistHelper reach share key = modifyMVar_ (rcListed reach) (pure . Map.delete (share, key))

-- | At most 'helpersMax' entries, mixed from the operator's list and the two
-- shares.
helpersNow :: Reach -> Double -> [HelperEntry] -> IO [HelperEntry]
helpersNow reach now operator = do
    table <- readMVar (rcListed reach)
    let live share = [ e | ((s, _), (until_, e)) <- Map.toList table, s == share, until_ > now ]
    shuffled <- mapM shuffle [operator, live FromReach, live FromRelay]
    pure (mixShares helpersMax shuffled)
  where
    shuffle xs = randomSample (length xs) xs

-- | One of each share in turn, no relay key twice.
mixShares :: Int -> [[HelperEntry]] -> [HelperEntry]
mixShares n = take n . nubBy ((==) `on` heRelayKey) . concat . transpose
