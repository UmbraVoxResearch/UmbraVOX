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

import UmbraVox.App.RelayPick (RelayNet, relayNetwork)
import UmbraVox.Identity.HostClass (RawClass(..), classifyRaw)
import UmbraVox.Network.DHT.NodeExchange (randomSample)
import UmbraVox.Network.DialBack
import UmbraVox.Network.LiveRelay.Client (relayProves)
import UmbraVox.Network.LiveRelay.Protocol

-- | Where a listed helper was learnt, besides the operator's list.
data Share = FromReach | FromRelay
    deriving stock (Eq, Ord, Show)

-- | Most entries of one 'Share', and of one network among those from REACH.
shareMax, networkMax :: Int
shareMax = 24
networkMax = 2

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
    table <- readMVar (rcListed reach)
    let renews = maybe False (\addr -> listedAt at addr key table) target
    proved <- provedWithin us (maybe (pure False) (dial renews) target)
    pure (if proved then target else Nothing)
  where
    at = floor now :: Word64
    dial renews addr = bracket (admit renews) release $ \admitted ->
        if admitted
            then relayProves (RelayEntry (rawHost addr) (fromIntegral port) key)
            else pure False
    admit renews = atomicModifyIORef' (rcChecks reach)
        (admitCheck (if renews then bounds else newcomerBounds bounds) at source)
    release admitted = when admitted $ atomicModifyIORef' (rcChecks reach)
        (\(Checks past running) -> (Checks past (delete source running), ()))

-- | Whether REACH lists this key at this address already.
listedAt :: Word64 -> ByteString -> ByteString -> Map.Map (Share, ByteString) (Double, HelperEntry) -> Bool
listedAt now addr key table = maybe False here (Map.lookup (FromReach, key) table)
  where
    here (until_, entry) = until_ > fromIntegral now && heAddress entry == addr

-- | A quarter of the checks at once and per minute is left to those who renew.
newcomerBounds :: CheckBounds -> CheckBounds
newcomerBounds b = b { cbAtOnce = most (cbAtOnce b), cbInAll = most (cbInAll b) }
  where
    most n = n - n `div` 4

admitCheck :: CheckBounds -> Word64 -> ByteString -> Checks -> (Checks, Bool)
admitCheck bounds now source (Checks past running)
    | roomForCheck bounds now recent running (== source) =
        (Checks ((now, source) : recent) (source : running), True)
    | otherwise = (Checks recent running, False)
  where
    keep = max (cbSourceSeconds bounds) (cbInAllSeconds bounds)
    recent = filter (\(t, _) -> now < t + keep) past

-- | List a helper until @until@.  Ended entries go.  From REACH one network
-- has at most 'networkMax' entries, and a full share loses one of the network
-- with most; a full share of the other kind loses any of its entries.
listHelper :: Reach -> Share -> Double -> Double -> HelperEntry -> IO ()
listHelper reach share now until_ entry = modifyMVar_ (rcListed reach) $ \table -> do
    let name = (share, heRelayKey entry)
        live = Map.filter ((> now) . fst) table
        others = [ (k, entryNetwork e) | (k, (_, e)) <- Map.toList live, fst k == share, k /= name ]
    gone <- randomSample 1 (evictable share (entryNetwork entry) others)
    pure (Map.insert name (until_, entry) (foldr Map.delete live gone))

-- | The network of an entry: an IPv4 \/16, an IPv6 \/32.
entryNetwork :: HelperEntry -> RelayNet
entryNetwork = relayNetwork (const Nothing) . rawHost . heAddress

-- | Of @others@ (name, network), those one of which goes for a new entry of
-- network @new@; none when there is room.
evictable :: Share -> RelayNet -> [(k, RelayNet)] -> [k]
evictable share new others
    | share == FromReach && length same >= networkMax = same
    | length others < shareMax = []
    | share == FromReach = [ k | (k, net) <- others, count net == most ]
    | otherwise = map fst others
  where
    same = [ k | (k, net) <- others, net == new ]
    count net = length (filter ((== net) . snd) others)
    most = maximum (map (count . snd) others)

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
