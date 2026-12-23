-- SPDX-License-Identifier: Apache-2.0
-- | Client self-announcement (owner decision D22-06,
-- doc/recovery/NODE-EXCHANGE.md section 3): an ordinary client may be a
-- findable DHT node, through a setting that is off by default.
--
-- A node is told only the client's DHT port.  It dials the source address
-- of the asking connection and no other (the client names no host), at a
-- port from 1024 to 65535 or the default DHT port, and lists the client
-- only when a Noise IK handshake there proves the same key.  The requester
-- must therefore own the address it came from, or share it (a NAT, proxy
-- or exit), and even then learns nothing about another node: "listed"
-- needs its own key, and every failure is answered at the same deadline.
-- Checks are bounded per source network, per node, in all and in flight.
-- A node that knows a public node lists no private, loopback or link-local
-- source, so a LAN address is never passed on to the Internet.
module UmbraVox.Network.DHT.SelfAnnounce
    ( -- * The listing node
      AnnounceLimits(..)
    , defaultAnnounceLimits
    , announcePortOk
    , Announcer
    , newAnnouncer
    , installDialBack
    , installNetworkOf
    , handleAnnounce
      -- * The announcing client
    , FindableStatus(..)
    , SelfAnnouncer
    , newSelfAnnouncer
    , setAnnounceGate
    , setAnnouncePort
    , announceStatus
    , announceRound
    , announcePeers
    , announceAgainSeconds
    , announceRetrySeconds
    ) where

import Control.Concurrent (MVar, newMVar, threadDelay, withMVar)
import Control.Exception (SomeException, finally, try)
import Control.Monad (filterM, unless, when)
import qualified Data.ByteString as BS
import Data.IORef
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.List (delete, intercalate)
import Data.Word (Word8, Word64)
import GHC.Clock (getMonotonicTimeNSec)
import Numeric (showHex)
import System.Timeout (timeout)

import UmbraVox.App.Defaults (defaultDHTPort)
import UmbraVox.Network.DHT.Lookup (SendRPC)
import UmbraVox.Network.DHT.Netgroup
    ( Netgroup, isLoopbackNetgroup, isPrivateNetgroup, netgroupOfAddress, netgroupOfHost )
import UmbraVox.Network.DHT.NodeExchange (addressHost, isDialable, randomSample)
import UmbraVox.Network.DHT.RoutingTable
    (InsertResult(..), RoutingTable(..), insertNode, isConnected, lookupNode)
import UmbraVox.Network.DHT.RPC (decodeObservedAddr, observedAddrV4)
import UmbraVox.Network.DHT.Stem (dialableNodes)
import UmbraVox.Network.DHT.Types

-- | The bounds of the checks (T01/T03 values for later review).
data AnnounceLimits = AnnounceLimits
    { alPerNetwork        :: !Int     -- ^ checks per source network per window
    , alNetworkWindow     :: !Word64  -- ^ seconds
    , alPerNode           :: !Word64  -- ^ seconds between checks of one node
    , alGlobal            :: !Int     -- ^ checks in all per window
    , alGlobalWindow      :: !Word64  -- ^ seconds
    , alInFlight          :: !Int     -- ^ checks at once
    , alListedPerNetwork  :: !Int     -- ^ announced nodes of one network in the table
    , alDeadlineUs        :: !Int     -- ^ a check's bound; a failure is answered then
    } deriving stock (Show, Eq)

defaultAnnounceLimits :: AnnounceLimits
defaultAnnounceLimits = AnnounceLimits
    { alPerNetwork = 6, alNetworkWindow = 600, alPerNode = 60, alGlobal = 30, alGlobalWindow = 60
    , alInFlight = 4, alListedPerNetwork = 2, alDeadlineUs = 3000000 }

-- | A port a node may be asked to dial: not a system port, except the
-- default DHT port.
announcePortOk :: Int -> Bool
announcePortOk p = (p >= 1024 && p <= 65535) || p == defaultDHTPort

-- | Checks made (time, source network, node), checks under way and the
-- nodes listed by announcement.
data Ledger = Ledger
    { ldChecks   :: ![(Word64, Netgroup, NodeId)]
    , ldInFlight :: ![(Netgroup, NodeId)]
    , ldListed   :: !(Map.Map NodeId Netgroup)
    }

data Announcer = Announcer
    { anLimits :: !AnnounceLimits
    , anDial   :: !(IORef (Maybe (DHTNode -> IO Bool)))
    , anLedger :: !(IORef Ledger)
    , anNetOf  :: !(IORef (DHTNode -> IO (Maybe Netgroup)))
    , anLock   :: !(MVar ())    -- ^ the cap's count and a listing, one at a time
    }

newAnnouncer :: AnnounceLimits -> IO Announcer
newAnnouncer limits = Announcer limits <$> newIORef Nothing <*> newIORef (Ledger [] [] Map.empty)
    <*> newIORef (netgroupOfHost . addressHost . dhtAddress) <*> newMVar ()

-- | How a node checks an address: a fresh handshake with that key.
installDialBack :: Announcer -> (DHTNode -> IO Bool) -> IO ()
installDialBack an = writeIORef (anDial an) . Just

-- | How a table node's network is found (by default, of an address literal
-- only).
installNetworkOf :: Announcer -> (DHTNode -> IO (Maybe Netgroup)) -> IO ()
installNetworkOf an = writeIORef (anNetOf an)

-- | Private, link-local or loopback: an address of no use outside.
isLocalNetwork :: Netgroup -> Bool
isLocalNetwork g = isPrivateNetgroup g || isLoopbackNetgroup g

-- | Whether a dialable node of a public network is in the table.
knowsPublicNode :: Announcer -> RoutingTable -> IO Bool
knowsPublicNode an rt = do
    netOf <- readIORef (anNetOf an)
    nets <- mapM netOf =<< dialableNodes rt
    pure (any (maybe False (not . isLocalNetwork)) nets)

-- | Answer an announcement of @key@ (the handshake's) from the observed
-- source address, for the DHT port the client names.
handleAnnounce
    :: Announcer -> RoutingTable
    -> Maybe BS.ByteString    -- ^ the authenticated sender key
    -> Maybe BS.ByteString    -- ^ the source address as the transport saw it
    -> Int                    -- ^ the port named
    -> Word64                 -- ^ now (POSIX seconds)
    -> IO AnnounceAnswer
handleAnnounce an rt mKey mObserved port now = do
    mDial <- readIORef (anDial an)
    case (mDial, mKey, mObserved >>= decodeObservedAddr) of
        (Just dial, Just key, Just (family, raw))
            | announcePortOk port, Just net <- netgroupOfAddress raw -> do
                nid <- deriveNodeId key
                let node = DHTNode nid key (hostPort family raw port) now Nothing
                ok <- isDialable node
                hidden <- if isLocalNetwork net then knowsPublicNode an rt else pure False
                admitted <- if ok && not hidden then admitCheck an rt net nid now else pure False
                if not admitted then pure AnnounceRefused
                    else checkAndList an rt dial net node
                        `finally` atomicModifyIORef' (anLedger an)
                            (\l -> (l { ldInFlight = delete (net, nid) (ldInFlight l) }, ()))
        _ -> pure AnnounceRefused

admit :: AnnounceLimits -> Netgroup -> NodeId -> Word64 -> Ledger -> (Ledger, Bool)
admit lim net nid now ledger
    | allowed = (pruned { ldChecks = (now, net, nid) : recent
                        , ldInFlight = (net, nid) : ldInFlight ledger }, True)
    | otherwise = (pruned, False)
  where
    within span' (t, _, _) = now < t + span'
    recent = filter (within (max (alNetworkWindow lim) (max (alGlobalWindow lim) (alPerNode lim)))) (ldChecks ledger)
    pruned = ledger { ldChecks = recent }
    allowed = length (ldInFlight ledger) < alInFlight lim
        && othersOfNetwork net nid ledger < alListedPerNetwork lim
        && length (filter (\c@(_, n, _) -> n == net && within (alNetworkWindow lim) c) recent) < alPerNetwork lim
        && length (filter (within (alGlobalWindow lim)) recent) < alGlobal lim
        && not (any (\c@(_, _, i) -> i == nid && within (alPerNode lim) c) recent)

-- | The nodes of a network listed or under check, @nid@ itself not counted.
othersOfNetwork :: Netgroup -> NodeId -> Ledger -> Int
othersOfNetwork net nid ledger = Set.size (Set.delete nid (Set.fromList (listed ++ underWay)))
  where
    listed = Map.keys (Map.filter (== net) (ldListed ledger))
    underWay = [ i | (g, i) <- ldInFlight ledger, g == net ]

-- | Admit a check within every bound, the cap of announced nodes per
-- network included; forgets listed nodes no longer in the table.
admitCheck :: Announcer -> RoutingTable -> Netgroup -> NodeId -> Word64 -> IO Bool
admitCheck an rt net nid now = withMVar (anLock an) $ \_ -> do
    listed <- ldListed <$> readIORef (anLedger an)
    gone <- filterM (fmap (maybe True (const False)) . lookupNode rt) (Map.keys listed)
    atomicModifyIORef' (anLedger an) $ \l ->
        admit (anLimits an) net nid now l { ldListed = foldr Map.delete (ldListed l) gone }

-- | Dial back and list; a failure is answered at the deadline, so its kind
-- (refused, silent, another node) cannot be told from the time.
checkAndList
    :: Announcer -> RoutingTable -> (DHTNode -> IO Bool) -> Netgroup -> DHTNode -> IO AnnounceAnswer
checkAndList an rt dial net node = do
    let deadline = alDeadlineUs (anLimits an)
    start <- getMonotonicTimeNSec
    r <- timeout deadline (try (dial node))
    case r :: Maybe (Either SomeException Bool) of
        Just (Right True) -> do
            listed <- withMVar (anLock an) $ \_ -> do
                res <- insertNode rt node
                let kept = res == Inserted || res == Updated
                when kept $ atomicModifyIORef' (anLedger an)
                    (\l -> (l { ldListed = Map.insert (dhtNodeId node) net (ldListed l) }, ()))
                pure kept
            pure (if listed then AnnounceListed else AnnounceRefused)
        _ -> do
            end <- getMonotonicTimeNSec
            let spent = fromIntegral ((end - start) `div` 1000)
            threadDelay (max 0 (deadline - spent))
            pure AnnounceUnreachable

-- | @a.b.c.d:port@ or @[v6]:port@.
hostPort :: Word8 -> BS.ByteString -> Int -> String
hostPort family raw port
    | BS.length raw == 16, BS.take 12 raw == BS.replicate 10 0 <> BS.pack [0xff, 0xff] =
        hostPort observedAddrV4 (BS.drop 12 raw) port
    | family == observedAddrV4 = intercalate "." (map show (BS.unpack raw)) ++ ":" ++ show port
    | otherwise = "[" ++ drop 1 (concatMap (\w -> ':' : showHex w "") (words16 raw)) ++ "]:" ++ show port
  where
    words16 s
        | BS.length s < 2 = []
        | otherwise = (fromIntegral (BS.index s 0) * 256 + fromIntegral (BS.index s 1) :: Int)
            : words16 (BS.drop 2 s)

------------------------------------------------------------------------
-- The announcing client
------------------------------------------------------------------------

-- | What is really so.
data FindableStatus
    = FindableOff                 -- ^ not announcing (the setting, or not in effect)
    | FindableWaiting             -- ^ on, no node has listed or refused the port yet
    | FindableUnreachable         -- ^ nodes could not reach the port
    | FindableSince !Word64       -- ^ listed, since this time (POSIX seconds)
    deriving stock (Eq, Show)

data SelfAnnouncer = SelfAnnouncer
    { saGate   :: !(IORef (IO Bool))
    , saPort   :: !(IORef Int)
    , saLast   :: !(IORef (Maybe Word64))
    , saStatus :: !(IORef FindableStatus)
    }

-- | Off until a gate is installed.
newSelfAnnouncer :: IO SelfAnnouncer
newSelfAnnouncer = SelfAnnouncer <$> newIORef (pure False) <*> newIORef 0
    <*> newIORef Nothing <*> newIORef FindableOff

-- | Asked before every round: the setting and everything that stops it.
setAnnounceGate :: SelfAnnouncer -> IO Bool -> IO ()
setAnnounceGate sa gate = writeIORef (saGate sa) gate

setAnnouncePort :: SelfAnnouncer -> Int -> IO ()
setAnnouncePort sa = writeIORef (saPort sa)

announceStatus :: SelfAnnouncer -> IO FindableStatus
announceStatus = readIORef . saStatus

-- | Nodes asked per round.
announcePeers :: Int
announcePeers = 3

-- | Seconds between rounds once listed, and while not.
announceAgainSeconds, announceRetrySeconds :: Word64
announceAgainSeconds = 900
announceRetrySeconds = 150

-- | When due, ask up to 'announcePeers' random nodes that have answered us
-- to check our DHT port and list us.
announceRound :: SelfAnnouncer -> RoutingTable -> SendRPC -> Word64 -> IO ()
announceRound sa rt send now = do
    wanted <- readIORef (saGate sa) >>= id
    if not wanted
        then writeIORef (saStatus sa) FindableOff >> writeIORef (saLast sa) Nothing
        else do
            status <- readIORef (saStatus sa)
            lastRound <- readIORef (saLast sa)
            unless (notDue status lastRound) (askRound sa rt send now status)
  where
    notDue status = maybe False (\t -> now < t + every status)
    every (FindableSince _) = announceAgainSeconds
    every _ = announceRetrySeconds

-- | Ask the peers; 'Waiting' with none to ask, and the round stays due.
askRound :: SelfAnnouncer -> RoutingTable -> SendRPC -> Word64 -> FindableStatus -> IO ()
askRound sa rt send now status = do
    buckets <- readIORef (rtBuckets rt)
    known <- filterM isDialable (concatMap kbEntries buckets)
    connected <- filterM (isConnected rt . dhtNodeId) known
    peers <- randomSample announcePeers connected
    if null peers then writeIORef (saStatus sa) FindableWaiting else do
        writeIORef (saLast sa) (Just now)
        port <- readIORef (saPort sa)
        answers <- mapM (ask port) peers
        -- Switched off while asking: the answers say nothing.
        still <- readIORef (saGate sa) >>= id
        writeIORef (saStatus sa) (if still then combine status answers else FindableOff)
  where
    ask port peer = do
        r <- try (send peer (AnnounceSelf (rtSelf rt) port))
        pure $ case r :: Either SomeException (Maybe DHTMessage) of
            Right (Just (AnnounceSelfReply _ a)) -> Just a
            _ -> Nothing
    combine old answers
        -- Nobody answered: an earlier listing is no longer known to hold.
        | all (== Nothing) answers = FindableWaiting
        | Just AnnounceListed `elem` answers = case old of
            FindableSince _ -> old
            _ -> FindableSince now
        | Just AnnounceUnreachable `elem` answers = FindableUnreachable
        | otherwise = case old of
            FindableSince _ -> old
            _ -> FindableWaiting
