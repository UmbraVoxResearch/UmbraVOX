-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
-- | Live relay server (protocol 2).
--
-- For REACH it dials the source address of the asking connection
-- ("UmbraVox.Network.LiveRelay.Reach").  The one address a client may name is
-- that of another relay (EXTEND, "UmbraVox.Network.LiveRelay.Extend"): public
-- only, and it forwards there only after that relay proved the named key.  It
-- stores no data of a client (PUBLISH: a record goes to the stem of the
-- relay's own DHT node, D22-08) and logs no addresses.  A client parks one connection with a
-- list of rendezvous ids (PARK).  Another joins one of them (CONNECT); the
-- relay tells the parked side (INCOMING), which opens a second connection
-- (ACCEPT), and the relay forwards DATA between the two until either side
-- closes or a limit ends the circuit.  Protocol:
-- "UmbraVox.Network.LiveRelay.Protocol"; the joining:
-- "UmbraVox.Network.LiveRelay.Meeting"; design and limits:
-- @doc/recovery/LIVE-RELAY.md@.
--
-- Anyone may park; joining needs only the id, accepting only the token.
--
-- A connection is read and closed by its own thread only.  Other threads end
-- it by shutting it down: a socket closed under its reader can have its
-- descriptor number reused.  One table holds the open connections, and one
-- sweeper thread ends those past their deadline or idle limit.
--
-- A relay with a day or a total pace limit counts and paces every byte of
-- every connection, handshake included; it waits after reading, never before
-- sending.
module UmbraVox.Network.LiveRelay.Server
    ( RelayLimits(..)
    , defaultRelayLimits
    , homeRelayLimits
    , RelayServer
    , newRelayServer
    , setRelayDHT
    , setRelayClock
    , setReachRule
    , setExtendRule
    , setOwnAddresses
    , relayTransitCounts
    , listRelayHelper
    , unlistRelayHelper
    , relayServerKey
    , serveRelayConnection
    , relayCounts
    , relayParkedIds
    , relayHelpedToday
    , relayPlaces
    , relayThreads
    , relayCloseReasons
      -- * Listening service
    , RelayService
    , startRelayService
    , stopRelayService
    , relayServicePort
    ) where

import Control.Concurrent (ThreadId, forkIO, forkIOWithUnmask, killThread)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.STM
import Control.Exception (SomeException, finally, mask, mask_, try)
import Control.Monad (unless, void, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (nub)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word16, Word64)
import GHC.Clock (getMonotonicTime)
#ifndef mingw32_HOST_OS
import Data.Int (Int32)
import System.Posix.Resource
    ( Resource(..), ResourceLimit(..), ResourceLimits(..), getResourceLimit, setResourceLimit )
#endif
import System.Timeout (timeout)

import UmbraVox.Crypto.Generated.FFI.HMAC (hmacSHA256)
import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Network.DHT (DHTState(..), clientRecord, publishForClient)
import UmbraVox.Network.DHT.Stem (admitSource, stemNow)
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..))
import UmbraVox.Network.DialBack (CheckBounds(..), rawHost)
import UmbraVox.Network.LiveRelay.Circuit (circuitOf)
import UmbraVox.Network.LiveRelay.Extend
import UmbraVox.Network.LiveRelay.Meeting
import UmbraVox.Network.LiveRelay.Places
import UmbraVox.Network.LiveRelay.Protocol
import UmbraVox.Network.LiveRelay.Reach
import UmbraVox.Network.LiveRelay.Spend
import UmbraVox.Network.Noise (noiseHandshakeResponderWith)
import UmbraVox.Network.Transport (TCPListener, accept, close, closeListener, listenOnBacklog)
import UmbraVox.Network.TransportClass
    ( AnyTransport(..), TransportHandle(..), anyClose, anyInfo, anyLocalAddress, anyPeerAddress
    , anyRecv, anyRefuse, anySend, anyShutdown )

-- | Limits of one relay.  Every limit closes or refuses; none is advisory.
data RelayLimits = RelayLimits
    { rlPlaces              :: !PlaceLimits
      -- ^ open connections, in all and per source address
    , rlFirstMessageSeconds :: !Int  -- ^ handshake and first message
    , rlParkedSilentSeconds :: !Int  -- ^ parked connection without a message
    , rlJoinWaitSeconds     :: !Int  -- ^ a join waiting for its ACCEPT
    , rlAcceptSeconds       :: !Int  -- ^ sending CONNECTED to both sides
    , rlIncomingMillis      :: !Int  -- ^ a parked connection taking INCOMING
    , rlHelpersSeconds      :: !Int  -- ^ between two HELPERS of a connection
    , rlCircuitBytes        :: !Int  -- ^ DATA bytes per circuit, both ways
    , rlCircuitSeconds      :: !Int  -- ^ circuit lifetime
    , rlIdleSeconds         :: !Int  -- ^ circuit without DATA
    , rlPublishPerSource    :: !Int
      -- ^ records published for one source address in 60 s ('admitSource')
    , rlPublishTotal        :: !Int  -- ^ and for all clients together
    , rlReach               :: !CheckBounds  -- ^ REACH checks
    , rlReachDeadlineUs     :: !Int  -- ^ a check's bound; every failure is answered then
    , rlHelperEntrySeconds  :: !Int  -- ^ how long a learnt helper is listed
    , rlParkedTotal         :: !Int  -- ^ parked connections
    , rlCircuitsTotal       :: !Int  -- ^ open circuits
    , rlCircuitPace         :: !(Maybe Pace)  -- ^ DATA of one circuit, both ways
    , rlTotalPace           :: !(Maybe Pace)  -- ^ all bytes of all connections, in and out
    , rlDayBytes            :: !DayBytes      -- ^ all bytes a day, in and out
    , rlControlPace         :: !Pace
      -- ^ messages of one parked connection ('messagesAMinute'); over it: closed
    , rlHandshakePace       :: !(Maybe Pace)
      -- ^ new connections of one source ('messagesAMinute'); over it: refused
    , rlHomeRules           :: !Bool
      -- ^ IPv6 sources count by \/48; one source has at most a quarter of the
      -- parked places and circuits; the last tenth of the day is kept for
      -- connections already parked
    , rlSpareDescriptors    :: !Int
      -- ^ open files left for the rest of the process
    , rlExtendsTotal        :: !Int  -- ^ circuits to a second relay, being opened or open
    , rlExtendsPerSource    :: !Int
    , rlExtendsPerTarget    :: !Int  -- ^ of one source to one target network
    , rlExtendPace          :: !Pace -- ^ EXTEND of one source ('messagesAMinute')
    , rlExtendDeadlineUs    :: !Int  -- ^ every failure behind this relay is answered then
    , rlTransitTotal        :: !Int  -- ^ TRANSIT circuits from other relays
    , rlTransitPerRelay     :: !Int  -- ^ of one relay address (IPv4, IPv6 \/48)
    } deriving stock (Eq, Show)

-- | Defaults for text chat (doc/recovery/LIVE-RELAY.md, "Limits").
defaultRelayLimits :: RelayLimits
defaultRelayLimits = RelayLimits
    { rlPlaces              = PlaceLimits
        { plBaseTotal = 1024, plBasePerAddress = 32
        , plSurplusTotal = 512, plSurplusPerAddress = 224
        , plHandshakeReserve = 8 }
    , rlFirstMessageSeconds = 10
    , rlParkedSilentSeconds = 180
    , rlJoinWaitSeconds     = 8
    , rlAcceptSeconds       = 8
    , rlIncomingMillis      = 2000
    , rlHelpersSeconds      = 60
    , rlCircuitBytes        = 64 * 1024 * 1024
    , rlCircuitSeconds      = 24 * 3600
    , rlIdleSeconds         = 2 * 3600
    , rlPublishPerSource    = 64
    , rlPublishTotal        = 100
    , rlReach               = CheckBounds
        { cbSourceAtOnce = 1, cbPerSource = 3, cbSourceSeconds = 3600
        , cbAtOnce = 4, cbInAll = 30, cbInAllSeconds = 60 }
    , rlReachDeadlineUs     = 5 * 1000000
    , rlHelperEntrySeconds  = 75 * 60
    , rlParkedTotal         = maxBound
    , rlCircuitsTotal       = maxBound
    , rlCircuitPace         = Nothing
    , rlTotalPace           = Nothing
    , rlDayBytes            = unlimitedDay
    , rlControlPace         = messagesAMinute 30 30
    , rlHandshakePace       = Nothing
    , rlHomeRules           = False
    , rlSpareDescriptors    = spareDescriptors
    , rlExtendsTotal        = 256
    , rlExtendsPerSource    = 24
    , rlExtendsPerTarget    = 8
    , rlExtendPace          = messagesAMinute 30 30
    , rlExtendDeadlineUs    = 8 * 1000000
    , rlTransitTotal        = 256
    , rlTransitPerRelay     = 64
    }

-- | What one message or connection costs in a pace of 'messagesAMinute'.
eventCost :: Int
eventCost = 60

-- | A pace of @burst@ events at once and then @rate@ a minute.
messagesAMinute :: Int -> Int -> Pace
messagesAMinute burst rate = Pace rate (burst * eventCost)

-- | The limits of a helper on a home line: starting values, to be measured.
homeRelayLimits :: RelayLimits
homeRelayLimits = defaultRelayLimits
    { rlPlaces              = PlaceLimits
        { plBaseTotal = 96, plBasePerAddress = 12
        , plSurplusTotal = 32, plSurplusPerAddress = 20
        , plHandshakeReserve = 4 }
    , rlCircuitBytes        = 32 * 1024 * 1024
    , rlPublishPerSource    = 0
    , rlPublishTotal        = 0
    , rlParkedTotal         = 64
    , rlCircuitsTotal       = 32
    , rlCircuitPace         = Just (Pace (16 * 1024) (256 * 1024))
    -- In and out: what is passed on gets half, 128 KiB a second.
    , rlTotalPace           = Just (Pace (256 * 1024) (512 * 1024))
    , rlDayBytes            = DayBytes (1024 * 1024 * 1024) (100 * 1024 * 1024)
    -- A household behind one address may restart several apps at once.
    , rlHandshakePace       = Just (messagesAMinute 60 30)
    , rlHomeRules           = True
    -- The helper process has little else open; 256 is a common limit.
    , rlSpareDescriptors    = 64
    , rlExtendsTotal        = 16
    , rlExtendsPerSource    = 6
    , rlExtendsPerTarget    = 4
    , rlExtendPace          = messagesAMinute 10 10
    , rlTransitTotal        = 32
    , rlTransitPerRelay     = 16
    }

-- | Bound on publishing one record: below the client's answer bound.
publishBoundUs :: Int
publishBoundUs = 8 * 1000000

-- | Longest 'stopRelayService' waits for the threads to end.
stopBoundUs :: Int
stopBoundUs = 10 * 1000000

-- | Connections the listening socket queues.
relayBacklog :: Int
relayBacklog = 128

-- | What the sweeper knows of one open connection; times are monotonic
-- seconds.
data Conn = Conn
    { cnShutdown :: !(IO ())
    , cnDeadline :: !(IORef (Maybe Double))
    , cnIdle     :: !(IORef (Maybe (Double, IORef Double)))
      -- ^ longest silence, and when something was last heard
    }

-- | The two sides of one circuit share these.
data Link = Link
    { lkBudget   :: !(IORef Int)     -- ^ DATA bytes left, both directions
    , lkLastSeen :: !(IORef Double)  -- ^ time of the last DATA, either way
    , lkBucket   :: !(IORef Bucket)  -- ^ the circuit's pace
    }

-- | A connection as the meeting tables hold it.
data Peer = Peer
    { prConn    :: !Conn
    , prChannel :: !Channel
    , prLink    :: !(Maybe Link)  -- ^ set on the acceptor handed to a joiner
    , prSource  :: !ByteString    -- ^ keyed tag of 'sourceName', for limits
    }

data RelayServer = RelayServer
    { rsIdentity  :: !DHTNodeIdentity
    , rsLimits    :: !RelayLimits
    , rsHelpers   :: !(IO [HelperEntry])
    , rsMeeting   :: !(Meeting Peer)
    , rsOpen      :: !(TVar (Map.Map Int Conn))
    , rsNextConn  :: !(TVar Int)
    , rsSweeping  :: !(TVar Bool)
    , rsStopped   :: !(TVar Bool)
    , rsThreads   :: !(TVar Int)     -- ^ serving threads of the service
    , rsParkers   :: !(TVar Int)
    , rsPlaces    :: !(TVar Places)
    , rsCircuits  :: !(TVar Int)
    , rsCloses    :: !(TVar (Map.Map String Int))
      -- ^ connections the relay closed without an answer, by reason
    , rsDHT       :: !(IORef (IO (Maybe DHTState)))
      -- ^ this relay's running DHT node, when it has one ('setRelayDHT')
    , rsTagSecret :: !ByteString
      -- ^ keys the source tags; made at each start, never stored or logged
    , rsReach     :: !Reach
    , rsClock     :: !(IORef (IO Double))  -- ^ seconds, for REACH and spending
    , rsPace      :: !(IORef Bucket)       -- ^ the pace of all circuits
    , rsDay       :: !(IORef DayUse)
    , rsHelped    :: !(IORef (Word64, Int))  -- ^ (day, circuits opened in it)
    , rsShakes    :: !(IORef (Map.Map ByteString Bucket))  -- ^ handshake pace by source
    , rsParkedBy  :: !(TVar (Map.Map ByteString Int))  -- ^ parked connections by source
    , rsCircuitsBy :: !(TVar (Map.Map ByteString Int))  -- ^ open circuits by source
    , rsExtends    :: !(TVar Slots)   -- ^ by source, and by source and target
    , rsTransits   :: !(TVar Slots)   -- ^ by relay address
    , rsExtendPace :: !(IORef (Map.Map ByteString Bucket))
    , rsExtendRule :: !(IORef ExtendRule)
    , rsOwn        :: !(IORef (IO [ByteString]))  -- ^ this computer's public addresses
    }

-- | A relay.  @helpers@ lists the other relays HELPERS may name.
newRelayServer :: DHTNodeIdentity -> RelayLimits -> IO [HelperEntry] -> IO RelayServer
newRelayServer ident limits0 helpers = do
    -- 'fitPlaces' leaves 'spareDescriptors'; the difference goes with the dials.
    let other = cbAtOnce (rlReach limits0) + rlSpareDescriptors limits0 - spareDescriptors
    places <- fitDescriptors other (rlPlaces limits0)
    let limits = limits0 { rlPlaces = places }
    RelayServer ident limits helpers <$> atomically newMeeting
        <*> newTVarIO Map.empty <*> newTVarIO 0 <*> newTVarIO False <*> newTVarIO False
        <*> newTVarIO 0 <*> newTVarIO 0 <*> newTVarIO noPlaces <*> newTVarIO 0
        <*> newTVarIO Map.empty <*> newIORef (pure Nothing) <*> randomBytes 32
        <*> newReach <*> newIORef getMonotonicTime <*> newIORef Nothing <*> newIORef noDayUse
        <*> newIORef (0, 0) <*> newIORef Map.empty <*> newTVarIO Map.empty <*> newTVarIO Map.empty
        <*> newTVarIO noSlots <*> newTVarIO noSlots <*> newIORef Map.empty
        <*> newIORef defaultExtendRule <*> newIORef (pure [])

-- | Say where this relay's DHT node is, asked at each publication; without
-- one (the default) every publication is refused.
setRelayDHT :: RelayServer -> IO (Maybe DHTState) -> IO ()
setRelayDHT rs = writeIORef (rsDHT rs)

-- | Replace the clock of REACH and spending (tests).
setRelayClock :: RelayServer -> IO Double -> IO ()
setRelayClock rs = writeIORef (rsClock rs)

-- | Replace which addresses REACH dials ('publicAddress'; tests only).
setReachRule :: RelayServer -> (ByteString -> Bool) -> IO ()
setReachRule = setAddressRule . rsReach

-- | Replace which addresses EXTEND dials ('defaultExtendRule'; tests only).
setExtendRule :: RelayServer -> ExtendRule -> IO ()
setExtendRule rs = writeIORef (rsExtendRule rs)

-- | Say which addresses are this computer's own, asked at each EXTEND; behind
-- a router the connection itself does not show them.
setOwnAddresses :: RelayServer -> IO [ByteString] -> IO ()
setOwnAddresses rs = writeIORef (rsOwn rs)

-- | (circuits to a second relay, circuits from other relays), for tests and status.
relayTransitCounts :: RelayServer -> IO (Int, Int)
relayTransitCounts rs = atomically
    ((,) <$> (slotsTaken <$> readTVar (rsExtends rs)) <*> (slotsTaken <$> readTVar (rsTransits rs)))

-- | List a helper learnt from another relay, or through REACH.
listRelayHelper :: RelayServer -> Share -> HelperEntry -> IO ()
listRelayHelper rs share entry = do
    now <- relayNow rs
    let ends = now + fromIntegral (rlHelperEntrySeconds (rsLimits rs))
    listHelper (rsReach rs) share now ends entry

-- | End an entry of 'listRelayHelper' now.
unlistRelayHelper :: RelayServer -> Share -> ByteString -> IO ()
unlistRelayHelper rs = unlistHelper (rsReach rs)

relayNow :: RelayServer -> IO Double
relayNow rs = readIORef (rsClock rs) >>= id

sourceTag :: RelayServer -> String -> IO ByteString
sourceTag rs = hmacSHA256 (rsTagSecret rs) . C8.pack

-- | What a connection's source is counted under.
sourceName :: RelayLimits -> String -> String
sourceName lim
    | rlHomeRules lim = publishSource
    | otherwise = addressKey

-- | Most of @total@ that one source may hold.
sourceShare :: RelayLimits -> Int -> Int
sourceShare lim total
    | rlHomeRules lim = max 1 (total `div` 4)
    | otherwise = maxBound

underShare :: Int -> Map.Map ByteString Int -> ByteString -> Bool
underShare most held src = Map.findWithDefault 0 src held < most

holdOne, dropOne :: ByteString -> Map.Map ByteString Int -> Map.Map ByteString Int
holdOne src = Map.insertWith (+) src 1
dropOne = Map.update (\c -> if c <= 1 then Nothing else Just (c - 1))

-- | The day's bytes open to new connections and DATA: under the home rules
-- the last tenth is left out, for connections already parked.
openDay :: RelayLimits -> DayBytes
openDay lim
    | rlHomeRules lim && dbAll day /= maxBound = day { dbAll = dbAll day - dbAll day `div` 10 }
    | otherwise = day
  where
    day = rlDayBytes lim

------------------------------------------------------------------------
-- Counting and pacing every byte
------------------------------------------------------------------------

-- | A connection of a limited relay.
data Metered = Metered
    { mtRelay  :: !RelayServer
    , mtSource :: !ByteString
    , mtInner  :: !AnyTransport
    }

instance TransportHandle Metered where
    thSend m bytes = charge m (BS.length bytes) >> anySend (mtInner m) bytes
    thRecv m n = do
        bytes <- anyRecv (mtInner m) n
        owed <- charge m (BS.length bytes)
        pause (mtRelay m) owed
        pure bytes
    thClose = anyClose . mtInner
    thShutdown = anyShutdown . mtInner
    thInfo = anyInfo . mtInner
    thPeerAddress = anyPeerAddress . mtInner
    thLocalAddress = anyLocalAddress . mtInner

-- | Count @n@ bytes; the seconds the total pace asks to wait.
charge :: Metered -> Int -> IO Double
charge m n = do
    let rs = mtRelay m
        lim = rsLimits rs
    now <- relayNow rs
    atomicModifyIORef' (rsDay rs) (\d -> (fst (useBytes (rlDayBytes lim) now [mtSource m] n d), ()))
    paced (rlTotalPace lim) (rsPace rs) now n

metered :: RelayServer -> ByteString -> AnyTransport -> AnyTransport
metered rs source t
    | rlDayBytes lim /= unlimitedDay || isJust (rlTotalPace lim) = AnyTransport (Metered rs source t)
    | otherwise = t
  where
    lim = rsLimits rs

-- | Keep the places within the process's descriptors: raise the soft
-- limit (at most to the hard limit and to what the places need), then
-- reduce the pools to what fits.  Out of descriptors, a listener stops
-- accepting (the accept thread of "UmbraVox.Network.Transport" ends), so
-- the places must run out first.
fitDescriptors :: Int -> PlaceLimits -> IO PlaceLimits
#ifndef mingw32_HOST_OS
fitDescriptors dials lim = do
    cur <- getResourceLimit ResourceOpenFiles
    -- The relay holds accepted connections, counted by the places, and one
    -- outgoing connection for each REACH check under way.
    let want = fromIntegral (plBaseTotal lim + plSurplusTotal lim + spareDescriptors + dials)
        capped = case hardLimit cur of
            ResourceLimit h -> min h want
            _ -> want
    case softLimit cur of
        ResourceLimit s | s < capped -> void (try (setResourceLimit ResourceOpenFiles
            cur { softLimit = ResourceLimit capped }) :: IO (Either SomeException ()))
        _ -> pure ()
    now' <- getResourceLimit ResourceOpenFiles
    pure $ case softLimit now' of
        ResourceLimit s ->
            fitPlaces (fromIntegral (min s (fromIntegral (maxBound :: Int32))) - dials) lim
        _ -> lim
#else
fitDescriptors _ = pure
#endif

-- | The relay's static public key (the key of its entry).
relayServerKey :: RelayServer -> ByteString
relayServerKey = niPublic . rsIdentity

-- | (parked connections, open circuits), for tests and status.
relayCounts :: RelayServer -> IO (Int, Int)
relayCounts rs = atomically ((,) <$> readTVar (rsParkers rs) <*> readTVar (rsCircuits rs))

-- | Ids parked at the relay, for tests and status.
relayParkedIds :: RelayServer -> IO Int
relayParkedIds rs = atomically (fst <$> meetingCounts (rsMeeting rs))

-- | (base places taken, surplus places taken), for tests and status.
relayPlaces :: RelayServer -> IO (Int, Int)
relayPlaces rs = poolCounts <$> readTVarIO (rsPlaces rs)

-- | Circuits opened today (by the relay's clock), for the helper's report.
relayHelpedToday :: RelayServer -> IO Int
relayHelpedToday rs = do
    today <- relayDay rs
    (day, n) <- readIORef (rsHelped rs)
    pure (if day == today then n else 0)

noteHelped :: RelayServer -> IO ()
noteHelped rs = do
    today <- relayDay rs
    atomicModifyIORef' (rsHelped rs) (\(day, n) -> ((today, if day == today then n + 1 else 1), ()))

relayDay :: RelayServer -> IO Word64
relayDay rs = floor . (/ 86400) <$> relayNow rs

-- | Threads the relay runs: serving ones of the service and the sweeper.
relayThreads :: RelayServer -> IO Int
relayThreads rs = atomically $ do
    serving <- readTVar (rsThreads rs)
    sweeping <- readTVar (rsSweeping rs)
    pure (serving + fromEnum sweeping)

-- | How many connections the relay closed without an answer, by reason
-- (for tests and status, never with an address).
relayCloseReasons :: RelayServer -> IO (Map.Map String Int)
relayCloseReasons = readTVarIO . rsCloses

noteClose :: RelayServer -> String -> IO ()
noteClose rs why = atomically (modifyTVar' (rsCloses rs) (Map.insertWith (+) why 1))

------------------------------------------------------------------------
-- The table of open connections and its sweeper
------------------------------------------------------------------------

-- | Enter a connection with its first-message deadline; 'Nothing' once the
-- relay is stopping.  The first entry starts the sweeper, which ends when the
-- table is empty.
register :: RelayServer -> IO () -> IO (Maybe (Int, Conn))
register rs shut = do
    deadline <- after (rlFirstMessageSeconds (rsLimits rs))
    conn <- Conn shut <$> newIORef (Just deadline) <*> newIORef Nothing
    mask_ $ do
        entered <- atomically (enter rs conn)
        case entered of
            Nothing -> pure Nothing
            Just (key, start) -> do
                when start (void (forkIOWithUnmask (\unmask -> unmask (sweeper rs))))
                pure (Just (key, conn))

-- | (the entry's key, whether a sweeper is to be started).
enter :: RelayServer -> Conn -> STM (Maybe (Int, Bool))
enter rs conn = readTVar (rsStopped rs) >>= \case
    True -> pure Nothing
    False -> do
        key <- readTVar (rsNextConn rs)
        writeTVar (rsNextConn rs) (key + 1)
        modifyTVar' (rsOpen rs) (Map.insert key conn)
        sweeping <- readTVar (rsSweeping rs)
        writeTVar (rsSweeping rs) True
        pure (Just (key, not sweeping))

after :: Int -> IO Double
after seconds = (+ fromIntegral seconds) <$> getMonotonicTime

setDeadline :: Conn -> Int -> IO ()
setDeadline conn seconds = after seconds >>= writeIORef (cnDeadline conn) . Just

-- | Once a second, until no connection is open.
sweeper :: RelayServer -> IO ()
sweeper rs = do
    tick <- registerDelay 1000000
    done <- atomically $
        (do open <- readTVar (rsOpen rs)
            unless (Map.null open) retry
            writeTVar (rsSweeping rs) False
            pure True)
        `orElse` (readTVar tick >>= check >> pure False)
    unless done $ do
        open <- readTVarIO (rsOpen rs)
        t <- getMonotonicTime
        mapM_ (sweep rs t) (Map.elems open)
        sweeper rs

-- | Shut a connection down that is past its deadline or idle limit, once.
sweep :: RelayServer -> Double -> Conn -> IO ()
sweep rs t conn = do
    late <- maybe False (t >) <$> readIORef (cnDeadline conn)
    silent <- readIORef (cnIdle conn) >>= \case
        Nothing -> pure False
        Just (limit, seen) -> (\s -> t - s > limit) <$> readIORef seen
    when (late || silent) $ do
        writeIORef (cnDeadline conn) Nothing
        writeIORef (cnIdle conn) Nothing
        noteClose rs (if late then "deadline" else "idle")
        shutConn conn

shutConn :: Conn -> IO ()
shutConn conn = void (try (cnShutdown conn) :: IO (Either SomeException ()))

------------------------------------------------------------------------
-- One connection
------------------------------------------------------------------------

-- | Serve one accepted connection under the connection limits; closes it
-- on every exit path.  The source address is used for the limits only and
-- never logged.
serveRelayConnection :: RelayServer -> AnyTransport -> IO ()
serveRelayConnection rs t = do
    let addr = sourceName (rsLimits rs) (anyInfo t)
    source <- sourceTag rs addr
    turnAway rs source >>= \case
        Just why -> noteClose rs why >> anyRefuse t
        Nothing -> placed rs addr source t

-- | Why a new connection of @source@ is not taken, before any handshake.
turnAway :: RelayServer -> ByteString -> IO (Maybe String)
turnAway rs source = do
    now <- relayNow rs
    day <- dayState (openDay (rsLimits rs)) now source <$> readIORef (rsDay rs)
    if day == Stopped then pure (Just "day spent") else do
        room <- maybe (pure True) (paceRoom (rsShakes rs) now source) (rlHandshakePace (rsLimits rs))
        pure (if room then Nothing else Just "too many handshakes")

-- | One more event of @source@ in a pace of 'messagesAMinute'.
paceRoom :: IORef (Map.Map ByteString Bucket) -> Double -> ByteString -> Pace -> IO Bool
paceRoom table now source pace = atomicModifyIORef' table $ \held ->
    let (bucket, wait) = takeBytes pace now eventCost (Map.findWithDefault Nothing source held)
    in if wait > 0 then (held, False) else (Map.insert source bucket (forgetFull now held), True)

-- | Sources silent for two minutes have their whole burst again: forget them
-- once the table is large.
forgetFull :: Double -> Map.Map ByteString Bucket -> Map.Map ByteString Bucket
forgetFull now held
    | Map.size held < 1024 = held
    | otherwise = Map.filter (maybe False (\(_, at) -> now - at < 120)) held

placed :: RelayServer -> String -> ByteString -> AnyTransport -> IO ()
placed rs addr source t = do
    let lim = rlPlaces (rsLimits rs)
    admitted <- atomically $ do
        m <- takePlace lim addr <$> readTVar (rsPlaces rs)
        maybe (pure False) (\ps -> writeTVar (rsPlaces rs) ps >> pure True) m
    if not admitted
        then noteClose rs "over the connection limits" >> anyRefuse t
        else do
            placeVar <- newTVarIO Unidentified
            -- Called once, when the connection is parked or joined.
            let identified = atomically $ do
                    (place, ps) <- identifyPlace lim addr <$> readTVar (rsPlaces rs)
                    writeTVar (rsPlaces rs) ps
                    writeTVar placeVar place
            let serve = dispatch rs identified
                from = sourceName (rsLimits rs) (anyInfo t)
            admittedConnection rs (metered rs source t) from serve `finally` atomically (do
                place <- readTVar placeVar
                modifyTVar' (rsPlaces rs) (releasePlace addr place))

-- | What a connection does with its first message.
type Serve = Peer -> AnyTransport -> ByteString -> FirstMessage -> IO ()

-- | @from@ is the source name its limits count under.
admittedConnection :: RelayServer -> AnyTransport -> String -> Serve -> IO ()
admittedConnection rs t from serve = mask $ \restore -> do
    entry <- register rs (anyShutdown t)
    case entry of
        Nothing -> anyRefuse t
        Just (key, conn) -> restore (guarded conn)
            `finally` (closeQuietly `finally` atomically (modifyTVar' (rsOpen rs) (Map.delete key)))
  where
    closeQuietly = void (try (anyClose t) :: IO (Either SomeException ()))
    guarded conn = do
        r <- try (session rs conn t from serve)
        case r of
            Left (e :: SomeException) ->
                noteClose rs ("exception: " ++ takeWhile (/= '\n') (show e))
            Right () -> pure ()

-- | Handshake and first message, then what it asks for.
session :: RelayServer -> Conn -> AnyTransport -> String -> Serve -> IO ()
session rs conn t from serve = do
    let ident = rsIdentity rs
    mHs <- noiseHandshakeResponderWith relayPrologue (niSecret ident) (niPublic ident) t
    case mHs of
        Nothing -> noteClose rs "handshake failed"
        Just (ns, key) -> do
            ch <- newChannel t ns
            me <- Peer conn ch Nothing <$> sourceTag rs from
            (recvFirstMsg ch >>= \case
                Nothing -> noteClose rs "first message unreadable"
                Just first -> serve me t key first)
                `finally` closeChannel ch

dispatch :: RelayServer -> IO () -> Serve
dispatch rs identified me t key = \case
    FirstMessage m -> firstRequest rs identified me t key m
    Unreadable -> refuse me RefuseProtocol
    OtherVersion -> refuse me RefuseVersion

firstRequest :: RelayServer -> IO () -> Peer -> AnyTransport -> ByteString -> RelayMsg -> IO ()
firstRequest rs identified me t key = \case
    Connect ids -> serveJoin rs me identified ids
    Park ids -> serveParker rs me identified ids
    Accept token -> serveAccept rs me identified token
    Extend target -> serveExtend rs me identified t target
    Transit -> serveTransit rs me identified t
    other -> askedRequest rs me t key other

-- | The requests that end with one answer.
askedRequest :: RelayServer -> Peer -> AnyTransport -> ByteString -> RelayMsg -> IO ()
askedRequest rs me t key = \case
    Publish value -> do
        setDeadline (prConn me) (2 * rlFirstMessageSeconds (rsLimits rs))
        publish rs (prChannel me) (anyInfo t) value
    Reach listMe port -> serveReach rs me t key listMe port
    _ -> refuse me RefuseProtocol

refuse :: Peer -> RefuseReason -> IO ()
refuse me why = void (sendMsg (prChannel me) (Refused why))

-- | REACH: dial the asker back ('checkReach'), list it if it asked to, answer.
serveReach :: RelayServer -> Peer -> AnyTransport -> ByteString -> Bool -> Word16 -> IO ()
serveReach rs me t key listMe port = do
    let lim = rsLimits rs
    setDeadline (prConn me) (rlReachDeadlineUs lim `div` 1000000 + rlFirstMessageSeconds lim)
    now <- relayNow rs
    -- REACH counts an IPv6 source by its /48 at every relay.
    source <- sourceTag rs (publishSource (anyInfo t))
    found <- checkReach (rsReach rs) (rlReach lim) (rlReachDeadlineUs lim) now
        source (anyPeerAddress t) key port
    case found of
        Just addr | listMe -> listRelayHelper rs FromReach (HelperEntry addr port key Nothing)
        _ -> pure ()
    void (sendMsg (prChannel me) (Reached found))

-- | Publish a client's record (D22-08) through this relay's stem, and answer.
-- The record is checked before anything else ('clientRecord'); then the DHT
-- node; then the limits of the client's source address ('publishSource',
-- kept only as a keyed tag); then the node's gate ('publishForClient').
publish :: RelayServer -> Channel -> String -> ByteString -> IO ()
publish rs ch info value = do
    t <- floor <$> getPOSIXTime :: IO Int
    valid <- clientRecord value (fromIntegral t)
    answer <- case valid of
        Nothing -> pure (Refused RefuseProtocol)
        Just _ -> readIORef (rsDHT rs) >>= id >>= \case
            Nothing -> pure (Refused RefuseUnavailable)
            Just st -> do
                tag <- hmacSHA256 (rsTagSecret rs) (C8.pack (publishSource info))
                let lim = rsLimits rs
                at <- stemNow (dhStem st)
                room <- admitSource (dhStem st) (rlPublishPerSource lim) (rlPublishTotal lim) tag at
                if not room then pure (Refused RefuseQuota) else do
                    sent <- timeout publishBoundUs (publishForClient st value (fromIntegral t))
                    pure (if sent == Just True then Published else Refused RefuseUnavailable)
    void (sendMsg ch answer)

------------------------------------------------------------------------
-- The parked side
------------------------------------------------------------------------

-- | Serve a parked connection until it ends.  Silence ends it (the sweeper);
-- its ids go with it, joins already waiting stay.
serveParker :: RelayServer -> Peer -> IO () -> [ByteString] -> IO ()
serveParker rs me identified ids = mask $ \restore -> do
    day <- dayOf rs (prSource me)
    taken <- if day == Open then atomically (takeParked rs (prSource me)) else pure False
    if taken
        then restore (parked rs me identified ids) `finally` atomically (leaveParked rs (prSource me))
        else restore (refuse me RefuseQuota)

takeParked :: RelayServer -> ByteString -> STM Bool
takeParked rs source = do
    let lim = rsLimits rs
    n <- readTVar (rsParkers rs)
    held <- readTVar (rsParkedBy rs)
    let room = n < rlParkedTotal lim && underShare (sourceShare lim (rlParkedTotal lim)) held source
    when room $ do
        writeTVar (rsParkers rs) (n + 1)
        writeTVar (rsParkedBy rs) (holdOne source held)
    pure room

leaveParked :: RelayServer -> ByteString -> STM ()
leaveParked rs source = do
    modifyTVar' (rsParkers rs) (subtract 1)
    modifyTVar' (rsParkedBy rs) (dropOne source)

parked :: RelayServer -> Peer -> IO () -> [ByteString] -> IO ()
parked rs me identified ids = do
    parker <- atomically (newParker me)
    seen <- getMonotonicTime >>= newIORef
    let silent = fromIntegral (rlParkedSilentSeconds (rsLimits rs))
    writeIORef (cnDeadline (prConn me)) Nothing
    writeIORef (cnIdle (prConn me)) (Just (silent, seen))
    identified
    (do sent <- applyPark rs parker ids
        when sent (parkedLoop rs parker seen Nothing Nothing))
        `finally` atomically (unpark (rsMeeting rs) parker)

-- | Replace the list, shut down what that leaves without an id, and confirm.
applyPark :: RelayServer -> Parker Peer -> [ByteString] -> IO Bool
applyPark rs parker ids = do
    displaced <- atomically (parkIds (rsMeeting rs) parker ids)
    mapM_ (shutdownChannel . prChannel) displaced
    sendMsg (prChannel (parkerConnection parker)) Parked

-- | @helped@ is when HELPERS was last answered; @spent@ is the pace of this
-- connection's messages.
parkedLoop :: RelayServer -> Parker Peer -> IORef Double -> Maybe Double -> Bucket -> IO ()
parkedLoop rs parker seen helped spent = do
    let me = parkerConnection parker
    m <- recvMsg (prChannel me)
    getMonotonicTime >>= writeIORef seen
    case m of
        Nothing -> pure ()
        Just msg -> parkedRoom rs me spent >>= mapM_ (parkedMessage rs parker seen helped msg)

-- | The pace after one more message; 'Nothing' when the connection is to be
-- closed: too many messages, or the whole day is spent.
parkedRoom :: RelayServer -> Peer -> Bucket -> IO (Maybe Bucket)
parkedRoom rs me spent = do
    now <- relayNow rs
    day <- dayOf rs (prSource me)
    let (after_, wait) = takeBytes (rlControlPace (rsLimits rs)) now eventCost spent
    if wait > 0 then noteClose rs "too many messages" >> pure Nothing
    else if day == Stopped then noteClose rs "day spent" >> pure Nothing
    else pure (Just after_)

parkedMessage :: RelayServer -> Parker Peer -> IORef Double -> Maybe Double -> RelayMsg -> Bucket -> IO ()
parkedMessage rs parker seen helped msg spent = do
    let me = parkerConnection parker
        go at sent = when sent (parkedLoop rs parker seen at spent)
    case msg of
        Ping -> sendMsg (prChannel me) Pong >>= go helped
        Park ids -> applyPark rs parker ids >>= go helped
        Helpers -> answerHelpers rs me helped >>= \(sent, at) -> go at sent
        _ -> refuse me RefuseProtocol

-- | Answer HELPERS, or refuse it without closing when the last answer is too
-- recent.
answerHelpers :: RelayServer -> Peer -> Maybe Double -> IO (Bool, Maybe Double)
answerHelpers rs me helped = do
    t <- getMonotonicTime
    let wait = fromIntegral (rlHelpersSeconds (rsLimits rs))
    if maybe False (\at -> t - at < wait) helped
        then (\ok -> (ok, helped)) <$> sendMsg (prChannel me) (Refused RefuseQuota)
        else do
            known <- filter wellFormed <$> rsHelpers rs
            now <- relayNow rs
            some <- helpersNow (rsReach rs) now known
            (\ok -> (ok, Just t)) <$> sendMsg (prChannel me) (HelpersAre some)

-- | Whether a client will accept the entry.
wellFormed :: HelperEntry -> Bool
wellFormed e = decodeRelayMsg (encodeRelayMsg (HelpersAre [e])) == Just (HelpersAre [e])

------------------------------------------------------------------------
-- The joiner and the acceptor
------------------------------------------------------------------------

-- | CONNECT: invite the parked connection and wait for the acceptor; then
-- forward joiner to acceptor.
serveJoin :: RelayServer -> Peer -> IO () -> [ByteString] -> IO ()
serveJoin rs me identified ids = do
    day <- dayOf rs (prSource me)
    open <- readTVarIO (rsCircuits rs)
    held <- readTVarIO (rsCircuitsBy rs)
    let most = rlCircuitsTotal (rsLimits rs)
    if day /= Open || open >= most || not (underShare (sourceShare (rsLimits rs) most) held (prSource me))
        then refuse me RefuseQuota
        else joinParked rs me identified ids

joinParked :: RelayServer -> Peer -> IO () -> [ByteString] -> IO ()
joinParked rs me identified ids = do
    let secs = rlJoinWaitSeconds (rsLimits rs)
    token <- randomBytes tokenLen
    -- Backstop only: the wait below ends by its own timer.
    setDeadline (prConn me) (secs + 2)
    expired <- registerDelay (secs * 1000000)
    mask $ \restore -> do
        begun <- atomically (beginJoin (rsMeeting rs) ids token me)
        case begun of
            Left why -> restore (refuse me (joinRefusal why))
            Right inv -> restore (invited rs me identified expired token inv)
                `finally` atomically (abandonJoin (rsMeeting rs) (invWaiter inv))

joinRefusal :: JoinRefusal -> RefuseReason
joinRefusal NobodyParked = RefuseUnavailable
joinRefusal TooManyWaiting = RefuseQuota
joinRefusal TokenInUse = RefuseQuota

invited :: RelayServer -> Peer -> IO () -> TVar Bool -> ByteString -> Invitation Peer -> IO ()
invited rs me identified expired token inv = do
    let millis = rlIncomingMillis (rsLimits rs)
    sent <- sendBounded (prChannel (invParked inv)) (millis * 1000) (Incoming (invId inv) token)
    acceptor <- if sent then atomically (waitAcceptor rs expired (invWaiter inv)) else pure Nothing
    case acceptor of
        Just other@Peer { prLink = Just link } -> do
            identified
            forward rs link me other
        _ -> refuse me RefuseUnavailable

-- | 'awaitAcceptor', also ended by the relay stopping.
waitAcceptor :: RelayServer -> TVar Bool -> Waiter Peer -> STM (Maybe Peer)
waitAcceptor rs expired w = awaitAcceptor (rsMeeting rs) expired w `orElse` stopping
  where
    stopping = do
        readTVar (rsStopped rs) >>= check
        abandonJoin (rsMeeting rs) w
        pure Nothing

-- | Send within @us@ microseconds, or shut the connection down: one that does
-- not read must not hold its joiners.
sendBounded :: Channel -> Int -> RelayMsg -> IO Bool
sendBounded ch us msg = do
    r <- timeout us (sendMsg ch msg)
    let ok = r == Just True
    unless ok (shutdownChannel ch)
    pure ok

-- | ACCEPT: claim the token, CONNECTED to the joiner and then to this side,
-- hand over, and forward acceptor to joiner.
serveAccept :: RelayServer -> Peer -> IO () -> ByteString -> IO ()
serveAccept rs me identified token = mask $ \restore -> do
    day <- dayOf rs (prSource me)
    let most = if day == Stopped then 0 else rlCircuitsTotal (rsLimits rs)
    claimed <- atomically (claimCircuit rs most (prSource me) token)
    case claimed of
        Nothing -> restore (refuse me RefuseUnavailable)
        Just w ->
            restore (accepted rs me identified w) `finally` atomically (do
                abandonJoin (rsMeeting rs) w
                modifyTVar' (rsCircuits rs) (subtract 1)
                modifyTVar' (rsCircuitsBy rs) (\held -> foldr dropOne held (circuitSources (prSource me) w)))

-- | The sources a circuit counts for, each once.
circuitSources :: ByteString -> Waiter Peer -> [ByteString]
circuitSources acceptor w = nub [acceptor, prSource (waiterJoiner w)]

-- | Claim the token and count the circuit, while fewer than @most@ are open
-- and neither end's source holds its share; else the joiner waits on.
claimCircuit :: RelayServer -> Int -> ByteString -> ByteString -> STM (Maybe (Waiter Peer))
claimCircuit rs most acceptor token = claim `orElse` pure Nothing
  where
    claim = do
        open <- readTVar (rsCircuits rs)
        claimed <- if open < most then claimJoin (rsMeeting rs) token else pure Nothing
        mapM_ (countCircuit rs open acceptor) claimed
        pure claimed

-- | 'retry' undoes the claim.
countCircuit :: RelayServer -> Int -> ByteString -> Waiter Peer -> STM ()
countCircuit rs open acceptor w = do
    held <- readTVar (rsCircuitsBy rs)
    let ends = circuitSources acceptor w
        share = sourceShare (rsLimits rs) (rlCircuitsTotal (rsLimits rs))
    unless (all (underShare share held) ends) retry
    writeTVar (rsCircuits rs) (open + 1)
    writeTVar (rsCircuitsBy rs) (foldr holdOne held ends)

accepted :: RelayServer -> Peer -> IO () -> Waiter Peer -> IO ()
accepted rs me identified w = do
    identified
    let other = waiterJoiner w
        lim = rsLimits rs
    link <- Link <$> newIORef (rlCircuitBytes lim) <*> (getMonotonicTime >>= newIORef)
        <*> newIORef Nothing
    mapM_ (\p -> setDeadline (prConn p) (rlAcceptSeconds lim)) [other, me]
    toJoiner <- sendMsg (prChannel other) Connected
    both <- if toJoiner then sendMsg (prChannel me) Connected else pure False
    when both $ do
        mapM_ (limitCircuit lim link . prConn) [other, me]
        given <- atomically (handOver w me { prLink = Just link })
        when given (noteHelped rs >> forward rs link me other)

limitCircuit :: RelayLimits -> Link -> Conn -> IO ()
limitCircuit lim link conn = do
    setDeadline conn (rlCircuitSeconds lim)
    writeIORef (cnIdle conn) (Just (fromIntegral (rlIdleSeconds lim), lkLastSeen link))

-- | Count @n@ DATA bytes; 'False' once the budget is spent.
spend :: Link -> Int -> IO Bool
spend link n = do
    left <- atomicModifyIORef' (lkBudget link) (\b -> let b' = b - n in (b', b'))
    getMonotonicTime >>= writeIORef (lkLastSeen link)
    pure (left >= 0)

-- | Forward DATA from @from@, the caller's own side, to @to@ until the stream
-- ends, a send fails or a budget is spent; then shut @to@ down.
forward :: RelayServer -> Link -> Peer -> Peer -> IO ()
forward rs link from to = pump `finally` shutdownChannel (prChannel to)
  where
    pump = recvMsg (prChannel from) >>= \case
        Just (Data bs) -> do
            allowed <- admitData rs link (prSource from) (prSource to) (BS.length bs)
            when allowed $ do
                sent <- sendMsg (prChannel to) (Data bs)
                when sent pump
        _ -> pure ()

-- | Count @n@ DATA bytes against the circuit, see that the day has room to
-- send them on, then wait for the circuit's pace; 'False' when nothing more
-- may be sent.  The day and the total pace count in 'Metered'.  No lock is
-- held while it waits, and a stopping relay ends the wait.
admitData :: RelayServer -> Link -> ByteString -> ByteString -> Int -> IO Bool
admitData rs link from to n = do
    let lim = rsLimits rs
    inBudget <- spend link n
    now <- relayNow rs
    day <- readIORef (rsDay rs)
    let fits source more = snd (useBytes (openDay lim) now [source] more day)
        allowed = inBudget && fits from 0 && fits to n
    when allowed $ paced (rlCircuitPace lim) (lkBucket link) now n >>= pause rs
    pure allowed

paced :: Maybe Pace -> IORef Bucket -> Double -> Int -> IO Double
paced Nothing _ _ _ = pure 0
paced (Just p) bucket now n = atomicModifyIORef' bucket (takeBytes p now n)

pause :: RelayServer -> Double -> IO ()
pause rs seconds = when (seconds > 0) $ do
    over <- registerDelay (ceiling (seconds * 1000000))
    atomically ((readTVar over >>= check) `orElse` (readTVar (rsStopped rs) >>= check))

dayOf :: RelayServer -> ByteString -> IO DayState
dayOf rs source = do
    now <- relayNow rs
    dayState (rlDayBytes (rsLimits rs)) now source <$> readIORef (rsDay rs)

------------------------------------------------------------------------
-- The first of two relays
------------------------------------------------------------------------

-- | EXTEND: check the limits (answered at once), then open the circuit to the
-- second relay.  Everything behind the limits fails with one answer at one
-- time, so that the client cannot probe addresses through this relay.
serveExtend :: RelayServer -> Peer -> IO () -> AnyTransport -> ExtendTarget -> IO ()
serveExtend rs me identified t target = do
    let lim = rsLimits rs
    targetTag <- sourceTag rs (targetName target)
    now <- relayNow rs
    day <- dayOf rs (prSource me)
    paced_ <- paceRoom (rsExtendPace rs) now (prSource me) (rlExtendPace lim)
    let keys = [ (prSource me, rlExtendsPerSource lim)
               , (prSource me <> targetTag, rlExtendsPerTarget lim) ]
    mask $ \restore -> do
        held <- if day == Open && paced_
            then atomically (takeIn (rsExtends rs) (rlExtendsTotal lim) keys)
            else pure False
        if not held then restore (refuse me RefuseQuota) else
            restore (extend rs me identified t target)
                `finally` atomically (modifyTVar' (rsExtends rs) (releaseSlots (map fst keys)))

-- | What a target counts under: its network, as a second relay counts us.
targetName :: ExtendTarget -> String
targetName target = publishSource (rawHost (etAddress target) ++ ":0")

takeIn :: TVar Slots -> Int -> [(ByteString, Int)] -> STM Bool
takeIn var total keys = readTVar var >>= \slots -> case takeSlots total keys slots of
    Nothing -> pure False
    Just taken -> writeTVar var taken >> pure True

extend :: RelayServer -> Peer -> IO () -> AnyTransport -> ExtendTarget -> IO ()
extend rs me identified t target = do
    let lim = rsLimits rs
        us = rlExtendDeadlineUs lim
    setDeadline (prConn me) (us `div` 1000000 + rlFirstMessageSeconds lim)
    start <- getMonotonicTime
    allowed <- allowedExtend rs t target
    outTag <- sourceTag rs (sourceName lim (rawHost (etAddress target) ++ ":0"))
    withUndo $ \undo -> do
        opened <- if allowed
            then timeout us (trySync (dialTransit (dialHooks rs outTag) undo target))
            else pure Nothing
        case opened of
            Just (Right (Just (ch, conn))) -> extended rs me identified (Peer conn ch Nothing outTag)
            _ -> do
                end <- getMonotonicTime
                pause rs (fromIntegral us / 1000000 - (end - start))
                refuse me RefuseUnavailable

allowedExtend :: RelayServer -> AnyTransport -> ExtendTarget -> IO Bool
allowedExtend rs t target = do
    rule <- readIORef (rsExtendRule rs)
    told <- readIORef (rsOwn rs) >>= id
    local <- anyLocalAddress t
    pure (allowedTarget rule (relayServerKey rs) (maybe told (: told) local) target)

-- | An outgoing connection is counted, limited and swept like an incoming one.
dialHooks :: RelayServer -> ByteString -> DialHooks Conn
dialHooks rs outTag = DialHooks
    { dhPlace = \name -> do
        let lim = rlPlaces (rsLimits rs)
        atomically $ readTVar (rsPlaces rs) >>= \ps -> case takePlace lim name ps of
            Nothing -> pure Nothing
            Just taken -> do
                let (place, ps') = identifyPlace lim name taken
                writeTVar (rsPlaces rs) ps'
                pure (Just (atomically (modifyTVar' (rsPlaces rs) (releasePlace name place))))
    , dhMeter = metered rs outTag
    , dhRegister = \shut -> fmap drop_ <$> register rs shut
    }
  where
    drop_ (key, conn) = (conn, atomically (modifyTVar' (rsOpen rs) (Map.delete key)))

-- | Tell the client, then forward both ways.  A second thread reads the
-- second relay; it has ended before that channel is closed.
extended :: RelayServer -> Peer -> IO () -> Peer -> IO ()
extended rs me identified out = do
    let lim = rsLimits rs
    link <- Link <$> newIORef (rlCircuitBytes lim) <*> (getMonotonicTime >>= newIORef)
        <*> newIORef Nothing
    mapM_ (limitCircuit lim link . prConn) [me, out]
    sent <- sendMsg (prChannel me) Extended
    when sent $ do
        identified
        noteHelped rs
        done <- newEmptyMVar
        mask $ \restore -> do
            void $ forkIOWithUnmask $ \unmask ->
                unmask (forward rs link out me) `finally` putMVar done ()
            restore (forward rs link me out) `finally` takeMVar done

------------------------------------------------------------------------
-- The second of two relays
------------------------------------------------------------------------

-- | TRANSIT: a pool of its own by relay address, since all clients of one
-- relay come from that address.
serveTransit :: RelayServer -> Peer -> IO () -> AnyTransport -> IO ()
serveTransit rs me identified t = do
    let lim = rsLimits rs
    relay <- sourceTag rs (publishSource (anyInfo t))
    day <- dayOf rs (prSource me)
    mask $ \restore -> do
        held <- if day == Open
            then atomically (takeIn (rsTransits rs) (rlTransitTotal lim) [(relay, rlTransitPerRelay lim)])
            else pure False
        if not held then restore (refuse me RefuseQuota) else
            restore (transit rs me identified)
                `finally` atomically (modifyTVar' (rsTransits rs) (releaseSlots [relay]))

-- | The client's own session runs inside DATA, with a first-message bound and
-- an entry of its own in the table; only that entry limits the circuit.
transit :: RelayServer -> Peer -> IO () -> IO ()
transit rs me identified = do
    identified
    sent <- sendMsg (prChannel me) TransitOk
    when sent $ do
        writeIORef (cnDeadline (prConn me)) Nothing
        inner <- circuitOf (prChannel me) "transit"
        admittedConnection rs inner (transitSource me) (transitDispatch rs)
  where
    transitSource p = "transit " ++ C8.unpack (prSource p)

-- | Only CONNECT: no third relay, and nothing that parks, dials or publishes.
transitDispatch :: RelayServer -> Serve
transitDispatch rs me _ _ = \case
    FirstMessage (Connect ids) -> serveJoin rs me (pure ()) ids
    OtherVersion -> refuse me RefuseVersion
    _ -> refuse me RefuseProtocol

------------------------------------------------------------------------
-- Listening service
------------------------------------------------------------------------

data RelayService = RelayService
    { rvServer   :: !RelayServer
    , rvListener :: !TCPListener
    , rvThread   :: !ThreadId
    , rvPort     :: !Int
    , rvRunning  :: !(IORef Bool)
    }

relayServicePort :: RelayService -> Int
relayServicePort = rvPort

-- | Listen on @port@ and serve every connection with 'serveRelayConnection'.
startRelayService :: RelayServer -> Int -> IO (Either String RelayService)
startRelayService rs port = do
    r <- try (listenOnBacklog relayBacklog port) :: IO (Either SomeException TCPListener)
    case r of
        Left e -> pure (Left ("relay listen on port " ++ show port ++ ": " ++ show e))
        Right listener -> do
            atomically (writeTVar (rsStopped rs) False)
            running <- newIORef True
            tid <- forkIO (acceptLoop rs listener running)
            pure (Right (RelayService rs listener tid port running))

acceptLoop :: RelayServer -> TCPListener -> IORef Bool -> IO ()
acceptLoop rs listener running = do
    a <- try (accept listener)
    case a of
        Left (_ :: SomeException) -> pure ()
        Right t -> do
            alive <- readIORef running
            if not alive
                then close t
                else do
                    serveForked rs (AnyTransport t)
                    acceptLoop rs listener running

serveForked :: RelayServer -> AnyTransport -> IO ()
serveForked rs t = mask_ $ do
    atomically (modifyTVar' (rsThreads rs) (+ 1))
    void $ forkIOWithUnmask $ \unmask ->
        unmask (serveRelayConnection rs t)
            `finally` atomically (modifyTVar' (rsThreads rs) (subtract 1))

-- | Stop listening, shut every open connection down, and return when the
-- threads have ended or after 'stopBoundUs'.
stopRelayService :: RelayService -> IO ()
stopRelayService rv = do
    let rs = rvServer rv
    atomically (writeTVar (rsStopped rs) True)
    writeIORef (rvRunning rv) False
    void (try (closeListener (rvListener rv)) :: IO (Either SomeException ()))
    killThread (rvThread rv)
    readTVarIO (rsOpen rs) >>= mapM_ shutConn . Map.elems
    bound <- registerDelay stopBoundUs
    atomically $
        (do serving <- readTVar (rsThreads rs)
            open <- readTVar (rsOpen rs)
            sweeping <- readTVar (rsSweeping rs)
            unless (serving == 0 && Map.null open && not sweeping) retry)
        `orElse` (readTVar bound >>= check)
