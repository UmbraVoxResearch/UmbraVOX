-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
-- | Live relay server (protocol 2).
--
-- Accepts connections only: it never dials where a client says, stores no
-- data of a client (PUBLISH: a record goes to the stem of the relay's own DHT
-- node, D22-08) and logs no addresses.  A client parks one connection with a
-- list of rendezvous ids (PARK).  Another joins one of them (CONNECT); the
-- relay tells the parked side (INCOMING), which opens a second connection
-- (ACCEPT), and the relay forwards DATA between the two until either side
-- closes or a limit ends the circuit.  Protocol:
-- "UmbraVox.Network.LiveRelay.Protocol"; the joining:
-- "UmbraVox.Network.LiveRelay.Meeting"; design and limits:
-- @doc/recovery/LIVE-RELAY.md@.
--
-- Access policy: 'RelayPublic' parks for anyone; 'RelayForKeys' parks only
-- for clients whose handshake key passes the check (relaying for contacts).
-- Joining needs only the id, accepting only the token.
--
-- A connection is read and closed by its own thread only.  Other threads end
-- it by shutting it down: a socket closed under its reader can have its
-- descriptor number reused.  One table holds the open connections, and one
-- sweeper thread ends those past their deadline or idle limit.
module UmbraVox.Network.LiveRelay.Server
    ( RelayPolicy(..)
    , RelayLimits(..)
    , defaultRelayLimits
    , RelayServer
    , newRelayServer
    , setRelayDHT
    , relayServerKey
    , serveRelayConnection
    , relayCounts
    , relayParkedIds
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
import Control.Concurrent.STM
import Control.Exception (SomeException, finally, mask, mask_, try)
import Control.Monad (unless, void, when)
import Data.Bits (shiftL, (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import Data.Time.Clock.POSIX (getPOSIXTime)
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
import UmbraVox.Network.LiveRelay.Meeting
import UmbraVox.Network.LiveRelay.Places
import UmbraVox.Network.LiveRelay.Protocol
import UmbraVox.Network.Noise (noiseHandshakeResponderWith)
import UmbraVox.Network.Transport (TCPListener, accept, close, closeListener, listenOnBacklog)
import UmbraVox.Network.TransportClass
    (AnyTransport(..), anyClose, anyInfo, anyRefuse, anyShutdown)

-- | Who may park a connection.
data RelayPolicy
    = RelayPublic
    | RelayForKeys (ByteString -> IO Bool)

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
    }

-- | A connection as the meeting tables hold it.
data Peer = Peer
    { prConn    :: !Conn
    , prChannel :: !Channel
    , prLink    :: !(Maybe Link)  -- ^ set on the acceptor handed to a joiner
    }

data RelayServer = RelayServer
    { rsIdentity  :: !DHTNodeIdentity
    , rsPolicy    :: !RelayPolicy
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
    }

-- | A relay.  @helpers@ lists the other relays HELPERS may name.
newRelayServer :: DHTNodeIdentity -> RelayPolicy -> RelayLimits -> IO [HelperEntry]
               -> IO RelayServer
newRelayServer ident policy limits0 helpers = do
    places <- fitDescriptors (rlPlaces limits0)
    let limits = limits0 { rlPlaces = places }
    RelayServer ident policy limits helpers <$> atomically newMeeting
        <*> newTVarIO Map.empty <*> newTVarIO 0 <*> newTVarIO False <*> newTVarIO False
        <*> newTVarIO 0 <*> newTVarIO 0 <*> newTVarIO noPlaces <*> newTVarIO 0
        <*> newTVarIO Map.empty <*> newIORef (pure Nothing) <*> randomBytes 32

-- | Say where this relay's DHT node is, asked at each publication; without
-- one (the default) every publication is refused.
setRelayDHT :: RelayServer -> IO (Maybe DHTState) -> IO ()
setRelayDHT rs = writeIORef (rsDHT rs)

-- | Keep the places within the process's descriptors: raise the soft
-- limit (at most to the hard limit and to what the places need), then
-- reduce the pools to what fits.  Out of descriptors, a listener stops
-- accepting (the accept thread of "UmbraVox.Network.Transport" ends), so
-- the places must run out first.
fitDescriptors :: PlaceLimits -> IO PlaceLimits
#ifndef mingw32_HOST_OS
fitDescriptors lim = do
    cur <- getResourceLimit ResourceOpenFiles
    -- Every descriptor the relay holds is an accepted connection, counted by
    -- the places.  Outgoing connections, once the relay makes them, are
    -- added to @want@ here and to 'fitPlaces'.
    let want = fromIntegral (plBaseTotal lim + plSurplusTotal lim + spareDescriptors)
        capped = case hardLimit cur of
            ResourceLimit h -> min h want
            _ -> want
    case softLimit cur of
        ResourceLimit s | s < capped -> void (try (setResourceLimit ResourceOpenFiles
            cur { softLimit = ResourceLimit capped }) :: IO (Either SomeException ()))
        _ -> pure ()
    now' <- getResourceLimit ResourceOpenFiles
    pure $ case softLimit now' of
        ResourceLimit s -> fitPlaces (fromIntegral (min s (fromIntegral (maxBound :: Int32)))) lim
        _ -> lim
#else
fitDescriptors = pure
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
    let addr = addressKey (anyInfo t)
        lim = rlPlaces (rsLimits rs)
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
            admittedConnection rs t identified `finally` atomically (do
                place <- readTVar placeVar
                modifyTVar' (rsPlaces rs) (releasePlace addr place))

admittedConnection :: RelayServer -> AnyTransport -> IO () -> IO ()
admittedConnection rs t identified = mask $ \restore -> do
    entry <- register rs (anyShutdown t)
    case entry of
        Nothing -> anyRefuse t
        Just (key, conn) -> restore (guarded conn)
            `finally` (closeQuietly `finally` atomically (modifyTVar' (rsOpen rs) (Map.delete key)))
  where
    closeQuietly = void (try (anyClose t) :: IO (Either SomeException ()))
    guarded conn = do
        r <- try (session rs conn t identified)
        case r of
            Left (e :: SomeException) ->
                noteClose rs ("exception: " ++ takeWhile (/= '\n') (show e))
            Right () -> pure ()

-- | Handshake and first message, then what it asks for.
session :: RelayServer -> Conn -> AnyTransport -> IO () -> IO ()
session rs conn t identified = do
    let ident = rsIdentity rs
    mHs <- noiseHandshakeResponderWith relayPrologue (niSecret ident) (niPublic ident) t
    case mHs of
        Nothing -> noteClose rs "handshake failed"
        Just (ns, peerKey) -> do
            ch <- newChannel t ns peerKey
            let me = Peer conn ch Nothing
            (recvFirstMsg ch >>= \case
                Nothing -> noteClose rs "first message unreadable"
                Just first -> dispatch rs me t identified first)
                `finally` closeChannel ch

dispatch :: RelayServer -> Peer -> AnyTransport -> IO () -> FirstMessage -> IO ()
dispatch rs me t identified first = case first of
    FirstMessage (Connect ids) -> serveJoin rs me identified ids
    FirstMessage (Park ids) -> serveParker rs me identified ids
    FirstMessage (Accept token) -> serveAccept rs me identified token
    FirstMessage (Publish value) -> do
        setDeadline (prConn me) (2 * rlFirstMessageSeconds (rsLimits rs))
        publish rs (prChannel me) (anyInfo t) value
    FirstMessage _ -> refuse me RefuseProtocol
    Unreadable -> refuse me RefuseProtocol
    OtherVersion -> refuse me RefuseVersion

refuse :: Peer -> RefuseReason -> IO ()
refuse me why = void (sendMsg (prChannel me) (Refused why))

-- | Publish a client's record (D22-08) through this relay's stem, and answer.
-- The record is checked before anything else ('clientRecord'); then the DHT
-- node; then the limits of the client's source address ('publishSource',
-- kept only as a keyed tag); then the node's gate ('publishForClient').
publish :: RelayServer -> Channel -> String -> ByteString -> IO ()
publish rs ch info value = do
    allowed <- case rsPolicy rs of
        RelayPublic -> pure True
        RelayForKeys mayUse -> mayUse (channelPeerKey ch)
    t <- floor <$> getPOSIXTime :: IO Int
    valid <- clientRecord value (fromIntegral t)
    answer <- case valid of
        _ | not allowed -> pure (Refused RefuseNotAllowed)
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

mayPark :: RelayServer -> Peer -> IO Bool
mayPark rs me = case rsPolicy rs of
    RelayPublic -> pure True
    RelayForKeys check' -> check' (channelPeerKey (prChannel me))

-- | Serve a parked connection until it ends.  Silence ends it (the sweeper);
-- its ids go with it, joins already waiting stay.
serveParker :: RelayServer -> Peer -> IO () -> [ByteString] -> IO ()
serveParker rs me identified ids = do
    allowed <- mayPark rs me
    if not allowed then refuse me RefuseNotAllowed else do
        parker <- atomically (newParker me)
        seen <- getMonotonicTime >>= newIORef
        let silent = fromIntegral (rlParkedSilentSeconds (rsLimits rs))
        writeIORef (cnDeadline (prConn me)) Nothing
        writeIORef (cnIdle (prConn me)) (Just (silent, seen))
        identified
        atomically (modifyTVar' (rsParkers rs) (+ 1))
        (do sent <- applyPark rs parker ids
            when sent (parkedLoop rs parker seen Nothing))
            `finally` atomically (do
                unpark (rsMeeting rs) parker
                modifyTVar' (rsParkers rs) (subtract 1))

-- | Replace the list, shut down what that leaves without an id, and confirm.
applyPark :: RelayServer -> Parker Peer -> [ByteString] -> IO Bool
applyPark rs parker ids = do
    displaced <- atomically (parkIds (rsMeeting rs) parker ids)
    mapM_ (shutdownChannel . prChannel) displaced
    sendMsg (prChannel (parkerConnection parker)) Parked

-- | @helped@ is when HELPERS was last answered.
parkedLoop :: RelayServer -> Parker Peer -> IORef Double -> Maybe Double -> IO ()
parkedLoop rs parker seen helped = do
    let me = parkerConnection parker
    m <- recvMsg (prChannel me)
    getMonotonicTime >>= writeIORef seen
    case m of
        Nothing -> pure ()
        Just Ping -> do
            sent <- sendMsg (prChannel me) Pong
            when sent (parkedLoop rs parker seen helped)
        Just (Park ids) -> do
            allowed <- mayPark rs me
            if not allowed then refuse me RefuseNotAllowed else do
                sent <- applyPark rs parker ids
                when sent (parkedLoop rs parker seen helped)
        Just Helpers -> do
            (sent, at) <- answerHelpers rs me helped
            when sent (parkedLoop rs parker seen at)
        Just _ -> refuse me RefuseProtocol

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
            some <- sample helpersMax known
            (\ok -> (ok, Just t)) <$> sendMsg (prChannel me) (HelpersAre some)

-- | Whether a client will accept the entry.
wellFormed :: HelperEntry -> Bool
wellFormed e = decodeRelayMsg (encodeRelayMsg (HelpersAre [e])) == Just (HelpersAre [e])

-- | At most @n@ random elements, none twice.
sample :: Int -> [a] -> IO [a]
sample n xs
    | n <= 0 || null xs = pure []
    | otherwise = do
        r <- randomBytes 4
        let i = BS.foldl' (\acc b -> (acc `shiftL` 8) .|. fromIntegral b) 0 r `mod` length xs
        case splitAt i xs of
            (front, x : back) -> (x :) <$> sample (n - 1) (front ++ back)
            (_, []) -> pure []

------------------------------------------------------------------------
-- The joiner and the acceptor
------------------------------------------------------------------------

-- | CONNECT: invite the parked connection and wait for the acceptor; then
-- forward joiner to acceptor.
serveJoin :: RelayServer -> Peer -> IO () -> [ByteString] -> IO ()
serveJoin rs me identified ids = do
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
            forward link me other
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
    claimed <- atomically (claimJoin (rsMeeting rs) token)
    case claimed of
        Nothing -> restore (refuse me RefuseUnavailable)
        Just w -> do
            atomically (modifyTVar' (rsCircuits rs) (+ 1))
            restore (accepted rs me identified w) `finally` atomically (do
                abandonJoin (rsMeeting rs) w
                modifyTVar' (rsCircuits rs) (subtract 1))

accepted :: RelayServer -> Peer -> IO () -> Waiter Peer -> IO ()
accepted rs me identified w = do
    identified
    let other = waiterJoiner w
        lim = rsLimits rs
    link <- Link <$> newIORef (rlCircuitBytes lim) <*> (getMonotonicTime >>= newIORef)
    mapM_ (\p -> setDeadline (prConn p) (rlAcceptSeconds lim)) [other, me]
    toJoiner <- sendMsg (prChannel other) Connected
    both <- if toJoiner then sendMsg (prChannel me) Connected else pure False
    when both $ do
        mapM_ (limitCircuit lim link . prConn) [other, me]
        given <- atomically (handOver w me { prLink = Just link })
        when given (forward link me other)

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
-- ends, a send fails or the budget is spent; then shut @to@ down.
forward :: Link -> Peer -> Peer -> IO ()
forward link from to = pump `finally` shutdownChannel (prChannel to)
  where
    pump = recvMsg (prChannel from) >>= \case
        Just (Data bs) -> do
            inBudget <- spend link (BS.length bs)
            when inBudget $ do
                sent <- sendMsg (prChannel to) (Data bs)
                when sent pump
        _ -> pure ()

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
