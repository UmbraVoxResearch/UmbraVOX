-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
-- | Live relay server (T04 package 1, MVP item 2).
--
-- Accepts connections only: it never dials where a client says, stores no
-- data of a client (PUBLISH: a record goes to the stem of the relay's own DHT
-- node, D22-08) and logs no addresses.  A client parks a connection under a rendezvous id (RESERVE);
-- a second client holding the same id joins it (CONNECT); the relay then
-- forwards DATA between the two until either side closes or a limit ends
-- the circuit.  What they exchange is the end-to-end chat handshake and
-- session.  Protocol: "UmbraVox.Network.LiveRelay.Protocol"; design and
-- limits: @doc/recovery/LIVE-RELAY.md@.
--
-- Access policy: 'RelayPublic' parks for anyone; 'RelayForKeys' parks only
-- for clients whose handshake key passes the check (relaying for contacts).
-- Joining needs only the id, which only the slot's two contacts and the
-- relay know.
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
    , relayPlaces
    , relayCloseReasons
      -- * Listening service
    , RelayService
    , startRelayService
    , stopRelayService
    , relayServicePort
    ) where

import Control.Concurrent (ThreadId, forkIO, killThread, threadDelay)
import Control.Concurrent.STM
import Control.Exception (SomeException, finally, try)
import Control.Monad (forever, unless, void, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word32)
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
import UmbraVox.Network.LiveRelay.Places
import UmbraVox.Network.LiveRelay.Protocol
import UmbraVox.Network.Noise (noiseHandshakeResponder)
import UmbraVox.Network.Transport (TCPListener, accept, close, closeListener, listenOn)
import UmbraVox.Network.TransportClass (AnyTransport(..), anyClose, anyInfo, anyRefuse)

-- | Who may park a connection.
data RelayPolicy
    = RelayPublic
    | RelayForKeys (ByteString -> IO Bool)

-- | Limits of one relay.  Every limit closes or refuses; none is advisory.
data RelayLimits = RelayLimits
    { rlPlaces                :: !PlaceLimits
      -- ^ open connections, in all and per source address
    , rlMaxReservationsPerKey :: !Int     -- ^ parked connections per client key
    , rlFirstMessageSeconds   :: !Int     -- ^ handshake and first request
    , rlReservationSeconds    :: !Word32  -- ^ how long a parked connection waits
    , rlCircuitBytes          :: !Int     -- ^ DATA bytes per circuit, both ways
    , rlCircuitSeconds        :: !Int     -- ^ circuit lifetime
    , rlIdleSeconds           :: !Int     -- ^ circuit without DATA
    , rlPublishPerSource      :: !Int
      -- ^ records published for one source address in 60 s ('admitSource')
    , rlPublishTotal          :: !Int     -- ^ and for all clients together
    } deriving stock (Eq, Show)

-- | Defaults for text chat (doc/recovery/LIVE-RELAY.md, "Limits").
defaultRelayLimits :: RelayLimits
defaultRelayLimits = RelayLimits
    { rlPlaces                = PlaceLimits
        { plBaseTotal = 1024, plBasePerAddress = 32
        , plSurplusTotal = 512, plSurplusPerAddress = 224
        , plHandshakeReserve = 8 }
    , rlMaxReservationsPerKey = 64
    , rlFirstMessageSeconds   = 10
    , rlReservationSeconds    = 3900
    , rlCircuitBytes          = 64 * 1024 * 1024
    , rlCircuitSeconds        = 24 * 3600
    , rlIdleSeconds           = 2 * 3600
    , rlPublishPerSource      = 64
    , rlPublishTotal          = 100
    }

-- | Bound on publishing one record: below the client's answer bound.
publishBoundUs :: Int
publishBoundUs = 8 * 1000000

-- | Counters of one circuit, shared by its two pumps and its watchdog.
data Counters = Counters
    { ctBudget   :: !(IORef Int)   -- ^ DATA bytes left, both directions
    , ctLastSeen :: !(IORef Int)   -- ^ time of the last DATA, either way
    }

-- | 'Pending': in the table, RESERVED not yet sent; a join waits for it.
data ParkState = Pending | Waiting | Joined !Channel !Counters | Gone

isPending, isWaiting :: ParkState -> Bool
isPending Pending = True
isPending _ = False
isWaiting Waiting = True
isWaiting _ = False

-- | Count @n@ DATA bytes; 'False' once the budget is spent.
spend :: Counters -> Int -> IO Bool
spend c n = do
    left <- atomicModifyIORef' (ctBudget c) (\b -> let b' = b - n in (b', b'))
    t <- now
    writeIORef (ctLastSeen c) t
    pure (left >= 0)

data Parked = Parked
    { pkChannel :: !Channel
    , pkState   :: !(TVar ParkState)
    }

data RelayServer = RelayServer
    { rsIdentity :: !DHTNodeIdentity
    , rsPolicy   :: !RelayPolicy
    , rsLimits   :: !RelayLimits
    , rsParked   :: !(TVar (Map.Map ByteString Parked))
    , rsPlaces   :: !(TVar Places)
    , rsPerKey   :: !(TVar (Map.Map ByteString Int))
    , rsCircuits :: !(TVar Int)
    , rsCloses   :: !(TVar (Map.Map String Int))
      -- ^ connections the relay closed without an answer, by reason
    , rsDHT      :: !(IORef (IO (Maybe DHTState)))
      -- ^ this relay's running DHT node, when it has one ('setRelayDHT')
    , rsTagSecret :: !ByteString
      -- ^ keys the source tags; made at each start, never stored or logged
    }

newRelayServer :: DHTNodeIdentity -> RelayPolicy -> RelayLimits -> IO RelayServer
newRelayServer ident policy limits0 = do
    places <- fitDescriptors (rlPlaces limits0)
    let limits = limits0 { rlPlaces = places }
    RelayServer ident policy limits <$> newTVarIO Map.empty <*> newTVarIO noPlaces
        <*> newTVarIO Map.empty <*> newTVarIO 0 <*> newTVarIO Map.empty
        <*> newIORef (pure Nothing) <*> randomBytes 32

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
relayCounts rs = atomically ((,) <$> (Map.size <$> readTVar (rsParked rs)) <*> readTVar (rsCircuits rs))

-- | (base places taken, surplus places taken), for tests and status.
relayPlaces :: RelayServer -> IO (Int, Int)
relayPlaces rs = poolCounts <$> readTVarIO (rsPlaces rs)

-- | How many connections the relay closed without an answer, by reason
-- (finding 2026-12-18: a reservation closed after the handshake; for
-- tests and status, never with an address).
relayCloseReasons :: RelayServer -> IO (Map.Map String Int)
relayCloseReasons = readTVarIO . rsCloses

noteClose :: RelayServer -> String -> IO ()
noteClose rs why = atomically (modifyTVar' (rsCloses rs) (Map.insertWith (+) why 1))

now :: IO Int
now = floor <$> getPOSIXTime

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
            (do
                r <- try (session rs t identified)
                case r of
                    Left (e :: SomeException) -> noteClose rs ("exception: " ++ takeWhile (/= '\n') (show e))
                    Right () -> pure ())
                `finally` do
                    void (try (anyClose t) :: IO (Either SomeException ()))
                    atomically $ do
                        place <- readTVar placeVar
                        modifyTVar' (rsPlaces rs) (releasePlace addr place)

-- | One connection, read and closed by this thread only (finding
-- 2026-12-19, the rare failure of the live-relay fast-join rounds).  The
-- other side's thread, the expiry of a reservation and the circuit's
-- watchdog end a connection with 'shutdownChannel', never by closing it:
-- a socket closed under its reader can have its descriptor number reused,
-- and the reader, woken, then reads the new connection (D5 for UDP,
-- "UmbraVox.Network.Transport.UDP").  Before the first message is read no
-- other thread holds the connection, so 'serveRelayConnection' may close
-- it when this returns early.
session :: RelayServer -> AnyTransport -> IO () -> IO ()
session rs t identified = do
    let ident = rsIdentity rs
        firstUs = rlFirstMessageSeconds (rsLimits rs) * 1000000
    first <- timeout firstUs $ do
        mHs <- noiseHandshakeResponder (niSecret ident) (niPublic ident) t
        case mHs of
            Nothing -> pure (Left "handshake failed")
            Just (ns, peerKey) -> do
                ch <- newChannel t ns peerKey
                mMsg <- recvMsg ch
                pure (maybe (Left "first message unreadable") (\m -> Right (ch, m)) mMsg)
    case first of
        Just (Right (ch, Reserve rid)) -> owning ch (reserve rs ch rid identified)
        Just (Right (ch, Connect rid)) -> owning ch (join rs ch rid identified)
        Just (Right (ch, Publish value)) -> owning ch (publish rs ch (anyInfo t) value)
        Just (Right (ch, _)) -> owning ch (void (sendMsg ch (Refused RefuseProtocol)))
        Just (Left why) -> noteClose rs why
        Nothing -> noteClose rs "first message timeout"
  where
    -- @act@ reads @ch@; this thread closes it afterwards, once.
    owning ch act = act `finally` closeChannel ch

-- | Publish a client's record (D22-08) through this relay's stem, and answer.
-- The record is checked before anything else ('clientRecord'); then the DHT
-- node; then the limits of the client's source address ('publishSource',
-- kept only as a keyed tag); then the node's gate ('publishForClient').
publish :: RelayServer -> Channel -> String -> ByteString -> IO ()
publish rs ch info value = do
    allowed <- case rsPolicy rs of
        RelayPublic -> pure True
        RelayForKeys mayUse -> mayUse (channelPeerKey ch)
    t <- now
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

-- | Park this connection under @rid@ until it is joined, it closes or the
-- reservation expires.  The newest reservation for an id replaces an older
-- one.
reserve :: RelayServer -> Channel -> ByteString -> IO () -> IO ()
reserve rs ch rid identified = do
    let key = channelPeerKey ch
    allowed <- case rsPolicy rs of
        RelayPublic -> pure True
        RelayForKeys mayPark -> mayPark key
    if not allowed
        then void (sendMsg ch (Refused RefuseNotAllowed))
        else do
            st <- newTVarIO Pending
            let me = Parked ch st
            admitted <- atomically (admitKey rs key)
            if not admitted
                then void (sendMsg ch (Refused RefuseQuota))
                else (identified >> reserveAdmitted rs ch rid me)
                    `finally` releaseSlot rs rid key me

-- | Count a reservation against the per-key quota, if it has room.
admitKey :: RelayServer -> ByteString -> STM Bool
admitKey rs key = do
    used <- Map.findWithDefault 0 key <$> readTVar (rsPerKey rs)
    if used >= rlMaxReservationsPerKey (rsLimits rs)
        then pure False
        else modifyTVar' (rsPerKey rs) (Map.insertWith (+) key 1) >> pure True

-- | Finding (2026-12-18, the rare live-relay failures): RESERVED went out
--   before the reservation was in the table, so a join or a count right
--   after RESERVED could find nothing ("not parked", a count of 0).
-- Fix: the reservation enters the table first, Pending; a join waits while
--   it is Pending; RESERVED goes out, then it becomes Waiting (joinable).
--   INCOMING still never arrives ahead of RESERVED (finding 2026-12-17).
-- Verified: live-relay (one connection parked, immediate joins), repeated
--   runs, and the full ./uv test.
-- Since 2026-12-19 a reservation this one replaces is ended with
--   'shutdownChannel' by this thread and closed by its own; a reservation
--   whose RESERVED could not go out returns and is closed by its own
--   thread too ('session').
reserveAdmitted :: RelayServer -> Channel -> ByteString -> Parked -> IO ()
reserveAdmitted rs ch rid me = do
    replaced <- atomically (takeSlot rs rid me)
    mapM_ (shutdownChannel . pkChannel) replaced
    ok <- sendMsg ch (Reserved (rlReservationSeconds (rsLimits rs)))
    unless ok (noteClose rs "RESERVED not sent")
    joinable <- atomically (markSent (pkState me) ok)
    if joinable then parkedWait rs me else pure ()

-- | Put @me@ in the table under @rid@; an older reservation still Pending
-- or Waiting there is ended (Gone) and returned, to be ended with
-- 'shutdownChannel' (its own thread closes it).
takeSlot :: RelayServer -> ByteString -> Parked -> STM (Maybe Parked)
takeSlot rs rid me = do
    old <- Map.lookup rid <$> readTVar (rsParked rs)
    modifyTVar' (rsParked rs) (Map.insert rid me)
    case old of
        Just o -> endIfOpen o
        Nothing -> pure Nothing
  where
    endIfOpen o = do
        s <- readTVar (pkState o)
        if isWaiting s || isPending s
            then writeTVar (pkState o) Gone >> pure (Just o)
            else pure Nothing

-- | After RESERVED: Pending becomes Waiting when it was sent, Gone when not.
markSent :: TVar ParkState -> Bool -> STM Bool
markSent st ok = do
    s <- readTVar st
    if not (isPending s)
        then pure False
        else writeTVar st (if ok then Waiting else Gone) >> pure ok

-- | Return the quota and take the reservation out of the table, if it is
-- still ours.
releaseSlot :: RelayServer -> ByteString -> ByteString -> Parked -> IO ()
releaseSlot rs rid key me = atomically $ do
    modifyTVar' (rsPerKey rs) (Map.update (\c -> if c <= 1 then Nothing else Just (c - 1)) key)
    m <- readTVar (rsParked rs)
    case Map.lookup rid m of
        Just p | pkState p == pkState me -> modifyTVar' (rsParked rs) (Map.delete rid)
        _ -> pure ()

-- | Wait parked until joined, closed or expired.  This thread reads the
-- parked side: nothing may arrive while waiting; once joined it is the
-- parked-to-joiner pump.
parkedWait :: RelayServer -> Parked -> IO ()
parkedWait rs me = do
    let secs = rlReservationSeconds (rsLimits rs)
        ch = pkChannel me
    expiry <- forkIO $ do
        threadDelay (fromIntegral secs * 1000000)
        expired <- atomically $ do
            s <- readTVar (pkState me)
            if isWaiting s then writeTVar (pkState me) Gone >> pure True else pure False
        when expired (shutdownChannel ch)
    pumpFrom (pkState me) ch `finally` killThread expiry

-- | Read the parked side.  Before a join any message ends the reservation;
-- after it, DATA is forwarded to the joiner.  When the joiner's side has to
-- end (this side's stream ended, or a forward failed), this thread ends it
-- with 'shutdownChannel'; the joiner's own thread closes it.
pumpFrom :: TVar ParkState -> Channel -> IO ()
pumpFrom st ch = do
    m <- recvMsg ch
    s <- readTVarIO st
    case (m, s) of
        (Just (Data bs), Joined other counters) -> do
            inBudget <- spend counters (BS.length bs)
            ok <- if inBudget then sendMsg other (Data bs) else pure False
            if ok then pumpFrom st ch else shutdownChannel other
        (_, Joined other _) -> shutdownChannel other
        _ -> atomically (writeTVar st Gone)

-- | Join the connection parked under @rid@, then forward joiner-to-parked
-- DATA under the circuit limits.
join :: RelayServer -> Channel -> ByteString -> IO () -> IO ()
join rs ch rid identified = do
    start <- now
    counters <- Counters <$> newIORef (rlCircuitBytes lim) <*> newIORef start
    -- A reservation still Pending (RESERVED being sent) is waited for,
    -- within the first-message bound.
    mmParked <- timeout (rlFirstMessageSeconds lim * 1000000) $ atomically $ do
        m <- readTVar (rsParked rs)
        case Map.lookup rid m of
            Just p -> do
                s <- readTVar (pkState p)
                case s of
                    Pending -> retry
                    Waiting -> do
                        writeTVar (pkState p) (Joined ch counters)
                        modifyTVar' (rsParked rs) (Map.delete rid)
                        modifyTVar' (rsCircuits rs) (+ 1)
                        pure (Just p)
                    _ -> pure Nothing
            Nothing -> pure Nothing
    case maybe Nothing id mmParked of
        Nothing -> void (sendMsg ch (Refused RefuseUnavailable))
        Just p -> (identified >> circuit start counters p)
            `finally` atomically (modifyTVar' (rsCircuits rs) (subtract 1))
  where
    lim = rsLimits rs
    circuit start counters p = do
        let other = pkChannel p
        -- CONNECTED before INCOMING: the parked side answers INCOMING with
        -- DATA, which must not reach the joiner ahead of CONNECTED (finding
        -- 2026-12-17).
        ok2 <- sendMsg ch Connected
        ok1 <- if ok2 then sendMsg other Incoming else pure False
        when (ok1 && ok2) $ do
            watchdog <- forkIO (watch start counters other)
            pump counters other `finally` do
                killThread watchdog
                shutdownChannel other
        unless (ok1 && ok2) (shutdownChannel other)
    pump counters other = do
        m <- recvMsg ch
        case m of
            Just (Data bs) -> do
                inBudget <- spend counters (BS.length bs)
                when inBudget $ do
                    ok <- sendMsg other (Data bs)
                    when ok (pump counters other)
            _ -> pure ()
    -- Lifetime and idle time of the circuit; either ends both sides, each
    -- of which its own thread then closes.
    watch start counters other = forever $ do
        threadDelay 1000000
        t <- now
        seen <- readIORef (ctLastSeen counters)
        when (t - start > rlCircuitSeconds lim || t - seen > rlIdleSeconds lim) $ do
            shutdownChannel other
            shutdownChannel ch

------------------------------------------------------------------------
-- Listening service
------------------------------------------------------------------------

data RelayService = RelayService
    { rvListener :: !TCPListener
    , rvThread   :: !ThreadId
    , rvPort     :: !Int
    , rvRunning  :: !(IORef Bool)
    }

relayServicePort :: RelayService -> Int
relayServicePort = rvPort

-- | Listen on @port@ and serve every connection with 'serveRelayConnection'.
startRelayService :: RelayServer -> Int -> IO (Either String RelayService)
startRelayService rs port = do
    r <- try (listenOn port) :: IO (Either SomeException TCPListener)
    case r of
        Left e -> pure (Left ("relay listen on port " ++ show port ++ ": " ++ show e))
        Right listener -> do
            running <- newIORef True
            tid <- forkIO (loop listener running)
            pure (Right (RelayService listener tid port running))
  where
    loop listener running = do
        a <- try (accept listener)
        case a of
            Left (_ :: SomeException) -> pure ()
            Right t -> do
                alive <- readIORef running
                if not alive
                    then close t
                    else do
                        _ <- forkIO (serveRelayConnection rs (AnyTransport t))
                        loop listener running

stopRelayService :: RelayService -> IO ()
stopRelayService rv = do
    writeIORef (rvRunning rv) False
    void (try (closeListener (rvListener rv)) :: IO (Either SomeException ()))
    killThread (rvThread rv)
