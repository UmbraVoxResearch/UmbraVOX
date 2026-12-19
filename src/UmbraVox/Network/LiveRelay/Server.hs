-- SPDX-License-Identifier: Apache-2.0
-- | Live relay server (T04 package 1, MVP item 2).
--
-- Accepts connections only: it never dials, never stores data and logs no
-- addresses.  A client parks a connection under a rendezvous id (RESERVE);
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
    , relayServerKey
    , serveRelayConnection
    , relayCounts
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
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word32)
import System.Timeout (timeout)

import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..))
import UmbraVox.Network.LiveRelay.Protocol
import UmbraVox.Network.Noise (noiseHandshakeResponder)
import UmbraVox.Network.Transport (TCPListener, accept, close, closeListener, listenOn)
import UmbraVox.Network.TransportClass (AnyTransport(..), anyClose, anyInfo)

-- | Who may park a connection.
data RelayPolicy
    = RelayPublic
    | RelayForKeys (ByteString -> IO Bool)

-- | Limits of one relay.  Every limit closes or refuses; none is advisory.
data RelayLimits = RelayLimits
    { rlMaxConnections        :: !Int     -- ^ all open connections
    , rlMaxPerAddress         :: !Int     -- ^ open connections per source address
    , rlMaxReservationsPerKey :: !Int     -- ^ parked connections per client key
    , rlFirstMessageSeconds   :: !Int     -- ^ handshake and first request
    , rlReservationSeconds    :: !Word32  -- ^ how long a parked connection waits
    , rlCircuitBytes          :: !Int     -- ^ DATA bytes per circuit, both ways
    , rlCircuitSeconds        :: !Int     -- ^ circuit lifetime
    , rlIdleSeconds           :: !Int     -- ^ circuit without DATA
    } deriving stock (Eq, Show)

-- | Defaults for text chat (doc/recovery/LIVE-RELAY.md, "Limits").
defaultRelayLimits :: RelayLimits
defaultRelayLimits = RelayLimits
    { rlMaxConnections        = 1024
    , rlMaxPerAddress         = 32
    , rlMaxReservationsPerKey = 64
    , rlFirstMessageSeconds   = 10
    , rlReservationSeconds    = 3900
    , rlCircuitBytes          = 64 * 1024 * 1024
    , rlCircuitSeconds        = 24 * 3600
    , rlIdleSeconds           = 2 * 3600
    }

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
    , rsConns    :: !(TVar Int)
    , rsPerAddr  :: !(TVar (Map.Map String Int))
    , rsPerKey   :: !(TVar (Map.Map ByteString Int))
    , rsCircuits :: !(TVar Int)
    , rsCloses   :: !(TVar (Map.Map String Int))
      -- ^ connections the relay closed without an answer, by reason
    }

newRelayServer :: DHTNodeIdentity -> RelayPolicy -> RelayLimits -> IO RelayServer
newRelayServer ident policy limits =
    RelayServer ident policy limits <$> newTVarIO Map.empty <*> newTVarIO 0
        <*> newTVarIO Map.empty <*> newTVarIO Map.empty <*> newTVarIO 0 <*> newTVarIO Map.empty

-- | The relay's static public key (the key of its entry).
relayServerKey :: RelayServer -> ByteString
relayServerKey = niPublic . rsIdentity

-- | (parked connections, open circuits), for tests and status.
relayCounts :: RelayServer -> IO (Int, Int)
relayCounts rs = atomically ((,) <$> (Map.size <$> readTVar (rsParked rs)) <*> readTVar (rsCircuits rs))

-- | How many connections the relay closed without an answer, by reason
-- (finding 2026-12-18: a reservation closed after the handshake; for
-- tests and status, never with an address).
relayCloseReasons :: RelayServer -> IO (Map.Map String Int)
relayCloseReasons = readTVarIO . rsCloses

noteClose :: RelayServer -> String -> IO ()
noteClose rs why = atomically (modifyTVar' (rsCloses rs) (Map.insertWith (+) why 1))

now :: IO Int
now = floor <$> getPOSIXTime

-- | Source address of a connection without its port, for the per-address
-- limit only; never logged.
sourceAddress :: AnyTransport -> String
sourceAddress t = reverse (drop 1 (dropWhile (/= ':') (reverse (anyInfo t))))

-- | Serve one accepted connection under the connection limits; closes it
-- on every exit path.
serveRelayConnection :: RelayServer -> AnyTransport -> IO ()
serveRelayConnection rs t = do
    let addr = sourceAddress t
        lim = rsLimits rs
    admitted <- atomically $ do
        n <- readTVar (rsConns rs)
        perAddr <- Map.findWithDefault 0 addr <$> readTVar (rsPerAddr rs)
        if n >= rlMaxConnections lim || perAddr >= rlMaxPerAddress lim
            then pure False
            else do
                writeTVar (rsConns rs) (n + 1)
                modifyTVar' (rsPerAddr rs) (Map.insertWith (+) addr 1)
                pure True
    if not admitted
        then noteClose rs "over the connection limits" >> void (try (anyClose t) :: IO (Either SomeException ()))
        else (do
                r <- try (session rs t)
                case r of
                    Left (e :: SomeException) -> noteClose rs ("exception: " ++ takeWhile (/= '\n') (show e))
                    Right () -> pure ())
            `finally` do
                void (try (anyClose t) :: IO (Either SomeException ()))
                atomically $ do
                    modifyTVar' (rsConns rs) (subtract 1)
                    modifyTVar' (rsPerAddr rs) (Map.update (\c -> if c <= 1 then Nothing else Just (c - 1)) addr)

-- | One connection, read and closed by this thread only (finding
-- 2026-12-19, the rare failure of the live-relay fast-join rounds).  The
-- other side's thread, the expiry of a reservation and the circuit's
-- watchdog end a connection with 'shutdownChannel', never by closing it:
-- a socket closed under its reader can have its descriptor number reused,
-- and the reader, woken, then reads the new connection (D5 for UDP,
-- "UmbraVox.Network.Transport.UDP").  Before the first message is read no
-- other thread holds the connection, so 'serveRelayConnection' may close
-- it when this returns early.
session :: RelayServer -> AnyTransport -> IO ()
session rs t = do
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
        Just (Right (ch, Reserve rid)) -> owning ch (reserve rs ch rid)
        Just (Right (ch, Connect rid)) -> owning ch (join rs ch rid)
        Just (Right (ch, _)) -> owning ch (void (sendMsg ch (Refused RefuseProtocol)))
        Just (Left why) -> noteClose rs why
        Nothing -> noteClose rs "first message timeout"
  where
    -- @act@ reads @ch@; this thread closes it afterwards, once.
    owning ch act = act `finally` closeChannel ch

-- | Park this connection under @rid@ until it is joined, it closes or the
-- reservation expires.  The newest reservation for an id replaces an older
-- one.
reserve :: RelayServer -> Channel -> ByteString -> IO ()
reserve rs ch rid = do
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
                else reserveAdmitted rs ch rid me `finally` releaseSlot rs rid key me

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
join :: RelayServer -> Channel -> ByteString -> IO ()
join rs ch rid = do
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
        Just p -> circuit start counters p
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
