-- SPDX-License-Identifier: Apache-2.0
-- | Live relay client (protocol 2).
--
-- 'openPark' and 'runPark' hold one connection parked at a relay under a list
-- of rendezvous ids; when a contact joins one, 'relayAccept' opens the second
-- connection for it.  'relayJoin' joins a parked contact.  Either side then
-- holds a 'RelayCircuit', an ordinary transport over which the pinned
-- end-to-end chat handshake runs unchanged, so the relay only ever forwards
-- ciphertext it cannot read.
--
-- The relay itself is authenticated by its static key (Noise IK against the
-- key of the configured entry).  A joiner and an acceptor use a fresh key.
module UmbraVox.Network.LiveRelay.Client
    ( RelayError(..)
      -- * The parked connection
    , Park
    , ParkEvents(..)
    , ParkTiming(..)
    , defaultParkTiming
    , openPark
    , runPark
    , setParkedIds
    , askHelpers
    , stopPark
      -- * Circuits
    , relayAccept
    , relayJoin
    , RelayCircuit
      -- * One handshake, for a second relay
    , openFresh
    , relaySecure
      -- * REACH
    , relayReach
    , relayProves
      -- * Publishing
    , relayPublish
    , relayResponseTimeoutUs
    , relayJoinTimeoutUs
    , relayHandshakeFailures
    ) where

import Control.Concurrent (ThreadId, forkIOWithUnmask, killThread, threadDelay)
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVar, writeTVar)
import Control.Exception
    (SomeException, bracket, bracketOnError, finally, mask_, onException, try)
import Control.Monad (forever, void, when)
import Data.Bits (shiftL, (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import Data.Maybe (isNothing)
import Data.Word (Word16)
import GHC.Clock (getMonotonicTime)
import System.IO.Unsafe (unsafePerformIO)
import System.Timeout (timeout)

import UmbraVox.Crypto.ConstantTime (constantEq)
import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Protocol.Encoding (renderHostPort)
import UmbraVox.Network.DHT.Record (recordMaxSize)
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), genNodeIdentity)
import UmbraVox.Network.LiveRelay.Circuit (RelayCircuit, circuitOf)
import UmbraVox.Network.LiveRelay.Protocol
import UmbraVox.Network.Noise (noiseHandshakeInitiatorWhyWith)
import UmbraVox.Network.ProxyState (allowProxy)
import UmbraVox.Network.Transport (connectWithTimeoutUs)
import UmbraVox.Network.TransportClass (AnyTransport(..), anyClose, anyRefuse)

-- | Why a relay operation failed.
data RelayError
    = RelayUnreachable String
    | RelayHandshakeFailed
    | RelayRefusedWith RefuseReason
    | RelayProtocolError
    deriving stock (Eq, Show)

-- | Bound on connect, handshake and each relay response.
relayResponseTimeoutUs :: Int
relayResponseTimeoutUs = 10 * 1000000

-- | Bound on a whole join, from the first connect to CONNECTED.
relayJoinTimeoutUs :: Int
relayJoinTimeoutUs = 20 * 1000000

-- | Connect and authenticate the relay with the given static key pair.
openRelay :: RelayEntry -> (ByteString, ByteString) -> IO (Either RelayError Channel)
openRelay entry (sec, pub) = do
    r <- trySync (connectWithTimeoutUs relayResponseTimeoutUs (reHost entry) (rePort entry))
    case r of
        Left e -> pure (Left (RelayUnreachable (show e)))
        Right tcp -> relaySecure entry (sec, pub) (AnyTransport tcp)

-- | Authenticate the relay of @entry@ on a transport that already reaches it.
-- The transport is closed on every failure.
relaySecure :: RelayEntry -> (ByteString, ByteString) -> AnyTransport -> IO (Either RelayError Channel)
relaySecure entry (sec, pub) t = do
    let trust k = pure (constantEq k (reKey entry))
    hs <- timeout relayResponseTimeoutUs
        (trySync (noiseHandshakeInitiatorWhyWith relayPrologue sec pub (reKey entry) trust t))
        `onException` anyClose t
    case hs of
        Just (Right (Right ns)) -> Right <$> newChannel t ns
        _ -> do
            noteHandshakeFailure $ case hs of
                Nothing -> "timeout"
                Just (Left e) -> "exception: " ++ takeWhile (/= '\n') (show e)
                Just (Right (Left why)) -> why
            _ <- try (anyClose t) :: IO (Either SomeException ())
            pure (Left RelayHandshakeFailed)

openFresh :: RelayEntry -> IO (Either RelayError Channel)
openFresh entry = do
    fresh <- genNodeIdentity
    openRelay entry (niSecret fresh, niPublic fresh)

-- | Why this process's handshakes with relays failed, by reason (printed by
-- the tests when a round fails).  Kept in memory, never logged or sent.
relayHandshakeFailures :: IO (Map.Map String Int)
relayHandshakeFailures = readIORef handshakeFailureCounts

handshakeFailureCounts :: IORef (Map.Map String Int)
handshakeFailureCounts = unsafePerformIO (newIORef Map.empty)
{-# NOINLINE handshakeFailureCounts #-}

noteHandshakeFailure :: String -> IO ()
noteHandshakeFailure why =
    atomicModifyIORef' handshakeFailureCounts (\m -> (Map.insertWith (+) why 1 m, ()))

------------------------------------------------------------------------
-- The parked connection
------------------------------------------------------------------------

-- | What a parked connection reports.
data ParkEvents = ParkEvents
    { peParked   :: IO ()
      -- ^ the list holds (after 'openPark' and each 'setParkedIds')
    , peIncoming :: ByteString -> ByteString -> IO ()
      -- ^ id and token: somebody joined.  Runs in its own unmasked thread,
      -- at most two at once for one id; its place is held until it returns.
    , peHelpers  :: [HelperEntry] -> IO ()
    }

-- | Seconds.
data ParkTiming = ParkTiming
    { ptPingSeconds   :: !Double  -- ^ between pings
    , ptSpreadSeconds :: !Double  -- ^ each ping up to this much earlier or later
    , ptSilentSeconds :: !Double  -- ^ without a message: the connection is lost
    , ptAnswerSeconds :: !Double  -- ^ for the first PARKED
    } deriving stock (Eq, Show)

defaultParkTiming :: ParkTiming
defaultParkTiming = ParkTiming 75 15 180 10

-- | A connection parked at a relay.
data Park = ParkConn
    { pkChannel   :: !Channel
    , pkAccepting :: !(TVar (Map.Map ByteString Int))  -- ^ running, by id
    }

-- | As the relay's own limits: one id never takes the places of another.
maxAccepting, maxAcceptingPerId :: Int
maxAccepting = 16
maxAcceptingPerId = 2

-- | Whether the relay would accept this list.
parkable :: [ByteString] -> Bool
parkable ids = decodeRelayMsg (encodeRelayMsg (Park ids)) == Just (Park ids)

-- | Connect and send the first list.  'peParked' of 'runPark' says when it
-- holds.
openPark :: RelayEntry -> (ByteString, ByteString) -> [ByteString] -> IO (Either RelayError Park)
openPark entry keys ids
    | not (parkable ids) = pure (Left RelayProtocolError)
    | otherwise = openRelay entry keys >>= \case
        Left e -> pure (Left e)
        Right ch -> do
            sent <- sendFirstMsg ch (Park ids) `onException` closeChannel ch
            if not sent then closeChannel ch >> pure (Left RelayProtocolError) else
                Right . ParkConn ch <$> newTVarIO Map.empty

-- | Replace the list.  'False' when it is not a valid list or was not sent.
setParkedIds :: Park -> [ByteString] -> IO Bool
setParkedIds park ids
    | parkable ids = sendMsg (pkChannel park) (Park ids)
    | otherwise = pure False

-- | Ask for other relays; the answer comes to 'peHelpers'.
askHelpers :: Park -> IO Bool
askHelpers park = sendMsg (pkChannel park) Helpers

-- | End the connection from any thread; 'runPark' then returns.
stopPark :: Park -> IO ()
stopPark = shutdownChannel . pkChannel

data Watch = Watch
    { wtHeard  :: !(IORef Double)
    , wtParked :: !(IORef Bool)
    }

-- | Read the parked connection until it is lost, refused or stopped, with
-- pings and a silence limit beside it.  Closes it.  Call once.
runPark :: Park -> ParkTiming -> ParkEvents -> IO RelayError
runPark park timing events = do
    start <- getMonotonicTime
    watch <- Watch <$> newIORef start <*> newIORef False
    bracket (forkUnmasked (pinger park timing)) killThread (\_ ->
        bracket (forkUnmasked (watchdog park timing watch start)) killThread (\_ ->
            readPark park watch events))
        `finally` closeChannel (pkChannel park)

-- | A thread with exceptions unmasked, whatever the caller's state, so that
-- 'timeout' and 'killThread' work in it.
forkUnmasked :: IO () -> IO ThreadId
forkUnmasked act = forkIOWithUnmask (\unmask -> unmask act)

pinger :: Park -> ParkTiming -> IO ()
pinger park timing = forever $ do
    r <- randomBytes 4
    let part = fromIntegral (BS.foldl' (\a b -> (a `shiftL` 8) .|. fromIntegral b) (0 :: Int) r)
            / 4294967295 :: Double
        wait = ptPingSeconds timing + ptSpreadSeconds timing * (2 * part - 1)
    threadDelay (round (wait * 1000000))
    void (sendMsg (pkChannel park) Ping)

-- | Shuts a lost connection down, which also frees a ping blocked in it.  The
-- reader itself is never interrupted: a frame cut in half ends the session.
watchdog :: Park -> ParkTiming -> Watch -> Double -> IO ()
watchdog park timing watch start = do
    threadDelay 1000000
    t <- getMonotonicTime
    heard <- readIORef (wtHeard watch)
    parked <- readIORef (wtParked watch)
    let silent = t - heard > ptSilentSeconds timing
        unanswered = not parked && t - start > ptAnswerSeconds timing
    if silent || unanswered
        then shutdownChannel (pkChannel park)
        else watchdog park timing watch start

readPark :: Park -> Watch -> ParkEvents -> IO RelayError
readPark park watch events = do
    m <- recvMsg (pkChannel park)
    getMonotonicTime >>= writeIORef (wtHeard watch)
    case m of
        Nothing -> pure (RelayUnreachable "connection lost")
        Just msg -> parkMessage park watch events msg >>= \case
            Nothing -> readPark park watch events
            Just why -> pure why

-- | 'Nothing' to go on reading.
parkMessage :: Park -> Watch -> ParkEvents -> RelayMsg -> IO (Maybe RelayError)
parkMessage park watch events msg = case msg of
    Parked -> writeIORef (wtParked watch) True >> peParked events >> pure Nothing
    Incoming rid token -> incoming park events rid token >> pure Nothing
    Pong -> pure Nothing
    HelpersAre entries -> peHelpers events entries >> pure Nothing
    -- Before PARKED the list was refused: the relay is full.  After it,
    -- HELPERS was asked too soon and the connection stays.
    Refused RefuseQuota -> do
        held <- readIORef (wtParked watch)
        pure (if held then Nothing else Just (RelayRefusedWith RefuseQuota))
    Refused why -> pure (Just (RelayRefusedWith why))
    _ -> pure (Just RelayProtocolError)

incoming :: Park -> ParkEvents -> ByteString -> ByteString -> IO ()
incoming park events rid token = mask_ $ do
    room <- atomically $ do
        running <- readTVar (pkAccepting park)
        let ok = sum running < maxAccepting && Map.findWithDefault 0 rid running < maxAcceptingPerId
        when ok (writeTVar (pkAccepting park) (Map.insertWith (+) rid 1 running))
        pure ok
    when room $ void $ forkIOWithUnmask $ \unmask ->
        unmask (peIncoming events rid token)
            `finally` atomically (modifyTVar' (pkAccepting park) (Map.update fewer rid))
  where
    fewer n = if n > 1 then Just (n - 1) else Nothing

------------------------------------------------------------------------
-- Circuits
------------------------------------------------------------------------

-- | Send the first message on a new connection and wait for CONNECTED, all
-- within @us@.  On any other end the connection is closed.
toCircuit :: Int -> RelayEntry -> RelayMsg -> IO (Either RelayError AnyTransport)
toCircuit us entry first = do
    limit <- allowProxy us
    r <- timeout limit $ openFresh entry >>= \case
        Left e -> pure (Left e)
        Right ch -> bracketOnError (pure ch) closeChannel $ \_ -> do
            sent <- sendFirstMsg ch first
            answer <- if sent then recvMsg ch else pure Nothing
            case answer of
                Just Connected -> Right <$> circuitOf ch (label entry)
                other -> do
                    closeChannel ch
                    pure (Left (refusal other))
    pure (maybe (Left (RelayUnreachable "timed out")) id r)

-- | The second connection for an INCOMING.
relayAccept :: RelayEntry -> ByteString -> IO (Either RelayError AnyTransport)
relayAccept entry token
    | BS.length token /= tokenLen = pure (Left RelayProtocolError)
    | otherwise = toCircuit relayResponseTimeoutUs entry (Accept token)

-- | Join the first of 1 to 'connectMax' ids that is parked.
relayJoin :: RelayEntry -> [ByteString] -> IO (Either RelayError AnyTransport)
relayJoin entry ids
    | isNothing (decodeRelayMsg (encodeRelayMsg (Connect ids)))
      || any ((/= ridLen) . BS.length) ids = pure (Left RelayProtocolError)
    | otherwise = toCircuit relayJoinTimeoutUs entry (Connect ids)

------------------------------------------------------------------------
-- REACH
------------------------------------------------------------------------

-- | Ask a relay to dial @port@ at the address this connection comes from and
-- expect @keys@ there; with @listMe@ it also lists us in HELPERS_ARE.  The
-- answer is that address, or 'Nothing' when the check failed.
relayReach :: RelayEntry -> (ByteString, ByteString) -> Bool -> Word16
           -> IO (Either RelayError (Maybe ByteString))
relayReach entry keys listMe port = openRelay entry keys >>= \case
    Left e -> pure (Left e)
    Right ch -> do
        answer <- ask ch `finally` closeChannel ch
        pure $ case answer of
            Just (Reached found) -> Right found
            other -> Left (refusal other)
  where
    ask ch = do
        sent <- sendFirstMsg ch (Reach listMe port)
        if sent then maybe Nothing id <$> timeout relayResponseTimeoutUs (recvMsg ch) else pure Nothing

-- | Whether the relay of @entry@ answers there and holds its key: a handshake
-- with a fresh key, nothing sent after it.
relayProves :: RelayEntry -> IO Bool
relayProves entry = do
    fresh <- genNodeIdentity
    bracket
        (connectWithTimeoutUs relayResponseTimeoutUs (reHost entry) (rePort entry))
        -- Shut down before closing: a silent peer must not hold the answer.
        (anyRefuse . AnyTransport)
        (\tcp -> either (const False) (const True) <$> noiseHandshakeInitiatorWhyWith relayPrologue
            (niSecret fresh) (niPublic fresh) (reKey entry) trust (AnyTransport tcp))
  where
    trust k = pure (constantEq k (reKey entry))

------------------------------------------------------------------------
-- Publishing
------------------------------------------------------------------------

-- | Give one signed record to the relay to publish (D22-08), with @keys@ as
-- our handshake key pair (a fresh one, so that the relay learns no identity).
-- @stillAllowed@ is asked before connecting and again before the record is
-- sent.  A relay that does not know the request closes the connection:
-- 'RelayProtocolError'.
relayPublish :: RelayEntry -> (ByteString, ByteString) -> ByteString -> IO Bool
             -> IO (Either RelayError ())
relayPublish entry keys record stillAllowed
    | BS.null record || BS.length record > recordMaxSize = pure (Left RelayProtocolError)
    | otherwise = do
        before <- stillAllowed
        if not before then pure (Left RelayProtocolError) else do
            eCh <- openRelay entry keys
            case eCh of
                Left e -> pure (Left e)
                Right ch -> do
                    answer <- publishOn ch `finally` closeChannel ch
                    pure $ case answer of
                        Just Published -> Right ()
                        other -> Left (refusal other)
  where
    publishOn ch = do
        allowed <- stillAllowed
        sent <- if allowed then sendFirstMsg ch (Publish record) else pure False
        if sent then maybe Nothing id <$> timeout relayResponseTimeoutUs (recvMsg ch) else pure Nothing

refusal :: Maybe RelayMsg -> RelayError
refusal (Just (Refused r)) = RelayRefusedWith r
refusal _ = RelayProtocolError

label :: RelayEntry -> String
label entry = "relay:" ++ renderHostPort (reHost entry) (rePort entry)
