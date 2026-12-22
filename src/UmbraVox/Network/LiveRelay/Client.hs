-- SPDX-License-Identifier: Apache-2.0
-- | Live relay client (T04 package 1, MVP item 2).
--
-- 'relayReserve' parks a connection at a relay under a rendezvous id and
-- 'awaitCircuit' waits until a contact joins it; 'relayJoin' joins one.
-- Either side then holds a 'RelayCircuit', an ordinary transport over
-- which the pinned end-to-end chat handshake runs unchanged, so the relay
-- only ever forwards ciphertext it cannot read.
--
-- The relay itself is authenticated by its static key (Noise IK against
-- the key of the configured entry).  A joiner always uses a fresh key, so
-- the relay learns nothing about who joins beyond the address.
module UmbraVox.Network.LiveRelay.Client
    ( RelayError(..)
    , Reservation
    , reservationSeconds
    , relayReserve
    , awaitCircuit
    , cancelReservation
    , relayJoin
    , relayPublish
    , RelayCircuit
    , relayResponseTimeoutUs
    , relayHandshakeFailures
    ) where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Exception (SomeException, finally, onException, try)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import System.IO.Unsafe (unsafePerformIO)
import Data.Word (Word32)
import System.Timeout (timeout)

import UmbraVox.Crypto.ConstantTime (constantEq)
import UmbraVox.Protocol.Encoding (renderHostPort)
import UmbraVox.Network.DHT.Record (recordMaxSize)
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), genNodeIdentity)
import UmbraVox.Network.LiveRelay.Protocol
import UmbraVox.Network.Noise (noiseHandshakeInitiatorWhy)
import UmbraVox.Network.Transport (connectWithTimeoutUs)
import UmbraVox.Network.TransportClass (AnyTransport(..), TransportHandle(..), anyClose)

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

-- | A connection parked at a relay.
data Reservation = Reservation
    { rvChannel :: !Channel
    , rvSeconds :: !Word32
    , rvLabel   :: !String
    }

-- | How long the relay holds the reservation.
reservationSeconds :: Reservation -> Word32
reservationSeconds = rvSeconds

-- | Connect and authenticate the relay.  The static key pair is ours:
-- our identity's X25519 key at a relay that serves our contacts, a fresh
-- key otherwise.
openRelay :: RelayEntry -> (ByteString, ByteString) -> IO (Either RelayError Channel)
openRelay entry (sec, pub) = do
    r <- trySync (connectWithTimeoutUs relayResponseTimeoutUs (reHost entry) (rePort entry))
    case r of
        Left e -> pure (Left (RelayUnreachable (show e)))
        Right tcp -> do
            let t = AnyTransport tcp
                trust k = pure (constantEq k (reKey entry))
            hs <- timeout relayResponseTimeoutUs
                (trySync (noiseHandshakeInitiatorWhy sec pub (reKey entry) trust t))
                `onException` anyClose t
            case hs of
                Just (Right (Right ns)) -> Right <$> newChannel t ns (reKey entry)
                _ -> do
                    noteHandshakeFailure $ case hs of
                        Nothing -> "timeout"
                        Just (Left e) ->
                            "exception: " ++ takeWhile (/= '\n') (show e)
                        Just (Right (Left why)) -> why
                    _ <- try (anyClose t) :: IO (Either SomeException ())
                    pure (Left RelayHandshakeFailed)

-- | Why this process's handshakes with relays failed, by reason (the
-- live-relay finding of 2026-12-18, TODO list E: printed by the tests when
-- a round fails).  Kept in memory, never logged or sent.
relayHandshakeFailures :: IO (Map.Map String Int)
relayHandshakeFailures = readIORef handshakeFailureCounts

handshakeFailureCounts :: IORef (Map.Map String Int)
handshakeFailureCounts = unsafePerformIO (newIORef Map.empty)
{-# NOINLINE handshakeFailureCounts #-}

noteHandshakeFailure :: String -> IO ()
noteHandshakeFailure why =
    atomicModifyIORef' handshakeFailureCounts (\m -> (Map.insertWith (+) why 1 m, ()))

-- | Send one request and read the answer within the response bound.
request :: Channel -> RelayMsg -> IO (Maybe RelayMsg)
request ch msg = do
    ok <- sendMsg ch msg
    if not ok then pure Nothing else do
        r <- timeout relayResponseTimeoutUs (recvMsg ch)
        pure (maybe Nothing id r)

-- | Park a connection under @rid@.
relayReserve :: RelayEntry -> (ByteString, ByteString) -> ByteString
             -> IO (Either RelayError Reservation)
relayReserve entry keys rid
    | BS.length rid /= ridLen = pure (Left RelayProtocolError)
    | otherwise = do
        eCh <- openRelay entry keys
        case eCh of
            Left e -> pure (Left e)
            Right ch -> do
                answer <- request ch (Reserve rid)
                case answer of
                    Just (Reserved secs) -> pure (Right (Reservation ch secs (label entry)))
                    other -> do
                        closeChannel ch
                        pure (Left (refusal other))

-- | Wait until a contact joins the reservation.  'Nothing' when the relay
-- ends it (expiry, replacement, shutdown) or sends anything but INCOMING.
awaitCircuit :: Reservation -> IO (Maybe AnyTransport)
awaitCircuit rv = do
    m <- recvMsg (rvChannel rv) `onException` closeChannel (rvChannel rv)
    case m of
        Just Incoming -> Just <$> circuitOf (rvChannel rv) (rvLabel rv)
        _ -> do
            closeChannel (rvChannel rv)
            pure Nothing

cancelReservation :: Reservation -> IO ()
cancelReservation = closeChannel . rvChannel

-- | Join the connection parked under @rid@, with a fresh key.
relayJoin :: RelayEntry -> ByteString -> IO (Either RelayError AnyTransport)
relayJoin entry rid
    | BS.length rid /= ridLen = pure (Left RelayProtocolError)
    | otherwise = do
        ephemeral <- genNodeIdentity
        eCh <- openRelay entry (niSecret ephemeral, niPublic ephemeral)
        case eCh of
            Left e -> pure (Left e)
            Right ch -> do
                answer <- request ch (Connect rid)
                case answer of
                    Just Connected -> Right <$> circuitOf ch (label entry)
                    other -> do
                        closeChannel ch
                        pure (Left (refusal other))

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
                    answer <- (do
                        allowed <- stillAllowed
                        if allowed then request ch (Publish record) else pure Nothing)
                        `finally` closeChannel ch
                    pure $ case answer of
                        Just Published -> Right ()
                        other -> Left (refusal other)

refusal :: Maybe RelayMsg -> RelayError
refusal (Just (Refused r)) = RelayRefusedWith r
refusal _ = RelayProtocolError

label :: RelayEntry -> String
label entry = "relay:" ++ renderHostPort (reHost entry) (rePort entry)

------------------------------------------------------------------------
-- Circuit transport
------------------------------------------------------------------------

-- | One side of an open circuit.  'thSend' splits into DATA frames;
-- 'thRecv' returns exactly the bytes asked for, fewer only at the end of
-- the circuit (any non-DATA message also ends it).
data RelayCircuit = RelayCircuit
    { rcChannel :: !Channel
    , rcBuffer  :: !(IORef ByteString)
    , rcRecv    :: !(MVar ())
    , rcLabel   :: !String
    }

circuitOf :: Channel -> String -> IO AnyTransport
circuitOf ch lbl = do
    buf <- newIORef BS.empty
    lock <- newMVar ()
    pure (AnyTransport (RelayCircuit ch buf lock lbl))

instance TransportHandle RelayCircuit where
    thSend rc bytes = mapM_ sendChunk (chunks bytes)
      where
        sendChunk c = do
            ok <- sendMsg (rcChannel rc) (Data c)
            if ok then pure () else ioError (userError "relay circuit closed")
        chunks b
            | BS.null b = []
            | otherwise = let (h, t) = BS.splitAt maxDataChunk b in h : chunks t
    -- Exactly @n@ bytes unless the circuit ends first, like the TCP
    -- transport's 'recv', on which the handshake and session framing rely.
    thRecv rc n = withMVar (rcRecv rc) $ \() -> go (max 0 n) []
      where
        go 0 acc = pure (BS.concat (reverse acc))
        go remaining acc = do
            buf <- readIORef (rcBuffer rc)
            if not (BS.null buf)
                then do
                    let (h, t) = BS.splitAt remaining buf
                    writeIORef (rcBuffer rc) t
                    go (remaining - BS.length h) (h : acc)
                else do
                    m <- recvMsg (rcChannel rc)
                    case m of
                        Just (Data bs) -> writeIORef (rcBuffer rc) bs >> go remaining acc
                        _ -> do
                            closeChannel (rcChannel rc)
                            pure (BS.concat (reverse acc))
    thClose rc = closeChannel (rcChannel rc)
    -- From another thread: end the circuit for a thread blocked in
    -- 'thRecv' (it returns what it has); that thread still closes it.
    thShutdown rc = shutdownChannel (rcChannel rc)
    thInfo = rcLabel
