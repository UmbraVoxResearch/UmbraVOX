-- SPDX-License-Identifier: Apache-2.0
-- | Live relay (T04 package 1, MVP item 2): protocol codec, rendezvous ids,
-- entries, and the relay server and client over real localhost TCP,
-- including the pinned chat handshake through a circuit and every limit.
module Test.Network.LiveRelay (runTests) where

import Data.IORef (modifyIORef', newIORef, readIORef)
import qualified Network.Socket.ByteString as NSB
import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, finally, try)
import Control.Monad (unless, void)
import qualified Data.ByteString as BS
import qualified Network.Socket as NS
import Data.Maybe (catMaybes, isJust, isNothing)
import GHC.Clock (getMonotonicTime)
import System.Timeout (timeout)

import qualified Test.Network.LiveRelayLimits as Limits
import qualified Test.Network.RelayPublish as Publish
import Test.Util (assertEq)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Pin (Fingerprint, identityFingerprint)
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), genNodeIdentity)
import UmbraVox.Network.LiveRelay.Client
import UmbraVox.Network.LiveRelay.Protocol
import UmbraVox.Network.LiveRelay.Server
import UmbraVox.Network.Noise (noiseHandshakeInitiatorWhy, noiseHandshakeResponder)
import UmbraVox.Identity.Pin (InvEndpoint(..))
import UmbraVox.Chat.Session (recvChatMessage, sendChatMessage)
import UmbraVox.Network.Transport.Loopback (newLoopbackPair)
import UmbraVox.Protocol.CBOR (encodeMessage)
import UmbraVox.TUI.Handshake (getW32BE)
import UmbraVox.Network.PresenceHint
import UmbraVox.Network.Rendezvous.Client (encodeEndpointPayload)
import UmbraVox.Network.Transport
    (TCPListener, TCPTransport(..), accept, closeListener, connectWithTimeoutUs, listenOn, recv)
import UmbraVox.Network.TransportClass (AnyTransport(..), anyClose, anyRecv, anySend)
import UmbraVox.Protocol.Handshake (genIdentity, handshakeInitiator, handshakeInitiatorPinned, handshakeResponderOpen)

runTests :: IO Bool
runTests = do
    putStrLn "Network.LiveRelay"
    putStrLn (replicate 40 '-')
    results <- sequence
        [ testCodec
        , testRid
        , testEntry
        , testHints
        , testCircuit
        , testLargestMessage
        , testRefusals
        , testReplayedReserve
        , testCircuitsStayApart
        , testPolicy
        , testNewestWins
        , testKeyQuota
        , testExpiry
        , testByteBudget
        , testFirstMessageDeadline
        , testPinnedHandshakeThroughRelay
        , testFastJoin
        , testHandshakeRounds
        , testShutdownWakesReader
        , testSharedAddress 19461 2
        , testSharedAddress 19462 3
        , Limits.runTests
        , Publish.runTests
        ]
    pure (and results)

-- | Bound for each network step: a hang is a failure, never a wait.
stepUs :: Int
stepUs = 20 * 1000000

-- | A relay service on @port@ with the given policy and limits.
withRelay :: Int -> RelayPolicy -> RelayLimits -> (RelayServer -> RelayEntry -> IO Bool) -> IO Bool
withRelay port policy limits act = do
    ident <- genNodeIdentity
    rs <- newRelayServer ident policy limits
    started <- startRelayService rs port
    case started of
        Left e -> do
            putStrLn ("  FAIL: relay service: " ++ e)
            pure False
        Right svc -> do
            threadDelay 50000
            ok <- act rs (RelayEntry "127.0.0.1" port (niPublic ident))
                `finally` stopRelayService svc
            -- Open finding 2026-12-18 (TODO list E): why the relay closed
            -- connections without an answer, when a test fails.
            closes <- relayCloseReasons rs
            unless ok (putStrLn ("  relay closes without an answer: " ++ show closes))
            failures <- relayHandshakeFailures
            unless ok (putStrLn ("  client handshake failures: " ++ show failures))
            pure ok

freshKeys :: IO (BS.ByteString, BS.ByteString)
freshKeys = do
    i <- genNodeIdentity
    pure (niSecret i, niPublic i)

rid1, rid2 :: BS.ByteString
rid1 = BS.replicate 32 0x31
rid2 = BS.replicate 32 0x32

testCodec :: IO Bool
testCodec = do
    let msgs = [ Reserve rid1, Connect rid2, Reserved 3900, Connected, Incoming
               , Refused RefuseQuota, Refused RefuseProtocol, Data (BS.pack [1, 2, 3])
               , Data (BS.replicate maxDataChunk 7) ]
    a <- assertEq "every message round-trips" True
        (all (\m -> decodeRelayMsg (encodeRelayMsg m) == Just m) msgs)
    let bad = [ BS.empty, BS.pack [0x01], BS.cons 0x01 (BS.replicate 31 0)
              , BS.cons 0x02 (BS.replicate 33 0), BS.pack [0x81, 0, 0, 1]
              , BS.pack [0x82, 0], BS.pack [0x8F, 9], BS.pack [0x10]
              , BS.cons 0x10 (BS.replicate (maxDataChunk + 1) 0), BS.pack [0x7F] ]
    b <- assertEq "malformed messages rejected" True (all (isNothing . decodeRelayMsg) bad)
    pure (a && b)

testRid :: IO Bool
testRid = do
    let cap = BS.replicate 32 0x5A
        keyA = BS.replicate 32 0x0A
        keyB = BS.replicate 32 0x0B
    r1 <- deriveRid cap keyA 100
    r2 <- deriveRid cap keyA 100
    r3 <- deriveRid cap keyA 101
    r4 <- deriveRid cap keyB 100
    r5 <- deriveRid (BS.replicate 32 0xA5) keyA 100
    short <- deriveRid (BS.replicate 31 0) keyA 100
    a <- assertEq "rid deterministic and 32 bytes" True (r1 == r2 && fmap BS.length r1 == Just 32)
    b <- assertEq "rid differs by epoch, relay and capability" True
        (r1 /= r3 && r1 /= r4 && r1 /= r5)
    c <- assertEq "short capability refused" Nothing short
    pure (a && b && c)

testEntry :: IO Bool
testEntry = do
    let key = BS.pack [0 .. 31]
        e = RelayEntry "relay.example" 7855 key
    a <- assertEq "entry round-trips" (Just e) (parseRelayEntry (renderRelayEntry e))
    let v6 = RelayEntry "2001:db8::1" 7855 key
    b <- assertEq "IPv6 entry round-trips" (Just v6) (parseRelayEntry (renderRelayEntry v6))
    c <- assertEq "bad entries rejected" True (all (isNothing . parseRelayEntry)
        [ "relay.example:7855", "relay.example:7855#00", "relay.example#" ++ replicate 64 '0'
        , "relay.example:0#" ++ replicate 64 '0', "relay.example:7855#" ++ replicate 64 'g' ])
    pure (a && b && c)

-- | Presence hints: round trip of every kind, the direct entry identical
-- to the card/rendezvous endpoint encoding, strict decoding.
testHints :: IO Bool
testHints = do
    let key = BS.pack [0 .. 31]
        ep = InvEndpoint "198.51.100.4" 7853
        hs = [ DirectHint ep, ViaRelay (RelayEntry "relay.example" 7855 key)
             , RelayOffer (RelayEntry "2001:db8::7" 7855 key) ]
        enc = encodeHints hs
    a <- assertEq "hints round-trip" (Just hs) (enc >>= decodeHints)
    b <- assertEq "direct hint is the endpoint encoding" (Just (encodeEndpointPayload ep))
        (encodeHints [DirectHint ep])
    c <- assertEq "directEndpoints keeps the addresses" [ep] (directEndpoints hs)
    let bytes = maybe BS.empty id enc
        -- byte 5 is the version of the first entry
        unknownVersion = BS.take 5 bytes <> BS.singleton 9 <> BS.drop 6 bytes
        bad = [ BS.empty, BS.take (BS.length bytes - 1) bytes, bytes <> BS.pack [0]
              , unknownVersion ]
    d <- assertEq "truncated, padded or unknown entries rejected" True
        (all (isNothing . decodeHints) bad)
    e <- assertEq "a relay key that is not 32 bytes is not encoded" Nothing
        (encodeHints [ViaRelay (RelayEntry "r" 1 (BS.pack [1]))])
    f <- assertEq "an empty host is not encoded" Nothing
        (encodeHints [DirectHint (InvEndpoint "" 1)])
    pure (a && b && c && d && e && f)

-- | Park, join, both directions (one write larger than a DATA chunk), and
-- the end of the circuit when one side closes.
testCircuit :: IO Bool
testCircuit = withRelay 19431 RelayPublic defaultRelayLimits $ \rs entry -> do
    keys <- freshKeys
    eRv <- relayReserve entry keys rid1
    case eRv of
        Left e -> failWith ("reserve: " ++ show e)
        Right rv -> do
            a <- assertEq "reservation lifetime announced" 3900 (reservationSeconds rv)
            (parked, _) <- relayCounts rs
            b <- assertEq "one connection parked" 1 parked
            incoming <- newEmptyMVar
            _ <- forkIO (awaitCircuit rv >>= putMVar incoming)
            eJoin <- relayJoin entry rid1
            mParkedSide <- timeout stepUs (takeMVar incoming)
            case (eJoin, mParkedSide) of
                (Right joiner, Just (Just parkedSide)) -> do
                    let big = BS.pack (take 40000 (cycle [0 .. 250]))
                    anySend joiner big
                    got <- recvAll parkedSide (BS.length big)
                    c <- assertEq "joiner to parked: 40000 bytes intact" big got
                    anySend parkedSide "pong"
                    back <- recvAll joiner 4
                    d <- assertEq "parked to joiner" "pong" back
                    (parkedNow, circuits) <- relayCounts rs
                    f <- assertEq "reservation consumed, one circuit" (0, 1) (parkedNow, circuits)
                    anyClose joiner
                    eof <- timeout stepUs (anyRecv parkedSide 16)
                    g <- assertEq "close ends the circuit for the other side" (Just BS.empty) eof
                    pure (a && b && c && d && f && g)
                _ -> failWith "join or incoming circuit failed"

-- | The longest text the composer takes (4096 characters of 4 bytes), one
-- byte more, and the edge of its size class, as padded chat frames: over a
-- direct connection and through the relay, whose records are smaller.
testLargestMessage :: IO Bool
testLargestMessage = withRelay 19471 RelayPublic defaultRelayLimits $ \_ entry -> do
    keys <- freshKeys
    eRv <- relayReserve entry keys rid1
    case eRv of
        Left e -> failWith ("reserve: " ++ show e)
        Right rv -> do
            incoming <- newEmptyMVar
            _ <- forkIO (awaitCircuit rv >>= putMVar incoming)
            eJoin <- relayJoin entry rid1
            mParked <- timeout stepUs (takeMVar incoming)
            (direct, other) <- newLoopbackPair "largest"
            a <- case (eJoin, mParked) of
                (Right joiner, Just (Just parked)) -> largestOver "relay" joiner parked
                _ -> failWith "join or incoming circuit failed"
            b <- largestOver "direct" (AnyTransport direct) (AnyTransport other)
            pure (a && b)

largestOver :: String -> AnyTransport -> AnyTransport -> IO Bool
largestOver label from to = do
    aliceIk <- genIdentity
    bobIk <- genIdentity
    done <- newEmptyMVar
    _ <- forkIO (handshakeResponderOpen to bobIk (const (pure True)) >>= putMVar done)
    mA <- timeout 20000000 (handshakeInitiator from aliceIk)
    mB <- timeout 20000000 (takeMVar done)
    case (mA, mB) of
        (Just a0, Just b0) -> go a0 b0 [16384, 16385, 17372, 17373]
        _ -> failWith (label ++ ": no handshake")
  where
    go _ _ [] = pure True
    go a b (n : rest) = do
        let text = BS.replicate n 0x61
        sent <- sendChatMessage a (BS.replicate 32 1) text 0
        case sent of
            Left e -> failWith (show e)
            Right (a', wire) -> do
                _ <- forkIO (anySend from (encodeMessage wire))
                len <- recvAll to 4
                body <- recvAll to (fromIntegral (getW32BE len))
                got <- recvChatMessage b Nothing body
                ok <- assertEq (label ++ ": " ++ show n ++ " bytes arrive, frame size by class")
                    (if n <= 17372 then 17464 else 18488, True)
                    (BS.length body, either (const False) (maybe False (\(_, _, p) -> p == text)) got)
                case got of
                    Right (Just (b', _, _)) | ok -> go a' b' rest
                    _ -> pure False

-- | Unknown and consumed ids, and a wrong relay key.
testRefusals :: IO Bool
testRefusals = withRelay 19432 RelayPublic defaultRelayLimits $ \_ entry -> do
    unknown <- relayJoin entry rid2
    a <- assertEq "unknown id refused" True (isRefusal RefuseUnavailable unknown)
    keys <- freshKeys
    Right rv <- relayReserve entry keys rid1
    _ <- forkIO (() <$ awaitCircuit rv)
    first <- relayJoin entry rid1
    second <- relayJoin entry rid1
    b <- assertEq "first join accepted" True (either (const False) (const True) first)
    c <- assertEq "a reservation joins once" True (isRefusal RefuseUnavailable second)
    wrongKey <- relayJoin entry { reKey = BS.replicate 32 0x44 } rid1
    d <- assertEq "wrong relay key: handshake fails" (Just RelayHandshakeFailed) (leftOf wrongKey)
    either (const (pure ())) anyClose first
    pure (a && b && c && d)

-- | UAT-20: the bytes of a reservation, recorded on the way and sent to the
-- relay again, reserve nothing.
testReplayedReserve :: IO Bool
testReplayedReserve = withRelay 19541 RelayPublic defaultRelayLimits $ \rs entry -> do
    listener <- listenOn 19542
    recorded <- newIORef BS.empty
    _ <- forkIO $ do
        down <- accept listener
        up <- connectWithTimeoutUs stepUs "127.0.0.1" 19541
        let pipe from to keep = do
                chunk <- NSB.recv (tSocket from) 4096
                unless (BS.null chunk) $ do
                    _ <- keep chunk
                    NSB.sendAll (tSocket to) chunk
                    pipe from to keep
        _ <- forkIO (void (try (pipe up down (\_ -> pure ())) :: IO (Either SomeException ())))
        void (try (pipe down up (\c -> modifyIORef' recorded (<> c))) :: IO (Either SomeException ()))
    keys <- freshKeys
    eRv <- relayReserve entry { rePort = 19542 } keys rid1
    case eRv of
        Left e -> failWith ("reserve: " ++ show e)
        Right rv -> do
            (parked, _) <- relayCounts rs
            incoming <- newEmptyMVar
            _ <- forkIO (awaitCircuit rv >>= putMVar incoming)
            joined <- relayJoin entry rid1
            either (const (pure ())) anyClose joined
            bytes <- readIORef recorded
            again <- connectWithTimeoutUs stepUs "127.0.0.1" 19541
            NSB.sendAll (tSocket again) bytes
            threadDelay 1000000
            (replayed, _) <- relayCounts rs
            late <- relayJoin entry rid1
            closeListener listener
            void (try (anyClose (AnyTransport again)) :: IO (Either SomeException ()))
            assertEq "the original reserves; its replay reserves nothing"
                (1, False, 0, True)
                (parked, BS.null bytes, replayed, isRefusal RefuseUnavailable late)

-- | UAT-20: two circuits at once carry only their own bytes.
testCircuitsStayApart :: IO Bool
testCircuitsStayApart = withRelay 19543 RelayPublic defaultRelayLimits $ \_ entry -> do
    let open rid = do
            keys <- freshKeys
            rv <- relayReserve entry keys rid >>= either (ioError . userError . show) pure
            incoming <- newEmptyMVar
            _ <- forkIO (awaitCircuit rv >>= putMVar incoming)
            joiner <- relayJoin entry rid >>= either (ioError . userError . show) pure
            parked <- timeout stepUs (takeMVar incoming)
            case parked of
                Just (Just p) -> pure (joiner, p)
                _ -> ioError (userError "no incoming circuit")
    (j1, p1) <- open rid1
    (j2, p2) <- open rid2
    anySend j1 "first"
    anySend j2 "other"
    anySend p2 "reply2"
    anySend p1 "reply1"
    got <- mapM (\(t, n) -> timeout stepUs (recvAll t n)) [(p1, 5), (p2, 5), (j1, 6), (j2, 6)]
    mapM_ anyClose [j1, j2]
    assertEq "each side reads its own circuit"
        [Just "first", Just "other", Just "reply1", Just "reply2"] got

-- | Relaying for contacts: only allowed keys may park; joining needs no key.
testPolicy :: IO Bool
testPolicy = do
    allowedKeys <- freshKeys
    let policy = RelayForKeys (\k -> pure (k == snd allowedKeys))
    withRelay 19433 policy defaultRelayLimits $ \_ entry -> do
        strangerKeys <- freshKeys
        stranger <- relayReserve entry strangerKeys rid1
        a <- assertEq "stranger may not park" (Just (RelayRefusedWith RefuseNotAllowed))
            (leftOfR stranger)
        eRv <- relayReserve entry allowedKeys rid1
        case eRv of
            Left e -> failWith ("allowed reserve: " ++ show e)
            Right rv -> do
                _ <- forkIO (() <$ awaitCircuit rv)
                joined <- relayJoin entry rid1
                b <- assertEq "anyone with the id may join" True (either (const False) (const True) joined)
                either (const (pure ())) anyClose joined
                pure (a && b)

-- | A second reservation for the same id replaces the first.
testNewestWins :: IO Bool
testNewestWins = withRelay 19434 RelayPublic defaultRelayLimits $ \_ entry -> do
    k1 <- freshKeys
    k2 <- freshKeys
    Right old <- relayReserve entry k1 rid1
    oldDone <- newEmptyMVar
    _ <- forkIO (awaitCircuit old >>= putMVar oldDone)
    Right new <- relayReserve entry k2 rid1
    oldResult <- timeout stepUs (takeMVar oldDone)
    a <- assertEq "replaced reservation ends" True (maybe False isNothing oldResult)
    newDone <- newEmptyMVar
    _ <- forkIO (awaitCircuit new >>= putMVar newDone)
    joined <- relayJoin entry rid1
    newResult <- timeout stepUs (takeMVar newDone)
    b <- assertEq "join reaches the newest reservation" True
        (either (const False) (const True) joined && maybe False isJust newResult)
    either (const (pure ())) anyClose joined
    pure (a && b)

-- | At most N parked connections per client key.
testKeyQuota :: IO Bool
testKeyQuota = withRelay 19435 RelayPublic defaultRelayLimits { rlMaxReservationsPerKey = 2 } $ \_ entry -> do
    keys <- freshKeys
    r1 <- relayReserve entry keys rid1
    r2 <- relayReserve entry keys rid2
    r3 <- relayReserve entry keys (BS.replicate 32 0x33)
    a <- assertEq "two reservations admitted" True (isRight r1 && isRight r2)
    b <- assertEq "third refused by the per-key quota" (Just (RelayRefusedWith RefuseQuota))
        (leftOfR r3)
    pure (a && b)

-- | A reservation ends at its lifetime; afterwards the id is unknown.
testExpiry :: IO Bool
testExpiry = withRelay 19436 RelayPublic defaultRelayLimits { rlReservationSeconds = 1 } $ \_ entry -> do
    keys <- freshKeys
    Right rv <- relayReserve entry keys rid1
    ended <- timeout (5 * 1000000) (awaitCircuit rv)
    a <- assertEq "reservation ends at its lifetime" True (maybe False isNothing ended)
    late <- relayJoin entry rid1
    b <- assertEq "expired id refused" True (isRefusal RefuseUnavailable late)
    pure (a && b)

-- | A circuit ends when its byte budget is spent.
testByteBudget :: IO Bool
testByteBudget = withRelay 19437 RelayPublic defaultRelayLimits { rlCircuitBytes = 1000 } $ \_ entry -> do
    keys <- freshKeys
    Right rv <- relayReserve entry keys rid1
    incoming <- newEmptyMVar
    _ <- forkIO (awaitCircuit rv >>= putMVar incoming)
    Right joiner <- relayJoin entry rid1
    Just (Just parkedSide) <- timeout stepUs (takeMVar incoming)
    _ <- try (anySend joiner (BS.replicate 5000 9)) :: IO (Either SomeException ())
    got <- recvAll parkedSide 5000
    assertEq "no more than the budget is forwarded, then the circuit ends" True
        (BS.length got <= 1000)

-- | A connection that never completes a handshake is closed at the
-- first-message deadline.
testFirstMessageDeadline :: IO Bool
testFirstMessageDeadline = withRelay 19438 RelayPublic defaultRelayLimits { rlFirstMessageSeconds = 1 } $ \_ _ -> do
    r <- try (connectWithTimeoutUs stepUs "127.0.0.1" 19438)
    case r of
        Left (e :: SomeException) -> failWith ("connect: " ++ show e)
        Right tcp -> do
            got <- timeout (5 * 1000000) (recv tcp 16)
            assertEq "silent connection closed by the relay" (Just BS.empty) got

-- | The pinned chat handshake runs through a circuit unchanged: Alice
-- (joiner) pins Bob; Bob (parked) accepts only Alice's key.  A circuit to
-- Bob pinned to another identity fails.
testPinnedHandshakeThroughRelay :: IO Bool
testPinnedHandshakeThroughRelay = withRelay 19439 RelayPublic defaultRelayLimits $ \_ entry -> do
    alice <- genIdentity
    bob <- genIdentity
    carol <- genIdentity
    mBobFp <- identityFingerprint (ikEd25519Public bob) (ikX25519Public bob)
    mCarolFp <- identityFingerprint (ikEd25519Public carol) (ikX25519Public carol)
    case (mBobFp, mCarolFp) of
        (Just bobFp, Just carolFp) -> do
            ok <- attempt entry alice bob bobFp
            a <- assertEq "pinned handshake through the relay" (True, True) ok
            wrong <- attempt entry alice bob carolFp
            b <- assertEq "pin to another identity fails through the relay" False (fst wrong)
            pure (a && b)
        _ -> failWith "fingerprints unavailable"
  where
    attempt entry alice bob pin = do
        keys <- freshKeys
        eRv <- relayReserve entry keys rid1
        case eRv of
            Left e -> do
                putStrLn ("  reserve: " ++ show e)
                pure (False, False)
            Right rv -> do
                bobDone <- newEmptyMVar
                _ <- forkIO $ do
                    m <- awaitCircuit rv
                    r <- case m of
                        Nothing -> pure False
                        Just t -> do
                            s <- try (handshakeResponderOpen t bob
                                    (\k -> pure (k == ikX25519Public alice)))
                            anyClose t
                            pure (either (\(_ :: SomeException) -> False) (const True) s)
                    putMVar bobDone r
                eJoin <- relayJoin entry rid1
                aliceOk <- case eJoin of
                    Left _ -> pure False
                    Right t -> do
                        s <- timeout stepUs (try (handshakeInitiatorPinned t alice (Just pin)))
                        anyClose t
                        pure (case s of
                            Just (Right _) -> True
                            Just (Left (_ :: SomeException)) -> False
                            Nothing -> False)
                bobOk <- timeout stepUs (takeMVar bobDone)
                pure (aliceOk, bobOk == Just True)

-- | Regression for the two ordering findings of 2026-12-17: join the
-- moment the relay shows the reservation, and have the parked side send as
-- soon as INCOMING arrives; the reservation must still be acknowledged and
-- the joiner must still see CONNECTED before any data.  Twenty rounds.
testFastJoin :: IO Bool
testFastJoin = withRelay 19440 RelayPublic defaultRelayLimits $ \rs entry -> do
    results <- mapM (const (fastJoinRound rs entry)) [1 .. 20 :: Int]
    mapM_ (\(i, r) -> putStrLn ("  fast join round " ++ show i ++ ": " ++ r))
        [ (i, r) | (i, r) <- zip [1 :: Int ..] results, r /= "ok" ]
    assertEq "20 immediate joins, each acknowledged in order" 20 (length (filter (== "ok") results))

-- | One round of 'testFastJoin'.  The join follows the reservation at once
-- (5 ms polls); the wait itself is bounded like every other step (it was
-- 1 s).  A rare failure of this test is an open finding (TODO list E).
fastJoinRound :: RelayServer -> RelayEntry -> IO String
fastJoinRound rs entry = do
    keys <- freshKeys
    reserved <- newEmptyMVar
    _ <- forkIO (fastJoinParked rs entry keys reserved)
    parked <- waitParked rs (stepUs `div` 5000)
    j <- if parked then relayJoin entry rid1 else pure (Left RelayProtocolError)
    got <- case j of
        Right t -> do
            b <- recvAll t 5
            anyClose t
            pure (if b == "hello" then "ok" else "received " ++ show b)
        Left e -> pure ((if parked then "join: " else "never parked: ") ++ show e)
    r <- timeout stepUs (takeMVar reserved)
    waitGone rs (200 :: Int)
    pure (case (got, r) of
        ("ok", Just "ok") -> "ok"
        _ -> "joiner " ++ got ++ "; parked side " ++ maybe "no answer in time" id r)

-- | The parked side of a 'fastJoinRound': reserve, then send as soon as
-- INCOMING arrives.
fastJoinParked :: RelayServer -> RelayEntry -> (BS.ByteString, BS.ByteString) -> MVar String -> IO ()
fastJoinParked rs entry keys reserved = do
    t0 <- getMonotonicTime
    r <- relayReserve entry keys rid1
    t1 <- getMonotonicTime
    counts <- relayCounts rs
    case r of
        Left e -> putMVar reserved ("reserve: " ++ show e ++ " after "
            ++ show (round ((t1 - t0) * 1000) :: Int) ++ " ms; relay (parked, circuits) "
            ++ show counts)
        Right rv -> do
            putMVar reserved "ok"
            m <- awaitCircuit rv
            maybe (pure ()) (\t -> anySend t "hello" >> threadDelay 200000 >> anyClose t) m

waitParked :: RelayServer -> Int -> IO Bool
waitParked _ 0 = pure False
waitParked rs n = do
    (p, _) <- relayCounts rs
    if p >= 1 then pure True else threadDelay 5000 >> waitParked rs (n - 1)

waitGone :: RelayServer -> Int -> IO ()
waitGone _ 0 = pure ()
waitGone rs n = do
    (p, c) <- relayCounts rs
    if p == 0 && c == 0 then pure () else threadDelay 10000 >> waitGone rs (n - 1)

-- | 40 rounds of park, join and the full pinned PQXDH handshake, each
-- round under the step bound: a relayed handshake must never stall
-- (relay-runtime saw one stall in about seven runs, 2026-12-17).
testHandshakeRounds :: IO Bool
testHandshakeRounds = withRelay 19446 RelayPublic defaultRelayLimits $ \rs entry -> do
    alice <- genIdentity
    bob <- genIdentity
    mBobFp <- identityFingerprint (ikEd25519Public bob) (ikX25519Public bob)
    case mBobFp of
        Nothing -> failWith "fingerprint unavailable"
        Just bobFp -> do
            results <- mapM (const (handshakeRound rs entry alice bob bobFp)) [1 .. 40 :: Int]
            mapM_ (\(i, r) -> putStrLn ("  round " ++ show i ++ ": " ++ r))
                [ (i, r) | (i, r) <- zip [1 :: Int ..] results, r /= "ok" ]
            assertEq "40 relayed handshakes, none stalled" 40 (length (filter (== "ok") results))

handshakeRound :: RelayServer -> RelayEntry -> IdentityKey -> IdentityKey -> Fingerprint -> IO String
handshakeRound rs entry alice bob bobFp = do
    keys <- freshKeys
    eRv <- relayReserve entry keys rid2
    case eRv of
        Left e -> pure ("reserve: " ++ show e)
        Right rv -> do
            bobDone <- newEmptyMVar
            _ <- forkIO (handshakeBob rv alice bob >>= putMVar bobDone)
            eJoin <- relayJoin entry rid2
            a <- either (pure . ("join: " ++) . show) (handshakeAlice alice bobFp) eJoin
            b <- maybe "bob: no result" id <$> timeout (2 * stepUs) (takeMVar bobDone)
            waitGone rs (200 :: Int)
            pure (if a == "ok" && b == "ok" then "ok" else a ++ " / " ++ b)

handshakeBob :: Reservation -> IdentityKey -> IdentityKey -> IO String
handshakeBob rv alice bob = do
    m <- awaitCircuit rv
    case m of
        Nothing -> pure "bob: no circuit"
        Just t -> do
            s <- timeout stepUs (try (handshakeResponderOpen t bob
                    (\k -> pure (k == ikX25519Public alice))))
            anyClose t
            pure (stepResult "bob" s)

handshakeAlice :: IdentityKey -> Fingerprint -> AnyTransport -> IO String
handshakeAlice alice bobFp t = do
    s <- timeout stepUs (try (handshakeInitiatorPinned t alice (Just bobFp)))
    anyClose t
    pure (stepResult "alice" s)

stepResult :: String -> Maybe (Either SomeException a) -> String
stepResult who s = case s of
    Nothing -> who ++ ": stalled"
    Just (Left e) -> who ++ ": " ++ show e
    Just (Right _) -> "ok"

-- | Finding 2026-12-19 (the rare failures of the fast-join rounds): a
-- connection is closed by the thread that reads it, and another thread
-- ends it with 'shutdownChannel' (the relay's other side, a replacement,
-- the expiry, the watchdog).  On a real TCP pair with the protocol's
-- channel: a reader blocked in 'recvMsg' is woken with the end of the
-- stream, its next send fails, the peer sees the end of the stream, and
-- the owner's 'closeChannel' still runs.  Before, the relay closed a
-- connection from the other side's thread: a reader woken after that
-- close could read a new connection that had reused the descriptor
-- number (the hazard D5 found for UDP).
testShutdownWakesReader :: IO Bool
testShutdownWakesReader = withPair 19447 $ \srv cli -> do
    let tS = AnyTransport srv
        tC = AnyTransport cli
    ready <- newEmptyMVar
    seen <- newEmptyMVar
    mayClose <- newEmptyMVar
    closed <- newEmptyMVar
    (sec, pub) <- freshKeys
    _ <- forkIO (shutdownOwner tS sec pub ready seen mayClose closed)
    eChC <- initiatorChannel tC pub
    case eChC of
        Left e -> failWith e
        Right chC -> do
            mCh <- timeout stepUs (takeMVar ready)
            case mCh of
                Nothing -> failWith "the owner's handshake did not complete"
                Just (Left e) -> failWith e
                Just (Right ch) -> do
                    shutdownChannel ch
                    r <- timeout stepUs (takeMVar seen)
                    -- The owner is awake and waits for 'mayClose': only
                    -- 'shutdownChannel' can have closed the socket here.
                    a <- assertEq "shutdownChannel ends the session, not the socket"
                        True =<< socketOpen srv
                    putMVar mayClose ()
                    b <- assertEq "a reader blocked in recvMsg is woken with the end of the stream"
                            (Just (Nothing, False)) r
                    eoc <- timeout stepUs (recvMsg chC)
                    c <- assertEq "the peer sees the end of the stream" (Just Nothing) eoc
                    -- The initiator closes first, so the owner's close (a
                    -- graceful one: it waits for the peer's FIN) is short.
                    closeChannel chC
                    done <- timeout stepUs (takeMVar closed)
                    d <- assertEq "the owner still closes its channel" (Just ()) done
                    e <- assertEq "the owner's close closed the socket" False =<< socketOpen srv
                    pure (a && b && c && d && e)

-- | The responder's thread, the owner of its channel: handshake, hand the
-- channel to the test, read (blocked until the test ends the session),
-- try a send (it must fail), close once when the test allows it.
shutdownOwner :: AnyTransport -> BS.ByteString -> BS.ByteString
              -> MVar (Either String Channel) -> MVar (Maybe RelayMsg, Bool)
              -> MVar () -> MVar () -> IO ()
shutdownOwner t sec pub ready seen mayClose closed = do
    mHs <- noiseHandshakeResponder sec pub t
    case mHs of
        Nothing -> putMVar ready (Left "responder handshake failed")
        Just (ns, peer) -> do
            ch <- newChannel t ns peer
            putMVar ready (Right ch)
            m <- recvMsg ch
            ok <- sendMsg ch Connected
            putMVar seen (m, ok)
            takeMVar mayClose
            closeChannel ch
            putMVar closed ()

-- | The initiator's channel over @t@, trusting the given responder key.
initiatorChannel :: AnyTransport -> BS.ByteString -> IO (Either String Channel)
initiatorChannel t responderKey = do
    (sec, pub) <- freshKeys
    hs <- noiseHandshakeInitiatorWhy sec pub responderKey (\_ -> pure True) t
    case hs of
        Left why -> pure (Left ("initiator handshake: " ++ why))
        Right ns -> Right <$> newChannel t ns responderKey

-- | Whether a TCP transport's socket is still open (the network library
-- sets the descriptor of a closed socket to -1).
socketOpen :: TCPTransport -> IO Bool
socketOpen t = (>= 0) <$> NS.withFdSocket (tSocket t) pure

-- | A TCP pair over localhost: @act@ gets the accepted side and the
-- connected side; both are closed afterwards.
withPair :: Int -> (TCPTransport -> TCPTransport -> IO Bool) -> IO Bool
withPair port act = do
    r <- try (listenOn port) :: IO (Either SomeException TCPListener)
    case r of
        Left e -> failWith ("listen on " ++ show port ++ ": " ++ show e)
        Right listener -> do
            accepted <- newEmptyMVar
            _ <- forkIO $ do
                a <- try (accept listener) :: IO (Either SomeException TCPTransport)
                putMVar accepted a
            eC <- try (connectWithTimeoutUs stepUs "127.0.0.1" port)
                    :: IO (Either SomeException TCPTransport)
            a <- takeMVar accepted
            closeListener listener
            case (eC, a) of
                (Right c, Right srv) -> do
                    ok <- act srv c `finally` mapM_ (\t -> void (try (anyClose t)
                            :: IO (Either SomeException ()))) [AnyTransport srv, AnyTransport c]
                    pure ok
                _ -> failWith "TCP pair"

------------------------------------------------------------------------

recvAll :: AnyTransport -> Int -> IO BS.ByteString
recvAll t n = go []
  where
    go acc
        | sum (map BS.length acc) >= n = pure (BS.concat (reverse acc))
        | otherwise = do
            m <- timeout stepUs (anyRecv t (n - sum (map BS.length acc)))
            case m of
                Just c | not (BS.null c) -> go (c : acc)
                _ -> pure (BS.concat (reverse acc))

failWith :: String -> IO Bool
failWith msg = do
    putStrLn ("  FAIL: " ++ msg)
    pure False

isRight :: Either a b -> Bool
isRight = either (const False) (const True)

isRefusal :: RefuseReason -> Either RelayError a -> Bool
isRefusal r (Left (RelayRefusedWith r')) = r == r'
isRefusal _ _ = False

leftOf :: Either RelayError a -> Maybe RelayError
leftOf = either Just (const Nothing)

leftOfR :: Either RelayError Reservation -> Maybe RelayError
leftOfR = leftOf

-- | Finding WF-05: @n@ clients behind one address (a NAT), each parking the
-- 16 padded slots, then each joining a slot of the next one.  All must
-- park and all must join.  Before the surplus pool the address had 32
-- places in all: the second client's joins and the third client entirely
-- were refused.
testSharedAddress :: Int -> Int -> IO Bool
testSharedAddress port n = withRelay port RelayPublic defaultRelayLimits $ \_ entry -> do
    let rid c i = BS.pack ([fromIntegral c, fromIntegral i] ++ replicate 30 0x77)
    parked <- mapM (\c -> mapM (parkOne entry . rid c) [1 .. 16 :: Int]) [1 .. n]
    a <- assertEq (show n ++ " clients behind one address each park 16 slots")
        (replicate n 16) (map length (map (filter isJust) parked))
    joins <- mapM (\c -> relayJoin entry (rid (c `mod` n + 1) (1 :: Int))) [1 .. n]
    b <- assertEq (show n ++ " clients behind one address each join through the relay")
        n (length (filter isRight joins))
    mapM_ (either (const (pure ())) anyClose) joins
    mapM_ cancelReservation (catMaybes (concat parked))
    pure (a && b)
  where
    parkOne entry r = do
        keys <- freshKeys
        either (const Nothing) Just <$> relayReserve entry keys r
