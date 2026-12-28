-- SPDX-License-Identifier: Apache-2.0
-- | Publishing an own record through the user's relay (D22-08), over real
-- localhost TCP with a relay that has its own DHT state: what the publisher
-- may not send from its own address, what the relay accepts, its limits and
-- the refusals.  The DHT nodes are entries of a routing table and a sender
-- that records what it is asked.  Part of suite @live-relay@.
module Test.Network.RelayPublish (runTests) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (finally)
import Control.Monad (forM, forever)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.IORef
import Data.Maybe (isJust)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word8, Word64)
import System.Timeout (timeout)

import Test.Network.StemNet (stemNetNodes, withStemNet)
import Test.TUI.Sim.Util (mkTestState)
import Test.Util (assertEq)
import UmbraVox.Network.DHT
import UmbraVox.Network.DHT.Presence (sealPresence)
import UmbraVox.Network.DHT.RelayAnnounce (announcedRecords)
import UmbraVox.Network.DHT.Service
import UmbraVox.Network.DHT.Record (encodeRecord, signRecord)
import UmbraVox.Network.DHT.RoutingTable (insertNode)
import UmbraVox.Network.DHT.Stem
import UmbraVox.Network.DHT.StemCheck (checksStopped, dueOwnChecks, stopChecks)
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), genNodeIdentity)
import UmbraVox.Network.DHT.Types
import UmbraVox.Network.LiveRelay.Client
import UmbraVox.Network.LiveRelay.Places (publishSource)
import UmbraVox.Network.LiveRelay.Protocol hiding (RelayMsg(Pong))
import UmbraVox.Network.LiveRelay.Server
import UmbraVox.Network.Noise (noiseHandshakeResponderWith)
import UmbraVox.Network.Transport (accept, closeListener, listenOn)
import UmbraVox.Network.TransportClass (AnyTransport(..), anyClose)
import UmbraVox.Runtime.RelayNode
import UmbraVox.TUI.RuntimeRelay (publishThroughRelays)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = and <$> sequence
    [ testAccepted, testRefusals, testRecords, testLimits, testOldRelay, testConsents, testHold
    , testStopAtHold, testStopAtArrivalCheck, testKilled, testHoldOrder
    , testHashesExpire, testSources, testFreshKeys, testSwept, testPublishOnly ]

now :: IO Word64
now = floor <$> getPOSIXTime

secret, cap :: BS.ByteString
secret = BS.pack [5 .. 36]
cap = BS.replicate 32 0x4C

-- | A presence record of the owner, encoded, with its slot key.
record :: Word64 -> IO (BS.ByteString, BS.ByteString)
record t = sealPresence secret cap t 3600 "hint"
    >>= either (ioError . userError . show) (\(k, r) -> pure (k, encodeRecord r))

-- | A DHT node knowing one node in each of the networks @nets@, whose sender
-- acknowledges everything and records it.
dhtWith :: [Word8] -> IO (DHTState, IORef [DHTMessage])
dhtWith nets = do
    st <- newDHTState defaultDHTConfig (BS.replicate 32 0xEE) Nothing
    nodes <- forM nets $ \n -> do
        let key = BS.pack [n] <> BS.replicate 31 0x12
        nid <- deriveNodeId key
        pure (DHTNode nid key ("10." ++ show n ++ ".0.1:1") 0 Nothing)
    mapM_ (insertNode (dhRoutingTable st)) nodes
    logRef <- newIORef []
    installStemSender (dhStem st) $ \_ msg -> do
        atomicModifyIORef' logRef (\xs -> (msg : xs, ()))
        pure (Just (Pong (NodeId (BS.replicate 32 0))))
    pure (st, logRef)

-- | A public relay on @port@ with @limits@ and the DHT node @mDHT@.
withRelay :: Int -> RelayLimits -> Maybe DHTState -> (RelayEntry -> IO Bool) -> IO Bool
withRelay port limits mDHT act = do
    ident <- genNodeIdentity
    rs <- newRelayServer ident RelayPublic limits (pure [])
    setRelayDHT rs (pure mDHT)
    r <- startRelayService rs port
    case r of
        Left e -> assertEq "relay service" "" e
        Right svc -> act (RelayEntry "127.0.0.1" port (niPublic ident)) `finally` stopRelayService svc

give :: RelayEntry -> DHTNodeIdentity -> BS.ByteString -> IO (Either RelayError ())
give entry k value = relayPublish entry (niSecret k, niPublic k) value (pure True)

refusedAs :: RefuseReason -> Either RelayError ()
refusedAs = Left . RelayRefusedWith

-- | A publisher held back gives its record to the relay: nothing leaves from
-- the publisher itself, the relay sends one StemStore and no Store, and a
-- path that comes back to the relay is refused.
testAccepted :: IO Bool
testAccepted = do
    (relay, relayLog) <- dhtWith [1, 2, 3]
    withRelay 19581 defaultRelayLimits (Just relay) $ \entry -> do
        st <- mkTestState
        writeIORef (cfgRelayEntries (asConfig st)) [entry]
        (pub, pubLog) <- dhtWith [4]
        setRelayFallback (dhStem pub) (publishThroughRelays (asConfig st) 0)
        t <- now
        (key, _) <- record t
        sent <- publishPresence pub secret cap "hint" t (\_ m -> modifyIORef' pubLog (m :) >> pure Nothing)
        hold <- publicationHold (dhStem pub)
        fromPublisher <- readIORef pubLog
        atRelay <- readIORef relayLog
        a <- assertEq "given to the relay: no frame from the publisher, shown as sent through it"
            (Right 0, 0, Just HoldRelayed) (sent, length fromPublisher, hold)
        b <- assertEq "the relay sends one StemStore of the slot and nothing else"
            [(key, True)] [ (k, BS.length v > 0) | StemStore _ k v _ <- atRelay ]
        c <- assertEq "no Store from the relay" 0 (length [ () | Store{} <- atRelay ])
        t' <- now
        -- The record the relay sent, back at the relay.
        back <- case [ v | StemStore _ _ v _ <- atRelay ] of
            (v : _) -> do
                peer <- deriveNodeId "peer"
                Just <$> relayStem relay (Just "peerkey") peer key v 1 t'
            [] -> pure Nothing
        d <- assertEq "a stem path back to the relay is refused" (Just StemRefused) back
        pure (a && b && c && d)

testRefusals :: IO Bool
testRefusals = do
    me <- genNodeIdentity
    t <- now
    (_, value) <- record t
    a <- withRelay 19582 defaultRelayLimits Nothing $ \entry ->
        assertEq "a relay without a DHT node refuses" (refusedAs RefuseUnavailable)
            =<< give entry me value
    (few, fewLog) <- dhtWith [1, 2]
    b <- withRelay 19583 defaultRelayLimits (Just few) $ \entry -> do
        r <- give entry me value
        msgs <- readIORef fewLog
        assertEq "two networks: refused, nothing sent" (refusedAs RefuseUnavailable, 0) (r, length msgs)
    (stopped, stoppedLog) <- dhtWith [1, 2, 3]
    stopChecks (ssChecks (dhStem stopped))
    c <- withRelay 19584 defaultRelayLimits (Just stopped) $ \entry -> do
        r <- give entry me value
        msgs <- readIORef stoppedLog
        assertEq "a stopped DHT node publishes nothing" (refusedAs RefuseUnavailable, 0) (r, length msgs)
    pure (a && b && c)

-- | Only a well-signed, fresh presence record of the size bound is taken.
testRecords :: IO Bool
testRecords = do
    (relay, relayLog) <- dhtWith [1, 2, 3]
    me <- genNodeIdentity
    t <- now
    (_, value) <- record t
    (_, old) <- record (t - 7200)
    other <- either (ioError . userError . show) (pure . encodeRecord)
        =<< signRecord "uv-relay-announce-v1" secret t (t + 3600) "x"
    let bad = BS.init value <> BS.singleton (BS.last value + 1)
    withRelay 19585 defaultRelayLimits (Just relay) $ \entry -> do
        rs <- mapM (give entry me) [bad, old, other, value <> "x"]
        msgs <- readIORef relayLog
        a <- assertEq "bad signature, expired, wrong namespace, trailing bytes: refused, nothing sent"
            (replicate 4 (refusedAs RefuseProtocol), 0) (rs, length msgs)
        over <- give entry me (BS.replicate 2049 1)
        b <- assertEq "oversize is not sent" (Left RelayProtocolError) over
        c <- assertEq "nor decoded" (Nothing, Nothing)
            ( decodeRelayMsg (BS.cons 0x03 (BS.replicate 2049 1)), decodeRelayMsg (BS.pack [0x84, 0]) )
        d <- assertEq "no record, no request" Nothing (decodeRelayMsg (BS.singleton 0x03))
        good <- give entry me value
        e <- assertEq "the good record is accepted" (Right ()) good
        pure (a && b && c && d && e)

testLimits :: IO Bool
testLimits = do
    (relay, relayLog) <- dhtWith [1, 2, 3]
    k1 <- genNodeIdentity
    k2 <- genNodeIdentity
    k3 <- genNodeIdentity
    t <- now
    (_, value) <- record t
    let limits = defaultRelayLimits { rlPublishPerSource = 2, rlPublishTotal = 3 }
    withRelay 19586 limits (Just relay) $ \entry -> do
        rs <- mapM (\k -> give entry k value) [k1, k1, k1, k2, k3]
        msgs <- readIORef relayLog
        assertEq "two per source address whatever the key; refused ones send nothing"
            ( [Right (), Right (), refusedAs RefuseQuota, refusedAs RefuseQuota, refusedAs RefuseQuota], 2 )
            (rs, length msgs)

-- | A relay that does not know the request closes the connection.
testOldRelay :: IO Bool
testOldRelay = do
    ident <- genNodeIdentity
    me <- genNodeIdentity
    t <- now
    (_, value) <- record t
    listener <- listenOn 19587
    _ <- forkIO $ do
        tcp <- accept listener
        _ <- noiseHandshakeResponderWith relayPrologue (niSecret ident) (niPublic ident) (AnyTransport tcp)
        anyClose (AnyTransport tcp)
    r <- timeout (20 * 1000000) (give (RelayEntry "127.0.0.1" 19587 (niPublic ident)) me value)
    closeListener listener
    assertEq "an old relay: refused, no hang" (Just False) (either (const False) (const True) <$> r)

-- | Nothing is sent offline, locked, after a lock, in relay-only, with the
-- direct-only path or once the DHT node has stopped.
testConsents :: IO Bool
testConsents = do
    (relay, relayLog) <- dhtWith [1, 2, 3]
    t <- now
    (_, value) <- record t
    withRelay 19588 defaultRelayLimits (Just relay) $ \entry -> do
        st <- mkTestState
        let cfg = asConfig st
        writeIORef (cfgRelayEntries cfg) [entry]
        let try' g = publishThroughRelays cfg g (pure True) value
            with ref v act = do
                old <- readIORef ref
                writeIORef ref v
                act `finally` writeIORef ref old
        offline <- with (cfgOffline cfg) True (try' 0)
        locked <- with (cfgLocked cfg) True (try' 0)
        since <- try' 1
        relayOnly <- with (cfgRelayOnly cfg) True (try' 0)
        direct <- with (cfgPathMode cfg) DirectOnly (try' 0)
        none <- with (cfgRelayEntries cfg) [] (try' 0)
        (pub, _) <- dhtWith [4]
        setRelayFallback (dhStem pub) (publishThroughRelays cfg 0)
        stopChecks (ssChecks (dhStem pub))
        stoppedSent <- viaRelay (dhStem pub) value
        msgs <- readIORef relayLog
        a <- assertEq "offline, locked, since a lock, relay-only, direct-only, no relay, stopped: nothing"
            (replicate 7 False, 0)
            ([offline, locked, since, relayOnly, direct, none, stoppedSent], length msgs)
        ok <- try' 0
        b <- assertEq "and with none of these the relay takes it" True ok
        pure (a && b)

-- | The arrival check's last step, the status text and no early retry.
testHold :: IO Bool
testHold = do
    given <- newIORef (0 :: Int)
    (pub, _) <- dhtWith [1, 2, 3]
    t0 <- now
    clock <- newIORef t0
    setStemClock (dhStem pub) (readIORef clock)
    setRelayFallback (dhStem pub) (\_ _ -> modifyIORef' given (+ 1) >> pure True)
    let send _ m = pure $ case m of
            StemCheck{} -> Nothing
            _ -> Just (Pong (NodeId (BS.replicate 32 0)))
    _ <- publishPresence pub secret cap "hint" t0 send
    before <- readIORef given
    let checks s = do
            writeIORef clock s
            dueChecks pub send s >>= sequence_
    checks (t0 + 60)
    checks (t0 + 120)
    after <- readIORef given
    hold <- publicationHold (dhStem pub)
    retry <- claimEarlyRetry (dhStem pub) 900
    left <- dueOwnChecks (ssChecks (dhStem pub)) (t0 + 1000)
    a <- assertEq "given to the relay once, only at the last step" (0, 1, Just HoldRelayed, 0)
        (before, after, hold, length left)
    b <- assertEq "status text" "sent through your relay; arrival not confirmed"
        (publishHoldText HoldRelayed)
    c <- assertEq "gone out: no early retry" False retry
    pure (a && b && c)

-- | A relay that takes the request, runs @during@ and then refuses it.
refusingRelay :: Int -> IO () -> (RelayEntry -> IO a) -> IO a
refusingRelay port during act = do
    ident <- genNodeIdentity
    listener <- listenOn port
    server <- forkIO $ do
        tcp <- accept listener
        hs <- noiseHandshakeResponderWith relayPrologue (niSecret ident) (niPublic ident) (AnyTransport tcp)
        case hs of
            Just (ns, peer) -> do
                ch <- newChannel (AnyTransport tcp) ns peer
                _ <- recvFirstMsg ch
                during
                _ <- sendMsg ch (Refused RefuseUnavailable)
                closeChannel ch
            Nothing -> anyClose (AnyTransport tcp)
    act (RelayEntry "127.0.0.1" port (niPublic ident))
        `finally` (killThread server >> closeListener listener)

-- | A second relay, counting the connections it gets.
countingRelay :: Int -> (RelayEntry -> IORef Int -> IO a) -> IO a
countingRelay port act = do
    ident <- genNodeIdentity
    listener <- listenOn port
    dialled <- newIORef (0 :: Int)
    server <- forkIO $ forever $ do
        tcp <- accept listener
        atomicModifyIORef' dialled (\n -> (n + 1, ()))
        anyClose (AnyTransport tcp)
    act (RelayEntry "127.0.0.1" port (niPublic ident)) dialled
        `finally` (killThread server >> closeListener listener)

-- | Discovery switched off while the first relay is answering: the second is
-- never dialled.  Held back at once (one network).
testStopAtHold :: IO Bool
testStopAtHold = do
    st <- mkTestState
    (pub, _) <- dhtWith [4]
    refusingRelay 19589 (stopChecks (ssChecks (dhStem pub))) $ \first ->
        countingRelay 19590 $ \second dialled -> do
            writeIORef (cfgRelayEntries (asConfig st)) [first, second]
            setRelayFallback (dhStem pub) (publishThroughRelays (asConfig st) 0)
            t <- now
            _ <- publishPresence pub secret cap "hint" t (\_ _ -> pure Nothing)
            assertEq "stopped at a hold point: the second relay is not dialled" 0 =<< readIORef dialled

-- | The same from the last step of an arrival check.
testStopAtArrivalCheck :: IO Bool
testStopAtArrivalCheck = do
    st <- mkTestState
    (pub, _) <- dhtWith [1, 2, 3]
    t0 <- now
    clock <- newIORef t0
    setStemClock (dhStem pub) (readIORef clock)
    let send _ m = pure $ case m of
            StemCheck{} -> Nothing
            _ -> Just (Pong (NodeId (BS.replicate 32 0)))
    refusingRelay 19591 (stopChecks (ssChecks (dhStem pub))) $ \first ->
        countingRelay 19592 $ \second dialled -> do
            writeIORef (cfgRelayEntries (asConfig st)) [first, second]
            setRelayFallback (dhStem pub) (publishThroughRelays (asConfig st) 0)
            _ <- publishPresence pub secret cap "hint" t0 send
            mapM_ (\s -> writeIORef clock s >> dueChecks pub send s >>= sequence_) [t0 + 60, t0 + 120]
            stopped <- checksStopped (ssChecks (dhStem pub))
            a <- assertEq "the check reached the first relay" True stopped
            b <- assertEq "stopped at the last check step: the second relay is not dialled" 0
                =<< readIORef dialled
            pure (a && b)

-- | A kill while a relay is answering ends the thread: it is not taken for a
-- failure of that relay.
testKilled :: IO Bool
testKilled = do
    st <- mkTestState
    asked <- newEmptyMVar
    refusingRelay 19593 (putMVar asked () >> threadDelay (30 * 1000000)) $ \first ->
        countingRelay 19594 $ \second dialled -> do
            writeIORef (cfgRelayEntries (asConfig st)) [first, second]
            went <- newIORef False
            t <- now
            (_, value) <- record t
            publisher <- forkIO $ do
                _ <- publishThroughRelays (asConfig st) 0 (pure True) value
                writeIORef went True
            takeMVar asked
            killThread publisher
            -- Past the graceful close (up to 5 s) of the first connection.
            threadDelay 7000000
            assertEq "killed: nothing goes on, the second relay is not dialled" (False, 0)
                =<< ((,) <$> readIORef went <*> readIORef dialled)

-- | A held record is shown, and retried, before a relayed one.
testHoldOrder :: IO Bool
testHoldOrder = do
    ss <- newStemState
    noteHold ss "relayed" HoldRelayed
    noteHold ss "held" HoldSilent
    shown <- publicationHold ss
    retry <- claimEarlyRetry ss 900
    assertEq "one relayed, one held back: the held one shows and retries early"
        (Just HoldSilent, True) (shown, retry)

-- | Long-lived records do not fill the list of client hashes for longer than
-- their short keeping time.
testHashesExpire :: IO Bool
testHashesExpire = do
    ss <- newStemState
    let t = 1700000000
        keep i = noteClientRecord ss (C8.pack (show (i :: Int))) (t + 86400)
    filled <- mapM (\i -> keep i t) [1 .. maxClientRecords]
    full <- keep 0 t
    later <- keep 0 (t + 301)
    assertEq "full of day-long records; accepted again after 301 s"
        (True, False, True) (and filled, full, later)

-- | What a source is, and the limits of admission.
testSources :: IO Bool
testSources = do
    let v6 net sub = "tcp:[2001:0db8:" ++ net ++ ":" ++ sub ++ ":0000:0000:0000:0001]:5"
    a <- assertEq "IPv4 whole (also mapped), IPv6 by /48, anything else one source"
        ( ["192.0.2.1", "192.0.2.2", "192.0.2.1"], True, False, ["unknown", "unknown"] )
        ( map publishSource
            [ "tcp:192.0.2.1:5", "tcp:192.0.2.2:5"
            , "tcp:[0000:0000:0000:0000:0000:ffff:c000:0201]:5" ]
        , publishSource (v6 "0001" "0002") == publishSource (v6 "0001" "0003")
        , publishSource (v6 "0001" "0002") == publishSource (v6 "0002" "0002")
        , map publishSource ["relay:x", ""] )
    ss <- newStemState
    let t = 1700000000
        admit tag = admitSource ss 64 100 tag t
    one <- mapM (const (admit "a")) [1 .. 65 :: Int]
    other <- mapM (const (admit "b")) [1 .. 37 :: Int]
    b <- assertEq "64 for one source; another still passes, to 100 in all"
        (64, 36) (length (filter id one), length (filter id other))
    late <- admitSource ss 64 100 "a" (t + 60)
    c <- assertEq "admitted again after the window" True late
    pure (a && b && c)

-- | A fresh key for every record does not get past the source's limit.
testFreshKeys :: IO Bool
testFreshKeys = do
    (relay, relayLog) <- dhtWith [1, 2, 3]
    t <- now
    (_, value) <- record t
    withRelay 19595 defaultRelayLimits (Just relay) $ \entry -> do
        rs <- mapM (const (genNodeIdentity >>= \k -> give entry k value)) [1 .. 65 :: Int]
        msgs <- readIORef relayLog
        assertEq "fresh keys from one address: 64, then refused" (64, refusedAs RefuseQuota, 64)
            (length (filter (== Right ()) rs), last rs, length msgs)

-- | The running DHT service drops what is kept for clients, with nothing asked.
testSwept :: IO Bool
testSwept = do
    r <- startDHTService (defaultDHTServiceConfig 19596) Nothing
    case r of
        Left e -> assertEq "DHT service" "" e
        Right dsv -> flip finally (stopDHTService dsv) $ do
            let ss = dhStem (dsvState dsv)
            t <- now
            _ <- admitSource ss 64 100 "a" t
            _ <- noteClientRecord ss "h" (t + 86400) t
            before <- relayClientCounts ss
            setStemClock ss (pure (t + 301))
            threadDelay 2500000
            after <- relayClientCounts ss
            assertEq "swept while idle" ((1, 1), (0, 0)) (before, after)

-- | With relay_publish alone a client record goes out and nothing announces
-- the relay.
testPublishOnly :: IO Bool
testPublishOnly = do
    let base = defaultRelayNodeConfig { rnPublish = True, rnDHTPort = 19600 }
    ident <- genNodeIdentity
    refused <- startRelayDHTNode base ident
    a <- assertEq "relay_publish without bootstrap nodes is refused"
        (Left "relay: relay_publish needs dht_bootstrap nodes (host:port#key)") (() <$ refused)
    off <- startRelayDHTNode defaultRelayNodeConfig ident
    b <- assertEq "off by default: no DHT node" (Right False) (isJust <$> off)
    r <- startDHTService (defaultDHTServiceConfig 19597) Nothing
    c <- case r of
        Left e -> assertEq "DHT service" "" e
        Right first -> flip finally (stopDHTService first) $
            withStemNet first (19598, 19599) (defaultDHTServiceConfig 19597) publishOnly
                >>= maybe (pure False) pure
    pure (a && b && c)
  where
    publishOnly services = do
        let specs = [ dhtAddress n ++ "#" ++ encodeHex (niPublic (dsvIdentity s))
                    | (s, n) <- zip services (stemNetNodes services) ]
        ident <- genNodeIdentity
        started <- startRelayDHTNode defaultRelayNodeConfig
            { rnPublish = True, rnDHTPort = 19600, rnBootstrap = specs } ident
        case started of
            Right (Just dsv) -> flip finally (stopDHTService dsv) $ do
                t <- now
                (_, value) <- record t
                sent <- publishUntil (dsvState dsv) value (50 :: Int)
                threadDelay 1000000
                t' <- now
                listed <- mapM (\s -> announcedRecords (dhRelayAnnounces (dsvState s)) t') (dsv : services)
                assertEq "published, and no node holds an announcement" (True, True)
                    (sent, all null listed)
            _ -> assertEq "relay DHT node started" True False
    publishUntil st value n = do
        t <- now
        ok <- publishForClient st value t
        if ok || n <= 1 then pure ok else threadDelay 200000 >> publishUntil st value (n - 1)
