-- SPDX-License-Identifier: Apache-2.0
-- | REACH and the limits of a home helper: the dial back, the listed helpers,
-- and the caps, pace and day limit of a relay.  Part of suite @live-relay@.
module Test.Network.RelayReach (runTests) where

import Control.Concurrent (forkIO, killThread)
import Control.Concurrent.Chan (readChan)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, bracket, finally, try)
import Control.Monad (forever)
import qualified Data.ByteString as BS
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import Data.Word (Word16, Word8)
import GHC.Clock (getMonotonicTime)
import Numeric (showHex)
import System.Timeout (timeout)

import Test.Network.RelayParkUtil
import Test.Util (assertEq)
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), genNodeIdentity)
import UmbraVox.Network.DialBack (CheckBounds(..))
import UmbraVox.Network.LiveRelay.Client
import UmbraVox.Network.LiveRelay.Protocol
import UmbraVox.Network.LiveRelay.Reach
    (Share(..), helpersNow, listHelper, mixShares, newReach, publicAddress)
import UmbraVox.Network.LiveRelay.Server
import UmbraVox.Network.LiveRelay.Spend
import UmbraVox.Network.Noise (noiseHandshakeResponderWith)
import UmbraVox.Network.Transport (accept, closeListener, listenOn)
import UmbraVox.Network.TransportClass
    ( AnyTransport(..), TransportHandle(..), anyClose, anyPeerAddress, anyRecv, anySend, anyShutdown )

runTests :: IO Bool
runTests = and <$> sequence
    [ testAddresses, testPace, testDayUse, testMix, testHomeValues
    , testListed, testFreshKey, testFailures, testPerSource
    , testParkedTotal, testCircuitsTotal, testCircuitPace, testDayLimit
    , testNetworkShare, testRenewalRoom, testReachBy48, testControlPace, testBytesCounted
    , testHandshakePace, testOneSourceShare, testDayReserve ]

testAddresses :: IO Bool
testAddresses = do
    let v4 a b c d = BS.pack [a, b, c, d]
        v6 start end = BS.pack (start ++ replicate (16 - length start - length end) 0 ++ end)
        mapped a b c d = v6 [] [0xff, 0xff, a, b, c, d]
        refused =
            [ v4 0 1 2 3, v4 10 1 2 3, v4 100 64 0 1, v4 127 0 0 1, v4 169 254 1 1, v4 172 16 0 1
            , v4 192 168 1 1, v4 192 0 2 1, v4 198 18 0 1, v4 198 51 100 1, v4 203 0 113 1
            , v4 224 0 0 1, v4 255 255 255 255, v6 [] [], v6 [] [1], v6 [0xfe, 0x80] [1]
            , v6 [0xfc] [1], v6 [0xff, 0x02] [1], v6 [0x20, 0x01, 0x0d, 0xb8] [1]
            , v6 [0x20, 0x02, 8, 8, 8, 8] [1], v6 [0x01] [1], mapped 127 0 0 1, mapped 10 0 0 1
            , BS.pack [1, 2, 3] ]
        allowed = [ v4 8 8 8 8, v4 100 128 0 1, v4 172 32 0 1, v6 [0x26, 0x06] [1] ]
    a <- assertEq "special addresses refused" [] (filter publicAddress refused)
    b <- assertEq "public addresses allowed" allowed (filter publicAddress allowed)
    pure (a && b)

testPace :: IO Bool
testPace = do
    let pace = Pace 1000 2000
        (b1, w1) = takeBytes pace 10 2000 Nothing
        (b2, w2) = takeBytes pace 10 500 b1
        (b3, w3) = takeBytes pace 11 500 b2
        (_, w4) = takeBytes pace 1000 2500 b3
    assertEq "burst at once, then the rate; an idle bucket holds the burst only"
        [0, 0.5, 0, 0.5] [w1, w2, w3, w4]

testDayUse :: IO Bool
testDayUse = do
    let lim = DayBytes 1000 300
        state use src = dayState lim 100 src use
        (u1, ok1) = useBytes lim 100 ["a", "b"] 239 noDayUse
        (u2, ok2) = useBytes lim 100 ["a", "b"] 1 u1
        (u3, ok3) = useBytes lim 100 ["a", "b"] 61 u2
    a <- assertEq "one address: open below 80 %, then no new ones, then stopped"
        ([True, True, False], [Open, NoNew, Stopped, Open])
        ([ok1, ok2, ok3], [state u1 "a", state u2 "a", state u3 "a", state u3 "c"])
    let (all1, _) = useBytes (DayBytes 1000 maxBound) 100 ["a", "b"] 400 noDayUse
    b <- assertEq "in all: in and out both count; the next day starts empty" (NoNew, Open)
        (dayState (DayBytes 1000 maxBound) 100 "c" all1, dayState (DayBytes 1000 maxBound) 86400 "c" all1)
    pure (a && b)

entryNo :: Int -> HelperEntry
entryNo i = HelperEntry (BS.pack [8, 8, 8, 8]) 7855 (BS.replicate 32 (fromIntegral i)) Nothing

testMix :: IO Bool
testMix = do
    let shares = [ map entryNo [1 .. 20], map entryNo [101 .. 120], entryNo 1 : map entryNo [201 .. 220] ]
        mixed = mixShares helpersMax shares
        keyNo e = fromIntegral (BS.head (heRelayKey e)) :: Int
        from lo = length [ e | e <- mixed, keyNo e >= lo, keyNo e < lo + 100 ]
    assertEq "16 entries, every share in them, none twice" (16, True, 16)
        (length mixed, from 1 >= 5 && from 101 >= 5 && from 201 >= 4, from 1 + from 101 + from 201)

testHomeValues :: IO Bool
testHomeValues = do
    let h = homeRelayLimits
    a <- assertEq "home helper: parked, circuits, bytes, no PUBLISH" (64, 32, 32 * 1024 * 1024, 0)
        (rlParkedTotal h, rlCircuitsTotal h, rlCircuitBytes h, rlPublishTotal h)
    b <- assertEq "REACH: 1 at once, 3 an hour; 4 at once, 30 a minute; 5 s"
        (CheckBounds 1 3 3600 4 30 60, 5000000)
        (rlReach defaultRelayLimits, rlReachDeadlineUs defaultRelayLimits)
    pure (a && b)

------------------------------------------------------------------------
-- Over localhost TCP
------------------------------------------------------------------------

withRelay :: Int -> RelayLimits -> DHTNodeIdentity -> (RelayServer -> RelayEntry -> IO Bool) -> IO Bool
withRelay port limits ident act = do
    rs <- newRelayServer ident limits (pure [])
    startRelayService rs port >>= \case
        Left e -> assertEq "relay service" "" e
        Right svc -> act rs (RelayEntry "127.0.0.1" port (niPublic ident))
            `finally` stopRelayService svc

keysOf :: DHTNodeIdentity -> (BS.ByteString, BS.ByteString)
keysOf i = (niSecret i, niPublic i)

loopback :: BS.ByteString
loopback = BS.pack [127, 0, 0, 1]

-- | What HELPERS_ARE says on a new parked connection.
helpersAt :: RelayEntry -> IO (Maybe [HelperEntry])
helpersAt entry = parkAt entry [BS.replicate 32 0x71] >>= \case
    Left _ -> pure Nothing
    Right p -> do
        _ <- askHelpers (pdPark p)
        got <- timeout stepUs (readChan (pdHelpers p))
        unparkAt p
        pure got

-- | Checked only, then listed, then gone after 75 minutes.
testListed :: IO Bool
testListed = do
    relay <- genNodeIdentity
    helper <- genNodeIdentity
    clock <- newIORef 1000
    withRelay 19760 defaultRelayLimits relay $ \rs entry ->
        withRelay 19761 defaultRelayLimits helper $ \_ _ -> do
            setReachRule rs (const True)
            setRelayClock rs (readIORef clock)
            checked <- relayReach entry (keysOf helper) False 19761
            none <- helpersAt entry
            a <- assertEq "reached, the address answered, not listed"
                (Right (Just loopback), Just []) (checked, none)
            asked <- relayReach entry (keysOf helper) True 19761
            listed <- helpersAt entry
            b <- assertEq "listed with the asker's key at the dialled port"
                (Right (Just loopback), Just [HelperEntry loopback 19761 (niPublic helper) Nothing])
                (asked, listed)
            modifyIORef' clock (+ 4501)
            gone <- helpersAt entry
            c <- assertEq "the entry ends after 75 minutes" (Just []) gone
            pure (a && b && c)

-- | The relay dials with a key of its own for this check.
testFreshKey :: IO Bool
testFreshKey = do
    relay <- genNodeIdentity
    helper <- genNodeIdentity
    withRelay 19762 defaultRelayLimits relay $ \rs entry ->
        bracket (listenOn 19763) closeListener $ \listener -> do
            setReachRule rs (const True)
            seen <- newEmptyMVar
            _ <- forkIO $ do
                t <- AnyTransport <$> accept listener
                hs <- noiseHandshakeResponderWith relayPrologue (niSecret helper) (niPublic helper) t
                putMVar seen (fmap snd hs)
                anyClose t
            answer <- relayReach entry (keysOf helper) False 19763
            key <- timeout stepUs (takeMVar seen)
            assertEq "proved with a key that is neither the relay's nor the asker's"
                (Right (Just loopback), True)
                (answer, maybe False (maybe False (`notElem` [niPublic relay, niPublic helper])) key)

-- | The answer and whether it came no earlier than @least@ and before @most@
-- seconds.
timedReach :: Double -> Double -> RelayEntry -> DHTNodeIdentity -> Word16
           -> IO (Either RelayError (Maybe BS.ByteString), Bool)
timedReach least most entry who port = do
    start <- getMonotonicTime
    answer <- relayReach entry (keysOf who) True port
    end <- getMonotonicTime
    pure (answer, end - start >= least && end - start < most)

-- | Refused, silent, wrong key, forbidden address and forbidden port: one
-- answer, at the deadline.  A silent peer must not hold it beyond.
testFailures :: IO Bool
testFailures = do
    relay <- genNodeIdentity
    helper <- genNodeIdentity
    other <- genNodeIdentity
    let reach = (rlReach defaultRelayLimits) { cbPerSource = 100 }
        limits = defaultRelayLimits { rlReach = reach, rlReachDeadlineUs = 1000000 }
        failed = (Right Nothing, True)
        ask entry = timedReach 1.0 5.0 entry helper
    withRelay 19764 limits relay $ \rs entry ->
        withRelay 19765 defaultRelayLimits other $ \_ _ ->
            bracket (listenOn 19766) closeListener $ \_ -> do
                forbidden <- ask entry 19765
                setReachRule rs (const True)
                wrongKey <- ask entry 19765
                silent <- ask entry 19766
                refused <- ask entry 19767
                lowPort <- ask entry 80
                listed <- helpersAt entry
                a <- assertEq "forbidden address, wrong key, silent, refused, low port"
                    (replicate 5 failed) [forbidden, wrongKey, silent, refused, lowPort]
                b <- assertEq "nothing listed" (Just []) listed
                pure (a && b)

testPerSource :: IO Bool
testPerSource = do
    relay <- genNodeIdentity
    helper <- genNodeIdentity
    let reach = (rlReach defaultRelayLimits) { cbPerSource = 1 }
        limits = defaultRelayLimits { rlReach = reach, rlReachDeadlineUs = 1000000 }
    withRelay 19768 limits relay $ \rs entry ->
        withRelay 19769 defaultRelayLimits helper $ \_ _ -> do
            setReachRule rs (const True)
            first <- relayReach entry (keysOf helper) False 19769
            second <- timedReach 1.0 5.0 entry helper 19769
            assertEq "over the limit: the same answer at the deadline"
                (Right (Just loopback), (Right Nothing, True)) (first, second)

rid1, rid2 :: BS.ByteString
rid1 = BS.replicate 32 0x72
rid2 = BS.replicate 32 0x73

refusedQuota :: Either RelayError a -> Bool
refusedQuota = either (== RelayRefusedWith RefuseQuota) (const False)

failedAny :: Either a b -> Bool
failedAny = either (const True) (const False)

testParkedTotal :: IO Bool
testParkedTotal = genNodeIdentity >>= \relay ->
    withRelay 19770 defaultRelayLimits { rlParkedTotal = 1 } relay $ \rs entry -> do
        Right p <- parkAt entry [rid1]
        over <- parkAt entry [rid2]
        unparkAt p
        free <- waitFor ((== 0) . fst <$> relayCounts rs)
        again <- parkAt entry [rid2]
        mapM_ unparkAt again
        assertEq "a second parked connection is refused until the first left" (True, True, False)
            (refusedQuota over, free, failedAny again)

testCircuitsTotal :: IO Bool
testCircuitsTotal = genNodeIdentity >>= \relay ->
    withRelay 19771 defaultRelayLimits { rlCircuitsTotal = 1 } relay $ \_ entry -> do
        Right p <- parkAt entry [rid1]
        Right (j, q) <- meet entry p [rid1]
        over <- relayJoin entry [rid1]
        anyClose j
        anyClose q
        unparkAt p
        assertEq "a second circuit is refused" True (refusedQuota over)

testCircuitPace :: IO Bool
testCircuitPace = genNodeIdentity >>= \relay ->
    withRelay 19772 defaultRelayLimits { rlCircuitPace = Just (Pace 8192 1024) } relay $ \_ entry -> do
        Right p <- parkAt entry [rid1]
        Right (j, q) <- meet entry p [rid1]
        let bytes = BS.replicate 17408 7
        start <- getMonotonicTime
        anySend j bytes
        got <- timeout stepUs (anyRecv q (BS.length bytes))
        end <- getMonotonicTime
        anyClose j
        anyClose q
        unparkAt p
        assertEq "all of it, no faster than the pace" (Just bytes, True) (got, end - start >= 1.5)

testDayLimit :: IO Bool
testDayLimit = do
    relay <- genNodeIdentity
    clock <- newIORef 100
    withRelay 19773 defaultRelayLimits { rlDayBytes = DayBytes 20000 maxBound } relay $ \rs entry -> do
        setRelayClock rs (readIORef clock)
        Right p <- parkAt entry [rid1]
        Right (j, q) <- meet entry p [rid1]
        anySend j (BS.replicate 8000 1)
        first <- timeout stepUs (anyRecv q 8000)
        noJoin <- relayJoin entry [rid1]
        noPark <- parkAt entry [rid2]
        a <- assertEq "from 80 %: the circuit goes on, no new park or join" (Just 8000, True, True)
            (fmap BS.length first, refusedQuota noJoin, refusedQuota noPark)
        anySend j (BS.replicate 4000 2)
        cut <- timeout stepUs (anyRecv q 4000)
        anyClose j
        anyClose q
        b <- assertEq "at 100 % the circuit ends" (Just BS.empty) cut
        modifyIORef' clock (+ 86400)
        next <- meet entry p [rid1]
        mapM_ (\(x, y) -> anyClose x >> anyClose y) next
        unparkAt p
        c <- assertEq "the next day it works again" False (failedAny next)
        pure (a && b && c)

------------------------------------------------------------------------
-- What one source or network may do
------------------------------------------------------------------------

listedNo :: Word8 -> Word8 -> Int -> HelperEntry
listedNo a b i = HelperEntry (BS.pack [a, b, fromIntegral i, 1]) 7855
    (BS.pack [a, b, fromIntegral i] <> BS.replicate 29 0) Nothing

testNetworkShare :: IO Bool
testNetworkShare = do
    reach <- newReach
    let others = [ listedNo 9 (fromIntegral i) i | i <- [1 .. 5] ]
        crowd = [ listedNo 8 8 i | i <- [1 .. 40] ]
    mapM_ (listHelper reach FromReach 0 100) (others ++ crowd)
    got <- helpersNow reach 0 []
    a <- assertEq "2 of one /16; the other five stay" (7, True)
        (length got, all (`elem` got) others)
    full <- newReach
    let pairs = [ listedNo 7 (fromIntegral n) i | n <- [1 .. 11 :: Int], i <- [1, 2] ]
        singles = [ listedNo 6 (fromIntegral i) i | i <- [1 .. 2] ]
    mapM_ (listHelper full FromReach 0 100) (singles ++ pairs)
    mapM_ (listHelper full FromReach 0 100) [ listedNo 5 (fromIntegral i) i | i <- [1 .. 11] ]
    -- 24 places, then 11 more: each takes one of a network that has two.
    left <- mapM (const (helpersNow full 0 [])) [1 .. 40 :: Int]
    b <- assertEq "a full share loses from the largest networks first" True
        (all (\e -> any (e `elem`) left) singles)
    pure (a && b)

-- | A relay whose connections seem to come from the address in @from@.
data Seeming = Seeming String AnyTransport

instance TransportHandle Seeming where
    thSend (Seeming _ t) = anySend t
    thRecv (Seeming _ t) = anyRecv t
    thClose (Seeming _ t) = anyClose t
    thShutdown (Seeming _ t) = anyShutdown t
    thInfo (Seeming from _) = from
    thPeerAddress (Seeming _ t) = anyPeerAddress t

withSeeming :: Int -> RelayLimits -> (RelayServer -> IORef String -> RelayEntry -> IO Bool) -> IO Bool
withSeeming port limits act = do
    ident <- genNodeIdentity
    rs <- newRelayServer ident limits (pure [])
    from <- newIORef "198.51.0.1:1"
    bracket (listenOn port) closeListener $ \listener -> do
        let serve = forever $ do
                t <- AnyTransport <$> accept listener
                seen <- readIORef from
                forkIO (serveRelayConnection rs (AnyTransport (Seeming seen t)))
        bracket (forkIO serve) killThread $ \_ ->
            act rs from (RelayEntry "127.0.0.1" port (niPublic ident))

v6From :: Int -> Int -> String
v6From site net = "[2001:0db8:" ++ four site ++ ":" ++ four net
    ++ ":0000:0000:0000:0001]:4000"
  where
    four n = reverse (take 4 (reverse (showHex n "") ++ "000"))

reachFrom :: IORef String -> RelayEntry -> String -> DHTNodeIdentity -> Bool -> Word16 -> IO Bool
reachFrom from entry seen who listMe port = do
    writeIORef from seen
    (== Right (Just loopback)) <$> relayReach entry (keysOf who) listMe port

testRenewalRoom :: IO Bool
testRenewalRoom = do
    helper <- genNodeIdentity
    other <- genNodeIdentity
    let reach = (rlReach defaultRelayLimits) { cbPerSource = 10, cbInAll = 4 }
        limits = defaultRelayLimits { rlReach = reach, rlReachDeadlineUs = 1000000 }
    withSeeming 19774 limits $ \rs from entry ->
        withRelay 19775 defaultRelayLimits helper $ \_ _ -> withRelay 19783 defaultRelayLimits other $ \_ _ -> do
            setReachRule rs (const True)
            setRelayClock rs (pure 1000)
            listed <- reachFrom from entry "198.51.0.1:1" helper True 19775
            two <- mapM (\n -> reachFrom from entry ("198.51.0." ++ show n ++ ":1") helper False 19775)
                [2, 3 :: Int]
            fresh <- reachFrom from entry "198.51.0.4:1" other False 19783
            again <- reachFrom from entry "198.51.0.1:1" helper True 19775
            assertEq "three newcomers of four a minute; the last is for a renewal"
                (True, [True, True], False, True) (listed, two, fresh, again)

testReachBy48 :: IO Bool
testReachBy48 = do
    helper <- genNodeIdentity
    let reach = (rlReach defaultRelayLimits) { cbPerSource = 1 }
        limits = defaultRelayLimits { rlReach = reach, rlReachDeadlineUs = 1000000 }
    withSeeming 19776 limits $ \rs from entry ->
        withRelay 19777 defaultRelayLimits helper $ \_ _ -> do
            setReachRule rs (const True)
            one <- reachFrom from entry (v6From 1 1) helper False 19777
            same <- reachFrom from entry (v6From 1 2) helper False 19777
            next <- reachFrom from entry (v6From 2 1) helper False 19777
            assertEq "two /64 of one /48 are one source for REACH" (True, False, True) (one, same, next)

testControlPace :: IO Bool
testControlPace = genNodeIdentity >>= \relay ->
    withRelay 19778 defaultRelayLimits relay $ \rs entry -> do
        setRelayClock rs (pure 1000)
        Right p <- parkAt entry [rid1]
        ids <- padded [rid1]
        mapM_ (const (setParkedIds (pdPark p) ids)) [1 .. 100 :: Int]
        closed <- waitFor ((== 0) . fst <$> relayCounts rs)
        why <- Map.lookup "too many messages" <$> relayCloseReasons rs
        unparkAt p
        assertEq "the 31st message at once closes the connection" (True, Just 1) (closed, why)

-- | New lists alone spend the day: no DATA is ever sent.
testBytesCounted :: IO Bool
testBytesCounted = genNodeIdentity >>= \relay ->
    withRelay 19779 defaultRelayLimits { rlDayBytes = DayBytes 8000 maxBound } relay $ \rs entry -> do
        setRelayClock rs (pure 1000)
        Right p <- parkAt entry [rid1]
        ids <- padded [rid1]
        mapM_ (const (setParkedIds (pdPark p) ids)) [1 .. 20 :: Int]
        closed <- waitFor ((== 0) . fst <$> relayCounts rs)
        why <- Map.lookup "day spent" <$> relayCloseReasons rs
        unparkAt p
        after_ <- parkAt entry [rid2]
        assertEq "the lists count: closed, and nothing new after" (True, Just True, True)
            (closed, fmap (>= 1) why, failedAny after_)

testHandshakePace :: IO Bool
testHandshakePace = do
    clock <- newIORef 1000
    let limits = homeRelayLimits { rlHandshakePace = Just (Pace 30 120) }
    withSeeming 19780 limits $ \rs from entry -> do
        setRelayClock rs (readIORef clock)
        -- A refused connection may also show as an exception.
        let knock seen = do
                writeIORef from seen
                either (\(_ :: SomeException) -> False) id <$> try (relayProves entry)
        first <- mapM (const (knock (v6From 1 1))) [1, 2 :: Int]
        over <- knock (v6From 1 2)
        other <- knock (v6From 2 1)
        modifyIORef' clock (+ 2)
        later <- knock (v6From 1 1)
        assertEq "two at once for a /48, another source is free, one more after 2 s"
            ([True, True], False, True, True) (first, over, other, later)

testOneSourceShare :: IO Bool
testOneSourceShare = do
    let limits = homeRelayLimits { rlParkedTotal = 8, rlCircuitsTotal = 4 }
    withSeeming 19781 limits $ \_ from entry -> do
        let parkFrom seen n = writeIORef from seen >> parkAt entry [BS.replicate 32 n]
        mine <- mapM (\n -> parkFrom (v6From 1 (fromIntegral n)) n) [1 .. 8]
        theirs <- parkFrom "198.51.0.9:1" 9
        a <- assertEq "8 /64 of one /48 hold 2 of 8 places; another network is taken" (2, False)
            (length [ () | Right _ <- mine ], failedAny theirs)
        b <- case (mine, theirs) of
            (Right p : _, Right q) -> do
                writeIORef from "198.51.0.20:1"
                one <- meet entry p [BS.replicate 32 1]
                -- The same source again, while it has a circuit.
                two <- relayJoin entry [BS.replicate 32 1]
                writeIORef from "198.51.0.22:1"
                free <- meet entry q [BS.replicate 32 9]
                mapM_ (\(x, y) -> anyClose x >> anyClose y) one
                mapM_ (\(x, y) -> anyClose x >> anyClose y) free
                -- A quarter of 4 circuits is 1: p's source has it.
                assertEq "one circuit for a source; another source still gets one"
                    (False, True, False) (failedAny one, refusedQuota two, failedAny free)
            _ -> assertEq "parked" True False
        mapM_ unparkAt [ p | Right p <- theirs : mine ]
        pure (a && b)

testDayReserve :: IO Bool
testDayReserve = do
    let limits = homeRelayLimits { rlDayBytes = DayBytes 200000 maxBound }
    withSeeming 19782 limits $ \rs from entry -> do
        setRelayClock rs (pure 1000)
        Right p <- parkAt entry [rid1]
        writeIORef from "198.51.0.2:1"
        Right (j, q) <- meet entry p [rid1]
        -- In and out, 170000 of the 180000 open to DATA; the next 12000
        -- would fit the whole day of 200000, but not its nine tenths.
        anySend j (BS.replicate 85000 1)
        passed <- timeout stepUs (anyRecv q 85000)
        anySend j (BS.replicate 12000 2)
        cut <- timeout stepUs (anyRecv q 12000)
        anyClose j
        anyClose q
        writeIORef from "198.51.0.3:1"
        new <- parkAt entry [rid2]
        sent <- askHelpers (pdPark p)
        got <- timeout stepUs (readChan (pdHelpers p))
        unparkAt p
        assertEq "DATA and newcomers stop at 90 %; the parked one is still answered"
            (Just 85000, Just BS.empty, True, True, Just [])
            (fmap BS.length passed, cut, failedAny new, sent, got)
