-- SPDX-License-Identifier: Apache-2.0
-- | Two relays: limits on an extended circuit, a relay leaving mid-way, and
-- what the first relay can read.  Part of suite @live-relay@.
module Test.Network.TwoRelayLimits (runTests) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (bracket, finally)
import qualified Data.ByteString as BS
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import GHC.Clock (getMonotonicTime)
import System.Timeout (timeout)

import Test.Network.RelayParkUtil
import Test.Util (assertEq)
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), genNodeIdentity)
import UmbraVox.Network.LiveRelay.Circuit (circuitOf)
import UmbraVox.Network.LiveRelay.Client
import UmbraVox.Network.LiveRelay.Protocol
import UmbraVox.Network.LiveRelay.Server
import UmbraVox.Network.LiveRelay.Spend (DayBytes(..), Pace(..))
import UmbraVox.Network.LiveRelay.TwoRelay
import UmbraVox.Network.Noise (noiseHandshakeResponderWith)
import UmbraVox.Network.Transport
    (accept, closeListener, connectWithTimeoutUs, listenOn)
import UmbraVox.Network.TransportClass (AnyTransport(..), anyClose, anyRecv, anySend)

runTests :: IO Bool
runTests = and <$> sequence
    [ testHomeValues, testPerRelayPool, testBytes, testDay, testPace, testPlaces
    , testLeaveInExtend, testSecondLeavesInExtend, testLeaveInConnect, testInnerBound
    , testFirstRelayReads ]

rid1 :: BS.ByteString
rid1 = BS.replicate 32 0x62

data Two = Two
    { twOne    :: RelayServer
    , twTwo    :: RelayServer
    , twFirst  :: RelayEntry
    , twSecond :: RelayEntry
    , twStopOne :: IO ()
    , twStopTwo :: IO ()
    }

-- | Two relays at @port@ and the next one; the first may dial this computer.
withTwo :: Int -> RelayLimits -> RelayLimits -> (Two -> IO Bool) -> IO Bool
withTwo port limitsOne limitsTwo act = do
    identOne <- genNodeIdentity
    identTwo <- genNodeIdentity
    one <- newRelayServer identOne limitsOne (pure [])
    two <- newRelayServer identTwo limitsTwo (pure [])
    setExtendRule one (\_ _ -> True)
    startRelayService one port >>= \case
        Left e -> assertEq "first relay" "" e
        Right svcOne -> startRelayService two (port + 1) >>= \case
            Left e -> assertEq "second relay" "" e
            Right svcTwo -> act Two
                { twOne = one, twTwo = two
                , twFirst = RelayEntry "127.0.0.1" port (niPublic identOne)
                , twSecond = RelayEntry "127.0.0.1" (port + 1) (niPublic identTwo)
                , twStopOne = stopRelayService svcOne, twStopTwo = stopRelayService svcTwo }
                `finally` (stopRelayService svcOne >> stopRelayService svcTwo)

parked :: Two -> (Held -> IO Bool) -> IO Bool
parked two act = parkAt (twSecond two) [rid1] >>= \case
    Left e -> assertEq "park" "" (show e)
    Right p -> act p `finally` unparkAt p

join :: Two -> Held -> IO (Either TwoRelayError (AnyTransport, AnyTransport))
join two p = do
    accepted <- newEmptyMVar
    _ <- forkIO (acceptNext (twSecond two) p >>= putMVar accepted)
    relayJoinTwo (twFirst two) (twSecond two) [rid1] >>= \case
        Left e -> pure (Left e)
        Right j -> timeout stepUs (takeMVar accepted) >>= \case
            Just (Right q) -> pure (Right (j, q))
            _ -> anyClose j >> pure (Left TwoTimedOut)

closeBoth :: (AnyTransport, AnyTransport) -> IO ()
closeBoth (j, q) = anyClose j >> anyClose q

testHomeValues :: IO Bool
testHomeValues = do
    let values l = ( rlExtendsTotal l, rlExtendsPerSource l, rlExtendsPerTarget l, rlExtendPace l
                   , rlTransitTotal l, rlTransitPerRelay l )
    a <- assertEq "default EXTEND and TRANSIT limits"
        (256, 24, 8, Pace 30 1800, 256, 64) (values defaultRelayLimits)
    b <- assertEq "home EXTEND and TRANSIT limits"
        (16, 6, 4, Pace 10 600, 32, 16) (values homeRelayLimits)
    pure (a && b)

testPerRelayPool :: IO Bool
testPerRelayPool = withTwo 18720 defaultRelayLimits defaultRelayLimits { rlTransitPerRelay = 1 } $ \two ->
    parked two $ \p -> join two p >>= \case
        Left e -> assertEq "first" "" (show e)
        Right one -> do
            over <- relayJoinTwo (twFirst two) (twSecond two) [rid1]
            a <- assertEq "one of this relay is taken, the next is not" True
                (either (== TwoNoCircuit) (const False) over)
            closeBoth one
            freed <- waitFor ((== 0) . snd <$> relayTransitCounts (twTwo two))
            again <- join two p
            b <- assertEq "its place comes back" (True, True) (freed, either (const False) (const True) again)
            mapM_ closeBoth again
            pure (a && b)

testBytes :: IO Bool
testBytes = withTwo 18722 defaultRelayLimits { rlCircuitBytes = 5000 } defaultRelayLimits $ \two ->
    parked two $ \p -> join two p >>= \case
        Left e -> assertEq "join" "" (show e)
        Right both@(j, q) -> do
            anySend j (BS.replicate 1000 1)
            first <- timeout stepUs (anyRecv q 1000)
            anySend j (BS.replicate 8000 2)
            over <- timeout stepUs (anyRecv q 8000)
            closeBoth both
            assertEq "within the budget it passes, beyond it the circuit ends"
                (Just 1000, Just True) (BS.length <$> first, (< 8000) . BS.length <$> over)

testDay :: IO Bool
testDay = withTwo 18724 defaultRelayLimits { rlDayBytes = DayBytes 40000 maxBound } defaultRelayLimits $ \two -> do
    setRelayClock (twOne two) (pure 1000)
    parked two $ \p -> join two p >>= \case
        Left e -> assertEq "join" "" (show e)
        Right both@(j, q) -> do
            anySend j (BS.replicate 16000 1)
            got <- timeout stepUs (anyRecv q 16000)
            next <- relayJoinTwo (twFirst two) (twSecond two) [rid1]
            closeBoth both
            assertEq "both connections of the circuit count: no new one from 80 %" (Just 16000, True)
                (BS.length <$> got, either (== TwoFirst (RelayRefusedWith RefuseQuota)) (const False) next)

testPace :: IO Bool
testPace = withTwo 18726 defaultRelayLimits { rlCircuitPace = Just (Pace 8192 1024) } defaultRelayLimits $ \two ->
    parked two $ \p -> join two p >>= \case
        Left e -> assertEq "join" "" (show e)
        Right both@(j, q) -> do
            start <- getMonotonicTime
            anySend j (BS.replicate 17408 7)
            got <- timeout stepUs (anyRecv q 17408)
            end <- getMonotonicTime
            closeBoth both
            assertEq "no faster than the pace" (Just 17408, True) (BS.length <$> got, end - start >= 1.5)

testPlaces :: IO Bool
testPlaces = withTwo 18728 defaultRelayLimits defaultRelayLimits $ \two -> parked two $ \p -> do
    let taken = uncurry (+) <$> relayPlaces (twOne two)
    join two p >>= \case
        Left e -> assertEq "join" "" (show e)
        Right both -> do
            during <- taken
            closeBoth both
            freed <- waitFor ((== 0) <$> taken)
            assertEq "the client and the outgoing connection, both given back" (2, True) (during, freed)

-- | The first relay stops while it dials a target that says nothing.
testLeaveInExtend :: IO Bool
testLeaveInExtend = withTwo 18730 defaultRelayLimits defaultRelayLimits $ \two ->
    bracket (listenOn 18732) closeListener $ \listener -> do
        dialled <- newEmptyMVar
        _ <- forkIO (accept listener >>= putMVar dialled)
        result <- newEmptyMVar
        let silent = (twSecond two) { rePort = 18732 }
        start <- getMonotonicTime
        _ <- forkIO (relayJoinTwo (twFirst two) silent [rid1] >>= putMVar result)
        _ <- timeout stepUs (takeMVar dialled)
        twStopOne two
        got <- timeout stepUs (takeMVar result)
        end <- getMonotonicTime
        assertEq "told at once, not at the deadline" (True, True)
            (maybe False (either firstOrNone (const False)) got, end - start < 7)
  where
    firstOrNone = \case
        TwoFirst _ -> True
        TwoNoCircuit -> True
        _ -> False

-- | A stand-in second relay reads TRANSIT and goes away.
testSecondLeavesInExtend :: IO Bool
testSecondLeavesInExtend = withTwo 18733 defaultRelayLimits defaultRelayLimits $ \two -> do
    ident <- genNodeIdentity
    bracket (listenOn 18735) closeListener $ \listener -> do
        _ <- forkIO $ do
            t <- AnyTransport <$> accept listener
            noiseHandshakeResponderWith relayPrologue (niSecret ident) (niPublic ident) t >>= \case
                Nothing -> anyClose t
                Just (ns, _) -> do
                    ch <- newChannel t ns
                    _ <- recvFirstMsg ch
                    closeChannel ch
        r <- relayJoinTwo (twFirst two) (RelayEntry "127.0.0.1" 18735 (niPublic ident)) [rid1]
        assertEq "no circuit" True (either (== TwoNoCircuit) (const False) r)

testLeaveInConnect :: IO Bool
testLeaveInConnect = do
    a <- leaveInConnect "the first relay leaves while a join waits" twStopOne 18736
    b <- leaveInConnect "the second relay leaves while a join waits" twStopTwo 18738
    pure (a && b)

leaveInConnect :: String -> (Two -> IO ()) -> Int -> IO Bool
leaveInConnect name stop port = withTwo port defaultRelayLimits defaultRelayLimits $ \two ->
    parked two $ \p -> do
        result <- newEmptyMVar
        _ <- forkIO (relayJoinTwo (twFirst two) (twSecond two) [rid1] >>= putMVar result)
        _ <- nextIncoming p
        stop two
        got <- timeout stepUs (takeMVar result)
        assertEq name True (maybe False (either second (const False)) got)
  where
    second = \case
        TwoSecond _ -> True
        _ -> False

testInnerBound :: IO Bool
testInnerBound = withTwo 18740 defaultRelayLimits defaultRelayLimits { rlFirstMessageSeconds = 1 } $ \two ->
    openFresh (twSecond two) >>= \case
        Left e -> assertEq "open" "" (show e)
        Right outer -> flip finally (closeChannel outer) $ do
            _ <- sendFirstMsg outer Transit
            ok <- recvMsg outer
            circuit <- circuitOf outer "test"
            fresh <- genNodeIdentity
            relaySecure (twSecond two) (niSecret fresh, niPublic fresh) circuit >>= \case
                Left e -> assertEq "inner" "" (show e)
                Right inner -> do
                    ended <- timeout stepUs (recvMsg inner)
                    freed <- waitFor ((== 0) . snd <$> relayTransitCounts (twTwo two))
                    assertEq "a silent inner session is ended by the first-message bound"
                        (Just TransitOk, Just Nothing, True) (ok, ended, freed)

------------------------------------------------------------------------
-- What the first relay reads
------------------------------------------------------------------------

note :: IORef [BS.ByteString] -> RelayMsg -> IO ()
note seen m = atomicModifyIORef' seen (\s -> (encodeRelayMsg m : s, ()))

pump :: IORef [BS.ByteString] -> Channel -> Channel -> IO ()
pump seen from to = recvMsg from >>= \case
    Nothing -> shutdownChannel to
    Just m -> do
        note seen m
        _ <- sendMsg to m
        pump seen from to

-- | Answer one connection as a relay would and run @act@ on it.
answerOne :: DHTNodeIdentity -> AnyTransport -> (Channel -> BS.ByteString -> IO ()) -> IO ()
answerOne ident t act =
    noiseHandshakeResponderWith relayPrologue (niSecret ident) (niPublic ident) t >>= \case
        Nothing -> anyClose t
        Just (ns, key) -> newChannel t ns >>= \ch -> act ch key

-- | A first relay made of the library's channels: all it decrypts is kept.
standInFirst :: IORef [BS.ByteString] -> MVar BS.ByteString -> RelayEntry -> Channel -> BS.ByteString
             -> IO ()
standInFirst seen outerKey second client key = do
    putMVar outerKey key
    recvFirstMsg client >>= \case
        Just (FirstMessage m@(Extend _)) -> do
            note seen m
            tcp <- connectWithTimeoutUs stepUs (reHost second) (rePort second)
            fresh <- genNodeIdentity
            relaySecure second (niSecret fresh, niPublic fresh) (AnyTransport tcp) >>= \case
                Left _ -> closeChannel client
                Right out -> do
                    _ <- sendFirstMsg out Transit
                    _ <- recvMsg out
                    _ <- sendMsg client Extended
                    _ <- forkIO (pump seen out client)
                    pump seen client out
        _ -> closeChannel client

-- | A second relay that hands out the key of the client's own session.
standInSecond :: MVar (BS.ByteString, Maybe FirstMessage) -> DHTNodeIdentity -> Channel -> IO ()
standInSecond told ident outer = do
    _ <- recvFirstMsg outer
    _ <- sendMsg outer TransitOk
    inner <- circuitOf outer "test"
    answerOne ident inner $ \ch key -> do
        first <- recvFirstMsg ch
        putMVar told (key, first)
        _ <- sendMsg ch Connected
        _ <- recvMsg ch
        pure ()

testFirstRelayReads :: IO Bool
testFirstRelayReads = do
    identOne <- genNodeIdentity
    identTwo <- genNodeIdentity
    seen <- newIORef []
    outerKey <- newEmptyMVar
    told <- newEmptyMVar
    let first = RelayEntry "127.0.0.1" 18742 (niPublic identOne)
        second = RelayEntry "127.0.0.1" 18743 (niPublic identTwo)
    bracket (listenOn 18742) closeListener $ \one -> bracket (listenOn 18743) closeListener $ \two -> do
        _ <- forkIO (accept two >>= \t -> answerOne identTwo (AnyTransport t) (\ch _ ->
            standInSecond told identTwo ch))
        _ <- forkIO (accept one >>= \t -> answerOne identOne (AnyTransport t) (standInFirst seen outerKey second))
        relayJoinTwo first second [rid1] >>= \case
            Left e -> assertEq "join through the stand-ins" "" (show e)
            Right j -> do
                outer <- takeMVar outerKey
                (inner, asked) <- takeMVar told
                anyClose j
                bytes <- BS.concat . reverse <$> readIORef seen
                a <- assertEq "the second relay got the id" (Just (FirstMessage (Connect [rid1]))) asked
                b <- assertEq "the first reads the target, never the id or the second session's key"
                    (True, False, False)
                    (niPublic identTwo `BS.isInfixOf` bytes, rid1 `BS.isInfixOf` bytes, inner `BS.isInfixOf` bytes)
                c <- assertEq "the two sessions use different keys" True (inner /= outer)
                pure (a && b && c)
