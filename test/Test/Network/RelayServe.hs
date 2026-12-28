-- SPDX-License-Identifier: Apache-2.0
-- | The relay server's races and limits: connections lost or taken over, late
-- and stalled peers, stopping, HELPERS and refused first messages.
module Test.Network.RelayServe (runTests) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.STM
import Control.Exception (finally)
import Control.Monad (void, when)
import qualified Data.ByteString as BS
import Data.List (nub)
import System.Timeout (timeout)

import Test.Network.RelayParkUtil
import Test.Util (assertEq)
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), genNodeIdentity)
import UmbraVox.Network.LiveRelay.Client
import UmbraVox.Network.LiveRelay.Protocol
import UmbraVox.Network.LiveRelay.Server
import UmbraVox.Network.Noise (noiseHandshakeInitiatorWhyWith)
import UmbraVox.Network.Transport.Loopback (newLoopbackPair)
import UmbraVox.Network.TransportClass
    (AnyTransport(..), TransportHandle(..), anyClose, anyRecv, anySend)

runTests :: IO Bool
runTests = and <$> sequence
    [ testControlLost, testTakeOver, testLateAccept, testStalledControl, testBlockedAcceptor
    , testStop, testHelpers, testFirstMessages ]

rid1, rid2 :: BS.ByteString
rid1 = BS.replicate 32 0x61
rid2 = BS.replicate 32 0x62

withRelay :: Int -> RelayLimits -> [HelperEntry] -> (RelayServer -> RelayEntry -> IO Bool) -> IO Bool
withRelay port limits helpers act = do
    ident <- genNodeIdentity
    rs <- newRelayServer ident RelayPublic limits (pure helpers)
    startRelayService rs port >>= \case
        Left e -> assertEq "relay service" "" e
        Right svc -> act rs (RelayEntry "127.0.0.1" port (niPublic ident))
            `finally` stopRelayService svc

testControlLost :: IO Bool
testControlLost = withRelay 19550 defaultRelayLimits [] $ \rs entry -> do
    Right p <- parkAt entry [rid1]
    Right (j, q) <- meet entry p [rid1]
    unparkAt p
    gone <- waitFor ((== 0) . fst <$> relayCounts rs)
    anySend j "on"
    anySend q "up"
    got <- mapM (\t -> timeout stepUs (anyRecv t 2)) [q, j]
    late <- relayJoin entry [rid1]
    anyClose j
    assertEq "the circuit goes on; only the ids are gone"
        (True, [Just "on", Just "up"], True) (gone, got, refusedWith RefuseUnavailable late)

refusedWith :: RefuseReason -> Either RelayError a -> Bool
refusedWith why = either (== RelayRefusedWith why) (const False)

testTakeOver :: IO Bool
testTakeOver = withRelay 19551 defaultRelayLimits [] $ \_ entry -> do
    ids <- padded [rid1]
    keys <- genNodeIdentity
    Right old <- parkAs entry (niSecret keys, niPublic keys) ids
    Right new <- parkAs entry (niSecret keys, niPublic keys) ids
    ended <- timeout stepUs (takeMVar (pdEnded old))
    met <- meet entry new [rid1]
    unparkAt new
    assertEq "nothing left to the older: it is ended, the newer is joined"
        (Just (RelayUnreachable "connection lost"), True) (ended, either (const False) (const True) met)

testLateAccept :: IO Bool
testLateAccept = withRelay 19552 defaultRelayLimits { rlJoinWaitSeconds = 1 } [] $ \_ entry -> do
    Right p <- parkAt entry [rid1]
    joined <- relayJoin entry [rid1]
    late <- acceptNext entry p
    unparkAt p
    assertEq "nobody accepts: the join is refused, and so is the late ACCEPT" (True, True)
        (refusedWith RefuseUnavailable joined, refusedWith RefuseUnavailable late)

-- | A server end whose sends stand while @gtStall@ is set, until shut down.
data Gate = Gate
    { gtServer :: !AnyTransport
    , gtClient :: !AnyTransport
    , gtStall  :: !(TVar Bool)
    , gtDown   :: !(TVar Bool)
    }

instance TransportHandle Gate where
    thSend g bytes = do
        down <- atomically $ do
            down <- readTVar (gtDown g)
            stalled <- readTVar (gtStall g)
            when (stalled && not down) retry
            pure down
        if down then ioError (userError "gate shut") else anySend (gtServer g) bytes
    thRecv g n = anyRecv (gtServer g) n
    thClose g = anyClose (gtServer g)
    thShutdown g = do
        atomically (writeTVar (gtDown g) True)
        anyClose (gtServer g)   -- end of stream for the client
        anyClose (gtClient g)   -- and for the relay's reader
    thInfo _ = "gate"

-- | A client channel to @rs@ over a gated pair.
gated :: RelayServer -> IO (Channel, Gate)
gated rs = do
    (c, s) <- newLoopbackPair "gate"
    gate <- Gate (AnyTransport s) (AnyTransport c) <$> newTVarIO False <*> newTVarIO False
    _ <- forkIO (serveRelayConnection rs (AnyTransport gate))
    k <- genNodeIdentity
    hs <- noiseHandshakeInitiatorWhyWith relayPrologue (niSecret k) (niPublic k)
        (relayServerKey rs) (const (pure True)) (AnyTransport c)
    ns <- either (ioError . userError) pure hs
    ch <- newChannel (AnyTransport c) ns (relayServerKey rs)
    pure (ch, gate)

answer :: Channel -> IO (Maybe (Maybe RelayMsg))
answer = timeout stepUs . recvMsg

stall :: Gate -> IO ()
stall g = atomically (writeTVar (gtStall g) True)

-- | A parked connection that does not take INCOMING is shut down; its joiner
-- is refused, and another parked connection is joined meanwhile.
testStalledControl :: IO Bool
testStalledControl = withRelay 19553 defaultRelayLimits { rlIncomingMillis = 2000 } [] $ \rs entry -> do
    (ch, gate) <- gated rs
    ids <- padded [rid1]
    _ <- sendFirstMsg ch (Park ids)
    a <- assertEq "parked" (Just (Just Parked)) =<< answer ch
    stall gate
    Right healthy <- parkAt entry [rid2]
    first <- newEmptyMVar
    _ <- forkIO (relayJoin entry [rid1] >>= putMVar first)
    other <- meet entry healthy [rid2]
    refused <- timeout stepUs (takeMVar first)
    down <- waitFor (readTVarIO (gtDown gate))
    unparkAt healthy
    b <- assertEq "joiner refused, stalled one shut down, the other joined" (Just True, True, True)
        (fmap (refusedWith RefuseUnavailable) refused, down, either (const False) (const True) other)
    pure (a && b)

-- | CONNECTED to the acceptor blocks: the deadline ends it, the join ends and
-- the joiner's circuit ends.
testBlockedAcceptor :: IO Bool
testBlockedAcceptor = withRelay 19554 defaultRelayLimits { rlAcceptSeconds = 1 } [] $ \rs entry -> do
    Right p <- parkAt entry [rid1]
    joined <- newEmptyMVar
    _ <- forkIO (relayJoin entry [rid1] >>= putMVar joined)
    Just (_, token) <- nextIncoming p
    (ch, gate) <- gated rs
    stall gate
    _ <- sendFirstMsg ch (Accept token)
    j <- timeout stepUs (takeMVar joined)
    end <- case j of
        Just (Right t) -> timeout stepUs (anyRecv t 1)
        _ -> pure Nothing
    over <- waitFor ((== 0) . snd <$> relayCounts rs)
    unparkAt p
    assertEq "the circuit ends for the joiner and is not counted" (Just BS.empty, True) (end, over)

testStop :: IO Bool
testStop = do
    ident <- genNodeIdentity
    rs <- newRelayServer ident RelayPublic defaultRelayLimits (pure [])
    Right svc <- startRelayService rs 19555
    let entry = RelayEntry "127.0.0.1" 19555 (niPublic ident)
    Right parked <- parkAt entry [rid1]
    Right (j, q) <- meet entry parked [rid1]
    Right silent <- parkAt entry [rid2]
    waiting <- newEmptyMVar
    _ <- forkIO (relayJoin entry [rid2] >>= putMVar waiting)
    _ <- nextIncoming silent
    stopRelayService svc
    threads <- relayThreads rs
    ends <- mapM (\p -> timeout stepUs (takeMVar (pdEnded p))) [parked, silent]
    reads' <- mapM (\t -> timeout stepUs (anyRecv t 1)) [j, q]
    w <- timeout stepUs (takeMVar waiting)
    assertEq "no thread left; parked, waiting and joined ones all end"
        (0, True, [Just BS.empty, Just BS.empty], Just True)
        ( threads, all (/= Nothing) ends, reads'
        , fmap (either (const True) (const False)) w )

helper :: Int -> HelperEntry
helper n = HelperEntry (BS.pack [198, 51, 100, fromIntegral n]) 7855 (BS.replicate 32 1) Nothing

testHelpers :: IO Bool
testHelpers = do
    let good = map helper [1 .. 20]
        bad = (helper 99) { hePort = 0 }
    withRelay 19556 defaultRelayLimits (bad : good) $ \rs _ -> do
        (ch, _) <- gated rs
        ids <- padded [rid1]
        _ <- sendFirstMsg ch (Park ids)
        _ <- answer ch
        _ <- sendMsg ch Helpers
        first <- answer ch
        a <- case first of
            Just (Just (HelpersAre es)) -> assertEq "16 different listed entries" (16, 16, True)
                (length es, length (nub es), all (`elem` good) es)
            other -> assertEq "HELPERS_ARE" "" (show other)
        _ <- sendMsg ch Helpers
        b <- assertEq "asked again at once: refused" (Just (Just (Refused RefuseQuota))) =<< answer ch
        _ <- sendMsg ch Ping
        c <- assertEq "and the connection stays" (Just (Just Pong)) =<< answer ch
        closeChannel ch
        pure (a && b && c)

testFirstMessages :: IO Bool
testFirstMessages = withRelay 19557 defaultRelayLimits [] $ \rs _ -> do
    results <- mapM (ask rs) [ \ch -> sendFirstMsg ch Ping
                             , \ch -> sendFirstMsg ch Helpers
                             , \ch -> sendMsg ch Helpers ]
    assertEq "not a first message, or another version"
        [ Just (Just (Refused why)) | why <- [RefuseProtocol, RefuseProtocol, RefuseVersion] ]
        results
  where
    ask rs send = do
        (ch, _) <- gated rs
        void (send ch)
        r <- answer ch
        closeChannel ch
        pure r
