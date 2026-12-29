-- SPDX-License-Identifier: Apache-2.0
-- | Two relays in a row over localhost TCP.  Both relays and the client are on
-- 127.0.0.1, so the address rule is replaced where a circuit is wanted, as the
-- REACH tests replace theirs.  Part of suite @live-relay@.
module Test.Network.TwoRelay (runTests) where

import Control.Concurrent (forkIO, killThread)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (bracket, finally)
import Control.Monad (forever)
import qualified Data.ByteString as BS
import Data.IORef (modifyIORef', newIORef, readIORef)
import GHC.Clock (getMonotonicTime)
import System.Timeout (timeout)

import Test.Network.RelayParkUtil
import Test.Util (assertEq)
import UmbraVox.Chat.Session (recvChatMessage, sendChatMessage)
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), genNodeIdentity)
import UmbraVox.Network.LiveRelay.Circuit (circuitOf)
import UmbraVox.Network.LiveRelay.Client
import UmbraVox.Network.LiveRelay.Extend (allowedTarget, defaultExtendRule)
import UmbraVox.Network.LiveRelay.Protocol
import UmbraVox.Network.LiveRelay.Server
import UmbraVox.Network.LiveRelay.Spend (Pace(..))
import UmbraVox.Network.LiveRelay.TwoRelay
import UmbraVox.Network.Noise (noiseHandshakeResponderWith)
import UmbraVox.Network.Transport (accept, closeListener, listenOn)
import UmbraVox.Network.TransportClass
    ( AnyTransport(..), anyClose, anyInfo, anyRecv, anySend )
import UmbraVox.Protocol.CBOR (encodeMessage)
import UmbraVox.Protocol.Handshake
    (genIdentity, getW32BE, handshakeInitiator, handshakeResponderOpen)

runTests :: IO Bool
runTests = and <$> sequence
    [ testRule, testEntries, testChat, testOneAnswer, testForbiddenInside, testLimits
    , testPeerGoes, testOtherVersion ]

rid1 :: BS.ByteString
rid1 = BS.replicate 32 0x61

-- | A relay service; @open@ lets it extend to this computer.
withRelay :: Int -> Bool -> RelayLimits -> (RelayServer -> RelayEntry -> IO Bool) -> IO Bool
withRelay port open limits act = do
    ident <- genNodeIdentity
    rs <- newRelayServer ident limits (pure [])
    if open then setExtendRule rs (\_ _ -> True) else pure ()
    startRelayService rs port >>= \case
        Left e -> assertEq "relay service" "" e
        Right svc -> act rs (RelayEntry "127.0.0.1" port (niPublic ident))
            `finally` stopRelayService svc

quick :: RelayLimits
quick = defaultRelayLimits { rlExtendDeadlineUs = 1000000 }

testRule :: IO Bool
testRule = do
    let v4 a b c d = BS.pack [a, b, c, d]
        mapped a = BS.replicate 10 0 <> BS.pack [0xff, 0xff] <> a
        key = BS.replicate 32 1
        target a p = ExtendTarget a p key
        ok own = allowedTarget defaultExtendRule (BS.replicate 32 2) own
        decoded a = case decodeRelayMsg (encodeRelayMsg (Extend (target a 443))) of
            Just (Extend t) -> ok [] t
            _ -> False
    a <- assertEq "public at 443 and from 1024 up" [True, True, True]
        (map (ok [] . target (v4 8 8 8 8)) [443, 1024, 65535])
    b <- assertEq "other system ports" [False, False, False]
        (map (ok [] . target (v4 8 8 8 8)) [22, 80, 1023])
    c <- assertEq "private, loopback, link-local, shared, multicast, mapped private"
        (replicate 8 False)
        (map decoded [ v4 10 0 0 1, v4 127 0 0 1, v4 192 168 1 1, v4 169 254 1 1
                     , v4 100 64 0 1, v4 224 0 0 1, mapped (v4 10 0 0 1), BS.replicate 15 0 <> BS.pack [1] ])
    d <- assertEq "own address and own network refused, another network taken" [False, False, True]
        (map (ok [v4 8 8 8 8] . (`target` 443)) [v4 8 8 8 8, v4 8 8 8 9, v4 9 9 9 9])
    e <- assertEq "own key refused" False
        (allowedTarget defaultExtendRule key [] (target (v4 8 8 8 8) 443))
    pure (and [a, b, c, d, e])

testEntries :: IO Bool
testEntries = do
    let key = BS.replicate 32 3
        entry h p = RelayEntry h p key
    a <- assertEq "no names, no port out of range" [Nothing, Nothing, Nothing]
        (map extendTargetOf [entry "relay.example" 7855, entry "8.8.8.8" 0, entry "8.8.8.8" 65536])
    b <- assertEq "a mapped literal is its IPv4 address" (Just (BS.pack [8, 8, 8, 8]))
        (etAddress <$> extendTargetOf (entry "::ffff:8.8.8.8" 443))
    same <- relayJoinTwo (entry "8.8.8.8" 443) (entry "9.9.9.9" 443) [rid1]
    c <- assertEq "one key is one relay: no dial" True (failsWith TwoSameRelay same)
    pure (a && b && c)

failsWith :: TwoRelayError -> Either TwoRelayError a -> Bool
failsWith why = either (== why) (const False)

-- | A relay whose incoming connections are listed by their source.
withTapped :: Int -> (RelayServer -> IO [String] -> RelayEntry -> IO Bool) -> IO Bool
withTapped port act = do
    ident <- genNodeIdentity
    rs <- newRelayServer ident defaultRelayLimits (pure [])
    seen <- newIORef []
    bracket (listenOn port) closeListener $ \listener -> do
        let serve = forever $ do
                t <- AnyTransport <$> accept listener
                modifyIORef' seen (anyInfo t :)
                forkIO (serveRelayConnection rs t)
        bracket (forkIO serve) killThread $ \_ ->
            act rs (readIORef seen) (RelayEntry "127.0.0.1" port (niPublic ident))

joinTwo :: RelayEntry -> RelayEntry -> Held -> IO (Maybe (AnyTransport, AnyTransport))
joinTwo first second parkedAt = do
    accepted <- newEmptyMVar
    _ <- forkIO (acceptNext second parkedAt >>= putMVar accepted)
    relayJoinTwo first second [rid1] >>= \case
        Left _ -> pure Nothing
        Right j -> timeout stepUs (takeMVar accepted) >>= \case
            Just (Right q) -> pure (Just (j, q))
            _ -> anyClose j >> pure Nothing

-- | The chat handshake and a text each way.  The first relay has no parked id,
-- so a join that reached it would be refused; the second relay sees two
-- sources only: the parked side and the first relay.
testChat :: IO Bool
testChat = withRelay 18700 True defaultRelayLimits $ \one first ->
    withTapped 18701 $ \two sources second -> parkAt second [rid1] >>= \case
        Left e -> assertEq "park" "" (show e)
        Right p -> do
            met <- joinTwo first second p
            ok <- case met of
                Nothing -> assertEq "joined through two relays" True False
                Just (j, q) -> do
                    a <- chat j q
                    ids <- relayParkedIds one
                    b <- assertEq "the first relay holds no id and no circuit of its own" (0, (0, 0))
                        . (,) ids =<< relayCounts one
                    c <- assertEq "one circuit on, one from a relay" ((1, 0), (0, 1))
                        =<< ((,) <$> relayTransitCounts one <*> relayTransitCounts two)
                    n <- length <$> sources
                    d <- assertEq "park, transit and accept are all that reach the second" 3 n
                    anyClose j
                    anyClose q
                    e <- assertEq "closing frees both relays" True
                        =<< waitFor ((&&) <$> ((== (0, 0)) <$> relayTransitCounts one)
                                          <*> ((== (0, 0)) <$> relayTransitCounts two))
                    pure (and [a, b, c, d, e])
            unparkAt p
            pure ok

chat :: AnyTransport -> AnyTransport -> IO Bool
chat alice bob = do
    aliceIk <- genIdentity
    bobIk <- genIdentity
    done <- newEmptyMVar
    _ <- forkIO (handshakeResponderOpen bob bobIk (const (pure True)) >>= putMVar done)
    mA <- timeout stepUs (handshakeInitiator alice aliceIk)
    mB <- timeout stepUs (takeMVar done)
    case (mA, mB) of
        (Just a0, Just b0) -> do
            let text = BS.replicate 17000 0x61  -- more than one DATA chunk
            sendChatMessage a0 (BS.replicate 32 1) text 0 >>= \case
                Left e -> assertEq "send" "" (show e)
                Right (_, wire) -> do
                    _ <- forkIO (anySend alice (encodeMessage wire))
                    len <- anyRecv bob 4
                    body <- anyRecv bob (fromIntegral (getW32BE len))
                    got <- recvChatMessage b0 Nothing body
                    assertEq "the text arrives" (Just text)
                        (either (const Nothing) (fmap (\(_, _, t) -> t)) got)
        _ -> assertEq "chat handshake" True False

-- | Forbidden address, system port, no relay there, wrong key, silent: one
-- answer, no earlier than the deadline.
testOneAnswer :: IO Bool
testOneAnswer = withRelay 18702 False quick $ \_ closed ->
    withRelay 18703 True quick $ \_ open -> withRelay 18704 False defaultRelayLimits $ \_ other ->
        bracket (listenOn 18705) closeListener $ \_ -> do
            let at p = other { rePort = p }
                timed first second = do
                    start <- getMonotonicTime
                    r <- relayJoinTwo first second [rid1]
                    end <- getMonotonicTime
                    pure (failsWith TwoNoCircuit r, end - start >= 1.0 && end - start < 6.0)
            got <- sequence
                [ timed closed other, timed open (at 80), timed open (at 18706)
                , timed open other { reKey = BS.replicate 32 9 }, timed open (at 18705) ]
            assertEq "forbidden, system port, refused, wrong key, silent"
                (replicate 5 (True, True)) got

-- | Ask a relay for TRANSIT as another relay would and send @msg@ inside.
inside :: RelayEntry -> RelayMsg -> IO (Maybe RelayMsg)
inside entry msg = openFresh entry >>= \case
    Left _ -> pure Nothing
    Right outer -> flip finally (closeChannel outer) $ do
        _ <- sendFirstMsg outer Transit
        recvMsg outer >>= \case
            Just TransitOk -> do
                circuit <- circuitOf outer "test"
                fresh <- genNodeIdentity
                relaySecure entry (niSecret fresh, niPublic fresh) circuit >>= \case
                    Left _ -> pure Nothing
                    Right inner -> sendFirstMsg inner msg >> recvMsg inner
            other -> pure other

testForbiddenInside :: IO Bool
testForbiddenInside = withRelay 18707 True defaultRelayLimits $ \_ entry -> do
    let target = ExtendTarget (BS.pack [127, 0, 0, 1]) 18708 (BS.replicate 32 4)
    got <- timeout stepUs (mapM (inside entry)
        [ Extend target, Transit, Park (replicate 16 rid1), Reach True 18708
        , Publish "record", Accept (BS.replicate 16 1), Helpers ])
    a <- assertEq "only CONNECT inside TRANSIT"
        (Just (replicate 7 (Just (Refused RefuseProtocol)))) got
    b <- assertEq "CONNECT is answered as usual" (Just (Just (Refused RefuseUnavailable)))
        =<< timeout stepUs (inside entry (Connect [rid1]))
    pure (a && b)

testLimits :: IO Bool
testLimits = do
    let none f = withRelay 18710 True (f quick) $ \_ first ->
            withRelay 18711 False defaultRelayLimits $ \_ second ->
                failsWith (TwoFirst (RelayRefusedWith RefuseQuota))
                    <$> relayJoinTwo first second [rid1]
    a <- assertEq "no circuit in all" True =<< none (\l -> l { rlExtendsTotal = 0 })
    b <- assertEq "no circuit for a source" True =<< none (\l -> l { rlExtendsPerSource = 0 })
    c <- assertEq "no circuit to a target" True =<< none (\l -> l { rlExtendsPerTarget = 0 })
    d <- assertEq "no EXTEND left this minute" True =<< none (\l -> l { rlExtendPace = Pace 30 0 })
    e <- withRelay 18712 True quick $ \_ first ->
        withRelay 18713 False defaultRelayLimits { rlTransitPerRelay = 0 } $ \_ second ->
            assertEq "a full pool behind the first relay is not told apart" True
                . failsWith TwoNoCircuit =<< relayJoinTwo first second [rid1]
    pure (and [a, b, c, d, e])

-- | Either relay stops while the circuit is open: both ends see it end.
testPeerGoes :: IO Bool
testPeerGoes = do
    a <- goes "the first relay stops" True 18714 18715
    b <- goes "the second relay stops" False 18716 18717
    pure (a && b)

goes :: String -> Bool -> Int -> Int -> IO Bool
goes name stopFirst portOne portTwo = do
    identOne <- genNodeIdentity
    identTwo <- genNodeIdentity
    one <- newRelayServer identOne defaultRelayLimits (pure [])
    two <- newRelayServer identTwo defaultRelayLimits (pure [])
    setExtendRule one (\_ _ -> True)
    Right svcOne <- startRelayService one portOne
    Right svcTwo <- startRelayService two portTwo
    let first = RelayEntry "127.0.0.1" portOne (niPublic identOne)
        second = RelayEntry "127.0.0.1" portTwo (niPublic identTwo)
    flip finally (stopRelayService svcOne >> stopRelayService svcTwo) $
        parkAt second [rid1] >>= \case
            Left e -> assertEq "park" "" (show e)
            Right p -> joinTwo first second p >>= \case
                Nothing -> assertEq (name ++ ": joined") True False
                Just (j, q) -> do
                    stopRelayService (if stopFirst then svcOne else svcTwo)
                    endJ <- timeout stepUs (anyRecv j 1)
                    endQ <- timeout stepUs (anyRecv q 1)
                    anyClose j
                    anyClose q
                    unparkAt p
                    assertEq (name ++ ": both ends end") (Just BS.empty, Just BS.empty) (endJ, endQ)

-- | A relay of the former version answers REFUSED version.
testOtherVersion :: IO Bool
testOtherVersion = do
    ident <- genNodeIdentity
    bracket (listenOn 18718) closeListener $ \listener -> do
        done <- newEmptyMVar
        _ <- forkIO $ do
            t <- AnyTransport <$> accept listener
            noiseHandshakeResponderWith relayPrologue (niSecret ident) (niPublic ident) t >>= \case
                Nothing -> pure ()
                Just (ns, _) -> do
                    ch <- newChannel t ns
                    _ <- recvFirstMsg ch
                    _ <- sendMsg ch (Refused RefuseVersion)
                    takeMVar done
                    closeChannel ch
        let old = RelayEntry "127.0.0.1" 18718 (niPublic ident)
            beyond = RelayEntry "127.0.0.1" 18719 (BS.replicate 32 5)
        r <- relayJoinTwo old beyond [rid1]
        putMVar done ()
        assertEq "the helper speaks another version" True
            (failsWith (TwoFirst (RelayRefusedWith RefuseVersion)) r)
