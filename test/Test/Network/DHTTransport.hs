-- SPDX-License-Identifier: Apache-2.0
-- | Tests for the Noise IK DHT transport (DHT-NET M24.4.4,
-- MVP-NET-DHT): payload codec, frame codec, identity binding, the
-- outbound session pool with stale-session retry, and inbound server
-- policy (sender binding, non-DHT payloads, store caps, misconfigured
-- identity).
module Test.Network.DHTTransport (runTests) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Exception (SomeException, try)
import qualified Data.ByteString as BS
import Control.Monad (filterM, forM, forM_)
import Data.IORef (atomicModifyIORef')
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.IORef (modifyIORef, newIORef, readIORef, writeIORef)
import System.Timeout (timeout)

import Test.Util (assertEq, strToBS)
import UmbraVox.Network.DHT
    ( DHTState(..), dueChecks, handleMessageWith, newDHTState, publishPresence, relayStem )
import UmbraVox.Network.DHT.Presence (sealPresence)
import UmbraVox.Network.DHT.Record (encodeRecord)
import UmbraVox.Network.DHT.StemCheck (setCheckPause)
import UmbraVox.Network.DHT.RPC (encodeDHTMessage)
import UmbraVox.Network.DHT.RoutingTable
    ( RoutingTable(..), connectedAddress, insertNode, lookupNode, newRoutingTable, noteConnected
    , removeNode )
import UmbraVox.Network.DHT.Stem (StemState(..), dialableNodes, installStemSender, networkCount)
import UmbraVox.Network.DHT.Store (localLookup)
import UmbraVox.Network.DHT.Transport
import UmbraVox.Network.DHT.Types
    ( DHTConfig(..)
    , DHTMessage(..)
    , DHTNode(..)
    , KBucket(..)
    , NodeId(..)
    , defaultDHTConfig
    , deriveNodeId
    )
import UmbraVox.Network.Noise (noiseEncrypt, noiseHandshakeInitiator)
import UmbraVox.Network.Protocol (AppMessageType(..), appMessageTypeByte)
import UmbraVox.Network.Transport.Loopback (newLoopbackPair)
import UmbraVox.Network.TransportClass (AnyTransport(..), TransportHandle(..), anyClose, anyInfo, anyRecv, anySend)
import UmbraVox.Protocol.Encoding (putWord32BE)

-- | A transport that is permanently at end-of-stream.
data EOFTransport = EOFTransport

instance TransportHandle EOFTransport where
    thSend _ _   = pure ()
    thRecv _ _   = pure BS.empty
    thClose _    = pure ()
    thInfo  _    = "eof"

-- | Fast test configuration: 200 ms round trips.
testConfig :: DHTTransportConfig
testConfig = defaultDHTTransportConfig { dtcTimeoutUs = 200 * 1000 }

-- | A routing-table record for a node served by @ident@ over @st@.
mkPeerNode :: DHTState -> DHTNodeIdentity -> String -> DHTNode
mkPeerNode st ident addr = DHTNode
    { dhtNodeId    = dhSelfId st
    , dhtPublicKey = niPublic ident
    , dhtAddress   = addr
    , dhtLastSeen  = 0
    , dhtRTT       = Nothing
    }

-- | A connector whose every call yields a fresh loopback connection to
-- a server thread serving @st@ with @ident@ on the other end.
loopbackConnector :: DHTState -> DHTNodeIdentity -> DHTServeLimits
                  -> IO (String -> IO AnyTransport)
loopbackConnector st ident limits = pure $ \_addr -> do
    (a, b) <- newLoopbackPair "dht-transport"
    _ <- forkIO (serveDHTConnection st ident limits (AnyTransport b))
    pure (AnyTransport a)

-- | A transport that says its other end is at @address@.
data At = At BS.ByteString AnyTransport

instance TransportHandle At where
    thSend (At _ t) = anySend t
    thRecv (At _ t) = anyRecv t
    thClose (At _ t) = anyClose t
    thInfo (At _ t) = anyInfo t
    thPeerAddress (At a _) = Just a

-- | D22-28: a node listed by host name counts for the network the
-- connection to it really went to, after its handshake.
testNameNetworks :: IO Bool
testNameNetworks = do
    servers <- forM [1 .. 3 :: Int] $ \_ -> do
        ident <- genNodeIdentity
        st <- newDHTState defaultDHTConfig (niPublic ident) Nothing
        pure (st, ident)
    where_ <- newIORef (BS.pack [203, 0, 113, 1])
    spread <- newIORef False
    let names = ["a.test:1", "b.test:1", "c.test:1"]
        connect addr = case lookup addr (zip names servers) of
            Just (st, ident) -> do
                (x, y) <- newLoopbackPair "dht-names"
                _ <- forkIO (serveDHTConnection st ident defaultDHTServeLimits (AnyTransport y))
                base <- readIORef where_
                apart <- readIORef spread
                let third = fromIntegral (length (takeWhile (/= addr) names))
                    at = if apart then BS.pack [198, 51, third, 1] else base
                pure (AnyTransport (At at (AnyTransport x)))
            Nothing -> ioError (userError "unknown name")
        nodes = [ mkPeerNode st ident name | (name, (st, ident)) <- zip names servers ]
    me <- genNodeIdentity
    mine <- newDHTState defaultDHTConfig (niPublic me) Nothing
    mapM_ (insertNode (dhRoutingTable mine)) nodes
    let count = networkCount (dhStem mine) =<< dialableNodes (dhRoutingTable mine)
        pingAll = do
            dt <- newDHTTransport me connect testConfig
            setConnectedHook dt (\nid peer _ -> noteConnected (dhRoutingTable mine) nid peer)
            answers <- mapM (\n -> dhtSendRPC dt n (Ping (niNodeId me))) nodes
            closeDHTTransport dt
            pure (length (filter (/= Nothing) answers))
    a <- assertEq "names alone count for no network" 0 =<< count
    -- A handshake that fails: the server has another key.
    wrong <- genNodeIdentity
    dtW <- newDHTTransport me connect testConfig
    setConnectedHook dtW (\nid peer _ -> noteConnected (dhRoutingTable mine) nid peer)
    forM_ nodes $ \n -> do
        nid <- deriveNodeId (niPublic wrong)
        dhtSendRPC dtW n { dhtNodeId = nid, dhtPublicKey = niPublic wrong } (Ping (niNodeId me))
    closeDHTTransport dtW
    b <- assertEq "a failed handshake counts nothing" 0 =<< count
    c <- assertEq "three names answer" 3 =<< pingAll
    d <- assertEq "three names on one machine count once" 1 =<< count
    writeIORef spread True
    _ <- pingAll
    e <- assertEq "a name that connects elsewhere later moves network" 3 =<< count
    forM_ (take 1 nodes) (removeNode (dhRoutingTable mine) . dhtNodeId)
    mapM_ (insertNode (dhRoutingTable mine)) nodes
    f <- assertEq "dropped with the entry" 2 =<< count
    pure (a && b && c && d && e && f)

-- | What is kept beside the routing table stays within it, however many
-- nodes answer (here one place and one replacement per bucket).
testConnectedBounded :: IO Bool
testConnectedBounded = do
    rt <- newRoutingTable (NodeId (BS.replicate 32 0)) 1
    ids <- forM [1 .. 200 :: Int] $ \i -> do
        nid <- deriveNodeId (BS.pack [fromIntegral i, 7])
        let node = DHTNode nid BS.empty "h:1" 0 Nothing
        -- As the service does: told of the answer, then the node is recorded.
        noteConnected rt nid (Just (BS.pack [1, 2, 3, 4]))
        _ <- insertNode rt node
        -- And one that answers and never enters the table.
        other <- deriveNodeId (BS.pack [fromIntegral i, 8])
        noteConnected rt other (Just (BS.pack [1, 2, 3, 4]))
        pure [nid, other]
    buckets <- readIORef (rtBuckets rt)
    let held = concatMap (\b -> map dhtNodeId (kbEntries b ++ kbReplacement b)) buckets
    known <- filterM (fmap (/= Nothing) . connectedAddress rt) (concat ids)
    a <- assertEq "nothing is kept of a node outside the table" [] (filter (`notElem` held) known)
    entries <- filterM (fmap (/= Nothing) . connectedAddress rt)
        (concatMap (map dhtNodeId . kbEntries) buckets)
    b <- assertEq "an entry that answered before it was recorded keeps its address"
        (length (concatMap kbEntries buckets)) (length entries)
    pure (a && b)

-- | A closed transport dials nothing again: not for a check of an own
-- record waiting for its answer, not for a relayed check or a forward still
-- waiting out its jitter, and not on a later request.
testClosedStaysClosed :: IO Bool
testClosedStaysClosed = do
    servers <- forM [1 .. 3 :: Int] $ \_ -> do
        ident <- genNodeIdentity
        st <- newDHTState defaultDHTConfig (niPublic ident) Nothing
        pure (st, ident)
    dials <- newIORef (0 :: Int)
    let names = [ "127.0." ++ show i ++ ".1:1" | i <- [1 .. 3 :: Int] ]
        connect addr = case lookup addr (zip names servers) of
            Just (st, ident) -> do
                atomicModifyIORef' dials (\n -> (n + 1, ()))
                (x, y) <- newLoopbackPair "dht-closed"
                _ <- forkIO (serveDHTConnection st ident defaultDHTServeLimits (AnyTransport y))
                pure (AnyTransport x)
            Nothing -> ioError (userError "unknown name")
        nodes = [ mkPeerNode st ident name | (name, (st, ident)) <- zip names servers ]
    me <- genNodeIdentity
    mine <- newDHTState defaultDHTConfig (niPublic me) Nothing
    mapM_ (insertNode (dhRoutingTable mine)) nodes
    dt <- newDHTTransport me connect testConfig
    installStemSender (dhStem mine) (dhtSendRPC dt)
    setCheckPause (ssChecks (dhStem mine)) (threadDelay 100000)
    now <- floor <$> getPOSIXTime
    published <- publishPresence mine (BS.pack [1 .. 32]) (BS.replicate 32 9) "closing" now (dhtSendRPC dt)
    a <- assertEq "published" (Right 1) published
    checks <- dueChecks mine (dhtSendRPC dt) (now + 100)
    mapM_ forkIO checks
    other <- genNodeIdentity
    sealed <- sealPresence (BS.pack [2 .. 33]) (BS.replicate 32 8) now 3600 "relayed"
    (key, record) <- either (ioError . userError . show) pure sealed
    let from = niNodeId other
    _ <- handleMessageWith mine (StemCheck from (BS.replicate 16 1) key 0) (Just (niPublic other)) now
    _ <- relayStem mine (Just (niPublic other)) from key (encodeRecord record) 0 now
    closeDHTTransport dt
    atClose <- readIORef dials
    threadDelay 1500000
    later <- dhtSendRPC dt (head1 nodes) (Ping (niNodeId me))
    after <- readIORef dials
    b <- assertEq "no dial after the close" atClose after
    c <- assertEq "and no answer" Nothing later
    d <- assertEq "no session is kept" 0 =<< dhtSessionCount dt
    pure (a && b && c && d)
  where
    head1 ns = case ns of
        (n : _) -> n
        [] -> error "three nodes"

allPass :: (a -> IO Bool) -> [a] -> IO Bool
allPass f xs = and <$> mapM f xs

runTests :: IO Bool
runTests = do
    putStrLn "[DHTTransport] Running Noise IK DHT transport tests..."
    results <- sequence
        [ testPayloadCodec
        , testFrameCodec
        , testIdentityBinding
        , testRPCRoundTrip
        , testStaleSessionRetry
        , testServerPolicy
        , testNameNetworks
        , testConnectedBounded
        , testClosedStaysClosed
        , testSilentPeers
        ]
    let passed = length (filter id results)
    putStrLn $ "[DHTTransport] " ++ show passed ++ "/" ++ show (length results) ++ " passed."
    pure (and results)

------------------------------------------------------------------------
-- Payload codec
------------------------------------------------------------------------

testPayloadCodec :: IO Bool
testPayloadCodec = do
    let sender = NodeId (BS.replicate 32 0x01)
        target = NodeId (BS.replicate 32 0x02)
        node1  = DHTNode
            { dhtNodeId    = target
            , dhtPublicKey = BS.empty
            , dhtAddress   = "h:1"
            , dhtLastSeen  = 5
            , dhtRTT       = Nothing
            }
        msgs =
            [ Ping sender
            , Pong sender
            , FindNode sender target
            , FindNodeReply sender [node1]
            , Store sender (strToBS "k") (strToBS "v")
            , FindValue sender (strToBS "k")
            , FindValueReply sender (Right (strToBS "v"))
            , FindValueReply sender (Left [node1])
            ]
    a <- allPass (\m -> assertEq "payload round-trip" (Just m)
                (decodeDHTPayload (encodeDHTPayload m))) msgs
    let chatTagged = BS.singleton (appMessageTypeByte AppChat)
                    <> encodeDHTMessage (Ping sender)
    b <- assertEq "chat-tagged payload rejected" Nothing (decodeDHTPayload chatTagged)
    c <- assertEq "truncated payload rejected" Nothing
            (decodeDHTPayload (BS.take 10 (encodeDHTPayload (Ping sender))))
    d <- assertEq "empty payload rejected" Nothing (decodeDHTPayload BS.empty)
    e <- assertEq "payload prefix is AppDHT" (appMessageTypeByte AppDHT)
            (BS.head (encodeDHTPayload (Ping sender)))
    pure (a && b && c && d && e)

------------------------------------------------------------------------
-- Frame codec
------------------------------------------------------------------------

testFrameCodec :: IO Bool
testFrameCodec = do
    (a, b) <- newLoopbackPair "frame"
    sendFrame (AnyTransport a) (strToBS "hello frame")
    m1 <- recvFrame (AnyTransport b)
    r1 <- assertEq "frame round-trip" (Just (strToBS "hello frame")) m1
    anySend (AnyTransport a) (putWord32BE 0xFFFFFFFF)
    m2 <- recvFrame (AnyTransport b)
    r2 <- assertEq "oversized length rejected" Nothing m2
    anySend (AnyTransport a) (putWord32BE 0)
    m3 <- recvFrame (AnyTransport b)
    r3 <- assertEq "zero length rejected" Nothing m3
    m4 <- recvFrame (AnyTransport EOFTransport)
    r4 <- assertEq "end-of-stream header rejected" Nothing m4
    e1 <- try (sendFrame (AnyTransport a) BS.empty) :: IO (Either SomeException ())
    r5 <- assertEq "empty frame refused" True (either (const True) (const False) e1)
    e2 <- try (sendFrame (AnyTransport a) (BS.replicate 70000 0x00))
        :: IO (Either SomeException ())
    r6 <- assertEq "oversized frame refused" True (either (const True) (const False) e2)
    pure (r1 && r2 && r3 && r4 && r5 && r6)

------------------------------------------------------------------------
-- Identity binding
------------------------------------------------------------------------

testIdentityBinding :: IO Bool
testIdentityBinding = do
    bad <- mkNodeIdentity (BS.replicate 31 0x01)
    a <- assertEq "short secret rejected" Nothing bad
    ident <- genNodeIdentity
    other <- genNodeIdentity
    nid <- deriveNodeId (niPublic ident)
    b <- assertEq "node id binds public key" nid (niNodeId ident)
    let node = mkPeerNode' ident
    k1 <- verifiedPeerKey node
    c <- assertEq "bound node is dialable" (Just (niPublic ident)) k1
    k2 <- verifiedPeerKey node { dhtPublicKey = BS.empty }
    d <- assertEq "node without key is not dialable" Nothing k2
    k3 <- verifiedPeerKey node { dhtNodeId = NodeId (BS.replicate 32 0x09) }
    e <- assertEq "mismatched node id is not dialable" Nothing k3
    k4 <- verifiedPeerKey node { dhtPublicKey = niPublic other }
    f <- assertEq "substituted key is not dialable" Nothing k4
    pure (a && b && c && d && e && f)
  where
    mkPeerNode' ident = DHTNode
        { dhtNodeId    = niNodeId ident
        , dhtPublicKey = niPublic ident
        , dhtAddress   = "bound:1"
        , dhtLastSeen  = 0
        , dhtRTT       = Nothing
        }

------------------------------------------------------------------------
-- Outbound RPC over a pooled session
------------------------------------------------------------------------

testRPCRoundTrip :: IO Bool
testRPCRoundTrip = do
    identB <- genNodeIdentity
    stB <- newDHTState defaultDHTConfig { dhtBootstrapNodes = [] } (niPublic identB) Nothing
    a0 <- assertEq "state binds identity" (niNodeId identB) (dhSelfId stB)
    -- Exactly the frames exchanged below, so the server thread exits.
    connect <- loopbackConnector stB identB defaultDHTServeLimits { slMaxFramesPerConn = 3 }
    identA <- genNodeIdentity
    dt <- newDHTTransport identA connect testConfig
    let peer   = mkPeerNode stB identB "peer-B"
        senderA = niNodeId identA
    p1 <- dhtSendRPC dt peer (Ping senderA)
    a <- assertEq "Ping answered with responder Pong" (Just (Pong (dhSelfId stB))) p1
    learned <- lookupNode (dhRoutingTable stB) senderA
    b <- case learned of
        Nothing -> do
            putStrLn "  FAIL: server did not record authenticated sender"
            pure False
        Just n -> assertEq "server recorded handshake key" (niPublic identA) (dhtPublicKey n)
    f1 <- dhtSendRPC dt peer (FindNode senderA (dhSelfId stB))
    c <- case f1 of
        Just (FindNodeReply s _) -> assertEq "FindNodeReply sender" (dhSelfId stB) s
        _ -> do
            putStrLn "  FAIL: no FindNodeReply"
            pure False
    n1 <- dhtSessionCount dt
    d <- assertEq "session pooled across requests" 1 n1
    s1 <- dhtSendRPC dt peer (Store senderA (strToBS "raw-key") (strToBS "raw"))
    e <- assertEq "Store acknowledged without revealing acceptance"
            (Just (Pong (dhSelfId stB))) s1
    n0 <- dhtSendRPC dt peer { dhtPublicKey = BS.empty } (Ping senderA)
    f <- assertEq "node without key not dialable" Nothing n0
    n1' <- dhtSendRPC dt peer { dhtPublicKey = niPublic identA } (Ping senderA)
    g <- assertEq "mismatched key not dialable" Nothing n1'
    n2 <- dhtSendRPC dt peer { dhtAddress = "" } (Ping senderA)
    h <- assertEq "node without address not dialable" Nothing n2
    closeDHTTransport dt
    n3 <- dhtSessionCount dt
    i <- assertEq "pool empty after close" 0 n3
    pure (a0 && a && b && c && d && e && f && g && h && i)

-- | A pooled session whose peer has gone away is evicted and the
-- request retried once on a fresh connection.
testStaleSessionRetry :: IO Bool
testStaleSessionRetry = do
    identB <- genNodeIdentity
    stB <- newDHTState defaultDHTConfig { dhtBootstrapNodes = [] } (niPublic identB) Nothing
    -- The server closes after a single frame.
    connect <- loopbackConnector stB identB defaultDHTServeLimits { slMaxFramesPerConn = 1 }
    identA <- genNodeIdentity
    dt <- newDHTTransport identA connect testConfig
    let peer   = mkPeerNode stB identB "peer-B"
        senderA = niNodeId identA
    p1 <- dhtSendRPC dt peer (Ping senderA)
    a <- assertEq "first request on fresh session" (Just (Pong (dhSelfId stB))) p1
    -- Second request: the pooled session is dead (times out), evicted,
    -- and the retry opens a new connection.
    p2 <- dhtSendRPC dt peer (Pong senderA)
    b <- assertEq "stale session retried on fresh connection"
            (Just (Pong (dhSelfId stB))) p2
    closeDHTTransport dt
    pure (a && b)

------------------------------------------------------------------------
-- Inbound server policy
------------------------------------------------------------------------

testServerPolicy :: IO Bool
testServerPolicy = do
    identB <- genNodeIdentity
    stB <- newDHTState defaultDHTConfig { dhtBootstrapNodes = [] } (niPublic identB) Nothing
    identA <- genNodeIdentity
    let senderA = niNodeId identA
        spoofed = NodeId (BS.replicate 32 0x77)
        peer    = mkPeerNode stB identB "peer-B"

    -- (1) A message claiming a NodeId that does not match the handshake
    --     key is dropped by the DHT layer and never recorded.
    connect1 <- loopbackConnector stB identB defaultDHTServeLimits { slMaxFramesPerConn = 1 }
    dt1 <- newDHTTransport identA connect1 testConfig
    r1 <- dhtSendRPC dt1 peer (Ping spoofed)
    a <- case r1 of
        Just (Pong _) -> pure True   -- generic acknowledgement, no state change
        _ -> do
            putStrLn "  FAIL: spoofed sender produced no acknowledgement"
            pure False
    closeDHTTransport dt1
    rec1 <- lookupNode (dhRoutingTable stB) spoofed
    b <- assertEq "spoofed sender not recorded" Nothing rec1
    rec2 <- lookupNode (dhRoutingTable stB) senderA
    c <- assertEq "dropped message records no sender at all" Nothing rec2

    -- (2) Store cap: the connection is closed after the cap is reached.
    connect2 <- loopbackConnector stB identB
        defaultDHTServeLimits { slMaxStoresPerConn = 1, slMaxFramesPerConn = 16 }
    dt2 <- newDHTTransport identA connect2 testConfig
    s1 <- dhtSendRPC dt2 peer (Store senderA (strToBS "k1") (strToBS "v1"))
    d <- assertEq "first store acknowledged" (Just (Pong (dhSelfId stB))) s1
    -- Second store exceeds the cap: the server closes without replying,
    -- the client evicts and retries on a fresh connection (which accepts
    -- one store), so the retry succeeds on the new session.
    s2 <- dhtSendRPC dt2 peer (Store senderA (strToBS "k2") (strToBS "v2"))
    e <- assertEq "store over cap answered by retried fresh session"
            (Just (Pong (dhSelfId stB))) s2
    -- A StemStore is acknowledged the same way (Dandelion++); a raw value
    -- is refused: nothing is kept, and nothing relayed.  The node's stem
    -- sender is installed for the check (a routed record would be fluffed
    -- or forwarded through it); it is asked for nothing, also after the
    -- jitter a forward would wait.
    stemLog <- newIORef []
    installStemSender (dhStem stB) (\_ m -> modifyIORef stemLog (m :) >> pure Nothing)
    s3 <- dhtSendRPC dt2 peer (StemStore senderA (strToBS "k3") (strToBS "v3") 0)
    e2 <- assertEq "StemStore acknowledged" (Just (Pong (dhSelfId stB))) s3
    kept <- localLookup (dhStore stB) (strToBS "k3") 1
    e3 <- assertEq "a raw StemStore value is not kept" Nothing kept
    threadDelay 600000
    relayed <- readIORef stemLog
    e4 <- assertEq "a raw StemStore value is relayed nowhere" ([] :: [DHTMessage]) relayed
    closeDHTTransport dt2

    -- (3) A non-DHT payload terminates the connection: no response.
    (a3, b3) <- newLoopbackPair "non-dht"
    _ <- forkIO (serveDHTConnection stB identB defaultDHTServeLimits (AnyTransport b3))
    mSt <- noiseHandshakeInitiator (niSecret identA) (niPublic identA) (niPublic identB)
        (\k -> pure (k == niPublic identB)) (AnyTransport a3)
    f <- case mSt of
        Nothing -> do
            putStrLn "  FAIL: manual handshake failed"
            pure False
        Just st -> case noiseEncrypt st
                (BS.singleton (appMessageTypeByte AppChat) <> strToBS "chat") of
            Nothing -> do
                putStrLn "  FAIL: encryption failed"
                pure False
            Just (_, ct) -> do
                sendFrame (AnyTransport a3) ct
                -- The server closes the connection without a frame: the read
                -- ends (Just Nothing).  Before 2026-12-16 a loopback close
                -- did not reach the peer, so this waited for a 200 ms
                -- timeout (Nothing), which a slow server would also pass.
                mResp <- timeout 5000000 (recvFrame (AnyTransport a3))
                assertEq "non-DHT payload: connection closed with no response"
                    (Just Nothing) mResp

    -- (4) A misconfigured server (identity not matching the state's node
    --     id) refuses before any handshake and returns promptly.
    identC <- genNodeIdentity
    (_, b4) <- newLoopbackPair "misconfigured"
    served <- timeout 1000000
        (serveDHTConnection stB identC defaultDHTServeLimits (AnyTransport b4))
    g <- assertEq "misconfigured identity refused before handshake" (Just ()) served

    pure (a && b && c && d && e && e2 && e3 && e4 && f && g)

-- | A connection that says nothing is closed, inbound and outbound, within
-- the time limit (both reads come before the other side is authenticated).
testSilentPeers :: IO Bool
testSilentPeers = do
    ident <- genNodeIdentity
    st <- newDHTState defaultDHTConfig (niPublic ident) Nothing
    (client, b) <- newLoopbackPair "silent-inbound"
    done <- newEmptyMVar
    _ <- forkIO (serveDHTConnection st ident
        defaultDHTServeLimits { slHandshakeUs = 200 * 1000 } (AnyTransport b) >> putMVar done ())
    served <- timeout 5000000 (takeMVar done)
    -- The client's end stays reachable until here: the runtime ends a read
    -- whose other end nothing holds.
    anyClose (AnyTransport client)
    a <- assertEq "a silent client is let go" (Just ()) served
    me <- genNodeIdentity
    quiet <- newLoopbackPair "silent-outbound"
    dt <- newDHTTransport me (\_ -> pure (AnyTransport (fst quiet))) testConfig
    answer <- timeout 5000000 (dhtSendRPC dt (mkPeerNode st ident "quiet") (Ping (niNodeId me)))
    closeDHTTransport dt
    c <- assertEq "a silent node is given up" (Just Nothing) answer
    pure (a && c)
