-- SPDX-License-Identifier: Apache-2.0
-- | Node exchange (doc/recovery/NODE-EXCHANGE.md section 3): the
-- 'SampleNodes' encoding with malformed, oversize and truncated input; the
-- responder's random, bounded, rate-limited sample; a received node enters
-- the table only after answering a ping as itself; answering nodes are
-- recorded; a full bucket prefers dialable nodes; and a live run of three
-- DHT nodes over Noise IK on loopback.
--
-- The fixes of the security review of 2026-12-18 (NODE-EXCHANGE.md
-- section 3; defect 6 is in the dht-record suite): the address policy
-- (4), the sample limit per network (1), lookups follow only learnable
-- addresses (4), the ping budget and failure memory of a round and a
-- black hole that delays only its own request (3), inbound timeouts, caps
-- and an accept loop that survives its cap (2), and the per-network caps of
-- the routing table (5).
module Test.Network.NodeExchange (runTests) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.STM (atomically, newTVarIO)
import Control.Exception (SomeException, finally, try)
import Data.IORef
import Data.List (nub, sort)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import System.Timeout (timeout)

import Test.Util (assertEq)
import UmbraVox.Network.DHT (DHTState(..), handleMessageFrom, handleMessageWith, newDHTState)
import UmbraVox.Network.DHT.Address
import UmbraVox.Network.DHT.Lookup (iterativeFindNode)
import UmbraVox.Network.DHT.NodeExchange
import UmbraVox.Network.DHT.RPC (decodeDHTMessage, encodeDHTMessage)
import UmbraVox.Network.DHT.RoutingTable
    ( InsertResult(..), RoutingTable(..), bucketIndex, insertNode, lookupNode, newRoutingTable
    , maxPerNetworkInBucket, maxPerNetworkInTable )
import UmbraVox.Network.DHT.Service
import UmbraVox.Network.DHT.Transport
import UmbraVox.Network.DHT.Types
import UmbraVox.Network.Transport (connectWithTimeoutUs)
import UmbraVox.Network.Transport.Loopback (newLoopbackPair)
import UmbraVox.Network.TransportClass (AnyTransport(..), anyClose)

runTests :: IO Bool
runTests = do
    putStrLn "[NodeExchange] Running node exchange tests..."
    results <- sequence
        [ testEncoding
        , testSampleReply
        , testRateLimit
        , testExchangeTakesOnlyAnsweringNodes
        , testRecordAnswering
        , testBucketPrefersDialable
        , testDispatch
        , testLiveThreeNodes
        , testAddressPolicy
        , testLimiterByNetwork
        , testLookupFollowsOnlyLearnable
        , testExchangeBudgetAndMemory
        , testBlackHoleDelaysOnlyItself
        , testInboundTimeouts
        , testInboundCaps
        , testAcceptLoopSurvivesCap
        , testNetworkCap
        ]
    let passed = length (filter id results)
    putStrLn $ "[NodeExchange] " ++ show passed ++ "/" ++ show (length results) ++ " passed."
    pure (and results)

-- | A node with the given key byte and address; its ID is SHA-256(key).
mkNode :: Int -> String -> IO DHTNode
mkNode i addr = do
    let key = BS.pack (map fromIntegral [i, i + 1 .. i + 31])
    nid <- deriveNodeId key
    pure (DHTNode nid key addr 0 Nothing)

selfNode :: IO NodeId
selfNode = deriveNodeId (BS.replicate 32 0xEE)

testEncoding :: IO Bool
testEncoding = do
    self <- selfNode
    nodes <- mapM (\i -> mkNode i ("10.0.0." ++ show i ++ ":7854")) [1 .. 17]
    let rt m = decodeDHTMessage (encodeDHTMessage m)
        reply16 = SampleNodesReply self (take 16 nodes)
        enc17 = encodeDHTMessage (FindNodeReply self nodes)
        -- The same bytes with the SampleNodesReply type byte: 17 nodes.
        over = BS.cons 0x09 (BS.drop 1 enc17)
        full = encodeDHTMessage reply16
    a <- assertEq "SampleNodes round trip" (Just (SampleNodes self)) (rt (SampleNodes self))
    b <- assertEq "SampleNodesReply with 16 nodes round trip" (Just reply16) (rt reply16)
    c <- assertEq "empty sample round trip" (Just (SampleNodesReply self [])) (rt (SampleNodesReply self []))
    d <- assertEq "a sample of 17 nodes is refused" Nothing (decodeDHTMessage over)
    e <- assertEq "truncated sample refused" Nothing (decodeDHTMessage (BS.take (BS.length full - 3) full))
    f <- assertEq "trailing byte refused" Nothing (decodeDHTMessage (full <> BS.singleton 0))
    g <- assertEq "truncated SampleNodes refused" Nothing
        (decodeDHTMessage (BS.take 20 (encodeDHTMessage (SampleNodes self))))
    pure (and [a, b, c, d, e, f, g])

-- | A table of 30 dialable nodes, 5 without an address and 5 with a key
-- that does not match their ID.
mixedTable :: IO (RoutingTable, [DHTNode])
mixedTable = do
    self <- selfNode
    rt <- newRoutingTable self 20
    good <- mapM (\i -> mkNode i ("10.1." ++ show i ++ ".1:7854")) [1 .. 30]
    blank <- mapM (\i -> mkNode i "") [101 .. 105]
    bad <- mapM (\i -> (\n -> n { dhtPublicKey = BS.replicate 32 7 }) <$> mkNode i "10.2.0.1:7854")
        [201 .. 205]
    mapM_ (insertNode rt) (good ++ blank ++ bad)
    pure (rt, good)

testSampleReply :: IO Bool
testSampleReply = do
    (rt, good) <- mixedTable
    lim <- newSampleLimiter
    let requester = maybe self0 dhtNodeId (safeHead good)
        self0 = NodeId BS.empty
    s1 <- sampleReply lim rt requester (sampleKey requester Nothing) 1000
    lim2 <- newSampleLimiter
    s2 <- sampleReply lim2 rt requester (sampleKey requester Nothing) 1000
    dial <- mapM isDialable s1
    a <- assertEq "at most 16 nodes" True (length s1 == maxSampleNodes)
    b <- assertEq "every node dialable, none the requester, no repeats" (True, False, True)
        (and dial, requester `elem` map dhtNodeId s1, nub (map dhtNodeId s1) == map dhtNodeId s1)
    c <- assertEq "two samples differ (random, not closest)" True
        (map dhtNodeId s1 /= map dhtNodeId s2)
    pure (a && b && c)

testRateLimit :: IO Bool
testRateLimit = do
    (rt, _) <- mixedTable
    lim <- newSampleLimiter
    r <- deriveNodeId (BS.replicate 32 0x42)
    let key = sampleKey r Nothing
    first <- sampleReply lim rt r key 5000
    again <- sampleReply lim rt r key (5000 + sampleIntervalSeconds - 1)
    later <- sampleReply lim rt r key (5000 + sampleIntervalSeconds)
    a <- assertEq "first answered, repeat within the interval empty, later answered"
        (True, True, True) (not (null first), null again, not (null later))
    -- 1024 networks fill the limiter; the next one is refused until they age out.
    lim2 <- newSampleLimiter
    let nets = [ sampleKey r (Just ("4/" ++ show i)) | i <- [0 .. 1023 :: Int] ]
        extra = sampleKey r (Just "4/extra")
    oks <- mapM (\k -> admitSample lim2 k 100) nets
    refused <- admitSample lim2 extra 100
    aged <- admitSample lim2 extra (100 + sampleIntervalSeconds)
    b <- assertEq "the limiter is bounded and frees entries after the interval"
        (True, False, True) (and oks, refused, aged)
    pure (a && b)

-- | The peer's sample holds: a good node, a node whose key does not match
-- its ID, a node that does not answer, an impostor that answers with
-- another ID, a loopback node and ourselves.  Only the good node enters the
-- table, and the bad-key and loopback nodes are never dialled.
testExchangeTakesOnlyAnsweringNodes :: IO Bool
testExchangeTakesOnlyAnsweringNodes = do
    self <- selfNode
    rt <- newRoutingTable self 20
    peer <- mkNode 1 "198.51.100.1:7854"
    goodN <- mkNode 40 "198.51.100.2:7854"
    badKey <- (\n -> n { dhtPublicKey = BS.replicate 32 9 }) <$> mkNode 41 "198.51.100.3:7854"
    silent <- mkNode 42 "198.51.100.4:7854"
    impostor <- mkNode 43 "198.51.100.5:7854"
    loop <- mkNode 44 "127.0.0.1:7854"
    other <- mkNode 45 "198.51.100.6:7854"
    let me = DHTNode self (BS.replicate 32 0xEE) "198.51.100.9:7854" 0 Nothing
    _ <- insertNode rt peer
    dialled <- newIORef []
    let send n msg = do
            modifyIORef' dialled (dhtAddress n :)
            pure $ case msg of
                SampleNodes _ | dhtNodeId n == dhtNodeId peer ->
                    Just (SampleNodesReply (dhtNodeId peer) [goodN, badKey, silent, impostor, loop, me])
                Ping _ | dhtNodeId n == dhtNodeId goodN -> Just (Pong (dhtNodeId goodN))
                Ping _ | dhtNodeId n == dhtNodeId impostor -> Just (Pong (dhtNodeId other))
                _ -> Nothing
    failed <- newFailedCandidates
    added <- exchangeNodes rt failed send
    present <- mapM (fmap (/= Nothing) . lookupNode rt . dhtNodeId) [goodN, badKey, silent, impostor, loop]
    addrs <- readIORef dialled
    a <- assertEq "one node added: the good one" (1, [True, False, False, False, False]) (added, present)
    b <- assertEq "the bad-key, loopback and own entries are never dialled" (False, False, False)
        ( dhtAddress badKey `elem` addrs, dhtAddress loop `elem` addrs, dhtAddress me `elem` addrs)
    -- A sample from a peer that answers as someone else is ignored.
    rt2 <- newRoutingTable self 20
    _ <- insertNode rt2 peer
    let liar n msg = case msg of
            SampleNodes _ -> pure (Just (SampleNodesReply (dhtNodeId other) [goodN]))
            _ -> send n msg
    failed2 <- newFailedCandidates
    added2 <- exchangeNodes rt2 failed2 liar
    c <- assertEq "a sample naming another sender is ignored" 0 added2
    pure (a && b && c)

testRecordAnswering :: IO Bool
testRecordAnswering = do
    self <- selfNode
    rt <- newRoutingTable self 20
    answering <- mkNode 60 "203.0.113.1:7854"
    quiet <- mkNode 61 "203.0.113.2:7854"
    noKey <- (\n -> n { dhtPublicKey = BS.empty }) <$> mkNode 62 "203.0.113.3:7854"
    let send n _ = pure (if dhtNodeId n == dhtNodeId quiet then Nothing else Just (Pong (dhtNodeId n)))
        rec = recordAnswering rt send
    _ <- rec answering (Ping self)
    _ <- rec quiet (Ping self)
    _ <- rec noKey (Ping self)
    found <- mapM (fmap (fmap dhtAddress) . lookupNode rt . dhtNodeId) [answering, quiet, noKey]
    assertEq "only the answering dialable node is recorded, with its address"
        [Just "203.0.113.1:7854", Nothing, Nothing] found

testBucketPrefersDialable :: IO Bool
testBucketPrefersDialable = do
    self <- selfNode
    rt <- newRoutingTable self 2
    -- Find three nodes in one bucket by trying keys.
    cands <- mapM (\i -> mkNode i "") [1 .. 200]
    let byBucket = [ (c, bucketIndex self (dhtNodeId c)) | c <- cands ]
        firstBucket = maybe 0 snd (safeHead byBucket)
        same = [ c | (c, b) <- byBucket, b == firstBucket ]
    case same of
        (x : y : z : w : _) -> do
            _ <- insertNode rt x
            _ <- insertNode rt y
            r1 <- insertNode rt z { dhtAddress = "192.0.2.10:7854" }
            r2 <- insertNode rt w
            entries <- kbEntries . (!! firstBucket) <$> readIORef (rtBuckets rt)
            assertEq "a dialable node replaces an addressless entry; an addressless one waits"
                (Inserted, BucketFull, 1) (r1, r2, length (filter (not . null . dhtAddress) entries))
        _ -> do
            putStrLn "  FAIL: no four nodes share a bucket"
            pure False

safeHead :: [a] -> Maybe a
safeHead (x : _) = Just x
safeHead [] = Nothing

testDispatch :: IO Bool
testDispatch = do
    st <- newDHTState defaultDHTConfig (BS.replicate 32 0x31) Nothing
    good <- mapM (\i -> mkNode i ("10.3." ++ show i ++ ".1:7854")) [1 .. 5]
    blank <- mapM (\i -> mkNode i "") [101 .. 103]
    mapM_ (insertNode (dhRoutingTable st)) (good ++ blank)
    asker <- mkNode 150 ""
    r <- handleMessageWith st (SampleNodes (dhtNodeId asker)) (Just (dhtPublicKey asker)) 1000
    a <- case r of
        Just (SampleNodesReply sender nodes) ->
            assertEq "SampleNodes answered by us with the five dialable nodes" (dhSelfId st, 5)
                (sender, length nodes)
        other -> do
            putStrLn ("  FAIL: SampleNodes answered with " ++ show other)
            pure False
    f <- handleMessageWith st (FindNode (dhtNodeId asker) (dhSelfId st))
        (Just (dhtPublicKey asker)) 1000
    b <- case f of
        Just (FindNodeReply _ nodes) ->
            assertEq "FindNode replies carry no addressless node" True (all (not . null . dhtAddress) nodes)
        other -> do
            putStrLn ("  FAIL: FindNode answered with " ++ show other)
            pure False
    pure (a && b)

-- | Three nodes on loopback: B knows D from its bootstrap list; A knows
-- only B.  After A's first maintenance round D is in A's table, entered
-- by answering A (lookup and node exchange record only answering nodes).
testLiveThreeNodes :: IO Bool
testLiveThreeNodes = do
    let dtc = defaultDHTTransportConfig { dtcTimeoutUs = 3 * 1000000 }
        conf p boot = (defaultDHTServiceConfig p) { dscTransport = dtc, dscBootstrapNodes = boot }
    rD <- startDHTService (conf 19223 []) Nothing
    case rD of
        Left e -> failWith ("D did not start: " ++ e)
        Right d -> do
            rB <- startDHTService (conf 19222 [serviceNodeSpec d "127.0.0.1"]) Nothing
            case rB of
                Left e -> stopDHTService d >> failWith ("B did not start: " ++ e)
                Right b -> do
                    rA <- startDHTService (conf 19221 [serviceNodeSpec b "127.0.0.1"]) Nothing
                    case rA of
                        Left e -> mapM_ stopDHTService [b, d] >> failWith ("A did not start: " ++ e)
                        Right a -> do
                            found <- waitFor 100 (lookupNode (dhRoutingTable (dsvState a)) (dhSelfId (dsvState d)))
                            mapM_ stopDHTService [a, b, d]
                            assertEq "A learned D, with D's address and key"
                                (Just ("127.0.0.1:19223", niPublic (dsvIdentity d)))
                                (fmap (\n -> (dhtAddress n, dhtPublicKey n)) found)
  where
    failWith msg = putStrLn ("  FAIL: " ++ msg) >> pure False
    waitFor :: Int -> IO (Maybe DHTNode) -> IO (Maybe DHTNode)
    waitFor 0 act = act
    waitFor n act = do
        r <- act
        case r of
            Just _ -> pure r
            Nothing -> threadDelay 100000 >> waitFor (n - 1) act

------------------------------------------------------------------------
-- Security review 2026-12-18
------------------------------------------------------------------------

-- | Finding (defect 4): the loopback check read the text of an address, so
-- a DNS name, 0.0.0.0 and ::ffff:127.0.0.1 passed and LAN ranges were not
-- filtered.  Fix: 'UmbraVox.Network.DHT.Address' parses numeric
-- addresses and classifies them.  Verified: the scopes, the learnable
-- rule from public, LAN and loopback senders, and the networks.
testAddressPolicy :: IO Bool
testAddressPolicy = do
    let scopes =
            [ ("8.8.8.8:1", ScopePublic), ("10.0.0.1:1", ScopePrivate), ("172.20.1.1:1", ScopePrivate)
            , ("192.168.1.1:1", ScopePrivate), ("169.254.0.1:1", ScopePrivate)
            , ("100.64.0.1:1", ScopePrivate), ("127.0.0.1:1", ScopeLoopback)
            , ("localhost:1", ScopeLoopback), ("0.0.0.0:1", ScopeUnusable)
            , ("224.0.0.1:1", ScopeUnusable), ("255.255.255.255:1", ScopeUnusable)
            , ("[::ffff:127.0.0.1]:1", ScopeLoopback), ("[::ffff:7f00:1]:1", ScopeLoopback)
            , ("[::1]:1", ScopeLoopback), ("[::]:1", ScopeUnusable), ("[::127.0.0.1]:1", ScopeUnusable)
            , ("[fe80::1]:1", ScopePrivate), ("[fd00::1]:1", ScopePrivate), ("[ff02::1]:1", ScopeUnusable)
            , ("[2001:db8::1]:1", ScopePublic), ("010.0.0.1:1", ScopeName), ("evil.example:1", ScopeName)
            , ("8.8.8.8", ScopeUnusable), ("::1:1", ScopeUnusable), ("8.8.8.8:0", ScopeUnusable)
            ]
    a <- assertEq "address scopes" (map snd scopes) (map (addressScope . fst) scopes)
    let cands = [ "8.8.4.4:7854", "192.168.1.9:7854", "127.0.0.1:7854", "0.0.0.0:7854"
                , "[::ffff:127.0.0.1]:7854", "evil.example:7854", "localhost:7854" ]
    b <- assertEq "from a public node only public addresses"
        [True, False, False, False, False, False, False] (map (learnableFrom "198.51.100.1:7854") cands)
    c <- assertEq "from a LAN node LAN and public addresses"
        [True, True, False, False, False, False, False] (map (learnableFrom "192.168.1.2:7854") cands)
    d <- assertEq "from a loopback node any numeric IP, never a name or 0.0.0.0"
        [True, True, True, False, True, False, False] (map (learnableFrom "127.0.0.1:7854") cands)
    e <- assertEq "networks are /24 and /48; loopback has none"
        [True, False, True, False, True, True]
        [ addressPrefix "1.2.3.4:1" == addressPrefix "1.2.3.200:9"
        , addressPrefix "1.2.3.4:1" == addressPrefix "1.2.4.4:1"
        , addressPrefix "[2001:db8:1::1]:1" == addressPrefix "[2001:db8:1:ffff::2]:1"
        , addressPrefix "[2001:db8:1::1]:1" == addressPrefix "[2001:db8:2::1]:1"
        , addressPrefix "127.0.0.1:1" == Nothing
        , addressPrefix "[::ffff:1.2.3.4]:5" == addressPrefix "1.2.3.9:1"
        ]
    pure (and [a, b, c, d, e])

-- | Finding (defect 1): the sample limit counted per node ID, which is
-- free: 1,024 fresh keys a minute filled the limiter and refused honest
-- requesters, and fresh keys crawled the table.  Fix: it counts per
-- network.  Verified: 20 fresh IDs from one network get one sample; a
-- requester from another network is still answered; two loopback
-- requesters (no network) are counted per ID.
testLimiterByNetwork :: IO Bool
testLimiterByNetwork = do
    st <- newDHTState defaultDHTConfig (BS.replicate 32 0x31) Nothing
    good <- mapM (\i -> mkNode i ("10.4." ++ show i ++ ".1:7854")) [1 .. 5]
    mapM_ (insertNode (dhRoutingTable st)) good
    askers <- mapM (\i -> mkNode i "") [150 .. 169]
    honest <- mkNode 170 ""
    locals <- mapM (\i -> mkNode i "") [171, 172]
    let ask net n = do
            r <- handleMessageFrom st (SampleNodes (dhtNodeId n)) (Just (dhtPublicKey n)) net 1000
            pure $ case r of
                Just (SampleNodesReply _ ns) -> length ns
                _ -> -1
    fromOne <- mapM (ask (Just "4/attacker")) askers
    other <- ask (Just "4/honest") honest
    loop <- mapM (ask Nothing) locals
    assertEq "one sample per network a minute; another network and loopback IDs still answered"
        (5 : replicate 19 0, 5, [5, 5]) (fromOne, other, loop)

-- | Finding (defect 4): lookups followed FindNode replies to any address.
-- Fix: a reply's nodes are kept only if learnable from the node that sent
-- them.  Verified: a public peer naming loopback, LAN, a DNS name,
-- 0.0.0.0, a mapped loopback and one public node gets only the public node
-- dialled.
testLookupFollowsOnlyLearnable :: IO Bool
testLookupFollowsOnlyLearnable = do
    self <- selfNode
    rt <- newRoutingTable self 20
    peer <- mkNode 1 "198.51.100.1:7854"
    _ <- insertNode rt peer
    named <- mapM (uncurry mkNode)
        [ (70, "127.0.0.1:7854"), (71, "10.0.0.5:7854"), (72, "evil.example:7854")
        , (73, "0.0.0.0:7854"), (74, "[::ffff:127.0.0.1]:7854"), (75, "203.0.113.7:7854") ]
    dialled <- newIORef []
    let send n msg = do
            modifyIORef' dialled (dhtAddress n :)
            pure $ case msg of
                FindNode _ _ | dhtNodeId n == dhtNodeId peer -> Just (FindNodeReply (dhtNodeId peer) named)
                FindNode _ _ -> Just (FindNodeReply (dhtNodeId n) [])
                _ -> Nothing
    _ <- iterativeFindNode rt defaultDHTConfig send self
    addrs <- readIORef dialled
    assertEq "only the public peer and the public node it named are dialled"
        ["198.51.100.1:7854", "203.0.113.7:7854"] (sort (nub addrs))

-- | Finding (defect 3): every candidate of a sample was pinged and failed
-- ones were tried again every round.  Fix: 'pingsPerRound' per round and
-- a memory of failed addresses.  Verified: 16 dead addresses cost 8 pings
-- in the first round, 8 in the second, none in a third that names them
-- under fresh node IDs.
testExchangeBudgetAndMemory :: IO Bool
testExchangeBudgetAndMemory = do
    self <- selfNode
    rt <- newRoutingTable self 20
    peer <- mkNode 1 "198.51.100.1:7854"
    _ <- insertNode rt peer
    dead <- mapM (\i -> mkNode i ("203.0." ++ show i ++ ".1:7854")) [20 .. 35]
    fresh <- mapM (\(i, d) -> (\n -> n { dhtAddress = dhtAddress d }) <$> mkNode i "") (zip [120 ..] dead)
    pings <- newIORef (0 :: Int)
    let sendWith sample n msg = case msg of
            SampleNodes _ | dhtNodeId n == dhtNodeId peer ->
                pure (Just (SampleNodesReply (dhtNodeId peer) sample))
            Ping _ -> modifyIORef' pings (+ 1) >> pure Nothing
            _ -> pure Nothing
    failed <- newFailedCandidates
    _ <- exchangeNodes rt failed (sendWith dead)
    first <- readIORef pings
    _ <- exchangeNodes rt failed (sendWith dead)
    second <- readIORef pings
    _ <- exchangeNodes rt failed (sendWith fresh)
    third <- readIORef pings
    assertEq "8 pings a round; failed addresses skipped later, under fresh IDs too"
        (pingsPerRound, 2 * pingsPerRound, 2 * pingsPerRound) (first, second, third)

-- | Finding (defect 3): the pool lock was held while connecting and the
-- outbound handshake had no timeout, so one address that accepts and never
-- answers blocked every other RPC.  Fix: no lock while connecting, the
-- handshake bounded by the round-trip timeout, no retry on a fresh
-- session.  Verified: a live node answers while a black hole is dialled;
-- the black hole fails after one timeout and is dialled once.
testBlackHoleDelaysOnlyItself :: IO Bool
testBlackHoleDelaysOnlyItself = do
    identB <- genNodeIdentity
    stB <- newDHTState defaultDHTConfig (niPublic identB) Nothing
    identH <- genNodeIdentity
    holeDials <- newIORef (0 :: Int)
    held <- newIORef []
    let connect addr
            | addr == "hole" = do
                modifyIORef' holeDials (+ 1)
                (a, b) <- newLoopbackPair "hole"
                modifyIORef' held (AnyTransport b :)  -- the far end stays open and silent
                pure (AnyTransport a)
            | otherwise = do
                (a, b) <- newLoopbackPair "good"
                _ <- forkIO (serveDHTConnection stB identB defaultDHTServeLimits Nothing (AnyTransport b))
                pure (AnyTransport a)
    identA <- genNodeIdentity
    dt <- newDHTTransport identA connect defaultDHTTransportConfig { dtcTimeoutUs = 2 * 1000000 }
    let hole = DHTNode (niNodeId identH) (niPublic identH) "hole" 0 Nothing
        good = DHTNode (dhSelfId stB) (niPublic identB) "good" 0 Nothing
    holeDone <- newEmptyMVar
    _ <- forkIO (dhtSendRPC dt hole (Ping (niNodeId identA)) >>= putMVar holeDone)
    threadDelay 100000
    r <- timeout 1000000 (dhtSendRPC dt good (Ping (niNodeId identA)))
    holeR <- timeout 4000000 (takeMVar holeDone)
    dials <- readIORef holeDials
    closeDHTTransport dt
    readIORef held >>= mapM_ anyClose
    a <- assertEq "a live node answers while a black hole is dialled" (Just (Just (Pong (dhSelfId stB)))) r
    b <- assertEq "the black hole fails after one timeout, dialled once" (Just Nothing, 1) (holeR, dials)
    pure (a && b)

-- | Finding (defect 2): inbound DHT connections had no handshake or idle
-- timeout, so silent connections held their slots for ever.  Fix:
-- 'slHandshakeTimeoutUs' and 'slIdleTimeoutUs'.  Verified: the server
-- ends a connection that never starts a handshake, and one that goes quiet
-- after a request.
testInboundTimeouts :: IO Bool
testInboundTimeouts = do
    ident <- genNodeIdentity
    st <- newDHTState defaultDHTConfig (niPublic ident) Nothing
    let limits = defaultDHTServeLimits { slHandshakeTimeoutUs = 300000, slIdleTimeoutUs = 300000 }
    (silentEnd, b) <- newLoopbackPair "silent"
    silentDone <- newEmptyMVar
    _ <- forkIO (serveDHTConnection st ident limits Nothing (AnyTransport b) `finally` putMVar silentDone ())
    s <- timeout 2000000 (takeMVar silentDone)
    idleDone <- newEmptyMVar
    let connect _ = do
            (c, d) <- newLoopbackPair "idle"
            _ <- forkIO (serveDHTConnection st ident limits Nothing (AnyTransport d)
                    `finally` putMVar idleDone ())
            pure (AnyTransport c)
    identA <- genNodeIdentity
    dt <- newDHTTransport identA connect defaultDHTTransportConfig
    p <- dhtSendRPC dt (DHTNode (dhSelfId st) (niPublic ident) "server" 0 Nothing) (Ping (niNodeId identA))
    i <- timeout 2000000 (takeMVar idleDone)
    closeDHTTransport dt
    anyClose (AnyTransport silentEnd)
    assertEq "a silent connection and an idle session are closed by the server"
        (Just (), Just (Pong (dhSelfId st)), Just ()) (s, p, i)

-- | Finding (defect 2): there was no per-network cap on inbound
-- connections (a comment said there was).  Fix: 'dscMaxInboundPerNet'.
-- Verified: 8 from one network, the 9th refused, another network and
-- loopback admitted up to the total, a slot freed is usable again.
testInboundCaps :: IO Bool
testInboundCaps = do
    let cfg = (defaultDHTServiceConfig 1) { dscMaxInbound = 12, dscMaxInboundPerNet = 8 }
    inbound <- Inbound <$> newTVarIO 0 <*> newTVarIO Map.empty
    fromA <- mapM (const (atomically (admitInbound cfg inbound (Just "4/a")))) [1 .. 9 :: Int]
    fromB <- atomically (admitInbound cfg inbound (Just "4/b"))
    loops <- mapM (const (atomically (admitInbound cfg inbound Nothing))) [1 .. 4 :: Int]
    atomically (releaseInbound inbound (Just "4/a"))
    again <- atomically (admitInbound cfg inbound (Just "4/a"))
    assertEq "8 per network; loopback counts only towards the total of 12"
        (replicate 8 True ++ [False], True, [True, True, True, False], True) (fromA, fromB, loops, again)

-- | Finding (defect 2): the first connection over the inbound cap ended
-- the accept loop, so the listener never accepted again.  Fix: the
-- connection is closed and the loop goes on.  Verified: with a cap of 1, a
-- silent connection and a refused one, the node still answers a Noise IK
-- ping once the silent one timed out.
testAcceptLoopSurvivesCap :: IO Bool
testAcceptLoopSurvivesCap = do
    let port = 19224
        cfg = (defaultDHTServiceConfig port)
            { dscMaxInbound = 1
            , dscServeLimits = defaultDHTServeLimits { slHandshakeTimeoutUs = 300000 } }
    r <- startDHTService cfg Nothing
    case r of
        Left e -> putStrLn ("  FAIL: node did not start: " ++ e) >> pure False
        Right svc -> do
            first <- try (connectWithTimeoutUs 1000000 "127.0.0.1" port)
            threadDelay 100000
            second <- try (connectWithTimeoutUs 1000000 "127.0.0.1" port)
            -- The silent one is timed out at 300 ms; closing our ends lets
            -- the server's graceful close finish and free the slot.
            threadDelay 500000
            mapM_ (either (\(_ :: SomeException) -> pure ()) (anyClose . AnyTransport)) [first, second]
            threadDelay 300000
            mNode <- parseBootstrapNode (serviceNodeSpec svc "127.0.0.1")
            ident <- genNodeIdentity
            dt <- newDHTTransport ident (tcpConnector 1000000) defaultDHTTransportConfig
            pong <- maybe (pure Nothing) (\n -> dhtSendRPC dt n (Ping (niNodeId ident))) mNode
            closeDHTTransport dt
            stopDHTService svc
            assertEq "the node still answers after refusing a connection over its cap"
                (Just (Pong (dhSelfId (dsvState svc)))) pong

-- | Finding (defect 5): the buckets had no cap per network, so one
-- machine on many ports filled them.  Fix: 'maxPerNetworkInBucket' and
-- 'maxPerNetworkInTable'.  Verified: 40 nodes of one IPv4 /24 and 30 of
-- one IPv6 /48 take at most 10 places each and 2 per bucket; 30 nodes on
-- distinct networks and 30 loopback nodes are never refused for their
-- network.
testNetworkCap :: IO Bool
testNetworkCap = do
    self <- selfNode
    rt <- newRoutingTable self 20
    same <- mapM (\i -> mkNode i ("198.51.100." ++ show i ++ ":7854")) [1 .. 40]
    rs <- mapM (insertNode rt) same
    buckets <- readIORef (rtBuckets rt)
    let perBucket = [ length (kbEntries b ++ kbReplacement b) | b <- buckets ]
        taken xs = length (filter (/= NetworkFull) xs)
    v6 <- mapM (\i -> mkNode i ("[2001:db8:7:" ++ show i ++ "::1]:7854")) [41 .. 70]
    rs6 <- mapM (insertNode rt) v6
    spread <- mapM (\i -> mkNode i ("203.0." ++ show i ++ ".1:7854")) [71 .. 100]
    rsS <- mapM (insertNode rt) spread
    loops <- mapM (\i -> mkNode i ("127.0.0.1:" ++ show (9000 + i))) [101 .. 130]
    rsL <- mapM (insertNode rt) loops
    assertEq "one network holds at most 10 places and 2 per bucket; distinct networks and loopback are not capped"
        (True, True, True, False, False)
        ( taken rs >= 1 && taken rs <= maxPerNetworkInTable
        , all (<= maxPerNetworkInBucket) perBucket
        , taken rs6 >= 1 && taken rs6 <= maxPerNetworkInTable
        , NetworkFull `elem` rsS
        , NetworkFull `elem` rsL )
