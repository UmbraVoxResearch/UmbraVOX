-- SPDX-License-Identifier: Apache-2.0
-- | Node exchange (doc/recovery/NODE-EXCHANGE.md section 3): the
-- 'SampleNodes' encoding with malformed, oversize and truncated input; the
-- responder's random, bounded, rate-limited sample; a received node enters
-- the table only after answering a ping as itself; answering nodes are
-- recorded; a full bucket prefers dialable nodes; and a live run of three
-- DHT nodes over Noise IK on loopback.
module Test.Network.NodeExchange (runTests) where

import Control.Concurrent (threadDelay)
import Data.IORef
import Data.List (nub)
import qualified Data.ByteString as BS

import Test.Util (assertEq)
import UmbraVox.Network.DHT (DHTState(..), handleMessageWith, newDHTState)
import UmbraVox.Network.DHT.NodeExchange
import UmbraVox.Network.DHT.RPC (decodeDHTMessage, encodeDHTMessage)
import UmbraVox.Network.DHT.RoutingTable
    (InsertResult(..), RoutingTable(..), bucketIndex, insertNode, lookupNode, newRoutingTable)
import UmbraVox.Network.DHT.Service
import UmbraVox.Network.DHT.Transport
    (DHTTransportConfig(..), defaultDHTTransportConfig, niPublic)
import UmbraVox.Network.DHT.Types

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
    good <- mapM (\i -> mkNode i ("10.1.0." ++ show i ++ ":7854")) [1 .. 30]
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
    s1 <- sampleReply lim rt requester 1000
    lim2 <- newSampleLimiter
    s2 <- sampleReply lim2 rt requester 1000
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
    first <- sampleReply lim rt r 5000
    again <- sampleReply lim rt r (5000 + sampleIntervalSeconds - 1)
    later <- sampleReply lim rt r (5000 + sampleIntervalSeconds)
    a <- assertEq "first answered, repeat within the interval empty, later answered"
        (True, True, True) (not (null first), null again, not (null later))
    -- 1024 requesters fill the limiter; the next one is refused until they age out.
    lim2 <- newSampleLimiter
    ids <- mapM (\i -> deriveNodeId (BS.pack [fromIntegral (i `div` 256), fromIntegral i])) [0 .. 1023 :: Int]
    oks <- mapM (\i -> admitSample lim2 i 100) ids
    extra <- deriveNodeId (BS.replicate 32 0x43)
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
    added <- exchangeNodes rt send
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
    added2 <- exchangeNodes rt2 liar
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
    good <- mapM (\i -> mkNode i ("10.3.0." ++ show i ++ ":7854")) [1 .. 5]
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
