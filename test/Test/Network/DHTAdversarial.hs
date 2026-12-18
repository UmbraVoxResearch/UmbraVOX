-- SPDX-License-Identifier: Apache-2.0
-- | Adversarial DHT tests for AT-13 (MVP-09): forged sender identities
-- under flood, bounded routing and storage state, multi-hop discovery
-- over a minimal topology, and the eclipse condition a lying
-- neighbour creates when it is the only bootstrap path.
module Test.Network.DHTAdversarial (runTests) where

import Control.Monad (foldM, forM, replicateM)
import qualified Data.ByteString as BS
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Maybe (isNothing)

import Data.Word (Word8, Word64)

import Test.Util (assertEq)
import Test.Network.DHT (mkLoopbackRPC, registerNode)
import UmbraVox.Network.DHT (DHTState(..), handleMessage, handleMessageWith, newDHTState)
import UmbraVox.Network.DHT.Lookup (SendRPC, iterativeFindNode)
import UmbraVox.Network.DHT.Presence (presenceNamespace, slotStorageKey)
import UmbraVox.Network.DHT.Record (SignedRecord(..), encodeRecord, signRecord)
import UmbraVox.Network.DHT.RoutingTable (RoutingTable(..), insertNode)
import UmbraVox.Network.DHT.Store (ValueStore(..), localLookup, localStore)
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), genNodeIdentity)
import UmbraVox.Network.DHT.Types
    ( DHTConfig(..)
    , DHTMessage(..)
    , DHTNode(..)
    , KBucket(..)
    , NodeId(..)
    , defaultDHTConfig
    , verifyNodeId
    )

now :: Word64
now = 1000

runTests :: IO Bool
runTests = do
    putStrLn "[DHTAdversarial] Running AT-13 adversarial DHT tests..."
    results <- sequence
        [ testSybilSenderBinding
        , testRoutingTableBoundedUnderFlood
        , testStoreCapBounded
        , testRingLookup
        , testEclipseByLyingNeighbour
        , testEclipseResistedByHonestPath
        ]
    let passed = length (filter id results)
    putStrLn $ "[DHTAdversarial] " ++ show passed ++ "/" ++ show (length results) ++ " passed."
    pure (and results)

newState :: IO (DHTState, DHTNodeIdentity)
newState = do
    ident <- genNodeIdentity
    st <- newDHTState defaultDHTConfig { dhtBootstrapNodes = [] } (niPublic ident) Nothing
    pure (st, ident)

-- | Count every node record the routing table retains (active and
-- replacement caches).
tableSize :: DHTState -> IO Int
tableSize st = do
    buckets <- readIORef (rtBuckets (dhRoutingTable st))
    pure (sum [length (kbEntries b) + length (kbReplacement b) | b <- buckets])

-- | 48 distinct identities send Pings; half claim a NodeId that is not
-- the hash of their handshake key.  Every forged claim is dropped
-- without a response and the table only ever holds bound records.
testSybilSenderBinding :: IO Bool
testSybilSenderBinding = do
    (st, _) <- newState
    idents <- replicateM 48 genNodeIdentity
    results <- forM (zip [0 :: Int ..] idents) $ \(i, ident) ->
        handleMessageWith st (Ping (claim i ident)) (Just (niPublic ident)) now
    a <- assertEq "forged sender claims dropped" 24 (length (filter isNothing results))
    b <- assertEq "bound senders answered" 24 (length [() | Just _ <- results])
    buckets <- readIORef (rtBuckets (dhRoutingTable st))
    let kept = concatMap kbEntries buckets ++ concatMap kbReplacement buckets
    c <- assertEq "every retained record carries a key" True (all (not . BS.null . dhtPublicKey) kept)
    bound <- foldM (\acc n -> (&& acc) <$> verifyNodeId (dhtNodeId n) (dhtPublicKey n)) True kept
    d <- assertEq "every retained record is NodeId-bound to its key" True bound
    e <- assertEq "forged claims retained nothing" True
            (all (\n -> dhtNodeId n `elem` map niNodeId idents) kept)
    pure (a && b && c && d && e)
  where
    claim i ident
        | even i    = niNodeId ident
        | otherwise = NodeId (BS.pack (replicate 31 0xDE ++ [fromIntegral i]))

-- | 5,000 distinct unauthenticated senders: the table never exceeds
-- its structural bound (256 buckets × (k entries + k replacements)).
testRoutingTableBoundedUnderFlood :: IO Bool
testRoutingTableBoundedUnderFlood = do
    (st, _) <- newState
    let k = rtK (dhRoutingTable st)
    _ <- foldM (\n i -> do
            _ <- handleMessage st (Ping (NodeId (BS.pack (replicate 30 0xAB
                    ++ [fromIntegral (i `mod` 256), fromIntegral (i `div` 256)] :: [Word8])))) now
            pure (n + 1)) (0 :: Int) [(1 :: Int) .. 5000]
    size <- tableSize st
    a <- assertEq "flooded table within structural bound" True (size <= 256 * 2 * k)
    buckets <- readIORef (rtBuckets (dhRoutingTable st))
    b <- assertEq "every active bucket within k" True (all ((<= k) . length . kbEntries) buckets)
    c <- assertEq "every replacement cache within k" True (all ((<= k) . length . kbReplacement) buckets)
    d <- assertEq "flood populated the table" True (size > 0)
    pure (a && b && c && d)

-- | The value store admits at most its cap; once full a fresh,
-- correctly signed record is acknowledged but not retained.
testStoreCapBounded :: IO Bool
testStoreCapBounded = do
    (st, _) <- newState
    let vs = dhStore st
        cap = vsMaxEntries vs
    admitted <- foldM (\n i -> do
        ok <- localStore vs (BS.pack (replicate 30 0x01 ++ [fromIntegral (i `mod` 256), fromIntegral (i `div` 256)]))
                (BS.replicate 64 0x02) (now + 3600)
        pure (n + fromEnum ok)) (0 :: Int) [1 .. cap + 50]
    a <- assertEq "store admits exactly its cap" cap admitted
    entries <- readIORef (vsEntries vs)
    b <- assertEq "store size bounded at cap" cap (Map.size entries)
    -- Authenticated path with a valid record: dropped at the store.
    sender <- genNodeIdentity
    -- A record the DHT would otherwise store (presence v2, under its own
    -- slot key), so only the cap can be what drops it.
    eRec <- signRecord presenceNamespace (BS.pack [7 .. 38]) 900 2000 (BS.replicate 32 0x03)
    case eRec of
        Left _ -> do
            putStrLn "  FAIL: signRecord failed"
            pure False
        Right record -> do
            slotKey <- slotStorageKey (srOwner record)
            _ <- handleMessageWith st (Store (niNodeId sender) slotKey
                    (encodeRecord record)) (Just (niPublic sender)) now
            mVal <- localLookup vs slotKey now
            c <- assertEq "full store retains no new record" Nothing mVal
            pure (a && b && c)

-- | Eight nodes arranged in a ring, each knowing only its successor.
-- A lookup from node 0 for node 4 walks the ring and discovers a
-- majority of the network.
testRingLookup :: IO Bool
testRingLookup = do
    pairs <- replicateM 8 newState
    let states = map fst pairs
    nodesRef <- newIORef Map.empty
    mapM_ (registerNode nodesRef) states
    let nodeOf st = DHTNode
            { dhtNodeId    = dhSelfId st
            , dhtPublicKey = BS.empty
            , dhtAddress   = "198.51.100.7:7854"  -- lookups follow numeric addresses only
            , dhtLastSeen  = now
            , dhtRTT       = Nothing
            }
        sendRPC = mkLoopbackRPC nodesRef now
    _ <- case states of
        [] -> pure ()
        (s0:_) -> foldM (\() (a, b) -> insertNode (dhRoutingTable a) (nodeOf b) >> pure ()) ()
            (zip states (drop 1 states ++ [s0]))
    let st0 = case states of
            (s:_) -> s
            [] -> error "ring lookup: no states"
        st4 = case drop 4 states of
            (s:_) -> s
            [] -> error "ring lookup: fewer than 5 states"
    discovered <- iterativeFindNode (dhRoutingTable st0) (dhConfig st0) sendRPC (dhSelfId st4)
    a <- assertEq "ring lookup reaches the target" True (dhSelfId st4 `elem` map dhtNodeId discovered)
    b <- assertEq "ring lookup discovers a majority of the network" True (length discovered >= 6)
    pure (a && b)

-- | A neighbour that answers FIND_NODE with only itself eclipses a
-- node for which it is the sole bootstrap path.  This is the condition
-- the PeerManager source-diversity floor and multiple bootstrap
-- entries exist to prevent; it is asserted here so the limitation is
-- explicit rather than discovered in deployment.
testEclipseByLyingNeighbour :: IO Bool
testEclipseByLyingNeighbour = do
    pairs <- replicateM 4 newState
    let states = map fst pairs
        st0 = states !! 0
        st1 = states !! 1
        st2 = states !! 2
        st3 = states !! 3
    nodesRef <- newIORef Map.empty
    mapM_ (registerNode nodesRef) states
    let nodeOf st = DHTNode
            { dhtNodeId    = dhSelfId st
            , dhtPublicKey = BS.empty
            , dhtAddress   = "198.51.100.7:7854"  -- lookups follow numeric addresses only
            , dhtLastSeen  = now
            , dhtRTT       = Nothing
            }
    -- Honest ring 1 -> 2 -> 3; node 0 knows only the liar (node 1).
    _ <- insertNode (dhRoutingTable st1) (nodeOf st2)
    _ <- insertNode (dhRoutingTable st2) (nodeOf st3)
    _ <- insertNode (dhRoutingTable st0) (nodeOf st1)
    let honest :: SendRPC
        honest = mkLoopbackRPC nodesRef now
        liar :: SendRPC
        liar node msg = do
            mResp <- honest node msg
            pure $ case mResp of
                Just (FindNodeReply s _) -> Just (FindNodeReply s [node])
                other                    -> other
    discovered <- iterativeFindNode (dhRoutingTable st0) (dhConfig st0) liar (dhSelfId st3)
    a <- assertEq "lying sole neighbour eclipses the target" True
            (dhSelfId st3 `notElem` map dhtNodeId discovered)
    -- With the honest path restored the same lookup succeeds.
    discoveredH <- iterativeFindNode (dhRoutingTable st0) (dhConfig st0) honest (dhSelfId st3)
    b <- assertEq "honest neighbour path reaches the target" True
            (dhSelfId st3 `elem` map dhtNodeId discoveredH)
    pure (a && b)

-- | The counterpart of 'testEclipseByLyingNeighbour': eight nodes, node 0
-- knows a lying neighbour (node 1, which answers FIND_NODE with only
-- itself) and one honest neighbour (node 2) on the honest chain
-- 2 -> 3 -> ... -> 7.  The lookup for node 7 still reaches it: one liar
-- among the known paths does not eclipse a node, which is what multiple
-- bootstrap entries rely on (AT-13).
testEclipseResistedByHonestPath :: IO Bool
testEclipseResistedByHonestPath = do
    pairs <- replicateM 8 newState
    let states = map fst pairs
        nodeOf st = DHTNode
            { dhtNodeId    = dhSelfId st
            , dhtPublicKey = BS.empty
            , dhtAddress   = "198.51.100.7:7854"  -- lookups follow numeric addresses only
            , dhtLastSeen  = now
            , dhtRTT       = Nothing
            }
    nodesRef <- newIORef Map.empty
    mapM_ (registerNode nodesRef) states
    case states of
        (st0 : st1 : st2 : rest) -> do
            let chain = st2 : rest
                target = foldl (\_ x -> x) st2 rest
            mapM_ (\(a, b) -> insertNode (dhRoutingTable a) (nodeOf b))
                  (zip chain (drop 1 chain))
            _ <- insertNode (dhRoutingTable st0) (nodeOf st1)
            _ <- insertNode (dhRoutingTable st0) (nodeOf st2)
            let honest :: SendRPC
                honest = mkLoopbackRPC nodesRef now
                mixed :: SendRPC
                mixed node msg = do
                    mResp <- honest node msg
                    pure $ case mResp of
                        Just (FindNodeReply s _) | dhtNodeId node == dhSelfId st1 ->
                            Just (FindNodeReply s [node])
                        other -> other
            discovered <- iterativeFindNode (dhRoutingTable st0) (dhConfig st0) mixed (dhSelfId target)
            assertEq "one lying neighbour among two does not eclipse the target" True
                (dhSelfId target `elem` map dhtNodeId discovered)
        _ -> do
            putStrLn "  FAIL: eclipse resistance: fewer than 3 states"
            pure False
