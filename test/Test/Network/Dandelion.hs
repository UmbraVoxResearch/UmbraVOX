-- SPDX-License-Identifier: Apache-2.0
-- | Dandelion++ test suite (M21.3.3; MVP suite since 2026-12-19).
--
-- The legacy router's stem/fluff mode transitions, epoch management and
-- edge cases; then the Dandelion++ publication of presence records
-- (doc/recovery/NODE-EXCHANGE.md section 4; "UmbraVox.Network.DHT.Stem"
-- and "UmbraVox.Network.DHT"): the 'StemStore' codec, the stem graph and
-- its per-neighbour mapping, what a relay refuses and its one budget at
-- every hop, the hop limit, the forward step (the fail-safe starts at the
-- acknowledgement; the jitter is waited before the send, measured by the
-- monotonic clock), a relay whose successor is gone, the publisher's
-- paths and what a direct publication reports when its own replay window
-- refuses the record, the fail-safe that stores a dropped record (the
-- fail-safes of one owner oldest first), a publication round through one
-- successor (every record admitted at the next hop) and spread over two,
-- an in-process stem whose storer gets the 'Store' from the fluffing
-- node, not from the publisher (whose fail-safe lookup the storers do
-- see, A69), and a path that comes back to the publisher, which refuses
-- its own record.
module Test.Network.Dandelion (runTests) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Monad (forM, void, when)
import Data.IORef
import Data.List (nub, sort, sortOn)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Word (Word8, Word64)
import GHC.Clock (getMonotonicTime)

import Test.Util (assertEq, strToBS)
import UmbraVox.Network.Dandelion
    ( DandelionState(..)
    , RouteMode(..)
    , RouteDecision(..)
    , newDandelionState
    , routeMessage
    , rotateStemPeer
    , checkEpoch
    )
import UmbraVox.Network.DHT
    ( DHTState(..), StemOutcome(..), defaultPresenceTTL, fluffKeeping, forwardStep
    , handleMessageWith, newDHTState, publishPresence, relayStem, runDueFailSafes )
import UmbraVox.Network.DHT.Presence (presenceNamespace, sealPresence)
import UmbraVox.Network.DHT.Record
    ( RecordError(..), SignedRecord(..), checkAndRecord, decodeRecord, encodeRecord
    , signRecord )
import UmbraVox.Network.DHT.RPC (decodeDHTMessage, encodeDHTMessage)
import UmbraVox.Network.DHT.RoutingTable (insertNode)
import UmbraVox.Network.DHT.Stem
import UmbraVox.Network.DHT.Store (localLookup)
import UmbraVox.Network.DHT.Types

runTests :: IO Bool
runTests = do
    putStrLn "[Dandelion] Running Dandelion++ routing tests..."
    results <- sequence
        [ testNewStateIsStem
        , testStemNoPeerDrops
        , testRotateThenStemForward
        , testEmptyMessageDropped
        , testEventualFluffTransition
        , testCheckEpochFreshNoRotation
        ]
    putStrLn "[Dandelion] Running Dandelion++ publication tests..."
    results2 <- sequence
        [ testStemCodec
        , testStemGraph
        , testRelayRefusals
        , testRelayHopLimit
        , testForwardStep
        , testForwardStepWaitsJitter
        , testRelaySlowSuccessor
        , testPublisherPaths
        , testDirectPublicationRefusals
        , testFailSafe
        , testFailSafeOrder
        , testPublisherRound
        , testFluffNodeStoresNotPublisher
        , testOwnRecordReturning
        ]
    let passed = length (filter id (results ++ results2))
        total  = length results + length results2
    putStrLn $ "[Dandelion] " ++ show passed ++ "/" ++ show total ++ " passed."
    pure (and (results ++ results2))

-- | Test 1: New state starts in Stem mode.
testNewStateIsStem :: IO Bool
testNewStateIsStem = do
    ds <- newDandelionState
    mode <- readIORef (dsMode ds)
    r1 <- assertEq "new state is Stem" Stem mode
    peer <- readIORef (dsStemPeer ds)
    r2 <- assertEq "new state has no stem peer" Nothing peer
    pure (r1 && r2)

-- | Test 2: routeMessage in Stem with no peer falls back to FluffBroadcast
-- (M23.2.7 — no silent message drops).
testStemNoPeerDrops :: IO Bool
testStemNoPeerDrops = do
    ds <- newDandelionState
    -- Force stem mode, ensure no fluff transition by setting probability to 0
    writeIORef (dsMode ds) Stem
    writeIORef (dsStemPeer ds) Nothing
    -- We need dsFluffProb = 0 so coinFlip always returns False (stay in stem).
    -- DandelionState uses immutable dsFluffProb, so we create a state with 0 prob.
    ds0 <- newDandelionStateWith 0.0
    let msg = BS.pack [1, 2, 3]
    result <- routeMessage ds0 msg
    assertEq "stem with no peer -> FluffBroadcast" (FluffBroadcast msg) result

-- | Test 3: After rotateStemPeer, routeMessage in Stem returns StemForward.
testRotateThenStemForward :: IO Bool
testRotateThenStemForward = do
    ds <- newDandelionStateWith 0.0  -- fluff prob 0 = always stay in stem
    -- M23.2.5: effectiveFluffProb forces fluff (p=1.0) when peer count < 5
    -- (too few hops to decorrelate origin). Supply >= 5 peers so the
    -- configured fluff prob (0.0) applies and stem forwarding can occur.
    let peers = ["peer-A", "peer-B", "peer-C", "peer-D", "peer-E"]
    rotateStemPeer ds peers
    let msg = BS.pack [10, 20, 30]
    result <- routeMessage ds msg
    case result of
        StemForward peer payload -> do
            r1 <- assertEq "StemForward payload matches" msg payload
            -- Peer should be one of the provided peers
            let valid = peer `elem` peers
            r2 <- assertEq "StemForward peer is valid" True valid
            pure (r1 && r2)
        other -> do
            putStrLn $ "  FAIL: expected StemForward, got " ++ show other
            pure False

-- | Test 4: Empty message returns DropMessage regardless of mode.
testEmptyMessageDropped :: IO Bool
testEmptyMessageDropped = do
    ds <- newDandelionState
    rotateStemPeer ds ["peer-X"]
    result <- routeMessage ds BS.empty
    assertEq "empty message -> DropMessage" DropMessage result

-- | Test 5: The stem/fluff decision is probabilistic — over many trials it
-- produces some Fluff transitions but not all (i.e. it is neither stuck in
-- stem nor stuck in fluff).
--
-- Uses fluffProb = 0.5 (not the production default 0.1) and a modest trial
-- count deliberately, for two reasons:
--   * M27.6.3: every StemForward incurs a real 50-500 ms 'threadDelay'
--     (timing jitter). With p=0.1 ~90% of trials take the stem path, so 1000
--     trials would sleep for minutes. At p=0.5 only ~half the trials sleep
--     and the count is small, keeping the test fast.
--   * Statistical safety: at p=0.5, P(zero fluffs) = P(all fluffs) = 0.5^64,
--     which is ~5e-20 — far below any meaningful flake threshold, so the
--     "some but not all" assertions are effectively deterministic.
-- M23.2.5: >= 5 peers so effectiveFluffProb uses the configured 0.5 rather
-- than the forced 1.0 applied when peer count < 5.
testEventualFluffTransition :: IO Bool
testEventualFluffTransition = do
    let trials = 64 :: Int
    fluffCount <- go trials (0 :: Int)
    let atLeastSome = fluffCount > 0
    r1 <- assertEq "at least some Fluff transitions over trials" True atLeastSome
    let notAll = fluffCount < trials
    r2 <- assertEq "not all trials are Fluff" True notAll
    putStrLn $ "    (fluff count: " ++ show fluffCount ++ "/" ++ show trials ++ ")"
    pure (r1 && r2)
  where
    go :: Int -> Int -> IO Int
    go 0 !acc = pure acc
    go !n !acc = do
        ds <- newDandelionStateWith 0.5  -- fresh state each trial, p=0.5
        rotateStemPeer ds ["relay-A", "relay-B", "relay-C", "relay-D", "relay-E"]
        result <- routeMessage ds (BS.pack [42])
        case result of
            FluffBroadcast _ -> go (n - 1) (acc + 1)
            _                -> go (n - 1) acc

-- | Test 6: checkEpoch with fresh state (epoch start = 0) triggers rotation.
-- Then immediately calling again with the same time does NOT trigger.
testCheckEpochFreshNoRotation :: IO Bool
testCheckEpochFreshNoRotation = do
    ds <- newDandelionState
    -- Fresh state has epochStart = 0, so checkEpoch should trigger
    rotated1 <- checkEpoch ds 1000
    r1 <- assertEq "checkEpoch on fresh state triggers rotation" True rotated1
    -- Now epochStart = 1000, epochLen = 600, so at t=1000 it should NOT rotate
    rotated2 <- checkEpoch ds 1000
    r2 <- assertEq "checkEpoch immediately after does not rotate" False rotated2
    -- At t=1599 still within epoch
    rotated3 <- checkEpoch ds 1599
    r3 <- assertEq "checkEpoch within epoch does not rotate" False rotated3
    -- At t=1600 (1000+600) it should rotate
    rotated4 <- checkEpoch ds 1600
    r4 <- assertEq "checkEpoch at epoch boundary triggers rotation" True rotated4
    pure (r1 && r2 && r3 && r4)

------------------------------------------------------------------------
-- Helper: create DandelionState with custom fluff probability
------------------------------------------------------------------------

-- | Create a DandelionState with a specific fluff probability.
-- This works around the immutable dsFluffProb field.
newDandelionStateWith :: Double -> IO DandelionState
newDandelionStateWith prob = do
    modeRef     <- newIORef Stem
    peerRef     <- newIORef Nothing
    prevPeerRef <- newIORef Nothing
    epochRef    <- newIORef 0
    peerCntRef  <- newIORef 0
    return DandelionState
        { dsMode         = modeRef
        , dsStemPeer     = peerRef
        , dsPrevStemPeer = prevPeerRef
        , dsEpochStart   = epochRef
        , dsEpochLen     = 600
        , dsFluffProb    = prob
        , dsPeerCount    = peerCntRef
        }

------------------------------------------------------------------------
-- Dandelion++ publication of presence records (NODE-EXCHANGE.md section 4)
------------------------------------------------------------------------

-- | The owner of every test record and its slot.
ownerSecret :: BS.ByteString
ownerSecret = BS.pack [7 .. 38]

capability :: BS.ByteString
capability = BS.replicate 32 0x5A

testNow :: Word64
testNow = 1700000000

-- | A sealed presence record under the owner's slot: (key, encoded record).
sealedRecord :: BS.ByteString -> IO (BS.ByteString, BS.ByteString)
sealedRecord tag = do
    er <- sealPresence ownerSecret capability testNow 3600 ("endpoints-" <> tag)
    case er of
        Left e -> ioError (userError ("sealPresence: " ++ show e))
        Right (key, record) -> pure (key, encodeRecord record)

-- | A dialable routing-table entry: a 32-byte key whose hash is the ID.
peerOf :: Word8 -> IO DHTNode
peerOf n = do
    let key = BS.replicate 32 n
    nid <- deriveNodeId key
    pure DHTNode
        { dhtNodeId = nid, dhtPublicKey = key, dhtAddress = "192.0.2." ++ show n ++ ":1"
        , dhtLastSeen = 0, dhtRTT = Nothing }

isStem :: DHTMessage -> Bool
isStem StemStore{} = True
isStem _           = False

isStore :: DHTMessage -> Bool
isStore Store{} = True
isStore _       = False

isFindValue :: DHTMessage -> Bool
isFindValue FindValue{} = True
isFindValue _           = False

-- | The hop count of a 'StemStore', to compare forwards whatever order
-- their jitter draws let them leave in (any other message sorts first).
stemHops :: DHTMessage -> Int
stemHops (StemStore _ _ _ hops) = hops
stemHops _                      = -1

-- | Wait until an action holds, for at most @n@ rounds of 50 ms.
within :: Int -> IO Bool -> IO Bool
within 0 act = act
within n act = do
    ok <- act
    if ok then pure True else threadDelay 50000 >> within (n - 1) act

-- | The stem jitter ('stemJitter': 50,000-500,000 us), in seconds of the
-- monotonic clock.
jitterMin, jitterMax :: Double
jitterMin = 0.05
jitterMax = 0.5

-- | Wait until 'jitterMax' and a margin have passed since @started@: a
-- forward that began then has left by now, whatever it drew.
pastJitter :: Double -> IO ()
pastJitter started = do
    now <- getMonotonicTime
    let rest = started + jitterMax + 0.05 - now
    when (rest > 0) (threadDelay (round (rest * 1000000)))

-- | 'StemStore': type byte 0x0C, NodeId + key + value + hops(1); trailing
-- bytes, a truncated message, an oversize value and a hop count past the
-- limit do not decode.
testStemCodec :: IO Bool
testStemCodec = do
    let sender = NodeId (BS.replicate 32 0x11)
        key = strToBS "slot-key"
        value = strToBS "record"
        msg = StemStore sender key value 3
        bytes = encodeDHTMessage msg
    a <- assertEq "StemStore round trips" (Just msg) (decodeDHTMessage bytes)
    b <- assertEq "type byte 0x0C" 0x0C (BS.head bytes)
    c <- assertEq "trailing bytes refused" Nothing (decodeDHTMessage (bytes <> BS.singleton 0))
    d <- assertEq "a truncated message refused" Nothing
            (decodeDHTMessage (BS.take (BS.length bytes - 1) bytes))
    e <- assertEq "a hop count past the limit refused" Nothing
            (decodeDHTMessage (BS.init bytes <> BS.singleton (fromIntegral (maxStemHops + 1))))
    f <- assertEq "a hop count at the limit decodes"
            (Just (StemStore sender key value maxStemHops))
            (decodeDHTMessage (BS.init bytes <> BS.singleton (fromIntegral maxStemHops)))
    let big = StemStore sender BS.empty (BS.replicate 4100 1) 0
    g <- assertEq "an oversize message does not decode" Nothing
            (decodeDHTMessage (encodeDHTMessage big))
    pure (a && b && c && d && e && f && g)

-- | The other successor than @notThis@.
otherOf :: [DHTNode] -> Maybe DHTNode -> Maybe DHTNode
otherOf sucs notThis = case filter (\s -> Just s /= notThis) sucs of
    (o : _) -> Just o
    []      -> Nothing

-- | The stem graph: two distinct dialable successors per epoch, each
-- neighbour's successor fixed within the epoch (its mapping drawn once,
-- also when relays of one sender arrive together), never the sender
-- itself; own records to either successor per record; a new epoch picks
-- again and clears the mapping; one dialable node gives one successor,
-- none none.
testStemGraph :: IO Bool
testStemGraph = do
    ss <- newStemState
    p1 <- peerOf 1
    p2 <- peerOf 2
    p3 <- peerOf 3
    let peers = [p1, p2, p3]
        t = 1000 :: Word64
        neighbour = NodeId (BS.replicate 32 0x77)
    r1 <- assertEq "the first call picks an epoch" True =<< rotateIfDue ss peers t
    r2 <- assertEq "within the epoch nothing is picked again" False
            =<< rotateIfDue ss peers (t + stemEpochSeconds - 1)
    r3 <- assertEq "the epoch ends: picked again" True
            =<< rotateIfDue ss peers (t + stemEpochSeconds)
    sucs <- stemSuccessors ss peers (t + stemEpochSeconds)
    a <- assertEq "two successors" 2 (length sucs)
    b <- assertEq "distinct, among the dialable nodes" True
            (length (nub sucs) == 2 && all (`elem` peers) sucs)
    -- Own records: each successor first with equal probability per record
    -- (review B2: a round is spread over both; the own successor of an
    -- epoch is gone).
    orders <- mapM (const (ownOrder sucs)) [1 .. 200 :: Int]
    let firsts = [x | (x : _) <- orders]
    c <- assertEq "own order: always a permutation of the successors" True
            (all (\o -> sortOn dhtNodeId o == sortOn dhtNodeId sucs) orders)
    d <- assertEq "own order: each successor carries some of the records" True
            (all (\s -> s `elem` firsts) sucs)
    s1 <- successorFor ss peers (t + stemEpochSeconds) neighbour
    s2 <- successorFor ss peers (t + stemEpochSeconds + 1) neighbour
    e <- assertEq "a neighbour's successor is fixed within the epoch" s1 s2
    f <- assertEq "and one of the two" True (maybe False (`elem` sucs) s1)
    g <- assertEq "never the sender itself: the other successor" (otherOf sucs s1)
            =<< successorFor ss peers (t + stemEpochSeconds + 2) (maybe (NodeId BS.empty) dhtNodeId s1)
    h <- assertEq "a neighbour was mapped" False . Map.null =<< readIORef (ssMapping ss)
    _ <- rotateIfDue ss peers (t + 2 * stemEpochSeconds)
    i <- assertEq "a new epoch clears the mapping" True . Map.null =<< readIORef (ssMapping ss)
    one <- newStemState >>= \s' -> stemSuccessors s' [p1] t
    j <- assertEq "one dialable node: one successor" [p1] one
    none <- newStemState >>= \s' -> stemSuccessors s' [] t
    k <- assertEq "no dialable node: no successor" [] none
    l <- assertEq "one successor: asked first" [p1] =<< ownOrder [p1]
    m <- assertEq "no successor: nothing to ask" [] =<< ownOrder []
    -- Relays of one sender that arrive together draw the mapping once:
    -- all get the same successor (review N1: the lookup-or-insert is one
    -- atomic step under the lock).
    let newcomer = NodeId (BS.replicate 32 0x78)
    picks <- newIORef []
    _ <- mapM (\_ -> forkIO (successorFor ss peers (t + 2 * stemEpochSeconds) newcomer
                        >>= \r -> atomicModifyIORef' picks (\xs -> (r : xs, ()))))
            [1 .. 16 :: Int]
    _ <- within 40 ((16 <=) . length <$> readIORef picks)
    got <- reverse <$> readIORef picks
    n <- assertEq "sixteen concurrent relays of one sender: all answered" 16 (length got)
    o <- assertEq "and all with the one successor drawn for it" True
            (case got of
                (x : xs) -> all (== x) xs
                []       -> False)
    mapped <- Map.lookup newcomer <$> readIORef (ssMapping ss)
    q <- assertEq "the sender is mapped, to one of the two" True
            (maybe False (`elem` [0, 1]) mapped)
    pure (r1 && r2 && r3 && a && b && c && d && e && f && g && h && i && j && k && l && m && n && o && q)

-- | A node with one dialable peer to forward to, its coin set to stem
-- (False) or fluff (True), its clock fixed at 'testNow' (a fail-safe
-- starts at an acknowledgement, which this clock dates), and a sender
-- that records what it is asked and acknowledges.
data Rig = Rig
    { rigState :: DHTState
    , rigPub   :: BS.ByteString
    , rigPeer  :: DHTNode
    , rigLog   :: IORef [DHTMessage]
    }

newRig :: Word8 -> Bool -> IO Rig
newRig n fluffs = do
    st <- newDHTState defaultDHTConfig (BS.replicate 32 n) Nothing
    peer <- peerOf 9
    _ <- insertNode (dhRoutingTable st) peer
    setStemCoin (dhStem st) (pure fluffs)
    setStemClock (dhStem st) (pure testNow)
    logRef <- newIORef []
    let send _target msg = modifyIORef' logRef (msg :) >> pure (Just (Pong (dhSelfId st)))
    installStemSender (dhStem st) send
    pure Rig { rigState = st, rigPub = BS.replicate 32 n, rigPeer = peer, rigLog = logRef }

-- | An authenticated 'StemStore' handled by the rig's node.
relay :: Rig -> BS.ByteString -> BS.ByteString -> Int -> IO StemOutcome
relay rig key value hops =
    relayStem (rigState rig) (Just (rigPub rig)) (dhSelfId (rigState rig)) key value hops testNow

-- | What the rig's node sent, oldest first.
sent :: Rig -> IO [DHTMessage]
sent rig = reverse <$> readIORef (rigLog rig)

-- | A relay refuses what it must: an unauthenticated sender, a raw value,
-- a record not under its own slot, a hop count past the limit, a sender
-- past its budget (until the window ends).  Nothing of a refused record
-- is kept or forwarded, read past the jitter a forward would wait; each
-- admitted one left once.  One budget per sender at every hop: the hop
-- count is the sender's claim and selects nothing (review of A5 part 4,
-- B1, 2026-12-19: a budget keyed on it gave whoever wrote 0 twelve times
-- what an honest relay at hop 1 got, and the relay of a round was refused
-- from its eleventh record on).
testRelayRefusals :: IO Bool
testRelayRefusals = do
    (key, value) <- sealedRecord "refusals"
    rig <- newRig 0x21 False
    let st = rigState rig
        forwarded = StemForwarded (dhtNodeId (rigPeer rig))
    o0 <- relayStem st Nothing (dhSelfId st) key value 0 testNow
    a <- assertEq "unauthenticated stem refused" StemRefused o0
    o1 <- relay rig key (strToBS "raw") 0
    b <- assertEq "a raw value refused" StemRefused o1
    o2 <- relay rig (strToBS "other-key") value 0
    c <- assertEq "a record not under its own slot refused" StemRefused o2
    o3 <- relay rig key value (maxStemHops + 1)
    d <- assertEq "a hop count past the limit refused" StemRefused o3
    e <- assertEq "nothing of a refused record is kept" Nothing
            =<< localLookup (dhStore st) key testNow
    -- A wrong forward leaves only after the jitter (50-500 ms): wait past
    -- it before asking what was sent (review of A5 part 4, N2 of the
    -- fourth review: read at once, the assertion held whatever happened).
    threadDelay 600000
    f <- assertEq "nothing of a refused record is forwarded" [] =<< sent rig
    -- One budget at every hop, through the relay: with one slot of the
    -- sender's budget left, a 'StemStore' is admitted whatever hop it
    -- claims; with none left, one claiming hop 0 and one claiming hop 3
    -- are both refused; after the window both are admitted again.
    budgeted <- newRig 0x24 False
    let stB = rigState budgeted
    mapM_ (\_ -> void (admitRelay (dhStem stB) (dhSelfId stB) testNow)) [1 .. (publishBudget - 1)]
    q0 <- relay budgeted key value 3
    g <- assertEq "the last slot of the budget: admitted at hop 3" forwarded q0
    q1 <- relay budgeted key value 0
    h <- assertEq "past the budget: a StemStore claiming hop 0 refused" StemRefused q1
    q2 <- relay budgeted key value 3
    i <- assertEq "past the budget: one claiming hop 3 refused too" StemRefused q2
    q3 <- relayStem stB (Just (rigPub budgeted)) (dhSelfId stB) key value 0 (testNow + relayWindowSeconds)
    j <- assertEq "after the window admitted again" forwarded q3
    -- Past the jitter: each admitted record left once, with the next hop
    -- count, and no refused one did.  The two forwards draw their jitter
    -- each, so which leaves first is drawn as well (fifth review B1, the
    -- draw is waited now): compared by hop count, not by order.
    threadDelay 600000
    o <- (\ms -> assertEq "the two admitted records left once each, nothing of the refused ones"
            [StemStore (dhSelfId stB) key value 1, StemStore (dhSelfId stB) key value 4]
            (sortOn stemHops ms)) =<< sent budgeted
    -- The budget on the sender table alone: 'publishBudget' records per
    -- sender per window, each sender its own.
    fresh <- newStemState
    let stranger = NodeId (BS.replicate 32 0x25)
    admitted <- mapM (\_ -> admitRelay fresh stranger testNow) [1 .. publishBudget]
    k <- assertEq "publishBudget records admitted" (replicate publishBudget True) admitted
    l <- assertEq "past that refused" False =<< admitRelay fresh stranger testNow
    m <- assertEq "after the window admitted again" True
            =<< admitRelay fresh stranger (testNow + relayWindowSeconds)
    n <- assertEq "another sender has its own budget" True
            =<< admitRelay fresh (NodeId (BS.replicate 32 0x26)) testNow
    pure (a && b && c && d && e && f && g && h && i && j && o && k && l && m && n)

-- | A record at the hop limit is fluffed, not forwarded: kept here, then
-- stored at the closest node with a 'Store'; no 'StemStore' leaves, read
-- once past the longest jitter a forward would have waited (review of A5
-- part 4, B1 of the fifth review: read as soon as the 'Store' appeared,
-- the assertion said nothing about a forward still waiting).
testRelayHopLimit :: IO Bool
testRelayHopLimit = do
    (key, value) <- sealedRecord "hop-limit"
    rig <- newRig 0x22 False
    started <- getMonotonicTime
    o <- relay rig key value maxStemHops
    a <- assertEq "at the hop limit: fluffed" StemFluffed o
    b <- assertEq "kept here" (Just value) =<< localLookup (dhStore (rigState rig)) key testNow
    c <- within 20 (any isStore <$> sent rig)
    pastJitter started
    d <- (\ms -> assertEq "no StemStore leaves (the fan-out is a Store)" False (any isStem ms)) =<< sent rig
    pure (a && b && c && d)

-- | One forwarded hop: 'forwardStep' sends the 'StemStore' with the next
-- hop count to the successor and nothing else, and registers the
-- fail-safe at the acknowledgement (due in the window from it, by the
-- rig's clock); a successor that does not acknowledge makes this node
-- fluff it instead (kept here) and registers nothing (review of A5 part
-- 4, B2: the fail-safe used to start when the record arrived).
testForwardStep :: IO Bool
testForwardStep = do
    (key, value) <- sealedRecord "forward"
    rig <- newRig 0x23 False
    let st = rigState rig
        record = case decodeRecord value of
            Right r -> r
            Left e  -> error (show e)
    forwardStep st key record 2 (rigPeer rig)
    a <- (\msgs -> assertEq "one StemStore, hop 3, to the successor" 1 (length msgs)) =<< sent rig
    b <- assertEq "with hop 3" True . (== [StemStore (dhSelfId st) key value 3]) =<< sent rig
    c0 <- assertEq "the fail-safe is not due before the window from the acknowledgement" []
            =<< dueFailSafes (dhStem st) (testNow + failSafeMinSeconds - 1)
    c <- assertEq "the acknowledged record has a fail-safe, due in the window" [key]
            . map fst =<< dueFailSafes (dhStem st) (testNow + failSafeMaxSeconds)
    -- The silent successor: a sender that logs what it is asked and
    -- acknowledges nothing (review of A5 part 4, N2 of the fourth review:
    -- a sender that logged nothing made the count say nothing).
    _ <- installStemSender (dhStem st) (\_ m -> atomicModifyIORef' (rigLog rig) (\xs -> (m : xs, ()))
            >> pure Nothing)
    (key2, value2) <- sealedRecord "forward-2"
    let record2 = case decodeRecord value2 of
            Right r -> r
            Left e  -> error (show e)
    forwardStep st key2 record2 0 (rigPeer rig)
    d <- within 20 (isJust <$> localLookup (dhStore st) key2 testNow)
    _ <- within 20 (any isStore <$> sent rig)
    e <- assertEq "asked once (hop 1), then the fluff's one Store, nothing else"
            [ StemStore (dhSelfId st) key value 3
            , StemStore (dhSelfId st) key2 value2 1
            , Store (dhSelfId st) key2 value2 ] =<< sent rig
    f <- assertEq "no fail-safe without an acknowledgement" []
            =<< dueFailSafes (dhStem st) (testNow + 1000)
    pure (a && b && c0 && c && d && e && f)

-- | The jitter is waited before the send (review of A5 part 4, B1 of the
-- fifth review, 2026-12-19).  'stemJitter' returns the delay and does
-- not sleep; 'forwardStep' drew it and dropped it, so every relayed
-- record left at once while the documents said each hop waits 50-500 ms.
-- A sender that stamps each message with the monotonic clock: the one
-- 'StemStore', with the next hop count, reaches the successor no sooner
-- than the shortest jitter (50 ms) after the call began; the call returns
-- no sooner than that either, and not a second past the longest jitter
-- (500 ms); the fail-safe is registered at the acknowledgement as
-- before.  With the draw discarded the record reached the successor at
-- once and the call returned with it.
testForwardStepWaitsJitter :: IO Bool
testForwardStepWaitsJitter = do
    (key, value) <- sealedRecord "jitter"
    rig <- newRig 0x27 False
    let st = rigState rig
        record = case decodeRecord value of
            Right r -> r
            Left e  -> error (show e)
        ms t = show (round (t * 1000) :: Int) ++ " ms"
    stamps <- newIORef []
    installStemSender (dhStem st) $ \_ m -> do
        t <- getMonotonicTime
        atomicModifyIORef' stamps (\xs -> ((t, m) : xs, ()))
        pure (Just (Pong (dhSelfId st)))
    started <- getMonotonicTime
    forwardStep st key record 0 (rigPeer rig)
    returned <- getMonotonicTime
    got <- reverse <$> readIORef stamps
    let reached = case got of
            ((t, _) : _) -> t - started
            []           -> 0
    a <- assertEq "one StemStore, hop 1, to the successor"
            [StemStore (dhSelfId st) key value 1] (map snd got)
    b <- assertEq ("it reached the successor after " ++ ms reached
            ++ ": not before the shortest jitter") True (reached >= jitterMin)
    c <- assertEq ("forwardStep returned after " ++ ms (returned - started)
            ++ ": no sooner than the shortest jitter, within a second of the longest")
            True (returned - started >= jitterMin && returned - started <= jitterMax + 1)
    d <- assertEq "the acknowledged record has its fail-safe, due in the window" [key]
            . map fst =<< dueFailSafes (dhStem st) (testNow + failSafeMaxSeconds)
    pure (a && b && c && d)

-- | A relay whose successor is gone (review of A5 part 4, B2,
-- 2026-12-19).  The send to the successor waits for the transport's
-- connect and exchange timeouts, longer than the fail-safe window, and
-- the stem loop's tick runs during that wait.  The fail-safe used to
-- start when the record arrived, so it ended in the wait: the relay
-- looked the key up and stored the record from its own address, and when
-- the send returned without an acknowledgement it fluffed the record a
-- second time.  Now the fail-safe starts only at an acknowledgement:
-- the tick in the wait finds nothing due (no 'FindValue', no 'Store'),
-- and without an acknowledgement the relay fluffs once: one 'StemStore'
-- with the next hop count, then the 'Store' fan-out, and no fail-safe is
-- left.
testRelaySlowSuccessor :: IO Bool
testRelaySlowSuccessor = do
    (key, value) <- sealedRecord "slow-successor"
    rig <- newRig 0x25 False
    let st = rigState rig
        slow _target msg = do
            atomicModifyIORef' (rigLog rig) (\xs -> (msg : xs, ()))
            case msg of
                StemStore{} -> do
                    -- The stem loop's tick while the send to the gone
                    -- successor waits for the transport's timeouts.
                    void (runDueFailSafes st slow (testNow + failSafeMaxSeconds + 1))
                    pure Nothing
                FindValue _ _ -> pure (Just (FindValueReply (NodeId BS.empty) (Left [])))
                _             -> pure (Just (Pong (NodeId BS.empty)))
    installStemSender (dhStem st) slow
    o <- relay rig key value 0
    a <- assertEq "forwarded to the successor" (StemForwarded (dhtNodeId (rigPeer rig))) o
    _ <- within 20 (any isStore <$> sent rig)
    ms <- sent rig
    b <- assertEq "one StemStore (hop 1), then the Store fan-out, and nothing else"
            [StemStore (dhSelfId st) key value 1, Store (dhSelfId st) key value] ms
    c <- assertEq "kept here by the fluff" (Just value) =<< localLookup (dhStore st) key testNow
    d <- assertEq "no fail-safe is left" [] =<< dueFailSafes (dhStem st) (testNow + 1000)
    pure (a && b && c && d)

-- | The publisher: with a dialable successor the record goes as a
-- 'StemStore' (hop 0) and a fail-safe is registered once it acknowledged,
-- due in the window from the acknowledgement; with two successors the
-- second is tried when the first does not acknowledge; with none that
-- acknowledges, or none dialable, the record is stored straight at the
-- closest nodes (a 'Store'), kept here, counted as direct, and no
-- fail-safe is left.  A first successor that is gone (the send returns
-- only after the transport's timeouts, past the fail-safe window, and the
-- stem loop's tick runs in that wait) makes the second successor be asked
-- and nothing be looked up or stored from here meanwhile (review of A5
-- part 4, B2: the timer used to start at the send, so the record went out
-- from the publisher's address while the stem send was still in flight,
-- and was counted stemmed).
testPublisherPaths :: IO Bool
testPublisherPaths = do
    -- No dialable node: direct.
    st0 <- newDHTState defaultDHTConfig (BS.replicate 32 0x31) Nothing
    setStemClock (dhStem st0) (pure testNow)
    bare <- (\p -> p { dhtPublicKey = BS.empty }) <$> peerOf 40
    _ <- insertNode (dhRoutingTable st0) bare
    log0 <- newIORef []
    let send0 _target msg = modifyIORef' log0 (msg :) >> pure (Just (Pong (NodeId BS.empty)))
    r0 <- publishPresence st0 ownerSecret capability "payload-a" testNow send0
    a <- assertEq "no dialable node: one peer asked" (Right 1) r0
    m0 <- reverse <$> readIORef log0
    b <- assertEq "one Store, no StemStore" [True, False] [all isStore m0, any isStem m0]
    c <- assertEq "counted as direct" (0, 1) =<< stemCounts (dhStem st0)
    d <- assertEq "no fail-safe without a stem" [] =<< dueFailSafes (dhStem st0) (testNow + 1000)
    -- One dialable successor that acknowledges: stemmed.
    (key, _) <- sealedRecord "paths"
    s1 <- peerOf 41
    s2 <- peerOf 42
    st1 <- newDHTState defaultDHTConfig (BS.replicate 32 0x32) Nothing
    setStemClock (dhStem st1) (pure testNow)
    _ <- insertNode (dhRoutingTable st1) s1
    log1 <- newIORef []
    let send1 target msg = do
            modifyIORef' log1 ((dhtNodeId target, msg) :)
            pure (Just (Pong (dhtNodeId target)))
    r1 <- publishPresence st1 ownerSecret capability "payload-a" testNow send1
    e <- assertEq "stemmed: one peer contacted" (Right 1) r1
    m1 <- reverse <$> readIORef log1
    f <- assertEq "one StemStore (hop 0) to the successor, nothing else"
            [(dhtNodeId s1, 0)] [(nid, hops) | (nid, StemStore _ _ _ hops) <- m1]
    g <- assertEq "counted as stemmed" (1, 0) =<< stemCounts (dhStem st1)
    g0 <- assertEq "nothing is due before the window" []
            =<< dueFailSafes (dhStem st1) (testNow + failSafeMinSeconds - 1)
    due1 <- dueFailSafes (dhStem st1) (testNow + failSafeMaxSeconds)
    h <- assertEq "one fail-safe, registered for the record, due by the window's end" [key] (map fst due1)
    -- Two successors (which is asked first is drawn per record): the first
    -- asked is silent, the second acknowledges: both tried, stemmed.
    st2 <- newDHTState defaultDHTConfig (BS.replicate 32 0x33) Nothing
    setStemClock (dhStem st2) (pure testNow)
    _ <- insertNode (dhRoutingTable st2) s1
    _ <- insertNode (dhRoutingTable st2) s2
    log2 <- newIORef []
    let send2 target msg = do
            modifyIORef' log2 ((dhtNodeId target, msg) :)
            n <- length <$> readIORef log2
            pure (if n == 2 then Just (Pong (dhtNodeId target)) else Nothing)
    r2 <- publishPresence st2 ownerSecret capability "payload-a" testNow send2
    i <- assertEq "the second successor acknowledged: stemmed" (Right 1) r2
    j <- (\ms -> assertEq "both successors asked, both StemStores" True
            (sort [dhtNodeId s1, dhtNodeId s2] == sort (map fst ms) && all (isStem . snd) ms))
            =<< reverse <$> readIORef log2
    k <- assertEq "counted as stemmed once" (1, 0) =<< stemCounts (dhStem st2)
    -- Two successors, neither acknowledging: direct, and no fail-safe is
    -- left (nothing is on its way).
    st3 <- newDHTState defaultDHTConfig (BS.replicate 32 0x34) Nothing
    setStemClock (dhStem st3) (pure testNow)
    _ <- insertNode (dhRoutingTable st3) s1
    _ <- insertNode (dhRoutingTable st3) s2
    log3 <- newIORef []
    let send3 target msg = modifyIORef' log3 ((dhtNodeId target, msg) :) >> pure Nothing
    r3 <- publishPresence st3 ownerSecret capability "payload-a" testNow send3
    l <- assertEq "neither acknowledged: direct, two peers asked" (Right 2) r3
    m3 <- reverse <$> readIORef log3
    m <- assertEq "two StemStores, then two Stores" [False, False, True, True] (map (isStore . snd) m3)
    n <- assertEq "counted as direct" (0, 1) =<< stemCounts (dhStem st3)
    o <- assertEq "no fail-safe without an acknowledgement" [] =<< dueFailSafes (dhStem st3) (testNow + 1000)
    -- Two successors, the first gone: its send returns Nothing only after
    -- the transport's timeouts, a time past the fail-safe window (the
    -- clock, which dates the fail-safes, has moved to testNow+20 when the
    -- stem loop's tick runs in the wait); the second acknowledges.  The
    -- fail-safe starts at that acknowledgement: nothing was looked up or
    -- stored from here in the wait, and it is due in the window from
    -- testNow+20, not from testNow.
    clock4 <- newIORef testNow
    st4 <- newDHTState defaultDHTConfig (BS.replicate 32 0x35) Nothing
    setStemClock (dhStem st4) (readIORef clock4)
    _ <- insertNode (dhRoutingTable st4) s1
    _ <- insertNode (dhRoutingTable st4) s2
    log4 <- newIORef []
    let send4 target msg = do
            atomicModifyIORef' log4 (\xs -> ((dhtNodeId target, msg) : xs, ()))
            n4 <- length <$> readIORef log4
            case msg of
                StemStore{} | n4 == 1 -> do
                    writeIORef clock4 (testNow + 20)
                    void (runDueFailSafes st4 send4 (testNow + 20))
                    pure Nothing
                FindValue _ _ -> pure (Just (FindValueReply (dhSelfId st4) (Left [])))
                _             -> pure (Just (Pong (dhtNodeId target)))
    r4 <- publishPresence st4 ownerSecret capability "payload-a" testNow send4
    p <- assertEq "the second successor acknowledged: stemmed" (Right 1) r4
    m4 <- reverse <$> readIORef log4
    q <- assertEq "two StemStores (hop 0 each), one to each successor"
            (sort [dhtNodeId s1, dhtNodeId s2])
            (sort [nid | (nid, StemStore _ _ _ 0) <- m4])
    r5 <- assertEq "and nothing else: no Store, no FindValue while the first was gone" 2 (length m4)
    s4 <- assertEq "counted as stemmed" (1, 0) =<< stemCounts (dhStem st4)
    t4 <- assertEq "the fail-safe did not start at the send" []
            =<< dueFailSafes (dhStem st4) (testNow + 20 + failSafeMinSeconds - 1)
    u4 <- assertEq "it started at the acknowledgement: due in the window from testNow+20" [key]
            . map fst =<< dueFailSafes (dhStem st4) (testNow + 20 + failSafeMaxSeconds)
    pure (a && b && c && d && e && f && g && g0 && h && i && j && k && l && m && n && o
             && p && q && r5 && s4 && t4 && u4)

-- | A direct publication whose own replay window refuses the record
-- (review of A5 part 4, N1 of the fourth review, 2026-12-19).  Since the
-- third review the fan-out goes out only for a record the window kept, so
-- a publisher whose window was full (512 owners remembered, never
-- evicted) kept nothing and sent nothing, and 'publishPresence' still
-- answered 'Right 0', which the announce round counts as announced: the
-- record existed nowhere.  Now a window that is full keeps nothing here
-- but the record still goes to the peers ('Right' with them), and a
-- record the window refuses as a replay (a newer one of its owner is kept
-- here, as after a clock step back within the epoch) is neither kept nor
-- sent and is reported 'Left RecordReplay'; the latter is not counted as
-- a stored record.  No dialable node: the direct path.
testDirectPublicationRefusals :: IO Bool
testDirectPublicationRefusals = do
    bare <- (\p -> p { dhtPublicKey = BS.empty }) <$> peerOf 72
    -- The window full at the publisher: nothing kept here, and the record
    -- goes to the peer; counted as stored without a stem.
    st <- newDHTState defaultDHTConfig (BS.replicate 32 0x51) Nothing
    _ <- insertNode (dhRoutingTable st) bare
    mapM_ (\i -> void (checkAndRecord (dhReplay st) (otherOwnersRecord i))) [1 .. 512 :: Int]
    logRef <- newIORef []
    let send _target msg = modifyIORef' logRef (msg :) >> pure (Just (Pong (NodeId BS.empty)))
    r <- publishPresence st ownerSecret capability "payload-window" testNow send
    a <- assertEq "a full window: the record still goes to the peer" (Right 1) r
    (key, _) <- sealedRecord "window"
    m <- reverse <$> readIORef logRef
    b <- assertEq "one Store, under the slot key, to the peer" True (case m of
        [Store _ k _] -> k == key
        _             -> False)
    c <- assertEq "nothing kept here" Nothing =<< localLookup (dhStore st) key testNow
    d <- assertEq "counted as stored without a stem" (0, 1) =<< stemCounts (dhStem st)
    -- A replay at the publisher (the same second): a record of the owner
    -- is kept here; nothing is sent, and the round is told so.
    st2 <- newDHTState defaultDHTConfig (BS.replicate 32 0x52) Nothing
    _ <- insertNode (dhRoutingTable st2) bare
    logRef2 <- newIORef []
    let send2 _target msg = modifyIORef' logRef2 (msg :) >> pure (Just (Pong (NodeId BS.empty)))
    r1 <- publishPresence st2 ownerSecret capability "payload-replay" testNow send2
    e <- assertEq "published once" (Right 1) r1
    r2 <- publishPresence st2 ownerSecret capability "payload-replay" testNow send2
    f <- assertEq "the same second again: refused as a replay, not announced" (Left RecordReplay) r2
    g <- (\ms -> assertEq "and nothing was sent for it" 1 (length ms)) =<< readIORef logRef2
    h <- assertEq "counted once" (0, 1) =<< stemCounts (dhStem st2)
    pure (a && b && c && d && e && f && g && h)

-- | A record of another owner, to fill a replay window: the window
-- tracks (namespace, owner) pairs and timestamps, not signatures.
otherOwnersRecord :: Int -> SignedRecord
otherOwnersRecord i = SignedRecord
    { srNamespace = presenceNamespace
    , srOwner = BS.replicate 30 0 <> BS.pack [fromIntegral (i `div` 256), fromIntegral (i `mod` 256)]
    , srTimestamp = testNow, srExpiry = testNow + 3600, srPayload = BS.empty
    , srNonce = BS.replicate 16 1, srSignature = BS.replicate 64 0 }

-- | The fail-safe: a record a stem successor acknowledged but dropped is
-- stored by the publisher when its timer ends and the record is not found
-- under its key; a record found elsewhere, or kept here, is left alone;
-- nothing runs before the timer.
testFailSafe :: IO Bool
testFailSafe = do
    (key, _) <- sealedRecord "fail-safe"
    hole <- peerOf 51
    st <- newDHTState defaultDHTConfig (BS.replicate 32 0x41) Nothing
    setStemClock (dhStem st) (pure testNow)
    _ <- insertNode (dhRoutingTable st) hole
    holeLog <- newIORef []
    let acking _target msg = modifyIORef' holeLog (msg :) >> pure (Just (Pong (NodeId BS.empty)))
    _ <- publishPresence st ownerSecret capability "payload-a" testNow acking
    -- The record the black hole took and dropped is the one published.
    value <- (\ms -> pure (case [v | StemStore _ _ v 0 <- ms] of (v : _) -> v; [] -> BS.empty))
        =<< reverse <$> readIORef holeLog
    -- Not yet due.
    n0 <- runDueFailSafes st acking (testNow + failSafeMinSeconds - 1)
    a <- assertEq "nothing runs before the timer" 0 n0
    -- Due, and a lookup that finds nothing: stored here and at the closest node.
    logRef <- newIORef []
    let looking _target msg = do
            modifyIORef' logRef (msg :)
            pure . Just $ case msg of
                FindValue _ _ -> FindValueReply (NodeId BS.empty) (Left [])
                _             -> Pong (NodeId BS.empty)
    n1 <- runDueFailSafes st looking (testNow + failSafeMaxSeconds)
    b <- assertEq "one record stored" 1 n1
    c <- assertEq "kept here" (Just value) =<< localLookup (dhStore st) key testNow
    d <- (\ms -> assertEq "looked up, then stored at the closest node" [False, True] (map isStore ms))
            =<< reverse <$> readIORef logRef
    e <- assertEq "nothing left to run" 0 =<< runDueFailSafes st looking (testNow + failSafeMaxSeconds + 1)
    -- A record found at another node: left alone.
    (key2, value2) <- sealedRecord "fail-safe-2"
    st2 <- newDHTState defaultDHTConfig (BS.replicate 32 0x42) Nothing
    _ <- insertNode (dhRoutingTable st2) hole
    _ <- addFailSafe (dhStem st2) key2 value2 testNow
    logRef2 <- newIORef []
    let finding _target msg = do
            modifyIORef' logRef2 (msg :)
            pure . Just $ FindValueReply (NodeId BS.empty) (Right value2)
    n2 <- runDueFailSafes st2 finding (testNow + failSafeMaxSeconds)
    f <- assertEq "a record found under its key is left alone" 0 n2
    g <- (\ms -> assertEq "only the lookup was sent" 1 (length ms)) =<< readIORef logRef2
    -- A record kept here (the fail-safe of a direct publication): left alone.
    let record2 = case decodeRecord value2 of
            Right r -> r
            Left err -> error (show err)
    _ <- fluffKeeping st2 key2 record2 (\_ _ -> pure Nothing)
    _ <- addFailSafe (dhStem st2) key2 value2 testNow
    -- The local check sends nothing: no lookup either (review of A5 part
    -- 4, N2 of the fourth review: a lookup answered "not found" would have
    -- left the count at 0 as well).
    logRefH <- newIORef []
    let lookingH _target msg = modifyIORef' logRefH (msg :) >> pure (Just (Pong (NodeId BS.empty)))
    n3 <- runDueFailSafes st2 lookingH (testNow + failSafeMaxSeconds)
    h <- assertEq "a record kept here is left alone" 0 n3
    h2 <- assertEq "and it was not looked up: nothing was sent" [] =<< readIORef logRefH
    -- The fan-out is for a kept record only (review N5): the same record
    -- again is refused by the replay window, and nothing is sent for it;
    -- the refusal is returned (fourth review, N1).
    logRef3 <- newIORef []
    let looking3 _target msg = modifyIORef' logRef3 (msg :) >> pure (Just (Pong (NodeId BS.empty)))
    again <- fluffKeeping st2 key2 record2 looking3
    i <- assertEq "a record the replay window refuses: not kept, no peer asked" (Left RecordReplay) again
    j <- assertEq "and nothing is sent for it" [] =<< readIORef logRef3
    pure (a && b && c && d && e && f && g && h && h2 && i && j)

-- | A node of an in-process stem network: identity key = 32 times @n@.
data TestNode = TestNode
    { tnState :: DHTState
    , tnPub   :: BS.ByteString
    , tnAddr  :: String
    }

mkNode :: Word8 -> IO TestNode
mkNode n = do
    st <- newDHTState defaultDHTConfig (BS.replicate 32 n) Nothing
    let port = 10000 :: Int
    pure TestNode { tnState = st, tnPub = BS.replicate 32 n, tnAddr = "127.0.0.1:" ++ show (port + fromIntegral n) }

tnId :: TestNode -> NodeId
tnId = dhSelfId . tnState

tnPeer :: TestNode -> DHTNode
tnPeer n = DHTNode (tnId n) (tnPub n) (tnAddr n) 0 Nothing

knows :: TestNode -> [TestNode] -> IO ()
knows n peers = mapM_ (\p -> void (insertNode (dhRoutingTable (tnState n)) (tnPeer p))) peers

-- | Give @from@ a sender that delivers to the other nodes in-process
-- with @from@'s key, acknowledging like the transport does, and logs
-- every message as (from, to, message); its clock is fixed at @now@ (a
-- fail-safe starts at an acknowledgement, which the clock dates).  The
-- sender is returned.
wire :: IORef [(NodeId, NodeId, DHTMessage)] -> [TestNode] -> Word64 -> TestNode
     -> IO (DHTNode -> DHTMessage -> IO (Maybe DHTMessage))
wire logRef nodes now from = do
    installStemSender (dhStem (tnState from)) send
    setStemClock (dhStem (tnState from)) (pure now)
    pure send
  where
    send target msg = do
        atomicModifyIORef' logRef (\xs -> (((tnId from, dhtNodeId target, msg) : xs), ()))
        let NodeId targetBytes = dhtNodeId target
        case [t | t <- nodes, tnId t == NodeId targetBytes] of
            (to : _) -> do
                resp <- handleMessageWith (tnState to) msg (Just (tnPub from)) now
                pure (Just (fromMaybe (Pong (tnId to)) resp))
            [] -> pure Nothing

-- | The in-process stem network of NODE-EXCHANGE.md section 6, scoped to
-- what it shows: the 'Store' the storer receives is the fluffing node's,
-- not the publisher's.  P publishes; R (always stemming) forwards to F
-- (always fluffing), which keeps the record and stores it at S.  Until
-- the fail-safe, S gets one message, F's 'Store', and nothing from P; R
-- keeps nothing; P has not stored it itself.  Then P's fail-safe runs:
-- P does not hold the record, so it looks the key up from its own
-- address; S (standing in for the closest nodes, which are the storers)
-- answers with the record and nothing is stored.  That lookup is the
-- residual of threat model A69: every node of the stem, the publisher
-- first, sends it 8-14 s after the record passed, so the storers see the
-- stem's addresses and can time them against the store.  The stem hides
-- the publisher from the storers for the 'Store' only.
testFluffNodeStoresNotPublisher :: IO Bool
testFluffNodeStoresNotPublisher = do
    p <- mkNode 1
    r <- mkNode 2
    f <- mkNode 3
    s <- mkNode 4
    let nodes = [p, r, f, s]
    knows p [r]
    knows r [f]
    knows f [s]
    setStemCoin (dhStem (tnState r)) (pure False)
    setStemCoin (dhStem (tnState f)) (pure True)
    logRef <- newIORef []
    senders <- mapM (wire logRef nodes testNow) nodes
    let sendP = case senders of
            (x : _) -> x
            []      -> error "four nodes wired"
    pub <- publishPresence (tnState p) ownerSecret capability "payload-stem" testNow sendP
    a <- assertEq "published through the stem" (Right 1) pub
    (key, _) <- sealedRecord "stem"
    b0 <- within 80 (isJust <$> localLookup (dhStore (tnState s)) key testNow)
    b <- assertEq "S (the storer) has the record" True b0
    msgs <- reverse <$> readIORef logRef
    let stems = [(a', b', h) | (a', b', StemStore _ _ _ h) <- msgs]
        atS = [(from, isStore m) | (from, to, m) <- msgs, to == tnId s]
        value = case [v | (from, _, StemStore _ _ v 0) <- msgs, from == tnId p] of
            (v : _) -> v
            []      -> BS.empty
    c <- assertEq "P sent one StemStore, to R only" [(tnId p, tnId r, 0)]
            [t | t@(from, _, _) <- stems, from == tnId p]
    d <- assertEq "R forwarded it to F with hop 1" [(tnId r, tnId f, 1)]
            [t | t@(from, _, _) <- stems, from == tnId r]
    e <- assertEq "before the fail-safe S got one message: F's Store, none from P"
            [(tnId f, True)] atS
    ff <- assertEq "the stored record is the published one" (Just value)
            =<< localLookup (dhStore (tnState s)) key testNow
    g <- assertEq "R kept nothing" Nothing =<< localLookup (dhStore (tnState r)) key testNow
    h <- assertEq "P has not stored it itself" Nothing =<< localLookup (dhStore (tnState p)) key testNow
    i <- assertEq "P counted it as stemmed" (1, 0) =<< stemCounts (dhStem (tnState p))
    -- P's fail-safe: P does not hold the record, so one 'FindValue' for its
    -- key leaves P under P's own sender ID; the closest node answers with
    -- the record, and nothing is stored.
    lookRef <- newIORef []
    let atClosest _target msg = do
            modifyIORef' lookRef (msg :)
            handleMessageWith (tnState s) msg (Just (tnPub p)) testNow
    n <- runDueFailSafes (tnState p) atClosest (testNow + failSafeMaxSeconds)
    j <- assertEq "the fail-safe found it and stored nothing" 0 n
    k <- assertEq "the storers see P's lookup: one FindValue from P, no Store"
            [FindValue (tnId p) key]
            . filter (\m -> isFindValue m || isStore m) =<< reverse <$> readIORef lookRef
    pure (a && b && c && d && e && ff && g && h && i && j && k)

-- | The fail-safes of one record owner settle oldest record first
-- (review of A5 part 4, B1, 2026-12-19).  Two records of one owner under
-- two keys, the newer one's timer first: at the newer record's deadline
-- nothing is settled, because the older record is still waiting (the
-- replay window would refuse the older one everywhere once the newer one
-- was kept).  When both are due the older is kept first, then the newer,
-- and the 'Store' of each leaves in that order; both are kept here and
-- the count says two.  Before the fix the newer record settled first, the
-- older one was refused by the replay window, and 'runDueFailSafes'
-- reported it stored.
testFailSafeOrder :: IO Bool
testFailSafeOrder = do
    let seed = BS.pack [71 .. 102]
        keyA = strToBS "fail-safe-order-older"
        keyB = strToBS "fail-safe-order-newer"
        ttl = 3600 :: Word64
    erA <- signRecord presenceNamespace seed testNow (testNow + ttl) (strToBS "older")
    erB <- signRecord presenceNamespace seed (testNow + 1) (testNow + 1 + ttl) (strToBS "newer")
    let (recordA, recordB) = case (erA, erB) of
            (Right a, Right b) -> (a, b)
            _ -> error "signRecord"
        valueA = encodeRecord recordA
        valueB = encodeRecord recordB
    hole <- peerOf 61
    st <- newDHTState defaultDHTConfig (BS.replicate 32 0x43) Nothing
    _ <- insertNode (dhRoutingTable st) hole
    _ <- addFailSafe (dhStem st) keyA valueA testNow
    _ <- addFailSafe (dhStem st) keyB valueB (testNow - 7)
    logRef <- newIORef []
    let looking _target msg = do
            modifyIORef' logRef (msg :)
            pure . Just $ case msg of
                FindValue _ _ -> FindValueReply (NodeId BS.empty) (Left [])
                _             -> Pong (NodeId BS.empty)
    -- The newer record's timer has ended (8-14 s from testNow - 7), the
    -- older one's has not (8-14 s from testNow).
    n0 <- runDueFailSafes st looking (testNow - 7 + failSafeMaxSeconds)
    a <- assertEq "the newer record waits for the older one" 0 n0
    kept0 <- (,) <$> localLookup (dhStore st) keyA testNow <*> localLookup (dhStore st) keyB testNow
    b <- assertEq "nothing kept yet" (Nothing, Nothing) kept0
    -- Both due: the older first, then the newer.
    n1 <- runDueFailSafes st looking (testNow + failSafeMaxSeconds)
    c <- assertEq "both records kept" 2 n1
    d <- assertEq "the older record kept under its key" (Just valueA)
            =<< localLookup (dhStore st) keyA testNow
    e <- assertEq "the newer record kept under its key" (Just valueB)
            =<< localLookup (dhStore st) keyB testNow
    ms <- reverse <$> readIORef logRef
    f <- assertEq "each looked up and stored at the closest node, the older first"
            [keyA, keyA, keyB, keyB]
            [k | m <- ms, k <- case m of
                FindValue _ k' -> [k']
                Store _ k' _   -> [k']
                _              -> []]
    g <- assertEq "nothing left to run" 0 =<< runDueFailSafes st looking (testNow + failSafeMaxSeconds + 1)
    pure (a && b && c && d && e && f && g)

-- | A publication round through the stem (review of A5 part 4, B2 and
-- B1, 2026-12-19).  Eleven contacts' records, a second apart as in a
-- round, through the one successor the publisher knows: P sends each to
-- R, R relays each to its successor F with hop 1, F admits all eleven
-- (one budget per sender at every hop: the hop count used to select the
-- budget, so F admitted ten and refused the eleventh, which R's fail-safe
-- then stored from R's address) and fluffs each: S holds all eleven, F
-- counted eleven from R, R kept nothing, P counts eleven stemmed.  With
-- two successors, the records of a round are spread over both.
testPublisherRound :: IO Bool
testPublisherRound = do
    p <- mkNode 1
    r <- mkNode 2
    f <- mkNode 3
    s <- mkNode 4
    let nodes = [p, r, f, s]
        roundCaps = [BS.replicate 32 (fromIntegral (0x61 + i)) | i <- [0 .. 10 :: Int]]
    knows p [r]
    knows r [f]
    knows f [s]
    setStemCoin (dhStem (tnState r)) (pure False)
    setStemCoin (dhStem (tnState f)) (pure True)
    logRef <- newIORef []
    senders <- mapM (wire logRef nodes testNow) nodes
    let sendP = case senders of
            (x : _) -> x
            []      -> error "four nodes wired"
    pubs <- forM (zip [0 :: Int ..] roundCaps) $ \(i, cap) ->
        publishPresence (tnState p) ownerSecret cap (strToBS ("payload-round-" ++ show i))
            (testNow + fromIntegral i) sendP
    a <- assertEq "eleven records published through the stem" (replicate 11 (Right 1)) pubs
    let relayed ms = length [() | (from, to, StemStore{}) <- ms, from == tnId r, to == tnId f]
    _ <- within 80 ((11 <=) . relayed <$> readIORef logRef)
    ms <- reverse <$> readIORef logRef
    b <- assertEq "R relayed all eleven to F, each with hop 1" (replicate 11 1)
            [h | (from, to, StemStore _ _ _ h) <- ms, from == tnId r, to == tnId f]
    c <- assertEq "P sent one StemStore per record, to R only" (replicate 11 (tnId r))
            [to | (from, to, StemStore{}) <- ms, from == tnId p]
    d <- assertEq "counted as stemmed" (11, 0) =<< stemCounts (dhStem (tnState p))
    -- Every record is admitted at F and stored at S: the slot key of each
    -- record (the slot of its capability in the epoch of its timestamp).
    keys <- forM (zip [0 :: Int ..] roundCaps) $ \(i, cap) -> do
        er <- sealPresence ownerSecret cap (testNow + fromIntegral i) defaultPresenceTTL
            (strToBS ("payload-round-" ++ show i))
        pure (either (error . show) fst er)
    held <- within 80 (and <$> mapM (\k -> isJust <$> localLookup (dhStore (tnState s)) k testNow) keys)
    e <- assertEq "S holds all eleven records" True held
    relayedF <- Map.lookup (tnId r) <$> readIORef (ssRelayed (dhStem (tnState f)))
    ff <- assertEq "F admitted all eleven from R" (Just 11) (length <$> relayedF)
    g <- assertEq "R kept nothing" (replicate 11 Nothing)
            =<< mapM (\k -> localLookup (dhStore (tnState r)) k testNow) keys
    -- Two successors, both acknowledging: a round is spread over both.
    p2 <- mkNode 5
    r1 <- mkNode 6
    r2 <- mkNode 7
    knows p2 [r1, r2]
    logRef2 <- newIORef []
    senders2 <- mapM (wire logRef2 [p2, r1, r2] testNow) [p2, r1, r2]
    let sendP2 = case senders2 of
            (x : _) -> x
            []      -> error "three nodes wired"
    _ <- forM [0 .. 39 :: Int] $ \i ->
        publishPresence (tnState p2) ownerSecret (BS.replicate 32 (fromIntegral (0x80 + i)))
            (strToBS ("payload-spread-" ++ show i)) testNow sendP2
    ms2 <- reverse <$> readIORef logRef2
    let asked = [to | (from, to, StemStore{}) <- ms2, from == tnId p2]
    h <- assertEq "one StemStore per record, to one of the two" 40 (length asked)
    sp <- assertEq "both successors carried records of the round" True
            (all (`elem` asked) [tnId r1, tnId r2])
    k <- assertEq "counted as stemmed" (40, 0) =<< stemCounts (dhStem (tnState p2))
    pure (a && b && c && d && e && ff && g && h && sp && k)

-- | A stem path that comes back to the publisher (review of A5 part 4,
-- B1 of the fourth review, 2026-12-19).  Three nodes that all know each
-- other: each has the other two as successors, and the successor of a
-- sender is never the sender itself, so the path is P -> X -> Y -> P,
-- where X is the successor 'ownOrder' asked first and Y the other.  P's
-- own record came back at hop 2, and P took it: a valid record of its own
-- slot, the sender authenticated, the budget admitting.  With the coin set
-- to fluff it kept its own record and fanned 'Store's out to the closest
-- nodes from the publisher's address, while it had counted the record
-- stemmed.  Now a node refuses a 'StemStore' under a key of its own slot
-- ('dhSelfKeys'): nothing kept, nothing relayed, nothing fanned out, and
-- the sender's budget untouched.  The transport acknowledges the refusal,
-- so Y registered its fail-safe, and when that runs it stores the record:
-- the 'Store's P and X receive carry Y's sender, not P's; P's and X's own
-- fail-safes then find it and store nothing.  In a network this small the
-- record reaches the DHT through the fail-safes, from their addresses.
testOwnRecordReturning :: IO Bool
testOwnRecordReturning = do
    p <- mkNode 1
    r <- mkNode 2
    f <- mkNode 3
    let nodes = [p, r, f]
    knows p [r, f]
    knows r [p, f]
    knows f [p, r]
    mapM_ (\n -> setStemCoin (dhStem (tnState n)) (pure False)) [r, f]
    setStemCoin (dhStem (tnState p)) (pure True)
    logRef <- newIORef []
    senders <- mapM (wire logRef nodes testNow) nodes
    (slotKey, _) <- sealedRecord "loop"
    let sendOf n = case [s | (t, s) <- zip nodes senders, tnId t == tnId n] of
            (s : _) -> s
            []      -> error "three nodes wired"
        held n = length . filter (\(_, k, _) -> k == slotKey)
            <$> readIORef (ssFailSafes (dhStem (tnState n)))
    pub <- publishPresence (tnState p) ownerSecret capability "payload-loop" testNow (sendOf p)
    a <- assertEq "published through the stem" (Right 1) pub
    -- Y registers its fail-safe once P has handled the record: when both
    -- relays hold one, the path is complete.
    _ <- within 80 ((2 ==) . sum <$> mapM held [r, f])
    ms <- reverse <$> readIORef logRef
    let stems = sortOn (\(_, _, h) -> h) [(from, to, h) | (from, to, StemStore _ _ _ h) <- ms]
        fromP = [m | (from, _, m) <- ms, from == tnId p]
        value = case [v | (from, _, StemStore _ _ v 0) <- ms, from == tnId p] of
            (v : _) -> v
            []      -> BS.empty
        (x, y) = case stems of
            [(_, t0, 0), (_, t1, 1), _] -> (t0, t1)
            _                           -> (NodeId BS.empty, NodeId BS.empty)
        nodeOf i = case [n | n <- nodes, tnId n == i] of
            (n : _) -> n
            []      -> error "a node of the path"
    b <- assertEq "the path: hop 0 from P to X, hop 1 from X to Y, hop 2 from Y back to P"
            True (case stems of
                [(f0, t0, 0), (f1, t1, 1), (f2, t2, 2)] ->
                    f0 == tnId p && f1 == t0 && f2 == t1 && t2 == tnId p
                        && t0 /= tnId p && t1 /= tnId p && t0 /= t1
                _ -> False)
    c <- assertEq "P refused its own record: nothing kept" Nothing
            =<< localLookup (dhStore (tnState p)) slotKey testNow
    d <- assertEq "nothing fanned out or forwarded from P: its one message is the hop-0 StemStore"
            [StemStore (tnId p) slotKey value 0] fromP
    e <- assertEq "no Store before the fail-safes: both relays forwarded" False
            (any (\(_, _, m) -> isStore m) ms)
    f0 <- assertEq "P, X and Y each hold one fail-safe: availability is kept" 3
            =<< sum <$> mapM held [p, r, f]
    admitted <- Map.lookup y <$> readIORef (ssRelayed (dhStem (tnState p)))
    g <- assertEq "and the refusal consumed none of Y's budget at P" Nothing admitted
    -- Y's fail-safe: Y holds nothing, looks the key up, finds nothing and
    -- stores the record at the closest nodes, P and X, with its own sender.
    nY <- runDueFailSafes (tnState (nodeOf y)) (sendOf (nodeOf y)) (testNow + failSafeMaxSeconds)
    h <- assertEq "Y's fail-safe kept the record" 1 nY
    ms2 <- drop (length ms) . reverse <$> readIORef logRef
    i <- assertEq "the Store's P and X receive carry Y's sender, not P's"
            (sort [(y, tnId p), (y, x)]) (sort [(from, to) | (from, to, Store{}) <- ms2])
    j <- assertEq "P holds the record now" (Just value)
            =<< localLookup (dhStore (tnState p)) slotKey testNow
    k <- assertEq "and X" (Just value)
            =<< localLookup (dhStore (tnState (nodeOf x))) slotKey testNow
    -- P's and X's fail-safes find it and store nothing.
    nP <- runDueFailSafes (tnState p) (sendOf p) (testNow + failSafeMaxSeconds)
    nX <- runDueFailSafes (tnState (nodeOf x)) (sendOf (nodeOf x)) (testNow + failSafeMaxSeconds)
    l <- assertEq "P's and X's fail-safes find it and store nothing" (0, 0) (nP, nX)
    pure (a && b && c && d && e && f0 && g && h && i && j && k && l)
