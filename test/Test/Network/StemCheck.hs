-- SPDX-License-Identifier: Apache-2.0
-- | The arrival check of a published record through a stem (D22-07;
-- doc/recovery/NODE-EXCHANGE.md section 4): the publisher asks through the
-- successor that did not take the record and never looks it up itself.
module Test.Network.StemCheck (runTests) where

import Control.Concurrent (threadDelay)
import Control.Monad (forM, forM_, replicateM)
import qualified Data.ByteString as BS
import Data.IORef
import Data.List (nub, sort)
import Data.Maybe (fromMaybe)
import Data.Word (Word8, Word64)
import GHC.Clock (getMonotonicTime)

import Test.Util (assertEq)
import UmbraVox.Network.Dandelion (coinFlip)
import UmbraVox.Network.DHT
    ( DHTState(..), dueChecks, handleMessageWith, newDHTState, publishPresence )
import UmbraVox.Network.DHT.Presence (sealPresence)
import UmbraVox.Network.DHT.Record (encodeRecord)
import UmbraVox.Network.DHT.RoutingTable (insertNode)
import UmbraVox.Network.DHT.RPC (decodeDHTMessage, encodeDHTMessage)
import UmbraVox.Network.DHT.Stem
import UmbraVox.Network.DHT.StemCheck
import UmbraVox.Network.DHT.Types

runTests :: IO Bool
runTests = do
    putStrLn "[StemCheck] Running arrival check tests..."
    results <- sequence
        [ testCodec
        , testDroppingFirstHop
        , testLyingAnswers
        , testLimitsAndExpiry
        , testPublisherInALoop
        , testDelaysDrawnApart
        , testHopCountsAlike
        , testAmplification
        , testUnusableSuccessor
        ]
    putStrLn $ "[StemCheck] " ++ show (length (filter id results)) ++ "/" ++ show (length results) ++ " passed."
    pure (and results)

ownerSecret, capability :: BS.ByteString
ownerSecret = BS.pack [11 .. 42]
capability = BS.replicate 32 0x5C

now0 :: Word64
now0 = 1700000000

-- | A sealed record of the slot at time @at@: key and value.
sealedAt :: Word64 -> IO (BS.ByteString, BS.ByteString)
sealedAt at = do
    r <- sealPresence ownerSecret capability at 3600 "check"
    case r of
        Left e -> ioError (userError (show e))
        Right (key, record) -> pure (key, encodeRecord record)

-- | A node of an in-process network, in a /24 of its own.
data Node = Node { nState :: DHTState, nPub :: BS.ByteString }

nId :: Node -> NodeId
nId = dhSelfId . nState

peerOf :: Node -> IO DHTNode
peerOf n = pure (DHTNode (nId n) (nPub n) ("127.0." ++ show (BS.head (nPub n)) ++ ".1:1") 0 Nothing)

mkNode :: Word8 -> IO Node
mkNode n = do
    st <- newDHTState defaultDHTConfig (BS.replicate 32 n) Nothing
    setStemClock (dhStem st) (pure now0)
    setStemBump (dhStem st) (pure False)
    setCheckPause (ssChecks (dhStem st)) (threadDelay 100000)
    pure (Node st (BS.replicate 32 n))

knows :: Node -> [Node] -> IO ()
knows n = mapM_ (\p -> peerOf p >>= insertNode (dhRoutingTable (nState n)))

type Log = IORef [(NodeId, NodeId, DHTMessage)]
type Send = DHTNode -> DHTMessage -> IO (Maybe DHTMessage)

-- | Give each node a sender that delivers in-process and logs; @lose@
-- names messages that are acknowledged and dropped.
wire :: Log -> [Node] -> (NodeId -> DHTMessage -> IO Bool) -> Node -> IO Send
wire logRef nodes lose from = do
    installStemSender (dhStem (nState from)) send
    pure send
  where
    send target msg = do
        atomicModifyIORef' logRef (\xs -> ((nId from, dhtNodeId target, msg) : xs, ()))
        lost <- lose (nId from) msg
        case [t | t <- nodes, nId t == dhtNodeId target] of
            (to : _) | not lost -> do
                r <- handleMessageWith (nState to) msg (Just (nPub from)) now0
                pure (Just (fromMaybe (Pong (nId to)) r))
            (to : _) -> pure (Just (Pong (nId to)))
            [] -> pure Nothing

logged :: Log -> IO [(NodeId, NodeId, DHTMessage)]
logged = fmap reverse . readIORef

isDirect :: DHTMessage -> Bool
isDirect Store{} = True
isDirect FindValue{} = True
isDirect _ = False

within :: Int -> IO Bool -> IO Bool
within 0 act = act
within n act = act >>= \ok -> if ok then pure True else threadDelay 50000 >> within (n - 1) act

testCodec :: IO Bool
testCodec = do
    let sender = NodeId (BS.replicate 32 1)
        token = BS.replicate checkTokenLen 2
        ask = StemCheck sender token "key" maxCheckHops
        found = StemCheckReply sender token (CheckFound "record")
        all3 = [ask, found, StemCheckReply sender token CheckPending, StemCheckReply sender token CheckMissing]
        bytes = encodeDHTMessage ask
        reply = encodeDHTMessage found
        refused = map decodeDHTMessage
            [ bytes <> "x", BS.init bytes, BS.init bytes <> BS.singleton (fromIntegral maxCheckHops + 1)
            , reply <> "x", BS.init reply
            , encodeDHTMessage (StemCheckReply sender token (CheckFound BS.empty))
            , encodeDHTMessage (StemCheckReply sender token (CheckFound (BS.replicate 2049 1))) ]
    a <- assertEq "round trips" (map Just all3) (map (decodeDHTMessage . encodeDHTMessage) all3)
    b <- assertEq "type bytes" (0x0F, 0x10) (BS.head bytes, BS.head reply)
    c <- assertEq "out of bounds refused" (replicate (length refused) Nothing) refused
    pure (a && b && c)

-- | The first successor acknowledges the record and drops it.  The check
-- through the other finds nothing; the record goes through that other once,
-- and the check through the first then finds it.  The publisher sends no
-- 'Store' and no 'FindValue'.
testDroppingFirstHop :: IO Bool
testDroppingFirstHop = do
    nodes@[p, a, b, c] <- mapM mkNode [1, 2, 3, 4]
    knows p [a, b, c]
    knows a [c, b]
    knows b [c, a]
    forM_ [a, b] $ \n -> do
        setStemCoin (dhStem (nState n)) (pure True)
        setCheckCoin (ssChecks (dhStem (nState n))) (pure True)
    pa <- peerOf a
    pb <- peerOf b
    writeIORef (ssEpochStart (dhStem (nState p))) now0
    writeIORef (ssSuccessors (dhStem (nState p))) [pa, pb]
    logRef <- newIORef []
    first <- newIORef True
    let dropFirst from StemStore{} | from == nId p = atomicModifyIORef' first (\f -> (False, f))
        dropFirst _ _ = pure False
    senders <- mapM (wire logRef nodes dropFirst) nodes
    sendP <- case senders of
        (s : _) -> pure s
        [] -> ioError (userError "no node wired")
    r <- publishPresence (nState p) ownerSecret capability "check" now0 sendP
    x <- assertEq "published" (Right 1) r
    let round_ = dueChecks (nState p) sendP (now0 + ownCheckMaxSeconds) >>= sequence_
    round_
    ms1 <- logged logRef
    let stemmedTo = [to | (from, to, StemStore{}) <- ms1, from == nId p]
        askedOf = [to | (from, to, StemCheck{}) <- ms1, from == nId p]
    y <- assertEq "the record went twice, to the two successors" (sort [nId a, nId b]) (sort stemmedTo)
    z <- assertEq "the first check asked the one that did not take it"
        (drop 1 stemmedTo) (take 1 (nub askedOf))
    threadDelay 500000
    round_
    ms2 <- logged logRef
    w <- assertEq "the second check asked the first successor" (take 1 stemmedTo)
        (drop 1 (nub [to | (from, to, StemCheck{}) <- ms2, from == nId p]))
    v <- assertEq "confirmed: nothing held" Nothing =<< publicationHold (dhStem (nState p))
    u <- assertEq "the publisher stored and looked up nothing" 0
        (length [() | (from, _, m) <- ms2, from == nId p, isDirect m])
    pure (x && y && z && w && v && u)

-- | A publisher of three networks whose peers take records and answer every
-- check with @answer@.
liar :: (Int -> CheckAnswer) -> IO (DHTState, Log, IO ())
liar answer = do
    p <- mkNode 1
    peers <- mapM mkNode [2, 3, 4]
    knows p peers
    logRef <- newIORef []
    count <- newIORef (0 :: Int)
    let send target msg = do
            atomicModifyIORef' logRef (\xs -> ((nId p, dhtNodeId target, msg) : xs, ()))
            case msg of
                StemCheck _ token _ _ -> do
                    n <- atomicModifyIORef' count (\n -> (n + 1, n))
                    pure (Just (StemCheckReply (dhtNodeId target) token (answer n)))
                _ -> pure (Just (Pong (dhtNodeId target)))
    installStemSender (dhStem (nState p)) send
    _ <- publishPresence (nState p) ownerSecret capability "check" now0 send
    pure (nState p, logRef, dueChecks (nState p) send (now0 + ownCheckMaxSeconds) >>= sequence_)

-- | "Missing", "found" with nothing genuine and a replayed older record are
-- all alike: one more sending, then reported, and no third round.
testLyingAnswers :: IO Bool
testLyingAnswers = do
    (_, older) <- sealedAt (now0 - 60)
    rs <- forM [("not found", CheckMissing), ("found, not a record", CheckFound "lie"),
                ("an older record replayed", CheckFound older)] $ \(label, lie) -> do
        (st, logRef, round_) <- liar (const lie)
        replicateM 3 round_ >> pure ()
        ms <- logged logRef
        let n f = length (filter (\(_, _, m) -> f m) ms)
        a <- assertEq (label ++ ": two sendings, two checks, no direct traffic") (2, 2, 0)
            ( n (\m -> case m of StemStore{} -> True; _ -> False)
            , n (\m -> case m of StemCheck{} -> True; _ -> False), n isDirect )
        b <- assertEq (label ++ ": reported") (Just HoldUnconfirmed) =<< publicationHold (dhStem st)
        pure (a && b)
    (stOk, _, roundOk) <- liar (const CheckMissing)
    p <- publicationHold (dhStem stOk)
    c <- assertEq "nothing is held before the check" Nothing p
    roundOk
    pure (and rs && c)

testLimitsAndExpiry :: IO Bool
testLimitsAndExpiry = do
    cs <- newCheckState
    let who n = NodeId (BS.replicate 32 n)
        token :: Int -> BS.ByteString
        token n = BS.pack [fromIntegral (n `div` 256), fromIntegral (n `mod` 256)]
        open s n = openCheck cs (who s) (token n) "k" now0
        new = OpenNew (now0 + checkEntrySeconds)
    pending <- mapM (open 1) [1 .. maxChecksPerSender]
    a <- assertEq "unanswered checks of one sender taken up to its cap" True (all (== new) pending)
    b <- assertEq "one more refused" OpenRefused =<< open 1 999
    c <- assertEq "another sender is still served" new =<< open 2 1
    finishCheck cs (who 1) (token 1) (now0 + checkEntrySeconds) CheckMissing
    g <- assertEq "an answered one frees a place" new =<< open 1 999
    -- C3: polls do not extend; another sender's same token is its own entry.
    d <- assertEq "a poll" (OpenKnown CheckPending) =<< openCheck cs (who 2) (token 1) "k" (now0 + 44)
    e <- assertEq "another key learns nothing" (OpenKnown CheckMissing)
        =<< openCheck cs (who 2) (token 1) "other" (now0 + 1)
    f <- assertEq "gone 45 s after the first request, whatever was polled"
        (OpenNew (now0 + 45 + checkEntrySeconds)) =<< openCheck cs (who 2) (token 1) "k" (now0 + 45)
    cs2 <- newCheckState
    budget <- forM [1 .. checkBudget + 1] $ \n -> do
        r <- openCheck cs2 (who 3) (token n) "k" now0
        finishCheck cs2 (who 3) (token n) (now0 + checkEntrySeconds) CheckMissing
        pure (r == OpenRefused)
    h <- assertEq "the budget of new checks in a minute" (replicate checkBudget False ++ [True]) budget
    cs3 <- newCheckState
    full <- forM [1 .. maxCheckEntries + 1] $ \n ->
        openCheck cs3 (who (fromIntegral (n `div` maxChecksPerSender))) (token n) "k" now0
    i <- assertEq "the table's cap" [OpenRefused] (drop maxCheckEntries full)
    pure (a && b && c && d && e && f && g && h && i)

-- | A check for a key of the node's own: answered pending like by a relay,
-- forwarded no sooner than the jitter, never looked up, even when the coin
-- says to look up and the node has no successor to forward to.
testPublisherInALoop :: IO Bool
testPublisherInALoop = do
    (key, _) <- sealedAt now0
    p <- mkNode 1
    q <- mkNode 2
    peers <- mapM mkNode [3, 4, 5]
    knows p peers
    _ <- publishPresence (nState p) ownerSecret capability "check" now0 (\_ _ -> pure Nothing)
    setCheckCoin (ssChecks (dhStem (nState p))) (pure True)
    stamps <- newIORef []
    installStemSender (dhStem (nState p)) $ \target m -> do
        t <- getMonotonicTime
        atomicModifyIORef' stamps (\xs -> ((t, m) : xs, ()))
        pure (Just (Pong (dhtNodeId target)))
    let token = BS.replicate checkTokenLen 7
        ask = handleMessageWith (nState p) (StemCheck (nId q) token key 0) (Just (nPub q)) now0
    started <- getMonotonicTime
    r <- ask
    a <- assertEq "answered pending, like a relay"
        (Just (StemCheckReply (nId p) token CheckPending)) r
    threadDelay 800000
    got <- reverse <$> readIORef stamps
    b <- assertEq "it forwards (the coin ignored) and looks nothing up" (True, False)
        (any (isCheck . snd) got, any (isDirect . snd) got)
    c <- assertEq "after the jitter" True (all (\(t, _) -> t - started >= 0.05) got)
    d <- assertEq "still pending: no answer from here"
        (Just (StemCheckReply (nId p) token CheckPending)) =<< ask
    pure (a && b && c && d)

isCheck :: DHTMessage -> Bool
isCheck StemCheck{} = True
isCheck _ = False

-- | Each record of a round draws its own delay between 20 and 45 s.
testDelaysDrawnApart :: IO Bool
testDelaysDrawnApart = do
    cs <- newCheckState
    node <- mkNode 9 >>= peerOf
    forM_ [1 .. 100 :: Int] $ \_ -> addOwnCheck cs now0 "k" "v" node False
    early <- dueOwnChecks cs (now0 + ownCheckMinSeconds - 1)
    due <- dueOwnChecks cs (now0 + ownCheckMaxSeconds)
    let times = map ocDue due
    a <- assertEq "none before 20 s, all by 45 s" (0, 100) (length early, length due)
    b <- assertEq "spread over many seconds" True (length (nub times) > 10)
    pure (a && b)

-- | C1: the publisher's check and a relay's are the same frame, and each
-- may claim 0 or 1.
testHopCountsAlike :: IO Bool
testHopCountsAlike = do
    (key, _) <- sealedAt now0
    -- The publisher's checks.
    pubs <- forM [1 .. 100 :: Int] $ \_ -> do
        (st, logRef, round_) <- liar (const CheckMissing)
        setStemBump (dhStem st) (coinFlip stemHopBumpProbability)
        round_
        ms <- logged logRef
        pure [m | (_, _, m@StemCheck{}) <- ms]
    -- A relay's, for a check that claims 0.
    r <- mkNode 1
    peers <- mapM mkNode [2, 3, 4]
    knows r peers
    setStemBump (dhStem (nState r)) (coinFlip stemHopBumpProbability)
    setCheckCoin (ssChecks (dhStem (nState r))) (pure False)
    out <- newIORef []
    installStemSender (dhStem (nState r)) $ \target m -> do
        atomicModifyIORef' out (\xs -> (m : xs, ()))
        pure (Just (Pong (dhtNodeId target)))
    forM_ [101 .. 200] $ \n -> do
        s <- mkNode n
        handleMessageWith (nState r) (StemCheck (nId s) (BS.replicate checkTokenLen n) key 0)
            (Just (nPub s)) now0
    threadDelay 900000
    relayed <- filter isCheck <$> readIORef out
    let hops m = case m of StemCheck _ _ _ h -> h; _ -> -1
        lens = nub . map (BS.length . encodeDHTMessage)
        fromPub = concat pubs
    a <- assertEq "the publisher claims 0 or 1" [0, 1] (sort (nub (map hops fromPub)))
    b <- assertEq "a relay sends 0 or 1 on from 0" [0, 1] (sort (nub (map hops relayed)))
    c <- assertEq "same size" (lens relayed) (lens fromPub)
    pure (a && b && c)

-- | One request makes one forward chain: polls start nothing, the successor
-- is polled a bounded number of times, and at the hop limit nothing is
-- forwarded.
testAmplification :: IO Bool
testAmplification = do
    (key, _) <- sealedAt now0
    r <- mkNode 1
    s <- mkNode 2
    peers <- mapM mkNode [3, 4, 5]
    knows r peers
    setCheckCoin (ssChecks (dhStem (nState r))) (pure False)
    setCheckPause (ssChecks (dhStem (nState r))) (pure ())
    out <- newIORef []
    installStemSender (dhStem (nState r)) $ \target m -> do
        atomicModifyIORef' out (\xs -> (m : xs, ()))
        pure . Just $ case m of
            StemCheck _ t _ _ -> StemCheckReply (dhtNodeId target) t CheckPending
            _ -> Pong (dhtNodeId target)
    let ask t h = handleMessageWith (nState r) (StemCheck (nId s) t key h) (Just (nPub s)) now0
        tokenA = BS.replicate checkTokenLen 1
    replicateM 10 (ask tokenA 0) >> pure ()
    threadDelay 900000
    sentOn <- filter isCheck <$> readIORef out
    a <- assertEq "ten requests of one check: one token onward"
        1 (length (nub [t | StemCheck _ t _ _ <- sentOn]))
    b <- assertEq "the successor asked once and polled 45 times at most" True (length sentOn <= 46)
    writeIORef out []
    _ <- ask (BS.replicate checkTokenLen 2) maxCheckHops
    _ <- within 20 (any isDirect <$> readIORef out)
    threadDelay 600000
    atLimit <- readIORef out
    c <- assertEq "at the hop limit: looked up, not forwarded" (False, True)
        (any isCheck atLimit, any isDirect atLimit)
    d <- assertEq "past the limit and without authentication: not answered" (Nothing, Nothing)
        =<< ((,) <$> ask tokenA (maxCheckHops + 1)
                 <*> handleMessageWith (nState r) (StemCheck (nId s) tokenA key 0) Nothing now0)
    pure (a && b && c && d)

-- | A successor that does not know the request (an older node): the relay
-- looks up itself and answers with what it finds.
testUnusableSuccessor :: IO Bool
testUnusableSuccessor = do
    (key, value) <- sealedAt now0
    r <- mkNode 1
    s <- mkNode 2
    peers <- mapM mkNode [3, 4, 5]
    knows r peers
    setCheckCoin (ssChecks (dhStem (nState r))) (pure False)
    installStemSender (dhStem (nState r)) $ \target m ->
        pure . Just $ case m of
            FindValue{} -> FindValueReply (dhtNodeId target) (Right value)
            _ -> Pong (dhtNodeId target)
    let token = BS.replicate checkTokenLen 3
        ask = handleMessageWith (nState r) (StemCheck (nId s) token key 0) (Just (nPub s)) now0
        want = Just (StemCheckReply (nId r) token (CheckFound value))
    _ <- ask
    _ <- within 30 ((== want) <$> ask)
    assertEq "found by the relay's own lookup" want =<< ask
