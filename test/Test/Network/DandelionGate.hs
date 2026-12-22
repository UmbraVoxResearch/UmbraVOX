-- SPDX-License-Identifier: Apache-2.0
-- | The gate of the Dandelion++ publication (N2, owner decisions of
-- 2026-12-17 and 2026-12-22; part of the @dandelion@ suite): a record is
-- published only through a stem over nodes of at least three distinct
-- networks, the two stem successors are of different networks, and the
-- publisher never stores its own record from its own address: not with too
-- few networks, not when the successors are silent, not with a full
-- fail-safe list and not from its fail-safe (UAT-18).
module Test.Network.DandelionGate (runGateTests) where

import Control.Monad (forM, forM_)
import qualified Data.ByteString as BS
import Data.IORef
import Data.List (nub)
import Data.Word (Word8, Word64)

import Test.Util (assertEq)
import UmbraVox.Identity.Pin (InvEndpoint(..))
import UmbraVox.Network.CardReach (publishCardReach)
import UmbraVox.Network.DHT
    ( DHTState(..), defaultPresenceTTL, newDHTState, publicationRetryDue
    , dueChecks, publishPresence, runDueFailSafes )
import UmbraVox.Network.DHT.Presence
    ( SlotKeys(..), deriveSlotKeys, presenceEpoch, sealPresence )
import UmbraVox.Network.DHT.Record
    ( SignedRecord(..), decodeRecord, encodeRecord, signRecord )
import UmbraVox.Network.DHT.RoutingTable (insertNode, removeNode)
import UmbraVox.Network.DHT.Stem
import UmbraVox.Network.DHT.StemCheck
import UmbraVox.Network.DHT.Store (localLookup)
import UmbraVox.Network.DHT.Types
import UmbraVox.Network.PresenceHint (PresenceHint(..))

runGateTests :: IO [Bool]
runGateTests = sequence
    [ testTooFewNetworks
    , testSybilOneNetwork
    , testSilentSuccessors
    , testFullFailSafeList
    , testOwnCheckNeverStores
    , testNetworksLost
    , testNetworksReturn
    , testForgedLaterRecordRelayed
    , testForgedLaterRecordOwn
    , testOneEarlyRetryUnconfirmed
    ]

owner :: BS.ByteString
owner = BS.pack [9 .. 40]

slotCap :: BS.ByteString
slotCap = BS.replicate 32 0x6B

now0 :: Word64
now0 = 1700000000

-- | Host @h@ of the network 10.@net@.0.0/24, as a dialable entry.
nodeAt :: Word8 -> Word8 -> IO DHTNode
nodeAt net h = do
    let key = BS.pack [net, h] <> BS.replicate 30 0x11
    nid <- deriveNodeId key
    pure (DHTNode nid key ("10." ++ show net ++ ".0." ++ show h ++ ":1") 0 Nothing)

netOf :: DHTNode -> String
netOf = takeWhile (/= ':') . reverse . dropWhile (/= '.') . reverse . dhtAddress

-- | A publisher that knows @nodes@, and everything its sender is asked
-- (newest first).  @answer@ decides what each message gets back.
publisher :: [DHTNode] -> (DHTMessage -> Maybe DHTMessage)
          -> IO (DHTState, IORef [DHTMessage], DHTNode -> DHTMessage -> IO (Maybe DHTMessage))
publisher nodes answer = do
    st <- newDHTState defaultDHTConfig (BS.replicate 32 0xEE) Nothing
    setStemClock (dhStem st) (pure now0)
    mapM_ (insertNode (dhRoutingTable st)) nodes
    logRef <- newIORef []
    let send _ msg = modifyIORef' logRef (msg :) >> pure (answer msg)
    installStemSender (dhStem st) send
    pure (st, logRef, send)

-- | Every peer takes what it is sent and finds nothing.
takes :: DHTMessage -> Maybe DHTMessage
takes (FindValue _ _) = Just (FindValueReply (NodeId (BS.replicate 32 0)) (Left []))
takes _ = Just (Pong (NodeId (BS.replicate 32 0)))

stores :: [DHTMessage] -> Int
stores ms = length [() | Store{} <- ms]

stems :: [DHTMessage] -> [(BS.ByteString, BS.ByteString)]
stems ms = [(k, v) | StemStore _ k v _ <- ms]

publish :: DHTState -> (DHTNode -> DHTMessage -> IO (Maybe DHTMessage)) -> IO String
publish st send = show <$> publishPresence st owner slotCap "gate" now0 send

-- | Nothing was sent and nothing kept: the publication waits.
waits :: String -> [DHTNode] -> IO Bool
waits label nodes = do
    (st, logRef, send) <- publisher nodes takes
    r <- publish st send
    msgs <- readIORef logRef
    due <- dueOwnChecks (ssChecks (dhStem st)) (now0 + 1000)
    assertEq (label ++ ": deferred, nothing sent, no arrival check")
        ("Right 0", 0, 0) (r, length msgs, length due)

testTooFewNetworks :: IO Bool
testTooFewNetworks = do
    a1 <- nodeAt 1 1
    a2 <- nodeAt 1 2
    b1 <- nodeAt 2 1
    a <- waits "no node at all" []
    b <- waits "one node" [a1]
    c <- waits "two networks" [a1, a2, b1]
    -- A card's record goes through the same gate.
    (st, logRef, send) <- publisher [a1, b1] takes
    card <- publishCardReach st owner (BS.replicate 16 3) (BS.replicate 32 4)
        [DirectHint (InvEndpoint "192.0.2.1" 7853)] now0 send
    d <- readIORef logRef >>= \msgs ->
        assertEq "a card reach record waits too" ("Right 0", 0) (show card, length msgs)
    pure (a && b && c && d)

testSybilOneNetwork :: IO Bool
testSybilOneNetwork = do
    flood <- mapM (nodeAt 9) [1 .. 20]
    h1 <- nodeAt 1 1
    h2 <- nodeAt 2 1
    a <- waits "20 nodes of one network and one other" (h1 : flood)
    picks <- forM [1 .. 40 :: Int] $ \_ -> do
        ss <- newStemState
        stemSuccessors ss (flood ++ [h1, h2]) now0
    b <- assertEq "the two successors are always of different networks, 40 times"
        (replicate 40 2) (map (length . nub . map netOf) picks)
    pure (a && b)

-- | Three networks of one node each.
three :: IO [DHTNode]
three = mapM (`nodeAt` 1) [1, 2, 3]

testSilentSuccessors :: IO Bool
testSilentSuccessors = do
    nodes <- three
    (st, logRef, send) <- publisher nodes (const Nothing)
    r <- publish st send
    msgs <- readIORef logRef
    kept <- mapM (\(k, _) -> localLookup (dhStore st) k now0) (stems msgs)
    due <- dueOwnChecks (ssChecks (dhStem st)) (now0 + 1000)
    assertEq "both successors silent: deferred, two StemStores, no Store, nothing kept"
        ("Right 0", 2, 0, [Nothing, Nothing], 0)
        (r, length (stems msgs), stores msgs, kept, length due)

testFullFailSafeList :: IO Bool
testFullFailSafeList = do
    nodes <- three
    node <- nodeAt 4 1
    (st, logRef, send) <- publisher nodes takes
    forM_ [1 .. maxOwnChecks] $ \_ ->
        addOwnCheck (ssChecks (dhStem st)) now0 (BS.replicate 32 1) "filler" node False
    r <- publish st send
    msgs <- readIORef logRef
    a <- assertEq "a full list of own checks: deferred, nothing sent" ("Right 0", 0) (r, length msgs)
    -- Relayed records have their own places (D22-26): all taken, the
    -- node's own record still goes.
    (st2, _, send2) <- publisher nodes takes
    forM_ [1 .. maxFailSafes] $ \_ ->
        addFailSafe (dhStem st2) (BS.replicate 32 1) "filler" now0
    b <- assertEq "256 relayed records waiting hold no publication back" "Right 1" =<< publish st2 send2
    pure (a && b)

testOwnCheckNeverStores :: IO Bool
testOwnCheckNeverStores = do
    nodes <- three
    (st, logRef, send) <- publisher nodes takes
    r <- publish st send
    a <- assertEq "stemmed" "Right 1" r
    runChecks st send (now0 + 1000)
    msgs <- readIORef logRef
    kept <- mapM (\(k, _) -> localLookup (dhStore st) k now0) (stems msgs)
    b <- assertEq "not confirmed: this node stores and looks up nothing"
        (0, 0, True) (stores msgs, length [() | FindValue{} <- msgs], all (== Nothing) kept)
    pure (a && b)

-- | Run the own arrival checks due by @now@, one after the other.
runChecks :: DHTState -> (DHTNode -> DHTMessage -> IO (Maybe DHTMessage)) -> Word64 -> IO ()
runChecks st send now = dueChecks st send now >>= sequence_

testNetworksLost :: IO Bool
testNetworksLost = do
    nodes <- three
    (st, logRef, send) <- publisher nodes takes
    r1 <- publish st send
    a <- assertEq "three networks: stemmed" "Right 1" r1
    mapM_ (removeNode (dhRoutingTable st) . dhtNodeId) (drop 1 nodes)
    writeIORef logRef []
    r2 <- publish st send
    msgs <- readIORef logRef
    b <- assertEq "two networks lost in the same epoch: deferred, nothing sent"
        ("Right 0", 0) (r2, length msgs)
    pure (a && b)

testNetworksReturn :: IO Bool
testNetworksReturn = do
    nodes <- three
    (st, logRef, send) <- publisher (take 1 nodes) takes
    r1 <- publish st send
    a <- assertEq "one network: deferred" "Right 0" r1
    mapM_ (insertNode (dhRoutingTable st)) (drop 1 nodes)
    r2 <- publish st send
    msgs <- readIORef logRef
    sucs <- stemSuccessors (dhStem st) nodes now0
    b <- assertEq "the networks return: stemmed in the same epoch"
        ("Right 1", 1) (r2, length (stems msgs))
    c <- assertEq "with two successors of different networks"
        2 (length (nub (map netOf sucs)))
    pure (a && b && c)

-- | The record of the slot sealed at time @at@: its key and value.
sealed :: Word64 -> IO (BS.ByteString, BS.ByteString)
sealed at = do
    r <- sealPresence owner slotCap at defaultPresenceTTL "gate"
    case r of
        Left e -> ioError (userError (show e))
        Right (key, record) -> pure (key, encodeRecord record)

-- | What a storing node can make of a record it holds: the same owner, a
-- later timestamp, and no valid signature.
forgedLater :: BS.ByteString -> BS.ByteString
forgedLater value = case decodeRecord value of
    Left e -> error (show e)
    Right r -> encodeRecord r
        { srTimestamp = srTimestamp r + 1, srSignature = BS.replicate 64 0 }

-- | Every peer takes what it is sent, and answers a lookup and an arrival
-- check with @v@.
finds :: BS.ByteString -> DHTMessage -> Maybe DHTMessage
finds v (FindValue _ _) = Just (FindValueReply (NodeId (BS.replicate 32 0)) (Right v))
finds v (StemCheck _ token _ _) =
    Just (StemCheckReply (NodeId (BS.replicate 32 0)) token (CheckFound v))
finds _ msg = takes msg

-- | A relayed record's fail-safe whose lookup answers with @found@: how
-- many records it stored.
relayedSettles :: BS.ByteString -> BS.ByteString -> BS.ByteString -> IO Int
relayedSettles key value found = do
    nodes <- three
    (st, _, send) <- publisher nodes (finds found)
    _ <- addFailSafe (dhStem st) key value now0
    runDueFailSafes st send (now0 + 1000)

testForgedLaterRecordRelayed :: IO Bool
testForgedLaterRecordRelayed = do
    (key, value) <- sealed now0
    (_, later) <- sealed (now0 + 1)
    -- Signed with the slot's own key, so only the namespace differs.
    seed <- maybe (ioError (userError "no slot keys")) (pure . skSignSeed)
        =<< deriveSlotKeys slotCap (presenceEpoch (now0 + 1))
    other <- either (error . show) encodeRecord <$>
        signRecord "uv-other-v1" seed (now0 + 1) (now0 + 1 + defaultPresenceTTL) "x"
    a <- assertEq "relayed: a forged later record does not stop the fail-safe" 1
        =<< relayedSettles key value (forgedLater value)
    b <- assertEq "relayed: a later record of another namespace does not either" 1
        =<< relayedSettles key value other
    c <- assertEq "relayed: a signed later record of the owner is left alone" 0
        =<< relayedSettles key value later
    pure (a && b && c)

-- | What the publisher says after its arrival check was answered with what
-- @found@ makes of the record it sent.
ownSettles :: (BS.ByteString -> IO BS.ByteString) -> IO (Maybe PublishHold, Int)
ownSettles found = do
    nodes <- three
    (st, logRef, send) <- publisher nodes takes
    _ <- publish st send
    sent <- readIORef logRef
    value <- case stems sent of
        ((_, v) : _) -> found v
        [] -> ioError (userError "nothing stemmed")
    writeIORef logRef []
    let lookingUp _ msg = modifyIORef' logRef (msg :) >> pure (finds value msg)
    -- Both rounds: the first answer that fails sends the record again.
    runChecks st lookingUp (now0 + 1000)
    runChecks st lookingUp (now0 + 1000)
    hold <- publicationHold (dhStem st)
    stored <- stores <$> readIORef logRef
    pure (hold, stored)

testForgedLaterRecordOwn :: IO Bool
testForgedLaterRecordOwn = do
    a <- assertEq "own: a forged later record is reported as not confirmed"
        (Just HoldUnconfirmed, 0) =<< ownSettles (pure . forgedLater)
    b <- assertEq "own: a signed later record of this node confirms"
        (Nothing, 0) =<< ownSettles (const (snd <$> sealed (now0 + 1)))
    pure (a && b)

-- | An unconfirmed record buys one early round per announce period (900 s
-- here); the other holds are tried at every maintenance round.
testOneEarlyRetryUnconfirmed :: IO Bool
testOneEarlyRetryUnconfirmed = do
    nodes <- three
    (st, _, _) <- publisher nodes takes
    clock <- newIORef now0
    setStemClock (dhStem st) (readIORef clock)
    let due = retryDue st
        roundWith holds = do
            beginPublishRound (dhStem st)
            mapM_ (\(k, why) -> noteHold (dhStem st) (BS.replicate 32 k) why) holds
        at t = writeIORef clock t
    roundWith [(1, HoldUnconfirmed)]
    a <- assertEq "unconfirmed: one early retry" True =<< due
    at (now0 + 60)
    b <- assertEq "not a second one at the next tick" False =<< due
    roundWith [(1, HoldUnconfirmed)]
    at (now0 + 120)
    c <- assertEq "nor after the round it caused held it again" False =<< due
    at (now0 + 900)
    d <- assertEq "one again in the next period" True =<< due
    e <- assertEq "and only one" False =<< due
    roundWith [(1, HoldUnconfirmed), (2, HoldSilent)]
    f <- assertEq "with a silent one beside it: at every tick" [True, True]
        =<< sequence [due, due]
    at (now0 + 1800)
    g <- assertEq "which does not use up the period's early retry" True =<< due
    roundWith [(1, HoldUnconfirmed)]
    h <- assertEq "so it is still there for the unconfirmed one alone" [True, False]
        =<< sequence [due, due]
    rest <- forM [HoldNetworks, HoldSilent, HoldBusy] $ \why -> do
        roundWith [(1, why)]
        sequence [due, due]
    i <- assertEq "the other holds: at every tick" (replicate 3 [True, True]) rest
    pure (a && b && c && d && e && f && g && h && i)

retryDue :: DHTState -> IO Bool
retryDue = publicationRetryDue 900
