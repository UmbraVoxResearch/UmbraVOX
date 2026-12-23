-- SPDX-License-Identifier: Apache-2.0
-- | Dandelion++ for the publication of presence records: the stem graph,
-- the fail-safes and the relay limit (owner decision 2026-12-17;
-- doc/recovery/NODE-EXCHANGE.md section 4).
--
-- The node that stores a presence record would otherwise see the address
-- of the publisher.  With a stem the publisher sends its record as a
-- 'StemStore' to one of two stem successors of the epoch; a node that
-- receives one forwards it to the successor mapped from the sender, or
-- fluffs it (keeps it and stores it at the closest nodes) with probability
-- 'stemFluffProbability', at 'maxStemHops', or when no node is dialable.
-- The record itself is encrypted (presence v2) and its key rotates every
-- epoch, so a stem node learns only that some node published a record.
--
-- This module holds the state and the decisions; what a node does with a
-- record ("UmbraVox.Network.DHT": relaying, fluffing, publishing, running
-- the fail-safes) is there, next to the store and the routing table.
--
-- * Stem graph: every 'stemEpochSeconds' the node picks
--   'stemSuccessorCount' dialable nodes of different networks
--   ("UmbraVox.Network.DHT.Netgroup"; a network is drawn first, then a
--   node in it, so many nodes of one network weigh as one); each incoming
--   stem neighbour is mapped to one of them for the epoch, so a path does
--   not change inside an epoch.  The rotation and the mapping draws run
--   under one lock ('ssLock'), so a mapping is never drawn against the
--   successors of an epoch that has just ended, and two rotations cannot
--   interleave.  Each of the node's own records goes to either of them,
--   chosen per record ('ownOrder': Dandelion++ chooses per transaction,
--   so no successor can count on carrying them all), to the other when
--   that one does not acknowledge.
-- * Fail-safe: a node keeps the record with a timer drawn in the
--   fail-safe window from the moment its successor acknowledged it
--   ('stemNow', the stem's clock); when the timer ends and this very
--   record is not found under its key, a node that relayed it stores it
--   itself, so a stem node further on that drops records does not hide a
--   user; the publisher only reports it as not confirmed (N2).  The timer
--   does not start when the record is sent: a successor that is gone
--   holds the send for the transport's connect and exchange timeouts,
--   longer than the window, and a timer started at the send would end
--   while the record was still on its way (review of A5 part 4, B2).
--   A node whose successor does not acknowledge fluffs instead and
--   registers nothing.  The fail-safes of one record owner settle oldest
--   record first ('dueFailSafes'): the replay window refuses a record
--   older than the last one kept of its owner, so a newer record settling
--   first would make every node refuse the older one.  The check is a
--   lookup from the node's own address, so the closest nodes, the
--   storers, see one from every relay of the path that does not hold the
--   record (threat model A69).  The publisher does not look up: it asks
--   through its other successor ("UmbraVox.Network.DHT.StemCheck",
--   D22-07).
-- * The gate (N2): a node publishes its own record only through a stem,
--   and only while its dialable nodes are of at least 'minStemNetworks'
--   networks other than its own ('stemCandidates', L22-01).  Otherwise, and when no successor acknowledges or the
--   fail-safe list is full, the record is held back ('PublishHold') and
--   the user is told; it is never stored from the node's own address.
-- * Limits: a sender may bring at most 'publishBudget' records through
--   this node per 'relayWindowSeconds', whatever hop count it claims (the
--   hop count of a 'StemStore' is the sender's claim and selects nothing:
--   review of A5 part 4, B1); nothing is routed past it.
--   'maxRelaySenders' senders are remembered, and a sender not among them
--   is refused while the table is full (threat model A69, residual).
module UmbraVox.Network.DHT.Stem
    ( -- * Parameters
      stemEpochSeconds
    , stemSuccessorCount
    , stemFluffProbability
    , failSafeMinSeconds
    , failSafeMaxSeconds
    , maxFailSafes
    , stemHopBumpProbability
    , publishBudget
    , relayWindowSeconds
    , maxRelaySenders
    , minStemNetworks
      -- * The gate (N2)
    , enoughNetworks
    , networkCount
    , setConnectedSource
    , setVerifiedSource
    , noteOwnAddress
    , setDeclaredAddresses
    , ownNetworks
    , PublishHold(..)
    , publishHoldText
    , beginPublishRound
    , noteSent
    , noteHold
    , publicationHold
    , takeHoldChange
    , claimEarlyRetry
      -- * Publication through the user's relay (D22-08)
    , setRelayFallback
    , viaRelay
    , noteClientRecord
    , isClientRecord
    , maxClientRecords
    , clientRecordSeconds
    , admitSource
    , sweepRelayClients
    , relayClientCounts
    , installedSender
      -- * State
    , StemState(..)
    , newStemState
    , setStemCoin
    , setStemClock
    , setStemBump
    , bumpHops
    , checkerFor
    , installStemSender
      -- * The stem graph
    , dialableNodes
    , netgroupOfNode
    , rotateIfDue
    , stemSuccessors
    , successorFor
    , ownOrder
    , shouldFluff
      -- * Fail-safes
    , stemNow
    , addFailSafe
    , failSafesRoom
    , dueFailSafes
      -- * Limits
    , admitRelay
      -- * Counts
    , countStemmed
    , countDeferred
    , stemCounts
    ) where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Monad (filterM, forM_)
import qualified Data.ByteString as BS
import Data.IORef
import Data.List (partition, sortOn)
import qualified Data.Map.Strict as Map
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Maybe (catMaybes)
import Data.Word (Word64)

import UmbraVox.Network.Dandelion (coinFlip, uniformIndex)
import UmbraVox.Network.DHT.Lookup (SendRPC)
import UmbraVox.Network.DHT.Netgroup
    ( Netgroup, isPrivateNetgroup, netgroupOfAddress, netgroupOfHost )
import UmbraVox.Network.DHT.NodeExchange (addressHost, isDialable, randomSample)
import UmbraVox.Network.DHT.Record (SignedRecord(..), decodeRecord)
import UmbraVox.Network.DHT.RoutingTable (RoutingTable(..))
import UmbraVox.Network.DHT.StemCheck (CheckState, admitWithin, checksStopped, newCheckState)
import UmbraVox.Network.DHT.Types (DHTNode(..), KBucket(..), NodeId(..))

------------------------------------------------------------------------
-- Parameters
------------------------------------------------------------------------

-- | Epoch length: the stem successors are picked again after this many
-- seconds (the Dandelion epoch).
stemEpochSeconds :: Word64
stemEpochSeconds = 600

-- | Stem successors picked per epoch (Dandelion++: two, so a path can
-- avoid going back to where it came from).
stemSuccessorCount :: Int
stemSuccessorCount = 2

-- | Probability that a node receiving a 'StemStore' fluffs it instead of
-- forwarding it.
stemFluffProbability :: Double
stemFluffProbability = 0.1

-- | Shortest fail-safe timer, in seconds from the moment the successor
-- acknowledged the record (a stem hop waits 50-500 ms, at most
-- 'maxStemHops' of them, and each hop's round trip is bounded).
failSafeMinSeconds :: Word64
failSafeMinSeconds = 8

-- | Longest fail-safe timer, in seconds.
failSafeMaxSeconds :: Word64
failSafeMaxSeconds = 14

-- | Records whose fail-safe timer runs at once per node; past it, a
-- record is stored at once instead of being waited for.
maxFailSafes :: Int
maxFailSafes = 256

-- | Probability that a node passing a record or a check on raises its hop
-- count.  The publisher starts from a count drawn the same way (0, raised
-- with this probability), so that it sends no value a relay does not send:
-- a count of 0 used to be the publisher's alone.  Kept small, so most
-- relays of a 0 send 0 on; the lookup and fluff coins end a path, the
-- counts only cut a loop off.
stemHopBumpProbability :: Double
stemHopBumpProbability = 0.1

-- | Records a sender may bring through this node per window, at any hop:
-- a publication round is one record per contact, a second apart, so at
-- most 'relayWindowSeconds' records of a round fall in one window; twice
-- that leaves room for a round run twice.  One budget for every hop: the
-- hop count of a 'StemStore' is the sender's claim, so a budget selected
-- by it would bind honest relays only (review of A5 part 4, B1).  The
-- transport's per-connection caps bound a sender as well.
publishBudget :: Int
publishBudget = 120

-- | The window of the relay limit, in seconds.
relayWindowSeconds :: Word64
relayWindowSeconds = 60

-- | Senders remembered by the relay limit; a sender not among them is
-- refused while the table is full, until entries age out (fail closed,
-- bounded memory; threat model A69, residual).
maxRelaySenders :: Int
maxRelaySenders = 1024

-- | Distinct networks the dialable nodes must be of before a record is
-- published through them (owner decision 2026-12-22, D22-08).
minStemNetworks :: Int
minStemNetworks = 3

-- | Why the node's last attempt at a record of its own did not publish it,
-- or cannot say that it did; the first one is the one shown.
data PublishHold
    = HoldNetworks      -- ^ too few networks
    | HoldSilent        -- ^ no successor acknowledged
    | HoldBusy          -- ^ the fail-safe list is full
    | HoldUnconfirmed   -- ^ sent, and not found when the timer ended
    | HoldRelayed       -- ^ given to the user's relay; arrival not confirmed
    deriving stock (Show, Eq, Ord)

-- | What the user is told.
publishHoldText :: PublishHold -> String
publishHoldText HoldNetworks = "not published: need 3 other networks"
publishHoldText HoldSilent = "not published: the first nodes did not answer"
publishHoldText HoldBusy = "not published: too many records in passing"
publishHoldText HoldUnconfirmed =
    "publication not confirmed: a record sent was not found afterwards"
publishHoldText HoldRelayed = "sent through your relay; arrival not confirmed"

------------------------------------------------------------------------
-- State
------------------------------------------------------------------------

-- | The Dandelion++ state of one node.
data StemState = StemState
    { ssEpochStart :: !(IORef Word64)
        -- ^ when the current epoch began (0: none picked yet)
    , ssSuccessors :: !(IORef [DHTNode])
        -- ^ the epoch's successors (fewer than 'stemSuccessorCount'
        --   when fewer nodes are dialable), never this node
    , ssMapping :: !(IORef (Map.Map NodeId Int))
        -- ^ each incoming stem neighbour's successor, for the epoch
    , ssLock :: !(MVar ())
        -- ^ held by 'rotateIfDue' and by the mapping draw of 'successorFor'
    , ssCoin :: !(IORef (IO Bool))
        -- ^ the fluff coin (True: fluff); the random one unless a test
        --   sets another ('setStemCoin')
    , ssClock :: !(IORef (IO Word64))
        -- ^ the clock the fail-safe timers start from ('stemNow'): the
        --   wall clock unless a test sets another ('setStemClock')
    , ssBump :: !(IORef (IO Bool))
        -- ^ the coin that raises a hop count ('bumpHops')
    , ssConnected :: !(IORef (NodeId -> IO (Maybe BS.ByteString)))
        -- ^ where a connection to a node went ('setConnectedSource')
    , ssVerified :: !(IORef (NodeId -> IO Bool))
        -- ^ whether a node completed a handshake ('setVerifiedSource'):
        --   every node unless the service says otherwise
    , ssOwnLocal :: !(IORef [Netgroup])
        -- ^ networks of the latest source addresses of connections
    , ssOwnDeclared :: !(IORef [Netgroup])
        -- ^ networks of the advertised and the learned addresses
    , ssChecks :: !CheckState
        -- ^ the arrival checks ("UmbraVox.Network.DHT.StemCheck")
    , ssSend :: !(IORef (Maybe SendRPC))
        -- ^ how this node sends an RPC of its own ('installStemSender')
    , ssFailSafes :: !(IORef [(Word64, BS.ByteString, BS.ByteString)])
        -- ^ records a successor acknowledged: (deadline, key, value)
    , ssRelayed :: !(IORef (Map.Map NodeId [Word64]))
        -- ^ when each sender last brought a record through this node (its
        --   own or a relayed one): the budget is counted on it
    , ssCounts :: !(IORef (Int, Int))
        -- ^ own records sent through a stem, own records held back
    , ssHolds :: !(IORef (Map.Map BS.ByteString PublishHold))
        -- ^ the slots held back since the round began, by storage key
    , ssReported :: !(IORef (Maybe PublishHold))
        -- ^ what the user was last told ('takeHoldChange')
    , ssEarlyRetry :: !(IORef (Maybe Word64))
        -- ^ when an unconfirmed record last bought an early round
    , ssRelayFallback :: !(IORef (Maybe (IO Bool -> BS.ByteString -> IO Bool)))
        -- ^ how an own record that is held back is given to the user's
        --   relay ('setRelayFallback'); Nothing: there is no such way
    , ssClientRecords :: !(IORef (Map.Map BS.ByteString Word64))
        -- ^ hashes of records published for others, with when each is dropped
    , ssAdmitted :: !(IORef [(Word64, BS.ByteString)])
        -- ^ publications for others in the window: (time, source tag)
    }

-- | An empty state with the random coin, the wall clock and no sender.
newStemState :: IO StemState
newStemState = StemState
    <$> newIORef 0 <*> newIORef [] <*> newIORef Map.empty <*> newMVar ()
    <*> newIORef (coinFlip stemFluffProbability) <*> newIORef wallClock
    <*> newIORef (coinFlip stemHopBumpProbability)
    <*> newIORef (const (pure Nothing)) <*> newIORef (const (pure True))
    <*> newIORef [] <*> newIORef [] <*> newCheckState
    <*> newIORef Nothing <*> newIORef [] <*> newIORef Map.empty <*> newIORef (0, 0)
    <*> newIORef Map.empty <*> newIORef Nothing <*> newIORef Nothing
    <*> newIORef Nothing <*> newIORef Map.empty <*> newIORef []

-- | The wall clock, in POSIX seconds.
wallClock :: IO Word64
wallClock = floor <$> getPOSIXTime

-- | Replace the fluff coin (tests make the stem deterministic).
setStemCoin :: StemState -> IO Bool -> IO ()
setStemCoin ss coin = writeIORef (ssCoin ss) coin

-- | Replace the coin that raises a hop count (tests).
setStemBump :: StemState -> IO Bool -> IO ()
setStemBump ss = writeIORef (ssBump ss)

-- | The hop count to send on after receiving @hops@ (the publisher: 0), at
-- most @limit@.
bumpHops :: StemState -> Int -> Int -> IO Int
bumpHops ss limit hops = do
    up <- readIORef (ssBump ss) >>= id
    pure (min limit (if up then hops + 1 else hops))

-- | Say where to find the address a connection to a node went to.
setConnectedSource :: StemState -> (NodeId -> IO (Maybe BS.ByteString)) -> IO ()
setConnectedSource ss = writeIORef (ssConnected ss)

-- | Say which nodes completed an authenticated handshake: only those count.
setVerifiedSource :: StemState -> (NodeId -> IO Bool) -> IO ()
setVerifiedSource ss = writeIORef (ssVerified ss)

-- | Networks remembered of the source addresses of connections.
maxOwnLocal :: Int
maxOwnLocal = 16

-- | A connection of this node left from this address: its network is this
-- node's own (L22-01).
noteOwnAddress :: StemState -> BS.ByteString -> IO ()
noteOwnAddress ss raw = forM_ (netgroupOfAddress raw) $ \g ->
    atomicModifyIORef' (ssOwnLocal ss) (\gs -> (take maxOwnLocal (g : filter (/= g) gs), ()))

-- | The hosts this node advertises or has learned it is seen at, replacing
-- those said before.  Only IP literals count; nothing is looked up.  A
-- learned address is a peer's report: it can only exclude nodes.
setDeclaredAddresses :: StemState -> [String] -> IO ()
setDeclaredAddresses ss hosts =
    mapM netgroupOfHost hosts >>= writeIORef (ssOwnDeclared ss) . catMaybes

-- | The networks that are this node's own.
ownNetworks :: StemState -> IO [Netgroup]
ownNetworks ss = (++) <$> readIORef (ssOwnLocal ss) <*> readIORef (ssOwnDeclared ss)

-- | The network of a node: of its address when that is an IP literal, else
-- (a host name) of where a connection to it really went, and none before
-- one was made (D22-28).  A name is never looked up for this.
netgroupOfNode :: StemState -> DHTNode -> IO (Maybe Netgroup)
netgroupOfNode ss n = do
    literal <- netgroupOfHost (addressHost (dhtAddress n))
    case literal of
        Just g -> pure (Just g)
        Nothing -> do
            source <- readIORef (ssConnected ss)
            (>>= netgroupOfAddress) <$> source (dhtNodeId n)

-- | Replace the clock (tests fix the time of an acknowledgement).
setStemClock :: StemState -> IO Word64 -> IO ()
setStemClock ss clock = writeIORef (ssClock ss) clock

-- | Now, by the stem's clock: the time a fail-safe timer starts from.
stemNow :: StemState -> IO Word64
stemNow ss = readIORef (ssClock ss) >>= id

-- | How this node sends an RPC of its own: forwarding a stem, storing
-- at the closest nodes, checking a fail-safe.  The service installs its
-- transport; a node without one fluffs only into its own store.
installStemSender :: StemState -> SendRPC -> IO ()
installStemSender ss send = writeIORef (ssSend ss) (Just send)

------------------------------------------------------------------------
-- The stem graph
------------------------------------------------------------------------

-- | The nodes of a routing table this node can dial: an address and a
-- 32-byte key whose SHA-256 is the node ID, never this node itself.
dialableNodes :: RoutingTable -> IO [DHTNode]
dialableNodes rt = do
    buckets <- readIORef (rtBuckets rt)
    filterM isDialable [n | b <- buckets, n <- kbEntries b, dhtNodeId n /= rtSelf rt]

-- | The nodes a stem may use, each with its network (L22-01): connected
-- ('setVerifiedSource'), of a network, not of this node's own; and once a
-- node of a public network is known, not of a private one either (the
-- node may be behind the same NAT).  One rule for own and relayed records,
-- so a successor cannot tell them apart.
stemCandidates :: StemState -> [DHTNode] -> IO [(Netgroup, DHTNode)]
stemCandidates ss nodes = do
    verified <- readIORef (ssVerified ss)
    connected <- filterM (verified . dhtNodeId) nodes
    tagged <- catMaybes <$> mapM tag connected
    own <- ownNetworks ss
    let public = any (not . isPrivateNetgroup . fst) tagged
    pure [ c | c@(g, _) <- tagged, g `notElem` own, not (public && isPrivateNetgroup g) ]
  where
    tag n = fmap (\g -> (g, n)) <$> netgroupOfNode ss n

-- | The candidates by network.
networkGroups :: StemState -> [DHTNode] -> IO [[DHTNode]]
networkGroups ss nodes = do
    tagged <- stemCandidates ss nodes
    pure (Map.elems (Map.fromListWith (++) [(g, [n]) | (g, n) <- tagged]))

-- | How many networks the nodes are of.
networkCount :: StemState -> [DHTNode] -> IO Int
networkCount ss nodes = length <$> networkGroups ss nodes

-- | Whether the dialable nodes are of enough networks to publish through.
enoughNetworks :: StemState -> [DHTNode] -> IO Bool
enoughNetworks ss nodes = (>= minStemNetworks) <$> networkCount ss nodes

-- | Pick the epoch's successors when one is due: at the first call, when
-- the epoch ended, or when fewer are held than the dialable nodes' networks
-- now allow.  The successors are one node at random of each of
-- 'stemSuccessorCount' networks drawn at random, and every neighbour
-- mapping is cleared, all under 'ssLock': a caller that saw the epoch due
-- before another rotated it finds it not due inside the lock, and no
-- mapping is drawn between the three writes.  True when picked.
rotateIfDue :: StemState -> [DHTNode] -> Word64 -> IO Bool
rotateIfDue ss nodes now = withMVar (ssLock ss) $ \_ -> do
    start <- readIORef (ssEpochStart ss)
    current <- readIORef (ssSuccessors ss)
    groups <- networkGroups ss nodes
    let due = start == 0 || now >= start + stemEpochSeconds
            || length current < min stemSuccessorCount (length groups)
            -- One now in an own network goes at once.
            || any ((`notElem` concatMap (map dhtNodeId) groups) . dhtNodeId) current
    if not due
        then pure False
        else do
            picked <- concat <$> (mapM (randomSample 1) =<< randomSample stemSuccessorCount groups)
            writeIORef (ssEpochStart ss) now
            writeIORef (ssSuccessors ss) picked
            writeIORef (ssMapping ss) Map.empty
            pure True

-- | The successors of the current epoch (the epoch is rotated first when
-- due; @nodes@ are this node's dialable nodes).
stemSuccessors :: StemState -> [DHTNode] -> Word64 -> IO [DHTNode]
stemSuccessors ss nodes now = do
    _ <- rotateIfDue ss nodes now
    readIORef (ssSuccessors ss)

-- | The order to ask the epoch's successors in for one own record: each
-- of them first with equal probability, the others after it (the list
-- rotated).  Dandelion++ chooses per transaction, so the records of a round
-- are spread over both successors and neither can count on carrying them
-- all; a successor that does not acknowledge makes the publisher ask the
-- next ('UmbraVox.Network.DHT' 'publishOwn').
ownOrder :: [DHTNode] -> IO [DHTNode]
ownOrder [] = pure []
ownOrder sucs@(_ : _) = do
    i <- uniformIndex (length sucs)
    pure (drop i sucs ++ take i sucs)

-- | Where a relayed record from @sender@ goes: the successor mapped from
-- that neighbour (drawn once per epoch, so a path does not change inside
-- an epoch), never the sender itself (the other successor then).  Nothing
-- when there is no such node, and the caller fluffs.
successorFor :: StemState -> [DHTNode] -> Word64 -> NodeId -> IO (Maybe DHTNode)
successorFor ss nodes now sender = do
    _ <- rotateIfDue ss nodes now
    withMVar (ssLock ss) $ \_ -> do
        sucs <- readIORef (ssSuccessors ss)
        case sucs of
            [] -> pure Nothing
            _  -> do
                idx <- mappedIndex ss (length sucs) sender
                let chosen = atMay sucs idx
                if fmap dhtNodeId chosen == Just sender
                    then pure (otherThan sucs idx)
                    else pure chosen

-- | The successor to ask about a record that @via@ took: another one of
-- the epoch, of another network.
checkerFor :: StemState -> [DHTNode] -> Word64 -> DHTNode -> IO (Maybe DHTNode)
checkerFor ss nodes now via = do
    sucs <- stemSuccessors ss nodes now
    viaNet <- netgroupOfNode ss via
    others <- filterM (differs viaNet) sucs
    pure (atMay others 0)
  where
    differs viaNet s = do
        net <- netgroupOfNode ss s
        pure (dhtNodeId s /= dhtNodeId via && net /= viaNet)

-- | The successor index of @sender@: the one mapped for the epoch, or a
-- fresh draw inserted once (the caller holds 'ssLock', and the
-- lookup-or-insert is one atomic step, so relays of one sender that
-- arrive together all get the same successor).
mappedIndex :: StemState -> Int -> NodeId -> IO Int
mappedIndex ss n sender = do
    drawn <- uniformIndex n
    atomicModifyIORef' (ssMapping ss) $ \mapping ->
        case Map.lookup sender mapping of
            Just i  -> (mapping, i)
            Nothing -> (Map.insert sender drawn mapping, drawn)

-- | The element at an index, if there is one.
atMay :: [a] -> Int -> Maybe a
atMay xs i
    | i < 0 || i >= length xs = Nothing
    | otherwise = Just (xs !! i)

-- | The first successor that is not the one at @idx@.
otherThan :: [DHTNode] -> Int -> Maybe DHTNode
otherThan sucs idx = case [s | (i, s) <- zip [0 :: Int ..] sucs, i /= idx] of
    (s : _) -> Just s
    []      -> Nothing

-- | The fluff coin of this node: True (fluff here) with probability
-- 'stemFluffProbability'.
shouldFluff :: StemState -> IO Bool
shouldFluff ss = readIORef (ssCoin ss) >>= id

------------------------------------------------------------------------
-- Fail-safes
------------------------------------------------------------------------

-- | Keep a record whose successor acknowledged it, with a timer drawn at
-- random in the fail-safe window from @ackedAt@ (the time of the
-- acknowledgement).  False when the list is full: the caller stores the
-- record itself now (a record is never dropped for the lack of a slot).
addFailSafe :: StemState -> BS.ByteString -> BS.ByteString -> Word64 -> IO Bool
addFailSafe ss key value ackedAt = do
    spread <- uniformIndex (fromIntegral (failSafeMaxSeconds - failSafeMinSeconds) + 1)
    let deadline = ackedAt + failSafeMinSeconds + fromIntegral spread
    atomicModifyIORef' (ssFailSafes ss) $ \xs ->
        if length xs >= maxFailSafes
            then (xs, False)
            else (xs ++ [(deadline, key, value)], True)

-- | Whether 'addFailSafe' has room now.  A caller that would have to
-- store the record itself anyway does not stem it.
failSafesRoom :: StemState -> IO Bool
failSafesRoom ss = (\xs -> length xs < maxFailSafes) <$> readIORef (ssFailSafes ss)

-- | Remove and return the records whose timer ended by @now@, oldest
-- record timestamp first: (key, value).  A due record whose owner has a
-- record still waiting with an older timestamp stays in the list until
-- that one is due: the replay window refuses a record older than the last
-- one kept of its owner, so the fail-safes of one owner settle oldest
-- first (the wait ends with the older record's timer; review of A5 part
-- 4, B1).  A value that is not a record waits for nothing.
dueFailSafes :: StemState -> Word64 -> IO [(BS.ByteString, BS.ByteString)]
dueFailSafes ss now = atomicModifyIORef' (ssFailSafes ss) $ \xs ->
    let (due, rest) = partition (\(t, _, _) -> t <= now) xs
        waiting = [s | (_, _, v) <- rest, Just s <- [recordStamp v]]
        (ready, later) = partition (settlesNow waiting) due
    in (rest ++ later, [(k, v) | (_, k, v) <- sortOn stampOf ready])
  where
    settlesNow waiting (_, _, v) = case recordStamp v of
        Nothing -> True
        Just (owner, ts) -> not (any (\(o, t) -> o == owner && t < ts) waiting)
    stampOf (_, _, v) = maybe 0 snd (recordStamp v)

-- | The replay-window key of a fail-safe's record and its timestamp:
-- (namespace, owner) and 'srTimestamp', which 'UmbraVox.Network.DHT.Record'
-- 'checkAndRecord' compares with the last timestamp kept of that owner.
-- Nothing for a value that is not a record.
recordStamp :: BS.ByteString -> Maybe ((BS.ByteString, BS.ByteString), Word64)
recordStamp value = case decodeRecord value of
    Left _ -> Nothing
    Right r -> Just ((srNamespace r, srOwner r), srTimestamp r)

------------------------------------------------------------------------
-- Limits
------------------------------------------------------------------------

-- | Whether @sender@ may send another record through this node at @now@:
-- at most 'publishBudget' records per 'relayWindowSeconds', at every hop
-- (the hop count is the sender's claim and is not asked for);
-- 'maxRelaySenders' senders remembered, a new one past that refused.
-- An admitted record is recorded.
admitRelay :: StemState -> NodeId -> Word64 -> IO Bool
admitRelay ss sender now = atomicModifyIORef' (ssRelayed ss)
    (admitWithin publishBudget relayWindowSeconds maxRelaySenders sender now)

------------------------------------------------------------------------
-- Counts
------------------------------------------------------------------------

-- | One own record went through a stem.
countStemmed :: StemState -> IO ()
countStemmed ss = atomicModifyIORef' (ssCounts ss) (\(a, b) -> ((a + 1, b), ()))

-- | One own record was held back.
countDeferred :: StemState -> IO ()
countDeferred ss = atomicModifyIORef' (ssCounts ss) (\(a, b) -> ((a, b + 1), ()))

-- | The counts since the node started: (stemmed, held back).
stemCounts :: StemState -> IO (Int, Int)
stemCounts ss = readIORef (ssCounts ss)

------------------------------------------------------------------------
-- What the user is told
------------------------------------------------------------------------

-- | A publication round begins: what was held back before is tried again.
beginPublishRound :: StemState -> IO ()
beginPublishRound ss = writeIORef (ssHolds ss) Map.empty

-- | The record of slot @key@ went to a stem successor.
noteSent :: StemState -> BS.ByteString -> IO ()
noteSent ss key = atomicModifyIORef' (ssHolds ss) (\m -> (Map.delete key m, ()))

-- | The record of slot @key@ is held back, or cannot be confirmed.
noteHold :: StemState -> BS.ByteString -> PublishHold -> IO ()
noteHold ss key why = atomicModifyIORef' (ssHolds ss) (\m -> (Map.insert key why m, ()))

-- | Why something of this node is not published, if anything is not.
publicationHold :: StemState -> IO (Maybe PublishHold)
publicationHold ss = do
    holds <- readIORef (ssHolds ss)
    pure (if Map.null holds then Nothing else Just (minimum (Map.elems holds)))

-- | Whether what is held back is to be tried again before the announce
-- period (@period@ seconds) is over.  Something not sent (too few
-- networks, silent successors, a full list) is, at every maintenance
-- round.  The holds are ordered as 'PublishHold' lists them and the least is
-- the one shown and judged here: what was not sent comes before
-- 'HoldUnconfirmed', and both before 'HoldRelayed', so a record truly held
-- back is never hidden by one that went out through the relay.  When the
-- least is 'HoldUnconfirmed' (nothing is held unsent), one early round is
-- granted per period and counted here: a node that drops our records must not
-- make us publish them all again every round.  A True uses the grant up.
-- When the least is 'HoldRelayed', no early round.
claimEarlyRetry :: StemState -> Word64 -> IO Bool
claimEarlyRetry ss period = do
    hold <- publicationHold ss
    case hold of
        Nothing -> pure False
        -- Gone out: the next period publishes afresh.
        Just HoldRelayed -> pure False
        Just HoldUnconfirmed -> do
            now <- stemNow ss
            atomicModifyIORef' (ssEarlyRetry ss) $ \before ->
                if maybe True (\t -> now >= t + period) before
                    then (Just now, True)
                    else (before, False)
        Just _ -> pure True

-- | 'publicationHold' when it differs from what was last returned here
-- (the first call compares with "nothing held").
takeHoldChange :: StemState -> IO (Maybe (Maybe PublishHold))
takeHoldChange ss = do
    hold <- publicationHold ss
    atomicModifyIORef' (ssReported ss) $ \before ->
        (hold, if before == hold then Nothing else Just hold)

------------------------------------------------------------------------
-- Publication through the user's relay (D22-08)
------------------------------------------------------------------------

-- | Set how a held-back own record (encoded) is given to the user's relay:
-- True when a relay accepted it.  The action gets whether this node's service
-- still runs, and checks that and the user's consents itself before every
-- step: a publication under way ends when the service stops.
setRelayFallback :: StemState -> (IO Bool -> BS.ByteString -> IO Bool) -> IO ()
setRelayFallback ss = writeIORef (ssRelayFallback ss) . Just

-- | Give an own record to the relay; False without one, when it refused and
-- after the service stopped.
viaRelay :: StemState -> BS.ByteString -> IO Bool
viaRelay ss value = do
    let running = not <$> checksStopped (ssChecks ss)
    stillRunning <- running
    mFallback <- readIORef (ssRelayFallback ss)
    case mFallback of
        Just give | stillRunning -> give running value
        _ -> pure False

-- | How this node sends an RPC of its own, once 'installStemSender' set it.
installedSender :: StemState -> IO (Maybe SendRPC)
installedSender ss = readIORef (ssSend ss)

-- | Records published for others that are remembered at once.
maxClientRecords :: Int
maxClientRecords = 1024

-- | How long the hash of a record published for a client is kept at most: a
-- stem path back here takes a few hops of well under a second each (a hop ends
-- the path with probability 'stemFluffProbability').  The client chooses a
-- record's expiry (up to a day), so that alone would let a few clients fill
-- the list for hours.
clientRecordSeconds :: Word64
clientRecordSeconds = 300

-- | Remember (the hash of) a record published for a client, until it expires
-- and at most 'clientRecordSeconds', so that a stem path coming back here is
-- refused: this node never stores it by a 'Store' of its own.  No client is
-- kept with it.  False when full.
noteClientRecord :: StemState -> BS.ByteString -> Word64 -> Word64 -> IO Bool
noteClientRecord ss digest expiry now =
    atomicModifyIORef' (ssClientRecords ss) $ \m ->
        let live = Map.filter (> now) m
        in if Map.size live >= maxClientRecords && not (Map.member digest live)
            then (live, False)
            else (Map.insert digest (min expiry (now + clientRecordSeconds)) live, True)

isClientRecord :: StemState -> BS.ByteString -> Word64 -> IO Bool
isClientRecord ss digest now =
    maybe False (> now) . Map.lookup digest <$> readIORef (ssClientRecords ss)

-- | The window of the publication limits, in seconds.
admitWindowSeconds :: Word64
admitWindowSeconds = 60

-- | Count one publication for the source @tag@ at @now@, when the source has
-- had fewer than @perSource@ and all of them fewer than @total@ in the last
-- 'admitWindowSeconds'.  Only the time and the tag are kept.
admitSource :: StemState -> Int -> Int -> BS.ByteString -> Word64 -> IO Bool
admitSource ss perSource total tag now =
    atomicModifyIORef' (ssAdmitted ss) $ \xs ->
        let live = filter (\(t, _) -> now < t + admitWindowSeconds) xs
            mine = length (filter ((== tag) . snd) live)
        in if length live >= total || mine >= perSource
            then (live, False)
            else ((now, tag) : live, True)

-- | Drop what is kept for relay clients once its time is over (each second,
-- also while nothing is asked).
sweepRelayClients :: StemState -> IO ()
sweepRelayClients ss = do
    now <- stemNow ss
    atomicModifyIORef' (ssAdmitted ss) (\xs -> (filter (\(t, _) -> now < t + admitWindowSeconds) xs, ()))
    atomicModifyIORef' (ssClientRecords ss) (\m -> (Map.filter (> now) m, ()))

-- | (publications counted, record hashes kept), for tests.
relayClientCounts :: StemState -> IO (Int, Int)
relayClientCounts ss =
    (,) <$> (length <$> readIORef (ssAdmitted ss)) <*> (Map.size <$> readIORef (ssClientRecords ss))
