-- SPDX-License-Identifier: Apache-2.0
-- | Node exchange: DHT nodes share a random sample of their routing tables
-- (owner decision 2026-12-17, doc/recovery/NODE-EXCHANGE.md section 3).
--
-- Only inside DHT sessions (Noise IK on the DHT port), never in a chat
-- session: the DHT key is separate from the chat identity, so a node list
-- names no person.
--
-- * A responder answers 'SampleNodes' with at most 'maxSampleNodes'
--   dialable nodes picked at random from its routing table (not the nodes
--   closest to anything), at most once per requester's network (IPv4 /24,
--   IPv6 /48) per 'sampleIntervalSeconds'; a refused request gets an
--   empty sample.  Node IDs are free, so they are not the key (security
--   review 2026-12-18, defect 1); only a loopback requester, which has no
--   network, is keyed by its node ID.
-- * A received node enters the routing table only after it answers a ping
--   over Noise IK to the key whose SHA-256 is its node ID.  A full bucket
--   keeps its live nodes, which limits how far one liar fills the table.
-- * A received node is pinged only if its address is learnable from the
--   peer that sent it ('learnableFrom': a numeric IP no more local than
--   the peer), so a remote node cannot point a client at its own machine,
--   its LAN or a DNS name (security review 2026-12-18, defect 4).
-- * Each round pings at most 'pingsPerRound' candidates and remembers the
--   ones that did not answer for 'failureMemorySeconds', so a sample of
--   black-hole addresses costs a bounded time once (defect 3).
-- * A node that answers any of our requests is recorded with its address
--   ('recordAnswering'), the ordinary Kademlia rule.
module UmbraVox.Network.DHT.NodeExchange
    ( maxSampleNodes
    , sampleIntervalSeconds
    , exchangePeersPerRound
    , SampleLimiter
    , newSampleLimiter
    , admitSample
    , sampleKey
    , sampleReply
    , isDialable
    , recordAnswering
    , pingsPerRound
    , failureMemorySeconds
    , FailedCandidates
    , newFailedCandidates
    , exchangeNodes
    ) where

import Control.Exception (SomeException, try)
import Control.Monad (filterM, foldM)
import qualified Data.ByteString as BS
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word64)

import UmbraVox.Network.Dandelion (uniformIndex)
import UmbraVox.Network.DHT.Address (learnableFrom)
import UmbraVox.Network.DHT.Lookup (SendRPC)
import UmbraVox.Network.DHT.RoutingTable
    (InsertResult(..), RoutingTable(..), insertNode, lookupNode)
import UmbraVox.Network.DHT.Types

-- | One request per requester per this many seconds.
sampleIntervalSeconds :: Word64
sampleIntervalSeconds = 60

-- | Requesters remembered at once; past this, new requesters are refused
-- until entries age out (fail closed, bounded memory).
maxSampleRequesters :: Int
maxSampleRequesters = 1024

-- | Peers asked for a sample in each maintenance round.
exchangePeersPerRound :: Int
exchangePeersPerRound = 3

-- | When each requester network was last answered.
newtype SampleLimiter = SampleLimiter (IORef (Map.Map String Word64))

-- | An empty limiter.
newSampleLimiter :: IO SampleLimiter
newSampleLimiter = SampleLimiter <$> newIORef Map.empty

-- | The limiter key of a requester: its network when it has one, else
-- (loopback) its node ID.
sampleKey :: NodeId -> Maybe String -> String
sampleKey (NodeId requester) = maybe ("id/" ++ show requester) ("net/" ++)

-- | Whether to answer this requester key now; records the answer.
admitSample :: SampleLimiter -> String -> Word64 -> IO Bool
admitSample (SampleLimiter ref) requester now = atomicModifyIORef' ref step
  where
    step seen =
        let fresh = Map.filter (\t -> now < t + sampleIntervalSeconds) seen
        in case Map.lookup requester fresh of
            Just _ -> (fresh, False)
            Nothing
                | Map.size fresh >= maxSampleRequesters -> (fresh, False)
                | otherwise -> (Map.insert requester now fresh, True)

-- | The sample for a 'SampleNodes' request: up to 'maxSampleNodes'
-- dialable nodes of the table at random, never the requester; empty when
-- the requester's key ('sampleKey') asked within the interval.
sampleReply :: SampleLimiter -> RoutingTable -> NodeId -> String -> Word64 -> IO [DHTNode]
sampleReply lim rt requester key now = do
    allowed <- admitSample lim key now
    if not allowed
        then pure []
        else do
            buckets <- readIORef (rtBuckets rt)
            candidates <- filterM isDialable
                [n | b <- buckets, n <- kbEntries b, dhtNodeId n /= requester]
            randomSample maxSampleNodes candidates

-- | A node we can dial: an address and a 32-byte key whose SHA-256 is its
-- node ID.
isDialable :: DHTNode -> IO Bool
isDialable n
    | null (dhtAddress n) || BS.length (dhtPublicKey n) /= 32 = pure False
    | otherwise = verifyNodeId (dhtNodeId n) (dhtPublicKey n)

-- | Up to @k@ distinct elements at random (CSPRNG, no modular bias).
randomSample :: Int -> [a] -> IO [a]
randomSample k xs
    | k <= 0 || null xs = pure []
    | otherwise = do
        i <- uniformIndex (length xs)
        case splitAt i xs of
            (before, x : after) -> (x :) <$> randomSample (k - 1) (before ++ after)
            _ -> pure []

-- | Record every dialable node that answers a request through this sender.
recordAnswering :: RoutingTable -> SendRPC -> SendRPC
recordAnswering rt send node msg = do
    r <- send node msg
    case r of
        Nothing -> pure r
        Just _ -> do
            ok <- isDialable node
            if ok then markLive rt node >> pure r else pure r

-- | Insert or refresh a node that just answered.
markLive :: RoutingTable -> DHTNode -> IO InsertResult
markLive rt node = do
    now <- floor <$> getPOSIXTime
    insertNode rt node { dhtLastSeen = now, dhtRTT = Nothing }

-- | Candidates pinged in one round, across all peers asked.
pingsPerRound :: Int
pingsPerRound = 8

-- | How long an address that did not answer a ping is skipped.
failureMemorySeconds :: Word64
failureMemorySeconds = 3600

-- | Failed addresses remembered at once (the oldest are dropped first).
maxFailedCandidates :: Int
maxFailedCandidates = 4096

-- | Addresses whose candidate did not answer, and when.  Keyed by address,
-- not node ID: IDs are free, so fresh IDs on the same dead address are
-- skipped too.
newtype FailedCandidates = FailedCandidates (IORef (Map.Map String Word64))

-- | An empty failure memory.
newFailedCandidates :: IO FailedCandidates
newFailedCandidates = FailedCandidates <$> newIORef Map.empty

-- | What one round works with.
data Round = Round
    { rdTable  :: !RoutingTable
    , rdFailed :: !FailedCandidates
    , rdBudget :: !(IORef Int)
    , rdNow    :: !Word64
    , rdSend   :: SendRPC
    }

-- | One round: ask up to 'exchangePeersPerRound' random dialable nodes of
-- the table for a sample, ping at most 'pingsPerRound' new candidates in
-- all and insert those that answer as themselves.  Returns the number of
-- nodes inserted.
exchangeNodes :: RoutingTable -> FailedCandidates -> SendRPC -> IO Int
exchangeNodes rt failed send = do
    now <- floor <$> getPOSIXTime
    forgetFailures failed now
    buckets <- readIORef (rtBuckets rt)
    known <- filterM isDialable (concatMap kbEntries buckets)
    peers <- randomSample exchangePeersPerRound known
    budget <- newIORef pingsPerRound
    let rd = Round rt failed budget now send
    sum <$> mapM (askPeer rd) peers

-- | Drop failures older than 'failureMemorySeconds'.
forgetFailures :: FailedCandidates -> Word64 -> IO ()
forgetFailures (FailedCandidates ref) now =
    modifyIORef' ref (Map.filter (\t -> now < t + failureMemorySeconds))

-- | Remember an address that did not answer.
rememberFailure :: FailedCandidates -> String -> Word64 -> IO ()
rememberFailure (FailedCandidates ref) addr now = modifyIORef' ref $ \m ->
    let m' = Map.insert addr now m
    in if Map.size m' <= maxFailedCandidates then m' else dropOldest m'
  where
    dropOldest m = case Map.toList m of
        [] -> m
        entries -> Map.delete (fst (minimumOn snd entries)) m
    minimumOn f = foldr1 (\a b -> if f a <= f b then a else b)

-- | Take one ping from the round's budget; False when it is spent.
takeBudget :: IORef Int -> IO Bool
takeBudget ref = atomicModifyIORef' ref (\n -> if n > 0 then (n - 1, True) else (n, False))

-- | Ask one peer for a sample and try its nodes.
askPeer :: Round -> DHTNode -> IO Int
askPeer rd peer = do
    r <- try (rdSend rd peer (SampleNodes (rtSelf (rdTable rd))))
    case r :: Either SomeException (Maybe DHTMessage) of
        Right (Just (SampleNodesReply sender nodes))
            | sender == dhtNodeId peer ->
                foldM (tryCandidate rd peer) 0 (take maxSampleNodes nodes)
        _ -> pure 0

-- | Ping a candidate from a sample and insert it if it answers as itself;
-- remember its address when it does not.
tryCandidate :: Round -> DHTNode -> Int -> DHTNode -> IO Int
tryCandidate rd peer n cand = do
    ok <- acceptableCandidate rd peer cand
    allowed <- if ok then takeBudget (rdBudget rd) else pure False
    if not allowed
        then pure n
        else do
            r <- try (rdSend rd cand (Ping (rtSelf (rdTable rd))))
            case r :: Either SomeException (Maybe DHTMessage) of
                Right (Just (Pong nid)) | nid == dhtNodeId cand -> do
                    res <- markLive (rdTable rd) cand
                    pure (if res == Inserted then n + 1 else n)
                _ -> rememberFailure (rdFailed rd) (dhtAddress cand) (rdNow rd) >> pure n

-- | A candidate worth a ping: not us, not known yet, dialable, its address
-- learnable from the peer that sent it, and not one that failed recently.
acceptableCandidate :: Round -> DHTNode -> DHTNode -> IO Bool
acceptableCandidate rd peer cand
    | dhtNodeId cand == rtSelf (rdTable rd) = pure False
    | not (learnableFrom (dhtAddress peer) (dhtAddress cand)) = pure False
    | otherwise = do
        known <- lookupNode (rdTable rd) (dhtNodeId cand)
        let FailedCandidates ref = rdFailed rd
        failedAt <- Map.member (dhtAddress cand) <$> readIORef ref
        case known of
            Just _ -> pure False
            Nothing | failedAt -> pure False
                    | otherwise -> isDialable cand
