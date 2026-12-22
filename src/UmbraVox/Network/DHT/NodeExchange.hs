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
--   closest to anything), at most once per requester per
--   'sampleIntervalSeconds'; a refused request gets an empty sample.
-- * A received node enters the routing table only after it answers a ping
--   over Noise IK to the key whose SHA-256 is its node ID.  A full bucket
--   keeps its live nodes, which limits how far one liar fills the table.
-- * A node with a loopback address is taken only from a responder that is
--   itself at a loopback address, so a remote node cannot point a client
--   at its own machine.
-- * A node that answers any of our requests is recorded with its address
--   ('recordAnswering'), the ordinary Kademlia rule.
module UmbraVox.Network.DHT.NodeExchange
    ( maxSampleNodes
    , sampleIntervalSeconds
    , exchangePeersPerRound
    , SampleLimiter
    , newSampleLimiter
    , admitSample
    , sampleReply
    , isDialable
    , isLoopbackAddress
    , addressHost
    , randomSample
    , recordAnswering
    , exchangeNodes
    ) where

import Control.Exception (SomeException, try)
import Control.Monad (filterM, foldM)
import qualified Data.ByteString as BS
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.List (isPrefixOf)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word64)

import UmbraVox.Network.Dandelion (uniformIndex)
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

-- | When each requester was last answered.
newtype SampleLimiter = SampleLimiter (IORef (Map.Map NodeId Word64))

-- | An empty limiter.
newSampleLimiter :: IO SampleLimiter
newSampleLimiter = SampleLimiter <$> newIORef Map.empty

-- | Whether to answer this requester now; records the answer.
admitSample :: SampleLimiter -> NodeId -> Word64 -> IO Bool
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
-- the requester asked within the interval.
sampleReply :: SampleLimiter -> RoutingTable -> NodeId -> Word64 -> IO [DHTNode]
sampleReply lim rt requester now = do
    allowed <- admitSample lim requester now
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

-- | A @host:port@ whose host is a loopback name or address.
isLoopbackAddress :: String -> Bool
isLoopbackAddress addr =
    let host = addressHost addr
    in host == "localhost" || "127." `isPrefixOf` host || host == "::1"

-- | The host part of @host:port@ or @[v6]:port@.
addressHost :: String -> String
addressHost ('[' : rest) = takeWhile (/= ']') rest
addressHost addr = reverse (drop 1 (dropWhile (/= ':') (reverse addr)))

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

-- | One round: ask up to 'exchangePeersPerRound' random dialable nodes of
-- the table for a sample, ping each new candidate and insert those that
-- answer.  Returns the number of nodes inserted.
exchangeNodes :: RoutingTable -> SendRPC -> IO Int
exchangeNodes rt send = do
    buckets <- readIORef (rtBuckets rt)
    known <- filterM isDialable (concatMap kbEntries buckets)
    peers <- randomSample exchangePeersPerRound known
    sum <$> mapM (askPeer rt send) peers

-- | Ask one peer for a sample and try its nodes.
askPeer :: RoutingTable -> SendRPC -> DHTNode -> IO Int
askPeer rt send peer = do
    r <- try (send peer (SampleNodes (rtSelf rt)))
    case r :: Either SomeException (Maybe DHTMessage) of
        Right (Just (SampleNodesReply sender nodes))
            | sender == dhtNodeId peer ->
                foldM (tryCandidate rt send peer) 0 (take maxSampleNodes nodes)
        _ -> pure 0

-- | Ping a candidate from a sample and insert it if it answers as itself.
tryCandidate :: RoutingTable -> SendRPC -> DHTNode -> Int -> DHTNode -> IO Int
tryCandidate rt send peer n cand = do
    ok <- acceptableCandidate rt peer cand
    if not ok
        then pure n
        else do
            r <- try (send cand (Ping (rtSelf rt)))
            case r :: Either SomeException (Maybe DHTMessage) of
                Right (Just (Pong nid)) | nid == dhtNodeId cand -> do
                    res <- markLive rt cand
                    pure (if res == Inserted then n + 1 else n)
                _ -> pure n

-- | A candidate worth a ping: not us, not known yet, dialable, and not a
-- loopback address unless the peer that sent it is at one too.
acceptableCandidate :: RoutingTable -> DHTNode -> DHTNode -> IO Bool
acceptableCandidate rt peer cand
    | dhtNodeId cand == rtSelf rt = pure False
    | isLoopbackAddress (dhtAddress cand)
        && not (isLoopbackAddress (dhtAddress peer)) = pure False
    | otherwise = do
        known <- lookupNode rt (dhtNodeId cand)
        case known of
            Just _  -> pure False
            Nothing -> isDialable cand
