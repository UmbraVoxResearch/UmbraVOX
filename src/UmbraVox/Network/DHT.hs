-- SPDX-License-Identifier: Apache-2.0
-- | Top-level DHT state and message handling (M24.3.6).
--
-- Combines the routing table, value store, and configuration into a
-- single 'DHTState'.  Provides message dispatch for incoming DHT RPCs
-- and a helper for computing announcement keys.
--
-- This module does not own transport — network I/O will be wired in
-- during the integration phase (M24.4).
module UmbraVox.Network.DHT
    ( DHTState(..)
    , DHTRoutingPolicy(..)
    , AdaptiveParams(..)
    , newDHTState
    , announceKey
    , routingPolicy
      -- * Presence announcements (MVP-NET-DHT; presence v2)
    , presenceNamespace
    , announcePresence
    , defaultPresenceTTL
    , PresenceError(..)
    , publishPresence
    , resolvePresence
    , handleMessage
    , handleMessageWith
    , handleMessageObserved
    , maintain
    , bootstrap
    , estimateNetworkSize
    , suggestParams
    ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Word (Word64)

import qualified UmbraVox.Crypto.Generated.FFI.SHA256 as SHA256FFI
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import qualified Data.Set as Set

import UmbraVox.Network.DHT.Lookup
    ( SendRPC
    , iterativeFindNode
    , iterativeFindValue
    )
import UmbraVox.Network.DHT.RoutingTable
    ( RoutingTable(..)
    , newRoutingTable
    , insertNode
    , removeNode
    , findClosest
    , findClosestAddressed
    , lookupNode
    )
import UmbraVox.Network.DHT.NodeExchange (SampleLimiter, newSampleLimiter, sampleReply)
import UmbraVox.Network.DHT.Store
    ( ValueStore
    , newValueStore
    , localStore
    , localLookup
    , expireEntries
    )
import UmbraVox.Network.DHT.Record
    ( RecordError(..)
    , SignedRecord(..)
    , ReplayWindow
    , newReplayWindow
    , checkAndRecord
    , decodeRecord
    , encodeRecord
    , verifyRecord
    )
import UmbraVox.Network.DHT.Presence
    ( SlotKeys(..), deriveSlotKeys, openPresence, presenceEpoch
    , presenceNamespace, sealPresence, slotStorageKey )
import UmbraVox.Crypto.ConstantTime (constantEq)
import UmbraVox.Network.DHT.Types
    ( NodeId(..)
    , DHTNode(..)
    , KBucket(..)
    , DHTConfig(..)
    , DHTMessage(..)
    , deriveNodeId
    , deriveEphemeralNodeId
    , verifyNodeId
    )

------------------------------------------------------------------------
-- DHT state
------------------------------------------------------------------------

-- | Top-level DHT state combining configuration, routing, and storage.
data DHTState = DHTState
    { dhConfig       :: !DHTConfig
    , dhRoutingTable :: !RoutingTable
    , dhStore        :: !ValueStore
    , dhSelfId       :: !NodeId
    , dhReplay       :: !ReplayWindow
      -- | Opaque lookup keys under which this node has published its own
      -- presence.  'routingPolicy' classifies stores to them as
      -- stem-routed, but no sender acts on the policy yet: every store and
      -- lookup goes straight to the closest nodes (finding 2026-12-16;
      -- Dandelion++ for publication is MVP2).
    , dhSelfKeys     :: !(IORef (Set.Set ByteString))
      -- | Who was last answered a 'SampleNodes' and when (node exchange).
    , dhSampleLimiter :: !SampleLimiter
    }

-- | Create a new DHT state from configuration and identity public key.
--
-- The 'NodeId' is derived as @SHA-256(identityPublicKey)@.  The routing
-- table is initialised with @dhtK@ bucket capacity and the value store
-- with a 1024-byte maximum value size.
--
-- If an optional boot salt is provided (M27.2.2), an ephemeral NodeId
-- is derived via @SHA-256(pubKey <> bootSalt)@ instead, preventing
-- linkage of DHT presence to long-term identity across sessions.
newDHTState :: DHTConfig -> ByteString -> Maybe ByteString -> IO DHTState
newDHTState cfg identityPubKey mBootSalt = do
    selfId <- case mBootSalt of
            Nothing       -> deriveNodeId identityPubKey
            Just bootSalt -> deriveEphemeralNodeId identityPubKey bootSalt
    rt <- newRoutingTable selfId (dhtK cfg)
    vs <- newValueStore 2048
    replay <- newReplayWindow
    selfKeys <- newIORef Set.empty
    sampleLimiter <- newSampleLimiter
    return DHTState
        { dhConfig       = cfg
        , dhRoutingTable = rt
        , dhStore        = vs
        , dhSelfId       = selfId
        , dhReplay       = replay
        , dhSelfKeys     = selfKeys
        , dhSampleLimiter = sampleLimiter
        }

------------------------------------------------------------------------
-- Dandelion++ routing policy (M24.4.2)
------------------------------------------------------------------------

-- | Routing policy for a DHT operation.
data DHTRoutingPolicy
    = DHTStemRoute    -- ^ Route through Dandelion++ stem (self-lookups, self-stores)
    | DHTDirectRoute  -- ^ Route directly (lookups for other nodes)
    deriving stock (Show, Eq)

-- | Classify a DHT message: self-referencing operations (looking up our
-- own ID, storing our presence) are the ones Dandelion++ would stem-route.
-- Only a classification: no sender calls it yet, and every store and lookup
-- goes straight to the closest nodes (finding 2026-12-16; stem routing of
-- presence publication is MVP2, owner decision 2026-12-16).
routingPolicy :: DHTState -> DHTMessage -> IO DHTRoutingPolicy
routingPolicy st msg = do
    myAnnounceKey <- announceKey (dhSelfId st)
    selfKeys <- readIORef (dhSelfKeys st)
    let isSelfKey key = key == myAnnounceKey || Set.member key selfKeys
    pure $ case msg of
        FindNode _ target
            | target == dhSelfId st -> DHTStemRoute
            | otherwise             -> DHTDirectRoute
        Store _ key _
            | isSelfKey key -> DHTStemRoute
            | otherwise     -> DHTDirectRoute
        FindValue _ key
            | NodeId key == dhSelfId st || Set.member key selfKeys ->
                DHTStemRoute
            | otherwise -> DHTDirectRoute
        _ -> DHTDirectRoute

------------------------------------------------------------------------
-- Announce key
------------------------------------------------------------------------

-- | Compute the storage key for a node's presence announcement.
--
-- The announce key is @SHA-256(nodeId bytes)@, giving a uniformly
-- distributed key in the DHT keyspace under which the node stores its
-- reachable address.
announceKey :: NodeId -> IO ByteString
announceKey (NodeId nidBytes) = SHA256FFI.sha256 nidBytes

------------------------------------------------------------------------
-- Presence announcements (MVP-NET-DHT)
------------------------------------------------------------------------

-- | Build the 'Store' RPC for a sealed presence record under its slot key
-- ('UmbraVox.Network.DHT.Presence.sealPresence').  The key is registered
-- in 'dhSelfKeys' (see that field: the policy is not acted on yet).
announcePresence
    :: DHTState
    -> ByteString      -- ^ slot storage key
    -> SignedRecord    -- ^ sealed presence record
    -> IO DHTMessage
announcePresence st key record = do
    atomicModifyIORef' (dhSelfKeys st) $ \keys -> (Set.insert key keys, ())
    pure (Store (dhSelfId st) key (encodeRecord record))

------------------------------------------------------------------------
-- Presence publish/resolve rounds (MVP-NET-DHT)
------------------------------------------------------------------------

-- | Default presence record lifetime (1 hour).
defaultPresenceTTL :: Word64
defaultPresenceTTL = 3600

-- | Presence resolution errors.
data PresenceError
    = PresenceRecordError !RecordError
      -- ^ The record could not be built, decoded or verified.
    | PresenceNotFound
      -- ^ No value was stored under the capability key.
    deriving stock (Eq, Show)

-- | Publish one presence record: seal it for the slot of @capability@ in
-- the current epoch (presence v2: encrypted, signed by the slot key) and
-- issue 'Store' RPCs to the @k@ closest known peers.  Returns the number of
-- peers contacted.  The caller owns scheduling; announcements must be spaced
-- at least one second apart so receiving replay windows accept the strictly
-- increasing timestamps.
publishPresence
    :: DHTState
    -> ByteString      -- ^ owner identity Ed25519 secret seed
    -> ByteString      -- ^ capability
    -> ByteString      -- ^ endpoint payload
    -> Word64          -- ^ current POSIX seconds
    -> SendRPC
    -> IO (Either RecordError Int)
publishPresence st secret capability payload now sendRPC = do
    er <- sealPresence secret capability now defaultPresenceTTL payload
    case er of
        Left e -> pure (Left e)
        Right (key, record) -> do
            msg <- announcePresence st key record
            keyNodeId <- deriveNodeId key
            nodes <- findClosest (dhRoutingTable st) keyNodeId (dhtK (dhConfig st))
            mapM_ (\n -> sendRPC n msg) nodes
            pure (Right (length nodes))

-- | Resolve a contact's presence: look up the slot of @capability@ in the
-- current, previous and next epoch (records outlive their epoch, and clocks
-- differ), open the first record found with 'openPresence' (slot owner,
-- freshness, decryption, identity signature of the pinned owner) and return
-- its endpoint payload.  Fails closed.
resolvePresence
    :: DHTState
    -> ByteString      -- ^ pinned owner identity Ed25519 public key
    -> ByteString      -- ^ capability
    -> Word64          -- ^ current POSIX seconds
    -> SendRPC
    -> IO (Either PresenceError ByteString)
resolvePresence st pinned capability now sendRPC = go PresenceNotFound epochs
  where
    e = presenceEpoch now
    epochs = [e] ++ [e - 1 | e > 0] ++ [e + 1]
    go lastErr [] = pure (Left lastErr)
    go lastErr (ep : rest) = do
        mKeys <- deriveSlotKeys capability ep
        case mKeys of
            Nothing -> pure (Left (PresenceRecordError (RecordMalformed "bad capability")))
            Just keys -> do
                er <- iterativeFindValue (dhRoutingTable st) (dhConfig st) sendRPC
                    (skStorageKey keys)
                case er of
                    Left _ -> go lastErr rest
                    Right raw -> do
                        vr <- openPresence pinned keys now raw
                        case vr of
                            Right endpoints -> pure (Right endpoints)
                            Left err -> go (PresenceRecordError err) rest

------------------------------------------------------------------------
-- Message handling
------------------------------------------------------------------------

-- | Handle an incoming DHT message, returning a response if applicable.
--
-- Processes the message without an authenticated sender key; no routing
-- identity is asserted.  Transports that authenticate the peer's Noise
-- static key must use 'handleMessageWith' instead.
handleMessage :: DHTState -> DHTMessage -> Word64 -> IO (Maybe DHTMessage)
handleMessage st msg now = handleMessageWith st msg Nothing now

-- | Handle an incoming DHT message with an optionally authenticated
-- sender static public key.
--
-- When the transport supplies the sender's Noise static key (the key
-- that authenticated the encrypted channel), the claimed 'NodeId' must
-- equal @SHA-256(key)@.  A mismatch means the peer is presenting a
-- forged node id: the message is dropped without a response and the
-- routing table is not updated (Sybil resistance, M24.4).  Without a
-- key the message is processed as before.
handleMessageWith
    :: DHTState
    -> DHTMessage
    -> Maybe ByteString  -- ^ authenticated sender static public key
    -> Word64
    -> IO (Maybe DHTMessage)
handleMessageWith st msg mSenderKey now = handleMessageObserved st msg mSenderKey Nothing now

-- | 'handleMessageWith' with the address the transport saw the sender at
-- (WF-08, an 'ObservedAddr' request): the only message that uses it is
-- that request, answered with the address as the responder saw it; a
-- sender whose claimed 'NodeId' is not the handshake key's gets nothing.
handleMessageObserved
    :: DHTState
    -> DHTMessage
    -> Maybe ByteString  -- ^ authenticated sender static public key
    -> Maybe ByteString  -- ^ the sender's address as the transport saw it
    -> Word64
    -> IO (Maybe DHTMessage)
handleMessageObserved st msg mSenderKey mObserved now = do
    authOk <- case mSenderKey of
        Nothing  -> pure True
        Just key -> verifyNodeId (messageSender msg) key
    if not authOk
        then pure Nothing
        else do
            updateSender st msg mSenderKey now
            dispatchMessage st msg mObserved now

-- | Dispatch a message whose sender has been authenticated (if a key
-- was supplied) and recorded.
dispatchMessage :: DHTState -> DHTMessage -> Maybe ByteString -> Word64 -> IO (Maybe DHTMessage)
dispatchMessage st msg mObserved now =
    case msg of
        Ping _senderId ->
            return (Just (Pong (dhSelfId st)))

        -- WF-08: what address the responder sees the sender at; a
        -- transport that knows it answers, anything else (no address
        -- known) answers with the usual acknowledgement.
        ObservedAddr _senderId ->
            return (ObservedAddrReply (dhSelfId st) <$> mObserved)

        FindNode _senderId target -> do
            closest <- findClosestAddressed (dhRoutingTable st) target (dhtK (dhConfig st))
            return (Just (FindNodeReply (dhSelfId st) closest))

        SampleNodes senderId -> do
            sample <- sampleReply (dhSampleLimiter st) (dhRoutingTable st) senderId now
            return (Just (SampleNodesReply (dhSelfId st) sample))

        Store _senderId key value ->
            -- M40 closure: only authenticated, fresh, non-replayed records
            -- are stored.  Raw values are rejected without a response.
            -- Presence v2 (2026-12-16): the DHT stores presence records
            -- only, each under the key of its own slot owner, so only the
            -- holders of a slot's capability can write it.
            case decodeRecord value of
                Left _ -> pure Nothing
                Right record -> do
                    slotKey <- slotStorageKey (srOwner record)
                    verified <- if srNamespace record /= presenceNamespace
                                    || not (constantEq key slotKey)
                        then pure (Left (RecordMalformed "not a presence slot"))
                        else verifyRecord record now
                    case verified of
                        Left _ -> pure Nothing
                        Right () -> do
                            replay <- checkAndRecord (dhReplay st) record
                            case replay of
                                Left _ -> pure Nothing
                                Right () -> do
                                    _ <- localStore (dhStore st) key
                                        (encodeRecord record) (srExpiry record)
                                    pure Nothing

        FindValue _senderId key -> do
            mVal <- localLookup (dhStore st) key now
            case mVal of
                Just val ->
                    return (Just (FindValueReply (dhSelfId st) (Right val)))
                Nothing -> do
                    keyNodeId <- deriveNodeId key
                    closest <- findClosestAddressed (dhRoutingTable st) keyNodeId (dhtK (dhConfig st))
                    return (Just (FindValueReply (dhSelfId st) (Left closest)))

        -- Responses to our outgoing queries: no reply needed.
        Pong _           -> return Nothing
        FindNodeReply _ _ -> return Nothing
        FindValueReply _ _ -> return Nothing
        SampleNodesReply _ _ -> return Nothing
        ObservedAddrReply _ _ -> return Nothing

-- | Update the routing table with the sender's node information.
--
-- Extracts the sender 'NodeId' from any message type and inserts a
-- stub 'DHTNode' with the current timestamp.  The address is left
-- empty since the transport layer will associate addresses separately.
-- An authenticated sender key replaces the stored key; without one the
-- previously learned key and address are preserved.
updateSender :: DHTState -> DHTMessage -> Maybe ByteString -> Word64 -> IO ()
updateSender st msg mSenderKey now = do
    let senderId = messageSender msg
        rt = dhRoutingTable st
    existing <- lookupNode rt senderId
    let prevKey  = maybe BS.empty dhtPublicKey existing
        prevAddr = maybe "" dhtAddress existing
        senderNode = DHTNode
            { dhtNodeId    = senderId
            , dhtPublicKey = maybe prevKey id mSenderKey
            , dhtAddress   = prevAddr
            , dhtLastSeen  = now
            , dhtRTT       = Nothing
            }
    _ <- insertNode rt senderNode
    return ()

-- | Extract the sender 'NodeId' from a DHT message.
messageSender :: DHTMessage -> NodeId
messageSender (Ping nid)           = nid
messageSender (Pong nid)           = nid
messageSender (FindNode nid _)     = nid
messageSender (FindNodeReply nid _) = nid
messageSender (Store nid _ _)      = nid
messageSender (FindValue nid _)    = nid
messageSender (FindValueReply nid _) = nid
messageSender (SampleNodes nid)    = nid
messageSender (SampleNodesReply nid _) = nid
messageSender (ObservedAddr nid)   = nid
messageSender (ObservedAddrReply nid _) = nid

------------------------------------------------------------------------
-- Periodic maintenance
------------------------------------------------------------------------

-- | Perform periodic maintenance on the DHT state.
--
-- 1. Expire stale stored values via 'expireEntries'.
-- 2. Remove nodes whose 'dhtLastSeen' is older than
--    'dhtRefreshInterval' seconds ago from the routing table.
--
-- Returns @(expiredValues, staleNodes)@ — the number of expired
-- values and stale nodes removed.
maintain :: DHTState -> Word64 -> IO (Int, Int)
maintain st now = do
    -- Step 1: expire stale stored values.
    expiredCount <- expireEntries (dhStore st) now
    -- Step 2: evict stale nodes from routing table buckets.
    let rt = dhRoutingTable st
        refreshSecs = fromIntegral (dhtRefreshInterval (dhConfig st))
        cutoff = if now > refreshSecs then now - refreshSecs else 0
    buckets <- readIORef (rtBuckets rt)
    let staleNodes = concatMap (filter (\n -> dhtLastSeen n < cutoff) . kbEntries) buckets
    mapM_ (removeNode rt . dhtNodeId) staleNodes
    return (expiredCount, length staleNodes)

------------------------------------------------------------------------
-- Adaptive parameters (M24.6.6)
------------------------------------------------------------------------

-- | Suggested DHT parameters adapted to estimated network size.
-- Larger networks benefit from higher k (bucket size) and alpha
-- (parallel query) values to maintain lookup efficiency.
data AdaptiveParams = AdaptiveParams
    { apK     :: !Int    -- ^ suggested bucket size
    , apAlpha :: !Int    -- ^ suggested parallel queries
    } deriving stock (Show, Eq)

-- | Estimate the number of nodes in the network from the routing table.
--
-- Uses the density of the closest non-empty bucket to extrapolate.
-- Bucket @i@ covers a region of @2^i@ addresses in the XOR keyspace;
-- if it contains @n@ entries then the estimated total population is
-- @n * 2^(256 - i) / 2^i = n * 2^(256 - 2*i)@.  In practice we use
-- the simpler approximation @n * 2^i@ where @i@ is the index of the
-- closest non-empty bucket (higher index = closer = smaller region),
-- giving the density in the smallest observed neighbourhood.
--
-- Returns 0 if the routing table is empty.
estimateNetworkSize :: RoutingTable -> IO Int
estimateNetworkSize rt = do
    buckets <- readIORef (rtBuckets rt)
    -- Find the highest-index non-empty bucket (closest to self).
    let indexed = zip [0 :: Int ..] buckets
        nonEmpty = [(i, length (kbEntries b)) | (i, b) <- indexed
                                               , not (null (kbEntries b))]
    case nonEmpty of
        [] -> return 0
        _  -> do
            -- Use the closest (highest index) non-empty bucket.
            let (closestIdx, count) = last nonEmpty
            -- The bucket covers 2^(255 - closestIdx) of the keyspace.
            -- Density = count / 2^(255 - closestIdx); total = density * 2^256.
            -- Simplifies to: count * 2^(closestIdx + 1).
            -- Cap the shift to avoid absurd estimates on sparse tables.
            let shift = min closestIdx 30  -- cap to avoid overflow
            return (count * (2 ^ shift))

-- | Suggest DHT parameters based on estimated network size.
--
-- Small networks use conservative parameters; larger networks increase
-- bucket size and parallelism to keep lookup latency in O(log n).
suggestParams :: Int -> AdaptiveParams
suggestParams networkSize
    | networkSize < 100   = AdaptiveParams 10 2
    | networkSize < 1000  = AdaptiveParams 20 3
    | networkSize < 10000 = AdaptiveParams 20 5
    | otherwise           = AdaptiveParams 30 7

------------------------------------------------------------------------
-- Bootstrap (M24.4.6)
------------------------------------------------------------------------

-- | Bootstrap into the DHT network.
--
-- 1. For each bootstrap address, create a temporary 'DHTNode' with a
--    placeholder 'NodeId' (all zeros) and insert it into the routing
--    table.
-- 2. Perform an iterative FIND_NODE for our own 'NodeId' to discover
--    and populate nearby routing table buckets.
-- 3. Return the number of nodes discovered during the lookup.
bootstrap :: DHTState -> [String] -> SendRPC -> IO Int
bootstrap st addrs sendRPC = do
    -- Step 1: Insert bootstrap nodes with placeholder IDs.
    let placeholderId = NodeId (BS.replicate 32 0)
    mapM_ (\addr -> do
        let node = DHTNode
                { dhtNodeId    = placeholderId
                , dhtPublicKey = BS.empty
                , dhtAddress   = addr
                , dhtLastSeen  = 0
                , dhtRTT       = Nothing
                }
        _ <- insertNode (dhRoutingTable st) node
        return ()
        ) addrs
    -- Step 2: Iterative FIND_NODE for our own ID.
    discovered <- iterativeFindNode
        (dhRoutingTable st)
        (dhConfig st)
        sendRPC
        (dhSelfId st)
    -- Step 3: Return count of discovered nodes.
    return (length discovered)
