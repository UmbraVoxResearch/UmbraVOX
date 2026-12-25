-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE LambdaCase #-}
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
    , resolvePresenceExpiry
    , resolvePresenceAll
      -- * Relay announcements (NODE-EXCHANGE.md section 5, N1)
    , publishRelayAnnounce
    , listAnnouncedRelays
    , handleMessage
    , handleMessageWith
    , handleMessageObserved
      -- * Dandelion++ publication (NODE-EXCHANGE.md section 4)
    , StemOutcome(..)
      -- * Publishing for a relay client (D22-08)
    , clientRecord
    , publishForClient
    , relayStem
    , forwardStep
    , publicationRetryDue
    , fluffKeeping
    , fluffRecord
    , runDueFailSafes
    , dueChecks
    , stemCheck
    , maintain
    , bootstrap
    , estimateNetworkSize
    , suggestParams
    ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (foldM, unless, void, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Either (isRight)
import Data.Maybe (isJust, isNothing)
import Data.List (sortOn, transpose)
import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.List.NonEmpty as NonEmpty
import Data.Ord (Down(..))
import Data.Word (Word64)

import qualified UmbraVox.Crypto.Generated.FFI.SHA256 as SHA256FFI
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import qualified Data.Set as Set

import UmbraVox.Network.Dandelion (stemJitter)
import UmbraVox.Network.DHT.Lookup
    ( SendRPC
    , iterativeFindNode
    , iterativeFindValue
    , iterativeFindValues
    )
import UmbraVox.Network.DHT.RoutingTable
    ( RoutingTable(..)
    , newRoutingTable
    , insertNode
    , removeNode
    , findClosestAddressed
    , lookupNode
    , connectedAddress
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
import UmbraVox.Network.DHT.NodeExchange (randomSample)
import UmbraVox.Network.DHT.SelfAnnounce
    ( Announcer, SelfAnnouncer, defaultAnnounceLimits, handleAnnounce, newAnnouncer, newSelfAnnouncer )
import UmbraVox.Network.DHT.RelayAnnounce
    ( AnnounceEntry(..), AnnounceSource(..), RelayAnnounceIndex, admitAnnounceList, announcedRecords
    , announceSlotKey, checkAnnouncement, maxRelayReply, newRelayAnnounceIndex
    , rememberAnnouncement, relayAnnounceNamespace, signAnnouncement )
import UmbraVox.Crypto.ConstantTime (constantEq)
import UmbraVox.Network.DHT.Netgroup (netgroupOfAddress)
import UmbraVox.Network.DHT.RPC (decodeObservedAddr)
import UmbraVox.Network.DHT.Stem
import UmbraVox.Network.DHT.StemCheck
import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Network.DHT.Types
    ( NodeId(..)
    , DHTNode(..)
    , KBucket(..)
    , DHTConfig(..)
    , DHTMessage(..)
    , deriveNodeId
    , deriveEphemeralNodeId
    , verifyNodeId
    , maxStemHops
    , CheckAnswer(..)
    , maxCheckHops
    , checkTokenLen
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
      -- stem-routed: since 2026-12-19 a publication goes through a stem
      -- ('publishOwn': a 'StemStore' to a successor of the epoch) or is
      -- held back; this node never stores them from its own address, and
      -- its fail-safe does not either ('settleMissing').  A relayed
      -- 'StemStore' under one of them is this node's own record
      -- coming back through a stem and is refused ('relayStem').
    , dhSelfKeys     :: !(IORef (Set.Set ByteString))
      -- | Who was last answered a 'SampleNodes' and when (node exchange).
    , dhSampleLimiter :: !SampleLimiter
      -- | Dandelion++: the stem graph, the fail-safes and the relay limits
      -- ("UmbraVox.Network.DHT.Stem").
    , dhStem :: !StemState
      -- | The relay announcements this node kept, for 'ListRelays'
      -- (N1, "UmbraVox.Network.DHT.RelayAnnounce").
    , dhRelayAnnounces :: !RelayAnnounceIndex
      -- | D22-06: the checks of announcing clients, and this node's own
      -- announcement ("UmbraVox.Network.DHT.SelfAnnounce").
    , dhAnnouncer :: !Announcer
    , dhSelfAnnounce :: !SelfAnnouncer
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
    stem <- newStemState
    relayAnnounces <- newRelayAnnounceIndex
    setConnectedSource stem (connectedAddress rt)
    announcer <- newAnnouncer defaultAnnounceLimits
    selfAnnounce <- newSelfAnnouncer
    return DHTState
        { dhConfig       = cfg
        , dhRoutingTable = rt
        , dhStore        = vs
        , dhSelfId       = selfId
        , dhReplay       = replay
        , dhSelfKeys     = selfKeys
        , dhSampleLimiter = sampleLimiter
        , dhStem         = stem
        , dhRelayAnnounces = relayAnnounces
        , dhAnnouncer    = announcer
        , dhSelfAnnounce = selfAnnounce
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
-- own ID, storing our presence) are the ones Dandelion++ stem-routes.
-- A 'Store' of our own presence goes as a 'StemStore' ('publishOwn'); a
-- self-lookup still goes to the closest nodes (lookups through a relay
-- follow the MVP, N3).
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
-- ('UmbraVox.Network.DHT.Presence.sealPresence') and register the key in
-- 'dhSelfKeys' before the record is published ('publishPresence' calls
-- this first, then 'publishOwn'): the routing policy classifies a store
-- to it as stem-routed, and 'relayStem' refuses such a key, so a path
-- that comes back to the publisher stops here.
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
-- send it through a Dandelion++ stem ('publishOwn').  Returns the number
-- of successors it was handed to: 1, or 0 when it is held back
-- ('publicationHold' says why); 'Left' when it could not be sealed.  The
-- caller owns scheduling; announcements must be spaced at least one second
-- apart so receiving replay windows accept the strictly increasing
-- timestamps.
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
            _ <- announcePresence st key record
            Right <$> publishOwn st key record now sendRPC

------------------------------------------------------------------------
-- Dandelion++ publication (NODE-EXCHANGE.md section 4)
------------------------------------------------------------------------

-- | What became of a 'StemStore' at this node.
data StemOutcome
    = StemRefused                    -- ^ nothing kept, nothing relayed
    | StemFluffed                    -- ^ kept here and stored at the closest nodes
    | StemForwarded !NodeId          -- ^ on its way to this successor
    deriving stock (Eq, Show)

-- | Our own record on its way: the record goes as a 'StemStore' (hop count
-- 'bumpHops' of 0)
-- to one successor of the epoch ('ownOrder': either of them, chosen per
-- record), to the next when that one does not acknowledge.  Once a
-- successor acknowledged it, its arrival check is scheduled from the time
-- of that acknowledgement ('trySuccessors', 'dueChecks').  The record is never stored from this node's
-- own address (N2; UAT-18): with fewer than 'minStemNetworks' networks,
-- with the list of own checks full or with no successor acknowledging, it is
-- held back and nothing is kept.  Returns the successors it was handed to
-- (1 or 0).
publishOwn :: DHTState -> ByteString -> SignedRecord -> Word64 -> SendRPC -> IO Int
publishOwn st key record now sendRPC = do
    let value = encodeRecord record
    nodes <- dialableNodes (dhRoutingTable st)
    enough <- enoughNetworks (dhStem st) nodes
    room <- ownChecksRoom (ssChecks (dhStem st))
    if not enough
        then holdBack st key value HoldNetworks
        else if not room
            then holdBack st key value HoldBusy
            else do
                order <- ownOrder =<< stemSuccessors (dhStem st) nodes now
                mAcked <- trySuccessors st key record order sendRPC
                case mAcked of
                    Nothing -> holdBack st key value HoldSilent
                    Just (storer, ackedAt) -> do
                        registered <- addOwnCheck (ssChecks (dhStem st)) ackedAt key value
                            storer False
                        countStemmed (dhStem st)
                        -- A list that filled while the record was on its
                        -- way: it is gone, and nothing will check it.
                        if registered
                            then noteSent (dhStem st) key
                            else noteHold (dhStem st) key HoldUnconfirmed
                        pure 1

-- | Hold an own record back: nothing sent from here, nothing kept.  It is
-- given to the user's relay when there is one ('orRelay').
holdBack :: DHTState -> ByteString -> ByteString -> PublishHold -> IO Int
holdBack st key value why = do
    sent <- orRelay st key value why
    unless sent (countDeferred (dhStem st))
    pure 0

-- | The last resort for an own record: the user's relay ('viaRelay'), else
-- it stays as @why@ says.  True when a relay accepted it.
orRelay :: DHTState -> ByteString -> ByteString -> PublishHold -> IO Bool
orRelay st key value why = do
    sent <- viaRelay (dhStem st) value
    noteHold (dhStem st) key (if sent then HoldRelayed else why)
    pure sent

-- | The storage key and the record of @value@ when a relay may publish it for
-- a client: a presence record only (contact and card reach records), well
-- signed, fresh and within the size bound.  Relay announcements and anything
-- else: Nothing.
clientRecord :: ByteString -> Word64 -> IO (Maybe (ByteString, SignedRecord))
clientRecord value now = case decodeRecord value of
    Right r | srNamespace r == presenceNamespace -> do
        key <- slotStorageKey (srOwner r)
        verified <- verifyRecord r now
        pure (either (const Nothing) (const (Just (key, r))) verified)
    _ -> pure Nothing

-- | Publish a client's record through this node's own stem, under the gate of
-- its own records: never a 'Store' from here, no fail-safe and no arrival
-- check, nothing shown to this node's user.  True when a successor
-- acknowledged it.
publishForClient :: DHTState -> ByteString -> Word64 -> IO Bool
publishForClient st value now = clientRecord value now >>= \case
    Nothing -> pure False
    Just (key, record) -> do
        stopped <- checksStopped (ssChecks (dhStem st))
        own <- Set.member key <$> readIORef (dhSelfKeys st)
        nodes <- dialableNodes (dhRoutingTable st)
        enough <- enoughNetworks (dhStem st) nodes
        mSend <- installedSender (dhStem st)
        case mSend of
            Just send | not stopped, not own, enough -> do
                digest <- SHA256FFI.sha256 value
                kept <- noteClientRecord (dhStem st) digest (srExpiry record) now
                if not kept then pure False else do
                    order <- ownOrder =<< stemSuccessors (dhStem st) nodes now
                    isJust <$> trySuccessors st key record order send
            _ -> pure False

-- | Whether something held back is to be tried again now rather than at
-- the next announce period (of @period@ seconds): the node's networks
-- allow it and 'claimEarlyRetry' grants it.  For the next maintenance
-- round, so the node recovers when its networks return.
publicationRetryDue :: Word64 -> DHTState -> IO Bool
publicationRetryDue period st = do
    enough <- enoughNetworks (dhStem st) =<< dialableNodes (dhRoutingTable st)
    if enough then claimEarlyRetry (dhStem st) period else pure False

-- | 'StemStore' to each successor in @order@ until one acknowledges: that
-- successor and the time of that acknowledgement by the stem's clock, or Nothing when none
-- did.  A successor that acknowledges is taken at its word: one that
-- refuses the record (over the budget, see 'relayStem') is answered like
-- one that took it ('UmbraVox.Network.DHT.Transport'); this node's
-- arrival check then reports the record as not confirmed.
trySuccessors :: DHTState -> ByteString -> SignedRecord -> [DHTNode] -> SendRPC
              -> IO (Maybe (DHTNode, Word64))
trySuccessors _ _ _ [] _ = pure Nothing
trySuccessors st key record (s : rest) sendRPC = do
    hops <- bumpHops (dhStem st) maxStemHops 0
    r <- try (sendRPC s (StemStore (dhSelfId st) key (encodeRecord record) hops))
            :: IO (Either SomeException (Maybe DHTMessage))
    if acknowledged r
        then Just . (,) s <$> stemNow (dhStem st)
        else trySuccessors st key record rest sendRPC

-- | Store a record without a stem: kept here when the replay window
-- admits it ('keepRecordE'), and 'Store'd at the @k@ closest addressed
-- nodes through @sendRPC@ ('fluffRecord'), which shows those nodes this
-- node's address.  A record the window refuses as a replay (a newer
-- record of its owner is kept here) is not sent on, so no storer is
-- asked to keep what is refused here, and 'Left' says so; any other
-- refusal of the window (it is full) keeps nothing here, but the record
-- still goes to the peers, where it exists nowhere else (review of A5
-- part 4, N1 of the fourth review, 2026-12-19: a publisher whose window
-- was full counted its record announced while nothing was kept and
-- nothing was sent).  Returns whether it was kept here and the peers
-- asked; 'Left' when neither.  The path of a relay announcement and of
-- the fail-safe of a relayed record, never of a record of this node's own.
fluffKeeping :: DHTState -> ByteString -> SignedRecord -> SendRPC
             -> IO (Either RecordError (Bool, Int))
fluffKeeping st key record sendRPC = do
    kept <- keepRecordE st (Just AnnounceOwn) key record
    case kept of
        Left RecordReplay -> pure (Left RecordReplay)
        _ -> do
            n <- fluffRecord st key record sendRPC
            pure $ case kept of
                Right () -> Right (True, n)
                Left e   -> if n > 0 then Right (False, n) else Left e

-- | The fan-out of a fluff: 'Store' a record at the @k@ closest
-- addressed nodes through @sendRPC@; the peers asked.  Keeps nothing
-- here ('fluffKeeping' and 'fluffHere' do, first).
fluffRecord :: DHTState -> ByteString -> SignedRecord -> SendRPC -> IO Int
fluffRecord st key record sendRPC = do
    nodes <- closestNodes st key
    mapM_ (sendStore st key record sendRPC) nodes
    pure (length nodes)

-- | Send one 'Store', ignoring a peer that fails.
sendStore :: DHTState -> ByteString -> SignedRecord -> SendRPC -> DHTNode -> IO ()
sendStore st key record sendRPC node =
    void (try (sendRPC node (Store (dhSelfId st) key (encodeRecord record)))
            :: IO (Either SomeException (Maybe DHTMessage)))

-- | The @k@ closest addressed nodes of the routing table to a key.
closestNodes :: DHTState -> ByteString -> IO [DHTNode]
closestNodes st key = do
    keyNodeId <- deriveNodeId key
    findClosestAddressed (dhRoutingTable st) keyNodeId (dhtK (dhConfig st))

-- | A 'StemStore' received here.  A record under a key of this node's own
-- slot ('dhSelfKeys') is refused outright, nothing consumed: a stem path
-- can come back to the publisher (a successor is never the sender itself,
-- but with two successors and few dialable nodes the path is a walk over
-- the same nodes; in a three-node clique it is back at hop 2), and the
-- publisher would otherwise keep its own record and fan 'Store's out to
-- the closest nodes from its own address, counted stemmed (review of A5
-- part 4, B1 of the fourth review, 2026-12-19).  The transport
-- acknowledges the refusal like a relay, so the previous hop registers
-- its fail-safe and the record reaches the DHT through it.  Otherwise the
-- sender must be authenticated by the transport, the record passes
-- 'checkedRecord' and the sender is within its budget ('admitRelay':
-- one per sender at every hop, the hop count being the sender's claim).
-- A relay announcement is refused: only presence records travel a stem.
-- Nothing of a refused record is kept or relayed.  An admitted record is
-- routed ('routeRecord'): fluffed here or forwarded.
relayStem
    :: DHTState
    -> Maybe ByteString   -- ^ the sender's transport-authenticated key
    -> NodeId             -- ^ the sender
    -> ByteString         -- ^ key
    -> ByteString         -- ^ value (an encoded record)
    -> Int                -- ^ hops taken so far
    -> Word64
    -> IO StemOutcome
relayStem st mSender sender key value hops now = do
    selfKeys <- readIORef (dhSelfKeys st)
    -- A record published for a client that comes back is refused too.
    forClient <- SHA256FFI.sha256 value >>= \d -> isClientRecord (dhStem st) d now
    if Set.member key selfKeys || forClient
        then pure StemRefused
        else do
            mRecord <- checkedRecord st key value now
            case mRecord of
                Nothing -> pure StemRefused
                Just record
                    -- A relay announcement is stored by its announcer
                    -- alone: the index counts the network it came from.
                    | srNamespace record == relayAnnounceNamespace -> pure StemRefused
                    | hops > maxStemHops -> pure StemRefused
                    | otherwise -> do
                        allowed <- case mSender of
                            Nothing -> pure False
                            Just _  -> admitRelay (dhStem st) sender now
                        if not allowed
                            then pure StemRefused
                            else routeRecord st sender key record hops now

-- | Route an admitted record: fluffed here with the coin, at the hop
-- limit, when there is no successor or when the fail-safe list is full
-- (a record is never dropped for the lack of a slot); otherwise the
-- record goes to the successor mapped from the sender (in the background,
-- after the jitter, 'forwardStep'), which registers the fail-safe once
-- that successor acknowledged it.
routeRecord :: DHTState -> NodeId -> ByteString -> SignedRecord -> Int -> Word64
            -> IO StemOutcome
routeRecord st sender key record hops now = do
    coin <- if hops >= maxStemHops then pure True else shouldFluff (dhStem st)
    room <- failSafesRoom (dhStem st)
    mSucc <- if coin || not room
        then pure Nothing
        else do
            nodes <- dialableNodes (dhRoutingTable st)
            successorFor (dhStem st) nodes now sender
    case mSucc of
        Nothing -> fluffHere st key record >> pure StemFluffed
        Just next -> do
            _ <- forkIO (forwardStep st key record hops next)
            pure (StemForwarded (dhtNodeId next))

-- | Forward a relayed record one hop further, after the jitter: the
-- 50-500 ms 'stemJitter' draws are waited here, before the send (review
-- of A5 part 4, B1 of the fifth review, 2026-12-19: the draw was
-- discarded and every relayed record left at once).  A successor that
-- acknowledges it is taken at its word: the fail-safe is
-- registered then, with the time of the acknowledgement, so that a
-- successor that is gone (the send then waits for the transport's connect
-- and exchange timeouts, twice, past the fail-safe window) cannot end the
-- timer while the record is still on its way; when the list filled in the
-- meantime the record is fluffed here as well.  One that does not
-- acknowledge it (down, over its budget, refusing it) makes this node
-- fluff it once, here, and nothing is registered.
forwardStep :: DHTState -> ByteString -> SignedRecord -> Int -> DHTNode -> IO ()
forwardStep st key record hops next = do
    stemJitter >>= threadDelay
    stopped <- checksStopped (ssChecks (dhStem st))
    unless stopped (forwardNow st key record hops next)

-- | The send of 'forwardStep', after its jitter.
forwardNow :: DHTState -> ByteString -> SignedRecord -> Int -> DHTNode -> IO ()
forwardNow st key record hops next = do
    mSend <- readIORef (ssSend (dhStem st))
    onward <- bumpHops (dhStem st) maxStemHops hops
    acked <- case mSend of
        Nothing   -> pure False
        Just send -> acknowledged <$> try (send next (StemStore (dhSelfId st) key (encodeRecord record) onward))
    if not acked
        then fluffHere st key record
        else do
            ackedAt <- stemNow (dhStem st)
            registered <- addFailSafe (dhStem st) key (encodeRecord record) ackedAt
            unless registered (fluffHere st key record)

-- | Whether a successor took what it was sent (any acknowledgement).
acknowledged :: Either SomeException (Maybe DHTMessage) -> Bool
acknowledged (Right (Just _)) = True
acknowledged _                = False

-- | Fluff a checked record here: kept now, and when the replay window
-- admitted it 'Store'd at the closest addressed nodes in the background
-- (a relayed request is acknowledged at once; the fan-out is this node's
-- own work).  A record the replay window refuses is not sent on.
fluffHere :: DHTState -> ByteString -> SignedRecord -> IO ()
fluffHere st key record = do
    -- Presence only ('relayStem' refuses announcements): nothing to index.
    kept <- keepRecord st Nothing key record
    mSend <- readIORef (ssSend (dhStem st))
    case (kept, mSend) of
        (True, Just send) -> void (forkIO (void (fluffRecord st key record send)))
        _                 -> pure ()

-- | Run the fail-safes of relayed records whose timer ended by @now@,
-- oldest record of an owner first ('dueFailSafes'): a record found under
-- its key that is this very record is left alone; anything else (not
-- found, another value, a failed lookup) stores it here and at the closest
-- nodes through @sendRPC@, so a stem node that dropped records cannot hide
-- a user.  Returns how many were kept here: a record the replay window
-- refuses (an older record of its owner was kept here) is not one of them,
-- nor is one the window is too full to keep, which still goes to the peers
-- ('fluffKeeping').  One record whose settlement throws does not cost the
-- others theirs: each is settled on its own and an exception counts as not
-- kept.  The lookup leaves from this node's own address and converges on
-- the closest nodes, which are the storers (threat model A69, residual;
-- the node's own records are checked through a stem, 'dueChecks').
runDueFailSafes :: DHTState -> SendRPC -> Word64 -> IO Int
runDueFailSafes st send now = do
    due <- dueFailSafes (dhStem st) now
    kept <- mapM (\kv -> try (settle st now send kv) :: IO (Either SomeException Bool)) due
    pure (length [() | Right True <- kept])

-- | Whether what a lookup found under a record's slot is that record's
-- successor: the same namespace and owner, not older, and validly signed
-- and fresh.  A storer knows the owner and timestamp, so anything less
-- than the signature lets it forge one and hide the user.
superseded :: Word64 -> ByteString -> SignedRecord -> IO Bool
superseded now found mine = case decodeRecord found of
    Right r | srNamespace r == srNamespace mine, srOwner r == srOwner mine
            , srTimestamp r >= srTimestamp mine -> isRight <$> verifyRecord r now
    _ -> pure False

-- | One fail-safe: 'True' when the record was kept here.  The local
-- store counts as found (a node that fluffed itself has it).
settle :: DHTState -> Word64 -> SendRPC -> (ByteString, ByteString) -> IO Bool
settle st now send (key, value) = do
    mine <- localLookup (dhStore st) key now
    if maybe False (`constantEq` value) mine
        then pure False
        else do
            found <- try (iterativeFindValue (dhRoutingTable st) (dhConfig st) send key)
                    :: IO (Either SomeException (Either [DHTNode] ByteString))
            case (found, decodeRecord value) of
                (Right (Right v), _) | constantEq v value -> pure False
                (_, Right record) -> do
                    later <- either (const (pure False)) (\v -> superseded now v record)
                        (either (const (Left [])) id found)
                    if later
                        then pure False
                        else either (const False) fst <$> fluffKeeping st key record send
                _ -> pure False

------------------------------------------------------------------------
-- The arrival check (D22-07, "UmbraVox.Network.DHT.StemCheck")

-- | The checks of this node's own records that are due by @now@, as
-- actions: each asks through the stem and may take 'checkEntrySeconds', so
-- the caller runs them apart.
dueChecks :: DHTState -> SendRPC -> Word64 -> IO [IO ()]
dueChecks st send now =
    map (runOwnCheck st send) <$> dueOwnChecks (ssChecks (dhStem st)) now

-- | Ask whether an own record arrived, through a successor that did not
-- take it.  Not confirmed the first time: the record goes once more, through
-- the successor asked, and is checked through another.  Not confirmed again:
-- it is reported.  This node never looks the key up or stores it itself.
runOwnCheck :: DHTState -> SendRPC -> OwnCheck -> IO ()
runOwnCheck st send own = do
    stopped <- checksStopped (ssChecks (dhStem st))
    unless stopped (ownCheckNow st send own)

-- | 'runOwnCheck' while the service runs.
ownCheckNow :: DHTState -> SendRPC -> OwnCheck -> IO ()
ownCheckNow st send own = do
    nodes <- dialableNodes (dhRoutingTable st)
    now <- stemNow (dhStem st)
    mChecker <- checkerFor (dhStem st) nodes now (ocStorer own)
    confirmed <- maybe (pure False) (askOwn st send own now) mChecker
    enough <- enoughNetworks (dhStem st) nodes
    case (confirmed, mChecker, decodeRecord (ocValue own)) of
        (True, _, _) -> pure ()
        (False, Just checker, Right record)
            | enough, not (ocSecond own) -> resendOwn st send own record checker
        _ -> void (orRelay st (ocKey own) (ocValue own) HoldUnconfirmed)

-- | One check: True when the record, or a later one of this node under the
-- same key, came back.
askOwn :: DHTState -> SendRPC -> OwnCheck -> Word64 -> DHTNode -> IO Bool
askOwn st send own now checker = do
    token <- randomBytes checkTokenLen
    hops <- bumpHops (dhStem st) maxCheckHops 0
    let ask = Asking
            { asSend = send, asClock = stemNow (dhStem st)
            , asDeadline = now + checkEntrySeconds, asSelf = dhSelfId st
            , asToken = token, asKey = ocKey own, asHops = hops }
    answer <- askThrough (ssChecks (dhStem st)) ask checker
    case (answer, decodeRecord (ocValue own)) of
        (Just (CheckFound found), Right record)
            | constantEq found (ocValue own) -> pure True
            | otherwise -> superseded now found record
        _ -> pure False

-- | The second sending of an own record.
resendOwn :: DHTState -> SendRPC -> OwnCheck -> SignedRecord -> DHTNode -> IO ()
resendOwn st send own record via = do
    mAcked <- trySuccessors st (ocKey own) record [via] send
    registered <- case mAcked of
        Nothing -> pure False
        Just (storer, ackedAt) ->
            addOwnCheck (ssChecks (dhStem st)) ackedAt (ocKey own) (ocValue own) storer True
    unless registered (void (orRelay st (ocKey own) (ocValue own) HoldUnconfirmed))

-- | A 'StemCheck' received here: the answer known so far for a poll, else
-- the check is taken up in the background and answered pending.  Refused
-- (not answered) without an authenticated sender or over a limit
-- ('openCheck').  A key of this node's own slot is taken like any other,
-- after the same jitter; it is only never looked up or answered from here,
-- so the previous hop cannot tell this node from a relay by an answer.
stemCheck
    :: DHTState -> Maybe ByteString -> NodeId -> ByteString -> ByteString -> Int -> Word64
    -> IO (Maybe DHTMessage)
stemCheck st mSender sender token key hops now
    | isNothing mSender || hops > maxCheckHops = pure Nothing
    | otherwise = do
        opened <- openCheck (ssChecks (dhStem st)) sender token key now
        case opened of
            OpenRefused -> pure Nothing
            OpenKnown answer -> pure (Just (reply answer))
            OpenNew expires -> do
                _ <- forkIO (runCheckHop st sender token key hops expires)
                pure (Just (reply CheckPending))
  where
    reply = StemCheckReply (dhSelfId st) token

-- | The work of one hop: after the jitter, look the key up here or ask the
-- successor mapped from the sender; here as well when there is none or it
-- does not answer.
runCheckHop :: DHTState -> NodeId -> ByteString -> ByteString -> Int -> Word64 -> IO ()
runCheckHop st sender token key hops expires = do
    stemJitter >>= threadDelay
    stopped <- checksStopped (ssChecks (dhStem st))
    unless stopped (checkHopNow st sender token key hops expires)

-- | 'runCheckHop' after its jitter.
checkHopNow :: DHTState -> NodeId -> ByteString -> ByteString -> Int -> Word64 -> IO ()
checkHopNow st sender token key hops expires = do
    own <- Set.member key <$> readIORef (dhSelfKeys st)
    coin <- checkLooksUp (ssChecks (dhStem st))
    now <- stemNow (dhStem st)
    mSend <- readIORef (ssSend (dhStem st))
    mNext <- if (coin || hops >= maxCheckHops) && not own
        then pure Nothing
        else do
            nodes <- dialableNodes (dhRoutingTable st)
            successorFor (dhStem st) nodes now sender
    answer <- case (mSend, mNext) of
        (Just send, Just next) -> askOnward send next
        _ -> pure Nothing
    case answer of
        Just CheckPending -> pure ()
        Just found -> finish =<< checkedAnswer st key found
        Nothing -> case mSend of
            Just send | not own -> finish =<< lookupAnswer st send key
            _ -> pure ()
  where
    finish = finishCheck (ssChecks (dhStem st)) sender token expires
    askOnward send next = do
        onwardToken <- randomBytes checkTokenLen
        onward <- bumpHops (dhStem st) maxCheckHops hops
        askThrough (ssChecks (dhStem st)) Asking
            { asSend = send, asClock = stemNow (dhStem st), asDeadline = expires
            , asSelf = dhSelfId st, asToken = onwardToken, asKey = key, asHops = onward } next

-- | The end of a check path: the record under the key, from this store or
-- from a lookup.
lookupAnswer :: DHTState -> SendRPC -> ByteString -> IO CheckAnswer
lookupAnswer st send key = do
    now <- stemNow (dhStem st)
    local <- localLookup (dhStore st) key now
    value <- case local of
        Just v -> pure (Just v)
        Nothing -> do
            found <- try (iterativeFindValue (dhRoutingTable st) (dhConfig st) send key)
                :: IO (Either SomeException (Either [DHTNode] ByteString))
            pure $ case found of
                Right (Right v) -> Just v
                _ -> Nothing
    maybe (pure CheckMissing) (checkedAnswer st key . CheckFound) value

-- | Only a presence record passes along a check path: anything else found
-- under the key is nothing, so a check is no general lookup through others.
checkedAnswer :: DHTState -> ByteString -> CheckAnswer -> IO CheckAnswer
checkedAnswer st key (CheckFound value) = do
    now <- stemNow (dhStem st)
    mRecord <- checkedRecord st key value now
    pure $ case mRecord of
        Just r | srNamespace r == presenceNamespace -> CheckFound value
        _ -> CheckMissing
checkedAnswer _ _ other = pure other

-- | Resolve a contact's presence: look up the slot of @capability@ in the
-- current, previous and next epoch (records outlive their epoch, and clocks
-- differ), open what each lookup found with 'openPresence' (slot owner,
-- freshness, decryption, identity signature of the pinned owner), the newest
-- first ('openNewest'), and return the endpoint payload of the first that
-- opens.  Fails closed.
resolvePresence
    :: DHTState
    -> ByteString      -- ^ pinned owner identity Ed25519 public key
    -> ByteString      -- ^ capability
    -> Word64          -- ^ current POSIX seconds
    -> SendRPC
    -> IO (Either PresenceError ByteString)
resolvePresence st pinned capability now sendRPC =
    fmap fst <$> resolvePresenceExpiry st pinned capability now sendRPC

-- | 'resolvePresence', with the expiry of the record that was opened.
resolvePresenceExpiry
    :: DHTState -> ByteString -> ByteString -> Word64 -> SendRPC
    -> IO (Either PresenceError (ByteString, Word64))
resolvePresenceExpiry st pinned capability now sendRPC = go PresenceNotFound epochs
  where
    e = presenceEpoch now
    epochs = [e] ++ [e - 1 | e > 0] ++ [e + 1]
    go lastErr [] = pure (Left lastErr)
    go lastErr (ep : rest) = do
        mKeys <- deriveSlotKeys capability ep
        case mKeys of
            Nothing -> pure (Left (PresenceRecordError (RecordMalformed "bad capability")))
            Just keys -> do
                er <- iterativeFindValues (dhRoutingTable st) (dhConfig st) sendRPC
                    (skStorageKey keys)
                case er of
                    Left _ -> go lastErr rest
                    Right raws -> openNewest pinned keys now raws
                        >>= either (\err -> go (PresenceRecordError err) rest) (pure . Right)

-- | 'resolvePresenceExpiry' that asks all three epochs whatever it finds,
-- so that it looks like a lookup of a key nobody holds ("DHT.Decoy").
-- @found@ is called once: with the record that opens ('openNewest'), when it does,
-- or with the last error at the end.
resolvePresenceAll
    :: DHTState -> ByteString -> ByteString -> Word64 -> SendRPC
    -> (Either PresenceError (ByteString, Word64) -> IO ()) -> IO ()
resolvePresenceAll st pinned capability now sendRPC found = go False PresenceNotFound epochs
  where
    e = presenceEpoch now
    epochs = [e] ++ [e - 1 | e > 0] ++ [e + 1]
    go done lastErr [] = unless done (found (Left lastErr))
    go done lastErr (ep : rest) = do
        mKeys <- deriveSlotKeys capability ep
        case mKeys of
            Nothing -> unless done (found (Left (PresenceRecordError (RecordMalformed "bad capability"))))
            Just keys -> do
                er <- iterativeFindValues (dhRoutingTable st) (dhConfig st) sendRPC (skStorageKey keys)
                case er of
                    Left _ -> go done lastErr rest
                    Right raws -> openNewest pinned keys now raws >>= \case
                        Right opened -> do
                            unless done (found (Right opened))
                            go True lastErr rest
                        Left err -> go done (PresenceRecordError err) rest

-- | The values of one lookup round, tried newest claimed time first (values
-- that do not decode last): the endpoints and expiry of the first that
-- 'openPresence' accepts.  A claimed time only orders the tries, so a forged
-- one costs one failed check; there are at most alpha values.  When none
-- opens, the error is that of the first value given (the closest node's).
openNewest
    :: ByteString -> SlotKeys -> Word64 -> NonEmpty ByteString
    -> IO (Either RecordError (ByteString, Word64))
openNewest pinned keys now values@(closest :| _) =
    go (RecordMalformed "no record") (sortOn (Down . claimed) (NonEmpty.toList values))
  where
    claimed = either (const Nothing) (Just . srTimestamp) . decodeRecord
    go err [] = pure (Left err)
    go err (raw : rest) = openPresence pinned keys now raw >>= \case
        -- A record that opens decodes.
        Right endpoints -> pure (fmap (\r -> (endpoints, srExpiry r)) (decodeRecord raw))
        Left e -> go (if raw == closest then e else err) rest

------------------------------------------------------------------------
-- Relay announcements (NODE-EXCHANGE.md section 5, N1)
------------------------------------------------------------------------

-- | Peers asked for their relay announcements in one listing round.
relayListPeers :: Int
relayListPeers = 3

-- | Publish a relay's announcement (N1): sign it for the announcer's own
-- slot ('signAnnouncement'), keep it here and 'Store' it at the @k@
-- closest addressed nodes ('fluffKeeping'; a public relay's address is
-- what it announces, so no stem).  Returns whether it was kept here and
-- the peers asked, as 'fluffKeeping' does ('Left' when it was neither
-- kept nor sent, or for a bad secret or entry), so the caller can say
-- what became of it.  The caller owns scheduling: announcements at least
-- one second apart, as presence (the replay window).
publishRelayAnnounce
    :: DHTState
    -> ByteString      -- ^ the relay's X25519 secret key (32 bytes)
    -> AnnounceEntry
    -> Word64          -- ^ now (POSIX seconds)
    -> SendRPC
    -> IO (Either RecordError (Bool, Int))
publishRelayAnnounce st secret entry now sendRPC = do
    er <- signAnnouncement secret entry now
    case er of
        Left e -> pure (Left e)
        Right (key, record) -> fluffKeeping st key record sendRPC

-- | List the relay announcements of the network as this node sees it:
-- ask up to 'relayListPeers' random dialable nodes ('ListRelays'), keep
-- the records that are the peer's own answer ('ListRelaysReply' from the
-- node asked) and check each one here ('checkAnnouncement': its own
-- slot, fresh, well signed, a payload that decodes).  At most
-- 'maxRelayReply' distinct entries, taken from the answers in turn (the
-- first record of each peer, then the second), so one peer asked cannot
-- fill the list and hide what the others returned.  A listing
-- is no trust: the relay is authenticated by the handshake when the
-- user adds it and a client connects.
listAnnouncedRelays
    :: DHTState
    -> SendRPC
    -> Word64          -- ^ now (POSIX seconds)
    -> IO [AnnounceEntry]
listAnnouncedRelays st sendRPC now = do
    nodes <- dialableNodes (dhRoutingTable st)
    peers <- randomSample relayListPeers nodes
    answers <- mapM (askPeer st sendRPC) peers
    foldM (keepFresh now) [] (concat (transpose answers))

-- | One peer's records: a 'ListRelaysReply' that names the peer asked.
askPeer :: DHTState -> SendRPC -> DHTNode -> IO [ByteString]
askPeer st send peer = do
    r <- try (send peer (ListRelays (dhSelfId st)))
    pure $ case r :: Either SomeException (Maybe DHTMessage) of
        Right (Just (ListRelaysReply sender records)) | sender == dhtNodeId peer -> records
        _ -> []

-- | One more raw record: kept when it is a fresh announcement under its
-- own slot and names an entry not listed yet; at most 'maxRelayReply'.
keepFresh :: Word64 -> [AnnounceEntry] -> ByteString -> IO [AnnounceEntry]
keepFresh now acc raw =
    case decodeRecord raw of
        Left _ -> pure acc
        Right _ | length acc >= maxRelayReply -> pure acc
        Right record -> do
            key <- announceSlotKey (srOwner record)
            ok <- checkAnnouncement key raw now
            pure $ case ok of
                Just (entry, _) | entry `notElem` acc -> acc ++ [entry]
                _ -> acc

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
            dispatchMessage st msg mSenderKey mObserved now

-- | Dispatch a message whose sender has been authenticated (if a key
-- was supplied) and recorded.
dispatchMessage :: DHTState -> DHTMessage -> Maybe ByteString -> Maybe ByteString -> Word64
                -> IO (Maybe DHTMessage)
dispatchMessage st msg mSender mObserved now =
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
            -- M40 closure: only presence records under their own slot,
            -- fresh and well signed ('checkedRecord'), are kept, and
            -- only once (the replay window).  A refused one is not
            -- answered; the transport acknowledges it like an accepted one.
            checkedThen st key value now
                (void . keepRecord st (announceSource mObserved) key)

        -- Dandelion++ (NODE-EXCHANGE.md section 4): a record on its way
        -- through a stem, relayed or fluffed ('relayStem'); acknowledged
        -- at once, the relay runs on in the background.
        StemStore sender key value hops ->
            relayStem st mSender sender key value hops now >> pure Nothing

        -- D22-07: an arrival check on its way through a stem.
        StemCheck sender token key hops ->
            stemCheck st mSender sender token key hops now

        -- D22-06: check a client's DHT port at its source address and
        -- list it.
        AnnounceSelf _senderId port -> do
            answer <- handleAnnounce (dhAnnouncer st) (dhRoutingTable st) mSender mObserved port now
            return (Just (AnnounceSelfReply (dhSelfId st) answer))

        -- N1: the relay announcements this node keeps, at most once per
        -- requester per interval (a refused request gets an empty list).
        ListRelays senderId -> do
            allowed <- admitAnnounceList (dhRelayAnnounces st) senderId now
            records <- if allowed then announcedRecords (dhRelayAnnounces st) now else pure []
            return (Just (ListRelaysReply (dhSelfId st) records))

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
        AnnounceSelfReply _ _ -> return Nothing
        ListRelaysReply _ _ -> return Nothing
        StemCheckReply _ _ _ -> return Nothing

-- | The checks every record passes before this node keeps or relays it:
-- a record under the key of its own slot (so only the holders of a
-- slot's capability, or the announcer, can write it), fresh and well
-- signed ('verifyRecord').  Two namespaces are kept: presence v2
-- ('slotStorageKey') and relay announcements (N1,
-- 'UmbraVox.Network.DHT.RelayAnnounce.checkAnnouncement', which also
-- checks the payload).  Nothing is recorded here; 'keepRecord' keeps the
-- replay window.
checkedRecord :: DHTState -> ByteString -> ByteString -> Word64 -> IO (Maybe SignedRecord)
checkedRecord _st key value now =
    case decodeRecord value of
        Left _ -> pure Nothing
        Right record
            | srNamespace record == relayAnnounceNamespace -> do
                ok <- checkAnnouncement key value now
                pure (fmap snd ok)
            | otherwise -> do
                slotKey <- slotStorageKey (srOwner record)
                verified <- if srNamespace record /= presenceNamespace
                                || not (constantEq key slotKey)
                    then pure (Left (RecordMalformed "not a presence slot"))
                    else verifyRecord record now
                pure (either (const Nothing) (const (Just record)) verified)

-- | Where a 'Store' came from, for the announcement index: the network of
-- the address the transport saw, 'Nothing' (not indexed) when it saw none.
announceSource :: Maybe ByteString -> Maybe AnnounceSource
announceSource mObserved = do
    (_, address) <- decodeObservedAddr =<< mObserved
    AnnounceFrom <$> netgroupOfAddress address

-- | 'checkedRecord', then what to do with the record.
checkedThen :: DHTState -> ByteString -> ByteString -> Word64
            -> (SignedRecord -> IO ()) -> IO (Maybe DHTMessage)
checkedThen st key value now act = do
    mRecord <- checkedRecord st key value now
    case mRecord of
        Nothing    -> pure Nothing
        Just record -> act record >> pure Nothing

-- | Keep a checked record: the replay window first (a record seen before
-- from this owner is refused), then the store under its expiry.  The
-- window's refusal is returned ('keepRecord' turns it into 'False').
keepRecordE :: DHTState -> Maybe AnnounceSource -> ByteString -> SignedRecord
            -> IO (Either RecordError ())
keepRecordE st mSource key record = do
    replay <- checkAndRecord (dhReplay st) record
    case replay of
        Left e -> pure (Left e)
        Right () -> do
            _ <- localStore (dhStore st) key (encodeRecord record) (srExpiry record)
            -- A relay announcement this node kept is also what it lists
            -- (N1), within the bound of its source's network; one from an
            -- address nobody observed is not listed.  The index drops it
            -- when it is no longer fresh.
            when (srNamespace record == relayAnnounceNamespace) $
                mapM_ (\source -> rememberAnnouncement (dhRelayAnnounces st) source key
                                    (encodeRecord record)) mSource
            pure (Right ())

-- | 'keepRecordE' as a yes.
keepRecord :: DHTState -> Maybe AnnounceSource -> ByteString -> SignedRecord -> IO Bool
keepRecord st mSource key record =
    either (const False) (const True) <$> keepRecordE st mSource key record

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
messageSender (StemStore nid _ _ _)     = nid
messageSender (StemCheck nid _ _ _)     = nid
messageSender (StemCheckReply nid _ _)  = nid
messageSender (AnnounceSelf nid _)     = nid
messageSender (AnnounceSelfReply nid _) = nid
messageSender (ListRelays nid)         = nid
messageSender (ListRelaysReply nid _)  = nid

------------------------------------------------------------------------
-- Periodic maintenance
------------------------------------------------------------------------

-- | Perform periodic maintenance on the DHT state.
--
-- 1. Expire stale stored values via 'expireEntries'.
-- 2. Remove nodes whose 'dhtLastSeen' is older than
--    'dhtRefreshInterval' seconds ago from the routing table.
-- 3. Pick the Dandelion++ stem successors again when the epoch ended.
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
    -- Step 3: the stem successors of a new epoch (Dandelion++).
    nodes <- dialableNodes rt
    _ <- rotateIfDue (dhStem st) nodes now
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
