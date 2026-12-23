-- SPDX-License-Identifier: Apache-2.0
-- | DHT core types for Kademlia-style distributed hash table (M24.3.1).
--
-- Node identifiers are 256-bit values derived from SHA-256 of the
-- node's identity public key.  The XOR distance metric is used for
-- Kademlia routing.
module UmbraVox.Network.DHT.Types
    ( -- * Node identity
      NodeId(..)
    , xorDistance
    , deriveNodeId
    , deriveEphemeralNodeId
    , verifyNodeId
      -- * DHT nodes
    , DHTNode(..)
      -- * K-buckets
    , KBucket(..)
    , emptyKBucket
      -- * Messages
    , DHTMessage(..)
    , CheckAnswer(..)
    , AnnounceAnswer(..)
    , maxCheckHops
    , checkTokenLen
    , maxSampleNodes
    , maxStemHops
      -- * Configuration
    , DHTConfig(..)
    , defaultDHTConfig
    ) where

import Data.Bits (xor)
import Data.ByteString (ByteString)
import Data.Word (Word64)

import qualified Data.ByteString as BS

import qualified UmbraVox.Crypto.Generated.FFI.SHA256 as SHA256FFI

------------------------------------------------------------------------
-- Node identity
------------------------------------------------------------------------

-- | 256-bit node identifier derived from SHA-256(identity public key).
newtype NodeId = NodeId ByteString
    deriving stock (Eq, Ord, Show)

-- | XOR distance metric for Kademlia routing.
--
-- Returns a 32-byte ByteString representing the bitwise XOR of two
-- node identifiers.  The result is used to determine routing table
-- bucket placement and closest-node queries.
xorDistance :: NodeId -> NodeId -> ByteString
xorDistance (NodeId a) (NodeId b) =
    BS.pack (BS.zipWith xor a b)

-- | Derive a NodeId from an identity public key.
--
-- The node ID is simply SHA-256 of the raw public key bytes.  During
-- Noise IK handshake, the remote's claimed node ID is verified against
-- the handshake public key to prevent Sybil attacks.
deriveNodeId :: ByteString -> IO NodeId
deriveNodeId pubKey = NodeId <$> SHA256FFI.sha256 pubKey

-- | Derive an ephemeral NodeId using a per-boot salt (M27.2.2).
--
-- The salt prevents linking DHT presence to long-term identity across
-- sessions.  Each boot generates a fresh random salt, so the NodeId
-- changes every restart while remaining stable within a single session.
deriveEphemeralNodeId :: ByteString -> ByteString -> IO NodeId
deriveEphemeralNodeId pubKey bootSalt =
    NodeId <$> SHA256FFI.sha256 (pubKey <> bootSalt)

-- | Verify that a claimed NodeId matches the SHA-256 hash of the given
-- identity public key.  Returns True if valid.
verifyNodeId :: NodeId -> ByteString -> IO Bool
verifyNodeId (NodeId claimed) pubKey = (claimed ==) <$> SHA256FFI.sha256 pubKey

------------------------------------------------------------------------
-- DHT nodes
------------------------------------------------------------------------

-- | A node in the DHT network.
data DHTNode = DHTNode
    { dhtNodeId   :: !NodeId
    , dhtPublicKey :: !ByteString  -- ^ 32-byte static public key; empty when unknown
    , dhtAddress  :: !String       -- ^ host:port
    , dhtLastSeen :: !Word64       -- ^ POSIX seconds
    , dhtRTT      :: !(Maybe Int)  -- ^ round-trip time in microseconds
    } deriving stock (Show, Eq)

------------------------------------------------------------------------
-- K-buckets
------------------------------------------------------------------------

-- | A k-bucket entry with replacement cache.
--
-- Active entries are ordered most-recently-seen last (tail is freshest).
-- When the active list is full, new nodes go into the replacement cache
-- until an active node becomes unresponsive and is evicted.
data KBucket = KBucket
    { kbEntries     :: ![DHTNode]   -- ^ active nodes, max k
    , kbReplacement :: ![DHTNode]   -- ^ replacement cache, max k
    } deriving stock (Show, Eq)

-- | An empty k-bucket with no entries and no replacements.
emptyKBucket :: KBucket
emptyKBucket = KBucket [] []

------------------------------------------------------------------------
-- Messages
------------------------------------------------------------------------

-- | DHT RPC messages.
--
-- All messages carry the sender's NodeId for routing table updates.
-- Messages are serialized as compact binary over Noise IK channels
-- (no cleartext DHT traffic).
data DHTMessage
    = Ping          !NodeId
    | Pong          !NodeId
    | FindNode      !NodeId !NodeId             -- ^ sender, target
    | FindNodeReply !NodeId ![DHTNode]          -- ^ sender, closest k nodes
    | Store         !NodeId !ByteString !ByteString  -- ^ sender, key, value
    | FindValue     !NodeId !ByteString         -- ^ sender, key
    | FindValueReply !NodeId !(Either [DHTNode] ByteString)
                                                -- ^ sender, nodes or value
    | SampleNodes   !NodeId                     -- ^ sender (node exchange)
    | SampleNodesReply !NodeId ![DHTNode]       -- ^ sender, at most 'maxSampleNodes'
    | ObservedAddr  !NodeId                     -- ^ sender: what address do you see me at? (WF-08)
    | ObservedAddrReply !NodeId !ByteString     -- ^ sender, the requester's address as the
                                                --   responder saw it ('UmbraVox.Network.DHT.RPC.encodeObservedAddr')
    | StemStore     !NodeId !ByteString !ByteString !Int
                                                -- ^ sender, key, value, hops taken so far
                                                --   (Dandelion++ publication, at most 'maxStemHops')
    | StemCheck     !NodeId !ByteString !ByteString !Int
                                                -- ^ sender, token, key, claimed hops: ask
                                                --   whether a record arrived (D22-07), and poll
    | StemCheckReply !NodeId !ByteString !CheckAnswer
                                                -- ^ sender, token, what is known so far
    | AnnounceSelf  !NodeId !Int                -- ^ sender, its DHT port: check it at my
                                                --   source address and list me (D22-06)
    | AnnounceSelfReply !NodeId !AnnounceAnswer
    | ListRelays    !NodeId                     -- ^ sender: the relay announcements this node keeps (N1)
    | ListRelaysReply !NodeId ![ByteString]     -- ^ sender, at most 'maxRelayReply' raw records
                                                --   ('UmbraVox.Network.DHT.RelayAnnounce')
    deriving stock (Show, Eq)

-- | The answer to an 'AnnounceSelf'.
data AnnounceAnswer
    = AnnounceListed
    | AnnounceUnreachable          -- ^ no node with that key answered there
    | AnnounceRefused              -- ^ a port not allowed, or a limit
    deriving stock (Show, Eq)

-- | The answer of a 'StemCheck'.
data CheckAnswer
    = CheckPending                -- ^ not known yet: ask again
    | CheckFound !ByteString      -- ^ the record under the key
    | CheckMissing                -- ^ nothing was found
    deriving stock (Show, Eq)

-- | Hops a 'StemCheck' may name; a node that receives one at the limit
-- looks the key up itself.
maxCheckHops :: Int
maxCheckHops = 6

-- | Bytes of the token that tells the polls of one check apart.
checkTokenLen :: Int
checkTokenLen = 16

-- | Most nodes in a 'SampleNodesReply'; a longer reply does not decode
-- (doc/recovery/NODE-EXCHANGE.md section 3).
maxSampleNodes :: Int
maxSampleNodes = 16

-- | Stem hops a 'StemStore' may name; a node that receives one at the limit
-- fluffs it (stores it) instead of forwarding it, so a stem cannot loop
-- (doc/recovery/NODE-EXCHANGE.md section 4).
maxStemHops :: Int
maxStemHops = 10

------------------------------------------------------------------------
-- Configuration
------------------------------------------------------------------------

-- | DHT configuration parameters.
data DHTConfig = DHTConfig
    { dhtK                 :: !Int      -- ^ bucket size (default 20)
    , dhtAlpha             :: !Int      -- ^ parallel queries (default 3)
    , dhtRefreshInterval   :: !Int      -- ^ bucket refresh seconds (3600)
    , dhtRepublishInterval :: !Int      -- ^ value republish seconds (3600)
    , dhtExpireInterval    :: !Int      -- ^ stored value TTL seconds (86400)
    , dhtBootstrapNodes    :: ![String] -- ^ initial bootstrap addresses
    } deriving stock (Show, Eq)

-- | Sensible defaults for DHT operation.
defaultDHTConfig :: DHTConfig
defaultDHTConfig = DHTConfig
    { dhtK                 = 20
    , dhtAlpha             = 3
    , dhtRefreshInterval   = 3600
    , dhtRepublishInterval = 3600
    , dhtExpireInterval    = 86400
    , dhtBootstrapNodes    = []
    }
