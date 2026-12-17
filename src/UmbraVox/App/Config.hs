-- SPDX-License-Identifier: Apache-2.0
-- | Domain configuration for UmbraVOX — independent of any TUI layer.
module UmbraVox.App.Config
    ( SessionId
    , ReachMode(..)
    , AppConfig(..)
    ) where

import Control.Concurrent (ThreadId)
import Control.Concurrent.MVar (MVar)
import Data.ByteString (ByteString)
import Data.IORef (IORef)
import Data.Map.Strict (Map)
import qualified Data.Set as Set
import UmbraVox.BuildProfile
    ( BuildPlugin, PluginManifest, PackagedPluginRuntime )
import UmbraVox.App.Types (SessionInfo)
import UmbraVox.Chat.Contacts (ContactList)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey)
import UmbraVox.Identity.Store (IdentityStore)
import UmbraVox.Identity.Pin (InvEndpoint(..))
import UmbraVox.Network.Rendezvous.Client (RendezvousTarget(..))
import UmbraVox.Network.LiveRelay.Protocol (RelayEntry(..))
import UmbraVox.Network.LiveRelay.Server (RelayService)
import UmbraVox.Protocol.Group (GroupId, GroupState)
import UmbraVox.Network.ProviderCatalog
    ( CachedTransportProvider, ProviderManifest, TransportProvider )
import UmbraVox.Network.Discovery (DiscoveryManager, DiscoverySource)
import UmbraVox.Network.MDNS (MDNSPeer)
import UmbraVox.Network.PeerManager (PeerManager)
import UmbraVox.Plugin.Types (PluginRegistry)
import UmbraVox.Storage.Anthony (AnthonyDB)
import UmbraVox.Storage.Class (StorageHandle)

type SessionId = Int

-- | The reach slider (owner decision 2026-12-17, OWNER-DECISIONS.md "Reach
-- modes: one slider").  One setting decides who may connect in and how
-- contacts are reached; it replaced the four connection modes (Swing,
-- Promiscuous, Selective, Chaste) and the Fast/Private setting.
--
-- * Selective: contacts, plus requests the user accepts or blocks (AT-06
--   W5; until requests exist, other keys are refused); direct, relays as a
--   backup; the DHT if the user said yes.
-- * Chaste (the default): contacts only; otherwise as Selective.
-- * Private: contacts only, through relays only; nothing is published to or
--   looked up in the DHT, no mDNS or peer exchange, no direct connection in
--   or out.  It needs a configured relay.
-- * Promiscuous: accepts any key; development builds only (the strict build
--   cannot select it and the MVP gate refuses it).
--
-- A stop changes no discovery or storage setting, except that Private stops
-- discovery while it is on; leaving Private turns nothing on by itself.
data ReachMode = Promiscuous | Selective | Chaste | Private
    deriving stock (Eq, Show, Enum, Bounded)

data AppConfig = AppConfig
    { cfgListenPort  :: IORef Int
    , cfgDisplayName :: IORef String
    , cfgIdentity    :: IORef (Maybe IdentityKey)
    , cfgSessions    :: IORef (Map SessionId SessionInfo)
    , cfgNextId      :: IORef SessionId
    , cfgDebugLogging :: IORef Bool
    , cfgDebugLogPath :: IORef FilePath
    -- Discovery settings
    , cfgMDNSEnabled :: IORef Bool
    , cfgPEXEnabled  :: IORef Bool
    , cfgDBEnabled   :: IORef Bool
    , cfgDBPath      :: IORef String
    , cfgPersistencePreference :: IORef (Maybe Bool)
    , cfgPackagedPluginCatalog :: IORef [(BuildPlugin, PluginManifest)]
    , cfgPackagedPluginRuntimeCatalog :: IORef [PackagedPluginRuntime]
    , cfgTransportProviderCatalog :: IORef [(TransportProvider, ProviderManifest)]
    , cfgTransportProviderRuntimeCatalog :: IORef [CachedTransportProvider]
    -- Discovery state
    , cfgListenerThread :: IORef (Maybe ThreadId)
    , cfgMDNSThread  :: IORef (Maybe ThreadId)
    , cfgMDNSPeers   :: IORef [MDNSPeer]
    -- Retention settings
    , cfgRetentionDays    :: IORef Int              -- days to keep messages (0 = forever)
    , cfgAutoSaveMessages :: IORef Bool             -- auto-save messages to DB
    , cfgAnthonyDB        :: IORef (Maybe AnthonyDB) -- DB handle
    -- Security
    -- M17.3: ephemeral override — when True all disk writes are skipped
    , cfgEphemeral        :: IORef Bool
    -- M17.2: abstract storage backend (in-memory or Anthony-backed)
    , cfgStorage          :: IORef StorageHandle
    -- M17.5: runtime plugin registry (persistence plugins, all disabled by default)
    , cfgPluginRegistry   :: IORef PluginRegistry
    -- M20.1.1: runtime log lock and PID tracker (replaces unsafePerformIO globals)
    , cfgLogLock          :: MVar ()
    , cfgLogWriterPID     :: IORef Int
    -- M24.2: unified peer discovery
    , cfgPeerManager         :: PeerManager
    , cfgDiscoveryManager    :: DiscoveryManager
    , cfgDiscoverySources    :: IORef (Set.Set DiscoverySource)
    , cfgDNSDiscoveryDomain  :: IORef (Maybe String)
    -- M24.4: DHT settings
    , cfgDHTEnabled          :: IORef Bool
    , cfgDHTBootstrapNodes   :: IORef [String]
    , cfgDHTPort             :: IORef Int
    -- DHT bootstrap from DNS TXT (owner decision 2026-12-16): the domain
    -- whose @_umbravox-dht@ record lists bootstrap nodes; Nothing queries
    -- nothing (configured only)
    , cfgDHTBootstrapDNS     :: IORef (Maybe String)
    -- MVP-ID-01/02: canonical in-memory contacts and the encrypted identity
    -- store handle (Nothing until unlock succeeds).  Contacts loaded from
    -- the store replace this list; they are never merged with untrusted
    -- discovery results.
    , cfgContacts            :: IORef ContactList
    , cfgIdentityStore       :: IORef (Maybe IdentityStore)
    -- MVP-GRP-01: live group state keyed by group id.  Group state is
    -- memory-only in the MVP profile (D04-A/D10-B); no roster, sender key
    -- or message history is persisted.
    , cfgGroups              :: IORef (Map GroupId GroupState)
    -- MVP-NET-DHT / MVP-NET-03: presence publication inputs.  Nothing is
    -- advertised until the user configures a reachable endpoint; the
    -- rendezvous service is opt-in and never required.
    , cfgAdvertisedEndpoints :: IORef [InvEndpoint]
    , cfgRendezvousTarget    :: IORef (Maybe RendezvousTarget)
    , cfgPresenceThread      :: IORef (Maybe ThreadId)
    -- T04 package 1 (doc/recovery/LIVE-RELAY.md): relays this client parks
    -- at for its contacts (configured; none by default), the port of its
    -- own relay for contacts (off by default), that relay once running and
    -- the entry it offers, offers learned from verified contacts' presence
    -- (by their Ed25519 key), and the parking workers by (relay key, slot).
    , cfgRelayEntries        :: IORef [RelayEntry]
    , cfgContactRelayPort    :: IORef (Maybe Int)
    , cfgContactRelay        :: IORef (Maybe (RelayService, RelayEntry))
    , cfgRelayOffers         :: IORef (Map ByteString RelayEntry)
    , cfgRelayParked         :: IORef (Map (ByteString, ByteString) ThreadId)
    , cfgRelayThread         :: IORef (Maybe (ThreadId, MVar ()))
      -- ^ the relay runtime's reconcile loop and its nudge (reconcile now)
    , cfgReachMode           :: IORef ReachMode
    , cfgContactRelays       :: IORef (Map ByteString [RelayEntry])
      -- ^ Relays each contact waits at, by full fingerprint bytes, from
      -- their presence (Fast); the path Private uses to reach them.
    , cfgSessionPeers        :: IORef (Map SessionId ByteString)
      -- ^ The contact (full fingerprint bytes) of each live session with a
      -- pinned contact, so a switch to Private can reconnect it by relay.
    , cfgPendingPlain        :: IORef (Map SessionId (MVar [ByteString]))
      -- ^ per session, the responder's messages before its sending chain;
      -- each MVar is held across a send and a flush of that session only,
      -- so none is lost or reordered and other sessions never wait
      -- ^ What a responder queued before the initiator's first message
      -- (no sending chain yet), sent when it arrives.
    }
