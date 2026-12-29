-- SPDX-License-Identifier: Apache-2.0
-- | Domain configuration for UmbraVOX — independent of any TUI layer.
module UmbraVox.App.Config
    ( SessionId
    , ReachMode(..)
    , RequestPolicy(..)
    , reachModeOf
    , currentReachMode
    , PathMode(..)
    , AppConfig(..)
    , BootstrapRun(..)
    , IdentityWarning(..)
    , PendingRequest(..)
    ) where

import UmbraVox.App.HelpControl (HelpControl)
import UmbraVox.App.RelayHealth (HealthMap)
import UmbraVox.App.Backoff (Misses)
import UmbraVox.App.KeepTable (KeepTable)
import UmbraVox.App.TitleSign (TitleState)
import Control.Concurrent (ThreadId)
import Control.Concurrent.MVar (MVar)
import Data.ByteString (ByteString)
import Data.IORef (IORef, readIORef)
import Data.Map.Strict (Map)
import Data.Word (Word64)
import qualified Data.Set as Set
import UmbraVox.Network.LookupCache (LookupCache)
import UmbraVox.BuildProfile
    ( BuildPlugin, PluginManifest, PackagedPluginRuntime )
import UmbraVox.App.Types (SessionInfo)
import UmbraVox.Chat.Contacts (ContactList)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey)
import UmbraVox.Identity.Store (IdentityStore, StoredContact)
import UmbraVox.Protocol.Knock (KnockState)
import UmbraVox.Identity.LiveCards (LiveCard)
import UmbraVox.Identity.Pin (Fingerprint, InvEndpoint(..))
import UmbraVox.Network.Rendezvous.Client (RendezvousTarget(..))
import UmbraVox.Network.LiveRelay.Protocol (RelayEntry(..))
import UmbraVox.Protocol.Group (GroupId, GroupState)
import UmbraVox.Network.ProviderCatalog
    ( CachedTransportProvider, ProviderManifest, TransportProvider )
import UmbraVox.Network.Discovery (DiscoveryManager, DiscoverySource)
import UmbraVox.Network.LocalNet (LanState)
import UmbraVox.Network.MDNS (MDNSPeer)
import UmbraVox.Network.PeerManager (PeerManager)
import UmbraVox.Plugin.Types (PluginRegistry)
import UmbraVox.Storage.Anthony (AnthonyDB)
import UmbraVox.Storage.Class (StorageHandle)

type SessionId = Int

-- | Who may send a contact request (owner decision MVP-S08, 2026-12-18:
-- named privacy stops are replaced by simple settings).  The user's
-- setting, kept in the encrypted identity store ('cfgRequestPolicy').
--
-- * 'RequestsNone' (the default): only contacts connect; a stranger is
--   refused, whatever knock they send.
-- * 'RequestsCard': contacts, plus a holder of the user's current contact
--   card (doc/recovery/CONTACT-CARD.md) can send a request the user
--   accepts, blocks or ignores; never an automatic acceptance.
--
-- Requests from anyone are not offered.  Requests from nearby users are
-- not a value of this setting: they are a ten-minute switch of their own
-- ("UmbraVox.App.Nearby").
data RequestPolicy = RequestsNone | RequestsCard
    deriving stock (Eq, Show, Enum, Bounded)

-- | The internal reach mode, derived from the two privacy settings
-- ('reachModeOf'); it is not a user setting and no stop is named in the
-- interface.  Strictest first.
--
-- * Penumbra: relay-only on.  Contacts only, through relays only; nothing
--   is published to or looked up in the DHT, no mDNS or peer exchange, no
--   direct connection in or out.  It needs a configured relay.
-- * Dusk: requests none (the default).  Only contacts connect; direct
--   first, relays as backup; the DHT and LAN if switched on.
-- * Twilight: requests card.  As Dusk, plus requests from holders of the
--   user's contact card.
--
-- Turning relay-only on turns the DHT and LAN switches off ('cfgWantDHT',
-- 'cfgWantLAN') and refuses both while it is on; no other change touches
-- them (L22-07), and no change ever turns either on.
data ReachMode = Penumbra | Dusk | Twilight
    deriving stock (Eq, Show, Enum, Bounded)

-- | The reach mode the two settings mean.
reachModeOf :: RequestPolicy -> Bool -> ReachMode
reachModeOf _ True = Penumbra
reachModeOf RequestsCard False = Twilight
reachModeOf RequestsNone False = Dusk

-- | The reach mode now in force.
currentReachMode :: AppConfig -> IO ReachMode
currentReachMode cfg = reachModeOf <$> readIORef (cfgRequestPolicy cfg) <*> readIORef (cfgRelayOnly cfg)

-- | Which paths reach a contact outside relay-only (owner decision
-- 2026-12-18, "Slider review findings" 4): direct first with relays as
-- backup (the default), or direct only (no relay joined, none parked at).
-- One setting whatever the privacy settings are; a change of them never
-- widens it.
data PathMode = DirectFirst | DirectOnly
    deriving stock (Eq, Show, Enum, Bounded)

-- | A contact request (owner decision 2026-12-18, CONTACT-CARD.md section
-- 4): an unknown identity that completed the handshake in Twilight (with
-- our card).  Its session lives here, out of the session list, until the
-- user accepts (it moves to 'cfgSessions'), blocks or ignores it; its
-- messages are held in the session's history, not shown.
data PendingRequest = PendingRequest
    { prX25519  :: !ByteString
    , prEd25519 :: !ByteString
    , prAddress :: !String
    , prSince   :: !Int
      -- ^ POSIX seconds
    , prByCard  :: !Bool
      -- ^ came with our contact card's knock
    , prByNearby :: !Bool
      -- ^ came from a nearby user (our announced ID)
    , prCard :: !(Maybe LiveCard)
      -- ^ the card it came with, as it was then; never written anywhere
    , prClaimedName :: !(Maybe String)
      -- ^ the display name the requester sent (L22-22): a claim, the first
      -- one wins, never logged
    , prSession :: !SessionInfo
    }

-- | A dial that another identity answered (refused; nothing was changed).
data IdentityWarning = IdentityWarning
    { iwContacts :: ![Fingerprint]     -- ^ the contacts the dial was pinned to
    , iwAt       :: !String            -- ^ where the other identity answered
    , iwClaimed  :: !(Maybe Fingerprint)
      -- ^ what it claimed to be; not proven
    } deriving stock (Eq)

-- | What a run keeps about imported bootstrap lists.
data BootstrapRun = BootstrapRun
    { brGeneration :: !Int
      -- ^ counts DHT starts and stops; an expiry watcher of an older one ends
    , brNames      :: !(Map String (Word64, Maybe String))
      -- ^ listed relay names looked up: when, and the public address
    , brLock       :: !(MVar ())
      -- ^ held over every DHT start and stop
    , brNoticed    :: !(Set.Set (ByteString, Bool))
      -- ^ lists whose expiry (True) or coming expiry was already said
    }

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
    , cfgLan         :: LanState
      -- ^ the local network and the run's Find Nearby consent (L22-17)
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
    -- WF-08 (2026-12-19): the address others see this client at, learned
    -- from DHT peers and verified against our own listener, published
    -- under the card when no endpoint is advertised.  Volatile: cleared
    -- when the listener restarts or the DHT stops, re-learned every
    -- announce round ('UmbraVox.Network.AddressLearn').
    , cfgLearnedEndpoint    :: IORef (Maybe InvEndpoint)
    , cfgRendezvousTarget    :: IORef (Maybe RendezvousTarget)
    , cfgPresenceThread      :: IORef (Maybe ThreadId)
    -- T04 package 1 (doc/recovery/LIVE-RELAY.md): relays this client parks
    -- at for its contacts (configured; none by default) and one parking
    -- worker per relay.
    , cfgRelayEntries        :: IORef [RelayEntry]
    , cfgBootstrapRun        :: IORef BootstrapRun
    , cfgRelayParked         :: IORef (Map ByteString ThreadId)
    , cfgRelayThread         :: IORef (Maybe (ThreadId, MVar ()))
      -- ^ the relay runtime's reconcile loop and its nudge (reconcile now)
    , cfgNetworkAssumed      :: IORef Bool
      -- ^ 'True': count a failed relay try without asking for a route.  Set
      -- by tests whose machine has only loopback; nothing else sets it.
    , cfgRequestPolicy       :: IORef RequestPolicy
      -- ^ The user's request setting (requests: none or card; kept in the
      -- identity store; none by default).  With 'cfgRelayOnly' it derives
      -- the reach mode ('currentReachMode').
    , cfgRelayOnly           :: IORef Bool
      -- ^ The user's relay-only setting (kept in the identity store; off
      -- by default).  On means the Penumbra reach mode: no direct
      -- connection in or out, no LAN, no DHT; it needs a configured relay.
    , cfgContactRelays       :: IORef (Map ByteString [RelayEntry])
      -- ^ Relays each contact waits at, by full fingerprint bytes, from
      -- their presence (Fast); the path relay-only uses to reach them.
    , cfgAnnouncedRelays     :: IORef (Maybe (Either String [RelayEntry]))
      -- ^ N1: the relays announced in the DHT, as the last listing found
      -- them ('Nothing' before one; 'Left' why none could be listed).
      -- Public data, no trust: none is used until the user adds it with
      -- the relays setting ('UmbraVox.TUI.RuntimeRelay.applyRelaySetting').
    , cfgAnnouncedRelaySel   :: IORef Int
      -- ^ The announced relay the Announced relays dialog selects.
    , cfgIdentityWarnings    :: IORef [IdentityWarning]
      -- ^ Identity-changed warnings the user has not dismissed; a contact
      -- named in one is not dialled.  Volatile: a lock clears them.
    , cfgSessionPeers        :: IORef (Map SessionId ByteString)
      -- ^ The contact (full fingerprint bytes) of each live session with a
      -- pinned contact, so a switch to Penumbra can reconnect it by relay.
    , cfgPendingPlain        :: IORef (Map SessionId (MVar [(Maybe Int, ByteString)]))
      -- ^ per session, the responder's messages before its sending chain;
      -- each MVar is held across a send and a flush of that session only,
      -- so none is lost or reordered and other sessions never wait
      -- ^ What a responder queued before the initiator's first message
      -- (no sending chain yet), sent when it arrives.
    , cfgWantDHT             :: IORef Bool
      -- ^ The user's DHT switch (off by default; kept in the identity
      -- store; a change of the privacy settings turns it off).  'cfgDHTEnabled' is whether it
      -- runs now.
    , cfgWantLAN             :: IORef Bool
      -- ^ The user's LAN (mDNS) switch, as 'cfgWantDHT'; 'cfgMDNSEnabled'
      -- is whether it runs now.
    , cfgFindable            :: IORef Bool
      -- ^ D22-06: announce this client as a findable DHT node (off by
      -- default; 'UmbraVox.App.Findable' says when it is in effect).
    , cfgPathMode            :: IORef PathMode
      -- ^ Direct first or direct only (kept in the identity store).
    , cfgOffline             :: IORef Bool
      -- ^ Go offline (this run only): no listener, no dial, no relay, DHT
      -- and LAN paused; the switches keep their values.
    , cfgKnock               :: KnockState
      -- ^ Knock keys, replay cache and start minute of the version 3
      -- handshake (owner decision 2026-12-18; HANDSHAKE-V3.md).
    , cfgDirectDials         :: IORef (Map ThreadId ())
      -- ^ Direct dials in flight, aborted when the stop becomes Penumbra
      -- or the user goes offline (security review 2026-12-17, H1).
    , cfgRelayHealth         :: IORef HealthMap
      -- ^ What this run knows of the relays it waited at.
    , cfgRelayDecoys         :: IORef [StoredContact]
      -- ^ Decoy slots (random capabilities, this run only) that pad the
      -- reservations at each relay (privacy review 2026-12-17, F9).
    , cfgReachFillers        :: IORef [ByteString]
      -- ^ Random tokens (this run only) that make up the card reach records
      -- to their fixed count ('UmbraVox.App.CardUse.reachTokens').
    , cfgRequests            :: IORef (Map SessionId PendingRequest)
      -- ^ Pending contact requests, at most 'maxPendingRequests'.
    , cfgLocked              :: IORef Bool
      -- ^ Locked (WF-09, UAT-23): the identity store is closed and every
      -- secret in reach is cleared; nothing connects, registers, publishes
      -- or starts until the passphrase unlocks the store again
      -- ('UmbraVox.TUI.RuntimeLock').  'cfgOffline' stays the user's own,
      -- weaker Go offline.
    , cfgLockGeneration      :: IORef Int
      -- ^ One more with every lock: network work begun under an older
      -- generation ('networkEpoch') registers nothing and shows nothing
      -- afterwards, also once unlocked ('UmbraVox.App.Shutdown').
    , cfgLookupCache         :: IORef LookupCache
      -- ^ N3: what recent lookups found (memory only; cleared at lock,
      -- offline, discovery off and relay-only).
    , cfgNameNotice          :: IORef (Maybe String)
      -- ^ A status line waiting to be shown: a contact's name was taken
      -- that no screen had shown (L22-22).  Cleared at lock.
    , cfgLockClosed          :: IORef Bool
      -- ^ The last lock closed open chats (L22-24); the empty pane says so.
    , cfgUnreachable         :: IORef (Maybe Fingerprint)
      -- ^ The contact the last connect could not reach (L22-24).  Both
      -- are memory only.
    , cfgPassphraseMisses    :: IORef Misses
      -- ^ Wrong passphrases at the passphrase questions of an open client
      -- (the cover, the locked screen, Change passphrase, Reset identity).
    , cfgArrived             :: IORef Bool
      -- ^ A message arrived since the screen was covered.
    , cfgKeep                :: IORef KeepTable
      -- ^ What keeps chats up ('UmbraVox.App.KeepSession'); memory only.
    , cfgHelp                :: IORef (Maybe HelpControl)
      -- ^ The helper runner of this app, if it runs one ('UmbraVox.App.Helping').
    , cfgTitle               :: IORef TitleState
      -- ^ The sign of a new message in the window title.
    }
