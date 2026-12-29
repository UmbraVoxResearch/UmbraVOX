-- SPDX-License-Identifier: Apache-2.0
-- | The privacy settings (owner decision MVP-S08, 2026-12-18: the named
-- stops are replaced by simple settings; owner decisions 2026-12-17,
-- OWNER-DECISIONS.md "Slider names, defaults and switches"; T04 item 5 and
-- "Private mode details").
--
-- Two settings, kept in the encrypted identity store:
--
-- * requests: none (the default: only contacts connect) or card (contacts,
--   plus a holder of the user's current contact card arrives as a request
--   the user answers; doc/recovery/CONTACT-CARD.md; TUI.Requests).
-- * relay-only: off (the default: direct first, relays as a backup; the DHT
--   and LAN if switched on) or on:
--
--   * it cannot be turned on without a configured relay;
--   * turning it on stops DHT participation, presence publication, mDNS and
--     peer exchange, closes every direct session and reconnects those
--     contacts through the relays they are known to wait at;
--   * while it is on, direct connections in and out, DHT participation,
--     mDNS and peer exchange are refused (see the guards in RuntimeNetwork,
--     RuntimeCommand and Network.Listener).
--
-- The two settings give the internal reach mode ('reachModeOf'): relay-only
-- is Penumbra, card requests Twilight, none Dusk.  No setting, configuration
-- line or switch makes the listener accept or queue a stranger, and no
-- interface names a stop (the status bar shows the settings).
--
-- Turning relay-only on turns the DHT and LAN switches off and stores them
-- off; any other change leaves them as they are (L22-07).  No change ever
-- turns a switch on or asks anything (no prompts).  Turning requests off closes the sessions that
-- are not with a contact, so the setting applies to every peer at once.
-- Every change the user makes is kept in the identity store.
module UmbraVox.TUI.RuntimeReach
    ( setRequestPolicy
    , setRelayOnly
    , setPrivacyFor
    , toggleRequestPolicy
    , toggleRelayOnly
    , toggleNearbyRequests
    , togglePathMode
    , pathModeLabel
    , goOffline
    , goOnline
    , resumeNetworking
    , toggleOffline
    ) where

import Control.Monad (forM_, when)
import Data.ByteString (ByteString)
import Data.List (intercalate, isPrefixOf)
import Data.IORef (atomicModifyIORef', readIORef, writeIORef)
import Data.Maybe (catMaybes)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

import UmbraVox.Network.LookupCache (clearLookupCache)
import UmbraVox.App.HelpControl (HelpControl(..))
import UmbraVox.App.HelpRules (HelpAnswer(..))
import UmbraVox.App.KeepSession (keepOffline)
import UmbraVox.App.Nearby (nearbyRemaining, startNearbyRequests, stopNearbyRequests)
import UmbraVox.App.Relays (hasRelay)
import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.App.Shutdown (closeRequestsWhere, closeTaken, lockedRefused, takeSessions)
import UmbraVox.App.Switches
    ( SaveProblem(..), dhtKey, findableKey, lanKey, requestsKey, relayOnlyKey, requestPolicyName, withSaveNote
    , storePathMode, storePrivacy, storeSettings )
import UmbraVox.BuildProfile
    ( BuildPluginId(..), buildSupportsDiscovery, pluginEnabled, pluginUnavailableStatus )
import UmbraVox.Crypto.Signal.X3DH (IdentityKey)
import UmbraVox.Identity.Pin (Fingerprint(..))
import UmbraVox.Identity.Store (StoredContact(..), identityStoreContacts)
import UmbraVox.Network.Discovery (DiscoverySource(..))
import UmbraVox.Network.TransportClass (anyInfo)
import UmbraVox.TUI.Actions.Session (abortDirectDials)
import UmbraVox.TUI.Requests (closeAllRequests, closeRequestsFor)
import UmbraVox.TUI.RuntimeEvent (RuntimeEvent(..), applyRuntimeEvents)
import UmbraVox.TUI.RuntimeNetwork
    ( redialContact, getOrCreateIdentity, startDHTParticipation, startPresenceSync
    , stopPresenceSync, stopRunningDHT, syncListener )
import UmbraVox.TUI.RuntimeRelay (ensureRelayRuntime, nudgeRelayRuntime, stopRelayRuntime)
import UmbraVox.TUI.RuntimeSettings (restartMDNS, stopMDNSManager)
import UmbraVox.TUI.Types

status :: AppState -> String -> IO ()
status st m = applyRuntimeEvents st [EventSetStatus m]

-- | The Privacy panel's entry 1: requests none <-> card.
toggleRequestPolicy :: AppState -> IO ()
toggleRequestPolicy st = do
    old <- readIORef (cfgRequestPolicy (asConfig st))
    let new = if old == RequestsNone then RequestsCard else RequestsNone
    applyFromPanel st (setRequestPolicy st new) (requestPolicyStatus new)

-- | The Privacy panel's row for nearby requests (A8, L22-05): on for ten
-- minutes, or off again.  Not a value of the request setting.
toggleNearbyRequests :: AppState -> IO ()
toggleNearbyRequests st = do
    let cfg = asConfig st
    left <- nearbyRemaining cfg
    if left > 0
        then do
            stopNearbyRequests cfg
            status st "Nearby requests OFF"
        else startNearbyRequests cfg >>= status st . either id (const
            "Nearby requests ON: identity open to devices on your network, 10 min")

-- | The Privacy panel's entry 2: relay-only off <-> on.  Without a relay
-- it is refused and nothing changes.
toggleRelayOnly :: AppState -> IO ()
toggleRelayOnly st = do
    old <- readIORef (cfgRelayOnly (asConfig st))
    let new = not old
    applyFromPanel st (setRelayOnly st new) (relayOnlyStatus new)

-- | One line saying what the request policy does.
requestPolicyStatus :: RequestPolicy -> String
requestPolicyStatus RequestsNone = "REQUESTS: NONE: only your contacts can connect"
requestPolicyStatus RequestsCard =
    "REQUESTS: CARD: contacts, plus requests from holders of your contact card (k)"

-- | One line saying what relay-only does.
relayOnlyStatus :: Bool -> String
relayOnlyStatus True = "RELAY-ONLY: ON: contacts through relays only; no LAN, no DHT, no direct connection"
relayOnlyStatus False = "RELAY-ONLY: OFF: direct first, relays as a backup"

-- | A change from the Privacy panel.  A build without runtime selection of
-- the privacy settings applies the defaults instead and says so; otherwise
-- the change is applied and reported: the setting, the sessions it closed,
-- the switches it turned off and a failed save.
applyFromPanel :: AppState -> IO (Either String (Int, String)) -> String -> IO ()
applyFromPanel st change what
    | not (pluginEnabled PluginConnectionModeSelection) = do
        _ <- setPrivacyFor True st RequestsNone False
        status st (pluginUnavailableStatus PluginConnectionModeSelection)
    | otherwise = do
        wasRelayOnly <- readIORef (cfgRelayOnly (asConfig st))
        helped <- helpingNow (asConfig st)
        r <- change
        (lead, kept) <- stillOn (asConfig st) wasRelayOnly
        off <- helpingEnded (asConfig st) (helped && not wasRelayOnly)
        status st $ case r of
            Left e -> e
            Right (n, note) -> (if null note then "" else "NOT SAVED: ") ++ lead ++ what
                ++ (if n > 0 then "; " ++ show n ++ " session(s) closed" else "")
                ++ kept ++ off ++ note

-- | Whether this computer is set to help others.
helpingNow :: AppConfig -> IO Bool
helpingNow cfg = readIORef (cfgHelp cfg) >>= maybe (pure False) (fmap (on . fst) . hcView)
  where
    on a = a `elem` [HelpEveryone, HelpCode]

-- | More privacy switches helping off; the words for the status line.
helpingEnded :: AppConfig -> Bool -> IO String
helpingEnded cfg helped = do
    private <- readIORef (cfgRelayOnly cfg)
    if not (private && helped) then pure "" else do
        saved <- readIORef (cfgHelp cfg) >>= maybe (pure True) (\control -> hcAnswer control HelpOff)
        pure ("; helping others off" ++ if saved then "" else " now, but this could not be saved")

-- | What a change left running, as (words before the change, words after
-- it).  Relay-only turns the DHT and LAN off; any other change names first
-- what is still published or on, so that a cut line keeps it.
stillOn :: AppConfig -> Bool -> IO (String, String)
stillOn cfg wasRelayOnly = do
    relayOnly <- readIORef (cfgRelayOnly cfg)
    dht <- readIORef (cfgWantDHT cfg)
    lan <- readIORef (cfgWantLAN cfg)
    requests <- readIORef (cfgRequestPolicy cfg)
    let names = [ "Internet discovery" | dht ] ++ [ "Find Nearby" | lan ]
    pure $ if relayOnly /= wasRelayOnly
        then ("", if relayOnly then "; DHT and LAN off" else "")
        else ((if dht && requests == RequestsCard then "Publishing under your card's slot. " else "")
            ++ (if null names then "" else "Still on: " ++ intercalate ", " names ++ ". "), "")

-- | Select who may send a request and keep it; 'Right' with the number of
-- requests and sessions the change closed, 'Left' with the reason when
-- refused, and nothing changes then.
setRequestPolicy :: AppState -> RequestPolicy -> IO (Either String (Int, String))
setRequestPolicy st policy = do
    relayOnly <- readIORef (cfgRelayOnly (asConfig st))
    setPrivacyFor True st policy relayOnly

-- | Turn relay-only on or off and keep it; as 'setRequestPolicy'.  On
-- without a configured relay is refused.
setRelayOnly :: AppState -> Bool -> IO (Either String (Int, String))
setRelayOnly st relayOnly = do
    policy <- readIORef (cfgRequestPolicy (asConfig st))
    setPrivacyFor True st policy relayOnly

-- | Apply the two privacy settings with every side effect.  @persist@
-- False applies them for this run only and leaves the store alone (the
-- requests and relay-only options; security review 2026-12-17, M4).  The
-- 'String' is a note for the status line when a save failed (M2), else
-- empty.  'Left' with the reason when refused (relay-only without a
-- configured relay), and nothing changes then.
--
-- Order: the settings first, so nothing restarted below publishes and a
-- session that finishes connecting now is refused where it registers
-- ('addSessionFor', security review H1).
setPrivacyFor :: Bool -> AppState -> RequestPolicy -> Bool -> IO (Either String (Int, String))
setPrivacyFor persist st policy relayOnly = do
    let cfg = asConfig st
    oldPolicy <- readIORef (cfgRequestPolicy cfg)
    oldRelayOnly <- readIORef (cfgRelayOnly cfg)
    relay <- hasRelay cfg
    let changed = (policy, relayOnly) /= (oldPolicy, oldRelayOnly)
        entering = relayOnly && not oldRelayOnly
    if not changed then pure (Right (0, ""))
    else if entering && not relay
        then pure (Left "Relay-only needs a relay first (relays option or Settings > Discovery > 7)")
        else do
            writeIORef (cfgRequestPolicy cfg) policy
            writeIORef (cfgRelayOnly cfg) relayOnly
            -- Requests the new setting does not take close with it
            -- (CONTACT-CARD.md); with requests set to card a card request
            -- stays, relay-only or not (it arrives through a relay there).
            requestsClosed <- closeRequestsFor cfg policy
            (closed, reconnect) <-
                if entering then enterRelayOnly st else do
                    n <- if takesRequests oldPolicy && not (takesRequests policy)
                            then closeNonContactSessions st else pure 0
                    -- Requests only: the DHT and LAN switches stay as
                    -- the user has them (L22-07).
                    _ <- syncListener st "settings"
                    pure (n, [])
            nudgeRelayRuntime cfg
            saved <- if not persist then pure (Right ())
                else if entering then savePrivacyOff cfg policy relayOnly
                else storePrivacy cfg policy relayOnly
            logEvent cfg "settings.privacy"
                [ ("requests", requestPolicyName policy), ("relay_only", onOffName relayOnly)
                , ("closed", show (requestsClosed + closed)) ]
            -- Reconnect the contacts of the closed sessions by relay; each
            -- reports its own outcome in the status line.
            forM_ reconnect (redialContact st . Fingerprint)
            pure (Right (requestsClosed + closed, failedNote saved))

-- | Whether a request policy takes requests at all.
takesRequests :: RequestPolicy -> Bool
takesRequests RequestsNone = False
takesRequests RequestsCard = True

onOffName :: Bool -> String
onOffName on = if on then "on" else "off"

-- | Relay-only turned on: direct dials in flight abort now, not where they
-- register; the DHT, LAN and their sources stop; presence stops; every
-- direct session closes (a relayed session is with a contact or, since
-- A5 (2026-12-19), a card request on the card's slot, which RuntimeRelay
-- and the listener's 'inboundDecision' decide); no listener (privacy
-- review F4).  Requests the request setting does not take were closed by
-- the caller.  Returns how many closed and the contacts they were with.
enterRelayOnly :: AppState -> IO (Int, [ByteString])
enterRelayOnly st = do
    let cfg = asConfig st
    -- The listed sessions first: the abort may hit a dial whose session is
    -- listed but still sending its first frame, which would then end as if
    -- the peer had left.  What a dial registers meanwhile is closed below.
    early <- closeDirectSessions cfg
    _ <- abortDirectDials cfg
    writeIORef (cfgFindable cfg) False
    switchesOff st
    stopPresenceSync st
    atomicModifyIORef' (cfgDiscoverySources cfg)
        (\s -> (foldr Set.delete s [DiscDHT, DiscMDNS], ()))
    -- A card request that came in through a direct connection does not
    -- survive relay-only (no direct connection stays); one that came
    -- through a relay does (A5, 2026-12-19).
    _ <- closeRequestsWhere cfg
        (maybe True (not . ("relay:" `isPrefixOf`) . anyInfo) . siTransport . prSession)
    late <- closeDirectSessions cfg
    let closed = early ++ late
    applyRuntimeEvents st [EventSetStatus
        ("Relay-only on: " ++ show (length closed)
            ++ " direct session(s) closed; reconnecting their contacts through relays")]
    _ <- syncListener st "stop"
    let peers = catMaybes closed
    pure (length peers, peers)

-- | The privacy settings and both switches off, in one write (security
-- review 2026-12-17, M3).
savePrivacyOff :: AppConfig -> RequestPolicy -> Bool -> IO (Either SaveProblem ())
savePrivacyOff cfg policy relayOnly = storeSettings cfg
    [ (requestsKey, requestPolicyName policy), (relayOnlyKey, onOffName relayOnly)
    , (dhtKey, "off"), (lanKey, "off"), (findableKey, "off") ]

-- | The end of the status when the save failed; nothing for "no store".
failedNote :: Either SaveProblem () -> String
failedNote (Left (SaveFailed e)) = " (" ++ e ++ "; a restart would bring back the old setting)"
failedNote _ = ""

-- | The path setting as the panel shows it.
pathModeLabel :: PathMode -> String
pathModeLabel DirectFirst = "direct first, relays as backup"
pathModeLabel DirectOnly = "direct only (no relay)"

-- | Direct first <-> direct only, kept in the store; applied to the relay
-- parking at once.  Relay-only is relays only whatever this says.
togglePathMode :: AppState -> IO ()
togglePathMode st = do
    let cfg = asConfig st
    old <- readIORef (cfgPathMode cfg)
    let new = if old == DirectFirst then DirectOnly else DirectFirst
    writeIORef (cfgPathMode cfg) new
    saved <- storePathMode cfg new
    nudgeRelayRuntime cfg
    relayOnly <- readIORef (cfgRelayOnly cfg)
    status st (withSaveNote saved ("Path: " ++ pathModeLabel new
        ++ (if relayOnly then " (relay-only stays relays only)" else "")))

-- | Go offline (owner decision 2026-12-18, "Slider review findings" 4):
-- every session closed, no listener, no dial, no relay, DHT and LAN paused.
-- For this run only; the switches keep their values for 'goOnline', and the
-- open chats come back then ('keepOffline').
goOffline :: AppState -> IO ()
goOffline st = do
    let cfg = asConfig st
    -- The flag first: every dial, join and registration checks it.
    writeIORef (cfgOffline cfg) True
    _ <- abortDirectDials cfg
    stopRunningDHT st
    clearLookupCache (cfgLookupCache cfg)
    stopPresenceSync st
    writeIORef (cfgMDNSEnabled cfg) False
    stopMDNSManager st
    _ <- syncListener st "offline"
    _ <- stopRelayRuntime cfg
    taken <- takeSessions cfg (\_ _ -> True)
    keepOffline cfg (map fst taken)
    closeTaken "Session closed: offline" taken
    _ <- closeAllRequests cfg
    -- Last: ending it may take some seconds, and nothing else waits for it.
    readIORef (cfgHelp cfg) >>= mapM_ hcEnd
    logEvent cfg "settings.offline" [("closed", show (length taken))]
    status st ("Offline: " ++ show (length taken)
        ++ " session(s) closed until you are online; no listener, no connection, no relay; DHT and LAN paused")

-- | Back online: the listener, DHT, LAN and relays as the settings and the
-- switches allow.
goOnline :: AppState -> IO ()
goOnline st = do
    let cfg = asConfig st
    -- The lock is not Go offline: nothing starts while the store is closed
    -- (WF-09); the offline flag keeps its value for the unlock.
    locked <- readIORef (cfgLocked cfg)
    if locked then status st lockedRefused else goOnlineUnlocked st

goOnlineUnlocked :: AppState -> IO ()
goOnlineUnlocked st = do
    let cfg = asConfig st
    writeIORef (cfgOffline cfg) False
    ik <- getOrCreateIdentity cfg
    dht <- resumeNetworking st ik "online"
    logEvent cfg "settings.online" []
    status st ("Online" ++ either ("; DHT start failed: " ++) (const "") dht)

-- | Start what the settings and the switches allow now: the LAN
-- announcement, DHT participation, presence publication, the listener (only
-- with an inbound path) and the relay runtime.  Go online and the unlock
-- after a lock (WF-09) share it; the offline flag is the caller's, and
-- nothing here turns a switch on.  Returns the DHT start result.
resumeNetworking :: AppState -> IdentityKey -> String -> IO (Either String ())
resumeNetworking st ik source = do
    let cfg = asConfig st
    relayOnly <- readIORef (cfgRelayOnly cfg)
    wantDHT <- readIORef (cfgWantDHT cfg)
    wantLAN <- readIORef (cfgWantLAN cfg)
    let allowed = not relayOnly && buildSupportsDiscovery
    when (wantLAN && allowed) (restartMDNS st)
    dht <- if wantDHT && allowed then startDHTParticipation st else pure (Right ())
    startPresenceSync st
    _ <- syncListener st source
    ensureRelayRuntime st ik
    pure dht

toggleOffline :: AppState -> IO ()
toggleOffline st = do
    offline <- readIORef (cfgOffline (asConfig st))
    if offline then goOnline st else goOffline st

-- | A setting change: the DHT and LAN switches go off, running and in
-- memory (owner decision 2026-12-17); the caller saves them with the
-- settings.  The user turns them on again afterwards.
switchesOff :: AppState -> IO ()
switchesOff st = do
    let cfg = asConfig st
    stopRunningDHT st
    clearLookupCache (cfgLookupCache cfg)
    writeIORef (cfgMDNSEnabled cfg) False
    stopMDNSManager st
    writeIORef (cfgWantDHT cfg) False
    writeIORef (cfgWantLAN cfg) False

-- 'takeSessions' and 'closeTaken' live in "UmbraVox.App.Shutdown" since
-- WF-09 (the lock and the quit use them too).

-- | Close every live session that is not with a contact now in the
-- identity store (security review L3: the live list, not the one recorded
-- when the session started); returns how many were closed.
closeNonContactSessions :: AppState -> IO Int
closeNonContactSessions st = do
    let cfg = asConfig st
    peers <- readIORef (cfgSessionPeers cfg)
    mStore <- readIORef (cfgIdentityStore cfg)
    contacts <- maybe (pure []) identityStoreContacts mStore
    let isContact fpb = any (\c -> let Fingerprint b = scFingerprint c in b == fpb) contacts
        notContact sid _ = maybe True (not . isContact) (Map.lookup sid peers)
    taken <- takeSessions cfg notContact
    closeTaken "Session closed: not a contact" taken
    pure (length taken)

-- | Close every live direct session (any transport that is not a relay
-- circuit); returns the contact (fingerprint bytes) of each, when known.
closeDirectSessions :: AppConfig -> IO [Maybe ByteString]
closeDirectSessions cfg = do
    peers <- readIORef (cfgSessionPeers cfg)
    taken <- takeSessions cfg (\_ si -> maybe False (not . ("relay:" `isPrefixOf`) . anyInfo) (siTransport si))
    closeTaken "Direct session closed: relay-only" taken
    pure [ Map.lookup sid peers | (sid, _) <- taken ]
