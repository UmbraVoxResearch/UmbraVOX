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
-- Changing either setting turns the DHT and LAN switches off and stores them
-- off (owner decision 2026-12-17); no change ever turns a switch on and
-- asks nothing (no prompts).  Turning requests off closes the sessions that
-- are not with a contact, so the setting applies to every peer at once.
-- Every change the user makes is kept in the identity store.
module UmbraVox.TUI.RuntimeReach
    ( setRequestPolicy
    , setRelayOnly
    , setPrivacyFor
    , toggleRequestPolicy
    , toggleRelayOnly
    , togglePathMode
    , pathModeLabel
    , goOffline
    , goOnline
    , toggleOffline
    ) where

import Control.Concurrent (killThread)
import Control.Exception (SomeException, catch)
import Control.Monad (forM_, when)
import Data.ByteString (ByteString)
import Data.List (isPrefixOf)
import Data.IORef (atomicModifyIORef', modifyIORef', readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Time.Clock.POSIX (getPOSIXTime)

import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.App.Switches
    ( SaveProblem(..), dhtKey, lanKey, requestsKey, relayOnlyKey, requestPolicyName, saveNote
    , storePathMode, storeSettings )
import UmbraVox.BuildProfile
    ( BuildPluginId(..), buildSupportsDiscovery, pluginEnabled, pluginUnavailableStatus )
import UmbraVox.Identity.Pin (Fingerprint(..))
import UmbraVox.Identity.Store (StoredContact(..), identityStoreContacts)
import UmbraVox.Network.Discovery (DiscoverySource(..))
import UmbraVox.Network.TransportClass (anyClose, anyInfo)
import UmbraVox.TUI.Actions.Session (abortDirectDials)
import UmbraVox.TUI.Requests (closeAllRequests, closeRequestsFor)
import UmbraVox.TUI.RuntimeEvent (RuntimeEvent(..), applyRuntimeEvents)
import UmbraVox.TUI.RuntimeNetwork
    ( connectToContact, getOrCreateIdentity, startDHTParticipation, startPresenceSync
    , stopDHTParticipation, stopPresenceSync, syncListener )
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
        r <- change
        status st $ case r of
            Left e -> e
            Right (n, note) -> what
                ++ (if n > 0 then "; " ++ show n ++ " session(s) closed" else "")
                ++ "; DHT and LAN off" ++ note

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
    relays <- readIORef (cfgRelayEntries cfg)
    let changed = (policy, relayOnly) /= (oldPolicy, oldRelayOnly)
        entering = relayOnly && not oldRelayOnly
    if not changed then pure (Right (0, ""))
    else if entering && null relays
        then pure (Left "Relay-only needs a relay first (relays option or Settings > Discovery > 7)")
        else do
            writeIORef (cfgRequestPolicy cfg) policy
            writeIORef (cfgRelayOnly cfg) relayOnly
            -- Requests the new settings do not take close with them
            -- (CONTACT-CARD.md).
            requestsClosed <- closeRequestsFor cfg (reachModeOf policy relayOnly)
            (closed, reconnect) <-
                if entering then enterRelayOnly st else do
                    n <- if takesRequests oldPolicy && not (takesRequests policy)
                            then closeNonContactSessions st else pure 0
                    switchesOff st
                    _ <- syncListener st "stop"
                    pure (n, [])
            nudgeRelayRuntime cfg
            saved <- if persist then savePrivacyOff cfg policy relayOnly else pure (Right ())
            logEvent cfg "settings.privacy"
                [ ("requests", requestPolicyName policy), ("relay_only", onOffName relayOnly)
                , ("closed", show (requestsClosed + closed)) ]
            -- Reconnect the contacts of the closed sessions by relay; each
            -- reports its own outcome in the status line.
            forM_ reconnect (connectToContact st . Fingerprint)
            pure (Right (requestsClosed + closed, failedNote saved))

-- | Whether a request policy takes requests at all.
takesRequests :: RequestPolicy -> Bool
takesRequests RequestsNone = False
takesRequests RequestsCard = True

onOffName :: Bool -> String
onOffName on = if on then "on" else "off"

-- | Relay-only turned on: direct dials in flight abort now, not where they
-- register; the DHT, LAN and their sources stop; presence stops; every
-- direct session closes (relayed sessions are with contacts only,
-- RuntimeRelay accepts the expected contact); no listener (privacy review
-- F4).  Returns how many closed and the contacts they were with.
enterRelayOnly :: AppState -> IO (Int, [ByteString])
enterRelayOnly st = do
    let cfg = asConfig st
    _ <- abortDirectDials cfg
    switchesOff st
    stopPresenceSync st
    modifyIORef' (cfgDiscoverySources cfg)
        (\s -> foldr Set.delete s [DiscDHT, DiscMDNS])
    _ <- closeRequestsFor cfg Penumbra
    peers <- closeDirectSessions st
    _ <- syncListener st "stop"
    pure (length peers, peers)

-- | The privacy settings and both switches off, in one write (security
-- review 2026-12-17, M3).
savePrivacyOff :: AppConfig -> RequestPolicy -> Bool -> IO (Either SaveProblem ())
savePrivacyOff cfg policy relayOnly = storeSettings cfg
    [ (requestsKey, requestPolicyName policy), (relayOnlyKey, onOffName relayOnly)
    , (dhtKey, "off"), (lanKey, "off") ]

-- | The status note when the save failed; nothing for "no store".
failedNote :: Either SaveProblem () -> String
failedNote r@(Left (SaveFailed _)) = saveNote r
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
    status st ("Path: " ++ pathModeLabel new
        ++ (if relayOnly then " (relay-only stays relays only)" else "") ++ saveNote saved)

-- | Go offline (owner decision 2026-12-18, "Slider review findings" 4):
-- every session closed, no listener, no dial, no relay, DHT and LAN paused.
-- For this run only; the switches keep their values for 'goOnline'.
goOffline :: AppState -> IO ()
goOffline st = do
    let cfg = asConfig st
    -- The flag first: every dial, join and registration checks it.
    writeIORef (cfgOffline cfg) True
    _ <- abortDirectDials cfg
    dhtOn <- readIORef (cfgDHTEnabled cfg)
    when dhtOn (stopDHTParticipation st)
    stopPresenceSync st
    writeIORef (cfgMDNSEnabled cfg) False
    stopMDNSManager st
    _ <- syncListener st "offline"
    stopRelayRuntime cfg
    taken <- takeSessions cfg (\_ _ -> True)
    closeTaken "Session closed: offline" taken
    _ <- closeAllRequests cfg
    logEvent cfg "settings.offline" [("closed", show (length taken))]
    status st ("Offline: " ++ show (length taken)
        ++ " session(s) closed; no listener, no connection, no relay; DHT and LAN paused")

-- | Back online: the listener, DHT, LAN and relays as the settings and the
-- switches allow.
goOnline :: AppState -> IO ()
goOnline st = do
    let cfg = asConfig st
    writeIORef (cfgOffline cfg) False
    relayOnly <- readIORef (cfgRelayOnly cfg)
    wantDHT <- readIORef (cfgWantDHT cfg)
    wantLAN <- readIORef (cfgWantLAN cfg)
    let allowed = not relayOnly && buildSupportsDiscovery
    when (wantLAN && allowed) $ do
        writeIORef (cfgMDNSEnabled cfg) True
        restartMDNS st
    dht <- if wantDHT && allowed then startDHTParticipation st else pure (Right ())
    startPresenceSync st
    _ <- syncListener st "online"
    ik <- getOrCreateIdentity cfg
    ensureRelayRuntime st ik
    logEvent cfg "settings.online" []
    status st ("Online" ++ either ("; DHT start failed: " ++) (const "") dht)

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
    dhtOn <- readIORef (cfgDHTEnabled cfg)
    when dhtOn (stopDHTParticipation st)
    writeIORef (cfgMDNSEnabled cfg) False
    stopMDNSManager st
    writeIORef (cfgWantDHT cfg) False
    writeIORef (cfgWantLAN cfg) False

-- | Take the live sessions @pick@ selects out of the session map in one
-- atomic step (their transport and receive thread cleared), so a session
-- added at the same moment is never lost from the map (security review
-- 2026-12-17, M1); the caller then closes what it took.
takeSessions :: AppConfig -> (SessionId -> SessionInfo -> Bool) -> IO [(SessionId, SessionInfo)]
takeSessions cfg pick = atomicModifyIORef' (cfgSessions cfg) $ \m ->
    let taken = [ (sid, si) | (sid, si) <- Map.toList m, Just _ <- [siTransport si], pick sid si ]
        cleared = foldr (Map.adjust (\si -> si { siTransport = Nothing, siRecvTid = Nothing }) . fst) m taken
    in (cleared, taken)

-- | Close what 'takeSessions' took, with a line in each history.
closeTaken :: String -> [(SessionId, SessionInfo)] -> IO ()
closeTaken why taken = do
    now <- (round <$> getPOSIXTime) :: IO Int
    forM_ taken $ \(_, si) -> do
        maybe (pure ()) killThread (siRecvTid si)
        maybe (pure ()) (\t -> anyClose t `catch` \(_ :: SomeException) -> pure ()) (siTransport si)
        writeIORef (siStatus si) Offline
        modifyIORef' (siHistory si) (("[" ++ show now ++ "] [system] " ++ why) :)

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
-- circuit); returns the contacts (fingerprint bytes) they were with, when
-- known.
closeDirectSessions :: AppState -> IO [ByteString]
closeDirectSessions st = do
    let cfg = asConfig st
    peers <- readIORef (cfgSessionPeers cfg)
    taken <- takeSessions cfg (\_ si -> maybe False (not . ("relay:" `isPrefixOf`) . anyInfo) (siTransport si))
    closeTaken "Direct session closed: relay-only" taken
    let closed = [ Map.lookup sid peers | (sid, _) <- taken ]
    applyRuntimeEvents st [EventSetStatus
        ("Relay-only on: " ++ show (length closed)
            ++ " direct session(s) closed; reconnecting their contacts through relays")]
    pure [ fp | Just fp <- closed ]
