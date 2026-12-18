-- SPDX-License-Identifier: Apache-2.0
-- | The reach slider: Penumbra / Dusk / Twilight / Daylight / Glare, in
-- every build (owner decisions 2026-12-17, OWNER-DECISIONS.md "Reach modes:
-- one slider" and "Slider names, defaults and switches"; 2026-12-18
-- "Contact cards, Daylight and Glare"; T04 item 5 and "Private mode
-- details", Private being Penumbra's earlier name).
--
-- The stops differ in who may connect in (Listener's trust check) and in
-- how contacts are reached:
--
-- * Glare, Daylight, Twilight, Dusk: direct first, relays as a backup; the
--   DHT and LAN if switched on.  Twilight and Daylight also take requests
--   (doc/recovery/CONTACT-CARD.md; TUI.Requests); Glare accepts anyone, and
--   is selected only after a y/N warning.
-- * Penumbra: relays only, nothing published:
--
--   * it cannot be selected without a configured relay;
--   * selecting it stops DHT participation, presence publication, mDNS and
--     peer exchange, closes every direct session and reconnects those
--     contacts through the relays they are known to wait at;
--   * while it is on, direct connections in and out, DHT participation,
--     mDNS and peer exchange are refused (see the guards in RuntimeNetwork,
--     RuntimeCommand and Network.Listener).
--
-- Changing the stop turns the DHT and LAN switches off and stores them off
-- (owner decision 2026-12-17); moving the slider never turns a switch on
-- and asks nothing (no prompts).  Moving to a stricter stop closes the
-- sessions that are not with a contact, so the new stop applies to every
-- peer at once.  Every stop the user selects is kept in the identity store.
module UmbraVox.TUI.RuntimeReach
    ( parseReachMode
    , reachModeLabel
    , reachModeSummary
    , selectableReachModes
    , nextReachMode
    , setReachMode
    , setReachModeFor
    , panelReachModes
    , selectReachMode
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
import Data.Char (toLower, toUpper)
import Data.List (isPrefixOf)
import Data.IORef (atomicModifyIORef', modifyIORef', readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Time.Clock.POSIX (getPOSIXTime)

import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.App.Switches
    ( SaveProblem(..), dhtKey, lanKey, panelReachModes, parseReachModeName, reachKey, reachModeName, saveNote
    , storePathMode, storeReachMode, storeSettings )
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

-- | @penumbra@, @dusk@, @twilight@ or @daylight@ (any case).  Whether the
-- build allows the stop is 'setReachMode's decision.
parseReachMode :: String -> Maybe ReachMode
parseReachMode = parseReachModeName

reachModeLabel :: ReachMode -> String
reachModeLabel = map toUpper . show

-- | One line saying what the stop does.
reachModeSummary :: ReachMode -> String
reachModeSummary Glare = "WARNING: anyone who connects gets a chat with you, unasked, and sees your identity"
reachModeSummary Daylight = "contacts, plus requests from anyone; anyone who connects sees your identity"
reachModeSummary Twilight = "contacts, plus requests from your contact card's holders (F5, k)"
reachModeSummary Dusk = "only your contacts can connect"
reachModeSummary Penumbra = "contacts through relays only; your relay sees your address"

-- | The stops this build lets the user select, strictest first.
--
-- Finding (second expert review 2026-12-17, checked): the strict
-- mvp-profile build cycled into Swing and Daylight, which accept any
-- peer; SECURE-MVP excludes both from that build, and the MVP gate that
-- flags them runs once at start-up ('initCoreRuntimeWith'), not after a
-- change made while the app runs.
-- Vulnerability: one key press in Settings made a strict build accept
-- everyone.
-- Fix: the strict build offers only Twilight, Dusk and Penumbra;
-- 'setReachMode' refuses any other stop (Swing is gone with the slider).
-- Verified: mvp-scope testConnectionModes, in both builds.
-- Owner decision 2026-12-18 ("Contact cards, Daylight and Glare"; SECURE-MVP
-- amended): every build offers Daylight (requests) and Glare (anyone),
-- Glare only after a y/N warning ('selectReachMode').
selectableReachModes :: [ReachMode]
selectableReachModes = [Penumbra, Dusk, Twilight, Daylight, Glare]

-- | The stop after @current@ in 'selectableReachModes', wrapping.
nextReachMode :: ReachMode -> ReachMode
nextReachMode current =
    case (dropWhile (/= current) selectableReachModes, selectableReachModes) of
        (_ : m : _, _) -> m
        (_, m : _) -> m
        (_, []) -> Dusk

-- | How many peers a stop lets in, for "stricter": Glare lets in anyone,
-- Daylight anyone's requests, Twilight card holders' requests, Dusk and
-- Penumbra contacts.
openness :: ReachMode -> Int
openness Glare = 3
openness Daylight = 2
openness Twilight = 1
openness Dusk = 0
openness Penumbra = 0

-- | The Privacy panel: select a stop directly (no cycling through wider
-- stops), reporting the outcome.  Refused (nothing changes) for a stop the
-- build does not offer or Penumbra without a relay.  Glare asks first: a
-- separate y/N question with its warning (owner decision 2026-12-18);
-- anything but y or yes keeps the stop.
selectReachMode :: AppState -> ReachMode -> IO ()
selectReachMode st m
    | not (pluginEnabled PluginConnectionModeSelection) = do
        _ <- setReachMode st Dusk
        status st (pluginUnavailableStatus PluginConnectionModeSelection)
    | m == Glare = do
        old <- readIORef (cfgReachMode (asConfig st))
        if old == Glare then applyReachMode st m else do
            writeIORef (asDialogBuf st) ""
            writeIORef (asDialogMode st) (Just (DlgPrompt glareQuestion (glareAnswer st)))
    | otherwise = applyReachMode st m

-- | The y/N question before Glare.
glareQuestion :: String
glareQuestion =
    "WARNING Glare: anyone who connects gets a chat with you, unasked, and sees your identity. Select Glare? (y/N)"

-- | Only y or yes selects Glare.
glareAnswer :: AppState -> String -> IO ()
glareAnswer st answer
    | map toLower (filter (/= ' ') answer) `elem` ["y", "yes"] = applyReachMode st Glare
    | otherwise = status st "Glare not selected: the stop is unchanged"

applyReachMode :: AppState -> ReachMode -> IO ()
applyReachMode st m = do
    old <- readIORef (cfgReachMode (asConfig st))
    r <- setReachModeFor True st m
    status st $ case r of
        Left e -> e
        Right (n, note) -> reachModeLabel m ++ ": " ++ reachModeSummary m
            ++ (if n > 0 then "; " ++ show n ++ " session(s) closed" else "")
            ++ (if m /= old then "; DHT and LAN off" else "") ++ note

status :: AppState -> String -> IO ()
status st m = applyRuntimeEvents st [EventSetStatus m]

-- | The path setting as the panel shows it.
pathModeLabel :: PathMode -> String
pathModeLabel DirectFirst = "direct first, relays as backup"
pathModeLabel DirectOnly = "direct only (no relay)"

-- | Direct first <-> direct only, kept in the store; applied to the relay
-- parking at once.  Penumbra is relay-only whatever this says.
togglePathMode :: AppState -> IO ()
togglePathMode st = do
    let cfg = asConfig st
    old <- readIORef (cfgPathMode cfg)
    let new = if old == DirectFirst then DirectOnly else DirectFirst
    writeIORef (cfgPathMode cfg) new
    saved <- storePathMode cfg new
    nudgeRelayRuntime cfg
    stop <- readIORef (cfgReachMode cfg)
    status st ("Path: " ++ pathModeLabel new
        ++ (if stop == Penumbra then " (Penumbra stays relays only)" else "") ++ saveNote saved)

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

-- | Back online: the listener, DHT, LAN and relays as the stop and the
-- switches allow.
goOnline :: AppState -> IO ()
goOnline st = do
    let cfg = asConfig st
    writeIORef (cfgOffline cfg) False
    stop <- readIORef (cfgReachMode cfg)
    wantDHT <- readIORef (cfgWantDHT cfg)
    wantLAN <- readIORef (cfgWantLAN cfg)
    let allowed = stop /= Penumbra && buildSupportsDiscovery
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

-- | Select a stop and keep it in the store.  'Right' with the number of
-- sessions it closed; 'Left' with the reason when refused (a stop the build
-- does not offer, or Penumbra without a configured relay), and nothing
-- changes then.
setReachMode :: AppState -> ReachMode -> IO (Either String Int)
setReachMode st m = fmap fst <$> setReachModeFor True st m

-- | 'setReachMode' with a choice: @persist@ False applies the stop for this
-- run only and leaves the store alone (the reach option; security review
-- 2026-12-17, M4).  The 'String' is a note for the status line when a save
-- failed (M2), else empty.
setReachModeFor :: Bool -> AppState -> ReachMode -> IO (Either String (Int, String))
setReachModeFor _ _ new
    | new `notElem` selectableReachModes =
        pure (Left (reachModeLabel new ++ " is not available in this build"))
setReachModeFor persist st Penumbra = do
    let cfg = asConfig st
    relays <- readIORef (cfgRelayEntries cfg)
    if null relays
        then pure (Left "Penumbra needs a relay first (relays option or Settings > Discovery > 7)")
        else do
            -- Order: the stop first, so nothing restarted below publishes
            -- and a session that finishes connecting now is refused where
            -- it registers ('addSessionFor', security review H1).
            writeIORef (cfgReachMode cfg) Penumbra
            -- Direct dials in flight abort now, not where they register.
            _ <- abortDirectDials cfg
            switchesOff st
            stopPresenceSync st
            writeIORef (cfgPEXEnabled cfg) False
            modifyIORef' (cfgDiscoverySources cfg)
                (\s -> foldr Set.delete s [DiscDHT, DiscMDNS, DiscPEX])
            -- Every direct session closes; relayed sessions are with
            -- contacts only (RuntimeRelay accepts the expected contact).
            _ <- closeRequestsFor cfg Penumbra
            closed <- closeDirectSessions st
            -- No listener in Penumbra (privacy review F4).
            _ <- syncListener st "stop"
            nudgeRelayRuntime cfg
            saved <- if persist then saveStopOff cfg Penumbra else pure (Right ())
            logEvent cfg "settings.reach" [("mode", "penumbra"), ("closed", show (length closed))]
            -- Reconnect the contacts of the closed sessions by relay; each
            -- reports its own outcome in the status line.
            forM_ closed (connectToContact st . Fingerprint)
            pure (Right (length closed, failedNote saved))
setReachModeFor persist st new = do
    let cfg = asConfig st
    old <- readIORef (cfgReachMode cfg)
    writeIORef (cfgReachMode cfg) new
    -- Requests the new stop does not take close with it (CONTACT-CARD.md).
    requestsClosed <- closeRequestsFor cfg new
    sessionsClosed <- if openness new < openness old then closeNonContactSessions st else pure 0
    let closed = requestsClosed + sessionsClosed
    when (new /= old) $ do
        switchesOff st
        _ <- syncListener st "stop"
        nudgeRelayRuntime cfg
    saved <- if not persist then pure (Right ())
             else if new /= old then saveStopOff cfg new
             else storeReachMode cfg new
    logEvent cfg "settings.reach" [("mode", reachModeName new), ("closed", show closed)]
    pure (Right (closed, failedNote saved))

-- | The stop and both switches off, in one write (security review M3).
saveStopOff :: AppConfig -> ReachMode -> IO (Either SaveProblem ())
saveStopOff cfg m = storeSettings cfg [(reachKey, reachModeName m), (dhtKey, "off"), (lanKey, "off")]

-- | The status note when the save failed; nothing for "no store".
failedNote :: Either SaveProblem () -> String
failedNote r@(Left (SaveFailed _)) = saveNote r
failedNote _ = ""

-- | A stop change: the DHT and LAN switches go off, running and in memory
-- (owner decision 2026-12-17); the caller saves them with the stop.  The
-- user turns them on again for the new stop.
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
    closeTaken "Direct session closed: Penumbra" taken
    let closed = [ Map.lookup sid peers | (sid, _) <- taken ]
    applyRuntimeEvents st [EventSetStatus
        ("Penumbra on: " ++ show (length closed)
            ++ " direct session(s) closed; reconnecting their contacts through relays")]
    pure [ fp | Just fp <- closed ]
