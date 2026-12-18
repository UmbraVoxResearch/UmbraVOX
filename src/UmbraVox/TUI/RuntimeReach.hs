-- SPDX-License-Identifier: Apache-2.0
-- | The reach slider: Penumbra / Dusk / Twilight, and Daylight in
-- development builds (owner decisions 2026-12-17, OWNER-DECISIONS.md "Reach
-- modes: one slider" and "Slider names, defaults and switches"; T04 item 5
-- and "Private mode details", Private being Penumbra's earlier name).
--
-- The stops differ in who may connect in (Listener's trust check) and in
-- how contacts are reached:
--
-- * Twilight, Dusk: direct first, relays as a backup; the DHT and LAN if
--   switched on.  Twilight will also take requests (AT-06 W5).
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
    , cycleReachMode
    ) where

import Control.Concurrent (killThread)
import Control.Exception (SomeException, catch)
import Control.Monad (forM, forM_, when)
import Data.ByteString (ByteString)
import Data.Char (toUpper)
import Data.List (isPrefixOf)
import Data.IORef (modifyIORef', readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Time.Clock.POSIX (getPOSIXTime)

import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.App.Switches
    ( SaveProblem(..), dhtKey, lanKey, parseReachModeName, reachModeName, saveNote, storeReachMode
    , storeSwitch )
import UmbraVox.BuildProfile
    ( BuildPluginId(..), mvpStrictProfile, pluginEnabled, pluginUnavailableStatus )
import UmbraVox.Identity.Pin (Fingerprint(..))
import UmbraVox.Network.Discovery (DiscoverySource(..))
import UmbraVox.Network.TransportClass (anyClose, anyInfo)
import UmbraVox.TUI.RuntimeEvent (RuntimeEvent(..), applyRuntimeEvents)
import UmbraVox.TUI.RuntimeNetwork (connectToContact, stopDHTParticipation, stopPresenceSync)
import UmbraVox.TUI.RuntimeSettings (stopMDNSManager)
import UmbraVox.TUI.Types

-- | @penumbra@, @dusk@, @twilight@ or @daylight@ (any case).  Whether the
-- build allows the stop is 'setReachMode's decision.
parseReachMode :: String -> Maybe ReachMode
parseReachMode = parseReachModeName

reachModeLabel :: ReachMode -> String
reachModeLabel = map toUpper . show

-- | One line saying what the stop does.
reachModeSummary :: ReachMode -> String
reachModeSummary Daylight = "anyone can connect (development build)"
reachModeSummary Twilight = "contacts, plus requests (not built yet: others are refused)"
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
selectableReachModes :: [ReachMode]
selectableReachModes
    | mvpStrictProfile = [Penumbra, Dusk, Twilight]
    | otherwise = [Penumbra, Dusk, Twilight, Daylight]

-- | The stop after @current@ in 'selectableReachModes', wrapping.
nextReachMode :: ReachMode -> ReachMode
nextReachMode current =
    case (dropWhile (/= current) selectableReachModes, selectableReachModes) of
        (_ : m : _, _) -> m
        (_, m : _) -> m
        (_, []) -> Dusk

-- | How many peers a stop lets in, for "stricter": Daylight lets in
-- anyone, Twilight contacts and requests, Dusk and Penumbra contacts.
openness :: ReachMode -> Int
openness Daylight = 2
openness Twilight = 1
openness Dusk = 0
openness Penumbra = 0

-- | Settings: move the slider one stop, reporting the outcome.  Penumbra
-- without a relay is refused and the slider moves on past it, saying why.
cycleReachMode :: AppState -> IO ()
cycleReachMode st
    | not (pluginEnabled PluginConnectionModeSelection) = do
        _ <- setReachMode st Dusk
        status (pluginUnavailableStatus PluginConnectionModeSelection)
    | otherwise = do
        current <- readIORef (cfgReachMode (asConfig st))
        let next = nextReachMode current
        r <- setReachModeFor True st next
        case r of
            Right n -> status (describe next n)
            Left e -> do
                let after = nextReachMode next
                r2 <- if after == current then pure (Right (0, "")) else setReachModeFor True st after
                now <- readIORef (cfgReachMode (asConfig st))
                status (e ++ "; " ++ either id (describe now) r2)
  where
    status m = applyRuntimeEvents st [EventSetStatus m]
    describe m (n, note) = reachModeLabel m ++ ": " ++ reachModeSummary m
        ++ (if n > 0 then "; " ++ show n ++ " session(s) closed" else "")
        ++ "; DHT and LAN off" ++ note

-- | Select a stop and keep it in the store.  'Right' with the number of
-- sessions it closed; 'Left' with the reason when refused (a stop the build
-- does not offer, or Penumbra without a configured relay), and nothing
-- changes then.
setReachMode :: AppState -> ReachMode -> IO (Either String Int)
setReachMode st m = fmap fst <$> setReachModeFor True st m

-- | 'setReachMode' with a choice: @persist@ False applies the stop for this
-- run only and leaves the store alone (UMBRAVOX_REACH; security review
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
        then pure (Left "Penumbra needs a relay first (UMBRAVOX_RELAYS or Settings > Discovery > 7)")
        else do
            writeIORef (cfgReachMode cfg) Penumbra
            -- Order: the mode first, so nothing restarted below publishes.
            saved1 <- switchesOff persist st
            stopPresenceSync st
            writeIORef (cfgPEXEnabled cfg) False
            modifyIORef' (cfgDiscoverySources cfg)
                (\s -> foldr Set.delete s [DiscDHT, DiscMDNS, DiscPEX])
            -- Every direct session closes; relayed sessions are with
            -- contacts only (RuntimeRelay accepts the expected contact).
            closed <- closeDirectSessions st
            saved2 <- if persist then storeReachMode cfg Penumbra else pure (Right ())
            logEvent cfg "settings.reach" [("mode", "penumbra"), ("closed", show (length closed))]
            -- Reconnect the contacts of the closed sessions by relay; each
            -- reports its own outcome in the status line.
            forM_ closed (connectToContact st . Fingerprint)
            pure (Right (length closed, failedNote (saved2 : saved1)))
setReachModeFor persist st new = do
    let cfg = asConfig st
    old <- readIORef (cfgReachMode cfg)
    writeIORef (cfgReachMode cfg) new
    closed <- if openness new < openness old then closeNonContactSessions st else pure 0
    saved1 <- if new /= old then switchesOff persist st else pure []
    saved2 <- if persist then storeReachMode cfg new else pure (Right ())
    logEvent cfg "settings.reach" [("mode", reachModeName new), ("closed", show closed)]
    pure (Right (closed, failedNote (saved2 : saved1)))

-- | The status note for the saves that failed; nothing for "no store".
failedNote :: [Either SaveProblem ()] -> String
failedNote rs = case [ r | r@(Left (SaveFailed _)) <- rs ] of
    (r : _) -> saveNote r
    [] -> ""

-- | A stop change: the DHT and LAN switches go off, running and (with
-- @persist@) stored (owner decision 2026-12-17); the user turns them on
-- again for the new stop.  Returns the save results.
switchesOff :: Bool -> AppState -> IO [Either SaveProblem ()]
switchesOff persist st = do
    let cfg = asConfig st
    dhtOn <- readIORef (cfgDHTEnabled cfg)
    when dhtOn (stopDHTParticipation st)
    writeIORef (cfgMDNSEnabled cfg) False
    stopMDNSManager st
    writeIORef (cfgWantDHT cfg) False
    writeIORef (cfgWantLAN cfg) False
    if persist
        then sequence [storeSwitch cfg dhtKey False, storeSwitch cfg lanKey False]
        else pure []

-- | Close every live session that is not with an identity-store contact
-- (no pinned peer recorded for it); returns how many were closed.
closeNonContactSessions :: AppState -> IO Int
closeNonContactSessions st = do
    let cfg = asConfig st
    sessions <- readIORef (cfgSessions cfg)
    peers <- readIORef (cfgSessionPeers cfg)
    now <- (round <$> getPOSIXTime) :: IO Int
    results <- forM (Map.toList sessions) $ \(sid, si) -> case siTransport si of
        Just t | not (Map.member sid peers) -> do
            maybe (pure ()) killThread (siRecvTid si)
            anyClose t `catch` \(_ :: SomeException) -> pure ()
            writeIORef (siStatus si) Offline
            modifyIORef' (siHistory si)
                (("[" ++ show now ++ "] [system] Session closed: not a contact") :)
            pure ((sid, si { siTransport = Nothing, siRecvTid = Nothing }), True)
        _ -> pure ((sid, si), False)
    writeIORef (cfgSessions cfg) (Map.fromList (map fst results))
    pure (length (filter snd results))

-- | Close every live direct session (any transport that is not a relay
-- circuit); returns the contacts (fingerprint bytes) they were with, when
-- known.
closeDirectSessions :: AppState -> IO [ByteString]
closeDirectSessions st = do
    let cfg = asConfig st
    sessions <- readIORef (cfgSessions cfg)
    peers <- readIORef (cfgSessionPeers cfg)
    now <- (round <$> getPOSIXTime) :: IO Int
    results <- forM (Map.toList sessions) $ \(sid, si) -> case siTransport si of
        Just t | not ("relay:" `isPrefixOf` anyInfo t) -> do
            maybe (pure ()) killThread (siRecvTid si)
            anyClose t `catch` \(_ :: SomeException) -> pure ()
            writeIORef (siStatus si) Offline
            modifyIORef' (siHistory si)
                (("[" ++ show now ++ "] [system] Direct session closed: Penumbra") :)
            pure ((sid, si { siTransport = Nothing, siRecvTid = Nothing }), Just (Map.lookup sid peers))
        _ -> pure ((sid, si), Nothing)
    writeIORef (cfgSessions cfg) (Map.fromList (map fst results))
    let closed = [ m | (_, Just m) <- results ]
    applyRuntimeEvents st [EventSetStatus
        ("Penumbra on: " ++ show (length closed)
            ++ " direct session(s) closed; reconnecting their contacts through relays")]
    pure [ fp | Just fp <- closed ]
