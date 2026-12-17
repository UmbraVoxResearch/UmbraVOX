-- SPDX-License-Identifier: Apache-2.0
-- | The reach slider: Selective / Chaste / Private, and Promiscuous in
-- development builds (owner decision 2026-12-17, OWNER-DECISIONS.md "Reach
-- modes: one slider"; T04 item 5 and "Private mode details").
--
-- The stops differ in who may connect in (Listener's trust check) and in
-- how contacts are reached:
--
-- * Selective, Chaste: direct first, relays as a backup; the DHT if the
--   user said yes.  Selective will also take requests (AT-06 W5).
-- * Private: relays only, nothing published:
--
--   * it cannot be selected without a configured relay;
--   * selecting it stops DHT participation, presence publication, mDNS and
--     peer exchange, closes every direct session and reconnects those
--     contacts through the relays they are known to wait at;
--   * while it is on, direct connections in and out, DHT participation,
--     mDNS and peer exchange are refused (see the guards in RuntimeNetwork,
--     RuntimeCommand and Network.Listener).
--
-- Leaving Private turns nothing on by itself: the user enables the DHT and
-- mDNS again as wanted (no silent widening).  Moving to a stricter stop
-- closes the sessions that are not with a contact, so the new stop applies
-- to every peer at once.
module UmbraVox.TUI.RuntimeReach
    ( parseReachMode
    , reachModeLabel
    , reachModeSummary
    , selectableReachModes
    , nextReachMode
    , setReachMode
    , cycleReachMode
    ) where

import Control.Concurrent (killThread)
import Control.Exception (SomeException, catch)
import Control.Monad (forM, forM_, when)
import Data.ByteString (ByteString)
import Data.Char (toLower, toUpper)
import Data.List (isPrefixOf)
import Data.IORef (modifyIORef', readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Time.Clock.POSIX (getPOSIXTime)

import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.BuildProfile
    ( BuildPluginId(..), mvpStrictProfile, pluginEnabled, pluginUnavailableStatus )
import UmbraVox.Identity.Pin (Fingerprint(..))
import UmbraVox.Network.Discovery (DiscoverySource(..))
import UmbraVox.Network.TransportClass (anyClose, anyInfo)
import UmbraVox.TUI.RuntimeEvent (RuntimeEvent(..), applyRuntimeEvents)
import UmbraVox.TUI.RuntimeNetwork (connectToContact, stopDHTParticipation, stopPresenceSync)
import UmbraVox.TUI.RuntimeSettings (stopMDNSManager)
import UmbraVox.TUI.Types

-- | @selective@, @chaste@, @private@ or @promiscuous@ (any case).  Whether
-- the build allows the stop is 'setReachMode's decision.
parseReachMode :: String -> Maybe ReachMode
parseReachMode s = case map toLower s of
    "selective" -> Just Selective
    "chaste" -> Just Chaste
    "private" -> Just Private
    "promiscuous" -> Just Promiscuous
    _ -> Nothing

reachModeLabel :: ReachMode -> String
reachModeLabel = map toUpper . show

-- | One line saying what the stop does.
reachModeSummary :: ReachMode -> String
reachModeSummary Promiscuous = "anyone can connect (development build)"
reachModeSummary Selective = "contacts, plus requests (not built yet: others are refused)"
reachModeSummary Chaste = "only your contacts can connect"
reachModeSummary Private = "contacts through relays only; your relay sees your address"

-- | The stops this build lets the user select.
--
-- Finding (second expert review 2026-12-17, checked): the strict
-- mvp-profile build cycled into Swing and Promiscuous, which accept any
-- peer; SECURE-MVP excludes both from that build, and the MVP gate that
-- flags them runs once at start-up ('initCoreRuntimeWith'), not after a
-- change made while the app runs.
-- Vulnerability: one key press in Settings made a strict build accept
-- everyone.
-- Fix: the strict build offers only Selective, Chaste and Private;
-- 'setReachMode' refuses any other stop (Swing is gone with the slider).
-- Verified: mvp-scope testConnectionModes, in both builds.
selectableReachModes :: [ReachMode]
selectableReachModes
    | mvpStrictProfile = [Selective, Chaste, Private]
    | otherwise = [minBound .. maxBound]

-- | The stop after @current@ in 'selectableReachModes', wrapping.
nextReachMode :: ReachMode -> ReachMode
nextReachMode current =
    case (dropWhile (/= current) selectableReachModes, selectableReachModes) of
        (_ : m : _, _) -> m
        (_, m : _) -> m
        (_, []) -> Chaste

-- | How many peers a stop lets in, for "stricter": Promiscuous lets in
-- anyone, Selective contacts and requests, Chaste and Private contacts.
openness :: ReachMode -> Int
openness Promiscuous = 2
openness Selective = 1
openness Chaste = 0
openness Private = 0

-- | Settings: move the slider one stop, reporting the outcome.  Private
-- without a relay is refused and the slider moves on past it, saying why.
cycleReachMode :: AppState -> IO ()
cycleReachMode st
    | not (pluginEnabled PluginConnectionModeSelection) = do
        _ <- setReachMode st Chaste
        status (pluginUnavailableStatus PluginConnectionModeSelection)
    | otherwise = do
        current <- readIORef (cfgReachMode (asConfig st))
        let next = nextReachMode current
        r <- setReachMode st next
        case r of
            Right n -> status (describe next n)
            Left e -> do
                let after = nextReachMode next
                r2 <- if after == current then pure (Right 0) else setReachMode st after
                now <- readIORef (cfgReachMode (asConfig st))
                status (e ++ "; " ++ either id (describe now) r2)
  where
    status m = applyRuntimeEvents st [EventSetStatus m]
    describe m n = reachModeLabel m ++ ": " ++ reachModeSummary m
        ++ (if n > 0 then "; " ++ show n ++ " session(s) closed" else "")

-- | Select a stop.  'Right' with the number of sessions it closed; 'Left'
-- with the reason when refused (a stop the build does not offer, or Private
-- without a configured relay), and nothing changes then.
setReachMode :: AppState -> ReachMode -> IO (Either String Int)
setReachMode _ new
    | new `notElem` selectableReachModes =
        pure (Left (reachModeLabel new ++ " is not available in this build"))
setReachMode st Private = do
    let cfg = asConfig st
    relays <- readIORef (cfgRelayEntries cfg)
    if null relays
        then pure (Left "Private needs a relay first (UMBRAVOX_RELAYS or Settings > Discovery > 7)")
        else do
            writeIORef (cfgReachMode cfg) Private
            -- Order: the mode first, so nothing restarted below publishes.
            dhtOn <- readIORef (cfgDHTEnabled cfg)
            when dhtOn (stopDHTParticipation st)
            stopPresenceSync st
            writeIORef (cfgMDNSEnabled cfg) False
            stopMDNSManager st
            writeIORef (cfgPEXEnabled cfg) False
            modifyIORef' (cfgDiscoverySources cfg)
                (\s -> foldr Set.delete s [DiscDHT, DiscMDNS, DiscPEX])
            -- Every direct session closes; relayed sessions are with
            -- contacts only (RuntimeRelay accepts the expected contact).
            closed <- closeDirectSessions st
            logEvent cfg "settings.reach" [("mode", "private"), ("closed", show (length closed))]
            -- Reconnect the contacts of the closed sessions by relay; each
            -- reports its own outcome in the status line.
            forM_ closed (connectToContact st . Fingerprint)
            pure (Right (length closed))
setReachMode st new = do
    let cfg = asConfig st
    old <- readIORef (cfgReachMode cfg)
    writeIORef (cfgReachMode cfg) new
    closed <- if openness new < openness old then closeNonContactSessions st else pure 0
    logEvent cfg "settings.reach" [("mode", map toLower (show new)), ("closed", show closed)]
    pure (Right closed)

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
                (("[" ++ show now ++ "] [system] Direct session closed: Private mode") :)
            pure ((sid, si { siTransport = Nothing, siRecvTid = Nothing }), Just (Map.lookup sid peers))
        _ -> pure ((sid, si), Nothing)
    writeIORef (cfgSessions cfg) (Map.fromList (map fst results))
    let closed = [ m | (_, Just m) <- results ]
    applyRuntimeEvents st [EventSetStatus
        ("Private mode on: " ++ show (length closed)
            ++ " direct session(s) closed; reconnecting their contacts through relays")]
    pure [ fp | Just fp <- closed ]
