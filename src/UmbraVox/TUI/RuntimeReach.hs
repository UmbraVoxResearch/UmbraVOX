-- SPDX-License-Identifier: Apache-2.0
-- | Fast and Private modes (T04 item 5; owner decisions 2026-12-16 and
-- 2026-12-17, doc/recovery/OWNER-DECISIONS.md "T04 connectivity").
--
-- Fast reaches contacts over LAN, direct and relays and publishes presence.
-- Private uses relays only and publishes nothing:
--
-- * it cannot be turned on without a configured relay;
-- * switching to it stops DHT participation, presence publication, mDNS
--   and peer exchange, closes every direct session and reconnects those
--   contacts through the relays they are known to wait at;
-- * while it is on, direct connections in and out, DHT participation, mDNS
--   and peer exchange are refused (see the guards in RuntimeNetwork,
--   RuntimeCommand and Network.Listener).
--
-- Switching back to Fast turns nothing on by itself: the user enables the
-- DHT, mDNS and peer exchange again as wanted (no silent widening).
module UmbraVox.TUI.RuntimeReach
    ( parseReachMode
    , reachModeLabel
    , setReachMode
    , toggleReachMode
    ) where

import Control.Concurrent (killThread)
import Control.Exception (SomeException, catch)
import Control.Monad (forM, forM_, when)
import Data.ByteString (ByteString)
import Data.Char (toLower)
import Data.List (isPrefixOf)
import Data.IORef (modifyIORef', readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Time.Clock.POSIX (getPOSIXTime)

import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.Identity.Pin (Fingerprint(..))
import UmbraVox.Network.Discovery (DiscoverySource(..))
import UmbraVox.Network.TransportClass (anyClose, anyInfo)
import UmbraVox.TUI.RuntimeEvent (RuntimeEvent(..), applyRuntimeEvents)
import UmbraVox.TUI.RuntimeNetwork (connectToContact, stopDHTParticipation, stopPresenceSync)
import UmbraVox.TUI.RuntimeSettings (stopMDNSManager)
import UmbraVox.TUI.Types

-- | @fast@ or @private@ (any case).
parseReachMode :: String -> Maybe ReachMode
parseReachMode s = case map toLower s of
    "fast" -> Just ReachFast
    "private" -> Just ReachPrivate
    _ -> Nothing

reachModeLabel :: ReachMode -> String
reachModeLabel ReachFast = "FAST"
reachModeLabel ReachPrivate = "PRIVATE"

-- | Settings: switch between Fast and Private, reporting the outcome.
toggleReachMode :: AppState -> IO ()
toggleReachMode st = do
    current <- readIORef (cfgReachMode (asConfig st))
    let next = if current == ReachFast then ReachPrivate else ReachFast
    r <- setReachMode st next
    applyRuntimeEvents st [EventSetStatus $ case (r, next) of
        (Left e, _) -> e
        (Right (), ReachFast) ->
            "Fast mode: turn on the DHT, mDNS and peer exchange in Settings > Discovery as wanted"
        (Right (), ReachPrivate) ->
            "Private mode: relays only; your relay sees your address and whom you talk to"]

-- | Switch the mode.  'Left' with the reason when refused (Private without
-- a configured relay); nothing changes then.
setReachMode :: AppState -> ReachMode -> IO (Either String ())
setReachMode st ReachFast = do
    let cfg = asConfig st
    writeIORef (cfgReachMode cfg) ReachFast
    logEvent cfg "settings.reach" [("mode", "fast")]
    pure (Right ())
setReachMode st ReachPrivate = do
    let cfg = asConfig st
    relays <- readIORef (cfgRelayEntries cfg)
    if null relays
        then pure (Left "Private mode needs a relay first (UMBRAVOX_RELAYS or Settings > Discovery > 7)")
        else do
            writeIORef (cfgReachMode cfg) ReachPrivate
            -- Order: the mode first, so nothing restarted below publishes.
            dhtOn <- readIORef (cfgDHTEnabled cfg)
            when dhtOn (stopDHTParticipation st)
            stopPresenceSync st
            writeIORef (cfgMDNSEnabled cfg) False
            stopMDNSManager st
            writeIORef (cfgPEXEnabled cfg) False
            modifyIORef' (cfgDiscoverySources cfg)
                (\s -> foldr Set.delete s [DiscDHT, DiscMDNS, DiscPEX])
            closed <- closeDirectSessions st
            logEvent cfg "settings.reach" [("mode", "private"), ("closed", show (length closed))]
            -- Reconnect the contacts of the closed sessions by relay; each
            -- reports its own outcome in the status line.
            forM_ closed (connectToContact st . Fingerprint)
            pure (Right ())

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
