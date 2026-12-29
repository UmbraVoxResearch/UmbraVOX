-- SPDX-License-Identifier: Apache-2.0
-- | Whether this client may be a findable DHT node now, and what is really
-- so (D22-06).  The setting is switched in "UmbraVox.TUI.RuntimeFindable".
module UmbraVox.App.Findable
    ( Findable(..)
    , findableAllowed
    , findableState
    , findableText
    ) where

import Data.IORef (readIORef)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Data.Time.LocalTime (getCurrentTimeZone, utcToLocalTime)

import UmbraVox.App.Config (AppConfig(..))
import UmbraVox.Network.DHT (DHTState(..))
import UmbraVox.Network.DHT.SelfAnnounce (FindableStatus(..), announceStatus)
import UmbraVox.Network.DHT.Service (DHTService(..))
import UmbraVox.Network.Discovery (DiscoveryManager(..))
import UmbraVox.Network.ProxyState (proxyInUse)

-- | The setting, why it is not in effect, or what the nodes answered.
data Findable
    = FindableSettingOff
    | FindableNotInEffect String
    | FindableRunning FindableStatus
    deriving stock (Eq, Show)

-- | Why the setting is not in effect now, if it is not.
blocker :: AppConfig -> IO (Maybe String)
blocker cfg = do
    offline <- readIORef (cfgOffline cfg)
    locked <- readIORef (cfgLocked cfg)
    relayOnly <- readIORef (cfgRelayOnly cfg)
    dht <- readIORef (cfgDHTEnabled cfg)
    proxied <- proxyInUse
    pure $ case [ why | (why, True) <-
            [ ("offline", offline), ("locked", locked), ("relay-only", relayOnly), ("a proxy is set", proxied)
            , ("Internet discovery is off", not dht) ] ] of
        (why : _) -> Just why
        [] -> Nothing

-- | The setting is on and nothing stops it: the DHT node asks this before
-- each announcement.
findableAllowed :: AppConfig -> IO Bool
findableAllowed cfg = do
    on <- readIORef (cfgFindable cfg)
    why <- blocker cfg
    pure (on && null why)

findableState :: AppConfig -> IO Findable
findableState cfg = do
    on <- readIORef (cfgFindable cfg)
    why <- blocker cfg
    mSvc <- readIORef (dmDHTService (cfgDiscoveryManager cfg))
    case (on, why, mSvc) of
        (False, _, _) -> pure FindableSettingOff
        (_, Just w, _) -> pure (FindableNotInEffect w)
        (_, _, Nothing) -> pure (FindableNotInEffect "Internet discovery is off")
        (_, _, Just dsv) -> FindableRunning <$> announceStatus (dhSelfAnnounce (dsvState dsv))

-- | The state in words.
findableText :: Findable -> IO String
findableText s = case s of
    FindableSettingOff -> pure "OFF"
    FindableNotInEffect why -> pure ("ON, not in effect: " ++ why)
    FindableRunning FindableOff -> pure "ON, not announced yet"
    FindableRunning FindableWaiting -> pure "ON, not announced yet: no node has taken it"
    FindableRunning FindableUnreachable -> pure "ON, not announced: port not reachable from outside"
    FindableRunning (FindableSince t) -> do
        zone <- getCurrentTimeZone
        let at = utcToLocalTime zone (posixSecondsToUTCTime (fromIntegral t))
        pure ("ON, announced since " ++ formatTime defaultTimeLocale "%H:%M" at)
