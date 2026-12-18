-- SPDX-License-Identifier: Apache-2.0
-- | The privacy part of the start-up, before anything goes onto the network
-- (owner decisions 2026-12-17 and 2026-12-18; review-fix list C: the
-- start-up order as a library function with tests).
--
-- In order: the stored stop, switches and relays ('loadSwitches'); the
-- run-only options (@relays@ checked, @reach@ for this run only, @dht@ on;
-- configuration file or switches, S2); which of the DHT and LAN may run now (never
-- in Penumbra); and the strict MVP gate again on the result (security
-- review L6).  Nothing here starts a listener, the DHT, mDNS or a relay:
-- the caller starts them afterwards, only as the result allows.  Nothing is
-- asked.
module UmbraVox.TUI.StartupPrivacy
    ( StartupEnv(..)
    , noStartupEnv
    , startupEnvFromProcess
    , applyStartupPrivacy
    ) where

import Control.Monad (when)
import Data.IORef (readIORef, writeIORef)
import Data.List (intercalate)
import UmbraVox.App.Options (Options(..), currentOptions)

import UmbraVox.App.MVPGate (validateMVPConfig)
import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.App.Switches (loadSwitches)
import UmbraVox.BuildProfile (buildSupportsDiscovery)
import UmbraVox.Network.LiveRelay.Protocol (parseRelayEntry)
import UmbraVox.TUI.RuntimeReach (parseReachMode, selectableReachModes, setReachModeFor)
import UmbraVox.TUI.Types

-- | The launch options the start-up reads (configuration file and
-- switches; never environment variables, S2).
data StartupEnv = StartupEnv
    { seReach  :: Maybe String   -- ^ @reach@
    , seRelays :: Maybe String   -- ^ @relays@
    , seDHT    :: Maybe String   -- ^ @dht@: @"1"@ when on
    } deriving stock (Eq, Show)

-- | No variable set.
noStartupEnv :: StartupEnv
noStartupEnv = StartupEnv Nothing Nothing Nothing

startupEnvFromProcess :: IO StartupEnv
startupEnvFromProcess = do
    o <- currentOptions
    pure StartupEnv
        { seReach = optReach o, seRelays = optRelays o
        , seDHT = if optDHT o == Just True then Just "1" else Nothing }

-- | Apply the stored settings and the variables.  @Left@: the start must
-- stop (exit status 2), with the reason; never a silent wider stop.
-- @Right@: a notice for the status line, if any.
applyStartupPrivacy :: AppState -> StartupEnv -> IO (Either String (Maybe String))
applyStartupPrivacy st env = do
    let cfg = asConfig st
    (loaded, notice) <- loadSwitches cfg selectableReachModes
    logEvent cfg "settings.loaded" loaded
    -- A malformed relays entry stops the start, as in Settings
    -- (all or nothing): a relay silently dropped would leave the user
    -- unreachable without saying so.
    case malformedRelay (seRelays env) of
        Just s -> pure (Left ("relays: malformed entry " ++ show s
            ++ " (host:port#key, 64 hex digits)"))
        Nothing -> do
            reach <- applyStartupReach st (seReach env)
            either (pure . Left) (const (applyStartupDiscovery st env notice)) reach

-- | The first malformed entry of a relays option, if any.
malformedRelay :: Maybe String -> Maybe String
malformedRelay v =
    let specs = filter (not . null) (map (filter (/= ' ')) (splitComma (maybe "" id v)))
    in case [ s | s <- specs, maybe True (const False) (parseRelayEntry s) ] of
        (s : _) -> Just s
        [] -> Nothing
  where
    splitComma str = case break (== ',') str of
        (a, ',' : rest) -> a : splitComma rest
        (a, _) -> [a]

-- | The reach option, for this run only: it never changes the store
-- (security review 2026-12-17, M4).
applyStartupReach :: AppState -> Maybe String -> IO (Either String ())
applyStartupReach _ Nothing = pure (Right ())
applyStartupReach st (Just v) = case parseReachMode v of
    Nothing -> pure (Left ("reach must be penumbra, dusk, twilight or daylight, not " ++ show v))
    Just Glare -> pure (Left "reach glare is refused: Glare is selected only in Settings > Privacy, after its warning")
    Just mode -> fmap (const ()) <$> setReachModeFor False st mode

-- | DHT and LAN run only if switched on and the stop allows them (Penumbra
-- refuses both); then the strict MVP gate again, now that the stored stop
-- and the reach option are applied (security review L6): the gate in
-- initCoreRuntime ran before them.
applyStartupDiscovery :: AppState -> StartupEnv -> Maybe String -> IO (Either String (Maybe String))
applyStartupDiscovery st env notice = do
    let cfg = asConfig st
    stopNow <- readIORef (cfgReachMode cfg)
    when (seDHT env == Just "1") (writeIORef (cfgWantDHT cfg) True)
    wantDHT <- readIORef (cfgWantDHT cfg)
    wantLAN <- readIORef (cfgWantLAN cfg)
    let allowed = stopNow /= Penumbra && buildSupportsDiscovery
    writeIORef (cfgDHTEnabled cfg) (wantDHT && allowed)
    writeIORef (cfgMDNSEnabled cfg) (wantLAN && allowed)
    gate <- validateMVPConfig cfg
    pure $ case gate of
        Left violations -> Left ("configuration violates the strict MVP profile: "
            ++ intercalate "; " violations)
        Right () -> Right notice
