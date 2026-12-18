-- SPDX-License-Identifier: Apache-2.0
-- | The privacy part of the start-up, before anything goes onto the network
-- (owner decisions 2026-12-17 and 2026-12-18; review-fix list C: the
-- start-up order as a library function with tests).
--
-- In order: the stored stop, switches and relays ('loadSwitches'); the
-- run-only variables (@UMBRAVOX_RELAYS@ checked, @UMBRAVOX_REACH@ for this
-- run only, @UMBRAVOX_DHT=1@); which of the DHT and LAN may run now (never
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

import Data.IORef (readIORef, writeIORef)
import Data.List (intercalate)
import System.Environment (lookupEnv)

import UmbraVox.App.MVPGate (validateMVPConfig)
import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.App.Switches (loadSwitches)
import UmbraVox.BuildProfile (buildSupportsDiscovery)
import UmbraVox.Network.LiveRelay.Protocol (parseRelayEntry)
import UmbraVox.TUI.RuntimeReach (parseReachMode, selectableReachModes, setReachModeFor)
import UmbraVox.TUI.Types

-- | The environment variables the start-up reads (all removed with the
-- others under S2, when configuration files replace them).
data StartupEnv = StartupEnv
    { seReach  :: Maybe String   -- ^ @UMBRAVOX_REACH@
    , seRelays :: Maybe String   -- ^ @UMBRAVOX_RELAYS@
    , seDHT    :: Maybe String   -- ^ @UMBRAVOX_DHT@
    } deriving stock (Eq, Show)

-- | No variable set.
noStartupEnv :: StartupEnv
noStartupEnv = StartupEnv Nothing Nothing Nothing

startupEnvFromProcess :: IO StartupEnv
startupEnvFromProcess =
    StartupEnv <$> lookupEnv "UMBRAVOX_REACH" <*> lookupEnv "UMBRAVOX_RELAYS" <*> lookupEnv "UMBRAVOX_DHT"

-- | Apply the stored settings and the variables.  @Left@: the start must
-- stop (exit status 2), with the reason; never a silent wider stop.
-- @Right@: a notice for the status line, if any.
applyStartupPrivacy :: AppState -> StartupEnv -> IO (Either String (Maybe String))
applyStartupPrivacy st env = do
    let cfg = asConfig st
    (loaded, notice) <- loadSwitches cfg selectableReachModes
    logEvent cfg "settings.loaded" loaded
    -- A malformed UMBRAVOX_RELAYS entry stops the start, as in Settings
    -- (all or nothing): a relay silently dropped would leave the user
    -- unreachable without saying so.
    let specs = filter (not . null) (map (filter (/= ' ')) (splitComma (maybe "" id (seRelays env))))
        bad = [ s | s <- specs, maybe True (const False) (parseRelayEntry s) ]
    case bad of
        (s : _) -> pure (Left ("UMBRAVOX_RELAYS: malformed entry " ++ show s
            ++ " (host:port#key, 64 hex digits)"))
        [] -> do
            reach <- case seReach env of
                Nothing -> pure (Right ())
                Just v -> case parseReachMode v of
                    Nothing -> pure (Left ("UMBRAVOX_REACH must be penumbra, dusk or twilight, not " ++ show v))
                    -- For this run only: the variable never changes the
                    -- store (security review 2026-12-17, M4).
                    Just mode -> fmap (const ()) <$> setReachModeFor False st mode
            case reach of
                Left e -> pure (Left e)
                Right () -> do
                    -- DHT and LAN run only if switched on and the stop
                    -- allows them (Penumbra refuses both).
                    stopNow <- readIORef (cfgReachMode cfg)
                    if seDHT env == Just "1" then writeIORef (cfgWantDHT cfg) True else pure ()
                    wantDHT <- readIORef (cfgWantDHT cfg)
                    wantLAN <- readIORef (cfgWantLAN cfg)
                    let allowed = stopNow /= Penumbra && buildSupportsDiscovery
                    writeIORef (cfgDHTEnabled cfg) (wantDHT && allowed)
                    writeIORef (cfgMDNSEnabled cfg) (wantLAN && allowed)
                    -- The strict MVP gate again, now that the stored stop
                    -- and UMBRAVOX_REACH are applied (security review L6):
                    -- the gate in initCoreRuntime ran before them.
                    gate <- validateMVPConfig cfg
                    pure $ case gate of
                        Left violations -> Left ("configuration violates the strict MVP profile: "
                            ++ intercalate "; " violations)
                        Right () -> Right notice
  where
    splitComma str = case break (== ',') str of
        (a, ',' : rest) -> a : splitComma rest
        (a, _) -> [a]
