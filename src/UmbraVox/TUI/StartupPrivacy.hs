-- SPDX-License-Identifier: Apache-2.0
-- | The privacy part of the start-up, before anything goes onto the network
-- (owner decisions 2026-12-17 and 2026-12-18; review-fix list C: the
-- start-up order as a library function with tests).
--
-- In order: the stored settings, switches and relays ('loadSwitches'); the
-- run-only options (@relays@ checked, @requests@ and @relay_only@ for this
-- run only, @dht@ on; configuration file or switches, S2); which of the
-- DHT and LAN may run now (never with relay-only on); and the strict MVP
-- gate again on the result (security review L6).  Nothing here starts a listener, the DHT, mDNS or a relay:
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
import Data.Maybe (catMaybes, fromMaybe)
import UmbraVox.App.Options (Options(..), currentOptions)
import UmbraVox.App.LanConsent (lanDecision, lanNetworksNotice)
import UmbraVox.Network.LocalNet (LanState(..))
import UmbraVox.App.Switches (loadSwitches, parseRequestPolicyName)

import UmbraVox.App.MVPGate (validateMVPConfig)
import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.BuildProfile (buildSupportsDiscovery)
import UmbraVox.Network.LiveRelay.Protocol (parseRelayEntry)
import UmbraVox.TUI.RuntimeReach (setPrivacyFor)
import UmbraVox.TUI.Types

-- | The launch options the start-up reads (configuration file and
-- switches; never environment variables, S2).
data StartupEnv = StartupEnv
    { seRequests  :: Maybe String   -- ^ @requests@: none or card
    , seRelayOnly :: Maybe Bool     -- ^ @relay_only@
    , seRelays    :: Maybe String   -- ^ @relays@
    , seDHT       :: Maybe String   -- ^ @dht@: @"1"@ when on
    } deriving stock (Eq, Show)

-- | No option set.
noStartupEnv :: StartupEnv
noStartupEnv = StartupEnv Nothing Nothing Nothing Nothing

startupEnvFromProcess :: IO StartupEnv
startupEnvFromProcess = do
    o <- currentOptions
    pure StartupEnv
        { seRequests = optRequests o, seRelayOnly = optRelayOnly o, seRelays = optRelays o
        , seDHT = if optDHT o == Just True then Just "1" else Nothing }

-- | Apply the stored settings and the options.  @Left@: the start must
-- stop (exit status 2), with the reason; never a silent wider setting.
-- @Right@: a notice for the status line, if any.
applyStartupPrivacy :: AppState -> StartupEnv -> IO (Either String (Maybe String))
applyStartupPrivacy st env = do
    let cfg = asConfig st
    (loaded, switchNotice) <- loadSwitches cfg
    lanNotice <- lanNetworksNotice cfg
    let said = catMaybes [switchNotice, lanNotice]
        notice = if null said then Nothing else Just (intercalate "; " said)
    logEvent cfg "settings.loaded" loaded
    -- A malformed relays entry stops the start, as in Settings
    -- (all or nothing): a relay silently dropped would leave the user
    -- unreachable without saying so.
    case malformedRelay (seRelays env) of
        Just s -> pure (Left ("relays: malformed entry " ++ show s
            ++ " (host:port#key, 64 hex digits)"))
        Nothing -> do
            applied <- applyStartupOptions st env
            either (pure . Left) (const (applyStartupDiscovery st env notice)) applied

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

-- | The requests and relay-only options, for this run only: they never
-- change the store (security review 2026-12-17, M4).  An unknown value
-- stops the start, and so does relay-only without a relay (as the reach
-- option penumbra did).
applyStartupOptions :: AppState -> StartupEnv -> IO (Either String ())
applyStartupOptions st env = case (seRequests env, seRelayOnly env) of
    (Nothing, Nothing) -> pure (Right ())
    _ -> do
        policy <- case seRequests env of
            Nothing -> pure (Right Nothing)
            Just v -> pure (maybe (Left ("requests must be none or card, not " ++ show v))
                (Right . Just) (parseRequestPolicyName v))
        either (pure . Left) (\mp -> do
            old <- readIORef (cfgRequestPolicy (asConfig st))
            -- An option left out keeps what the store gave (a run with
            -- --requests alone never turns a stored relay-only off).
            oldRelayOnly <- readIORef (cfgRelayOnly (asConfig st))
            fmap (fmap (const ())) (setPrivacyFor False st (fromMaybe old mp)
                (fromMaybe oldRelayOnly (seRelayOnly env)))) policy

-- | DHT and LAN run only if switched on and relay-only is off (it refuses
-- both); then the strict MVP gate again, now that the stored settings and
-- the options are applied (security review L6): the gate in
-- initCoreRuntime ran before them.
applyStartupDiscovery :: AppState -> StartupEnv -> Maybe String -> IO (Either String (Maybe String))
applyStartupDiscovery st env notice = do
    let cfg = asConfig st
    relayOnly <- readIORef (cfgRelayOnly cfg)
    when (seDHT env == Just "1") (writeIORef (cfgWantDHT cfg) True)
    wantDHT <- readIORef (cfgWantDHT cfg)
    wantLAN <- readIORef (cfgWantLAN cfg)
    let allowed = not relayOnly && buildSupportsDiscovery
    writeIORef (cfgDHTEnabled cfg) (wantDHT && allowed)
    here <- if wantLAN && allowed then lanDecision cfg else pure (Left "")
    writeIORef (cfgMDNSEnabled cfg) (either (const False) (const True) here)
    when (wantLAN && allowed) (writeIORef (lanView (cfgLan cfg)) (Just <$> here))
    gate <- validateMVPConfig cfg
    pure $ case gate of
        Left violations -> Left ("configuration violates the strict MVP profile: "
            ++ intercalate "; " violations)
        Right () -> Right notice
