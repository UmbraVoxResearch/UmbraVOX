-- SPDX-License-Identifier: Apache-2.0
-- | Terminal-independent UmbraVOX runtime for headless/VM/integration testing.
--
-- Reuses the full network, crypto, and session infrastructure without
-- any TUI dependency.  The TUI is intended to be a thin layer over this
-- runtime in the future.
module UmbraVox.Runtime.Headless
    ( HeadlessConfig(..)
    , defaultHeadlessConfig
    , parseHeadlessArgs
    , headlessScenarios
    , runHeadlessNode
    , createHeadlessState
    , initCoreRuntime
    , initCoreRuntimeNoConfig
    , initCoreRuntimeWith
    , initCoreRuntimeNoConfigWith
    ) where

import Control.Concurrent (threadDelay)
import Control.Monad (forM_, when)
import Data.IORef (readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import System.Environment (lookupEnv)
import System.Exit (ExitCode(..), exitFailure)
import System.IO (hPutStrLn, stderr)
import Text.Read (readMaybe)

import UmbraVox.App.Config (AppConfig(..))
import UmbraVox.App.CoreDump (applyCoreDumpPolicy)
import UmbraVox.App.ConfigFile (loadConfigFile, applyConfigFile, verifyConfigHash)
import UmbraVox.App.MVPGate (validateMVPConfig)
import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.App.Startup
    ( newDefaultAppConfig, initializePersistentIdentityWith )
import UmbraVox.Crypto.Random (initCSPRNG)
import UmbraVox.Crypto.SecureBytes (SecureBytes)
import UmbraVox.Network.Discovery (discoverPeers)
import UmbraVox.App.State (CoreState(..), newCoreState)
import UmbraVox.App.Types (SessionInfo(..))
import UmbraVox.Crypto.Signal.X3DH (IdentityKey)
import UmbraVox.Network.Listener (startListener, noopCallbacks)

-- | Configuration for a headless UmbraVOX node.
data HeadlessConfig = HeadlessConfig
    { hcPort       :: Int        -- ^ listen port (default 7853)
    , hcPeers      :: [String]   -- ^ seed peers ("host:port" format)
    , hcAgentId    :: Int        -- ^ agent index (for logging)
    , hcTimeout    :: Int        -- ^ seconds the scenario waits (0 = no wait)
    , hcScenario   :: String     -- ^ scenario name: one of 'headlessScenarios'
    }

-- | The defaults of @umbravox-headless@ with no option.
defaultHeadlessConfig :: HeadlessConfig
defaultHeadlessConfig = HeadlessConfig
    { hcPort     = 7853
    , hcPeers    = []
    , hcAgentId  = 0
    , hcTimeout  = 60
    , hcScenario = "listen"
    }

-- | The scenarios 'runHeadlessNode' implements.
headlessScenarios :: [String]
headlessScenarios = ["listen", "exchange"]

-- | Parse the command line of @umbravox-headless@.
--
-- Finding (MVP-03/AT-10, 2026-12-15): the parser skipped any option it did
-- not know, crashed on a malformed number ('read'), ran @listen@ for any
-- unknown scenario, and accepted @--peers@, which the node only printed as
-- "connecting to peer" without dialing anyone.  Every one of these is now
-- refused with a message: unknown or incomplete options, a port outside
-- 1..65535, a negative number, an unknown scenario, and @--peers@ (not
-- implemented).
parseHeadlessArgs :: [String] -> Either String HeadlessConfig
parseHeadlessArgs = go defaultHeadlessConfig
  where
    go cfg [] = Right cfg
    go cfg ("--port" : v : rest) = do
        n <- number "--port" v
        if n >= 1 && n <= 65535 then go cfg { hcPort = n } rest
            else Left ("--port must be in 1..65535, got " ++ v)
    go cfg ("--agent-id" : v : rest) = do
        n <- number "--agent-id" v
        go cfg { hcAgentId = n } rest
    go cfg ("--timeout" : v : rest) = do
        n <- number "--timeout" v
        go cfg { hcTimeout = n } rest
    go cfg ("--scenario" : v : rest)
        | v `elem` headlessScenarios = go cfg { hcScenario = v } rest
        | otherwise = Left ("unknown scenario " ++ show v ++ "; known: " ++ unwords headlessScenarios)
    go _ ("--peers" : _) =
        Left "--peers is not implemented: the headless node does not dial peers"
    go _ (opt : _) = Left ("unknown or incomplete option " ++ show opt)
    number opt v = case readMaybe v of
        Just n | n >= 0 -> Right n
        _ -> Left (opt ++ " needs a non-negative integer, got " ++ show v)

-- | Initialize the core runtime: create config and identity.
-- Both the TUI and headless runtimes share this init path.
-- Returns an 'AppConfig' for callers that need direct access, plus the
-- resolved identity key.
initCoreRuntime :: Maybe Int -> Bool -> IO (AppConfig, IdentityKey)
initCoreRuntime mPort skipConfigVerify =
    initCoreRuntimeWith mPort skipConfigVerify Nothing

-- | Like 'initCoreRuntime' but with an optional interactive passphrase
-- prompt for the encrypted identity store.  Headless callers pass
-- 'Nothing' and fail closed; the TUI passes a no-echo prompt.
initCoreRuntimeWith
    :: Maybe Int
    -> Bool
    -> Maybe (IO (Maybe SecureBytes))
    -> IO (AppConfig, IdentityKey)
initCoreRuntimeWith mPort skipConfigVerify mPrompt = do
    applyCoreDumpPolicy  -- AT-10: strict profile writes no core file
    initCSPRNG
    appCfg <- newDefaultAppConfig
    -- Layer 1: apply config file (overrides compile-time defaults)
    fileCfg <- loadConfigFile
    applyConfigFile fileCfg appCfg
    -- M20.4.6: verify config file hash pin — fail closed on mismatch.
    -- Escape hatch: --skip-config-verify flag or UMBRAVOX_SKIP_CONFIG_VERIFY=1.
    envSkip <- lookupEnv "UMBRAVOX_SKIP_CONFIG_VERIFY"
    let skip = skipConfigVerify || envSkip == Just "1"
    hashResult <- verifyConfigHash
    case hashResult of
        Left err | skip -> hPutStrLn stderr ("WARNING: " ++ err ++ " (verification skipped)")
        Left err -> do
            hPutStrLn stderr ("FATAL: " ++ err)
            hPutStrLn stderr "Refusing to load config. Use --skip-config-verify or \
                \UMBRAVOX_SKIP_CONFIG_VERIFY=1 to override."
            exitFailure
        Right () -> pure ()
    -- Layer 2: apply explicit port override from caller (CLI flags etc.)
    case mPort of
        Just p  -> writeIORef (cfgListenPort appCfg) p
        Nothing -> pure ()
    -- Layer 3: strict MVP profile gate (MVP-03).  Fail closed before any
    -- listener, discovery source or storage backend starts.
    mvpGate <- validateMVPConfig appCfg
    case mvpGate of
        Left violations -> do
            hPutStrLn stderr "FATAL: configuration violates the strict MVP profile:"
            mapM_ (\v -> hPutStrLn stderr ("  - " ++ v)) violations
            exitFailure
        Right () -> pure ()
    identity <- initializePersistentIdentityWith appCfg mPrompt
    -- M24.2: run static discovery sources (env var, config file, DNS)
    discovered <- discoverPeers (cfgDiscoveryManager appCfg)
    when (not (null discovered)) $
        logEvent appCfg "discovery.static"
            [("peers_found", show (length discovered))]
    pure (appCfg, identity)

-- | Like 'initCoreRuntime' but skips reading the config file.
-- Used when --no-config is passed on the CLI.
initCoreRuntimeNoConfig :: Maybe Int -> IO (AppConfig, IdentityKey)
initCoreRuntimeNoConfig mPort = initCoreRuntimeNoConfigWith mPort Nothing

-- | Like 'initCoreRuntimeNoConfig' but with an optional interactive
-- passphrase prompt for the encrypted identity store.
initCoreRuntimeNoConfigWith
    :: Maybe Int
    -> Maybe (IO (Maybe SecureBytes))
    -> IO (AppConfig, IdentityKey)
initCoreRuntimeNoConfigWith mPort mPrompt = do
    applyCoreDumpPolicy  -- AT-10: strict profile writes no core file
    initCSPRNG
    appCfg <- newDefaultAppConfig
    -- Skip config file; hardcoded defaults from newDefaultAppConfig apply.
    case mPort of
        Just p  -> writeIORef (cfgListenPort appCfg) p
        Nothing -> pure ()
    -- Strict MVP profile gate (MVP-03), fail closed.
    mvpGate <- validateMVPConfig appCfg
    case mvpGate of
        Left violations -> do
            hPutStrLn stderr "FATAL: configuration violates the strict MVP profile:"
            mapM_ (\v -> hPutStrLn stderr ("  - " ++ v)) violations
            exitFailure
        Right () -> pure ()
    identity <- initializePersistentIdentityWith appCfg mPrompt
    -- M24.2: env var discovery still runs (config file source returns nothing
    -- since --no-config only skips applyConfigFile, not ~/.umbravox/config
    -- reading by the Discovery module -- but that is harmless)
    _ <- discoverPeers (cfgDiscoveryManager appCfg)
    pure (appCfg, identity)

-- | Run a headless UmbraVOX node to completion.
runHeadlessNode :: HeadlessConfig -> IO ExitCode
runHeadlessNode cfg = do
    putStrLn $ "[HEADLESS] agent " ++ show (hcAgentId cfg)
            ++ " starting on port " ++ show (hcPort cfg)

    -- 1. Shared core init (config + identity)
    (appCfg, identity) <- initCoreRuntime (Just (hcPort cfg)) False
    putStrLn "[HEADLESS] identity initialized"

    -- 2. Build CoreState — no TUI fields needed
    cs <- newCoreState appCfg

    -- 3. Start listener using no-op callbacks (headless has no status bar)
    activePort <- readIORef (cfgListenPort appCfg)
    _ <- startListener cs noopCallbacks identity activePort "headless"
    putStrLn $ "[HEADLESS] listening on port " ++ show activePort

    -- 5. Seed peers are not dialed (not implemented); 'parseHeadlessArgs'
    --    refuses --peers, and a caller that sets them is refused here.
    -- 6. Run scenario; an unknown one is refused, never replaced.
    case (hcPeers cfg, hcScenario cfg) of
        (_ : _, _) -> do
            hPutStrLn stderr "[HEADLESS] seed peers are not implemented; refusing"
            pure (ExitFailure 64)
        (_, "listen") -> runListenScenario cs cfg >> done
        (_, "exchange") -> runExchangeScenario cs cfg >> done
        (_, other) -> do
            hPutStrLn stderr ("[HEADLESS] unknown scenario " ++ show other ++ "; refusing")
            pure (ExitFailure 64)
  where
    done = putStrLn "[HEADLESS] done" >> pure ExitSuccess

-- | Return the 'CoreState' as-is.  Kept for API compatibility with callers
-- that previously needed a dummy 'AppState'; now that 'startListener' accepts
-- 'CoreState' directly this is a no-op wrapper.
createHeadlessState :: CoreState -> IO CoreState
createHeadlessState = pure

-- | Listen scenario: hold the port open for the configured timeout.
runListenScenario :: CoreState -> HeadlessConfig -> IO ()
runListenScenario _cs cfg = do
    putStrLn $ "[HEADLESS] listen scenario: waiting " ++ show (hcTimeout cfg) ++ "s"
    when (hcTimeout cfg > 0) $ threadDelay (hcTimeout cfg * 1000000)

-- | Exchange scenario: wait for peer connections, then report session count.
runExchangeScenario :: CoreState -> HeadlessConfig -> IO ()
runExchangeScenario cs cfg = do
    putStrLn "[HEADLESS] exchange scenario: waiting for peers..."
    -- Wait for connections (capped at 30s or configured timeout)
    let waitTime = min 30 (hcTimeout cfg)
    when (waitTime > 0) $ threadDelay (waitTime * 1000000)
    -- Check sessions
    sessions <- readIORef (cfgSessions (csConfig cs))
    let count = Map.size sessions
    putStrLn $ "[HEADLESS] connected peers: " ++ show count
    -- Report each session (actual message exchange requires completed handshake)
    forM_ (Map.toList sessions) $ \(sid, si) -> do
        let name = siPeerName si
        putStrLn $ "[HEADLESS] session " ++ show sid ++ ": " ++ name
    putStrLn $ "[HEADLESS] exchange scenario complete: " ++ show count ++ " peers"
