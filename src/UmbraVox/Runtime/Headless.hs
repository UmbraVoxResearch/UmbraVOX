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
    , headlessUsage
    , headlessHelpRequested
    , runHeadlessNode
    , createHeadlessState
    , initCoreRuntime
    , initCoreRuntimeWith
    ) where

import Control.Concurrent (threadDelay)
import Control.Exception (finally)
import Control.Monad (forM_, when)
import Data.IORef (readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import System.Exit (ExitCode(..), exitFailure, exitWith)
import System.IO (hPutStrLn, stderr)
import Text.Read (readMaybe)

import UmbraVox.App.Config (AppConfig(..))
import UmbraVox.App.CoreDump (applyCoreDumpPolicy)
import UmbraVox.App.Erase
    (Outcome(..), Pending(..), finishPending, markerPath, outcomeLines)
import UmbraVox.App.Options (currentOptions, dataDirectory)
import UmbraVox.App.MVPGate (validateMVPConfig)
import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.ReviewMark (reviewNoticeLines)
import UmbraVox.App.Shutdown (releaseSecrets, shutdownNetworking)
import UmbraVox.App.Startup
    ( newDefaultAppConfig, initializeIdentityUI, identityStorePathFromOptions, PassphraseUI )
import UmbraVox.App.InstanceLock (lockFiles, lockPaths)
import UmbraVox.App.DisplayName (keepDisplayName)
import UmbraVox.Crypto.Random (initCSPRNG)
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

-- | The usage text of @umbravox-headless@ (@--help@ or @-h@, on stdout,
-- exit 0; review of v0.7.0, R13: @--help@ was refused as an unknown
-- option before).
headlessUsage :: String
headlessUsage = unlines $
    [ "usage: umbravox-headless [--port N] [--agent-id N] [--timeout SECONDS]"
    , "                               [--scenario listen|exchange] [--help]"
    , "  --port N          listening port (default 7853)"
    , "  --agent-id N      agent index, for the log (default 0)"
    , "  --timeout SECONDS how long the scenario waits (default 60)"
    , "  --scenario NAME   listen (default) or exchange"
    , "The configuration file (DATA/config, or --config) is read at start;"
    , "nothing is read from the environment."
    ] ++ reviewNoticeLines

-- | Whether the command line asks for the usage text.
headlessHelpRequested :: [String] -> Bool
headlessHelpRequested args = "--help" `elem` args || "-h" `elem` args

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
-- Both the TUI and headless runtimes share this init path.  The launch
-- options (configuration file and switches, 'UmbraVox.App.Options') are
-- read by the caller before this; 'newDefaultAppConfig' applies them.
-- Returns an 'AppConfig' for callers that need direct access, plus the
-- resolved identity key.
initCoreRuntime :: Maybe Int -> IO (AppConfig, IdentityKey)
initCoreRuntime mPort = initCoreRuntimeWith mPort Nothing (const (pure ()))

-- | Like 'initCoreRuntime' but with an optional interactive passphrase
-- prompt for the encrypted identity store.  Headless callers pass
-- 'Nothing' and fail closed; the TUI passes a no-echo prompt.
--
-- Finding (2026-12-18, S2): the old configuration file fell back to the
-- defaults in silence on any error, and its hash pin was kept in the file
-- it checked (whoever edits the file updates the pin).  Both are removed:
-- the options are read strictly, and an unsafe file is refused.
initCoreRuntimeWith
    :: Maybe Int
    -> Maybe PassphraseUI
    -> (AppConfig -> IO ())  -- ^ before a new store at the prompt
    -> IO (AppConfig, IdentityKey)
initCoreRuntimeWith mPort mPrompt onNewStore = do
    claimInstance  -- first: a second program reads, asks and deletes nothing
    finishDelete  -- before anything else is read or made
    applyCoreDumpPolicy  -- AT-10: strict profile writes no core file
    initCSPRNG
    appCfg <- newDefaultAppConfig
    -- An explicit port from the caller (the headless node's --port).
    case mPort of
        Just p  -> writeIORef (cfgListenPort appCfg) p
        Nothing -> pure ()
    -- Strict MVP profile gate (MVP-03).  Fail closed before any
    -- listener, discovery source or storage backend starts.
    mvpGate <- validateMVPConfig appCfg
    case mvpGate of
        Left violations -> do
            hPutStrLn stderr "FATAL: configuration violates the strict MVP profile:"
            mapM_ (\v -> hPutStrLn stderr ("  - " ++ v)) violations
            exitFailure
        Right () -> pure ()
    -- L22-02: before the passphrase is asked for or read from a file, at
    -- every start of the client and of the headless node.
    mapM_ (hPutStrLn stderr) reviewNoticeLines
    identity <- initializeIdentityUI onNewStore appCfg mPrompt
    -- M24.2: static discovery (the peers option, DNS)
    discovered <- discoverPeers (cfgDiscoveryManager appCfg)
    when (not (null discovered)) $
        logEvent appCfg "discovery.static"
            [("peers_found", show (length discovered))]
    pure (appCfg, identity)

-- | Take the data folder and the identity for this process, or stop here
-- (D25-61).
claimInstance :: IO ()
claimInstance = do
    dir <- dataDirectory =<< currentOptions
    store <- identityStorePathFromOptions
    lockFiles (lockPaths dir store)
        >>= either (\why -> hPutStrLn stderr ("umbravox: " ++ why) >> exitFailure) pure

-- | A delete that was begun is finished at the next start, which then
-- ends: the start after it is an ordinary first start.
finishDelete :: IO ()
finishDelete = finishPending >>= \pending -> case pending of
    NothingPending -> pure ()
    Refused why -> hPutStrLn stderr ("umbravox: " ++ why) >> exitFailure
    Finished outcome -> do
        dir <- dataDirectory =<< currentOptions
        mapM_ (hPutStrLn stderr)
            ("Finishing a delete that was begun." : outcomeLines (markerPath dir) outcome)
        exitWith (if null (ocLeft outcome) then ExitSuccess else ExitFailure 1)

-- | Run a headless UmbraVOX node to completion.
runHeadlessNode :: HeadlessConfig -> IO ExitCode
runHeadlessNode cfg = do
    putStrLn $ "[HEADLESS] agent " ++ show (hcAgentId cfg)
            ++ " starting on port " ++ show (hcPort cfg)

    -- 1. Shared core init (config + identity)
    (appCfg, identity) <- initCoreRuntime (Just (hcPort cfg))
    putStrLn "[HEADLESS] identity initialized"
    keepDisplayName appCfg >>= either (hPutStrLn stderr . ("[HEADLESS] display name not saved: " ++)) pure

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
        -- WF-09: the exit runs the quit's teardown (the listener, the
        -- sessions and requests closed, the in-memory secrets released),
        -- also when the scenario fails.
        (_, "listen") -> runThenStop cs (runListenScenario cs cfg) >> done
        (_, "exchange") -> runThenStop cs (runExchangeScenario cs cfg) >> done
        (_, other) -> do
            hPutStrLn stderr ("[HEADLESS] unknown scenario " ++ show other ++ "; refusing")
            pure (ExitFailure 64)
  where
    done = putStrLn "[HEADLESS] done" >> pure ExitSuccess
    runThenStop cs act = finally act $ do
        _ <- shutdownNetworking (csConfig cs) "Session closed: quit"
        _ <- releaseSecrets (csConfig cs)
        pure ()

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
