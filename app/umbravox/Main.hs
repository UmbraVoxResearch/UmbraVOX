{-# LANGUAGE CPP #-}
module Main (main) where

import UmbraVox.App.SecretField (secretBytes)
import UmbraVox.Identity.Passphrase (passphraseBytes)
import UmbraVox.App.StartFlow (Flow(..), chosenPassphrase, wipeFlow)
import UmbraVox.Edit.Line (Line(..))
import UmbraVox.TUI.StartDialog (newUnlockDialog, refuseUnlock, runFirstStart, runUnlock)
import UmbraVox.App.Startup (PassphraseUI(..), textPassphraseUI)
import UmbraVox.TUI.FirstStart (isYes)
import UmbraVox.Edit.Highlight (Look(..), plainLook)
import UmbraVox.App.Highlight (loadHighlight)
import UmbraVox.TUI.Terminal (probeColour)
import UmbraVox.Edit.Picker (newPicker)
import Control.Exception (IOException, SomeException, finally, try)
import Control.Monad (unless, void, when)
import Data.IORef (modifyIORef', IORef, newIORef, readIORef, writeIORef)
import Data.List (intercalate, isPrefixOf)
import UmbraVox.TUI.Ascii (asciiEncoding)
import UmbraVox.TUI.FirstStart (firstStartQuestion)
import UmbraVox.App.Capabilities (Capability(..), capabilityAllowed)
import UmbraVox.App.DisplayName (askDisplayName, keepDisplayName)
import UmbraVox.App.Erase (Outcome(..), outcomeLines)
import UmbraVox.App.InstanceLock (lockFiles)
import UmbraVox.App.Cli (UiFlags(..), parseUiArgs, uiUsage, versionLine)
import UmbraVox.App.Defaults (defaultDHTPort)
import System.Environment (getArgs)
import System.Exit (ExitCode(..), exitWith)
import GHC.Conc (getUncaughtExceptionHandler, setUncaughtExceptionHandler)
import System.IO (hIsTerminalDevice, hSetBuffering, hSetEncoding, hFlush, hSetEcho, hPutStr, hPutStrLn, stdout, stdin, stderr, utf8, BufferMode(..))
import System.Posix.Signals (installHandler, Handler(Catch))
import Foreign.C.Types (CInt(..))
import UmbraVox.App.RuntimeLog (logEvent, runtimeLoggingEnabled)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey)
import UmbraVox.ReviewMark (reviewNoticeLines)
import UmbraVox.BuildProfile
    (buildProfileName, buildSupportsDiscovery, buildSupportsPersistentStorage, mvpStrictProfile
    , releaseProfileName)
import UmbraVox.Protocol.Encoding (defaultPorts)
import UmbraVox.TUI.Types
import UmbraVox.TUI.ChatWrap (emptyPaneCache)
import UmbraVox.TUI.Render (getTermSize, clampSize, calcLayout,
                            withRawMode, render)
import UmbraVox.TUI.Input (eventLoop)
import UmbraVox.TUI.Terminal (mouseOff)
import UmbraVox.TUI.RuntimeNetwork
    (dhtBootstrapEntry, inboundPathOpen, startDHTParticipation, startListenerIfNeeded, startPresenceSync)
import UmbraVox.App.KeepSession (defaultKeepTimes)
import UmbraVox.TUI.HelpScreen (startHelpSharing)
import UmbraVox.TUI.KeepChats (startChatKeeping)
import UmbraVox.App.InviteWait (defaultWaitTimes)
import UmbraVox.TUI.InviteWaiting (startInviteWaiting)
import UmbraVox.TUI.RuntimeRelay (ensureRelayRuntime)
import UmbraVox.TUI.StartupPrivacy (applyStartupPrivacy, startupEnvFromProcess)
import UmbraVox.Runtime.RelayNode
    ( RelayNodeConfig(..), defaultRelayNodeConfig, parseRelayArgsWith, relayBootstrapList
    , relayLocks, relayNodeUsage, runRelayNode )
import UmbraVox.App.Options
import UmbraVox.Runtime.BootstrapSign (runBootstrapCommand)
import UmbraVox.TUI.RuntimeSettings (restartMDNS)
import UmbraVox.Tools.ReleaseBridge (bridgeCommandNames, runBridgeCommand)
import UmbraVox.App.State (newCoreState)
import UmbraVox.TUI.RuntimeBootstrap (startupNotice)
import UmbraVox.Identity.Store (identityStoreBootstrap)
import UmbraVox.Runtime.HelperChild (runHelperChild)
import UmbraVox.Runtime.Headless
    ( initCoreRuntimeWith )
import UmbraVox.App.Startup
    ( applyPersistenceAnswer
    , resolvePersistencePreference
    , PassphraseEntry(..)
    )
import UmbraVox.Plugin.Registry (pluginEnabled, resolveEnable, enablePlugin)
import UmbraVox.Storage.Anthony (loadSetting)
import UmbraVox.App.SwapCheck (swapIsActive)

------------------------------------------------------------------------
-- CLI flag parsing
------------------------------------------------------------------------

-- | Apply parsed CLI flags on top of an already-initialised 'AppConfig'.
applyUiFlags :: UiFlags -> AppConfig -> IO ()
applyUiFlags flags appCfg = do
    when (uiEphemeral flags) $
        writeIORef (cfgEphemeral appCfg) True
    -- --enable-plugin: resolve dependencies and enable in runtime registry
    mapM_ (applyEnablePlugin appCfg) (uiEnablePlugins flags)

applyEnablePlugin :: AppConfig -> String -> IO ()
applyEnablePlugin cfg name = do
    reg <- readIORef (cfgPluginRegistry cfg)
    case resolveEnable name reg of
        Left err -> hPutStrLn stderr ("WARNING: --enable-plugin " ++ name ++ ": " ++ err)
        Right deps -> do
            let reg' = foldr enablePlugin reg deps
            writeIORef (cfgPluginRegistry cfg) reg'

-- Finding: sigWINCH was hardcoded to 28, which is correct for Linux and macOS
--   but wrong for Solaris/illumos where SIGWINCH = 20.
-- Vulnerability: On Solaris the wrong signal number is registered, so terminal
--   resize events are never caught (or the wrong signal handler fires), causing
--   the TUI to render at a stale terminal size for the lifetime of the process.
-- Fix: CPP selects signal number 20 on Solaris/illumos and 28 everywhere else.
-- Verified: Linux/macOS path is unchanged (28); Solaris path compiles to 20;
--   existing tests pass on Linux.
#if defined(solaris2_HOST_OS)
sigWINCH :: CInt
sigWINCH = 20
#else
sigWINCH :: CInt
sigWINCH = 28
#endif

main :: IO ()
main = do
    args <- getArgs
    case args of
        [] -> startUi []
        ["--help"] -> putStr uiUsage
        -- The exact version and profile of these bytes; the dist/ package
        -- smoke test reads it (UVS-BUILD-01).
        -- The second line is the review mark (L22-02); the build reads the
        -- first.
        ["--version"] -> putStrLn versionLine >> mapM_ putStrLn (oneLine reviewNoticeLines)
        -- UI mode with leading flags (e.g. umbravox --port 9000)
        (a : _) | "--" `isPrefixOf` a -> startUi args
        ("config" : rest) -> runConfigCommand rest
        -- The app's helper process: before any configuration, lock or store.
        ["relay", "--child"] -> runHelperChild
        -- T04 public relay mode: headless, never opens the identity store.
        -- Its relay_* settings may come from the configuration file.
        ("relay" : rest) -> do
            let (fileArgs, relayArgs) = splitFileSwitches rest
            set <- case parseSwitches fileArgs of
                Right (f, []) -> pure f
                _ -> hPutStrLn stderr relayNodeUsage >> exitWith (ExitFailure 2)
            opts <- loadOrExit True set
            case parseRelayArgsWith (relayDefaults opts) relayArgs of
                Left e -> do
                    hPutStrLn stderr e
                    hPutStrLn stderr relayNodeUsage
                    exitWith (ExitFailure 2)
                Right relayCfg -> do
                    dir <- dataDirectory opts
                    lockFiles (relayLocks relayCfg dir)
                        >>= either (\e -> hPutStrLn stderr ("umbravox: " ++ e) >> exitWith (ExitFailure 1)) pure
                    r <- runRelayNode relayCfg
                    case r of
                        Left e -> hPutStrLn stderr e >> exitWith (ExitFailure 1)
                        Right () -> pure ()
        -- Signer key and signed bootstrap lists (headless).
        ("bootstrap" : rest) ->
            runBootstrapCommand rest
                >>= either (exitWith . ExitFailure) putStrLn
        ("build" : rest) ->
            exitWith =<< runBridgeCommand "build" rest
        ("test" : rest) ->
            exitWith =<< runBridgeCommand "test" rest
        ("verify" : rest) ->
            exitWith =<< runBridgeCommand "verify" rest
        ("release-lane-readiness" : rest) ->
            exitWith =<< runBridgeCommand "release-lane-readiness" rest
        ("release-lane-readiness-bridge" : rest) ->
            exitWith =<< runBridgeCommand "release-lane-readiness-bridge" rest
        ("vm-smoke" : rest) ->
            exitWith =<< runBridgeCommand "vm-smoke" rest
        ("vm-image-clean" : rest) ->
            exitWith =<< runBridgeCommand "vm-image-clean" rest
        ("vm-image-build" : rest) ->
            exitWith =<< runBridgeCommand "vm-image-build" rest
        ("firecracker-smoke" : rest) ->
            exitWith =<< runBridgeCommand "firecracker-smoke" rest
        ("firecracker-image-build" : rest) ->
            exitWith =<< runBridgeCommand "firecracker-image-build" rest
        ("release-sbom-generate" : rest) ->
            exitWith =<< runBridgeCommand "release-sbom-generate" rest
        ("release-license-bundle-generate" : rest) ->
            exitWith =<< runBridgeCommand "release-license-bundle-generate" rest
        ("release-license-check" : rest) ->
            exitWith =<< runBridgeCommand "release-license-check" rest
        ("release-linking" : rest) ->
            exitWith =<< runBridgeCommand "release-linking" rest
        ("release-manifest" : rest) ->
            exitWith =<< runBridgeCommand "release-manifest" rest
        ("release-checksums" : rest) ->
            exitWith =<< runBridgeCommand "release-checksums" rest
        ("smoke-linux" : rest) ->
            exitWith =<< runBridgeCommand "smoke-linux" rest
        ("smoke-appimage" : rest) ->
            exitWith =<< runBridgeCommand "smoke-appimage" rest
        ("lane-qemu" : rest) ->
            exitWith =<< runBridgeCommand "lane-qemu" rest
        ("lane-firecracker" : rest) ->
            exitWith =<< runBridgeCommand "lane-firecracker" rest
        ("gate-assurance" : rest) ->
            exitWith =<< runBridgeCommand "gate-assurance" rest
        ("vm-integration-test" : rest) ->
            exitWith =<< runBridgeCommand "vm-integration-test" rest
        ("verify-traffic" : rest) ->
            exitWith =<< runBridgeCommand "verify-traffic" rest
        ("vm-forensics" : rest) ->
            exitWith =<< runBridgeCommand "vm-forensics" rest
        ("fstar-report" : rest) ->
            exitWith =<< runBridgeCommand "fstar-report" rest
        ("release-bridge" : cmd : rest) ->
            exitWith =<< runBridgeCommand cmd rest
        (cmd : _) -> do
            putStrLn $ "Unknown command: " ++ cmd
            putStrLn $ if mvpStrictProfile
                then "The strict MVP client takes no subcommand: run it with no argument or with flags (--port, ...)."
                else "Try: " ++ intercalate ", " bridgeCommandNames
            exitWith (ExitFailure 64)

-- | The lines as one, or none.
oneLine :: [String] -> [String]
oneLine ls = [unwords ls | not (null ls)]

-- | Parse the arguments, read the configuration file (unless
-- --no-config) and start the UI; a bad argument or file stops here.
startUi :: [String] -> IO ()
startUi args = case parseUiArgs args of
    Left e -> do
        hPutStrLn stderr ("umbravox: " ++ e)
        hPutStr stderr uiUsage
        exitWith (ExitFailure 2)
    Right (flags, switches) -> do
        _ <- loadOrExit (not (uiNoConfig flags)) switches
        runUi flags

-- | 'loadOptions', kept for the run; an error stops the start (status 2).
loadOrExit :: Bool -> (Options -> Options) -> IO Options
loadOrExit readFileToo switches = do
    r <- loadOptions readFileToo switches
    case r of
        Left e -> do
            hPutStrLn stderr ("umbravox: configuration: " ++ e)
            exitWith (ExitFailure 2)
        Right opts -> do
            mapM_ (hPutStrLn stderr . ("umbravox: " ++)) (optNotices opts)
            setOptions opts
            pure opts

-- | @--data DIR@ and @--config FILE@ out of an argument list, anywhere.
-- The switches of the options the relay takes (@--data@, @--config@ and
-- the announcement's: @--dht-bootstrap@, @--relay-dht-port@ with a value,
-- @--relay-announce@ and @--relay-publish@ alone); the rest are the relay's own.
splitFileSwitches :: [String] -> ([String], [String])
splitFileSwitches = go [] []
  where
    valued = ["--data", "--config", "--dht-bootstrap", "--relay-dht-port"]
    go f o (k : v : rest) | k `elem` valued = go (f ++ [k, v]) o rest
    go f o (a : rest) | a `elem` ["--relay-announce", "--relay-publish"] = go (f ++ [a]) o rest
    go f o (a : rest) = go f (o ++ [a]) rest
    go f o [] = (f, o)

-- | The relay's defaults from the options (relay_port, relay_key_file,
-- relay_host, relay_announce, relay_publish, relay_dht_port and dht_bootstrap); its own
-- switches override them.
relayDefaults :: Options -> RelayNodeConfig
relayDefaults o = defaultRelayNodeConfig
    { rnPort = maybe 7855 id (optRelayPort o)
    , rnKeyFile = maybe "" id (optRelayKeyFile o)
    , rnHost = maybe "<host>" id (optRelayHost o)
    , rnHelpers = maybe "" id (optRelayHelpers o)
    , rnAnnounce = optRelayAnnounce o == Just True
    , rnPublish = optRelayPublish o == Just True
    , rnDHTPort = maybe defaultDHTPort id (optRelayDHTPort o)
    , rnBootstrap = relayBootstrapList (optDHTBootstrap o)
    }

-- | @umbravox config init --role bootstrap|relay [--data DIR | --config FILE]@:
-- write a configuration file with everything off (owner decision S2),
-- mode 0600, never over an existing file.
runConfigCommand :: [String] -> IO ()
runConfigCommand args = case args of
    ("init" : rest) -> do
        let (fileArgs, other) = splitFileSwitches rest
        role <- case other of
            ["--role", r] | Just role <- parseRole r -> pure role
            _ -> usageExit
        set <- case parseSwitches fileArgs of
            Right (f, []) -> pure f
            _ -> usageExit
        path <- configPath (set noOptions)
        r <- writeConfigInit path role
        case r of
            Left e -> hPutStrLn stderr ("umbravox: " ++ e) >> exitWith (ExitFailure 1)
            Right () -> putStrLn ("wrote " ++ path ++ " (everything off; edit it, then start)")
    _ -> usageExit
  where
    usageExit :: IO a
    usageExit = do
        hPutStrLn stderr "usage: umbravox config init --role bootstrap|relay [--data DIR | --config FILE]"
        exitWith (ExitFailure 2)

-- | Prompt for the identity-store passphrase with no echo (MVP-07).
--
-- A new store (@isNew@) offers a generated passphrase for an empty line
-- (REV-D2).  Unlocking an existing store offers nothing of the kind: an
-- empty line there is a refused entry and never creates or changes a
-- store ('UmbraVox.App.Startup').  Returns 'Nothing' when the
-- terminal cannot provide a passphrase (EOF or a non-interactive stdin);
-- the caller fails closed in the strict MVP profile.  The passphrase
-- never transits an environment variable or a world-readable file.
promptPassphrase :: IORef Bool -> IO (Maybe PassphraseEntry)
promptPassphrase newStore = do
    isNew <- readIORef newStore
    putStr $ if isNew
        then "  Identity store passphrase (no echo; leave empty for a generated one): "
        else "  Identity store passphrase (no echo): "
    hFlush stdout
    _ <- try (hSetEcho stdin False) :: IO (Either SomeException ())
    -- Ctrl+C is not caught: the echo is restored and the start ends.
    result <- (try getLine :: IO (Either IOException String))
        `finally` (try (hSetEcho stdin True) :: IO (Either SomeException ()))
    putStrLn ""
    case result of
        Right "" -> pure (Just GeneratePassphrase)
        Right line -> Just . TypedPassphrase <$> passphraseBytes line
        Left _ -> pure Nothing

-- | The y/N question for a weak passphrase (D25-25); only a yes uses it.
askWeak :: a -> IO Bool
askWeak _ = do
    hPutStr stderr "  Use it anyway? [y/N] "
    hFlush stderr
    maybe False isYes <$> readAnswer

-- | Ask for the display name of a new identity, echoed; 'Nothing' when the
-- terminal gives nothing.
promptName :: IO (Maybe String)
promptName = do
    putStr "  Display name (leave empty for a random one): "
    hFlush stdout
    readAnswer

-- | One line from the terminal; 'Nothing' at its end.  Ctrl+C is not
-- caught.
readAnswer :: IO (Maybe String)
readAnswer = either (const Nothing) Just <$> (try getLine :: IO (Either IOException String))

-- | The shared core, started: its configuration and identity, whether the
-- store is new and whether the start dialogs were used.
data Started = Started AppConfig IdentityKey Bool Bool

startCore :: IO Started
startCore = do
    -- Set by the step that runs only before a new store is made.
    newStore <- newIORef False
    terminal <- hIsTerminalDevice stdin
    outTerminal <- hIsTerminalDevice stdout
    let dialogs = terminal && outTerminal
    -- The start dialogs (D25-28): at a terminal the questions are asked in
    -- the app; otherwise the text prompts stay.
    startSize <- getTermSize >>= newIORef
    when dialogs $ void $ installHandler sigWINCH (Catch $ getTermSize >>= writeIORef startSize) Nothing
    firstFlow <- newIORef Nothing
    unlockFlow <- newUnlockDialog
    let textUI = (textPassphraseUI (promptPassphrase newStore)) { uiAcceptWeak = askWeak }
        textNewStore c = writeIORef newStore True >> askDisplayName promptName putStrLn c
        dialogNewStore c = do
            writeIORef newStore True
            flow <- runFirstStart startSize =<< readIORef (cfgDisplayName c)
            writeIORef firstFlow (Just flow)
            askDisplayName (pure (Just (lnText (flName flow)))) (const (pure ())) c
        dialogPrompt = do
            isNew <- readIORef newStore
            flow <- if isNew then readIORef firstFlow else Just <$> runUnlock startSize unlockFlow
            traverse (fmap TypedPassphrase . secretBytes . chosenPassphrase) flow
        dialogUI = PassphraseUI
            { uiPrompt = dialogPrompt
            -- The question was asked in its own step.
            , uiAcceptWeak = const (pure True)
            , uiWrong = \_ -> refuseUnlock unlockFlow >> pure True
            , uiSay = const (pure ())
            }
    (cfg, identity) <- initCoreRuntimeWith Nothing (Just (if dialogs then dialogUI else textUI))
        (if dialogs then dialogNewStore else textNewStore)
    readIORef firstFlow >>= mapM_ wipeFlow
    readIORef unlockFlow >>= wipeFlow
    isNew <- readIORef newStore
    pure (Started cfg identity isNew dialogs)

-- | A new store started in plain text is asked once, before anything
-- starts.  The start screen asks nothing (D25-64): requests go on with the
-- first invitation.
askRequests :: Bool -> Bool -> AppState -> IO ()
askRequests isNew dialogs st = do
    terminal <- hIsTerminalDevice stdin
    when (isNew && terminal && not dialogs) $
        firstStartQuestion (hFlush stdout >> readAnswer) putStrLn st

runUi :: UiFlags -> IO ()
runUi flags = do
    -- Ensure stdout handles UTF-8 for Unicode box-drawing characters
    hSetEncoding stdin utf8
    ascii <- (== Just True) . optAscii <$> currentOptions
    hSetEncoding stdout (if ascii then asciiEncoding else utf8)
    when ascii (hSetEncoding stderr asciiEncoding)
    hSetBuffering stdout (BlockBuffering (Just 8192))
    -- Shared core init (config + identity) via headless runtime.
    -- Layer 1+2: defaults → config file (skipped when --no-config).
    -- Layer 3: CLI flags override config file values.
    -- The identity store passphrase is prompted with no echo; headless
    -- deployments instead set passphrase_file (configuration).
    Started cfg identity newStore dialogs <- startCore
    applyUiFlags flags cfg
    -- After the flags: an ephemeral run keeps its name for the run only.
    keepDisplayName cfg >>= either (hPutStrLn stderr . ("WARNING: display name not saved: " ++)) pure
    debugLogging <- runtimeLoggingEnabled cfg
    (initRows, initCols) <- getTermSize
    let (r0, c0) = clampSize initRows initCols
    termRef <- newIORef (initRows, initCols)
    coreState <- newCoreState cfg
    st <- AppState coreState <$> newIORef 0 <*> newIORef ContactPane
                             <*> newIORef "" <*> newIORef ""
                             <*> newIORef True
                             <*> newIORef 0
                             <*> newIORef 0 <*> newIORef 0 <*> newIORef ""
                             <*> newIORef Nothing  -- asDialogMode
                             <*> newIORef (calcLayout r0 c0)
                             <*> newIORef 0
                             <*> pure termRef
                             <*> newIORef Nothing  -- asMenuOpen
                             <*> newIORef 0        -- asMenuIndex
                             <*> newIORef 0        -- asDialogTab
                             <*> newIORef Nothing  -- asLastRenderToken
                             <*> newIORef False    -- asRegenCheckbox
                             <*> newIORef 0        -- asDialogScroll
                             <*> newIORef Nothing  -- asSelectionStart
                             <*> newIORef True     -- asShowIdentity
                             <*> newIORef ""       -- asLinkText
                             <*> newIORef ""       -- asLinkUrl
                             <*> newIORef 0        -- asLinkFocus
                             <*> newIORef plainLook
                             <*> newIORef newPicker
                             <*> newIORef 0        -- asEmojiPage
                             <*> newIORef ""       -- asEmojiSearch
                             <*> newIORef 0        -- asEmojiCategory
                             <*> newIORef emptyComposer
                             <*> newIORef []       -- asArrivals
                             <*> newIORef emptyPaneCache
                             <*> newIORef Nothing  -- asDrawn
                             <*> newIORef Nothing  -- asDrag
                             <*> newIORef emptyEdit
                             <*> newIORef noCover
    -- identity already initialized by initCoreRuntime above
    highlight <- loadHighlight cfg
    writeIORef (asLook st) (plainLook { lkChoice = highlight, lkAscii = ascii })
    when debugLogging $ logEvent cfg "app.start" []
    -- The stored settings, switches and relays, then the run-only options,
    -- before any network start, so nothing is announced or published first
    -- (TUI.StartupPrivacy).  An unknown value, relay-only without a relay
    -- or a strict-profile violation stops here: never a silent wider
    -- setting.
    privacy <- applyStartupPrivacy st =<< startupEnvFromProcess
    case privacy of
        Left e -> do
            hPutStrLn stderr ("umbravox: " ++ e)
            exitWith (ExitFailure 2)
        Right notice -> case notice of
            Nothing -> pure ()
            Just n -> do
                putStrLn ("  Privacy: " ++ n)
                writeIORef (asStatusMsg st) n
    askRequests newStore dialogs st
    activeListenPort <- readIORef (cfgListenPort cfg)
    putStrLn ""
    -- A listener only with an inbound path, never with relay-only on
    -- (privacy review 2026-12-17, F3/F4).
    inbound <- inboundPathOpen cfg
    if not inbound
        then putStrLn "  Network: no listener (no advertised endpoint, LAN off, or relay-only on)"
        else do
            putStrLn $ "  Network: starting tcp listener on " ++ show activeListenPort
            let primaryPort = case defaultPorts of
                    (p:_) -> Just p
                    [] -> Nothing
            when (Just activeListenPort /= primaryPort) $ case primaryPort of
                Just p -> putStrLn $ "  Network: primary port " ++ show p
                    ++ " unavailable; using " ++ show activeListenPort
                Nothing -> pure ()
            void (startListenerIfNeeded st identity activeListenPort "startup")
    wantLAN <- readIORef (cfgWantLAN cfg)
    when (buildSupportsDiscovery && wantLAN) (restartMDNS st)
    -- MVP-NET-DHT / MVP-NET-03: opt-in participation starts with the app
    -- when the user enabled it (the dht option).  A DHT start failure is
    -- reported and the preference cleared; it never blocks the session.
    -- The rendezvous presence timer is a no-op without a configured target.
    startUiDiscovery cfg st
    -- Relays (doc/recovery/LIVE-RELAY.md): parking at the configured relays or
    -- the own relay; a no-op unless a relay is set or known.
    ensureRelayRuntime st identity
    _ <- startChatKeeping defaultKeepTimes st
    _ <- startInviteWaiting defaultWaitTimes st
    _ <- startHelpSharing st
    -- Ask user about persistence mode before attempting DB download
    putStrLn ""
    putStrLn "  UmbraVOX - Post-Quantum Encrypted Messaging"
    putStrLn ""
    -- "profile" is the release profile, "build" the compile flavour
    -- (review of v0.7.0, R07); the version line uses the same words.
    putStrLn $ "  Profile: " ++ releaseProfileName
        ++ " (build flavour " ++ buildProfileName ++ ")"
    resolveStorageMode cfg
    printActivePlugins cfg
    loadPersistedUiSettings cfg st
    -- M17.5.4: warn when ephemeral mode is active and swap is detected
    isEphemeral <- readIORef (cfgEphemeral cfg)
    when isEphemeral $ do
        hasSwap <- swapIsActive
        when hasSwap $ do
            let warn = "WARNING: Swap is active \x2014 ephemeral keys may be written to disk"
            writeIORef (asStatusMsg st) warn
            putStrLn $ "  " ++ warn
    -- A saved bootstrap list the present rules refuse was left out when the
    -- store was read; say so once.
    readIORef (cfgIdentityStore cfg) >>= mapM_ (\store -> identityStoreBootstrap store
        >>= startupNotice cfg
        >>= mapM_ (\n -> writeIORef (asStatusMsg st) n >> putStrLn ("  " ++ n)))
    _ <- installHandler sigWINCH (Catch $ getTermSize >>= writeIORef (asTermSize st)) Nothing
    let restoreTerminal = do
            hSetEcho stdin True
            hSetBuffering stdin LineBuffering
            -- Show cursor
            putStr "\ESC[?25h"
            putStr mouseOff
            hFlush stdout
    -- A thread's uncaught exception goes to the log, never onto the screen.
    -- Afterwards the usual handler is back: a crash of the program is shown.
    usual <- getUncaughtExceptionHandler
    setUncaughtExceptionHandler $ \e ->
        logEvent cfg "app.thread_error" [("reason", show e)]
    withRawMode (askColour st ascii >> render st >> eventLoop st)
        `finally` (restoreTerminal >> setUncaughtExceptionHandler usual)
    erased <- cuErased <$> readIORef (asCover st)
    case erased of
        Nothing -> putStrLn "Goodbye."
        Just (marker, outcome) -> do
            mapM_ putStrLn (outcomeLines marker outcome)
            hFlush stdout
            unless (null (ocLeft outcome)) $ exitWith (ExitFailure 1)

-- | Ask the terminal once whether it has colour, for the highlight.
askColour :: AppState -> Bool -> IO ()
askColour st ascii = unless ascii $ do
    answered <- probeColour
    modifyIORef' (asLook st) (\look -> look { lkColourAnswered = answered })

-- | Start opt-in discovery services: DHT participation and presence sync.
startUiDiscovery :: AppConfig -> AppState -> IO ()
startUiDiscovery cfg st =
    when buildSupportsDiscovery $ do
        dhtOn <- readIORef (cfgDHTEnabled cfg)
        when dhtOn $ do
            r <- startDHTParticipation st
            case r of
                Left e -> do
                    putStrLn ("  Network: DHT start failed: " ++ e)
                    writeIORef (cfgDHTEnabled cfg) False
                Right () -> do
                    putStrLn "  Network: DHT participation enabled"
                    mEntry <- dhtBootstrapEntry st
                    case mEntry of
                        Nothing -> pure ()
                        Just entry -> do
                            putStrLn ("  Network: DHT bootstrap entry: " ++ entry)
                            writeIORef (asStatusMsg st) ("DHT bootstrap entry: " ++ entry)
        startPresenceSync st

-- | Resolve the persistent-storage preference, prompting the user when no
-- persisted preference exists.
resolveStorageMode :: AppConfig -> IO ()
resolveStorageMode cfg
    -- The strict profile has no storage setting to offer (REV-03): the
    -- identity and contacts are in the encrypted store, messages are not
    -- saved, and no line suggests a mode to choose.
    | mvpStrictProfile =
        putStrLn "  Storage: messages are live only and not saved (the identity and contacts are in the encrypted store)"
    | not buildSupportsPersistentStorage =
        putStrLn "  Storage: ephemeral mode (compile-time locked)"
    | otherwise = do
            persistedPreference <- resolvePersistencePreference cfg
            case persistedPreference of
                Just True -> do
                    putStrLn "  Initializing database..."
                    nRestored <- applyPersistenceAnswer cfg "yes"
                    dbEnabled <- readIORef (cfgDBEnabled cfg)
                    if dbEnabled
                        then putStrLn $ "  Storage: persistent mode (" ++ show nRestored ++ " conversations restored)"
                        else putStrLn "  Storage: ephemeral mode (DB unavailable)"
                Just False -> do
                    _ <- applyPersistenceAnswer cfg "no"
                    putStrLn "  Storage: ephemeral mode"
                -- No question at start (owner decision 2026-12-17, "no
                -- startup decisions"): storage stays off until it is
                -- switched on in Settings > Storage.
                Nothing -> putStrLn "  Storage: ephemeral mode (persistent storage off; Settings > Storage turns it on)"

-- | Print the active plugins from the runtime plugin registry.
printActivePlugins :: AppConfig -> IO ()
printActivePlugins cfg
    -- No plugin line where the profile has no plugin settings (REV-03).
    | not (capabilityAllowed CapPluginSettings) = pure ()
    | otherwise = do
    -- Print active plugins from the runtime plugin registry
    pluginReg <- readIORef (cfgPluginRegistry cfg)
    let activePluginIds =
            [ "key-persistence", "message-storage", "ratchet-persistence"
            , "runtime-logging", "full-persistence"
            ]
        activePlugins = filter (`pluginEnabled` pluginReg) activePluginIds
    if null activePlugins
        then putStrLn "  Plugins: none active (ephemeral mode)"
        else putStrLn $ "  Plugins: " ++ intercalate ", " activePlugins

-- | Load persisted UI settings from the database when one is available.
loadPersistedUiSettings :: AppConfig -> AppState -> IO ()
loadPersistedUiSettings cfg st = do
    -- Load persisted UI settings if DB is available
    mDb <- readIORef (cfgAnthonyDB cfg)
    case mDb of
        Just db -> do
            mRichText <- loadSetting db "rich_text"
            case mRichText of
                Just "off" -> writeIORef (asRichText st) False
                _          -> pure ()
        Nothing -> pure ()
