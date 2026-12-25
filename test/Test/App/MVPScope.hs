-- SPDX-License-Identifier: Apache-2.0
-- | Owner scope reduction S1/S2 (2026-12-15): live groups and the
-- private/project rendezvous service follow the first MVP (release R3.1)
-- and are unreachable in the strict MVP profile (TODO M45.0, AT-10).
--
-- Since the critical review of v0.7.0 (2026-12-18, R02/R04/R07; REV-02,
-- REV-03) the same holds for every capability the strict profile excludes:
-- private identity export and import, the Signal bridge, the storage and
-- plugin preferences, the DNS SRV discovery source, the group help text
-- and the @--ephemeral@ / @--enable-plugin@ flags.  One capability table
-- ('UmbraVox.App.Capabilities') decides what is rendered and what is
-- dispatched; these tests take each route in turn (menu, keys dialog
-- shortcut, mouse-independent dispatcher, Settings tab, CLI flag, option
-- key, help text) and check that it is refused and that nothing changes.
--
-- Every assertion is profile-aware.  In a development build the
-- capabilities stay reachable; in a build with the cabal flag
-- @mvp-profile@ (@./uv test secure-mvp-strict@) each path must refuse.
module Test.App.MVPScope (runTests) where

import Data.Char (toLower)
import Data.IORef (readIORef, writeIORef)
import Data.List (isInfixOf, isPrefixOf, nub)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import qualified Data.Map.Strict as Map

import Test.Util (assertEq)
import Test.TUI.Sim.Util (isDlgPromptWithSubstring, mkTestState)
import qualified UmbraVox.Crypto.Generated.FFI.Ed25519Extended as Ed25519FFI
import UmbraVox.App.Capabilities
    ( Capability(..), capabilityAllowed, capabilityName, refusedCapabilities
    , requireCapability )
import UmbraVox.App.Cli (UiFlags(..), parseUiArgs, uiUsage, versionLine)
import UmbraVox.App.MVPGate (mvpConfigViolations)
import UmbraVox.App.Options
    ( okName, availableOptionKeys, parseConfigText, parseSwitch )
import UmbraVox.BuildProfile
    ( MVPFeature(..), buildProfileName, mvpAllowlistedFeatures, mvpDeferredFeatures
    , mvpExcludedFeatures, mvpFeatureGate, mvpFeatureName, mvpStrictProfile
    , releaseProfileName )
import UmbraVox.Identity.Pin (identityFingerprint)
import UmbraVox.Network.Rendezvous.Client (RendezvousTarget(..))
import UmbraVox.Protocol.Group
    ( Member(..), Role(..), groupStateGroupId, initialGroupState, newGroupId )
import UmbraVox.TUI.Dialog
    ( aboutOverlayLines, helpOverlayLines, keysOverlayLines
    , newConnOverlayLines, settingsOverlayLines, settingsTabAt, settingsTabLabels )
import UmbraVox.TUI.Handshake (genIdentity)
import UmbraVox.TUI.Input (handleDialog, handleNewConnDlg, handleNormal, handleSettingsDlg)
import UmbraVox.TUI.RuntimeCommand (commandForMenuItem, runRuntimeCommand)
import UmbraVox.App.Switches (parseRequestPolicyName)
import UmbraVox.TUI.Types
import UmbraVox.Tools.ReleaseBridge (bridgeCommandNames, runBridgeCommand)
import UmbraVox.Runtime.Headless
    ( HeadlessConfig(..), headlessHelpRequested, headlessUsage, parseHeadlessArgs )
import UmbraVox.Version (version)
import UmbraVox.App.CoreDump (applyCoreDumpPolicy, coreDumpLimit, processDumpable)
import System.Exit (ExitCode (..))

runTests :: IO Bool
runTests = do
    putStrLn ("App.MVPScope (S1/S2), strict profile: " ++ show mvpStrictProfile)
    putStrLn (replicate 40 '-')
    results <- sequence
        [ testDeferredSet
        , testFeatureGate
        , testMenuItems
        , testCtrlG
        , testNewConnDialog
        , testGroupCommand
        , testRendezvousConfig
        , testGroupStateConfig
        , testToolingCommands
        , testHeadlessArgs
        , testCoreDumpPolicy
        , testConnectionModes
        -- The strict surface allowlist (R02, R04, R07; REV-02, REV-03).
        , testCapabilityTable
        , testMenuEntriesAgree
        , testIdentityExportRefused
        , testKeysDialogActions
        , testBridgeRefused
        , testStorageAndPluginSettingsRefused
        , testSettingsTabs
        , testHelpAndAboutClaims
        , testDNSDiscoveryRefused
        , testCliFlags
        , testOptionKeys
        , testHeadlessHelp
        , testProfileWording
        ]
    pure (and results)

-- | The deferred set is exactly groups and both rendezvous services, none
-- of them is in the allowlist, and each is in the exclusion list.
testDeferredSet :: IO Bool
testDeferredSet = do
    a <- assertEq "deferred features (S1/S2)"
        [MVPPrivateRendezvous, MVPProjectService, MVPGroupMessaging]
        (filter (`elem` mvpDeferredFeatures) [minBound .. maxBound])
    b <- assertEq "no deferred feature allowlisted" []
        (filter (`elem` mvpDeferredFeatures) mvpAllowlistedFeatures)
    c <- assertEq "every deferred feature listed as excluded" True
        (all (\f -> mvpFeatureName f `elem` map fst mvpExcludedFeatures) mvpDeferredFeatures)
    d <- assertEq "one-to-one MVP capabilities stay allowlisted"
        [MVPIdentityPersistence, MVPVerifiedContacts, MVPLanDiscovery, MVPDHTDiscovery, MVPLiveRelay]
        mvpAllowlistedFeatures
    pure (a && b && c && d)

-- | The typed gate refuses exactly in the strict profile.
testFeatureGate :: IO Bool
testFeatureGate =
    assertEq "deferred features refused iff strict profile"
        (map (const mvpStrictProfile) mvpDeferredFeatures)
        (map (either (const True) (const False) . mvpFeatureGate) mvpDeferredFeatures)

-- | The Prefs menu offers group items only where groups are reachable.
testMenuItems :: IO Bool
testMenuItems = do
    let groupItems = filter (\i -> "Group" `isInfixOf` i) (menuTabItems MenuPrefs)
    assertEq "group menu items follow the profile"
        (if mvpStrictProfile then [] else
            ["Create Group", "Invite To Group", "Remove From Group", "Rekey Group"])
        groupItems

-- | Ctrl+G opens the group prompt only where groups are reachable; in the
-- strict profile no prompt opens and the status names the release.
testCtrlG :: IO Bool
testCtrlG = do
    st <- mkTestState
    handleNormal st KeyCtrlG
    dlg <- readIORef (asDialogMode st)
    status <- readIORef (asStatusMsg st)
    if mvpStrictProfile
        then do
            a <- assertEq "Ctrl+G opens no group prompt" False (isDlgPromptWithSubstring "Group" dlg)
            b <- assertEq "Ctrl+G status names R3.1" True ("R3.1" `isInfixOf` status)
            pure (a && b)
        else assertEq "Ctrl+G opens group prompt" True (isDlgPromptWithSubstring "Group" dlg)

-- | The New Conversation dialog offers and accepts '3' only where groups
-- are reachable.
testNewConnDialog :: IO Bool
testNewConnDialog = do
    st <- mkTestState
    writeIORef (asDialogMode st) (Just DlgNewConn)
    handleNewConnDlg st (KeyChar '3')
    dlg <- readIORef (asDialogMode st)
    let offered = any ("[ Group ]" `isInfixOf`) newConnOverlayLines
    a <- assertEq "group choice offered iff groups reachable" (not mvpStrictProfile) offered
    b <- assertEq "'3' opens group prompt iff groups reachable" (not mvpStrictProfile)
        (isDlgPromptWithSubstring "Group" dlg)
    pure (a && b)

-- | A group command reached by any path passes the gate first.
testGroupCommand :: IO Bool
testGroupCommand = do
    st <- mkTestState
    runRuntimeCommand st CmdCreateGroup
    dlg <- readIORef (asDialogMode st)
    status <- readIORef (asStatusMsg st)
    if mvpStrictProfile
        then do
            a <- assertEq "CmdCreateGroup opens no prompt" False
                (isDlgPromptWithSubstring "group" dlg || isDlgPromptWithSubstring "Group" dlg)
            b <- assertEq "CmdCreateGroup refused with R3.1" True ("R3.1" `isInfixOf` status)
            pure (a && b)
        else assertEq "CmdCreateGroup opens create prompt" True
            (isDlgPromptWithSubstring "Create group" dlg)

-- | A configured rendezvous target violates the strict profile.
testRendezvousConfig :: IO Bool
testRendezvousConfig = do
    st <- mkTestState
    let cfg = asConfig st
    base <- mvpConfigViolations cfg
    writeIORef (cfgRendezvousTarget cfg)
        (Just RendezvousTarget { rtHost = "rendezvous.invalid", rtPort = 7443
                               , rtNamespace = C8.pack "test" })
    vs <- mvpConfigViolations cfg
    let added = filter (`notElem` base) vs
    assertEq "rendezvous target rejected iff strict profile" mvpStrictProfile
        (any ("rendezvous" `isInfixOf`) added)

-- | Group state present at startup violates the strict profile.
testGroupStateConfig :: IO Bool
testGroupStateConfig = do
    st <- mkTestState
    let cfg = asConfig st
    base <- mvpConfigViolations cfg
    edPub <- Ed25519FFI.ed25519PublicKey (BS.pack [1 .. 32])
    let xPub = BS.pack [201 .. 232]
    mfp <- identityFingerprint edPub xPub
    case mfp of
        Nothing -> assertEq "test member fingerprint" True False
        Just fp -> do
            gid <- newGroupId
            egs <- initialGroupState gid
                [Member { memberId = fp, memberRole = RoleOwner
                        , memberEd25519 = edPub, memberX25519 = xPub }]
            case egs of
                Left e -> do
                    putStrLn ("  FAIL: initialGroupState: " ++ show e)
                    pure False
                Right gs -> do
                    writeIORef (cfgGroups cfg) (Map.singleton (groupStateGroupId gs) gs)
                    vs <- mvpConfigViolations cfg
                    let added = filter (`notElem` base) vs
                    assertEq "group state rejected iff strict profile" mvpStrictProfile
                        (any ("group" `isInfixOf`) added)

-- | AT-10 finding (2026-12-15): the client's CLI dispatched development and
-- release tooling (make, VM image build and clean, release steps).  In the
-- strict profile every one of them is refused before any process starts
-- (exit 64).  In a development build they stay available and are not run
-- here (they would start make or QEMU); an unknown command is refused in
-- both profiles.
testToolingCommands :: IO Bool
testToolingCommands = do
    unknown <- runBridgeCommand "no-such-command" []
    a <- assertEq "unknown tooling command refused" (ExitFailure 64) unknown
    b <- assertEq "25 tooling commands listed" 25 (length bridgeCommandNames)
    if mvpStrictProfile
        then do
            codes <- mapM (\c -> runBridgeCommand c []) bridgeCommandNames
            c <- assertEq "strict profile refuses every tooling command"
                (map (const (ExitFailure 64)) bridgeCommandNames) codes
            pure (a && b && c)
        else pure (a && b)

-- | AT-10 / MVP-03 finding (2026-12-15): umbravox-headless, a shipped
-- executable, ignored unknown options, crashed on a malformed number, ran
-- "listen" for an unknown scenario and accepted --peers without dialing.
-- Each is now refused; the supported options still parse.
testHeadlessArgs :: IO Bool
testHeadlessArgs = do
    let ok = either (const Nothing) Just . parseHeadlessArgs
        refused = either (const True) (const False) . parseHeadlessArgs
        good = ok ["--port", "9000", "--agent-id", "2", "--timeout", "5", "--scenario", "exchange"]
    a <- assertEq "supported options parse"
        (Just (9000, 2, 5, "exchange", []))
        (fmap (\c -> (hcPort c, hcAgentId c, hcTimeout c, hcScenario c, hcPeers c)) good)
    b <- assertEq "no option gives the defaults" (Just (7853, "listen")) (fmap (\c -> (hcPort c, hcScenario c)) (ok []))
    c <- assertEq "refused: unknown option, incomplete option, bad number, port range, scenario, --peers"
        (replicate 7 True)
        (map refused
            [ ["--verbose"], ["--port"], ["--port", "x"], ["--port", "0"], ["--timeout", "-1"]
            , ["--scenario", "flood"], ["--peers", "10.0.0.1:7853"] ])
    pure (a && b && c)

-- | AT-10 (2026-12-15): the strict profile sets the core-file size limits
-- to zero, so a crash writes no process memory to disk; a development
-- build keeps the inherited limits.
testCoreDumpPolicy :: IO Bool
testCoreDumpPolicy = do
    before <- coreDumpLimit
    dumpBefore <- processDumpable
    applyCoreDumpPolicy
    after <- coreDumpLimit
    dumpAfter <- processDumpable
    if mvpStrictProfile
        then do
            a <- assertEq "strict profile: core-file limits are zero" (Just 0, Just 0) after
            b <- assertEq "strict profile: process is non-dumpable (PR_GET_DUMPABLE)" (Just 0) dumpAfter
            pure (a && b)
        else do
            a <- assertEq "development build: core-file limits unchanged" before after
            b <- assertEq "development build: dumpable flag unchanged" dumpBefore dumpAfter
            pure (a && b)

-- | Finding (second expert review 2026-12-17): no build may reach an
-- accept-all setting from Settings.  Owner decision MVP-S08 (2026-12-18):
-- the named stops are replaced by two settings (requests none/card,
-- relay-only off/on); the internal reach mode is derived from them and
-- neither build offers requests from anyone or from nearby users.
testConnectionModes :: IO Bool
testConnectionModes = do
    let policies = [minBound .. maxBound] :: [RequestPolicy]
        modes = [ reachModeOf p r | p <- policies, r <- [False, True] ]
    a <- assertEq "two request policies: none and card" [RequestsNone, RequestsCard] policies
    b <- assertEq "the reach mode is derived from the two settings"
        [Dusk, Penumbra, Twilight, Penumbra] modes
    c <- assertEq "their stored names; anything else, including the old stops, is refused"
        (Just RequestsNone, Just RequestsCard, Nothing, Nothing, Nothing, Nothing)
        (parseRequestPolicyName "none", parseRequestPolicyName "CARD"
        , parseRequestPolicyName "anyone", parseRequestPolicyName "nearby"
        , parseRequestPolicyName "daylight", parseRequestPolicyName "glare")
    d <- assertEq "the reach mode has no accept-all stop" [Penumbra, Dusk, Twilight]
        ([minBound .. maxBound] :: [ReachMode])
    pure (a && b && c && d)

------------------------------------------------------------------------
-- The strict surface allowlist (review of v0.7.0, R02/R04/R07)
------------------------------------------------------------------------

-- | 'isRight' for an 'Either String ()'.
permitted :: Either String () -> Bool
permitted (Right ()) = True
permitted (Left _)   = False

-- | The capability table refuses exactly the excluded surface in the
-- strict profile and nothing in a development build; each refusal says so.
testCapabilityTable :: IO Bool
testCapabilityTable = do
    let expected
            | mvpStrictProfile =
                [ CapIdentityExport, CapChatTransfer, CapBridge, CapStorageSettings
                , CapPluginSettings, CapDNSDiscovery, CapGroups, CapRendezvous
                , CapEphemeralMode ]
            | otherwise = []
        results = map requireCapability [minBound .. maxBound]
    a <- assertEq "refused capabilities follow the profile" expected refusedCapabilities
    b <- assertEq "requireCapability refuses exactly those" (map (not . permitted) results)
        (map (not . capabilityAllowed) [minBound .. maxBound])
    c <- assertEq "every refusal has a reason" True
        (all (either (not . null) (const True)) results)
    d <- assertEq "capability names are unique and non-empty" True
        (let names = map capabilityName [minBound .. maxBound]
         in names == nub names && all (not . null) names)
    pure (a && b && c && d)

-- | One list feeds the labels and the commands: every rendered item has
-- its command at its index, and no item or command needs a refused
-- capability.
testMenuEntriesAgree :: IO Bool
testMenuEntriesAgree = do
    let tabs = [minBound .. maxBound] :: [MenuTab]
        entries = concatMap menuTabEntries tabs
    a <- assertEq "labels are the entries' labels" (map menuTabItems tabs)
        (map (map fst . menuTabEntries) tabs)
    b <- assertEq "no menu command needs a refused capability" []
        [ cmd | (_, cmd) <- entries, not (maybe True capabilityAllowed (commandCapability cmd)) ]
    c <- assertEq "every item dispatches its own command" []
        [ (tab, ix) | tab <- tabs, let es = menuTabEntries tab
            , (ix, (_, cmd)) <- zip [0 ..] es, commandForMenuItem tab ix /= Just cmd ]
    d <- assertEq "an index past the end has no command" Nothing
        (commandForMenuItem MenuIdentity (length (menuTabEntries MenuIdentity)))
    pure (a && b && c && d)

-- | Private identity export and import (D03-B): the dispatcher refuses
-- both commands and the keys dialog's e/i shortcuts, whatever reaches
-- them; the Identity menu does not list them.
testIdentityExportRefused :: IO Bool
testIdentityExportRefused = do
    st <- mkTestState
    runRuntimeCommand st CmdOpenExportWarn
    dlgWarn <- readIORef (asDialogMode st)
    statusWarn <- readIORef (asStatusMsg st)
    runRuntimeCommand st CmdOpenImportKey
    dlgImport <- readIORef (asDialogMode st)
    writeIORef (asDialogMode st) (Just DlgKeys)
    writeIORef (asStatusMsg st) ""
    handleDialog st (KeyChar 'e')
    dlgKey <- readIORef (asDialogMode st)
    statusKey <- readIORef (asStatusMsg st)
    let identityItems = menuTabItems MenuIdentity
    if mvpStrictProfile
        then do
            a <- assertEq "CmdOpenExportWarn opens nothing" Nothing dlgWarn
            b <- assertEq "CmdOpenImportKey opens nothing" Nothing dlgImport
            c <- assertEq "keys dialog 'e' opens nothing" (Just DlgKeys) dlgKey
            d <- assertEq "the refusal names the strict profile" True
                (all ("not available in the strict profile" `isInfixOf`) [statusWarn, statusKey])
            e <- assertEq "Identity menu: no Export Keys or Import Keys" False
                (any ("Keys" `isInfixOf`) identityItems)
            pure (a && b && c && d && e)
        else do
            a <- assertEq "CmdOpenExportWarn opens the warning" (Just DlgExportWarn) dlgWarn
            b <- assertEq "CmdOpenImportKey opens the import prompt" True
                (isDlgPromptWithSubstring "Import Identity Key" dlgImport)
            c <- assertEq "keys dialog 'e' opens the warning" (Just DlgExportWarn) dlgKey
            d <- assertEq "Identity menu lists Export Keys and Import Keys" True
                (all (`elem` identityItems) ["Export Keys", "Import Keys"])
            pure (a && b && c && d)

-- | The keys dialog's action row offers export and import only where the
-- profile offers them.
testKeysDialogActions :: IO Bool
testKeysDialogActions = do
    st <- mkTestState
    ik <- genIdentity
    writeIORef (cfgIdentity (asConfig st)) (Just ik)
    lns <- keysOverlayLines st
    let has needle = any (needle `isInfixOf`) lns
    a <- assertEq "regenerate and close are always offered" (True, True)
        (has "[ Reset Identity (r) ]", has "[ Close ]")
    b <- assertEq "Export Keys offered iff the capability is allowed"
        (capabilityAllowed CapIdentityExport) (has "[ Export Keys ]")
    c <- assertEq "Import Keys offered iff the capability is allowed"
        (capabilityAllowed CapIdentityExport) (has "[ Import Keys ]")
    d <- assertEq "the action row is the last line" True
        (any ("[ Close ]" `isInfixOf`) (take 1 (reverse lns)))
    pure (a && b && c && d)

-- | The Signal bridge (R04): New Bridge Chat is refused by the dispatcher
-- and is not a Preferences item.
testBridgeRefused :: IO Bool
testBridgeRefused = do
    st <- mkTestState
    runRuntimeCommand st CmdNewBridgeChat
    dlg <- readIORef (asDialogMode st)
    status <- readIORef (asStatusMsg st)
    let item = "New Bridge Chat" `elem` menuTabItems MenuPrefs
    a <- assertEq "New Bridge Chat is a Prefs item iff offered" (not mvpStrictProfile) item
    if mvpStrictProfile
        then do
            b <- assertEq "CmdNewBridgeChat opens nothing" Nothing dlg
            c <- assertEq "the refusal names the strict profile" True
                ("not available in the strict profile" `isInfixOf` status)
            pure (a && b && c)
        else assertEq "CmdNewBridgeChat opens the bridge select" (Just DlgBridgeSelect) dlg

-- | Storage and plugin preferences: every command behind them is refused
-- before it runs, so no registry, preference or database flag changes and
-- no prompt opens.  In a development build the commands are permitted
-- (their behaviour is covered by the TUI simulation suites).
testStorageAndPluginSettingsRefused :: IO Bool
testStorageAndPluginSettingsRefused = do
    let cmds = [ CmdTogglePersistentStorage, CmdToggleAutoSave, CmdTogglePlugin "key-persistence"
               , CmdClearSelectedHistory, CmdSetDBPath "/nonexistent/x.db", CmdSetRetentionDays 3 ]
        allowed = all (maybe True capabilityAllowed . commandCapability) cmds
    if not mvpStrictProfile
        then assertEq "development build: storage and plugin commands permitted" True allowed
        else do
            st <- mkTestState
            let cfg = asConfig st
            reg0 <- readIORef (cfgPluginRegistry cfg)
            pref0 <- readIORef (cfgPersistencePreference cfg)
            db0 <- readIORef (cfgDBEnabled cfg)
            path0 <- readIORef (cfgDBPath cfg)
            writeIORef (asStatusMsg st) ""
            mapM_ (runRuntimeCommand st) cmds
            dlg <- readIORef (asDialogMode st)
            status <- readIORef (asStatusMsg st)
            reg1 <- readIORef (cfgPluginRegistry cfg)
            pref1 <- readIORef (cfgPersistencePreference cfg)
            db1 <- readIORef (cfgDBEnabled cfg)
            path1 <- readIORef (cfgDBPath cfg)
            a <- assertEq "none of the storage/plugin commands permitted" False allowed
            b <- assertEq "no prompt or dialog opened" Nothing dlg
            c <- assertEq "the last refusal says there are no storage settings, and not saved" True
                ("NOT SAVED" `isInfixOf` status && "no storage settings in this build" `isInfixOf` status)
            d <- assertEq "plugin registry unchanged" True (show reg0 == show reg1)
            e <- assertEq "storage preference, DB flag and DB path unchanged" (pref0, db0, path0)
                (pref1, db1, path1)
            -- The Settings keys behind them (9 on any tab) open nothing.
            writeIORef (asDialogMode st) (Just DlgSettings)
            handleSettingsDlg st (KeyChar '9')
            dlg2 <- readIORef (asDialogMode st)
            f <- assertEq "'9' opens no clear-history prompt" (Just DlgSettings) dlg2
            pure (a && b && c && d && e && f)

-- | The Preferences dialog offers no Storage or Plugins tab in the strict
-- profile, and its Advanced tab names the profile instead of plugins.
testSettingsTabs :: IO Bool
testSettingsTabs = do
    let expected
            | mvpStrictProfile = ["Simple", "Discovery", "Security", "Advanced"]
            | otherwise = ["Simple", "Discovery", "Storage", "Security", "Advanced", "Plugins"]
    a <- assertEq "settings tabs follow the profile" expected settingsTabLabels
    b <- assertEq "a stored index past the end is the last tab"
        (settingsTabAt (length expected - 1)) (settingsTabAt (length expected + 3))
    st <- mkTestState
    writeIORef (asDialogTab st) (length (takeWhile (/= "Advanced") expected))
    lns <- settingsOverlayLines st
    let has needle = any (needle `isInfixOf`) lns
    c <- assertEq "Advanced tab: the runtime log control stays" True (has "   a. Debug logging:")
    d <- assertEq "Advanced tab names the release profile" True
        (has ("Release profile:  " ++ releaseProfileName))
    e <- assertEq "plugin and provider lists offered iff plugin settings are" (not mvpStrictProfile)
        (has "Compiled built-ins:" && has "Packaged feature slots:" && has "Transport providers:")
    f <- if not mvpStrictProfile
        then pure True
        else do
            bodies <- mapM (\ix -> writeIORef (asDialogTab st) ix >> settingsOverlayLines st)
                [0 .. length expected - 1]
            assertEq "in the strict profile no tab body is Storage or Plugins" []
                [ ix | (ix, body) <- zip [0 :: Int ..] bodies
                , any (\l -> isPrefixOf " Storage" l || isPrefixOf " Plugins" l) body ]
    pure (a && b && c && d && e && f)

-- | Help and About claim only what the profile offers (REV-03: "Help
-- accurate"; REV-D1: claims limited to the strict profile).
testHelpAndAboutClaims :: IO Bool
testHelpAndAboutClaims = do
    let help = helpOverlayLines
        about = aboutOverlayLines
        lower = map toLower
        helpHas needle = any (needle `isInfixOf`) (map lower help)
        aboutHas needle = any (needle `isInfixOf`) (map lower about)
    a <- assertEq "Ctrl+G is in Help iff groups are offered" (not mvpStrictProfile)
        (helpHas "ctrl+g")
    b <- assertEq "Help mentions key export iff it is offered" (not mvpStrictProfile)
        (helpHas "export")
    c <- assertEq "About names the release profile" True
        (aboutHas ("release profile: " ++ releaseProfileName))
    d <- assertEq "About claims bridges and ephemeral mode iff offered" (not mvpStrictProfile)
        (aboutHas "bridge" && aboutHas "ephemeral-only")
    e <- assertEq "Help and About end with their close control" (True, True)
        (last help == "[ Close ]", last about == "[ Close ]")
    pure (a && b && c && d && e)

-- | The DNS SRV discovery source (excluded like by the configuration
-- gate): no row on the Discovery tab and a refused command.
testDNSDiscoveryRefused :: IO Bool
testDNSDiscoveryRefused = do
    st <- mkTestState
    writeIORef (asDialogTab st) 1
    lns <- settingsOverlayLines st
    let hasRow = any ("DNS SRV" `isInfixOf`) lns
    a <- assertEq "DNS SRV row iff offered" (not mvpStrictProfile) hasRow
    b <- assertEq "the command needs the capability" (not mvpStrictProfile)
        (maybe True capabilityAllowed (commandCapability (CmdToggleDiscoverySource 1)))
    c <- assertEq "the other discovery sources stay offered" True
        (all (maybe True capabilityAllowed . commandCapability)
            [ CmdToggleDiscoverySource 0, CmdToggleDiscoverySource 2, CmdToggleDiscoverySource 3 ])
    if not mvpStrictProfile
        then pure (a && b && c)
        else do
            let cfg = asConfig st
            before <- readIORef (cfgDiscoverySources cfg)
            runRuntimeCommand st (CmdToggleDiscoverySource 1)
            after <- readIORef (cfgDiscoverySources cfg)
            status <- readIORef (asStatusMsg st)
            d <- assertEq "DNS SRV toggle changes nothing" before after
            e <- assertEq "the refusal names DNS SRV" True ("DNS SRV" `isInfixOf` status)
            pure (a && b && c && d && e)

-- | The CLI route: @--ephemeral@ and @--enable-plugin@ are refused when
-- parsed in the strict profile, the usage text lists only offered option
-- keys, and ordinary flags parse in both.
testCliFlags :: IO Bool
testCliFlags = do
    let isRight' = either (const False) (const True)
        ok = parseUiArgs ["--no-config", "--port", "9000"]
        ephemeral = parseUiArgs ["--ephemeral"]
        plugin = parseUiArgs ["--enable-plugin", "x"]
    a <- assertEq "ordinary flags and switches parse" True (isRight' ok)
    b <- assertEq "refused flags iff strict profile" (replicate 2 mvpStrictProfile)
        (map (not . isRight') [ephemeral, plugin])
    c <- if mvpStrictProfile
        then assertEq "the refusals name the flag and the reason" (True, True)
            ( either ("--ephemeral: " `isPrefixOf`) (const False) ephemeral
            , either ("--enable-plugin x: " `isPrefixOf`) (const False) plugin )
        else do
            let (flags, _) = either (error "ephemeral parses") id ephemeral
                (pluginFlags, _) = either (error "plugin parses") id plugin
            assertEq "development build: the flags parse" (True, ["x"])
                (uiEphemeral flags, uiEnablePlugins pluginFlags)
    d <- assertEq "usage lists rendezvous keys iff offered" (not mvpStrictProfile)
        ("rendezvous" `isInfixOf` uiUsage)
    e <- assertEq "usage lists --ephemeral iff offered" (not mvpStrictProfile)
        ("[--ephemeral]" `isInfixOf` uiUsage)
    f <- assertEq "usage keeps its head and the launch options" True
        ("usage: umbravox [--data DIR]" `isInfixOf` uiUsage
            && "  port: listening port" `isInfixOf` uiUsage
            && "requests: none or card" `isInfixOf` uiUsage)
    pure (a && b && c && d && e && f)

-- | The configuration route: a refused option key (the rendezvous
-- service) is refused from the file and as a switch when it is parsed,
-- and is not listed among the offered keys; the runtime log key is
-- offered in every profile.
testOptionKeys :: IO Bool
testOptionKeys = do
    let isRight' = either (const False) (const True)
        toUnit :: Either String a -> Either String ()
        toUnit = either Left (Right . const ())
        switch = maybe (Left "unknown option") id . parseSwitch
        fromFile = parseConfigText "rendezvous = rendezvous.invalid:7443\n"
        fromFileNs = parseConfigText "rendezvous_namespace = team\n"
        asSwitch = switch ["--rendezvous", "rendezvous.invalid:7443"]
        asSwitchNs = switch ["--rendezvous-namespace", "team"]
        debugLog = parseConfigText "debug_log = on\n"
        results = [toUnit fromFile, toUnit fromFileNs, toUnit asSwitch, toUnit asSwitchNs]
    a <- assertEq "rendezvous keys refused iff strict profile" (replicate 4 mvpStrictProfile)
        (map (not . isRight') results)
    b <- if mvpStrictProfile
        then assertEq "the refusals name release R3.1" (replicate 4 True)
            [ either ("R3.1" `isInfixOf`) (const False) r | r <- results ]
        else assertEq "development build: the switches consume their value" (True, True)
            ( either (const False) (\(_, rest) -> null rest) asSwitch
            , either (const False) (\(_, rest) -> null rest) asSwitchNs )
    let names = map okName availableOptionKeys
    c <- assertEq "offered keys: no rendezvous key in the strict profile" mvpStrictProfile
        (all (`notElem` names) ["rendezvous", "rendezvous_namespace"])
    d <- assertEq "the launch and privacy keys are offered in every profile" True
        (all (`elem` names) ["port", "relays", "relay_only", "requests", "debug_log"])
    e <- assertEq "the runtime log key parses in every profile" True (isRight' debugLog)
    pure (a && b && c && d && e)

-- | R13: @umbravox-headless --help@ is recognised before anything is read
-- (usage on stdout, exit 0 in the executable); the parser itself keeps
-- refusing what it does not know.
testHeadlessHelp :: IO Bool
testHeadlessHelp = do
    a <- assertEq "--help, -h and a help among options are recognised"
        [True, True, True]
        (map headlessHelpRequested [["--help"], ["-h"], ["--port", "9000", "--help"]])
    b <- assertEq "no option, or an option that merely starts like it, is not" [False, False, False]
        (map headlessHelpRequested [[], ["--help-me"], ["--he"]])
    c <- assertEq "the usage text names the executable and the scenarios" True
        ("usage: umbravox-headless" `isPrefixOf` headlessUsage
            && "--scenario listen|exchange" `isInfixOf` headlessUsage)
    d <- assertEq "an unknown option is still refused by the parser" True
        (either (const True) (const False) (parseHeadlessArgs ["--verbose"]))
    pure (a && b && c && d)

-- | R07 wording: "profile" is the release profile and "build" the compile
-- flavour; the version line keeps the form the package smoke test reads.
testProfileWording :: IO Bool
testProfileWording = do
    a <- assertEq "release profile name" (if mvpStrictProfile then "strict" else "development")
        releaseProfileName
    b <- assertEq "build flavour name" True (buildProfileName `elem` ["standard", "chaste-only"])
    c <- assertEq "version line: version, profile, build" versionLine
        ("umbravox " ++ version ++ " profile=" ++ releaseProfileName ++ " build=" ++ buildProfileName)
    d <- assertEq "version line in one line, no spaces in the values" True
        (all (not . elem ' ') [version, releaseProfileName, buildProfileName] && '\n' `notElem` versionLine)
    pure (a && b && c && d)

