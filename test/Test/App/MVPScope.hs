-- SPDX-License-Identifier: Apache-2.0
-- | Owner scope reduction S1/S2 (2026-12-15): live groups and the
-- private/project rendezvous service follow the first MVP (release R3.1)
-- and are unreachable in the strict MVP profile (TODO M45.0, AT-10).
--
-- Every assertion is profile-aware.  In a development build the deferred
-- capabilities stay reachable; in a build with the cabal flag
-- @mvp-profile@ (@./uv test secure-mvp-strict@) each path must refuse:
-- the feature gate, the group menu items and commands, the Ctrl+G and
-- New Conversation entries, and the runtime configuration gate for a
-- configured rendezvous target or group state.
module Test.App.MVPScope (runTests) where

import Data.IORef (readIORef, writeIORef)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import qualified Data.Map.Strict as Map

import Test.Util (assertEq)
import Test.TUI.Sim.Util (isDlgPromptWithSubstring, mkTestState)
import qualified UmbraVox.Crypto.Generated.FFI.Ed25519Extended as Ed25519FFI
import UmbraVox.App.MVPGate (mvpConfigViolations)
import UmbraVox.BuildProfile
    ( MVPFeature(..), mvpAllowlistedFeatures, mvpDeferredFeatures
    , mvpExcludedFeatures, mvpFeatureGate, mvpFeatureName, mvpStrictProfile )
import UmbraVox.Identity.Pin (identityFingerprint)
import UmbraVox.Network.Rendezvous.Client (RendezvousTarget(..))
import UmbraVox.Protocol.Group
    ( Member(..), Role(..), groupStateGroupId, initialGroupState, newGroupId )
import UmbraVox.TUI.Dialog (newConnOverlayLines)
import UmbraVox.TUI.Input (handleNewConnDlg, handleNormal)
import UmbraVox.TUI.RuntimeCommand (RuntimeCommand(..), runRuntimeCommand)
import UmbraVox.App.Switches (parseRequestPolicyName)
import UmbraVox.TUI.Types
import UmbraVox.Tools.ReleaseBridge (bridgeCommandNames, runBridgeCommand)
import UmbraVox.Runtime.Headless (HeadlessConfig(..), parseHeadlessArgs)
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
