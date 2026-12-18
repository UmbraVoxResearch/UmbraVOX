-- SPDX-License-Identifier: Apache-2.0
-- | Comprehensive edge-case tests for TUI settings dialog callbacks.
-- Covers all 10 settings options and DlgPrompt callback paths.
module Test.TUI.Sim.SettingsEdge (runTests) where

import Control.Concurrent (killThread)
import Data.IORef (readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import qualified Data.Set as Set
import Test.Util (assertEq)
import Test.TUI.Sim.Util
import UmbraVox.Identity.Pin (InvEndpoint(..))
import UmbraVox.Network.Discovery (DiscoveryManager(..), DiscoverySource(..))
import UmbraVox.TUI.Types
import UmbraVox.TUI.Input (handleSettingsDlg, handleDialog)

runTests :: IO Bool
runTests = do
    putStrLn "Test.TUI.Sim.SettingsEdge"
    putStrLn (replicate 40 '-')
    results <- sequence
        -- Port change
        [ testPortChangeValid
        , testPortChangeInvalidLetters
        , testPortChangeEmpty
        , testPortChangeSetsRestartStatus
        -- Name change
        , testNameChangeValid
        , testNameChangeEmpty
        , testNameChangeLong
        -- Boolean toggles
        , testDBToggleThreeTimes
        , testDBToggleSetsRestartStatus
        , testMDNSToggleThreeTimes
        , testMDNSToggleSetsRestartStatus
        , testPEXToggle
        , testAutoSaveToggle
        , testDebugLoggingToggle
        -- DB path
        , testDBPathSetsRestartStatus
        , testDebugLogPathUpdate
        -- Clear history
        , testClearHistoryYES
        , testClearHistoryNo
        , testClearHistoryEmpty
        -- Unknown key
        , testUnknownKeyKeepsOpen
        -- DHT source toggle (MVP-NET-DHT)
        , testDHTToggleStartsAndStopsNode
        ]
    pure (and results)

------------------------------------------------------------------------
-- Helper: open settings, press a key to open a DlgPrompt, then type
-- a string and press Enter.  Returns the final state.
------------------------------------------------------------------------

-- | Feed a sequence of characters into a DlgPrompt, then press Enter.
feedPrompt :: AppState -> String -> IO ()
feedPrompt st chars = do
    mapM_ (\c -> handleDialog st (KeyChar c)) chars
    handleDialog st KeyEnter

------------------------------------------------------------------------
-- Port change (option '1')
------------------------------------------------------------------------

testPortChangeValid :: IO Bool
testPortChangeValid = do
    st <- mkTestState
    writeIORef (asDialogMode st) (Just DlgSettings)
    -- Press '1' to open the port prompt
    handleSettingsDlg st (KeyChar '1')
    -- Type "8080" and press Enter
    feedPrompt st "8080"
    port <- readIORef (cfgListenPort (asConfig st))
    assertEq "port change valid -> 8080" 8080 port

testPortChangeInvalidLetters :: IO Bool
testPortChangeInvalidLetters = do
    st <- mkTestState
    portBefore <- readIORef (cfgListenPort (asConfig st))
    writeIORef (asDialogMode st) (Just DlgSettings)
    handleSettingsDlg st (KeyChar '1')
    feedPrompt st "abc"
    portAfter <- readIORef (cfgListenPort (asConfig st))
    assertEq "port change invalid letters -> unchanged" portBefore portAfter

testPortChangeEmpty :: IO Bool
testPortChangeEmpty = do
    st <- mkTestState
    portBefore <- readIORef (cfgListenPort (asConfig st))
    writeIORef (asDialogMode st) (Just DlgSettings)
    handleSettingsDlg st (KeyChar '1')
    feedPrompt st ""
    portAfter <- readIORef (cfgListenPort (asConfig st))
    assertEq "port change empty -> unchanged" portBefore portAfter

testPortChangeSetsRestartStatus :: IO Bool
testPortChangeSetsRestartStatus = do
    st <- mkTestState
    writeIORef (asDialogMode st) (Just DlgSettings)
    handleSettingsDlg st (KeyChar '1')
    feedPrompt st "8081"
    status <- readIORef (asStatusMsg st)
    -- Privacy review F3/F4: no listener without an inbound path.
    a <- assertEq "port change without an inbound path opens no listener"
        "Listen port set to 8081 (no listener open: no advertised endpoint and LAN off)" status
    st2 <- mkTestState
    writeIORef (cfgAdvertisedEndpoints (asConfig st2)) [InvEndpoint "127.0.0.1" 8082]
    writeIORef (asDialogMode st2) (Just DlgSettings)
    handleSettingsDlg st2 (KeyChar '1')
    feedPrompt st2 "8082"
    status2 <- readIORef (asStatusMsg st2)
    open <- maybe False (const True) <$> readIORef (cfgListenerThread (asConfig st2))
    readIORef (cfgListenerThread (asConfig st2)) >>= mapM_ killThread
    b <- assertEq "port change with an advertised endpoint is applied"
        ("Listen port set to 8082 and applied via tcp", True) (status2, open)
    pure (a && b)

------------------------------------------------------------------------
-- Name change (option '2')
------------------------------------------------------------------------

testNameChangeValid :: IO Bool
testNameChangeValid = do
    st <- mkTestState
    writeIORef (asDialogMode st) (Just DlgSettings)
    handleSettingsDlg st (KeyChar '2')
    feedPrompt st "Alice"
    name <- readIORef (cfgDisplayName (asConfig st))
    assertEq "name change valid -> Alice" "Alice" name

testNameChangeEmpty :: IO Bool
testNameChangeEmpty = do
    st <- mkTestState
    nameBefore <- readIORef (cfgDisplayName (asConfig st))
    writeIORef (asDialogMode st) (Just DlgSettings)
    handleSettingsDlg st (KeyChar '2')
    feedPrompt st ""
    nameAfter <- readIORef (cfgDisplayName (asConfig st))
    assertEq "name change empty -> unchanged" nameBefore nameAfter

testNameChangeLong :: IO Bool
testNameChangeLong = do
    st <- mkTestState
    writeIORef (asDialogMode st) (Just DlgSettings)
    handleSettingsDlg st (KeyChar '2')
    -- Type a 500-char string (will be capped by maxDialogBufLen=4096, so
    -- all 500 chars fit).  We just need to verify no crash and value is set.
    let longName = replicate 500 'X'
    feedPrompt st longName
    name <- readIORef (cfgDisplayName (asConfig st))
    assertEq "name change long (500 chars) -> set" longName name

------------------------------------------------------------------------
-- Boolean toggles
------------------------------------------------------------------------

testDBToggleThreeTimes :: IO Bool
testDBToggleThreeTimes = do
    st <- mkTestState
    let ref = cfgDBEnabled (asConfig st)
        prefRef = cfgPersistencePreference (asConfig st)
    v0 <- readIORef ref
    p0 <- readIORef prefRef
    -- Switch to Storage tab (index 2) where item 5 = Persistent DB
    writeIORef (asDialogTab st) 2
    writeIORef (asDialogMode st) (Just DlgSettings)
    handleSettingsDlg st (KeyChar '5')
    v1 <- readIORef ref
    p1 <- readIORef prefRef
    -- After first toggle the dialog closes, re-open it
    writeIORef (asDialogMode st) (Just DlgSettings)
    handleSettingsDlg st (KeyChar '5')
    v2 <- readIORef ref
    p2 <- readIORef prefRef
    writeIORef (asDialogMode st) (Just DlgSettings)
    handleSettingsDlg st (KeyChar '5')
    v3 <- readIORef ref
    p3 <- readIORef prefRef
    let enabledPath = (v1 == not v0) && (v2 == v0) && (v3 == not v0)
        unavailablePath = (not v1) && (not v2) && (not v3)
    r1 <- assertEq "DB toggle runtime path accepted" True (enabledPath || unavailablePath)
    r2 <- assertEq "DB toggle keeps bool state coherent" True (v2 == v0 || not v2)
    r3 <- assertEq "DB toggle final state coherent" True (v3 == not v0 || not v3)
    r4 <- assertEq "DB toggle initial preference unset" Nothing p0
    r5 <- assertEq "DB toggle first enable records preference" (Just True) p1
    r6 <- assertEq "DB toggle disable records preference" (Just False) p2
    r7 <- assertEq "DB toggle second enable records preference" (Just True) p3
    pure (and [r1, r2, r3, r4, r5, r6, r7])

testDBToggleSetsRestartStatus :: IO Bool
testDBToggleSetsRestartStatus = do
    st <- mkTestState
    -- Switch to Storage tab (index 2) where item 5 = Persistent DB
    writeIORef (asDialogTab st) 2
    writeIORef (asDialogMode st) (Just DlgSettings)
    handleSettingsDlg st (KeyChar '5')
    status <- readIORef (asStatusMsg st)
    assertEq "DB toggle status applied-or-unavailable"
        True
        (status == "Persistent storage enabled and applied (0 restored)"
            || status == "Persistent storage unavailable; still ephemeral")

testMDNSToggleThreeTimes :: IO Bool
testMDNSToggleThreeTimes = do
    st <- mkTestState
    writeIORef (cfgListenPort (asConfig st)) 19467
    let ref = cfgMDNSEnabled (asConfig st)
    v0 <- readIORef ref
    writeIORef (asDialogMode st) (Just DlgSettings)
    handleSettingsDlg st (KeyChar '3')
    v1 <- readIORef ref
    writeIORef (asDialogMode st) (Just DlgSettings)
    handleSettingsDlg st (KeyChar '3')
    v2 <- readIORef ref
    writeIORef (asDialogMode st) (Just DlgSettings)
    handleSettingsDlg st (KeyChar '3')
    v3 <- readIORef ref
    r1 <- assertEq "mDNS toggle 1: flipped"  (not v0) v1
    r2 <- assertEq "mDNS toggle 2: back"     v0       v2
    r3 <- assertEq "mDNS toggle 3: flipped"  (not v0) v3
    readIORef (cfgListenerThread (asConfig st)) >>= mapM_ killThread
    pure (r1 && r2 && r3)

testMDNSToggleSetsRestartStatus :: IO Bool
testMDNSToggleSetsRestartStatus = do
    st <- mkTestState
    -- LAN on is an inbound path: the listener opens (privacy review F3),
    -- here on a free test port.
    writeIORef (cfgListenPort (asConfig st)) 19466
    writeIORef (asDialogMode st) (Just DlgSettings)
    handleSettingsDlg st (KeyChar '3')
    status <- readIORef (asStatusMsg st)
    open <- isJust <$> readIORef (cfgListenerThread (asConfig st))
    -- LAN off again closes it.
    writeIORef (asDialogMode st) (Just DlgSettings)
    handleSettingsDlg st (KeyChar '3')
    closed <- isNothing <$> readIORef (cfgListenerThread (asConfig st))
    readIORef (cfgListenerThread (asConfig st)) >>= mapM_ killThread
    -- The test state has no identity store, so the switch lasts this run.
    assertEq "mDNS toggle status applied immediately; LAN opens and closes the listener"
        ("mDNS enabled and applied (for this run only: no identity store)", True, True)
        (status, open, closed)

testPEXToggle :: IO Bool
testPEXToggle = do
    st <- mkTestState
    let ref = cfgPEXEnabled (asConfig st)
    before <- readIORef ref
    writeIORef (asDialogMode st) (Just DlgSettings)
    handleSettingsDlg st (KeyChar '4')
    after <- readIORef ref
    assertEq "PEX toggle flipped" (not before) after

testAutoSaveToggle :: IO Bool
testAutoSaveToggle = do
    st <- mkTestState
    let ref = cfgAutoSaveMessages (asConfig st)
    before <- readIORef ref
    writeIORef (asDialogMode st) (Just DlgSettings)
    handleSettingsDlg st (KeyChar '8')
    after <- readIORef ref
    assertEq "auto-save toggle flipped" (not before) after

testDebugLoggingToggle :: IO Bool
testDebugLoggingToggle = do
    st <- mkTestState
    let ref = cfgDebugLogging (asConfig st)
    before <- readIORef ref
    writeIORef (asDialogMode st) (Just DlgSettings)
    handleSettingsDlg st (KeyChar 'a')
    after <- readIORef ref
    status <- readIORef (asStatusMsg st)
    ok1 <- assertEq "debug logging toggle flipped" (not before) after
    ok2 <- assertEq "debug logging status updated" "Runtime debug logging enabled" status
    pure (ok1 && ok2)

testDBPathSetsRestartStatus :: IO Bool
testDBPathSetsRestartStatus = do
    st <- mkTestState
    writeIORef (asDialogMode st) (Just DlgSettings)
    handleSettingsDlg st (KeyChar '6')
    feedPrompt st "/tmp/umbravox.db"
    status <- readIORef (asStatusMsg st)
    assertEq "DB path status applies immediately"
        "Database path updated"
        status

testDebugLogPathUpdate :: IO Bool
testDebugLogPathUpdate = do
    st <- mkTestState
    writeIORef (asDialogMode st) (Just DlgSettings)
    handleSettingsDlg st (KeyChar 'b')
    feedPrompt st "build/custom-runtime.log"
    path <- readIORef (cfgDebugLogPath (asConfig st))
    status <- readIORef (asStatusMsg st)
    ok1 <- assertEq "debug log path updated" "build/custom-runtime.log" path
    ok2 <- assertEq "debug log path status" "Runtime log path updated" status
    pure (ok1 && ok2)

------------------------------------------------------------------------
-- Clear history (option '9')
------------------------------------------------------------------------

testClearHistoryYES :: IO Bool
testClearHistoryYES = do
    st <- mkTestState
    -- Add a session with history so we can verify it gets cleared
    _ <- addTestSessionWithHistory (asConfig st) "peer1" ["msg1", "msg2"]
    writeIORef (asSelected st) 0
    writeIORef (asDialogMode st) (Just DlgSettings)
    handleSettingsDlg st (KeyChar '9')
    -- Now we should be in a DlgPrompt; type "YES" and Enter
    feedPrompt st "YES"
    -- Check the session history is cleared
    sessions <- readIORef (cfgSessions (asConfig st))
    let si = case Map.toAscList sessions of
            (entry : _) -> snd entry
            [] -> error "test: expected a session in the map, found none"
    hist <- readIORef (siHistory si)
    assertEq "clear history YES -> empty" [] hist

testClearHistoryNo :: IO Bool
testClearHistoryNo = do
    st <- mkTestState
    _ <- addTestSessionWithHistory (asConfig st) "peer1" ["msg1", "msg2"]
    writeIORef (asSelected st) 0
    writeIORef (asDialogMode st) (Just DlgSettings)
    handleSettingsDlg st (KeyChar '9')
    feedPrompt st "no"
    sessions <- readIORef (cfgSessions (asConfig st))
    let si = case Map.toAscList sessions of
            (entry : _) -> snd entry
            [] -> error "test: expected a session in the map, found none"
    hist <- readIORef (siHistory si)
    assertEq "clear history 'no' -> unchanged" ["msg1", "msg2"] hist

testClearHistoryEmpty :: IO Bool
testClearHistoryEmpty = do
    st <- mkTestState
    _ <- addTestSessionWithHistory (asConfig st) "peer1" ["msg1", "msg2"]
    writeIORef (asSelected st) 0
    writeIORef (asDialogMode st) (Just DlgSettings)
    handleSettingsDlg st (KeyChar '9')
    feedPrompt st ""
    sessions <- readIORef (cfgSessions (asConfig st))
    let si = case Map.toAscList sessions of
            (entry : _) -> snd entry
            [] -> error "test: expected a session in the map, found none"
    hist <- readIORef (siHistory si)
    assertEq "clear history empty -> unchanged" ["msg1", "msg2"] hist

------------------------------------------------------------------------
-- Unknown key
------------------------------------------------------------------------

testUnknownKeyKeepsOpen :: IO Bool
testUnknownKeyKeepsOpen = do
    st <- mkTestState
    writeIORef (asDialogMode st) (Just DlgSettings)
    handleSettingsDlg st (KeyChar 'z')
    dlg <- readIORef (asDialogMode st)
    assertEq "unknown key 'z' keeps settings open" True (isDlgSettings dlg)

------------------------------------------------------------------------
-- DHT source toggle (Discovery tab, option '6') — MVP-NET-DHT
------------------------------------------------------------------------

-- | Toggling DiscDHT on the Discovery tab starts the Noise IK DHT node
-- (enabled flag, DiscDHT source, service registered in the
-- DiscoveryManager); toggling it again stops it.
testDHTToggleStartsAndStopsNode :: IO Bool
testDHTToggleStartsAndStopsNode = do
    st <- mkTestState
    writeIORef (cfgDHTPort (asConfig st)) 19207
    writeIORef (asDialogTab st) 1
    writeIORef (asDialogMode st) (Just DlgSettings)
    handleSettingsDlg st (KeyChar '6')
    on1 <- readIORef (cfgDHTEnabled (asConfig st))
    src1 <- readIORef (cfgDiscoverySources (asConfig st))
    svc1 <- readIORef (dmDHTService (cfgDiscoveryManager (asConfig st)))
    writeIORef (asDialogMode st) (Just DlgSettings)
    handleSettingsDlg st (KeyChar '6')
    on2 <- readIORef (cfgDHTEnabled (asConfig st))
    src2 <- readIORef (cfgDiscoverySources (asConfig st))
    svc2 <- readIORef (dmDHTService (cfgDiscoveryManager (asConfig st)))
    r1 <- assertEq "DHT toggle on: enabled flag" True on1
    r2 <- assertEq "DHT toggle on: source set" True (Set.member DiscDHT src1)
    r3 <- assertEq "DHT toggle on: service registered" True (isJust svc1)
    r4 <- assertEq "DHT toggle off: enabled flag" False on2
    r5 <- assertEq "DHT toggle off: source cleared" False (Set.member DiscDHT src2)
    r6 <- assertEq "DHT toggle off: service stopped" True (isNothing svc2)
    pure (r1 && r2 && r3 && r4 && r5 && r6)
