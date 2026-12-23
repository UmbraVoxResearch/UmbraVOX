-- SPDX-License-Identifier: Apache-2.0
-- | The Privacy and Connectivity dialog and Network Diagnostics (A8
-- package 2): what is switched on apart from what is happening, one action
-- list for keys and clicks, and nothing of other people in Diagnostics.
module Test.TUI.Privacy (runTests) where

import Data.IORef (writeIORef)
import Data.List (isInfixOf)
import Data.Maybe (isNothing)

import Test.TUI.Contacts hiding (runTests)
import Test.Util (assertEq)
import UmbraVox.App.Connectivity
import UmbraVox.TUI.Dialog (privacyOverlayLines)
import UmbraVox.TUI.Privacy (privacyCommand)
import UmbraVox.TUI.RuntimeCommand (runRuntimeCommand)
import UmbraVox.TUI.RuntimeSettings (restartMDNS, stopMDNSManager)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = do
    putStrLn "[privacy-dialog] Privacy and Connectivity, Network Diagnostics"
    and <$> sequence [ testStates, testDialog, testDiagnostics, testActions ]

testStates :: IO Bool
testStates = do
    me <- mkPeer "privacy-states"
    let cfg = asConfig (pSt me)
    off <- (,) <$> internetState cfg <*> localState cfg
    a <- assertEq "nothing switched on: Off" (NetOff, NetOff) off
    writeIORef (cfgWantLAN cfg) True
    writeIORef (cfgWantDHT cfg) True
    notRunning <- (,) <$> internetState cfg <*> localState cfg
    b <- assertEq "switched on but not running is not joined"
        (NetUnavailable "could not start", NetUnavailable "could not start") notRunning
    writeIORef (cfgOffline cfg) True
    offline <- localState cfg
    c <- assertEq "offline is the reason" (NetUnavailable "offline") offline
    writeIORef (cfgOffline cfg) False
    writeIORef (cfgRelayOnly cfg) True
    relay <- internetState cfg
    d <- assertEq "relay-only is the reason" (NetUnavailable "relay-only is on") relay
    writeIORef (cfgRelayOnly cfg) False
    writeIORef (cfgMDNSEnabled cfg) True
    restartMDNS (pSt me)
    running <- localState cfg
    stopMDNSManager (pSt me)
    e <- assertEq "running with no one heard is Joining" (NetJoining "announcing; no one heard yet") running
    pure (a && b && c && d && e)

testDialog :: IO Bool
testDialog = do
    me <- mkPeer "privacy-dialog"
    let st = pSt me
    writeIORef (cfgWantDHT (asConfig st)) True
    text <- unlines <$> privacyOverlayLines st
    a <- assertEq "the switch and what happens are both shown" (True, True, True)
        ( "[d] Internet discovery: ON   Unavailable: could not start" `isInfixOf` text
        , "[l] Find Nearby: OFF  Off" `isInfixOf` text
        , "Selected conversation: none" `isInfixOf` text )
    b <- assertEq "plain wording, no old mode names" []
        [ w | w <- ["Penumbra", "Twilight", "Daylight", "Glare", "mDNS"], w `isInfixOf` text ]
    pure (a && b)

testDiagnostics :: IO Bool
testDiagnostics = do
    me <- mkPeer "privacy-diag"
    let st = pSt me
    runRuntimeCommand st CmdOpenDiagnostics
    body <- bodyOf st
    fit <- screenFits "Network Diagnostics" st
    a <- assertEq "states and counts" (True, True)
        ("Internet discovery: Off" `isInfixOf` body, "Selected conversation: none" `isInfixOf` body)
    pure (a && fit)

-- | Every row the dialog shows with a key is an action of the one list.
testActions :: IO Bool
testActions = do
    me <- mkPeer "privacy-actions"
    rows <- privacyOverlayLines (pSt me)
    let keys = [ k | (' ' : '[' : k : ']' : _) <- rows ]
    a <- assertEq "every row's key does something" [] (filter (isNothing . privacyCommand) keys)
    b <- assertEq "the rows" "12ndalprkogbx" keys
    pure (a && b)
