-- SPDX-License-Identifier: Apache-2.0
-- | The Privacy and Connectivity dialog and Network Diagnostics (A8
-- package 2): what is switched on apart from what is happening, one action
-- list for keys and clicks, and nothing of other people in Diagnostics.
module Test.TUI.Privacy (runTests) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket)
import Data.IORef (writeIORef)
import Data.List (isInfixOf)
import Data.Maybe (isNothing)

import Test.Lan (lanOnHere)
import Test.TUI.Contacts hiding (runTests)
import Test.Util (assertEq)
import UmbraVox.App.Connectivity
import UmbraVox.Network.DHT.Service
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), genNodeIdentity)
import UmbraVox.Network.Discovery (startDHT, stopDHT)
import qualified UmbraVox.Network.Transport as TCP
import UmbraVox.TUI.Dialog (privacyOverlayLines)
import UmbraVox.TUI.Privacy (privacyCommand)
import UmbraVox.TUI.RuntimeCommand (runRuntimeCommand)
import UmbraVox.TUI.RuntimeSettings (restartMDNS, stopMDNSManager)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = do
    putStrLn "[privacy-dialog] Privacy and Connectivity, Network Diagnostics"
    and <$> sequence [ testStates, testJoinedNeedsAnAnswer, testDialog, testDiagnostics, testActions ]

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
    lanOnHere cfg
    restartMDNS (pSt me)
    running <- localState cfg
    stopMDNSManager (pSt me)
    e <- assertEq "running with no one heard is Joining" (NetJoining "announcing; no one heard yet") running
    pure (a && b && c && d && e)

-- | A starting node is in the table before it answers; that is not joined,
-- also while the dial is under way.
testJoinedNeedsAnAnswer :: IO Bool
testJoinedNeedsAnAnswer = do
    me <- mkPeer "privacy-joined"
    let cfg = asConfig (pSt me)
        dm = cfgDiscoveryManager cfg
        joining = NetJoining "no other node reached yet"
    writeIORef (cfgWantDHT cfg) True
    writeIORef (cfgDHTEnabled cfg) True
    ident <- genNodeIdentity
    let service boot = (defaultDHTServiceConfig 20217) { dscBootstrapNodes = boot }
        entry port = "127.0.0.1:" ++ show (port :: Int) ++ "#" ++ encodeHex (niPublic ident)
    -- Listens and never answers: the dial stays open.
    a <- bracket (TCP.listenOn 20218) TCP.closeListener $ \_ -> do
        started <- startDHT dm (service [entry 20218])
        during <- internetState cfg
        threadDelay 500000
        later <- internetState cfg
        stopDHT dm
        assertEq "never answered is Joining" (Right (), joining, joining) (started, during, later)
    seed <- startDHTServiceWith (Just ident) (defaultDHTServiceConfig 20219) Nothing
    b <- case seed of
        Left e -> putStrLn ("  FAIL: starting node: " ++ e) >> pure False
        Right up -> do
            _ <- startDHT dm (service [entry 20219])
            let joinedState (tries :: Int) = do
                    now <- internetState cfg
                    if now /= joining || tries <= 0 then pure now
                        else threadDelay 100000 >> joinedState (tries - 1)
            state <- joinedState 80
            stopDHT dm
            stopDHTService up
            assertEq "after an answer: Joined" (NetJoined "1 node(s) known") state
    pure (a && b)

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
