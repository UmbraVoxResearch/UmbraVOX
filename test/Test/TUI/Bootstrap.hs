-- SPDX-License-Identifier: Apache-2.0
-- | Bootstrap Peers and Relays (A6 part 5), driven by commands, keys and
-- clicks, at 80x24.
module Test.TUI.Bootstrap (runTests) where

import UmbraVox.Network.LiveRelay.Protocol (RelayEntry(..))
import qualified Data.Map.Strict as Map
import qualified Data.ByteString.Char8 as C8
import Data.IORef (readIORef, writeIORef)
import Data.List (isInfixOf, sort)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word64)
import System.FilePath ((</>))

import Test.Network.BootstrapEffect (importAt, importInto, nodeAt, signed)
import Test.TUI.Contacts
    ( Peer(..), bodyOf, click, labelsOf, mkPeer, press, screenFits, status, storeOf, titleOf )
import Test.Util (assertEq, getProjectTmpDir, withLoopback)
import UmbraVox.App.Options (Options(..), currentOptions, setOptions)
import UmbraVox.Identity.Bootstrap
import UmbraVox.Identity.BootstrapStore
import UmbraVox.Identity.Store (identityStoreBootstrap, identityStoreSettings)
import UmbraVox.TUI.BootstrapScreen (offerBootstrapNode)
import UmbraVox.TUI.Dialog (promptOverlayLines)
import UmbraVox.TUI.Input (handleDialog)
import UmbraVox.TUI.RuntimeCommand (runRuntimeCommand)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = withLoopback $ do
    putStrLn "[tui-bootstrap] Bootstrap Peers and Relays"
    and <$> sequence
        [ testEmpty, testPreview, testRefusals, testStaleRow, testExpiry, testByHand, testRemoveRelay, testLock
        , testOfflineImport, testOffer, testPrivacyRow ]

clock :: IO Word64
clock = floor <$> getPOSIXTime

open :: String -> IO AppState
open name = do
    Peer st <- mkPeer name
    runRuntimeCommand st CmdOpenBootstrap
    pure st

stateOf :: AppState -> IO BootstrapState
stateOf st = storeOf (Peer st) >>= identityStoreBootstrap

-- | Type @text@ into the prompt the button @label@ opens.
answer :: AppState -> String -> String -> IO ()
answer st label text = do
    _ <- press st label
    writeIORef (asDialogBuf st) text
    handleDialog st KeyEnter

linkOf :: Word64 -> Word64 -> [Entry] -> IO String
linkOf number life peers = do
    now <- clock
    (bytes, _) <- signed 7 number (now - 10) (now + life) peers []
    maybe (ioError (userError "no link")) pure (manifestLink bytes)

says :: String -> AppState -> IO Bool
says text st = (text `isInfixOf`) <$> bodyOf st

testEmpty :: IO Bool
testEmpty = do
    st <- open "screen-empty"
    t <- titleOf st
    how <- says "add one node or relay by hand" st
    fit <- screenFits "the empty screen" st
    clicked <- click st "Lists"
    inLists <- says "No list imported" st
    a <- assertEq "F2 item" True ("Bootstrap Peers and Relays" `elem` menuTabItems MenuPrefs)
    b <- assertEq "title, and how to add one" ("Bootstrap Peers and Relays", True) (t, how)
    c <- assertEq "the mouse opens Lists" (True, True) (clicked, inLists)
    pure (fit && a && b && c)

testPreview :: IO Bool
testPreview = do
    st <- open "screen-preview"
    let hostile = (nodeAt "192.0.2.1" 1) { enOperator = "[ Trust and Import ]" }
    link <- linkOf 1 86400 [hostile, nodeAt "192.168.1.5" 2]
    answer st "Import Link" link
    title <- titleOf st
    fit <- screenFits "the preview" st
    nothing <- stateOf st
    plain <- says "[ Trust" st
    local <- says "LOCAL NETWORK" st
    named <- says "name service" st
    let prompted = "name service" `isInfixOf` unlines (promptOverlayLines "Add relay: host:port#key" "")
    e <- assertEq "a name lookup is said in the preview and at Add Relay" (True, True) (named, prompted)
    unticked <- says "[ ] 2 Peer" st
    _ <- press st "Trust and Import"
    stored <- stateOf st
    dht <- readIORef (cfgDHTEnabled (asConfig st))
    a <- assertEq "preview, nothing stored yet" ("Import List", 0) (title, length (bsLists nothing))
    b <- assertEq "operator text draws no button and is in no title" (False, False)
            (plain, "Trust" `isInfixOf` title)
    c <- assertEq "the private address is marked and unticked" (True, True) (local, unticked)
    d <- assertEq "stored with the public peer ticked; discovery stays off" ([1], False)
            (map slPeerTicks (bsLists stored), dht)
    pure (fit && a && b && c && d && e)

testRefusals :: IO Bool
testRefusals = do
    st <- open "screen-refuse"
    now <- clock
    l <- signed 7 5 (now - 10) (now + 86400) [nodeAt "192.0.2.1" 1] []
    importInto st l (1, 0)
    let attempt link = do
            runRuntimeCommand st CmdOpenBootstrap
            answer st "Import Link" link
            bodyOf st
    older <- linkOf 4 86400 [nodeAt "192.0.2.1" 1] >>= attempt
    forked <- linkOf 5 86400 [nodeAt "192.0.2.2" 1] >>= attempt
    mapM_ (\n -> signed n 1 (now - 10) (now + 86400) [nodeAt "192.0.2.1" 1] []
                    >>= \x -> importInto st x (1, 0)) [1, 2, 3]
    (b5, _) <- signed 9 1 (now - 10) (now + 86400) [nodeAt "192.0.2.1" 1] []
    full <- attempt (maybe "" id (manifestLink b5))
    bad <- attempt "umbravox://bootstrap#zzzz"
    s <- stateOf st
    a <- assertEq "older, other content, too many and malformed: the reason" [True, True, True, True]
            [ "Older than" `isInfixOf` older, "other content" `isInfixOf` forked
            , "4 signers" `isInfixOf` full, "Nothing was stored" `isInfixOf` bad ]
    b <- assertEq "nothing changed" [1, 1, 1, 5] (seqs s)
    pure (a && b)
  where
    seqs st = sort (map (mfSequence . slManifest) (bsLists st))

testStaleRow :: IO Bool
testStaleRow = do
    st <- open "screen-stale"
    now <- clock
    l <- signed 7 1 (now - 10) (now + 86400) [nodeAt "192.0.2.1" 1, nodeAt "192.0.2.2" 2] []
    importInto st l (3, 0)
    _ <- press st "Lists"
    _ <- press st "View 1"
    fit <- screenFits "a list" st
    newer <- signed 7 2 (now - 10) (now + 86400) [nodeAt "192.0.2.3" 3] []
    importInto st newer (1, 0)
    _ <- press st "Untick 1"
    said <- status st
    s <- stateOf st
    a <- assertEq "the changed list is not touched" [1] (map slPeerTicks (bsLists s))
    b <- assertEq "and the screen says so" True ("nothing was done" `isInfixOf` said)
    pure (fit && a && b)

testExpiry :: IO Bool
testExpiry = do
    st <- open "screen-expiry"
    now <- clock
    old <- signed 7 1 (now - 1000) (now - 1) [nodeAt "192.0.2.1" 1] []
    importAt (now - 500) st old (1, 0)
    soon <- signed 8 1 (now - 10) (now + 86400) [nodeAt "192.0.2.2" 2] []
    importInto st soon (1, 0)
    runRuntimeCommand st CmdOpenBootstrap
    main <- says "EXPIRED" st
    fit <- screenFits "the screen with a warning" st
    _ <- press st "Lists"
    listed <- bodyOf st
    a <- assertEq "expired is said on the screen" True main
    b <- assertEq "and in the list of lists" (True, True)
            ("EXPIRED" `isInfixOf` listed, "expires soon" `isInfixOf` listed)
    pure (fit && a && b)

testByHand :: IO Bool
testByHand = do
    st <- open "screen-hand"
    answer st "Add Node" ("192.0.2.9:7854#" ++ replicate 64 'a')
    added <- stateOf st
    _ <- press st "Nodes and Relays"
    _ <- press st "Remove 1"
    confirm <- titleOf st
    kept <- stateOf st
    _ <- press st "Remove now"
    gone <- stateOf st
    now <- clock
    l <- signed 7 1 (now - 10) (now + 86400) [nodeAt "192.0.2.1" 1] []
    importInto st l (1, 0)
    runRuntimeCommand st CmdOpenBootstrap
    _ <- press st "Lists"
    _ <- press st "View 1"
    _ <- press st "Remove List"
    warned <- (&&) <$> says "imported again later" st
        <*> says "An open chat through one stays until it ends." st
    fit <- screenFits "the removal question" st
    _ <- press st "Remove now"
    none <- stateOf st
    a <- assertEq "added, asked, removed" (1, "Remove Node", 1, 0)
            (length (bsTyped added), confirm, length (bsTyped kept), length (bsTyped gone))
    b <- assertEq "removing a list asks and says it can come back" (True, 0) (warned, length (bsLists none))
    pure (fit && a && b)

-- | UAT-26: a relay added by hand is removed on this device: it is no
-- longer configured, nor stored.
testRemoveRelay :: IO Bool
testRemoveRelay = do
    st <- open "screen-relay"
    let key = replicate 64 'b'
        hosts = map reHost <$> readIORef (cfgRelayEntries (asConfig st))
        stored = any (C8.isInfixOf (C8.pack key) . snd) . Map.toList
            <$> (storeOf (Peer st) >>= identityStoreSettings)
    answer st "Add Relay" ("192.0.2.7:7855#" ++ key)
    added <- (,) <$> hosts <*> stored
    runRuntimeCommand st CmdOpenBootstrap
    _ <- press st "Nodes and Relays"
    _ <- press st "Remove 1"
    confirm <- titleOf st
    _ <- press st "Remove now"
    gone <- (,) <$> hosts <*> stored
    assertEq "added and stored; asked; then neither" ((["192.0.2.7"], True), "Remove Relay", ([], False))
        (added, confirm, gone)

testLock :: IO Bool
testLock = do
    Peer st <- mkPeer "screen-lock"
    tmp <- getProjectTmpDir
    saved <- currentOptions
    setOptions saved
        { optIdentityStore = Just (tmp </> "contacts-screens" </> "screen-lock.store")
        , optPassphraseFile = Nothing }
    runRuntimeCommand st CmdOpenBootstrap
    mode <- readIORef (asDialogMode st)
    handleDialog st KeyCtrlL
    setOptions saved
    locked <- readIORef (cfgLocked (asConfig st))
    before <- readIORef (asDialogMode st)
    case mode of
        Just (DlgModal m) -> mapM_ snd (mdActions m)
        _ -> pure ()
    after <- readIORef (asDialogMode st)
    assertEq "a screen's action after the lock draws nothing" (True, True) (locked, before == after)

testOfflineImport :: IO Bool
testOfflineImport = do
    st <- open "screen-offline"
    writeIORef (cfgOffline (asConfig st)) True
    runRuntimeCommand st CmdOpenBootstrap
    link <- linkOf 1 86400 [nodeAt "192.0.2.1" 1]
    answer st "Import Link" link
    _ <- press st "Trust and Import"
    s <- stateOf st
    dht <- readIORef (cfgDHTEnabled (asConfig st))
    assertEq "offline: stored, not connected" (1, False) (length (bsLists s), dht)

testOffer :: IO Bool
testOffer = do
    Peer st <- mkPeer "screen-offer"
    writeIORef (cfgDHTEnabled (asConfig st)) True
    writeIORef (cfgDHTBootstrapNodes (asConfig st)) []
    writeIORef (cfgDHTBootstrapDNS (asConfig st)) Nothing
    offerBootstrapNode st
    offered <- says "no node to start from" st
    adds <- ("Add Node" `elem`) <$> labelsOf st
    assertEq "discovery on without a node offers to add one" (True, True) (offered, adds)

testPrivacyRow :: IO Bool
testPrivacyRow = do
    Peer st <- mkPeer "screen-privacy-row"
    writeIORef (asDialogMode st) (Just DlgPrivacy)
    handleDialog st (KeyChar 'b')
    t <- titleOf st
    assertEq "Privacy panel b opens the screen" "Bootstrap Peers and Relays" t
