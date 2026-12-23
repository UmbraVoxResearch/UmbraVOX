-- SPDX-License-Identifier: Apache-2.0
-- | TUI simulation tests: dialog open/close lifecycle and prompt handling
module Test.TUI.Sim.Dialogs (runTests) where

import qualified Data.ByteString as BS
import Control.Exception (SomeException, catch, try)
import Control.Concurrent.MVar (newMVar)
import Data.IORef (newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import System.Directory (removeFile)
import System.FilePath ((</>))
import Test.Util (assertEq, getProjectTmpDir)
import Test.TUI.Sim.Util
import UmbraVox.Chat.OutboundQueue (newQueue, maxQueueDepth, maxMessageAge)
import UmbraVox.Chat.Session (initChatSession)
import UmbraVox.Network.MDNS (MDNSPeer(..))
import UmbraVox.Network.Transport.Loopback (newLoopbackPair)
import UmbraVox.Network.TransportClass (AnyTransport(..), anyClose, anyRecv, anySend, TransportHandle(..))
import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Storage.Anthony (openDB, closeDB, saveMessage, messageCount)
import UmbraVox.TUI.Actions (startBrowse, startSettings)
import UmbraVox.TUI.Layout (calcLayout)
import UmbraVox.TUI.Dialog
    ( browseOverlayLines, overlayBounds, overlayCloseBounds, overlayScrollbarBounds, settingsOverlayLines
    , helpOverlayLines, newConnOverlayLines, promptOverlayLines, wrapOverlayLines, overlayButtonAtLine
    , privacyOverlayLines
    )
import UmbraVox.App.Defaults (maxPendingRequests)
import UmbraVox.TUI.Requests (closeAllRequests, registerRequest)
import UmbraVox.Network.DHT.Transport (DHTNodeIdentity(..), genNodeIdentity)
import UmbraVox.Network.LiveRelay.Protocol (RelayEntry(..))
import UmbraVox.TUI.Types
import UmbraVox.TUI.Input (handleDialog, handleSettingsDlg, handleNewConnDlg, handleNormal, handleMouseDrag)

runTests :: IO Bool
runTests = do
    putStrLn "Test.TUI.Sim.Dialogs"
    putStrLn (replicate 40 '-')
    results <- sequence
        -- Dialog lifecycle
        [ testDlgHelpAnyKeyCloses
        , testDlgAboutAnyKeyCloses
        , testDlgKeysAnyKeyCloses
        , testDlgVerifyAnyKeyCloses
        , testDlgHelpMouseTopXCloses
        , testDlgHelpScrollbarDrag
        , testDlgHelpScrollbarClickIgnoresAdjacentColumn
        , testDlgWrapPreservesCloseHitRegion
        , testDlgBrowseEscCloses
        , testBrowseSearchPrompt
        , testBrowseMouseFooterPrev
        , testBrowseMouseFooterNext
        , testBrowseMouseFooterClear
        , testBrowseMouseFooterClose
        , testBrowseScrollbarDrag
        , testBrowseScrollKeyClampsAtBounds
        , testBrowseDigitConnectsVisiblePeer
        , testBrowseDigitClampsStalePage
        , testBrowseInvalidDigitSetsStatus
        , testBrowseOverlayFiltersByName
        , testBrowseOverlayMatchesNameAndPubkeyTerms
        , testBrowseOverlayPaginateTenPerPage
        , testBrowseMouseSearchClickOpensPrompt
        , testDialogBlocksNormalInput
        -- Prompt dialog
        , testPromptTyping
        , testPromptBackspace
        , testPromptBackspaceEmpty
        , testPromptEnterCallback
        , testPromptEnterClears
        , testPromptEnterCloses
        , testPromptEscCloses
        , testPromptMouseOk
        , testPromptMouseCancel
        , testPromptMaxLength
        -- Settings dialog
        , testSettingsPortPrompt
        , testSettingsMDNSToggle
        , testSettingsAutoSaveToggle
        , testSettingsPrivacyPanel
        , testRequestLimit
        , testRelayOnlyKeepsRelayedCardRequests
        , testSettingsConnectionModeDisconnectsRemoteSessions
        , testSettingsRetentionAppliesAndPrunes
        , testSettingsOverlayNumbering
        , testSettingsTabRightSwitchesOverlay
        , testSettingsTabMouseSwitchesOverlay
        , testStartSettingsResetsTab
        , testSettingsUnknownCloses
        , testSettingsMouseOptionOpensPrompt
        , testSettingsMouseCloseButton
        -- NewConn dialog
        , testNewConnSecureNotes
        , testNewConnSingleOpensPrompt
        , testNewConnSingleHostOnlyUsesDefaultPorts
        , testNewConnGroupOpensPrompt
        , testNewConnUnknownCloses
        , testNewConnMouseOptionOpensPrompt
        , testNewConnMouseCancelCloses
        ]
    pure (and results)

overlayWrapWidthForTest :: Layout -> Int
overlayWrapWidthForTest lay =
    let (_, _, w, _) = overlayBounds lay 0
    in max 1 (w - 3)

-- Dialog lifecycle --------------------------------------------------------

testDlgHelpAnyKeyCloses :: IO Bool
testDlgHelpAnyKeyCloses = do
    st <- mkTestState; writeIORef (asDialogMode st) (Just DlgHelp)
    handleDialog st (KeyChar 'x')
    dlg <- readIORef (asDialogMode st)
    assertEq "DlgHelp any key closes" True (isDlgNothing dlg)

testDlgAboutAnyKeyCloses :: IO Bool
testDlgAboutAnyKeyCloses = do
    st <- mkTestState; writeIORef (asDialogMode st) (Just DlgAbout)
    handleDialog st (KeyChar 'x')
    dlg <- readIORef (asDialogMode st)
    assertEq "DlgAbout any key closes" True (isDlgNothing dlg)

testDlgKeysAnyKeyCloses :: IO Bool
testDlgKeysAnyKeyCloses = do
    st <- mkTestState; writeIORef (asDialogMode st) (Just DlgKeys)
    handleDialog st (KeyChar 'x')
    dlg <- readIORef (asDialogMode st)
    assertEq "DlgKeys any key closes" True (isDlgNothing dlg)

testDlgVerifyAnyKeyCloses :: IO Bool
testDlgVerifyAnyKeyCloses = do
    st <- mkTestState; writeIORef (asDialogMode st) (Just DlgVerify)
    handleDialog st (KeyChar 'x')
    dlg <- readIORef (asDialogMode st)
    assertEq "DlgVerify any key closes" True (isDlgNothing dlg)

testDlgHelpMouseTopXCloses :: IO Bool
testDlgHelpMouseTopXCloses = do
    st <- mkTestState
    writeIORef (asDialogMode st) (Just DlgHelp)
    let (r, cStart, _) = overlayCloseBounds calcTestLayout (length helpOverlayLines)
    handleNormal st (KeyMouseLeft r cStart)
    dlg <- readIORef (asDialogMode st)
    assertEq "DlgHelp mouse top [X] closes" True (isDlgNothing dlg)

testDlgHelpScrollbarDrag :: IO Bool
testDlgHelpScrollbarDrag = do
    st <- mkTestState
    let smallLay = calcLayout 24 80
    writeIORef (asLayout st) smallLay
    writeIORef (asDialogMode st) (Just DlgHelp)
    let wrapWidth = overlayWrapWidthForTest smallLay
        wrapped = wrapOverlayLines wrapWidth helpOverlayLines
        lineCount = length wrapped
    case overlayScrollbarBounds smallLay lineCount 0 of
        Nothing -> assertEq "DlgHelp scrollbar drag precondition" True False
        Just (sbCol, trackTop, trackBot) -> do
            let row = trackTop + max 0 ((trackBot - trackTop) `div` 2)
            handleMouseDrag st row sbCol
            off <- readIORef (asDialogScroll st)
            assertEq "DlgHelp scrollbar drag updates offset" True (off > 0)

testDlgHelpScrollbarClickIgnoresAdjacentColumn :: IO Bool
testDlgHelpScrollbarClickIgnoresAdjacentColumn = do
    st <- mkTestState
    let smallLay = calcLayout 24 80
    writeIORef (asLayout st) smallLay
    writeIORef (asDialogMode st) (Just DlgHelp)
    let wrapWidth = overlayWrapWidthForTest smallLay
        wrapped = wrapOverlayLines wrapWidth helpOverlayLines
        lineCount = length wrapped
    case overlayScrollbarBounds smallLay lineCount 0 of
        Nothing -> assertEq "DlgHelp scrollbar adjacent-column precondition" True False
        Just (sbCol, trackTop, trackBot) -> do
            let row = trackTop + max 0 ((trackBot - trackTop) `div` 2)
            handleNormal st (KeyMouseLeft row (sbCol - 1))
            off <- readIORef (asDialogScroll st)
            assertEq "DlgHelp scrollbar only tracks exact scrollbar column" 0 off

testDlgWrapPreservesCloseHitRegion :: IO Bool
testDlgWrapPreservesCloseHitRegion = do
    let smallLay = calcLayout 24 60
        lines0 =
            [ ("This is a deliberately long modal line that should wrap across multiple rows in a narrow terminal so th"
                    <> "e close button still lands on the right rendered row.")
            , ""
            , "[ Close ]"
            ]
        wrapWidth = overlayWrapWidthForTest smallLay
        wrapped = wrapOverlayLines wrapWidth lines0
        lineCount = length wrapped
        footerIx = lineCount - 1
        (r0, c0, _, _) = overlayBounds smallLay lineCount
        row = r0 + 1 + footerIx
        col = c0 + 2 + findSubstringPos "[ Close ]" (wrapped !! footerIx) + 1
    hit <- pure (overlayButtonAtLine smallLay lines0 footerIx row col == Just "Close")
    a <- assertEq "wrapped modal grows rendered row count" True (lineCount > length lines0)
    b <- assertEq "wrapped modal close button still hit-testable" True hit
    pure (a && b)

testDlgBrowseEscCloses :: IO Bool
testDlgBrowseEscCloses = do
    st <- mkTestState; writeIORef (asDialogMode st) (Just DlgBrowse)
    handleDialog st KeyEscape
    dlg <- readIORef (asDialogMode st)
    assertEq "DlgBrowse esc closes" True (isDlgNothing dlg)

testBrowseSearchPrompt :: IO Bool
testBrowseSearchPrompt = do
    st <- mkTestState
    startBrowse st
    handleDialog st (KeyChar '/')
    dlg <- readIORef (asDialogMode st)
    assertEq "DlgBrowse slash opens prompt" True
        (isDlgPromptWithSubstring "Search peers" dlg)

testBrowseMouseFooterPrev :: IO Bool
testBrowseMouseFooterPrev = do
    st <- mkTestState
    seedBrowsePeers st 12
    startBrowse st
    writeIORef (asBrowsePage st) 1
    lines' <- browseOverlayLines st
    let lineIx = length lines' - 1
        line = lines' !! lineIx
        (r0, c0, _, _) = overlayBounds calcTestLayout (length lines')
        row = r0 + 1 + lineIx
        col = c0 + 2 + findSubstringPos "[ Prev ]" line + 1
    handleNormal st (KeyMouseLeft row col)
    page <- readIORef (asBrowsePage st)
    assertEq "DlgBrowse mouse footer prev decrements page" 0 page

testBrowseMouseFooterNext :: IO Bool
testBrowseMouseFooterNext = do
    st <- mkTestState
    seedBrowsePeers st 12
    startBrowse st
    lines' <- browseOverlayLines st
    let lineIx = length lines' - 1
        line = lines' !! lineIx
        (r0, c0, _, _) = overlayBounds calcTestLayout (length lines')
        row = r0 + 1 + lineIx
        col = c0 + 2 + findSubstringPos "[ Next ]" line + 1
    handleNormal st (KeyMouseLeft row col)
    page <- readIORef (asBrowsePage st)
    assertEq "DlgBrowse mouse footer next increments page" 1 page

testBrowseMouseFooterClear :: IO Bool
testBrowseMouseFooterClear = do
    st <- mkTestState
    writeIORef (asBrowseFilter st) "peer"
    startBrowse st
    lines' <- browseOverlayLines st
    let lineIx = length lines' - 1
        line = lines' !! lineIx
        (r0, c0, _, _) = overlayBounds calcTestLayout (length lines')
        row = r0 + 1 + lineIx
        col = c0 + 2 + findSubstringPos "[ Clear ]" line + 1
    handleNormal st (KeyMouseLeft row col)
    q <- readIORef (asBrowseFilter st)
    assertEq "DlgBrowse mouse footer clear resets filter" "" q

testBrowseMouseFooterClose :: IO Bool
testBrowseMouseFooterClose = do
    st <- mkTestState
    startBrowse st
    lines' <- browseOverlayLines st
    let lineIx = length lines' - 1
        line = lines' !! lineIx
        (r0, c0, _, _) = overlayBounds calcTestLayout (length lines')
        row = r0 + 1 + lineIx
        col = c0 + 2 + findSubstringPos "[ Close ]" line + 1
    handleNormal st (KeyMouseLeft row col)
    dlg <- readIORef (asDialogMode st)
    assertEq "DlgBrowse mouse footer close closes dialog" True (isDlgNothing dlg)

testBrowseScrollbarDrag :: IO Bool
testBrowseScrollbarDrag = do
    st <- mkTestState
    let smallLay = calcLayout 16 80
    writeIORef (asLayout st) smallLay
    seedBrowsePeers st 24
    startBrowse st
    lines' <- browseOverlayLines st
    let totalLines = length (wrapOverlayLines (overlayWrapWidthForTest smallLay) lines')
    case overlayScrollbarBounds smallLay totalLines 0 of
        Just (sbCol, _trackTop, trackBot) -> handleMouseDrag st trackBot sbCol
        Nothing -> error "test: expected scrollbar bounds for a 16x80 overlay with 24 peers"
    scroll <- readIORef (asDialogScroll st)
    assertEq "DlgBrowse scrollbar drag updates scroll" True (scroll > 0)

testBrowseScrollKeyClampsAtBounds :: IO Bool
testBrowseScrollKeyClampsAtBounds = do
    st <- mkTestState
    seedBrowsePeers st 40
    startBrowse st
    sequence_ (replicate 200 (handleDialog st KeyDown))
    lines' <- browseOverlayLines st
    let totalLines = length (wrapOverlayLines (overlayWrapWidthForTest calcTestLayout) lines')
        (_, _, _, h) = overlayBounds calcTestLayout totalLines
        contentH = h - 2
        maxOff = max 0 (totalLines - contentH)
    offAfterDown <- readIORef (asDialogScroll st)
    sequence_ (replicate 200 (handleDialog st KeyUp))
    offAfterUp <- readIORef (asDialogScroll st)
    a <- assertEq "DlgBrowse down-scroll clamps at max offset" maxOff offAfterDown
    b <- assertEq "DlgBrowse up-scroll clamps at zero" 0 offAfterUp
    pure (a && b)

testBrowseDigitConnectsVisiblePeer :: IO Bool
testBrowseDigitConnectsVisiblePeer = do
    st <- mkTestState
    writeIORef (cfgMDNSPeers (asConfig st))
        [ MDNSPeer
            { mdnsPubkey = BS.pack [0xAA, 0xBB]
            , mdnsName = Just "peer-zero"
            , mdnsIP = "127.0.0.1"
            , mdnsPort = 19421
            , mdnsLastSeen = 0
            }
        ]
    startBrowse st
    handleDialog st (KeyChar '0')
    dlg <- readIORef (asDialogMode st)
    status <- readIORef (asStatusMsg st)
    ok1 <- assertEq "DlgBrowse digit closes" True (isDlgNothing dlg)
    ok2 <- assertEq "DlgBrowse digit starts connect" True
        ("Connecting via tcp to 127.0.0.1:19421" `prefixOf` status)
    pure (ok1 && ok2)

testBrowseDigitClampsStalePage :: IO Bool
testBrowseDigitClampsStalePage = do
    st <- mkTestState
    writeIORef (cfgMDNSPeers (asConfig st))
        [ MDNSPeer
            { mdnsPubkey = BS.pack [0xAA, 0xBB]
            , mdnsName = Just "peer-zero"
            , mdnsIP = "127.0.0.1"
            , mdnsPort = 19421
            , mdnsLastSeen = 0
            }
        ]
    writeIORef (asBrowsePage st) 3
    startBrowse st
    writeIORef (asBrowsePage st) 3
    handleDialog st (KeyChar '0')
    dlg <- readIORef (asDialogMode st)
    status <- readIORef (asStatusMsg st)
    page <- readIORef (asBrowsePage st)
    ok1 <- assertEq "DlgBrowse stale page digit closes" True (isDlgNothing dlg)
    ok2 <- assertEq "DlgBrowse stale page digit clamps page" 0 page
    ok3 <- assertEq "DlgBrowse stale page digit starts connect" True
        ("Connecting via tcp to 127.0.0.1:19421" `prefixOf` status)
    pure (ok1 && ok2 && ok3)

testBrowseInvalidDigitSetsStatus :: IO Bool
testBrowseInvalidDigitSetsStatus = do
    st <- mkTestState
    writeIORef (cfgMDNSPeers (asConfig st))
        [ MDNSPeer
            { mdnsPubkey = BS.pack [0xAA]
            , mdnsName = Just "peer-zero"
            , mdnsIP = "127.0.0.1"
            , mdnsPort = 19421
            , mdnsLastSeen = 0
            }
        ]
    startBrowse st
    handleDialog st (KeyChar '9')
    dlg <- readIORef (asDialogMode st)
    status <- readIORef (asStatusMsg st)
    ok1 <- assertEq "DlgBrowse invalid digit stays open" True (isDlgBrowse dlg)
    ok2 <- assertEq "DlgBrowse invalid digit status" "No peer on slot 9 for the current page" status
    pure (ok1 && ok2)

testBrowseOverlayFiltersByName :: IO Bool
testBrowseOverlayFiltersByName = do
    st <- mkTestState
    writeIORef (cfgMDNSPeers (asConfig st))
        [ MDNSPeer (BS.pack [0xAA]) (Just "alpha-node") "127.0.0.1" 1111 0
        , MDNSPeer (BS.pack [0xBB]) (Just "beta-node") "127.0.0.1" 2222 0
        ]
    writeIORef (asBrowseFilter st) "beta"
    lines' <- browseOverlayLines st
    let has needle = any (needle `isIn`) lines'
    a <- assertEq "browse filter keeps matching peer" True (has "beta-node")
    b <- assertEq "browse filter drops non-matching peer" False (has "alpha-node")
    pure (a && b)

testBrowseOverlayMatchesNameAndPubkeyTerms :: IO Bool
testBrowseOverlayMatchesNameAndPubkeyTerms = do
    st <- mkTestState
    writeIORef (cfgMDNSPeers (asConfig st))
        [ MDNSPeer (BS.pack [0xAA, 0x10]) (Just "alpha-node") "127.0.0.1" 1111 0
        , MDNSPeer (BS.pack [0xBB, 0x22]) (Just "beta-node") "127.0.0.1" 2222 0
        ]
    writeIORef (asBrowseFilter st) "beta bb22"
    lines' <- browseOverlayLines st
    let has needle = any (needle `isIn`) lines'
    a <- assertEq "browse combined query keeps matching peer" True (has "beta-node")
    b <- assertEq "browse combined query drops non-matching peer" False (has "alpha-node")
    pure (a && b)

testBrowseOverlayPaginateTenPerPage :: IO Bool
testBrowseOverlayPaginateTenPerPage = do
    st <- mkTestState
    let mkPeer i = MDNSPeer (BS.pack [fromIntegral i]) (Just ("peer-" ++ show i)) "127.0.0.1" (3000 + i) 0
    writeIORef (cfgMDNSPeers (asConfig st)) (map mkPeer [0..11])
    writeIORef (asBrowsePage st) 1
    lines' <- browseOverlayLines st
    let has needle = any (needle `isIn`) lines'
    a <- assertEq "browse page 2 shows index 0" True (has "0. peer-10")
    b <- assertEq "browse page 2 shows index 1" True (has "1. peer-11")
    c <- assertEq "browse page 2 omits page 1 entries" False (has "0. peer-0")
    pure (a && b && c)

testBrowseMouseSearchClickOpensPrompt :: IO Bool
testBrowseMouseSearchClickOpensPrompt = do
    st <- mkTestState
    startBrowse st
    rawLines <- browseOverlayLines st
    let lines' = wrapOverlayLines (overlayWrapWidthForTest calcTestLayout) rawLines
        lineIx = findLineContaining "[ Search ]" lines'
        line = lines' !! lineIx
        (r0, c0, _, _) = overlayBounds calcTestLayout (length lines')
        row = r0 + 1 + lineIx
        col = c0 + 2 + findSubstringPos "[ Search ]" line + 1
    handleNormal st (KeyMouseLeft row col)
    dlg <- readIORef (asDialogMode st)
    assertEq "DlgBrowse mouse search opens prompt" True
        (isDlgPromptWithSubstring "Search peers" dlg)

testDialogBlocksNormalInput :: IO Bool
testDialogBlocksNormalInput = do
    st <- mkTestState; writeIORef (asDialogMode st) (Just DlgHelp)
    let origFocus = ContactPane
    writeIORef (asFocus st) origFocus
    handleDialog st KeyTab  -- dialog should intercept, not toggle focus
    f <- readIORef (asFocus st)
    assertEq "dialog blocks Tab" origFocus f

-- Prompt dialog -----------------------------------------------------------

testPromptTyping :: IO Bool
testPromptTyping = do
    st <- mkTestState
    writeIORef (asDialogMode st) (Just (DlgPrompt "test" (\_ -> pure ())))
    mapM_ (\c -> handleDialog st (KeyChar c)) ("test" :: String)
    buf <- readIORef (asDialogBuf st)
    assertEq "prompt typing" "test" buf

testPromptBackspace :: IO Bool
testPromptBackspace = do
    st <- mkTestState
    writeIORef (asDialogMode st) (Just (DlgPrompt "test" (\_ -> pure ())))
    writeIORef (asDialogBuf st) "abc"
    handleDialog st KeyBackspace
    buf <- readIORef (asDialogBuf st)
    assertEq "prompt backspace" "ab" buf

testPromptBackspaceEmpty :: IO Bool
testPromptBackspaceEmpty = do
    st <- mkTestState
    writeIORef (asDialogMode st) (Just (DlgPrompt "test" (\_ -> pure ())))
    handleDialog st KeyBackspace
    buf <- readIORef (asDialogBuf st)
    assertEq "prompt backspace empty" "" buf

testPromptEnterCallback :: IO Bool
testPromptEnterCallback = do
    st <- mkTestState
    result <- newIORef ""
    writeIORef (asDialogMode st) (Just (DlgPrompt "test" (\v -> writeIORef result v)))
    writeIORef (asDialogBuf st) "val"
    handleDialog st KeyEnter
    v <- readIORef result
    assertEq "prompt enter callback" "val" v

testPromptEnterClears :: IO Bool
testPromptEnterClears = do
    st <- mkTestState
    writeIORef (asDialogMode st) (Just (DlgPrompt "test" (\_ -> pure ())))
    writeIORef (asDialogBuf st) "val"
    handleDialog st KeyEnter
    buf <- readIORef (asDialogBuf st)
    assertEq "prompt enter clears buf" "" buf

testPromptEnterCloses :: IO Bool
testPromptEnterCloses = do
    st <- mkTestState
    writeIORef (asDialogMode st) (Just (DlgPrompt "test" (\_ -> pure ())))
    handleDialog st KeyEnter
    dlg <- readIORef (asDialogMode st)
    assertEq "prompt enter closes" True (isDlgNothing dlg)

testPromptEscCloses :: IO Bool
testPromptEscCloses = do
    st <- mkTestState
    writeIORef (asDialogMode st) (Just (DlgPrompt "test" (\_ -> pure ())))
    handleDialog st KeyEscape
    dlg <- readIORef (asDialogMode st)
    assertEq "prompt esc closes" True (isDlgNothing dlg)

testPromptMouseOk :: IO Bool
testPromptMouseOk = do
    st <- mkTestState
    result <- newIORef ""
    writeIORef (asDialogMode st) (Just (DlgPrompt "test" (\v -> writeIORef result v)))
    writeIORef (asDialogBuf st) "value"
    let lines' = promptOverlayLines "test" "value"
        lineIx = length lines' - 1
        line = lines' !! lineIx
        (r0, c0, _, _) = overlayBounds calcTestLayout (length lines')
        row = r0 + 1 + lineIx
        col = c0 + 2 + findSubstringPos "[ OK ]" line + 1
    handleNormal st (KeyMouseLeft row col)
    v <- readIORef result
    dlg <- readIORef (asDialogMode st)
    ok1 <- assertEq "prompt mouse OK submits callback" "value" v
    ok2 <- assertEq "prompt mouse OK closes dialog" True (isDlgNothing dlg)
    pure (ok1 && ok2)

testPromptMouseCancel :: IO Bool
testPromptMouseCancel = do
    st <- mkTestState
    writeIORef (asDialogMode st) (Just (DlgPrompt "test" (\_ -> pure ())))
    writeIORef (asDialogBuf st) "value"
    let lines' = promptOverlayLines "test" "value"
        lineIx = length lines' - 1
        line = lines' !! lineIx
        (r0, c0, _, _) = overlayBounds calcTestLayout (length lines')
        row = r0 + 1 + lineIx
        col = c0 + 2 + findSubstringPos "[ Cancel ]" line + 1
    handleNormal st (KeyMouseLeft row col)
    buf <- readIORef (asDialogBuf st)
    dlg <- readIORef (asDialogMode st)
    ok1 <- assertEq "prompt mouse Cancel clears input" "" buf
    ok2 <- assertEq "prompt mouse Cancel closes dialog" True (isDlgNothing dlg)
    pure (ok1 && ok2)

testPromptMaxLength :: IO Bool
testPromptMaxLength = do
    st <- mkTestState
    writeIORef (asDialogMode st) (Just (DlgPrompt "test" (\_ -> pure ())))
    writeIORef (asDialogBuf st) (replicate 4096 'x')
    handleDialog st (KeyChar 'y')
    buf <- readIORef (asDialogBuf st)
    assertEq "prompt max length" 4096 (length buf)

-- Settings dialog ---------------------------------------------------------

testSettingsPortPrompt :: IO Bool
testSettingsPortPrompt = do
    st <- mkTestState; writeIORef (asDialogMode st) (Just DlgSettings)
    handleSettingsDlg st (KeyChar '1')
    dlg <- readIORef (asDialogMode st)
    assertEq "settings '1' opens port prompt" True (isDlgPrompt dlg)

testSettingsMDNSToggle :: IO Bool
testSettingsMDNSToggle = do
    st <- mkTestState; writeIORef (asDialogMode st) (Just DlgSettings)
    before <- readIORef (cfgMDNSEnabled (asConfig st))
    handleSettingsDlg st (KeyChar '3')
    after <- readIORef (cfgMDNSEnabled (asConfig st))
    assertEq "settings '3' toggles mDNS" True (before /= after)

testSettingsAutoSaveToggle :: IO Bool
testSettingsAutoSaveToggle = do
    st <- mkTestState; writeIORef (asDialogMode st) (Just DlgSettings)
    before <- readIORef (cfgAutoSaveMessages (asConfig st))
    handleSettingsDlg st (KeyChar '8')
    after <- readIORef (cfgAutoSaveMessages (asConfig st))
    assertEq "settings '8' toggles auto-save" True (before /= after)

-- | Settings > Security > c opens the Privacy panel (owner decision
-- MVP-S08, 2026-12-18: the two settings by their number; no stop is
-- named).  Relay-only needs a relay: without one it is refused and nothing
-- changes.
testSettingsPrivacyPanel :: IO Bool
testSettingsPrivacyPanel = do
    st <- mkTestState; writeIORef (asDialogMode st) (Just DlgSettings)
    handleSettingsDlg st (KeyChar 'c')
    dlg <- readIORef (asDialogMode st)
    handleDialog st (KeyChar '2')
    status1 <- readIORef (asStatusMsg st)
    relayOnly1 <- readIORef (cfgRelayOnly (asConfig st))
    mode1 <- currentReachMode (asConfig st)
    handleDialog st (KeyChar '1')
    policy1 <- readIORef (cfgRequestPolicy (asConfig st))
    status2 <- readIORef (asStatusMsg st)
    lns <- privacyOverlayLines st
    handleDialog st (KeyChar '1')
    policy2 <- readIORef (cfgRequestPolicy (asConfig st))
    status3 <- readIORef (asStatusMsg st)
    k1 <- niPublic <$> genNodeIdentity
    writeIORef (cfgRelayEntries (asConfig st)) [RelayEntry "127.0.0.1" 19469 k1]
    handleDialog st (KeyChar '2')
    relayOnly2 <- readIORef (cfgRelayOnly (asConfig st))
    mode2 <- currentReachMode (asConfig st)
    status4 <- readIORef (asStatusMsg st)
    lns2 <- privacyOverlayLines st
    ok1 <- assertEq "settings 'c' opens the Privacy panel" (Just DlgPrivacy) dlg
    ok2 <- assertEq "relay-only without a relay is refused, nothing changes" (Dusk, False, True)
        (mode1, relayOnly1, "Relay-only needs a relay first" `isIn` status1)
    ok3 <- assertEq "1 toggles requests: none -> card -> none"
        (RequestsCard, RequestsNone, True, True)
        (policy1, policy2, "REQUESTS: CARD" `isIn` status2, "REQUESTS: NONE" `isIn` status3)
    ok4 <- assertEq "the panel shows the settings by number, requests and the card, and names no stop"
        (True, True, True, True, True)
        ( any (\l -> "[1] Requests:" `isIn` l && "CARD" `isIn` l) lns
        , any ("[2] Relay-only: OFF" `isIn`) lns
        , any ("[r] Requests: 0 pending" `isIn`) lns
        , any ("[k] Contact card" `isIn`) lns
        , not (any (\w -> any (w `isIn`) lns) ["Penumbra", "Dusk", "Twilight", "Daylight", "Glare"]) )
    ok5 <- assertEq "2 turns relay-only on once a relay is configured" (Penumbra, True, True, True)
        (mode2, relayOnly2, "RELAY-ONLY: ON" `isIn` status4, any ("[2] Relay-only: ON" `isIn`) lns2)
    pure (ok1 && ok2 && ok3 && ok4 && ok5)

-- | At most 'maxPendingRequests' requests wait (CONTACT-CARD.md section 4,
-- threat A55): the next is refused and its transport closed; the panel's
-- Requests line counts them; Go offline closes them all.
testRequestLimit :: IO Bool
testRequestLimit = do
    st <- mkTestState
    rs <- mapM (const (oneRequest st)) [1 .. maxPendingRequests + 1]
    lns <- privacyOverlayLines st
    closed <- closeAllRequests (asConfig st)
    left <- Map.size <$> readIORef (cfgRequests (asConfig st))
    let accepted = length [ () | Right _ <- rs ]
    assertEq "16 requests wait, the 17th is refused; the panel counts them; all close"
        (maxPendingRequests, 1, True, maxPendingRequests, 0)
        ( accepted, length rs - accepted
        , any (("[r] Requests: " ++ show maxPendingRequests ++ " pending") `isIn`) lns, closed, left )
  where
    oneRequest st = do
        (txA, _txB) <- newLoopbackPair "request"
        secret <- randomBytes 32
        dhSecret <- randomBytes 32
        peerPub <- randomBytes 32
        mSession <- initChatSession secret dhSecret peerPub
        case mSession of
            Nothing -> pure (Left "initChatSession returned Nothing")
            Just session -> do
                r <- try (registerRequest (asConfig st) (AnyTransport txA) session "peer"
                        (\si -> PendingRequest (BS.replicate 32 1) (BS.replicate 32 2) "peer" 0 False False si))
                pure (either (\(e :: SomeException) -> Left (show e)) Right r)

-- | A5 (2026-12-19): with relay-only on and requests set to card, a card
-- request that came through a relay stays (it is how first contact works
-- in relay-only); one that came in through a direct connection closes with
-- the direct sessions.  With requests none every request closes.
testRelayOnlyKeepsRelayedCardRequests :: IO Bool
testRelayOnlyKeepsRelayedCardRequests = do
    st <- mkTestState; writeIORef (asDialogMode st) (Just DlgSettings)
    handleSettingsDlg st (KeyChar 'c')
    handleDialog st (KeyChar '1')        -- requests: none -> card
    k1 <- niPublic <$> genNodeIdentity
    writeIORef (cfgRelayEntries (asConfig st)) [RelayEntry "127.0.0.1" 19469 k1]
    direct <- oneCardRequest st "direct-request" False
    relayed <- oneCardRequest st "relayed-request" True
    let cfg = asConfig st
    before <- Map.elems <$> readIORef (cfgRequests cfg)
    handleDialog st (KeyChar '2')        -- relay-only: on
    left <- Map.elems <$> readIORef (cfgRequests cfg)
    handleDialog st (KeyChar '1')        -- requests: card -> none
    noneLeft <- Map.size <$> readIORef (cfgRequests cfg)
    _ <- closeAllRequests cfg
    -- Both requests came by card, so the card flag says which kind they
    -- are, not which one stayed: the label of the one left does (review
    -- B1 of A5 part 2: an inverted rule, the direct one kept, must fail).
    ok <- assertEq ("relay-only keeps a card request that came through a relay, closes a direct one; "
                    ++ "requests none closes all")
            (2, 1, ["relayed-request"], [True], True, 0)
            (length before, length left, map prAddress left, map prByCard left
            , isRight' relayed && isRight' direct, noneLeft)
    pure ok
  where
    isRight' = either (const False) (const True)
    oneCardRequest st label viaRelay = do
        (txA, _txB) <- newLoopbackPair label
        secret <- randomBytes 32
        dhSecret <- randomBytes 32
        peerPub <- randomBytes 32
        mSession <- initChatSession secret dhSecret peerPub
        case mSession of
            Nothing -> pure (Left "initChatSession returned Nothing")
            Just session -> do
                let t = if viaRelay then AnyTransport (RelayLabelled (AnyTransport txA)) else AnyTransport txA
                r <- try (registerRequest (asConfig st) t session label
                        (\si -> PendingRequest (BS.replicate 32 1) (BS.replicate 32 2) label 0 True False si))
                pure (either (\(e :: SomeException) -> Left (show e)) (const (Right ())) r)

-- | A transport labelled like a relay circuit (the label is what the
-- registration checks; the bytes travel a loopback pair).
newtype RelayLabelled = RelayLabelled AnyTransport

instance TransportHandle RelayLabelled where
    thSend (RelayLabelled t) = anySend t
    thRecv (RelayLabelled t) = anyRecv t
    thClose (RelayLabelled t) = anyClose t
    thInfo _ = "relay:127.0.0.1:19451"

testSettingsConnectionModeDisconnectsRemoteSessions :: IO Bool
testSettingsConnectionModeDisconnectsRemoteSessions = do
    st <- mkTestState; writeIORef (asDialogMode st) (Just DlgSettings)
    (txA, txB) <- newLoopbackPair "settings-mode"
    secret <- randomBytes 32
    dhSecret <- randomBytes 32
    peerPub <- randomBytes 32
    mSession <- initChatSession secret dhSecret peerPub
    let session = case mSession of
                      Just s  -> s
                      Nothing -> error "Dialogs: initChatSession returned Nothing (impossible with random keys)"
    sessionRef <- newIORef session
    lock <- newMVar ()
    histRef <- newIORef []
    statusRef <- newIORef Online
    oq <- newQueue maxQueueDepth maxMessageAge
    let sid = 1
        si = SessionInfo
            { siTransport = Just (AnyTransport txA)
            , siCrypto = RatchetCrypto sessionRef
            , siSessionLock = lock
            , siRecvTid = Nothing
            , siPeerName = "peer-1"
            , siHistory = histRef
            , siStatus = statusRef
            , siOutboundQueue = oq
            }
    writeIORef (cfgSessions (asConfig st)) (Map.singleton sid si)
    writeIORef (cfgNextId (asConfig st)) 2
    -- Requests are on (card), so the session's peer may not be a contact
    -- (the test state has no store); the panel's entry 1 turns requests
    -- off, which closes every session that is not with a contact.
    writeIORef (cfgRequestPolicy (asConfig st)) RequestsCard
    sessionsBefore <- readIORef (cfgSessions (asConfig st))
    let hadTransport = case Map.lookup sid sessionsBefore of
            Just found -> case siTransport found of
                Just _ -> True
                Nothing -> False
            Nothing -> False
    handleSettingsDlg st (KeyChar 'c')
    handleDialog st (KeyChar '1')
    sessionsAfter <- readIORef (cfgSessions (asConfig st))
    let disconnected = case Map.lookup sid sessionsAfter of
            Just found -> case siTransport found of
                Nothing -> True
                Just _ -> False
            Nothing -> False
    status <- readIORef (asStatusMsg st)
    anyClose (AnyTransport txB)
    ok1 <- assertEq "the panel starts from a remote session" True hadTransport
    ok2 <- assertEq "turning requests off closes a session that is not with a contact" True disconnected
    ok3 <- assertEq "the panel's status names the setting and the closed count" True
        ("REQUESTS: NONE" `isIn` status && "1 session(s) closed" `isIn` status)
    pure (ok1 && ok2 && ok3)

testSettingsRetentionAppliesAndPrunes :: IO Bool
testSettingsRetentionAppliesAndPrunes = withDB "tui-settings-retention.db" $ \dbPath -> do
    st <- mkTestState
    db <- openDB dbPath
    writeIORef (cfgAnthonyDB (asConfig st)) (Just db)
    writeIORef (cfgDBEnabled (asConfig st)) True
    -- two very old rows that should be pruned when retention is set to 1 day
    saveMessage db 1 "Alice" "old-1" 1
    saveMessage db 1 "Bob" "old-2" 2
    handleSettingsDlg st (KeyChar '7')
    dlg <- readIORef (asDialogMode st)
    case dlg of
        Just (DlgPrompt _ callback) -> callback "1"
        _ -> pure ()
    remaining <- messageCount db 1
    status <- readIORef (asStatusMsg st)
    closeDB db
    ok1 <- assertEq "settings retention prunes old persisted rows" 0 remaining
    ok2 <- assertEq "settings retention status updated" True
        ("Retention set to 1 days and applied" `isIn` status)
    pure (ok1 && ok2)

testSettingsOverlayNumbering :: IO Bool
testSettingsOverlayNumbering = do
    st <- mkTestState
    writeIORef (asDialogTab st) 2
    lines' <- settingsOverlayLines st
    let hasPrefix needle = any (needle `prefixOf`) lines'
    a <- assertEq "settings overlay 5 is persistent db" True
        (hasPrefix "   5. Persistent DB:")
    b <- assertEq "settings overlay 9 is clear history" True
        (hasPrefix "   9. Clear history...")
    pure (a && b)

testSettingsTabRightSwitchesOverlay :: IO Bool
testSettingsTabRightSwitchesOverlay = do
    st <- mkTestState
    writeIORef (asDialogMode st) (Just DlgSettings)
    handleDialog st KeyRight
    tabIx <- readIORef (asDialogTab st)
    lines' <- settingsOverlayLines st
    let hasLine needle = any (needle `prefixOf`) lines'
    ok1 <- assertEq "settings Right switches to discovery tab" 1 tabIx
    ok2 <- assertEq "settings discovery tab shows the sources, no peer exchange" (True, False)
        (hasLine "   1. Find Nearby:", hasLine "   2. Peer Exchange:")
    pure (ok1 && ok2)

testSettingsTabMouseSwitchesOverlay :: IO Bool
testSettingsTabMouseSwitchesOverlay = do
    st <- mkTestState
    writeIORef (asDialogMode st) (Just DlgSettings)
    lines' <- settingsOverlayLines st
    let tabLine = case lines' of
            (firstLine : _) -> firstLine
            [] -> error "test: expected settings overlay lines, found none"
        (r0, c0, _, _) = overlayBounds calcTestLayout (length lines')
        row = r0 + 1
        col = c0 + 2 + findSubstringPos "[Advanced]" tabLine + 1
    handleNormal st (KeyMouseLeft row col)
    tabIx <- readIORef (asDialogTab st)
    updated <- settingsOverlayLines st
    let hasLine needle = any (needle `prefixOf`) updated
    ok1 <- assertEq "settings mouse switches to advanced tab" 4 tabIx
    ok2 <- assertEq "settings advanced tab shows debug logging control" True
        (hasLine "   a. Debug logging:")
    ok3 <- assertEq "settings advanced tab shows packaged plugin artifact status" True
        (any ("artifact-missing" `isIn`) updated)
    pure (ok1 && ok2 && ok3)

testStartSettingsResetsTab :: IO Bool
testStartSettingsResetsTab = do
    st <- mkTestState
    writeIORef (asDialogTab st) 4
    startSettings st
    tabIx <- readIORef (asDialogTab st)
    dlg <- readIORef (asDialogMode st)
    ok1 <- assertEq "startSettings resets tab to simple" 0 tabIx
    ok2 <- assertEq "startSettings opens settings dialog" True (isDlgSettings dlg)
    pure (ok1 && ok2)

testSettingsUnknownCloses :: IO Bool
testSettingsUnknownCloses = do
    st <- mkTestState; writeIORef (asDialogMode st) (Just DlgSettings)
    handleSettingsDlg st (KeyChar 'z')
    dlg <- readIORef (asDialogMode st)
    assertEq "settings unknown keeps dialog open" True (isDlgSettings dlg)

testSettingsMouseOptionOpensPrompt :: IO Bool
testSettingsMouseOptionOpensPrompt = do
    st <- mkTestState
    lines' <- settingsOverlayLines st
    let portLine = findLineIndex "   1. Listen port:    1111" lines'
        (r0, c0, _, _) = overlayBounds calcTestLayout (length lines')
    writeIORef (asDialogMode st) (Just DlgSettings)
    handleNormal st (KeyMouseLeft (r0 + portLine + 1) (c0 + 8))
    dlg <- readIORef (asDialogMode st)
    assertEq "settings mouse port option opens prompt" True (isDlgPrompt dlg)

testSettingsMouseCloseButton :: IO Bool
testSettingsMouseCloseButton = do
    st <- mkTestState
    lines' <- settingsOverlayLines st
    let lineIx = length lines' - 1
        line = lines' !! lineIx
        (r0, c0, _, _) = overlayBounds calcTestLayout (length lines')
        row = r0 + 1 + lineIx
        col = c0 + 2 + findSubstringPos "[ Close ]" line + 1
    writeIORef (asDialogMode st) (Just DlgSettings)
    handleNormal st (KeyMouseLeft row col)
    dlg <- readIORef (asDialogMode st)
    assertEq "settings mouse Close closes dialog" True (isDlgNothing dlg)

-- NewConn dialog ----------------------------------------------------------

testNewConnSecureNotes :: IO Bool
testNewConnSecureNotes = do
    st <- mkTestState; writeIORef (asDialogMode st) (Just DlgNewConn)
    handleNewConnDlg st (KeyChar '1')
    sessions <- readIORef (cfgSessions (asConfig st))
    assertEq "newconn '1' creates session" True (Map.size sessions > 0)

testNewConnSingleOpensPrompt :: IO Bool
testNewConnSingleOpensPrompt = do
    st <- mkTestState; writeIORef (asDialogMode st) (Just DlgNewConn)
    handleNewConnDlg st (KeyChar '2')
    dlg <- readIORef (asDialogMode st)
    assertEq "newconn '2' opens prompt" True (isDlgPromptWithSubstring "host[:port]" dlg)

testNewConnSingleHostOnlyUsesDefaultPorts :: IO Bool
testNewConnSingleHostOnlyUsesDefaultPorts = do
    st <- mkTestState; writeIORef (asDialogMode st) (Just DlgNewConn)
    handleNewConnDlg st (KeyChar '2')
    dlg <- readIORef (asDialogMode st)
    case dlg of
        Just (DlgPrompt _ callback) -> do
            callback "198.51.100.20"
            status <- readIORef (asStatusMsg st)
            assertEq "newconn host-only uses default ports" True
                (("Connecting via tcp to 198.51.100.20 (trying default ports: 7853, 7854, 7855, 9999, 7856, 7857, 7858,"
                        <> " 7859, 7860)...") `prefixOf` status)
        _ ->
            assertEq "newconn host-only prompt missing" True False

testNewConnGroupOpensPrompt :: IO Bool
testNewConnGroupOpensPrompt = do
    st <- mkTestState; writeIORef (asDialogMode st) (Just DlgNewConn)
    handleNewConnDlg st (KeyChar '3')
    dlg <- readIORef (asDialogMode st)
    assertEq "newconn '3' opens group prompt" True (isDlgPromptWithSubstring "Group" dlg)

testNewConnUnknownCloses :: IO Bool
testNewConnUnknownCloses = do
    st <- mkTestState; writeIORef (asDialogMode st) (Just DlgNewConn)
    handleNewConnDlg st (KeyChar 'z')
    dlg <- readIORef (asDialogMode st)
    assertEq "newconn unknown keeps dialog open" True (isDlgNewConn dlg)

testNewConnMouseOptionOpensPrompt :: IO Bool
testNewConnMouseOptionOpensPrompt = do
    st <- mkTestState
    let lines' = wrapOverlayLines (overlayWrapWidthForTest calcTestLayout) newConnOverlayLines
        lineIx = findLineContaining "2. Single" lines'
        (r0, c0, _, _) = overlayBounds calcTestLayout (length lines')
        row = r0 + 1 + lineIx
        col = c0 + 8
    writeIORef (asDialogMode st) (Just DlgNewConn)
    handleNormal st (KeyMouseLeft row col)
    dlg <- readIORef (asDialogMode st)
    assertEq "newconn mouse single option opens prompt" True (isDlgPromptWithSubstring "host" dlg)

testNewConnMouseCancelCloses :: IO Bool
testNewConnMouseCancelCloses = do
    st <- mkTestState
    let lines' = newConnOverlayLines
        lineIx = length lines' - 1
        line = lines' !! lineIx
        (r0, c0, _, _) = overlayBounds calcTestLayout (length lines')
        row = r0 + 1 + lineIx
        col = c0 + 2 + findSubstringPos "[ Cancel ]" line + 1
    writeIORef (asDialogMode st) (Just DlgNewConn)
    handleNormal st (KeyMouseLeft row col)
    dlg <- readIORef (asDialogMode st)
    assertEq "newconn mouse Cancel closes dialog" True (isDlgNothing dlg)

prefixOf :: String -> String -> Bool
prefixOf [] _ = True
prefixOf _ [] = False
prefixOf (x:xs) (y:ys) = x == y && prefixOf xs ys

isIn :: String -> String -> Bool
isIn needle haystack = any (\i -> take (length needle) (drop i haystack) == needle)
    [0 .. length haystack - length needle]

findLineIndex :: String -> [String] -> Int
findLineIndex needle = go 0
  where
    go _ [] = 0
    go n (line:rest)
        | line == needle = n
        | otherwise = go (n + 1) rest

findLineContaining :: String -> [String] -> Int
findLineContaining needle = go 0
  where
    go _ [] = 0
    go n (line:rest)
        | needle `isIn` line = n
        | otherwise = go (n + 1) rest

findSubstringPos :: String -> String -> Int
findSubstringPos needle = go 0
  where
    go _ [] = 0
    go n hay
        | needle `prefixOf` hay = n
        | otherwise = go (n + 1) (drop 1 hay)

withDB :: FilePath -> (FilePath -> IO Bool) -> IO Bool
withDB name action = do
    tmp <- getProjectTmpDir
    let path = tmp </> name
    result <- action path `catch` \(e :: SomeException) -> do
        putStrLn $ "  FAIL: dialogs DB exception: " ++ show e
        pure False
    cleanup path
    pure result
  where
    cleanup path = removeFile path `catch` (\(_ :: SomeException) -> pure ())
