-- SPDX-License-Identifier: Apache-2.0
-- | The terminal UX contract (review of v0.7.0, sections 3 and 4): what
-- quitting asks, and the keys every dialog answers.
module Test.TUI.UxContract (runTests) where

import Control.Monad (forM)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.Char (toLower)
import Data.List (findIndex, isInfixOf, isPrefixOf, tails)
import qualified Data.Map.Strict as Map

import Test.TUI.Sim.Util (addTestSession, mkTestState)
import Test.Util (assertEq)
import UmbraVox.TUI.Dialog (DialogView(..), dialogView, emojiPickerOverlayLines)
import UmbraVox.TUI.Draft (selectRow, syncComposer)
import UmbraVox.TUI.Diagnostics (openDiagnostics)
import UmbraVox.TUI.Guides (gettingStarted, troubleshooting)
import UmbraVox.TUI.Input (handleEvent)
import UmbraVox.TUI.RuntimeCommand (runRuntimeCommand)
import UmbraVox.TUI.RuntimeNetwork (cardRelayOnlyRefused)
import UmbraVox.TUI.Render (sizeWarningLines)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = do
    putStrLn "[ux-contract] quitting, global keys, small terminals"
    and <$> sequence
        [ testNothingToLose, testDraftAsks, testOtherDraftAsks, testLiveAsks, testNotesAsk
        , testLockedNeverAsks, testEnterStays, testQuitKeyEverywhere, testLockKeyEverywhere
        , testSmallWarning, testSmallQuestion, testToolbarKeys, testEmojiMouse, testFullViewMouse
        , testHelpMenu, testIdentityMenu, testMyIdentity, testNoWeakeningAdvice, testDiagnosticsRetry ]

running :: AppState -> IO Bool
running = readIORef . asRunning

quitBody :: AppState -> IO String
quitBody st = do
    dlg <- readIORef (asDialogMode st)
    pure $ case dlg of
        Just (DlgModal m) | mdTitle m == "Quit" -> unwords (mdBody m)
        _ -> ""

session :: AppState -> String -> ContactStatus -> IO SessionId
session st name status = do
    sid <- addTestSession (asConfig st) name
    rows <- readIORef (cfgSessions (asConfig st))
    mapM_ (\si -> writeIORef (siStatus si) status) (Map.lookup sid rows)
    pure sid

pressQuit :: AppState -> IO ()
pressQuit st = handleEvent st KeyCtrlQ

-- | Whether it asked (still running, the question open) and its words.
asked :: AppState -> IO (Bool, String)
asked st = do
    pressQuit st
    (,) <$> running st <*> quitBody st

typeDraft :: AppState -> String -> IO ()
typeDraft st text = do
    _ <- syncComposer st
    writeIORef (asFocus st) ChatPane
    mapM_ (handleEvent st . KeyChar) text

testNothingToLose :: IO Bool
testNothingToLose = do
    st <- mkTestState
    _ <- session st "Ann" Offline
    pressQuit st
    assertEq "nothing to lose: quit at once" False =<< running st

testDraftAsks :: IO Bool
testDraftAsks = do
    st <- mkTestState
    _ <- session st "Ann\ESC[2J" Local
    typeDraft st "half a thought"
    (up, body) <- asked st
    assertEq "a draft asks, names whose (sanitized), says live messages are not saved" (True, True, True, False)
        (up, "Ann" `isInfixOf` body, "not saved" `isInfixOf` body, '\ESC' `elem` body)

testOtherDraftAsks :: IO Bool
testOtherDraftAsks = do
    st <- mkTestState
    _ <- session st "Ann" Local
    _ <- session st "Bob" Local
    typeDraft st "for Ann"
    selectRow st 1
    _ <- syncComposer st
    (up, body) <- asked st
    assertEq "a draft of a conversation not shown asks too" (True, True) (up, "Ann" `isInfixOf` body)

testLiveAsks :: IO Bool
testLiveAsks = do
    st <- mkTestState
    _ <- session st "Ann" Online
    (up, body) <- asked st
    assertEq "a connected live conversation asks" (True, True) (up, "connected" `isInfixOf` body)

testNotesAsk :: IO Bool
testNotesAsk = do
    st <- mkTestState
    sid <- session st "Private Notes (not saved)" Local
    rows <- readIORef (cfgSessions (asConfig st))
    mapM_ (\si -> modifyIORef' (siHistory si) (ownEntry "1" "note" :)) (Map.lookup sid rows)
    (up, body) <- asked st
    assertEq "written Private Notes ask" (True, True) (up, "Private Notes" `isInfixOf` body)

testLockedNeverAsks :: IO Bool
testLockedNeverAsks = do
    st <- mkTestState
    _ <- session st "Ann" Online
    writeIORef (cfgLocked (asConfig st)) True
    pressQuit st
    assertEq "locked: quit at once" False =<< running st

testEnterStays :: IO Bool
testEnterStays = do
    st <- mkTestState
    _ <- session st "Ann" Online
    pressQuit st
    handleEvent st KeyEnter
    assertEq "Enter on the question does not quit" True =<< running st

-- | Every kind of dialog and prompt a key can be typed into.
dialogs :: [(String, DialogMode)]
dialogs =
    [ (show d, d) | d <- [ DlgHelp, DlgAbout, DlgSettings, DlgVerify, DlgNewConn, DlgKeys, DlgRegenKey
                         , DlgPrivacy, DlgAnnouncedRelays, DlgInsertLink, DlgEmojiPicker ] ]
    ++ [ ("prompt", DlgPrompt "p" (\_ -> pure ()))
       , ("passphrase", DlgPassphrase "p" (\_ -> pure True))
       , ("modal", DlgModal (Modal "m" "M" [] [] Nothing (pure ())))
       , ("full", DlgFull (FullView "f" (\_ _ -> []) [])) ]

inDialog :: DialogMode -> InputEvent -> IO AppState
inDialog d key = do
    st <- mkTestState
    writeIORef (asDialogMode st) (Just d)
    writeIORef (asDialogBuf st) "secret"
    handleEvent st key
    pure st

testQuitKeyEverywhere :: IO Bool
testQuitKeyEverywhere = do
    left <- forM [ (n, d, k) | (n, d) <- dialogs, k <- [KeyCtrlQ, KeyCtrlD] ] $ \(name, d, k) -> do
        st <- inDialog d k
        up <- running st
        buf <- readIORef (asDialogBuf st)
        pure [ name | up || buf /= "" ]
    assertEq "Ctrl+Q and Ctrl+D quit from every dialog and clear what was typed" [] (concat left)

testLockKeyEverywhere :: IO Bool
testLockKeyEverywhere = do
    left <- forM dialogs $ \(name, d) -> do
        st <- inDialog d KeyCtrlL
        locked <- readIORef (cfgLocked (asConfig st))
        said <- readIORef (asStatusMsg st)
        buf <- readIORef (asDialogBuf st)
        pure [ name | not (locked || "lock" `isInfixOf` said || "Lock" `isInfixOf` said) || buf /= "" ]
    assertEq "Ctrl+L locks from every dialog and clears what was typed" [] (concat left)

testSmallWarning :: IO Bool
testSmallWarning = do
    let text = unwords (sizeWarningLines 40 10 False)
    assertEq "the small-terminal warning says how to quit and how to go on" (True, True)
        ("Ctrl+Q quit" `isInfixOf` text, "resize" `isInfixOf` text)

testSmallQuestion :: IO Bool
testSmallQuestion = do
    st <- mkTestState
    _ <- session st "Ann" Online
    writeIORef (asTermSize st) (10, 40)
    pressQuit st
    mapM_ (handleEvent st) [KeyTab, KeyTab, KeyEnter]
    a <- assertEq "below 80x24 Enter cannot choose the unseen button" True =<< running st
    handleEvent st KeyEscape
    b <- assertEq "Esc stays" (True, "") =<< ((,) <$> running st <*> quitBody st)
    pressQuit st
    handleEvent st (KeyChar 'q')
    c <- assertEq "Q quits" False =<< running st
    pure (and [a, b, c])

testToolbarKeys :: IO Bool
testToolbarKeys = do
    st <- mkTestState
    _ <- session st "Ann" Local
    typeDraft st "x"
    handleEvent st KeyCtrlX
    a <- assertEq "Ctrl+X clears the message box" "" =<< readIORef (asInputBuf st)
    dialogs' <- forM [KeyCtrlT, KeyCtrlR, KeyCtrlE] $ \key -> do
        writeIORef (asDialogMode st) Nothing
        handleEvent st key
        maybe "" show <$> readIORef (asDialogMode st)
    b <- assertEq "Ctrl+T, Ctrl+R and Ctrl+E open italic, color and emoji" True
        (and (zipWith isInfixOf ["Italic", "Color", "Emoji"] dialogs'))
    pure (a && b)

-- | Click the first character of @needle@ where the dialog of @lns@ draws it.
clickText :: AppState -> [String] -> String -> IO ()
clickText st lns needle = do
    lay <- readIORef (asLayout st)
    off <- readIORef (asDialogScroll st)
    let view = dialogView lay lns off
        (r0, c0, _, _) = dvBox view
        rows = map snd (dvRows view)
        at line = findIndex (needle `isPrefixOf`) (tails line)
    mapM_ (\(i, col) -> handleEvent st (KeyMouseLeft (r0 + 1 + i - dvOffset view) (c0 + 2 + col)))
        (take 1 [ (i, col) | (i, l) <- zip [0 ..] rows, Just col <- [at l] ])

testEmojiMouse :: IO Bool
testEmojiMouse = do
    st <- mkTestState
    _ <- session st "Ann" Local
    typeDraft st "x"
    handleEvent st KeyCtrlE
    let picker cat page = emojiPickerOverlayLines "" cat page
    clickText st (picker 0 0) "[Animals]"
    a <- assertEq "a click chooses a category" 2 =<< readIORef (asEmojiCategory st)
    clickText st (picker 2 0) "[Right >]"
    b <- assertEq "a click turns the page" 1 =<< readIORef (asEmojiPage st)
    clickText st (picker 2 1) "[< Left]"
    clickText st (picker 2 0) "[A "
    c <- assertEq "a click on an emoji inserts it" (True, True)
        =<< ((,) <$> ((> 1) . length <$> readIORef (asInputBuf st))
                 <*> (null . maybe "" show <$> readIORef (asDialogMode st)))
    handleEvent st KeyCtrlE
    clickText st (picker 0 0) "[ Close ]"
    d <- assertEq "a click closes the picker" True
        . null . maybe "" show =<< readIORef (asDialogMode st)
    pure (and [a, b, c, d])

testFullViewMouse :: IO Bool
testFullViewMouse = do
    st <- mkTestState
    saved <- newIORef False
    let view = DlgFull (FullView "f" (\_ _ -> ["link", "S save  Esc close"]) [('s', writeIORef saved True)])
    writeIORef (asDialogMode st) (Just view)
    handleEvent st (KeyMouseLeft 2 2)
    a <- assertEq "a click on a key hint of a full view presses it" True =<< readIORef saved
    handleEvent st (KeyMouseLeft 2 12)
    b <- assertEq "and Esc close closes it" True . null . maybe "" show =<< readIORef (asDialogMode st)
    pure (a && b)

testHelpMenu :: IO Bool
testHelpMenu = do
    a <- assertEq "F1 has the four items of the contract"
        ["Getting Started", "Keyboard and Mouse Controls", "Troubleshooting", "About"] (menuTabItems MenuHelp)
    opened <- forM [CmdShowGettingStarted, CmdShowTroubleshooting] $ \cmd -> do
        st <- mkTestState
        runRuntimeCommand st cmd
        maybe "" show <$> readIORef (asDialogMode st)
    b <- assertEq "they open their texts"
        ["DlgGuide \"Getting Started\"", "DlgGuide \"Troubleshooting\""] opened
    pure (a && b)

testIdentityMenu :: IO Bool
testIdentityMenu =
    assertEq "F3 in the contract's order"
        ["My Identity", "Edit Display Name", "Share My Card", "Toggle Key Info", "Lock", "Reset Identity"]
        (take 6 (menuTabItems MenuIdentity))

testMyIdentity :: IO Bool
testMyIdentity = do
    st <- mkTestState
    writeIORef (asFocus st) IdentityPane
    handleEvent st KeyEnter
    a <- assertEq "Enter on the identity panel opens My Identity, not the reset" "DlgModal \"my-identity\""
        . maybe "" show =<< readIORef (asDialogMode st)
    writeIORef (asDialogMode st) Nothing
    before <- toggledKeyInfo st
    pure (a && before)
  where
    toggledKeyInfo st = do
        was <- readIORef (asShowIdentity st)
        runRuntimeCommand st CmdToggleKeyInfo
        now <- readIORef (asShowIdentity st)
        assertEq "Toggle Key Info shows and hides the panel" (not was) now

testNoWeakeningAdvice :: IO Bool
testNoWeakeningAdvice = do
    let text = case (gettingStarted, troubleshooting) of
            (DlgGuide _ a, DlgGuide _ b) -> map toLower (unwords (cardRelayOnlyRefused : a ++ b))
            _ -> "turn off"
    assertEq "no advice to weaken privacy" [] (filter (`isInfixOf` text) ["turn relay-only off", "turn off", "disable"])

testDiagnosticsRetry :: IO Bool
testDiagnosticsRetry = do
    st <- mkTestState
    openDiagnostics st
    labels <- maybe [] actionsOf <$> readIORef (asDialogMode st)
    writeIORef (cfgOffline (asConfig st)) True
    mapM_ (press st "Retry") [()]
    said <- readIORef (asStatusMsg st)
    assertEq "Diagnostics has Retry and Help; offline, Retry tries nothing" (["Refresh", "Retry", "Help"], True)
        (labels, "offline" `isInfixOf` said)
  where
    actionsOf (DlgModal m) = map fst (mdActions m)
    actionsOf _ = []
    press st label () = readIORef (asDialogMode st) >>= \dlg -> case dlg of
        Just (DlgModal m) -> mapM_ id (lookup label (mdActions m))
        _ -> pure ()
