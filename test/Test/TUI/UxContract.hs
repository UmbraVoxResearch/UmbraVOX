-- SPDX-License-Identifier: Apache-2.0
-- | The terminal UX contract (review of v0.7.0, sections 3 and 4): what
-- quitting asks, and the keys every dialog answers.
module Test.TUI.UxContract (runTests) where

import UmbraVox.Edit.Picker (newPicker)
import Control.Monad (forM, when)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.Char (toLower)
import Data.List (findIndex, isInfixOf, isPrefixOf, isSuffixOf, tails)
import qualified Data.Map.Strict as Map

import qualified Test.TUI.EntryPoints as EntryPoints
import Test.TUI.Contacts (Peer(..), addContactRow, mkIdentity, mkPeer, row, storeOf)
import Test.TUI.Sim.Util (addTestSession, mkTestState, typedSecret, usePlaceholderRelay)
import Test.TUI.Screens (reshot, screenLines, shot, textAt)
import Test.Util (assertEq)
import UmbraVox.TUI.Dialog (DialogView(..), dialogView, emojiPickerOverlayLines)
import UmbraVox.TUI.Draft (selectRow, syncComposer)
import UmbraVox.App.DisplayName (displayNameIntro)
import UmbraVox.TUI.Modal (modalLines)
import UmbraVox.TUI.Diagnostics (openDiagnostics)
import UmbraVox.TUI.Guides (gettingStarted, troubleshooting)
import UmbraVox.TUI.Input (handleEvent)
import UmbraVox.TUI.RuntimeCommand (runRuntimeCommand)
import UmbraVox.TUI.RuntimeNetwork (cardRelayOnlyRefused)
import UmbraVox.TUI.Render (sizeWarningLines, smallScreenNow)
import UmbraVox.TUI.Dialog (helpOverlayLines, promptOverlayLines, regenKeyOverlayLines)
import UmbraVox.TUI.EmptyPane (emptyPaneLines)
import UmbraVox.TUI.Contacts.View (nameAfterAccept)
import UmbraVox.TUI.RuntimeRelay (relayRefusedStatus)
import UmbraVox.TUI.RuntimeEvent (RuntimeEvent(..), applyRuntimeEvents)
import UmbraVox.App.Shutdown (networkEpoch, registerSession)
import UmbraVox.Protocol.Handshake (untrustedRefusal)
import UmbraVox.Network.TransportClass (AnyTransport(..), TransportHandle(..))
import UmbraVox.TUI.Types
import qualified Data.ByteString as BS
import UmbraVox.App.Startup (markPersistentContactVerified, syncContactsFromStore)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Pin (Fingerprint(..), shortFingerprint)
import UmbraVox.Identity.Store
import UmbraVox.TUI.BootstrapScreen (openBootstrap)
import UmbraVox.TUI.Composer (waitingForApp)
import UmbraVox.TUI.RuntimeNetwork (startDHTParticipation, stopDHTParticipation)

runTests :: IO Bool
runTests = do
    putStrLn "[ux-contract] quitting, global keys, small terminals"
    and <$> sequence
        [ testNothingToLose, testDraftAsks, testOtherDraftAsks, testLiveAsks, testNotesAsk
        , testLockedNeverAsks, testEnterStays, testQuitKeyEverywhere, testLockKeyEverywhere
        , testSmallWarning, testSmallQuestion, testToolbarKeys, testEmojiMouse, testFullViewMouse
        , testHelpMenu, testIdentityMenu, testMyIdentity, testNoWeakeningAdvice, testDiagnosticsRetry
        , testResizeKeepsDraft, testLockGlyph, testDurableText, testSelectionWithoutColour
        , testNewButton, testTakeRequests, testBootstrapState, testConversationFacts, testRetryOnce
        , testPathLabelChanges, testSmallHelp, testEmptyPane, testToolbarWhole, testOwnPanel
        , testTypedAddressName, testRefusalWords, testRegisteredClearsNotes
        , testKeptContacts, testKeysOnList, testDialogKeys, testResetWords
        , testOfflineMark, testLockHelp
        , EntryPoints.runTests ]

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
       , ("modal", DlgModal (Modal "m" "M" [] [] Nothing (pure ()) Nothing [] []))
       , ("full", DlgFull (FullView "f" (\_ _ -> []) [])) ]

inDialog :: DialogMode -> InputEvent -> IO AppState
inDialog d key = do
    st <- mkTestState
    writeIORef (asDialogMode st) (Just d)
    case d of
        -- A passphrase has its own field.
        DlgPassphrase _ _ -> handleEvent st (KeyPaste "secret")
        _ -> writeIORef (asDialogBuf st) "secret"
    handleEvent st key
    pure st

testQuitKeyEverywhere :: IO Bool
testQuitKeyEverywhere = do
    left <- forM [ (n, d, k) | (n, d) <- dialogs, k <- [KeyCtrlQ, KeyCtrlD] ] $ \(name, d, k) -> do
        st <- inDialog d k
        up <- running st
        buf <- (++) <$> readIORef (asDialogBuf st) <*> typedSecret st
        pure [ name | up || buf /= "" ]
    assertEq "Ctrl+Q and Ctrl+D quit from every dialog and clear what was typed" [] (concat left)

testLockKeyEverywhere :: IO Bool
testLockKeyEverywhere = do
    left <- forM dialogs $ \(name, d) -> do
        st <- inDialog d KeyCtrlL
        -- Without a saved identity, as here, the question comes first.
        asks <- maybe False isCoverQuestion <$> readIORef (asDialogMode st)
        buf <- (++) <$> readIORef (asDialogBuf st) <*> typedSecret st
        pure [ name | not asks || buf /= "" ]
    assertEq "Ctrl+L asks to cover from every dialog and clears what was typed" [] (concat left)

isCoverQuestion :: DialogMode -> Bool
isCoverQuestion (DlgModal m) = mdTitle m == "Lock screen"
isCoverQuestion _ = False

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
    a <- assertEq "Ctrl+X without a selection changes nothing" "x" =<< readIORef (asInputBuf st)
    -- With a word at the cursor the format keys act on it, so none is there.
    typeDraft st " "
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
    let picker cat page = emojiPickerOverlayLines newPicker "" cat page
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
        ["My Identity", "Edit Display Name", "Share My Card", "Toggle Key Info", "Lock screen", "Reset Identity"]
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

testResizeKeepsDraft :: IO Bool
testResizeKeepsDraft = do
    st <- mkTestState
    _ <- session st "Ann" Local
    typeDraft st "half a sentence"
    writeIORef (asSelectionStart st) (Just 2)
    mapM_ (writeIORef (asTermSize st)) [(20, 60), (43, 132), (24, 80)]
    _ <- shot st (20, 60)
    _ <- shot st (24, 80)
    now <- (,) <$> readIORef (asInputBuf st) <*> readIORef (asSelectionStart st)
    assertEq "a resize keeps the draft and the selection" ("half a sentence", Just 2) now

-- | The lock glyph marks Private Notes only, never a verified contact.
testLockGlyph :: IO Bool
testLockGlyph =
    assertEq "only the local notes carry the lock" [False, False, True]
        (map (('\x1F512' `elem`) . statusTag) [Online, Offline, Local])

testDurableText :: IO Bool
testDurableText = do
    let text = unwords displayNameIntro
    assertEq "the first start says what is kept and what is not" (True, True, True)
        ( "identity and contacts are kept encrypted" `isInfixOf` text
        , "Messages are not kept." `isInfixOf` text, "No account or registration" `isInfixOf` text )

testSelectionWithoutColour :: IO Bool
testSelectionWithoutColour = do
    st <- mkTestState
    _ <- session st "Ann" Local
    sc <- shot st (24, 80)
    let marked = any (('\x25B8' `elem`) . (\r -> textAt sc r 1 80)) [1 .. 24]
        button = modalLines (Modal
            { mdId = "m", mdTitle = "M", mdBody = [], mdActions = [("Go", pure ())]
            , mdSelected = Just 1, mdClose = pure (), mdEdit = Nothing, mdJoined = [], mdRows = [] })
    assertEq "the selected row and button are marked by shape" (True, True)
        (marked, any ("*[ Go ]*" `isInfixOf`) button)

-- | The dialog's words and buttons.
shown :: AppState -> IO (String, [(String, IO ())])
shown st = do
    dlg <- readIORef (asDialogMode st)
    pure $ case dlg of
        Just (DlgModal m) -> (unlines (mdBody m), mdActions m)
        _ -> ("", [])

tap :: AppState -> String -> IO ()
tap st label = shown st >>= \(_, actions) -> maybe (pure ()) id (lookup label actions)

testNewButton :: IO Bool
testNewButton = do
    st <- mkTestState
    sc <- shot st (24, 80)
    let found = [ (r, c) | r <- [1 .. 24], c <- [1 .. 74], textAt sc r c (c + 6) == "[ New ]" ]
    mapM_ (\(r, c) -> handleEvent st (KeyMouseLeft r (c + 2))) (take 1 found)
    dlg <- readIORef (asDialogMode st)
    assertEq "a click on New opens New Conversation" (Just "New Conversation")
        (case dlg of Just (DlgModal m) -> Just (mdTitle m); _ -> Nothing)

testTakeRequests :: IO Bool
testTakeRequests = do
    st <- pSt <$> mkPeer "ux-share"
    usePlaceholderRelay (asConfig st)
    runRuntimeCommand st CmdShowContactCard
    let view = do
            (body, actions) <- shown st
            policy <- readIORef (cfgRequestPolicy (asConfig st))
            pure (policy, "Requests are CARD" `isInfixOf` body, "Requests are NONE" `isInfixOf` body
                 , filter (`elem` ["Take requests", "Stop requests"]) (map fst actions))
    none <- view
    tap st "Take requests"
    card <- view
    tap st "Stop requests"
    again <- view
    let off = (RequestsNone, False, True, ["Take requests"])
    assertEq "Take requests and Stop requests: policy, sentence and button together"
        (off, (RequestsCard, True, False, ["Stop requests"]), off) (none, card, again)

testBootstrapState :: IO Bool
testBootstrapState = do
    st <- pSt <$> mkPeer "ux-boot"
    let cfg = asConfig st
        says what = openBootstrap st >> (isInfixOf what . fst <$> shown st)
    off <- says "Discovery is off"
    writeIORef (cfgWantDHT cfg) True
    writeIORef (cfgDHTEnabled cfg) True
    unavailable <- says "Internet discovery: Unavailable: "
    _ <- startDHTParticipation st
    joining <- says "Internet discovery: Joining: "
    stopDHTParticipation st
    -- "Joined: " needs a second node; the screen prints the same state text.
    assertEq "the discovery state is a word: off, unavailable, joining" (True, True, True)
        (off, unavailable, joining)

testConversationFacts :: IO Bool
testConversationFacts = do
    me <- mkPeer "ux-facts"
    let st = pSt me
        cfg = asConfig st
    people <- forM [(v, c) | v <- [False, True], c <- [False, True]] $ \(verified, connected) -> do
        them@(_, fp@(Fingerprint fpb)) <- mkIdentity
        addContactRow me (row them Nothing ContactAccepted) { scCapability = BS.replicate 32 4 }
        when verified $ markPersistentContactVerified cfg fp True >>= either (ioError . userError . show) pure
        when connected $ do
            sid <- session st "peer" Online
            modifyIORef' (cfgSessionPeers cfg) (Map.insert sid fpb)
        pure (fp, (if verified then " verified" else " unverified") ++ (if connected then ", connected" else ""))
    waits@(_, waitFp) <- mkIdentity
    addContactRow me (row waits Nothing ContactAccepted)
    runRuntimeCommand st CmdOpenNewConversation
    body <- lines . fst <$> shown st
    let endsAs (fp, facts) = any (\l -> (shortFingerprint fp ++ facts) `isSuffixOf` l) body
    assertEq "verified and connected are separate facts; an unconfirmed contact waits" (True, True)
        (all endsAs people, endsAs (waitFp, " " ++ waitingForApp))

testRetryOnce :: IO Bool
testRetryOnce = do
    me <- mkPeer "ux-retry"
    let st = pSt me
        cfg = asConfig st
    asked' <- mkIdentity
    addContactRow me (row asked' Nothing ContactPending) { scCardToken = BS.empty }
    talk@(_, Fingerprint talkFp) <- mkIdentity
    addContactRow me (row talk Nothing ContactAccepted)
    sid <- session st "peer" Offline
    modifyIORef' (cfgSessionPeers cfg) (Map.insert sid talkFp)
    never <- mkIdentity
    addContactRow me (row never Nothing ContactAccepted)
    (badIk, _) <- mkIdentity
    store <- storeOf me
    _ <- identityStoreBlock store (BlockedKey (ikEd25519Public badIk) (ikX25519Public badIk))
    syncContactsFromStore cfg store
    writeIORef (cfgRelayOnly cfg) True
    openDiagnostics st
    tap st "Retry"
    said <- readIORef (asStatusMsg st)
    relayOnly <- readIORef (cfgRelayOnly cfg)
    assertEq "Retry tries the request and the conversation once each, relay-only stays on" (True, True)
        ("Retry: 2 contact(s) tried" `isInfixOf` said, relayOnly)

-- | A transport that only says what it is.
newtype Named = Named String

instance TransportHandle Named where
    thSend _ _ = pure ()
    thRecv _ _ = pure BS.empty
    thClose _ = pure ()
    thInfo (Named n) = n

screenText :: (Int, Int) -> AppState -> IO String
screenText size st = unwords . screenLines size <$> shot st size

testPathLabelChanges :: IO Bool
testPathLabelChanges = do
    st <- mkTestState
    sid <- session st "Ann" Online
    let over n = modifyIORef' (cfgSessions (asConfig st))
            (Map.adjust (\si -> si { siTransport = Just (AnyTransport (Named n)) }) sid)
    over "tcp:127.0.0.1:1"
    before <- screenText (24, 100) st
    over "relay:r.example:7"
    -- The next tick, not a fresh screen.
    after <- unwords . screenLines (24, 100) <$> reshot st (24, 100)
    assertEq "the separator follows the transport of the selected chat" (True, True)
        ("[direct]" `isInfixOf` before, "[1 helper]" `isInfixOf` after)

testSmallHelp :: IO Bool
testSmallHelp = do
    st <- mkTestState
    _ <- session st "Ann" Local
    typeDraft st "half"
    writeIORef (asTermSize st) (18, 60)
    notice <- unwords <$> smallScreenNow st 60 18
    a <- assertEq "the notice offers Help and says the draft is kept" (True, True)
        ("F1 help" `isInfixOf` notice, "draft is kept" `isInfixOf` notice)
    handleEvent st KeyF1
    helpText <- unwords <$> smallScreenNow st 60 18
    handleEvent st KeyEnter
    chosen <- readIORef (asDialogMode st)
    b <- assertEq "F1 shows short help; no unseen entry can be chosen" (True, True)
        ("80x24" `isInfixOf` helpText && "Esc close" `isInfixOf` helpText, chosen == Nothing)
    handleEvent st KeyEscape
    again <- unwords <$> smallScreenNow st 60 18
    c <- assertEq "Esc closes it; the draft is there" (True, "half")
        . (,) ("F1 help" `isInfixOf` again) =<< readIORef (asInputBuf st)
    pure (and [a, b, c])

testEmptyPane :: IO Bool
testEmptyPane = do
    st <- mkTestState
    let pane = screenText (24, 80) st
    none <- pane
    a <- assertEq "no contacts: the two actions" (True, True, False)
        ("Invite someone" `isInfixOf` none, "I have an invitation or entry code" `isInfixOf` none
        , "Locking" `isInfixOf` none)
    me <- mkPeer "empty-pane"
    dana@(_, fp) <- mkIdentity
    addContactRow me (row dana (Just "Dana") ContactAccepted)
    let mine = asConfig (pSt me)
    start <- screenText (24, 80) (pSt me)
    writeIORef (cfgLockClosed mine) True
    locked <- screenText (24, 80) (pSt me)
    writeIORef (cfgUnreachable mine) (Just fp)
    gone <- screenText (24, 80) (pSt me)
    b <- assertEq "after a start" (True, True, False, True)
        ("No open chats." `isInfixOf` start, "Press Ctrl+N" `isInfixOf` start, "Locking" `isInfixOf` start
        , "Your contacts are kept: Dana" `isInfixOf` start)
    c <- assertEq "after a lock that closed chats" (True, True, True)
        ( "Locking closed them." `isInfixOf` locked, "Messages were not saved." `isInfixOf` locked
        , "Your contacts are kept: Dana" `isInfixOf` locked )
    d <- assertEq "unreachable: who, why, what to do" (True, True, True)
        ( ("Dana (" ++ shortFingerprint fp ++ ") cannot be reached.") `isInfixOf` gone
        , "Update addresses" `isInfixOf` gone, "in person" `isInfixOf` gone )
    _ <- session st "Ann" Local
    open <- pane
    e <- assertEq "with a chat open the pane is the chat's" False ("No open chats" `isInfixOf` open)
    pure (and [a, b, c, d, e])

testToolbarWhole :: IO Bool
testToolbarWhole = do
    st <- mkTestState
    text <- screenText (24, 80) st
    assertEq "no toolbar button is cut at 80x24" [True, True, True, True]
        (map (`isInfixOf` text) ["[ New ]", "[ Rename ]", "[Browse]", "[Verify]"])

testOwnPanel :: IO Bool
testOwnPanel = do
    st <- mkTestState
    writeIORef (cfgIdentity (asConfig st)) . Just . fst =<< mkIdentity
    writeIORef (cfgDisplayName (asConfig st)) "Robin"
    text <- screenText (43, 132) st
    a <- assertEq "own name and fingerprint, no number" (True, True, False)
        ("Your name: Robin" `isInfixOf` text, "Your fingerprint:" `isInfixOf` text
        , "safety number" `isInfixOf` text)
    c <- assertEq "no per-key columns in the panel" (False, False)
        ("X25519:" `isInfixOf` text, "Ed25519:" `isInfixOf` text)
    writeIORef (cfgDisplayName (asConfig st)) (replicate 40 'n')
    long <- screenText (24, 80) st
    b <- assertEq "a long name is cut with a mark" True ("nn\x2026" `isInfixOf` long)
    pure (and [a, b, c])

testTypedAddressName :: IO Bool
testTypedAddressName = do
    let title = "Connect by address"
    assertEq "a typed address says no name goes with it" True
        (nameAfterAccept `elem` promptOverlayLines title "")

testRefusalWords :: IO Bool
testRefusalWords = do
    let said = relayRefusedStatus (show (userError untrustedRefusal))
    a <- assertEq "our own refusal is not shown as an error" (True, False, True)
        ( "(blocked or not allowed)" `isInfixOf` said, "user error" `isInfixOf` said
        , "handshake timeout" `isInfixOf` relayRefusedStatus "handshake timeout" )
    st <- mkTestState
    applyRuntimeEvents st [EventSetStatus said]
    drawn <- screenText (24, 80) st
    b <- assertEq "80x24 does not cut what happened" True ("Refused a connection: no chat" `isInfixOf` drawn)
    pure (a && b)

-- | A registered session ends the empty-pane notes; a refused one does not.
testRegisteredClearsNotes :: IO Bool
testRegisteredClearsNotes = do
    st <- mkTestState
    let cfg = asConfig st
    sid <- session st "Ann" Local
    si <- maybe (fail "no session") pure . Map.lookup sid =<< readIORef (cfgSessions cfg)
    (_, fp) <- mkIdentity
    writeIORef (cfgLockClosed cfg) True
    writeIORef (cfgUnreachable cfg) (Just fp)
    g <- networkEpoch cfg
    let notes = (,) <$> readIORef (cfgLockClosed cfg) <*> readIORef (cfgUnreachable cfg)
    taken <- registerSession cfg g sid si
    old <- registerSession cfg (g - 1) (sid + 1) si
    a <- assertEq "refused registrations keep both" (False, False, (True, Just fp))
        . (,,) taken old =<< notes
    added <- registerSession cfg g (sid + 2) si
    b <- assertEq "a registered session clears both" (True, (False, Nothing)) . (,) added =<< notes
    pure (a && b)

-- | At most five names, then how many more.
testKeptContacts :: IO Bool
testKeptContacts = do
    me <- mkPeer "kept-many"
    mapM_ (\n -> mkIdentity >>= \them -> addContactRow me (row them (Just n) ContactAccepted))
        ["Ann", "Ben", "Cat", "Dan", "Eve", "Fay", "Gus"]
    said <- emptyPaneLines (asConfig (pSt me))
    let kept = concat (filter ("Your contacts are kept: " `isPrefixOf`) said)
    assertEq "five names and the rest counted" (True, 4)
        ("and 2 more" `isSuffixOf` kept, length (filter (== ',') kept))

-- | An unverified contact stays marked once its connection has ended
-- (usability session 3): in the list and on the separator.
testOfflineMark :: IO Bool
testOfflineMark = do
    me <- mkPeer "offline-mark"
    them <- mkIdentity
    let st = pSt me
        cfg = asConfig st
        Fingerprint fpb = snd them
        marks t = ("[?] Dana" `isInfixOf` t, "Dana [UNVERIFIED]" `isInfixOf` t)
    addContactRow me (row them (Just "Dana") ContactAccepted)
    sid <- session st "relay 10.77.1.20:7" Offline
    modifyIORef' (cfgSessionPeers cfg) (Map.insert sid fpb)
    a <- assertEq "offline and unverified: marked" (True, True) . marks =<< screenText (40, 132) st
    store <- storeOf me
    markPersistentContactVerified cfg (snd them) True >>= either (ioError . userError . show) pure
    syncContactsFromStore cfg store
    after <- screenText (40, 132) st
    b <- assertEq "offline and verified: named, not marked" (True, (False, False))
        ("Dana" `isInfixOf` after, marks after)
    other <- mkTestState
    _ <- session other "Stranger" Offline
    c <- assertEq "an ended chat with nobody known is marked" True . ("[?] Stranger" `isInfixOf`)
        =<< screenText (40, 132) other
    notes <- mkTestState
    _ <- session notes "Private Notes" Local
    d <- assertEq "Private Notes are not marked" False . ("[?]" `isInfixOf`) =<< screenText (40, 132) notes
    pure (and [a, b, c, d])

testLockHelp :: IO Bool
testLockHelp = assertEq "the help says what a lock ends" True
    ("chats and Private Notes are lost, contacts are kept" `isInfixOf` unwords (words (unlines helpOverlayLines)))

-- | A key typed for a message while the chat list has the keyboard.
testKeysOnList :: IO Bool
testKeysOnList = do
    st <- mkTestState
    _ <- session st "Ann" Online
    _ <- syncComposer st
    writeIORef (asFocus st) ContactPane
    handleEvent st (KeyChar 'h')
    said <- readIORef (asStatusMsg st)
    buf <- readIORef (asInputBuf st)
    assertEq "said, and nothing is inserted" ("Press Tab to write a message", "")
        (said, buf)

-- | A dialog opens with nothing selected; its border says the keys.
testDialogKeys :: IO Bool
testDialogKeys = do
    st <- mkTestState
    _ <- session st "Ann" Online
    typeDraft st "half"
    pressQuit st
    text <- screenText (24, 80) st
    assertEq "the keys stand in the dialog's border" True
        ("Tab: choose  Enter: press  Esc: close" `isInfixOf` text)

testResetWords :: IO Bool
testResetWords = do
    said <- unwords <$> regenKeyOverlayLines False
    assertEq "what contacts will see" True
        ("Your contacts will see a different identity and must add you again." `isInfixOf` said)
