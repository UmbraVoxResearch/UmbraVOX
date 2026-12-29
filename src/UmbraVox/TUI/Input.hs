-- SPDX-License-Identifier: Apache-2.0
module UmbraVox.TUI.Input
    ( readKey, readCSI, readSS3, drainSeq, dropTyped
    , eventLoop, handleEvent, inputStep, readPasteWith, pasteSource
    , handleNormal, handleContact, handleChat, handleDialog, handleMouseDrag
    , handleSettingsDlg, handleNewConnDlg, handlePrivacyDlg
    , handleLockedInput
    , closeDialog, scrollDialog, menuTabAtColumn
    , strip'
    ) where

import UmbraVox.TUI.Home (homeClick, homeKey)
import UmbraVox.TUI.ConnectionScreen (clickMark)
import UmbraVox.TUI.SafetyNotice (clickNotice)
import UmbraVox.TUI.PassphraseChange (changeEvent, openChangePassphrase)
import UmbraVox.TUI.FlowView (startEvent)
import UmbraVox.TUI.SecretEntry (secretKey, takeSecret, toggleShow, wipeDialogSecrets)
import UmbraVox.TUI.Cover
import UmbraVox.TUI.LockPrefs (openLockPrefs)
import UmbraVox.TUI.TitleTick (markRead, titleRestore, titleTick, toggleTitleSign)
import UmbraVox.App.Cover (Cover(..), Phase(..))
import UmbraVox.App.StartFlow (Flow, Outcome(..), flStep, isQuestion)
import UmbraVox.Crypto.SecureBytes (SecureBytes, zeroAndFree)
import Control.Concurrent (threadWaitRead)
import Control.Exception (finally)
import GHC.Clock (getMonotonicTime)
import System.Timeout (timeout)
import Data.Maybe (isJust, isNothing, listToMaybe)
import Control.Monad (void, when, unless, mfilter, forM_)
import Data.Bits ((.&.))
import Data.Char (toLower, toUpper, isControl)
import Data.List (findIndex, intercalate, isPrefixOf, dropWhileEnd)
import Data.IORef (IORef, readIORef, writeIORef, modifyIORef')
import qualified Data.Map.Strict as Map
import System.IO (stdin, hReady, hIsTerminalDevice)
import UmbraVox.App.Capabilities (Capability(..), requireCapability)
import UmbraVox.BuildProfile
    ( BuildPluginId(..), buildChasteOnly, pluginEnabled, pluginUnavailableStatus )
import UmbraVox.TUI.Contacts.AddContact (isOldInviteLink, oldInviteRefusal)
import UmbraVox.TUI.IdentityWarning (openPendingWarning, takenDown)
import UmbraVox.TUI.Modal (modalClick, modalKey)
import UmbraVox.TUI.Types
import UmbraVox.TUI.Privacy (privacyCommand, privacyRowKey)
import UmbraVox.TUI.Draft (moveSelection, promptStillHere, selectRow, syncComposer, touched)
import UmbraVox.TUI.Composer (whenComposer)
import UmbraVox.TUI.Render
    (render, lockedView, placedLines, smallScreenNow)
import UmbraVox.TUI.Menu (toggleMenu, handleMenu, openMenu, closeMenu, executeMenuItem)
import UmbraVox.TUI.RuntimeCommand (runRuntimeCommand, wrapSelectionMarkersLink, writeComposer)
import UmbraVox.TUI.Dialog
    ( Overlay(..), overlayBounds, overlayCloseBounds
    , DialogView(..), dialogView, viewRowAt, viewButtonAt, viewFooterAt
    , overlayView, lockBoxLines, lockButtonAtLine
    , SettingsTab(..), settingsTabAt, settingsTabLabels, announcedRelaysOverlayLines
    )
import UmbraVox.TUI.Overlay (overlayOf)
import UmbraVox.TUI.Scrolling (dragScrollbar, dragTick, pressScrollbar, wheelPane)
import UmbraVox.TUI.EmojiPicker
    ( emojiCategories, emojiByCategory, searchEmoji
    , emojiPage, emojiPageCount, selectorKeys
    )
import UmbraVox.TUI.Constants
    ( maxDialogBufLen, fitsComposer, pasteTooLongNote, maxPasteKept
    , fieldTooLongNote, noFieldNote, pasteLostNote, pasteIdleUs, pasteTotalUs )
import UmbraVox.TUI.Actions (addSecureNotes, sendCurrentMessage,
    setStatus, adjustContactScroll)
import UmbraVox.TUI.Reconnect (refreshReconnect)
import UmbraVox.TUI.RuntimeLock (lockApp, resetIdentityKey, tryUnlockSecret)
import UmbraVox.TUI.Layout (dropdownCol, sizeValid)
import qualified UmbraVox.TUI.Layout as Layout
import UmbraVox.TUI.InputBuffer
    ( computeInputBufferLayout, clampInputCursor
    , cursorIndexForLineColumn, ensureCursorVisible, clampInputScroll )
import UmbraVox.Edit.Highlight
import UmbraVox.Edit.Markup (selectedLink)
import UmbraVox.Edit.Picker
import UmbraVox.App.Highlight (saveHighlight)
import UmbraVox.Edit.Line (Line(..), replace)
import UmbraVox.TUI.Editing
import qualified UmbraVox.TUI.InputBuffer as InputBuffer
import UmbraVox.TUI.RichText
    ( computeRichInputLayout, richCursorIndexForLineColumn
    , richEnsureCursorVisible, richClampCursor
    , richMaxScroll
    , richCursorLineIndex, richCursorTextDisplayCol
    )
import qualified UmbraVox.TUI.RichText as RichText
import UmbraVox.Protocol.Encoding (splitOn, parseHostPort)
import UmbraVox.Network.LiveRelay.Protocol (RelayEntry, renderRelayEntry)

data GridRegion = RegionContacts | RegionActions | RegionChat | RegionOverlay
    deriving stock (Eq, Show)

toolbarButtonSpecs :: Bool -> [(String, RuntimeCommand)]
toolbarButtonSpecs _richEnabled =
    [ ("[ Bold ]", CmdInsertBold)
    , ("[ Italic ]", CmdInsertItalic)
    , ("[ Color ]", CmdInsertColor)
    , ("[ Link ]", CmdInsertLink)
    , ("[ Emoji ]", CmdInsertEmoji)
    ]

buttonRowText :: [(String, RuntimeCommand)] -> String
buttonRowText = unwords . map fst

buttonCenterOffset :: Int -> [(String, RuntimeCommand)] -> Int
buttonCenterOffset width specs = max 0 ((width - length (buttonRowText specs)) `div` 2)

buttonAtColumn :: [(String, RuntimeCommand)] -> Int -> Maybe RuntimeCommand
buttonAtColumn specs col0 = go col0 specs
  where
    go _ [] = Nothing
    go c ((label, cmd):rest)
        | c >= 0 && c <= length label - 1 = Just cmd
        | otherwise = go (c - length label - 1) rest

contactsToolbarButtonRows :: Int -> [[(String, RuntimeCommand)]]
contactsToolbarButtonRows width = withCommands commands (Layout.contactsToolbarLabels width)
  where
    commands = [CmdOpenNewConversation, CmdRenameContact, CmdOpenBrowse, CmdOpenVerify]
    withCommands _ [] = []
    withCommands cmds (row : rows) = zip row cmds : withCommands (drop (length row) cmds) rows

contactsToolbarTotalRows :: Int -> Int
contactsToolbarTotalRows width = 1 + length (contactsToolbarButtonRows width)

-- Input handling ----------------------------------------------------------
readKey :: IO InputEvent
readKey = do
    c <- getChar
    case c of
        '\n'   -> pure KeyEnter
        '\r'   -> pure KeyEnter
        '\t'   -> pure KeyTab
        '\DEL' -> pure KeyBackspace
        '\x08' -> pure KeyBackspace
        '\x01' -> pure KeyCtrlA
        '\x03' -> pure KeyCtrlC
        '\x16' -> pure KeyCtrlV
        '\x0E' -> pure KeyCtrlN
        '\x07' -> pure KeyCtrlG
        '\x11' -> pure KeyCtrlQ
        '\x04' -> pure KeyCtrlD
        '\x02' -> pure KeyCtrlB
        '\x0B' -> pure KeyCtrlK
        '\x10' -> pure KeyCtrlP
        '\x0C' -> pure KeyCtrlL
        '\x15' -> pure KeyCtrlU
        '\x14' -> pure KeyCtrlT
        '\x12' -> pure KeyCtrlR
        '\x05' -> pure KeyCtrlE
        '\x18' -> pure KeyCtrlX
        '\ESC' -> do
            ready <- hReady stdin
            if not ready then pure KeyEscape else do
                c2 <- getChar
                case c2 of
                    '[' -> readCSI; 'O' -> readSS3; ']' -> dropReply oscEnds; _ -> pure KeyEscape
        _ -> pure (KeyChar c)

-- | The next byte of a sequence that has begun; 'Nothing' after a pause.  A
-- sequence that never ends (Alt+[ typed by hand) must not stop the loop, which
-- times the cover.  A pause of this program itself is none.
nextByte :: IO (Maybe Char)
nextByte = timeout sequencePauseUs getChar >>= maybe arrived (pure . Just)
  where
    arrived = hReady stdin >>= \r -> if r then Just <$> getChar else pure Nothing

sequencePauseUs :: Int
sequencePauseUs = 300000

withByte :: (Char -> IO InputEvent) -> IO InputEvent
withByte k = nextByte >>= maybe (pure KeyUnknown) k

readCSI :: IO InputEvent
readCSI = withByte $ \c ->
    case c of
        'A' -> pure KeyUp; 'B' -> pure KeyDown
        'C' -> pure KeyRight; 'D' -> pure KeyLeft
        'H' -> pure KeyHome; 'F' -> pure KeyEnd
        'Z' -> pure KeyShiftTab
        '<' -> readMouseCSI
        '?' -> dropReply (\_ x -> x >= '@' && x <= '~')
        '2' -> readCSITwo ""
        '3' -> readDelete
        '5' -> drainTilde >> pure KeyPageUp
        '6' -> drainTilde >> pure KeyPageDown
        '1' -> readCSIExtended
        _ -> drainSeq >> pure KeyUnknown
  where
    drainTilde = hReady stdin >>= \r -> when r (void getChar)
    -- ESC[3~ is Delete; other forms with 3 are not used.
    readDelete = withByte $ \d -> if d == '~' then pure KeyDelete else drainSeq >> pure KeyUnknown

-- | Read a terminal's answer to its end and drop it: it may come long after
-- it was asked for, and must not be taken as typing.  Gives up after a
-- pause (a lone Alt+] is no answer) or 512 characters.  A pause of this
-- program itself, on a busy computer, is none: what has arrived is read on.
dropReply :: (Char -> Char -> Bool) -> IO InputEvent
dropReply ends = go (512 :: Int) ' '
  where
    go 0 _ = pure KeyUnknown
    go n before = timeout 300000 getChar >>= maybe (paused n before)
        (\c -> if ends before c then pure KeyUnknown else go (n - 1) c)
    paused n before = do
        arrived <- hReady stdin
        if arrived then go n before else pure KeyUnknown

-- | An operating system command ends with BEL, or ESC and a backslash.
oscEnds :: Char -> Char -> Bool
oscEnds before c = c == '\a' || (before == '\ESC' && c == '\\')

-- | @ESC[2...@: a bracketed paste begins with @ESC[200~@; other keys of
-- this form (Insert, F9, F10) are not used.
readCSITwo :: String -> IO InputEvent
readCSITwo digits = withByte $ \c ->
    case c of
        '~' | digits == "00" -> maybe KeyPasteLost KeyPaste <$> (pasteSource pasteTotalUs >>= readPasteWith)
            | digits == "01" -> pure KeyPasteEnd
            | otherwise -> pure KeyUnknown
        _ | c >= '0' && c <= '9', length digits < 8 -> readCSITwo (digits ++ [c])
          | otherwise -> drainSeq >> pure KeyUnknown

-- | The pasted text up to @ESC[201~@, at most 'maxPasteKept' characters of
-- it; the rest is read and dropped.  'Nothing' when @next@ gives up before
-- the end mark: no part of such a paste is used.
readPasteWith :: IO (Maybe Char) -> IO (Maybe String)
readPasteWith next = go 0 [] ""
  where
    end = "\ESC[201~"
    go :: Int -> String -> String -> IO (Maybe String)
    go n kept recent = next >>= maybe (pure Nothing) (step n kept recent)
    step n kept recent c = do
        let recent' = take (length end) (c : recent)
            kept' = if n < maxPasteKept + length end then c : kept else kept
        if recent' == reverse end
            then pure (Just (take (min maxPasteKept (n + 1 - length end)) (reverse kept')))
            else go (n + 1) kept' recent'

-- | The characters of one paste: 'Nothing' when it stops for 'pasteIdleUs',
-- or when it has gone on for @total@ microseconds: a paste without an end
-- must not hold up the loop for ever.
pasteSource :: Int -> IO (IO (Maybe Char))
pasteSource total = do
    start <- getMonotonicTime
    pure $ do
        now <- getMonotonicTime
        if now - start > fromIntegral total / 1000000
            then pure Nothing
            else timeout pasteIdleUs getChar

-- | Read a CSI sequence after seeing '2' (shift modifier).
-- ESC[1;2A=Shift+Up, B=Shift+Down, C=Shift+Right, D=Shift+Left,
-- H=Shift+Home, F=Shift+End.  Others are drained.
readCSIShift :: IO InputEvent
readCSIShift = withByte $ \c ->
    case c of
        'A' -> pure KeyShiftUp
        'B' -> pure KeyShiftDown
        'C' -> pure KeyShiftRight
        'D' -> pure KeyShiftLeft
        'H' -> pure KeyShiftHome
        'F' -> pure KeyShiftEnd
        _ -> drainSeq >> pure KeyUnknown

-- | Handle extended CSI sequences like ESC[1x~ for F-keys and ESC[1;Nm for modifiers.
-- F1=ESC[11~, F2=ESC[12~, F3=ESC[13~, F4=ESC[14~, F5=ESC[15~
-- Shift+Arrow/Home/End = ESC[1;2x
readCSIExtended :: IO InputEvent
readCSIExtended = withByte $ \c2 ->
    case c2 of
        -- ESC[1;Nm — modifier sequence
        ';' -> withByte $ \modChar ->
            case modChar of
                '2' -> readCSIShift  -- shift modifier
                '5' -> readWordKey KeyWordLeft KeyWordRight        -- Ctrl
                '6' -> readWordKey KeyShiftWordLeft KeyShiftWordRight  -- Ctrl+Shift
                _   -> drainSeq >> pure KeyUnknown
        '1' -> drainTilde' >> pure KeyF1   -- ESC[11~
        '2' -> drainTilde' >> pure KeyF2   -- ESC[12~
        '3' -> drainTilde' >> pure KeyF3   -- ESC[13~
        '4' -> drainTilde' >> pure KeyF4   -- ESC[14~
        '5' -> drainTilde' >> pure KeyF5   -- ESC[15~
        _   -> drainSeq >> pure KeyUnknown
  where
    drainTilde' = hReady stdin >>= \r -> when r (void getChar)
    readWordKey left right = withByte $ \d -> case d of
        'D' -> pure left
        'C' -> pure right
        _ -> drainSeq >> pure KeyUnknown

readSS3 :: IO InputEvent
readSS3 = withByte $ \c ->
    case c of
        'P' -> pure KeyF1; 'Q' -> pure KeyF2
        'R' -> pure KeyF3; 'S' -> pure KeyF4
        _   -> pure KeyUnknown

drainSeq :: IO ()
drainSeq = hReady stdin >>= \r -> when r (void getChar >> drainSeq)

readMouseCSI :: IO InputEvent
readMouseCSI = do
    readMouseBody ""
  where
    -- A report is some ten characters.
    readMouseBody acc
        | length acc > 32 = pure KeyUnknown
        | otherwise = withByte $ \ch -> do
            let acc' = acc ++ [ch]
            if ch == 'M' || ch == 'm'
                then pure (parseMouseCSI acc')
                else readMouseBody acc'

parseMouseCSI :: String -> InputEvent
parseMouseCSI raw =
    case reverse raw of
        [] -> KeyUnknown
        (term:revBody) ->
            let body = reverse revBody
            in case splitOn ';' body of
                [bS, xS, yS] ->
                    case (reads bS :: [(Int, String)],
                          reads xS :: [(Int, String)],
                          reads yS :: [(Int, String)]) of
                        ([(b, "")], [(x, "")], [(y, "")]) -> mouseEventFromButton term b x y
                        _ -> KeyUnknown
                _ -> KeyUnknown

-- | Mouse event for a terminator byte with its decoded button, column and row numbers.
mouseEventFromButton :: Char -> Int -> Int -> Int -> InputEvent
mouseEventFromButton term b x y =
    let button = b .&. 3
        isWheel = (b .&. 64) /= 0
        isMotion = (b .&. 32) /= 0
        wheelUp = isWheel && button == 0
        wheelDown = isWheel && button == 1
    in if isWheel && term == 'M' && wheelUp
        then KeyMouseScrollUp y x
        else if isWheel && term == 'M' && wheelDown
            then KeyMouseScrollDown y x
            else if term == 'M' && isMotion && button == 0
                then KeyMouseDrag y x
                -- SGR names the released button and marks release by 'm'.
                else if term == 'm' && button == 0 && not isWheel
                    then KeyMouseRelease y x
                    else if term == 'M' && not isWheel && not isMotion && button == 0
                        then KeyMouseLeft y x
                        else if term == 'M' && not isWheel && not isMotion && button == 2
                            then KeyMouseRight y x
                            else KeyIgnored

-- Main event loop ---------------------------------------------------------
uiTickMicros :: Int
uiTickMicros = 250000

eventLoop :: AppState -> IO ()
eventLoop st = runEvents st False `finally` titleRestore st

-- | @lost@: after a paste that did not end, until its end mark or Escape.
-- A key is taken as soon as it arrives; without one the screen is redrawn
-- each tick for what changed in the background.
runEvents :: AppState -> Bool -> IO ()
runEvents st lost = do
    running <- readIORef (asRunning st)
    when running $ do
        ready <- hReady stdin
        lost' <- if ready
            then readKey >>= takeWaiting st (0 :: Int) lost
            else timeout uiTickMicros (threadWaitRead 0)
                >>= \input -> when (isNothing input) (idleTick st) >> pure lost
        readIORef (asRunning st) >>= \r -> when r $ do
            -- After input too: a held key must not put the erase off.
            _ <- coverExpire (coverHooks st) st
            when ready (markRead st)
            render st >> titleTick st >> runEvents st lost'

-- | A tick without input.  The full lock from the cover fires only when
-- really nothing waits: any input cancels it.
idleTick :: AppState -> IO ()
idleTick st = do
    dragTick st
    waits <- hReady stdin
    unless waits $ do
        coverTick (coverHooks st) st
        covered <- coverNow st
        when (isNothing covered) (refreshReconnect st)

coverHooks :: AppState -> Hooks
coverHooks st = Hooks (lockApp st) (tryUnlockSecret st) (runRuntimeCommand st CmdQuit)

-- | Handle @key@ and what else already waits, to redraw once.  The screen is
-- drawn first where input is aimed at it: after a dialog, menu or lock
-- change, and before a click.
takeWaiting :: AppState -> Int -> Bool -> InputEvent -> IO Bool
takeWaiting st n lost key = do
    case key of
        KeyMouseLeft _ _ | n > 0 -> render st
        _ -> pure ()
    before <- shownNow
    lost' <- inputStep st lost key
    running <- readIORef (asRunning st)
    after <- shownNow
    more <- if running && before == after && n < maxWaiting then hReady stdin else pure False
    if more
        then readKey >>= takeWaiting st (n + 1) lost'
        else pure lost'
  where
    shownNow = (,,) <$> readIORef (asDialogMode st) <*> readIORef (asMenuOpen st)
        <*> (fmap (\c -> (cvPhase c, cvPrompt c, cvAsk c)) <$> coverNow st)

-- | A flood of input still leaves room to draw.
maxWaiting :: Int
maxWaiting = 1000

-- | One event, given whether a paste was lost.  What still arrives of a
-- lost paste is dropped: it must not act as keys.  Locking stays possible.
inputStep :: AppState -> Bool -> InputEvent -> IO Bool
inputStep st False KeyPasteLost = do
    coverKey (coverHooks st) st KeyPasteLost
    writeIORef (asStatusMsg st) pasteLostNote
    pure True
inputStep st False key = handleEvent st key >> pure False
inputStep st True KeyEscape = writeIORef (asStatusMsg st) "" >> pure False
inputStep _ True KeyPasteEnd = pure False
inputStep st True KeyCtrlL = handleEvent st KeyCtrlL >> pure True
inputStep _ True _ = pure True

-- | One event of the terminal.  The cover and the locked screen (WF-09)
-- are asked first and take everything.
handleEvent :: AppState -> InputEvent -> IO ()
handleEvent st key = do
    shown <- coverNow st
    case (shown, key) of
        (Just c, _) -> coverInput st c key
        (_, KeyPaste text) -> handlePaste st text
        (_, KeyPasteLost) -> pure ()
        (_, KeyPasteEnd) -> pure ()
        (_, KeyIgnored) -> pure ()
        _ -> unlockedEvent st key
    forgetDialog st

-- | Input on the cover or the locked screen.  A paste goes into an open
-- field or nowhere; on the locked screen a click may press a button.
coverInput :: AppState -> Cover -> InputEvent -> IO ()
coverInput st c key = case key of
    KeyPaste text
        | cvPhase c == Locked, not (cvPrompt c) -> note noFieldNote >> send
        | length text >= maxPasteKept -> note fieldTooLongNote
        | otherwise -> send
    KeyMouseLeft row col | cvPhase c == Locked -> handleLockedClick st c row col
    _ -> send
  where
    send = coverKey (coverHooks st) st key
    note = writeIORef (asStatusMsg st)

-- | What was selected in a dialog, and its field's cursor, go with it.
forgetDialog :: AppState -> IO ()
forgetDialog st = do
    mode <- readIORef (asDialogMode st)
    when (isNothing mode) $ modifyIORef' (asEdit st) $ \u -> u
        { euField = euField emptyEdit
        , euPick = case euPick u of
            Just (PickDialog _ _) -> Nothing
            other -> other }

-- | 'handleEvent' while unlocked.  Below 80x24, F1 shows and closes a
-- short help (A4b); while it shows, no unseen menu entry can be chosen.
unlockedEvent :: AppState -> InputEvent -> IO ()
unlockedEvent st key = do
    small <- smallTerm st
    menu <- readIORef (asMenuOpen st)
    quitting <- maybe False isQuitDialog <$> readIORef (asDialogMode st)
    let helping = small && menu == Just MenuHelp
    case key of
        KeyF1 | small, not quitting -> writeIORef (asMenuOpen st) (if helping then Nothing else Just MenuHelp)
        KeyEscape | helping, not quitting -> writeIORef (asMenuOpen st) Nothing
        KeyMouseLeft _ _ -> route st key
        _ | helping, not quitting -> do
                -- Lock and quit still work; anything else waits.
                when (key `elem` [KeyCtrlL, KeyCtrlQ, KeyCtrlD]) $ do
                    writeIORef (asMenuOpen st) Nothing
                    route st key
          | otherwise -> route st key

route :: AppState -> InputEvent -> IO ()
route st key = do
    menu <- readIORef (asMenuOpen st)
    used <- if isNothing menu then editingKey st (handleEvent st) key else pure False
    unless used (routeKey st key)

routeKey :: AppState -> InputEvent -> IO ()
routeKey st key =
    case key of
        KeyMouseLeft row col -> handleClick st row col
        KeyMouseDrag row col -> handleMouseDrag st row col
        KeyMouseRelease _ _ -> writeIORef (asDrag st) Nothing >> releasePointer st
        KeyMouseScrollUp row col -> do
            dlg <- readIORef (asDialogMode st)
            case dlg of
                Just _ -> scrollDialog st (-3)
                Nothing -> wheelPane st row col (-3)
        KeyMouseScrollDown row col -> do
            dlg <- readIORef (asDialogMode st)
            case dlg of
                Just _ -> scrollDialog st 3
                Nothing -> wheelPane st row col 3
        _ -> do
            dlg <- readIORef (asDialogMode st)
            small <- smallTerm st
            case dlg of
                Just d | small, isQuitDialog d -> handleSmallQuit st d key
                Just _  -> handleDialog st key
                Nothing -> do
                    mOpen <- readIORef (asMenuOpen st)
                    case mOpen of
                        Just _  -> handleMenu st key
                        Nothing -> handleNormal st key

smallTerm :: AppState -> IO Bool
smallTerm st = not . uncurry sizeValid <$> readIORef (asTermSize st)

-- | Below 80x24 the quit question is two lines of text: Q quits, Esc stays.
-- No other key can choose the button that is not drawn.
handleSmallQuit :: AppState -> DialogMode -> InputEvent -> IO ()
handleSmallQuit st (DlgModal m) key = case key of
    KeyChar c | toLower c == 'q' -> mapM_ snd (mdActions m)
    KeyEscape -> closeDialog st
    _ -> pure ()
handleSmallQuit _ _ _ = pure ()

-- | A click: on a full view or a small terminal, on a key hint of its text.
handleClick :: AppState -> Int -> Int -> IO ()
handleClick st row col = do
    (rows, cols) <- readIORef (asTermSize st)
    dlg <- readIORef (asDialogMode st)
    case dlg of
        Just (DlgFull view) -> clickHint st row col (zip3 [1 ..] (repeat 1) (fvDraw view rows cols))
        _ | not (sizeValid rows cols) ->
                smallScreenNow st cols rows >>= clickHint st row col . placedLines rows cols
          | otherwise -> handleMouseClick st row col

-- | Press the key named by the hint under the pointer.
clickHint :: AppState -> Int -> Int -> [(Int, Int, String)] -> IO ()
clickHint st row col drawn =
    mapM_ (handleEvent st) (take 1 [ key | (r, c, line) <- drawn, r == row
                                   , Just key <- [hintAt (col - c) line >>= hintKey] ])

-- | The part of a hint line under column @at@: parts are separated by two
-- spaces or a comma.
hintAt :: Int -> String -> Maybe String
hintAt at = go 0 ""
  where
    go start part rest = case rest of
        ',' : ' ' : more -> pick start part 2 more
        ' ' : ' ' : more -> pick start part 2 more
        c : more -> go start (c : part) more
        [] -> found start part
    pick start part gap more
        | Just hit <- found start part = Just hit
        | otherwise = go (start + length part + gap) "" more
    found start part
        | at >= start && at < start + length part = Just (reverse part)
        | otherwise = Nothing

-- | The key a hint names: "Esc ...", "Ctrl+Q ..." or one capital letter.
hintKey :: String -> Maybe InputEvent
hintKey part = case words part of
    "Esc" : _ -> Just KeyEscape
    "Ctrl+Q" : _ -> Just KeyCtrlQ
    "F1" : _ -> Just KeyF1
    [c] : _ : _ | c >= 'A' && c <= 'Z' -> Just (KeyChar (toLower c))
    _ -> Nothing

-- | Read away what was typed and not yet handled: keys typed before a
-- y/N question is drawn do not answer it.
dropTyped :: IO ()
dropTyped = hIsTerminalDevice stdin >>= \terminal -> when terminal go
  where
    go = hReady stdin >>= \ready -> when ready (readKey >> go)

-- | A key, paste or click on an open passphrase flow.
flowKey :: AppState -> IORef Flow -> InputEvent -> IO ()
flowKey st ref key = do
    flow <- readIORef ref
    lay <- readIORef (asLayout st)
    ov <- overlayOf st (DlgFlow (flStep flow) ref)
    forM_ (ov >>= \o -> startEvent lay o flow key) $ \event -> do
        outcome <- changeEvent st ref event
        if outcome == Quit then closeDialog st else do
            after <- flStep <$> readIORef ref
            when (outcome == Going && after /= flStep flow && isQuestion after) dropTyped

-- | A paste is text, never keys: it goes whole into the message box or a
-- text field, or nowhere.  It never presses Enter, Tab or a shortcut.
handlePaste :: AppState -> String -> IO ()
handlePaste st raw = readIORef (asDialogMode st) >>= \dlg -> case dlg of
    Just (DlgFlow _ ref) -> flowKey st ref (KeyPaste raw)
    Just (DlgPassphrase _ _)
        | length raw >= maxPasteKept -> writeIORef (asStatusMsg st) fieldTooLongNote
        | otherwise -> secretKey st (KeyPaste raw)
    _ -> pasteElsewhere st raw

pasteElsewhere :: AppState -> String -> IO ()
pasteElsewhere st raw = readIORef (asDialogMode st) >>= \case
    Just (DlgModal m) | Just typed <- mdEdit m -> typed (Pasted raw)
    _ -> pasteToTarget st raw

pasteToTarget :: AppState -> String -> IO ()
pasteToTarget st raw = do
    target <- pasteTarget st
    case target of
        Nothing -> note noFieldNote
        Just field
            | length raw >= maxPasteKept -> note (maybe pasteTooLongNote (const fieldTooLongNote) field)
            | otherwise -> maybe (pasteIntoComposer st raw) (pasteIntoField st raw) field
  where
    note = writeIORef (asStatusMsg st)

-- | Where a paste goes now: nowhere, the message box (@Just Nothing@) or a
-- text field.
pasteTarget :: AppState -> IO (Maybe (Maybe (IORef String)))
pasteTarget st = do
    locked <- readIORef (cfgLocked (asConfig st))
    dlg <- readIORef (asDialogMode st)
    maybe (boxTarget st locked) (dialogTarget st locked) dlg

dialogTarget :: AppState -> Bool -> DialogMode -> IO (Maybe (Maybe (IORef String)))
dialogTarget _ True _ = pure Nothing
dialogTarget st _ (DlgPrompt _ _) = pure (Just (Just (asDialogBuf st)))
dialogTarget st _ DlgInsertLink = fmap Just <$> linkField st
dialogTarget _ _ _ = pure Nothing

boxTarget :: AppState -> Bool -> IO (Maybe (Maybe (IORef String)))
boxTarget st locked = do
    menu <- readIORef (asMenuOpen st)
    focus <- readIORef (asFocus st)
    pure (if not locked && isNothing menu && focus == ChatPane then Just Nothing else Nothing)

-- | The selected field of the Insert Link dialog, if a field is selected.
linkField :: AppState -> IO (Maybe (IORef String))
linkField st = do
    focus <- readIORef (asLinkFocus st)
    pure (lookup focus [(0, asLinkText st), (1, asLinkUrl st)])

-- | Line breaks and tabs are removed (a wrapped link is one link); the user
-- presses Enter.  The note never shows the text: it may be a passphrase.
pasteIntoField :: AppState -> String -> IORef String -> IO ()
pasteIntoField st raw ref = pasteField st ref (filter (`notElem` ("\r\n\t" :: String)) raw)

-- | A line break would send half a text: breaks and other control
-- characters become spaces, and those at the end are left out.
pasteIntoComposer :: AppState -> String -> IO ()
pasteIntoComposer st raw = whenComposer st $ do
    l <- composerLine st
    let (text, changed) = pasteText raw
        new = replace text l
    if not (fitsComposer (lnText l) (lnText new))
        then writeIORef (asStatusMsg st) pasteTooLongNote
        else do
            composerReplace st text l
            when changed $
                writeIORef (asStatusMsg st) "Pasted: line breaks and tabs became spaces."

-- | A paste as one line, and whether anything in it was changed.
pasteText :: String -> (String, Bool)
pasteText raw = (map blank whole, any isControl whole)
  where
    whole = dropWhileEnd (`elem` ("\r\n" :: String)) (joinBreaks raw)
    blank c = if isControl c then ' ' else c

joinBreaks :: String -> String
joinBreaks ('\r' : '\n' : more) = '\n' : joinBreaks more
joinBreaks (c : more) = c : joinBreaks more
joinBreaks [] = []

-- Normal key handling -----------------------------------------------------
handleNormal :: AppState -> InputEvent -> IO ()
handleNormal st key = do
    home <- homeKey st key
    unless home (handlePaneKey st key)

handlePaneKey :: AppState -> InputEvent -> IO ()
handlePaneKey st key = do
    focus <- readIORef (asFocus st)
    case key of
        KeyMouseLeft row col -> handleMouseClick st row col
        KeyTab   -> modifyIORef' (asFocus st) (\p -> case p of
            ContactPane  -> ChatPane
            ChatPane     -> IdentityPane
            IdentityPane -> ContactPane)
        KeyCtrlN -> runRuntimeCommand st CmdOpenNewConversation
        KeyCtrlG -> startGroupPrompt st
        KeyCtrlQ -> runRuntimeCommand st CmdQuit
        KeyCtrlD -> runRuntimeCommand st CmdQuit
        KeyF1    -> toggleMenu st MenuHelp
        KeyF2    -> toggleMenu st MenuPrefs
        KeyF3    -> toggleMenu st MenuIdentity
        KeyF4    -> toggleMenu st MenuContacts
        -- The Privacy panel (owner decision 2026-12-17: one key from the
        -- main screen and a status-bar click).
        KeyF5    -> runRuntimeCommand st CmdOpenPrivacy
        KeyCtrlL -> runRuntimeCommand st CmdLock
        KeyCtrlP -> runRuntimeCommand st CmdOpenVerify
        KeyEscape -> do
            dlg <- readIORef (asDialogMode st)
            case dlg of
                Just _  -> closeDialog st
                Nothing -> pure ()
        _ -> case focus of
            ContactPane  -> handleContact st key
            ChatPane     -> handleChat st key
            IdentityPane -> handleIdentity st key

-- | The open dialog as drawn now.
dialogViewNow :: AppState -> Layout -> DialogMode -> IO DialogView
dialogViewNow st lay mode = do
    scroll <- readIORef (asDialogScroll st)
    maybe (dialogView lay [] 0) (\ov -> overlayView lay ov scroll) <$> overlayOf st mode

-- | The number of lines as drawn (wrapped): what scrolling is bounded by.
dialogLineCount :: AppState -> DialogMode -> IO Int
dialogLineCount st mode = do
    lay <- readIORef (asLayout st)
    length . dvRows <$> dialogViewNow st lay mode

dialogLines :: AppState -> DialogMode -> IO [String]
dialogLines st dlg = maybe [] ovLines <$> overlayOf st dlg

dialogRenderedLines :: Layout -> [String] -> [String]
dialogRenderedLines lay rawLines = map snd (dvRows (dialogView lay rawLines 0))

gridRegionsFor :: Layout -> Maybe Rect -> [ (GridRegion, Rect) ]
gridRegionsFor lay mOverlay =
    maybe id (\ov -> ((RegionOverlay, ov):)) mOverlay
        [ (RegionContacts, contactsRect)
        , (RegionActions, actionsRect)
        , (RegionChat, chatRect)
        ]
  where
    (contactsRow0, contactsCol0, contactsW, contactsH) = Layout.contactsPaneBounds lay
    (actionsRow0, actionsCol0, actionsW, _) = Layout.actionsPaneBounds lay
    (chatRow0, chatCol0, chatW, chatH) = Layout.chatPaneBounds lay
    (inputRow0, _, _, inputH) = Layout.inputEntryBounds lay
    -- Keep input hit-testing aligned with rendered compact lower-left box:
    -- 3 content rows + 1 closing border row.
    actionsH = 4
    contactsRect = Rect contactsRow0 (contactsRow0 + contactsH - 1) contactsCol0 (contactsCol0 + contactsW - 1)
    actionsRect = Rect actionsRow0 (actionsRow0 + actionsH - 1) actionsCol0 (actionsCol0 + actionsW - 1)
    -- Include the input box bottom border row (where Send/Clear buttons live)
    chatBottom = max (chatRow0 + chatH - 1) (inputRow0 + inputH)
    chatRect = Rect chatRow0 chatBottom chatCol0 (chatCol0 + chatW - 1)

gridRegionAt :: Layout -> Maybe Rect -> Int -> Int -> Maybe GridRegion
gridRegionAt lay mOverlay row col = go (gridRegionsFor lay mOverlay)
  where
    go [] = Nothing
    go ((k, r):rest)
        | rectContains r row col = Just k
        | otherwise = go rest

dropdownRect :: Layout -> MenuTab -> Rect
dropdownRect lay tab =
    Rect itemStartRow itemEndRow dropCol (dropCol + boxW - 1)
  where
    items = menuTabItems tab
    boxW = menuBoxWidth tab
    dropCol = dropdownCol (lCols lay) tab
    itemStartRow = 3
    itemEndRow = itemStartRow + length items - 1

dropdownRendered :: Layout -> MenuTab -> Bool
dropdownRendered lay tab =
    let items = menuTabItems tab
        boxW = menuBoxWidth tab
        col = dropdownCol (lCols lay) tab
        startRow = 2
    in startRow + length items + 1 < lRows lay && col + boxW <= lCols lay

dropdownItemIndexAt :: Layout -> MenuTab -> Int -> Int -> Maybe Int
dropdownItemIndexAt lay tab row col =
    let Rect r0 r1 c0 c1 = dropdownRect lay tab
        idx = row - r0
        maxIdx = length (menuTabItems tab) - 1
    in if dropdownRendered lay tab
        && row >= r0 && row <= r1
        && col >= c0 && col <= c1
        then Just (max 0 (min maxIdx idx))
        else Nothing

handleMouseClick :: AppState -> Int -> Int -> IO ()
handleMouseClick st row col = do
    lay <- readIORef (asLayout st)
    dlg <- readIORef (asDialogMode st)
    case dlg of
        Just mode -> do
            rawLines <- dialogLines st mode
            view <- dialogViewNow st lay mode
            handleDialogMouseClick st lay mode view rawLines row col
            now <- readIORef (asDialogMode st)
            when (now == Just mode) (pressDialog st row col)
        Nothing -> do
            if row == lRows lay
                -- A click on the status bar opens the Privacy panel.
                then runRuntimeCommand st CmdOpenPrivacy
            else if row == 1
                then handleMenuBarClick st lay col
                else do
                    mOpen <- readIORef (asMenuOpen st)
                    case mOpen of
                        Just tab -> do
                            let mDrop = if dropdownRendered lay tab then Just (dropdownRect lay tab) else Nothing
                                region = gridRegionAt lay mDrop row col
                            case region of
                                Just RegionOverlay -> do
                                    handled <- handleDropdownClick st lay tab row col
                                    unless handled (closeMenu st)
                                _ -> do
                                    closeMenu st
                                    handlePaneClick st lay row col
                        Nothing -> do
                            bar <- pressScrollbar st [ScrollContacts, ScrollChat, ScrollInput] row col
                            if not bar
                                then handlePaneClick st lay row col
                                else when (col > lLeftW lay) (writeIORef (asFocus st) ChatPane)

handleMouseDrag :: AppState -> Int -> Int -> IO ()
handleMouseDrag st row col = do
    menu <- readIORef (asMenuOpen st)
    hidden <- smallTerm st
    bar <- readIORef (asDrag st)
    unless (hidden || isJust menu) $
        if isJust bar then dragScrollbar st row else dragText st row col

handleDialogMouseClick :: AppState -> Layout -> DialogMode -> DialogView -> [String] -> Int -> Int -> IO ()
handleDialogMouseClick _ _ (DlgFull _) _ _ _ _ = pure ()  -- 'handleClick' takes these
handleDialogMouseClick st lay dlg view rawLines row col = do
    let lineCount = length (dvRows view)
    closedByX <- handleOverlayTopClose st lay lineCount row col
    unless closedByX $ do
        sbHandled <- pressScrollbar st [ScrollDialog] row col
        unless sbHandled $ case dlg of
            DlgModal m -> modalClick st (closeDialog st) m view row col
            DlgFlow _ ref -> flowKey st ref (KeyMouseLeft row col)
            _ -> dialogButtonClick st dlg (viewFooterAt view row col)
                    (dialogBodyClick st dlg view rawLines row col)

-- | What the buttons of a dialog's last line do; any other click is the body's.
dialogButtonClick :: AppState -> DialogMode -> Maybe String -> IO () -> IO ()
dialogButtonClick st dlg button body = case button >>= (`lookup` dialogButtons st dlg) of
    Just action -> action
    Nothing -> body

dialogButtons :: AppState -> DialogMode -> [(String, IO ())]
dialogButtons st dlg = own ++ [("close", closeDialog st) | dlg /= DlgExportWarn]
  where
    cancel = ("cancel", closeDialog st)
    own = case dlg of
        DlgNewConn ->
            [ ("private", handleNewConnDlg st (KeyChar '1')), ("single", handleNewConnDlg st (KeyChar '2'))
            , ("group", handleNewConnDlg st (KeyChar '3')), cancel ]
        DlgKeys ->
            [ ("reset identity (r)", runRuntimeCommand st CmdOpenRegenKey)
            , ("export keys", runRuntimeCommand st CmdOpenExportWarn)
            , ("import keys", runRuntimeCommand st CmdOpenImportKey) ]
        DlgAnnouncedRelays ->
            [ ("add selected", addAnnouncedRelay st), ("list again", listAnnouncedRelaysAgain st) ]
        DlgPrompt _ cb -> promptButtons st cb "ok"
        DlgPassphrase _ cb ->
            [ (label, handlePassphraseDlg st KeyEnter cb) | label <- ["unlock", "continue", "ok"] ]
            ++ [ (label, toggleShow st) | label <- ["show", "hide"] ]
            ++ [ ("cancel", closeDialog st) ]
        DlgRegenKey -> [ ("yes, reset", resetIdentityKey st), cancel ]
        DlgExportWarn ->
            [ ("continue export", writeIORef (asDialogMode st) (Just DlgExportKeys)), cancel ]
        DlgInsertLink -> [ ("insert", submitInsertLink st), ("remove link", removeLink st), cancel ]
        DlgBridgeSelect -> [ ("select", handleBridgeSelectDlg st KeyEnter), cancel ]
        DlgBridgeAuth -> [ cancel ]
        _ -> []

promptButtons :: AppState -> (String -> IO ()) -> String -> [(String, IO ())]
promptButtons st cb confirm =
    [ (confirm, submitPrompt st cb)
    , ("cancel", writeIORef (asDialogBuf st) "" >> closeDialog st) ]

-- | A click on a dialog's text.  An option is taken from the unwrapped line,
-- so a click on the continuation of a long entry acts for that entry.
dialogBodyClick :: AppState -> DialogMode -> DialogView -> [String] -> Int -> Int -> IO ()
dialogBodyClick st dlg view rawLines row col =
    case viewRowAt view row col of
        Nothing -> pure ()
        Just (ix, shown) -> do
            let raw = rawLines !! ix
                key = lineOptionKey raw
            case dlg of
                DlgSettings
                    | ix == 0, Just (_, label) <- viewButtonAt view row col -> handleSettingsTabClick st label
                    | otherwise -> mapM_ (handleSettingsDlg st . KeyChar) key
                DlgNewConn -> mapM_ (handleNewConnDlg st . KeyChar) (mfilter (`elem` ['1', '2', '3']) key)
                DlgRegenKey -> toggleIfCheckbox st raw
                DlgExportWarn -> toggleIfCheckbox st raw
                -- Raw lines 1 and 2 are the text and the URL field.
                DlgInsertLink -> when (ix == 1 || ix == 2) (writeIORef (asLinkFocus st) (ix - 1))
                DlgAnnouncedRelays -> clickAnnouncedRelay st shown
                DlgPrivacy -> mapM_ (handlePrivacyDlg st . KeyChar) (privacyRowKey raw)
                DlgEmojiPicker -> mapM_ (clickEmojiPicker st ix . snd) (viewButtonAt view row col)
                DlgBridgeSelect | key == Just '1' -> handleBridgeSelectDlg st KeyEnter
                _ -> pure ()

-- | A button of the emoji picker: a category, a page arrow, an emoji, or
-- the search box (the second line).
clickEmojiPicker :: AppState -> Int -> String -> IO ()
clickEmojiPicker st line label
    | line == 1 = modifyIORef' (asPicker st) (\p -> p { pkSearching = True })
    | Just cat <- lookup label (zip emojiCategories [0 ..]) = openEmojiCategory st cat
    | label == "< Left" = stepEmojiPage st (-1)
    | label == "Right >" = stepEmojiPage st 1
    | (key : ' ' : _) <- label = mapM_ (insertShownEmoji st) (lookup key (zip selectorKeys [0 ..]))
    | otherwise = pure ()

toggleIfCheckbox :: AppState -> String -> IO ()
toggleIfCheckbox st line =
    when (any (`isPrefixOf` dropWhile (== ' ') line) ["[ ]", "[x]"]) (modifyIORef' (asRegenCheckbox st) not)

handleSettingsTabClick :: AppState -> String -> IO ()
handleSettingsTabClick st tabLabel =
    case lookup (map toLower tabLabel) (zip (map (map toLower) settingsTabLabels) [0..]) of
        Just tabIx -> writeIORef (asDialogTab st) tabIx >> writeIORef (asDialogScroll st) 0
        Nothing -> pure ()

handleOverlayTopClose :: AppState -> Layout -> Int -> Int -> Int -> IO Bool
handleOverlayTopClose st lay lineCount row col = do
    let (closeRow, closeStart, closeEnd) = overlayCloseBounds lay lineCount
        hit = row == closeRow && col >= closeStart && col <= closeEnd
    when hit (closeDialog st)
    pure hit

submitPrompt :: AppState -> (String -> IO ()) -> IO ()
submitPrompt st cb = do
    b <- readIORef (asDialogBuf st)
    before <- readIORef (asDialogMode st)
    cb b
    writeIORef (asDialogBuf st) ""
    -- A callback that opened another dialog keeps that dialog; any
    -- other outcome closes the prompt as before.
    after <- readIORef (asDialogMode st)
    case after of
        Just _ | before /= after -> pure ()
        _ -> closeDialog st

lineOptionKey :: String -> Maybe Char
lineOptionKey line =
    case dropWhile (== ' ') line of
        key:'.':_ -> Just (toLower key)
        _ -> Nothing

handleMenuBarClick :: AppState -> Layout -> Int -> IO ()
handleMenuBarClick st lay col = do
    mOpen <- readIORef (asMenuOpen st)
    case menuTabAtColumn (lCols lay) col of
        Just MenuQuit -> closeMenu st >> runRuntimeCommand st CmdQuit
        Just tab ->
            if mOpen == Just tab
                then closeMenu st
                else openMenu st tab
        Nothing -> pure ()

handleDropdownClick :: AppState -> Layout -> MenuTab -> Int -> Int -> IO Bool
handleDropdownClick st lay tab row col = do
    case dropdownItemIndexAt lay tab row col of
        Just idx -> do
            closeMenu st
            executeMenuItem st tab idx
            pure True
        Nothing ->
            pure False

handlePaneClick :: AppState -> Layout -> Int -> Int -> IO ()
handlePaneClick st lay row col = do
    richEnabled <- readIORef (asRichText st)
    let (toolbarRow0, _, _, _) = Layout.inputToolbarBounds lay
    case gridRegionAt lay Nothing row col of
        _ | row == lChatH lay + 2, col > lLeftW lay -> clickMark st
        Just RegionContacts -> handleContactsRegionClick st lay row col
        Just RegionActions -> pure ()  -- actions area is now blank
        Just RegionChat -> handleChatRegionClick st lay richEnabled row col toolbarRow0
        _ -> pure ()

-- | Handle a click inside the contacts region: toolbar buttons, a contact row or the identity panel.
handleContactsRegionClick :: AppState -> Layout -> Int -> Int -> IO ()
handleContactsRegionClick st lay row col = do
    lay' <- readIORef (asLayout st)
    let (contactsRow0, contactsCol0, contactsW, contactsH) = Layout.contactsPaneBounds lay
        contactsBottom = contactsRow0 + contactsH - 1
        identSepRow = contactsBottom + 1
        contentBottom = contactsRow0 + lChatH lay - 1
        leftContentEnd = contactsCol0 + contactsW - 1
        innerW = lLeftW lay' - 2
        tbRows = contactsToolbarTotalRows innerW
        tbStart = contactsRow0 + max 0 (contactsH - tbRows)
    if col <= leftContentEnd && row >= tbStart && row < contactsRow0 + contactsH
        then handleContactsToolbarClick st lay' row col
        else if col <= leftContentEnd && row < tbStart
        then selectContactByRow st (row - contactsRow0)
        else if col <= leftContentEnd && row > identSepRow && row <= contentBottom
            then writeIORef (asFocus st) IdentityPane
            else pure ()

-- | Handle a click inside the chat region: editor toolbar, Send/Clear buttons or cursor placement.
handleChatRegionClick :: AppState -> Layout -> Bool -> Int -> Int -> Int -> IO ()
handleChatRegionClick st lay richEnabled row col toolbarRow0 = do
    writeIORef (asFocus st) ChatPane
    used <- homeClick st lay row col
    notice <- if row == toolbarRow0 + 1 then clickNotice st else pure False
    unless (used || notice) $ if row == toolbarRow0
        then handleToolbarClick st lay richEnabled col
        else do
            -- Check if click is on the bottom border Send/Clear buttons
            let (inputRow0, _, _, inputH) = Layout.inputEntryBounds lay
                rw = lRightW lay
                bottomRow = inputRow0 + inputH  -- the box bottom border row
                -- Buttons: " [Send] [Clear] " on the right side of bottom border
                btns :: String
                btns = " [Send] [Clear] "
                btnsStart = lLeftW lay + rw - length btns
            if row == bottomRow && col >= btnsStart && col < btnsStart + 7
                then runRuntimeCommand st CmdSendCurrentMessage
                else if row == bottomRow && col >= btnsStart + 8 && col < btnsStart + 15
                then runRuntimeCommand st CmdClearInput
                else if row >= inputRow0 then pressComposer st row col
                else pressChat st row col

-- | Handle clicks on the contacts toolbar ([ Browse ] [ Verify ]).
-- The toolbar is in the left pane's first input-area row.
handleContactsToolbarClick :: AppState -> Layout -> Int -> Int -> IO ()
handleContactsToolbarClick st lay row col = do
    let (contactsRow0, contactsCol0, contactsW, contactsH) = Layout.contactsPaneBounds lay
        tbStart = contactsRow0 + max 0 (contactsH - contactsToolbarTotalRows contactsW)
        relRow = row - tbStart
        buttonRows = contactsToolbarButtonRows contactsW
    case drop (relRow - 1) buttonRows of
        rowSpecs:_ | relRow > 0 -> do
            let relCol = col - contactsCol0 - buttonCenterOffset contactsW rowSpecs
            case buttonAtColumn rowSpecs relCol of
                Just cmd -> runRuntimeCommand st cmd
                Nothing -> pure ()
        _ -> pure ()

handleToolbarClick :: AppState -> Layout -> Bool -> Int -> IO ()
handleToolbarClick st lay richEnabled col =
    case toolbarButtonAtColumn richEnabled bodyW (col - toolbarCol0) of
        Just cmd -> runRuntimeCommand st cmd
        Nothing -> pure ()
  where
    (_, toolbarCol0, bodyW, _) = Layout.inputToolbarBounds lay

-- | Compute the centering offset for toolbar buttons within bodyW.
toolbarCenterOffset :: Int -> Int
toolbarCenterOffset bodyW =
    buttonCenterOffset bodyW (toolbarButtonSpecs False)

toolbarButtonAtColumn :: Bool -> Int -> Int -> Maybe RuntimeCommand
toolbarButtonAtColumn richEnabled bodyW relCol =
    let offset = toolbarCenterOffset bodyW
    in buttonAtColumn (toolbarButtonSpecs richEnabled) (relCol - offset)

selectContactByRow :: AppState -> Int -> IO ()
selectContactByRow st rowOffset = do
    sessions <- readIORef (cfgSessions (asConfig st))
    cScroll <- readIORef (asContactScroll st)
    let n = Map.size sessions
        idx = cScroll + rowOffset
    when (idx >= 0 && idx < n) $ do
        selectRow st idx
        _ <- syncComposer st
        writeIORef (asFocus st) ContactPane

menuTabAtColumn :: Int -> Int -> Maybe MenuTab
menuTabAtColumn totalW col =
    go starts tabs
  where
    tabs = [minBound..maxBound] :: [MenuTab]
    labels = map menuTabLabel tabs
    tabsContentW = 1 + sum (map (\l -> length l + 1) labels)
    fillW = max 0 (totalW - tabsContentW - 2)
    starts = scanl (+) (3 + fillW) (map (\l -> length l + 1) labels)
    go [] _ = Nothing
    go _ [] = Nothing
    go (s:ss) (t:ts) =
        let w = length (menuTabLabel t)
        in if col >= s && col < s + w then Just t else go ss ts

-- Contact key handling ----------------------------------------------------

keyboardOnList :: String
keyboardOnList = "Press Tab to write a message"

handleContact :: AppState -> InputEvent -> IO ()
handleContact st key = do
    touched st
    _ <- syncComposer st
    n <- Map.size <$> readIORef (cfgSessions (asConfig st))
    lay <- readIORef (asLayout st)
    let visRows = Layout.contactRows lay
    case key of
        KeyUp    -> do
            moveSelection st (\i -> max 0 (i-1))
            adjustContactScroll st visRows
        KeyDown  -> do
            moveSelection st (\i -> min (max 0 (n-1)) (i+1))
            adjustContactScroll st visRows
        KeyPageUp -> do
            moveSelection st (\i -> max 0 (i - max 1 visRows))
            adjustContactScroll st visRows
        KeyPageDown -> do
            moveSelection st (\i -> min (max 0 (n-1)) (i + max 1 visRows))
            adjustContactScroll st visRows
        KeyEnter -> writeIORef (asFocus st) ChatPane >> writeIORef (asChatScroll st) 0
        -- Typed for a message: nothing is inserted, and it is said.
        KeyChar c | not (isControl c) -> writeIORef (asStatusMsg st) keyboardOnList
        _ -> pure ()
    _ <- syncComposer st
    pure ()

handleIdentity :: AppState -> InputEvent -> IO ()
handleIdentity st key = case key of
    KeyEnter -> runRuntimeCommand st CmdShowMyIdentity
    _        -> pure ()

currentInputLayout :: Layout -> String -> InputBuffer.InputBufferLayout
currentInputLayout lay buf =
    let (_, _, bodyW, entryRows) = Layout.inputEntryBounds lay
    in computeInputBufferLayout bodyW entryRows buf

currentRichInputLayout :: Layout -> String -> RichTextLayout
currentRichInputLayout lay buf =
    let (_, _, bodyW, entryRows) = Layout.inputEntryBounds lay
    in computeRichInputLayout bodyW entryRows buf

type RichTextLayout = RichText.RichInputLayout

handleChat :: AppState -> InputEvent -> IO ()
handleChat st key = do
    lay <- readIORef (asLayout st)
    let ch = lChatH lay
    touched st
    _ <- syncComposer st
    buf <- readIORef (asInputBuf st)
    richEnabled <- readIORef (asRichText st)
    cursor0 <- readIORef (asInputCursor st)
    scroll0 <- readIORef (asInputScroll st)
    let inputLayout = currentInputLayout lay buf
        richLayout = currentRichInputLayout lay buf
        cursor = clampInputCursor buf cursor0
        richCursor0 = richClampCursor richLayout cursor0
        scrollOff = clampInputScroll inputLayout scroll0
        richScrollOff = max 0 (min (richMaxScroll richLayout) scroll0)
    used <- composerKey st key
    unless used $ case key of
        KeyEnter     -> openSelectedLink st >>= \opened -> unless opened $
            whenComposer st (sendCurrentMessage st >> writeIORef (asInputScroll st) 0
                >> writeIORef (asInputCursor st) 0 >> writeIORef (asSelectionStart st) Nothing)
        KeyUp
            | richEnabled && length (RichText.rilWrapped richLayout) > 1
            -> writeIORef (asSelectionStart st) Nothing
                >> moveRichInputCursorVertical st lay buf richCursor0 richScrollOff (-1)
            | not richEnabled && length (InputBuffer.iblRendered inputLayout) > 1
            -> writeIORef (asSelectionStart st) Nothing
                >> moveInputCursorVertical st lay buf cursor scrollOff (-1)
            | otherwise
            -> writeIORef (asSelectionStart st) Nothing >> modifyIORef' (asChatScroll st) (+1)
        KeyDown
            | richEnabled && length (RichText.rilWrapped richLayout) > 1
            -> writeIORef (asSelectionStart st) Nothing
                >> moveRichInputCursorVertical st lay buf richCursor0 richScrollOff 1
            | not richEnabled && length (InputBuffer.iblRendered inputLayout) > 1
            -> writeIORef (asSelectionStart st) Nothing
                >> moveInputCursorVertical st lay buf cursor scrollOff 1
            | otherwise
            -> writeIORef (asSelectionStart st) Nothing >> modifyIORef' (asChatScroll st) (\s -> max 0 (s-1))
        KeyShiftUp
            | null buf -> selectMessages st (-1)
            | otherwise -> composerVertical st (-1)
        KeyShiftDown
            | null buf -> selectMessages st 1
            | otherwise -> composerVertical st 1
        KeyPageUp    -> modifyIORef' (asChatScroll st) (+ch)
        KeyPageDown  -> modifyIORef' (asChatScroll st) (\s -> max 0 (s-ch))
        -- Formatting shortcuts
        KeyCtrlB -> runRuntimeCommand st CmdInsertBold
        KeyCtrlU -> runRuntimeCommand st CmdInsertUnderline
        KeyCtrlK -> runRuntimeCommand st CmdInsertLink
        _            -> mapM_ (runRuntimeCommand st) (toolbarKey key)

-- | The keys of the toolbar buttons that have no editing key of their own.
toolbarKey :: InputEvent -> Maybe RuntimeCommand
toolbarKey key = case key of
    KeyCtrlT -> Just CmdInsertItalic
    KeyCtrlR -> Just CmdInsertColor
    KeyCtrlE -> Just CmdInsertEmoji
    _        -> Nothing

moveInputCursorVertical :: AppState -> Layout -> String -> Int -> Int -> Int -> IO ()
moveInputCursorVertical st lay buf cursor scrollOff delta = do
    let inputLayout = currentInputLayout lay buf
        lineIx = InputBuffer.cursorLineIndex inputLayout cursor
        targetLine = max 0 (min (max 0 (length (InputBuffer.iblWrapped inputLayout) - 1)) (lineIx + delta))
        targetCursor = cursorForLineAndColumn inputLayout targetLine
            (InputBuffer.cursorTextDisplayCol inputLayout cursor)
        newScroll = ensureCursorVisible inputLayout scrollOff targetCursor
    writeIORef (asInputCursor st) targetCursor
    writeIORef (asInputScroll st) newScroll

moveRichInputCursorVertical :: AppState -> Layout -> String -> Int -> Int -> Int -> IO ()
moveRichInputCursorVertical st lay buf cursor scrollOff delta = do
    let inputLayout = currentRichInputLayout lay buf
        lineIx = richCursorLineIndex inputLayout cursor
        targetLine = max 0 (min (max 0 (length (RichText.rilWrapped inputLayout) - 1)) (lineIx + delta))
        targetCursor = richCursorIndexForLineColumn inputLayout targetLine
            (richCursorTextDisplayCol inputLayout cursor)
        newScroll = richEnsureCursorVisible inputLayout scrollOff targetCursor
    writeIORef (asInputCursor st) targetCursor
    writeIORef (asInputScroll st) newScroll

cursorForLineAndColumn :: InputBuffer.InputBufferLayout -> Int -> Int -> Int
cursorForLineAndColumn inputLayout lineIx textCol =
    cursorIndexForLineColumn inputLayout lineIx textCol

-- Dialogs -----------------------------------------------------------------

-- | Close the current dialog and reset the dialog scroll position.
closeDialog :: AppState -> IO ()
closeDialog st = do
    -- The typed passphrase never outlives its prompt (WF-09).
    dlg <- readIORef (asDialogMode st)
    wipeDialogSecrets st dlg
    writeIORef (asDialogMode st) Nothing
    writeIORef (asDialogScroll st) 0
    case dlg of
        Just (DlgModal m) -> mdClose m
        _ -> pure ()
    -- A warning that could not open over this dialog opens now.
    openPendingWarning st

-- | Scroll the current dialog overlay by a given delta (positive = down).
-- Reads the current dialog's total line count to enforce the upper bound.
scrollDialog :: AppState -> Int -> IO ()
scrollDialog st delta = do
    dlg <- readIORef (asDialogMode st)
    case dlg of
        Nothing -> pure ()
        Just mode -> do
            lay <- readIORef (asLayout st)
            totalLines <- dialogLineCount st mode
            let (_, _, _, h) = overlayBounds lay totalLines
                contentH = h - 2
                maxOff   = max 0 (totalLines - contentH)
            modifyIORef' (asDialogScroll st) (\off -> max 0 (min maxOff (off + delta)))

handleDialog :: AppState -> InputEvent -> IO ()
handleDialog st KeyEscape = do
    mode <- readIORef (asDialogMode st)
    searching <- pkSearching <$> readIORef (asPicker st)
    -- In a search of the emoji picker Esc leaves the search only.
    case mode of
        Just DlgEmojiPicker | searching -> handleEmojiPickerDlg st KeyEscape
        -- Esc goes a step back in a passphrase flow.
        Just (DlgFlow _ ref) -> flowKey st ref KeyEscape
        _ -> closeDialog st
handleDialog st key = case globalCommand key of
    -- Quit and Lock work in every dialog and prompt.
    Just cmd -> dropDialog st >> runRuntimeCommand st cmd
    Nothing -> fieldKey st key >>= \used -> unless used (handleOwnDialog st key)

globalCommand :: InputEvent -> Maybe RuntimeCommand
globalCommand key = lookup key [(KeyCtrlQ, CmdQuit), (KeyCtrlD, CmdQuit), (KeyCtrlL, CmdLock)]

-- | Close the dialog for a command that follows: what was typed is cleared
-- as on cancel.  A waiting identity warning stays waiting.
dropDialog :: AppState -> IO ()
dropDialog st = do
    dlg <- readIORef (asDialogMode st)
    wipeDialogSecrets st dlg
    writeIORef (asDialogBuf st) ""
    writeIORef (asDialogMode st) Nothing
    writeIORef (asDialogScroll st) 0
    case dlg of
        -- The menu's way back puts the dialog under it back: drop that too.
        Just (DlgModal m) | mdId m == "edit-menu" -> mdClose m >> dropDialog st
        Just (DlgModal m) -> takenDown m
        _ -> pure ()

handleOwnDialog :: AppState -> InputEvent -> IO ()
handleOwnDialog st key = do
    dlg <- readIORef (asDialogMode st)
    case dlg of
        -- Read-only dialogs: arrow/page keys scroll; any other key closes.
        Just DlgHelp   -> handleScrollableReadOnly st key DlgHelp
        Just DlgAbout  -> handleScrollableReadOnly st key DlgAbout
        Just guide@(DlgGuide _ _) -> handleScrollableReadOnly st key guide
        Just DlgKeys   -> handleScrollableInteractive st key (handleKeysDlg st key)
        Just DlgVerify -> handleScrollableReadOnly st key DlgVerify
        Just (DlgModal m) -> case key of
            KeyChar c | toLower c == 's', isNothing (mdEdit m) -> saveWhenSmall st m
            KeyPageUp -> scrollDialogPage st (DlgModal m) True
            KeyPageDown -> scrollDialogPage st (DlgModal m) False
            _ -> modalKey st (closeDialog st) m key
        Just (DlgFull view) -> case key of
            KeyChar c -> sequence_ (lookup (toLower c) (fvKeys view))
            _ -> pure ()
        -- Interactive dialogs: scroll keys are intercepted for Up/Down only;
        -- PageUp/PageDown are passed through to dialog-specific handlers.
        Just DlgSettings -> handleScrollableInteractive st key (handleSettingsDlg st key)
        Just DlgNewConn  -> handleScrollableInteractive st key (handleNewConnDlg st key)
        Just DlgRegenKey -> handleScrollableInteractive st key (handleRegenKeyDlg st key)
        Just DlgExportWarn -> handleScrollableInteractive st key (handleExportWarnDlg st key)
        Just DlgExportKeys -> handleScrollableReadOnly st key DlgExportKeys
        Just DlgPrivacy    -> handleScrollableInteractive st key (handlePrivacyDlg st key)
        -- N1: Up/Down select an announced relay, so the dialog handles
        -- its own keys (page keys scroll).
        Just DlgAnnouncedRelays -> handleAnnouncedRelaysDlg st key
        Just DlgInsertLink   -> handleInsertLinkDlg st key
        Just DlgEmojiPicker  -> handleEmojiPickerDlg st key
        Just DlgBridgeSelect   -> handleBridgeSelectDlg st key
        Just DlgBridgeAuth     -> handleBridgeAuthDlg st key
        Just DlgBridgeContacts -> handleScrollableReadOnly st key DlgBridgeContacts
        Just (DlgPassphrase _ cb) -> handlePassphraseDlg st key cb
        Just (DlgFlow _ ref) -> flowKey st ref key
        Just (DlgPrompt _ cb) ->
            handleScrollableInteractive st key $ case key of
                KeyEnter     -> submitPrompt st cb
                KeyChar c    -> modifyIORef' (asDialogBuf st) (\s ->
                    if length s >= maxDialogBufLen then s else s ++ [c])
                KeyBackspace -> modifyIORef' (asDialogBuf st) (\s -> if null s then s else init s)
                _            -> pure ()
        _ -> closeDialog st

-- | Below 80x24 the Share My Card screen cannot be drawn, and its warning
-- offers S to save (D22-02).  At any other size a letter does nothing.
saveWhenSmall :: AppState -> Modal -> IO ()
saveWhenSmall st m = do
    (rows, cols) <- readIORef (asTermSize st)
    unless (sizeValid rows cols || not ("share-" `isPrefixOf` mdId m)) $
        sequence_ (lookup "Save" (mdActions m))

-- | The Privacy panel: 1 requests (none or card), 2 relay-only, d DHT,
-- l LAN, p path, r requests, k contact card, o Go offline/online, x Lock
-- (WF-09); Enter or q closes.  The panel stays open, showing the result.
handlePrivacyDlg :: AppState -> InputEvent -> IO ()
handlePrivacyDlg st key = case key of
    KeyChar 'q' -> closeDialog st
    KeyChar c -> mapM_ (runRuntimeCommand st) (privacyCommand c)
    KeyEnter -> closeDialog st
    _ -> pure ()

-- | A key on the locked screen.
handleLockedInput :: AppState -> InputEvent -> IO ()
handleLockedInput = handleEvent

-- | A click on the locked screen or on its field: the buttons do what their
-- keys do.
handleLockedClick :: AppState -> Cover -> Int -> Int -> IO ()
handleLockedClick st c row col = do
    lay <- readIORef (asLayout st)
    (_, lns) <- lockedView st c
    let lineIx = length (lockBoxLines lay lns) - 1
        hit = lockButtonHit lay lns lineIx row col
        pressed = [ k | (label, k) <- lockedButtons, hit label ]
    coverKey (coverHooks st) st (maybe (KeyMouseLeft row col) id (listToMaybe pressed))

lockButtonHit :: Layout -> [String] -> Int -> Int -> Int -> String -> Bool
lockButtonHit lay lns lineIx row col target =
    case lockButtonAtLine lay lns lineIx row col of
        Just label -> map toLower label == target
        Nothing -> False

-- | A secret prompt (WF-09): the field is 'UmbraVox.TUI.SecretEntry'.
-- Enter hands it to the callback, which says whether what is open stays
-- open (a wrong passphrase keeps the prompt; 'False' closes it).  Esc
-- closes the prompt and wipes the field.
handlePassphraseDlg :: AppState -> InputEvent -> (SecureBytes -> IO Bool) -> IO ()
handlePassphraseDlg st key cb = case key of
    KeyEnter -> do
        pass <- takeSecret st
        keep <- cb pass
        zeroAndFree pass
        -- What an unlock opened stays.
        here <- readIORef (asDialogMode st)
        case here of
            Just (DlgPassphrase _ _) | not keep -> closeDialog st
            _ -> pure ()
    KeyEscape -> closeDialog st
    _ -> secretKey st key

-- | Handle key input for a read-only scrollable dialog.
-- Scroll keys (Up/Down/PageUp/PageDown) scroll the overlay;
-- any other key closes the dialog.
handleScrollableReadOnly :: AppState -> InputEvent -> DialogMode -> IO ()
handleScrollableReadOnly st key mode = case key of
    KeyUp       -> scrollDialog st (-1)
    KeyDown     -> scrollDialog st 1
    KeyPageUp   -> scrollDialogPage st mode True
    KeyPageDown -> scrollDialogPage st mode False
    _           -> closeDialog st

-- | Handle key input for an interactive dialog.
-- Up/Down scroll the overlay; all other keys are passed to the given action.
handleScrollableInteractive :: AppState -> InputEvent -> IO () -> IO ()
handleScrollableInteractive st key action = case key of
    KeyUp   -> scrollDialog st (-1)
    KeyDown -> scrollDialog st 1
    _       -> action

-- | Scroll an overlay up or down by one full content-height page.
scrollDialogPage :: AppState -> DialogMode -> Bool -> IO ()
scrollDialogPage st mode upward = do
    lay <- readIORef (asLayout st)
    totalLines <- dialogLineCount st mode
    let (_, _, _, h) = overlayBounds lay totalLines
        contentH = h - 2
        delta = if upward then negate contentH else contentH
    scrollDialog st delta

handleRegenKeyDlg :: AppState -> InputEvent -> IO ()
handleRegenKeyDlg st (KeyChar ' ') =
    modifyIORef' (asRegenCheckbox st) not
handleRegenKeyDlg st (KeyChar 'x') =
    modifyIORef' (asRegenCheckbox st) not
handleRegenKeyDlg st (KeyChar 'X') =
    modifyIORef' (asRegenCheckbox st) not
handleRegenKeyDlg st KeyEnter = do
    checked <- readIORef (asRegenCheckbox st)
    when checked (resetIdentityKey st)
handleRegenKeyDlg _ _ = pure ()

-- | The keys dialog: regenerate, and export or import only where the
-- profile offers them.  The two go through the dispatcher, so the profile
-- refuses them here exactly as it refuses the menu item (D03-B in the
-- strict profile: the status line says so and nothing opens).
handleKeysDlg :: AppState -> InputEvent -> IO ()
handleKeysDlg st (KeyChar 'r') = runRuntimeCommand st CmdOpenRegenKey
handleKeysDlg st (KeyChar 'R') = runRuntimeCommand st CmdOpenRegenKey
handleKeysDlg st (KeyChar 'e') = runRuntimeCommand st CmdOpenExportWarn
handleKeysDlg st (KeyChar 'E') = handleKeysDlg st (KeyChar 'e')
handleKeysDlg st (KeyChar 'x') = closeDialog st
handleKeysDlg st (KeyChar 'X') = closeDialog st
handleKeysDlg st (KeyChar 'i') = runRuntimeCommand st CmdOpenImportKey
handleKeysDlg st (KeyChar 'I') = handleKeysDlg st (KeyChar 'i')
handleKeysDlg _ _ = pure ()

handleExportWarnDlg :: AppState -> InputEvent -> IO ()
handleExportWarnDlg st (KeyChar ' ') = modifyIORef' (asRegenCheckbox st) not
handleExportWarnDlg st (KeyChar 'x') = modifyIORef' (asRegenCheckbox st) not
handleExportWarnDlg st (KeyChar 'X') = modifyIORef' (asRegenCheckbox st) not
handleExportWarnDlg st KeyEnter = do
    checked <- readIORef (asRegenCheckbox st)
    when checked (writeIORef (asDialogMode st) (Just DlgExportKeys))
handleExportWarnDlg _ _ = pure ()

-- | Handle key input for the Insert Link modal dialog.
handleInsertLinkDlg :: AppState -> InputEvent -> IO ()
handleInsertLinkDlg st KeyEscape = closeDialog st
handleInsertLinkDlg st KeyTab = do
    n <- maybe 4 (const 5) <$> editedLink st
    modifyIORef' (asLinkFocus st) (\f -> (f + 1) `mod` n)
handleInsertLinkDlg st KeyEnter = do
    focus <- readIORef (asLinkFocus st)
    case focus of
        2 -> submitInsertLink st
        3 -> closeDialog st
        4 -> removeLink st
        _ -> modifyIORef' (asLinkFocus st) (\f -> (f + 1) `mod` 4)
handleInsertLinkDlg st KeyBackspace = do
    focus <- readIORef (asLinkFocus st)
    case focus of
        0 -> modifyIORef' (asLinkText st) (\s -> if null s then s else init s)
        1 -> modifyIORef' (asLinkUrl st)  (\s -> if null s then s else init s)
        _ -> pure ()
handleInsertLinkDlg st (KeyChar c) = do
    focus <- readIORef (asLinkFocus st)
    case focus of
        0 -> modifyIORef' (asLinkText st) (++ [c])
        1 -> modifyIORef' (asLinkUrl st)  (++ [c])
        _ -> pure ()
handleInsertLinkDlg _ _ = pure ()

submitInsertLink :: AppState -> IO ()
submitInsertLink st = do
    txt <- readIORef (asLinkText st)
    url <- readIORef (asLinkUrl st)
    -- Shared with the toolbar formatting actions: a current selection becomes
    -- the link text, otherwise the dialog's text field is used.
    existing <- editedLink st
    unless (null url) $ promptStillHere st $ case existing of
        Just (a, b, old, _) ->
            replaceLink st a b ("[" ++ (if null txt then old else txt) ++ "](" ++ url ++ ")")
                "Applied link formatting"
        Nothing -> wrapSelectionMarkersLink st txt url
    closeDialog st

-- | The link that the dialog is editing, if it is editing one.
editedLink :: AppState -> IO (Maybe (Int, Int, String, String))
editedLink st = selectedLink <$> readIORef (asInputBuf st)
    <*> readIORef (asSelectionStart st) <*> readIORef (asInputCursor st)

-- | Take the link off; its text stays.
removeLink :: AppState -> IO ()
removeLink st = do
    editedLink st >>= mapM_ (\(a, b, label, _) ->
        promptStillHere st (replaceLink st a b label "Removed link"))
    closeDialog st

replaceLink :: AppState -> Int -> Int -> String -> String -> IO ()
replaceLink st a b new said = whenComposer st $ do
    buf <- readIORef (asInputBuf st)
    writeComposer st buf (take a buf ++ new ++ drop b buf) (a + length new) said

-- Emoji picker dialog handling --------------------------------------------

handleEmojiPickerDlg :: AppState -> InputEvent -> IO ()
handleEmojiPickerDlg st key = do
    picker <- readIORef (asPicker st)
    case key of
        KeyEscape
            | pkSearching picker -> searchEmojiFor False
            | otherwise -> closeDialog st
        KeyTab -> stepEmojiCategory st 1
        KeyShiftTab -> stepEmojiCategory st (-1)
        KeyLeft -> moveEmoji st (-1)
        KeyRight -> moveEmoji st 1
        KeyUp -> moveEmoji st (-gridColumns)
        KeyDown -> moveEmoji st gridColumns
        KeyPageUp -> stepEmojiPage st (-1)
        KeyPageDown -> stepEmojiPage st 1
        KeyEnter -> insertShownEmoji st (pkCell picker)
        KeyBackspace | pkSearching picker -> retype (\s -> if null s then s else init s)
        KeyChar c
            | pkSearching picker -> retype (++ [c])
            | c == '/' -> searchEmojiFor True
            | toUpper c `elem` selectorKeys ->
                mapM_ (insertShownEmoji st) (lookup (toUpper c) (zip selectorKeys [0 ..]))
        _ -> pure ()
  where
    searchEmojiFor on = do
        writeIORef (asPicker st) (newPicker { pkSearching = on })
        writeIORef (asEmojiSearch st) ""
        writeIORef (asEmojiPage st) 0
    retype f = do
        modifyIORef' (asEmojiSearch st) f
        writeIORef (asEmojiPage st) 0
        modifyIORef' (asPicker st) (\p -> p { pkCell = 0 })

-- | The emoji of the category, or of the search.
shownEmoji :: AppState -> IO [(String, String)]
shownEmoji st = do
    q <- readIORef (asEmojiSearch st)
    cat <- readIORef (asEmojiCategory st)
    pure (if null q then emojiByCategory cat else searchEmoji q)

openEmojiCategory :: AppState -> Int -> IO ()
openEmojiCategory st cat = do
    writeIORef (asPicker st) newPicker
    writeIORef (asEmojiSearch st) ""
    writeIORef (asEmojiCategory st) cat
    writeIORef (asEmojiPage st) 0

stepEmojiCategory :: AppState -> Int -> IO ()
stepEmojiCategory st delta = do
    cat <- readIORef (asEmojiCategory st)
    openEmojiCategory st ((cat + delta) `mod` length emojiCategories)

moveEmoji :: AppState -> Int -> IO ()
moveEmoji st delta = do
    total <- length <$> shownEmoji st
    page <- readIORef (asEmojiPage st)
    cell <- pkCell <$> readIORef (asPicker st)
    let (page', cell') = stepCell total page cell delta
    writeIORef (asEmojiPage st) page'
    modifyIORef' (asPicker st) (\p -> p { pkCell = cell' })

stepEmojiPage :: AppState -> Int -> IO ()
stepEmojiPage st delta = do
    total <- emojiPageCount <$> shownEmoji st
    modifyIORef' (asEmojiPage st) (\page -> max 0 (min (total - 1) (page + delta)))
    modifyIORef' (asPicker st) (\p -> p { pkCell = 0 })

insertShownEmoji :: AppState -> Int -> IO ()
insertShownEmoji st cell = do
    page <- readIORef (asEmojiPage st)
    entries <- emojiPage page <$> shownEmoji st
    mapM_ (insertEmojiIntoInput st . fst) (take 1 (drop cell entries))

insertEmojiIntoInput :: AppState -> String -> IO ()
insertEmojiIntoInput st emoji =
    promptStillHere st (whenComposer st (insertEmoji st emoji)) >> closeDialog st

insertEmoji :: AppState -> String -> IO ()
insertEmoji st emoji = composerLine st >>= composerReplace st emoji

-- | Mouse click handler for the emoji picker overlay.
-- Bridge dialogs -----------------------------------------------------------

handleBridgeAuthDlg :: AppState -> InputEvent -> IO ()
handleBridgeAuthDlg st KeyEnter = do
    writeIORef (asDialogMode st) (Just DlgBridgeContacts)
    writeIORef (asDialogScroll st) 0
handleBridgeAuthDlg st key = handleScrollableReadOnly st key DlgBridgeAuth

handleBridgeSelectDlg :: AppState -> InputEvent -> IO ()
handleBridgeSelectDlg st KeyEnter = do
    writeIORef (asDialogMode st) (Just DlgBridgeAuth)
    writeIORef (asDialogScroll st) 0
handleBridgeSelectDlg st (KeyChar '1') = do
    writeIORef (asDialogMode st) (Just DlgBridgeAuth)
    writeIORef (asDialogScroll st) 0
handleBridgeSelectDlg _ _ = pure ()

-- | The Preferences dialog.  A key acts on the tab shown; the tab comes
-- from 'settingsTabs', so a tab the profile does not offer (Storage,
-- Plugins in the strict profile) has no key to act on, and a command
-- behind a refused capability is refused again by the dispatcher.
handleSettingsDlg :: AppState -> InputEvent -> IO ()
handleSettingsDlg st KeyLeft = shiftSettingsTab st (-1)
handleSettingsDlg st KeyRight = shiftSettingsTab st 1
handleSettingsDlg st (KeyChar '1') = do
    tab <- currentSettingsTab st
    case tab of
        TabDiscovery -> runRuntimeCommand st (CmdToggleDiscoverySource 0)  -- mDNS
        TabPlugins -> runRuntimeCommand st (CmdTogglePlugin "key-persistence")
        _ -> promptListenPort st
handleSettingsDlg st (KeyChar '2') = do
    tab <- currentSettingsTab st
    case tab of
        TabDiscovery -> pure ()  -- was peer exchange (removed 2026-12-18, NODE-EXCHANGE.md)
        TabPlugins -> runRuntimeCommand st (CmdTogglePlugin "message-storage")
        _ -> promptDisplayName st
handleSettingsDlg st (KeyChar '3') = do
    tab <- currentSettingsTab st
    case tab of
        TabDiscovery -> runRuntimeCommand st (CmdToggleDiscoverySource 1)  -- DNS
        TabPlugins -> runRuntimeCommand st (CmdTogglePlugin "ratchet-persistence")
        _ -> runRuntimeCommand st CmdToggleMDNS
handleSettingsDlg st (KeyChar '4') = do
    tab <- currentSettingsTab st
    case tab of
        TabDiscovery -> runRuntimeCommand st (CmdToggleDiscoverySource 2)  -- peers option
        TabPlugins -> runRuntimeCommand st (CmdTogglePlugin "runtime-logging")
        _ -> pure ()  -- was the peer-exchange switch (removed 2026-12-18)
handleSettingsDlg st (KeyChar '5') = do
    tab <- currentSettingsTab st
    case tab of
        TabSimple -> runRuntimeCommand st CmdToggleRichText
        TabDiscovery -> runRuntimeCommand st (CmdToggleDiscoverySource 3)  -- DHT
        TabPlugins -> runRuntimeCommand st (CmdTogglePlugin "full-persistence")
        _ -> runRuntimeCommand st CmdTogglePersistentStorage
handleSettingsDlg st (KeyChar '6') = do
    tab <- currentSettingsTab st
    -- Discovery tab: the relays announced in the DHT (N1; the row was the
    -- environment source's, removed by S2).
    if tab == TabDiscovery
        then runRuntimeCommand st CmdOpenAnnouncedRelays
        else if not (pluginEnabled PluginPersistentStorage)
        then setStatus st (pluginUnavailableStatus PluginPersistentStorage)
        else promptDbPath st
handleSettingsDlg st (KeyChar '7') = do
    tab <- currentSettingsTab st
    if tab == TabDiscovery && not buildChasteOnly
        then promptRelays st
        else if not (pluginEnabled PluginPersistentStorage)
        then setStatus st (pluginUnavailableStatus PluginPersistentStorage)
        else promptRetention st
handleSettingsDlg st (KeyChar '8') = do
    tab <- currentSettingsTab st
    -- Discovery tab: no row 8 where 7 is the relays.
    unless (tab == TabDiscovery && not buildChasteOnly) $
        runRuntimeCommand st CmdToggleAutoSave
handleSettingsDlg st (KeyChar '9') =
    -- Message storage: offered only where the profile offers it; the
    -- command behind the prompt is refused again by the dispatcher.
    case requireCapability CapStorageSettings of
        Left reason -> setStatus st reason
        Right () -> promptClearHistory st
handleSettingsDlg st (KeyChar 'a') =
    runRuntimeCommand st CmdToggleDebugLogging
handleSettingsDlg st (KeyChar 'A') = handleSettingsDlg st (KeyChar 'a')
handleSettingsDlg st (KeyChar 'b') = do
    if not (pluginEnabled PluginRuntimeLogging)
        then setStatus st (pluginUnavailableStatus PluginRuntimeLogging)
        else do
            writeIORef (asDialogBuf st) ""
            writeIORef (asDialogMode st) (Just (DlgPrompt "Set Log Path" $ \val ->
                unless (null val) $
                    runRuntimeCommand st (CmdSetDebugLogPath val)))
handleSettingsDlg st (KeyChar 'B') = handleSettingsDlg st (KeyChar 'b')
handleSettingsDlg st (KeyChar 'h') = do
    look <- readIORef (asLook st)
    let next = nextChoice (lkChoice look)
    writeIORef (asLook st) look { lkChoice = next }
    saveHighlight (asConfig st) next >>= mapM_ (setStatus st)
handleSettingsDlg st (KeyChar 'H') = handleSettingsDlg st (KeyChar 'h')
handleSettingsDlg st (KeyChar 'p') = openChangePassphrase st
handleSettingsDlg st (KeyChar 'v') = currentSettingsTab st >>= \tab -> when (tab == TabSecurity) (openLockPrefs st)
handleSettingsDlg st (KeyChar 'V') = handleSettingsDlg st (KeyChar 'v')
handleSettingsDlg st (KeyChar 'c') = runRuntimeCommand st CmdOpenPrivacy
handleSettingsDlg st (KeyChar 'C') = handleSettingsDlg st (KeyChar 'c')
handleSettingsDlg st (KeyChar 't') = toggleTitleSign st
handleSettingsDlg st (KeyChar 'T') = handleSettingsDlg st (KeyChar 't')
handleSettingsDlg st (KeyChar 'n') = runRuntimeCommand st CmdConnection
handleSettingsDlg st (KeyChar 'N') = handleSettingsDlg st (KeyChar 'n')
handleSettingsDlg _ _ = pure ()

-- | The tab the Preferences dialog shows (the stored index in the tabs
-- the profile offers).
currentSettingsTab :: AppState -> IO SettingsTab
currentSettingsTab st = settingsTabAt <$> readIORef (asDialogTab st)

promptListenPort :: AppState -> IO ()
promptListenPort st = do
    writeIORef (asDialogBuf st) ""
    writeIORef (asDialogMode st) (Just (DlgPrompt "Set Port" $ \val ->
        case reads val of
            [(p,_)] ->
                runRuntimeCommand st (CmdSetListenPort (p :: Int))
            _ -> pure ()))

promptDisplayName :: AppState -> IO ()
promptDisplayName st = runRuntimeCommand st CmdEditDisplayName

promptDbPath :: AppState -> IO ()
promptDbPath st = do
    writeIORef (asDialogBuf st) ""
    writeIORef (asDialogMode st) (Just (DlgPrompt "Set DB Path" $ \val ->
        unless (null val) $
            runRuntimeCommand st (CmdSetDBPath val)))

promptRelays :: AppState -> IO ()
promptRelays st = readIORef (cfgRelayEntries (asConfig st)) >>= promptRelaysWith st

-- | The relays prompt with @entries@ shown: what the user confirms is
-- what 'applyRelaySetting' stores (the only way a relay is added).
promptRelaysWith :: AppState -> [RelayEntry] -> IO ()
promptRelaysWith st entries = do
    writeIORef (asDialogBuf st) (intercalate "," (map renderRelayEntry entries))
    writeIORef (asDialogMode st) (Just (DlgPrompt
        "Relays"
        (runRuntimeCommand st . CmdSetRelays)))

-- | The Announced relays dialog (N1): Up/Down select an entry, a or Enter
-- adds the selected one through the relays prompt (the user confirms the
-- list; nothing is added here), r lists again ('listAnnouncedRelaysAgain',
-- the button too), Esc closes.
handleAnnouncedRelaysDlg :: AppState -> InputEvent -> IO ()
handleAnnouncedRelaysDlg st KeyUp = moveAnnouncedRelaySel st (-1)
handleAnnouncedRelaysDlg st KeyDown = moveAnnouncedRelaySel st 1
handleAnnouncedRelaysDlg st KeyPageUp = scrollDialogPage st DlgAnnouncedRelays True
handleAnnouncedRelaysDlg st KeyPageDown = scrollDialogPage st DlgAnnouncedRelays False
handleAnnouncedRelaysDlg st (KeyChar 'a') = addAnnouncedRelay st
handleAnnouncedRelaysDlg st (KeyChar 'A') = handleAnnouncedRelaysDlg st (KeyChar 'a')
handleAnnouncedRelaysDlg st KeyEnter = addAnnouncedRelay st
handleAnnouncedRelaysDlg st (KeyChar 'r') = listAnnouncedRelaysAgain st
handleAnnouncedRelaysDlg st (KeyChar 'R') = handleAnnouncedRelaysDlg st (KeyChar 'r')
handleAnnouncedRelaysDlg st KeyEscape = closeDialog st
handleAnnouncedRelaysDlg _ _ = pure ()

-- | List again (the r key and the dialog's button, the same action):
-- forget the last listing first, so 'CmdOpenAnnouncedRelays' asks anew
-- (it lists only when none was made yet; a dialog that shows a listing
-- would otherwise only reset its selection).
listAnnouncedRelaysAgain :: AppState -> IO ()
listAnnouncedRelaysAgain st = do
    writeIORef (cfgAnnouncedRelays (asConfig st)) Nothing
    runRuntimeCommand st CmdOpenAnnouncedRelays

-- | Move the selection by @delta@ entries, within the listed ones, and
-- keep it on the screen.
moveAnnouncedRelaySel :: AppState -> Int -> IO ()
moveAnnouncedRelaySel st delta = do
    let cfg = asConfig st
    listed <- readIORef (cfgAnnouncedRelays cfg)
    sel <- readIORef (cfgAnnouncedRelaySel cfg)
    let n = maybe 0 (either (const 0) length) listed
    when (n > 0) $ do
        writeIORef (cfgAnnouncedRelaySel cfg) (max 0 (min (n - 1) (sel + delta)))
        showAnnouncedRelaySel st

-- | Scroll so that the selected entry is drawn (its wrapped line and,
-- where there is room, the one below, which may continue it).
showAnnouncedRelaySel :: AppState -> IO ()
showAnnouncedRelaySel st = do
    lay <- readIORef (asLayout st)
    rows <- dialogRenderedLines lay <$> announcedRelaysOverlayLines st
    let (_, _, _, h) = overlayBounds lay (length rows)
        contentH = h - 2
        maxOff = max 0 (length rows - contentH)
        follow i off = max 0 (min maxOff (max (i + 2 - contentH) (min i off)))
    case findIndex (" > " `isPrefixOf`) rows of
        Just i -> modifyIORef' (asDialogScroll st) (follow i)
        Nothing -> pure ()

-- | Add the selected announced relay: it goes into the relays prompt
-- with the configured ones, and nothing is stored until the user confirms
-- that list (the prompt's callback is 'CmdSetRelays').
addAnnouncedRelay :: AppState -> IO ()
addAnnouncedRelay st = do
    let cfg = asConfig st
    listed <- readIORef (cfgAnnouncedRelays cfg)
    sel <- readIORef (cfgAnnouncedRelaySel cfg)
    configured <- readIORef (cfgRelayEntries cfg)
    let mEntry = listed >>= either (const Nothing) (entryAt sel)
    case mEntry of
        Nothing -> setStatus st "No announced relay is selected to add"
        Just e
            | e `elem` configured -> setStatus st "That relay is already in your relays"
            | otherwise -> promptRelaysWith st (configured ++ [e])

-- | The @sel@-th listed entry, bounds checked.
entryAt :: Int -> [RelayEntry] -> Maybe RelayEntry
entryAt sel es = if sel >= 0 && sel < length es then Just (es !! sel) else Nothing

-- | A click on an entry's line in the Announced relays dialog: selected; a
-- second click on the selected line adds it.
clickAnnouncedRelay :: AppState -> String -> IO ()
clickAnnouncedRelay st line = case dropWhile (== ' ') line of
    ('>' : ' ' : rest) -> selectEntry rest >> addAnnouncedRelay st
    (d : '.' : ' ' : _) -> selectEntry [d]
    _ -> pure ()
  where
    -- An entry line is " > 2. host:port ..." or "   2. host:port ...".
    selectEntry (d : _) | d >= '1' && d <= '9' =
        writeIORef (cfgAnnouncedRelaySel (asConfig st)) (fromEnum d - fromEnum '1')
    selectEntry _ = pure ()

promptRetention :: AppState -> IO ()
promptRetention st = do
    writeIORef (asDialogBuf st) ""
    writeIORef (asDialogMode st) (Just (DlgPrompt "Retention" $ \val ->
        case reads val of
            [(d,_)] -> do
                let days = max 0 (d :: Int)
                runRuntimeCommand st (CmdSetRetentionDays days)
            _ -> pure () ))

-- | The confirmation prompt of "Clear history": the command runs only on
-- an explicit YES, and the dispatcher refuses it where the profile does.
promptClearHistory :: AppState -> IO ()
promptClearHistory st = do
    writeIORef (asDialogBuf st) ""
    writeIORef (asDialogMode st) (Just (DlgPrompt "Clear history?" $ \val ->
        when (val == "YES") $ runRuntimeCommand st CmdClearSelectedHistory))

shiftSettingsTab :: AppState -> Int -> IO ()
shiftSettingsTab st delta = do
    let maxIx = length settingsTabLabels - 1
    modifyIORef' (asDialogTab st) (\ix -> max 0 (min maxIx (ix + delta)))

handleNewConnDlg :: AppState -> InputEvent -> IO ()
-- 1 = Private (secure notes, local only)
handleNewConnDlg st (KeyChar '1') = do
    closeDialog st
    addSecureNotes st
-- 2 = Single (connect to one peer via host:port or listen)
handleNewConnDlg st (KeyChar '2') = do
    writeIORef (asDialogBuf st) ""
    writeIORef (asDialogMode st) (Just (DlgPrompt "Connect by address" $ \val ->
        if isOldInviteLink (dropWhile (== ' ') val)
            then setStatus st oldInviteRefusal
        else if "umbravox://card#" `isPrefixOf` dropWhile (== ' ') val
            then runRuntimeCommand st (CmdConnectCard val)
        else if val == "listen" || "listen:" `isPrefixOf` val then do
            port <- case break (== ':') val of
                (_, ':':p) -> case reads p of
                    [(n, _)] -> pure (n :: Int)
                    _        -> readIORef (cfgListenPort (asConfig st))
                _          -> readIORef (cfgListenPort (asConfig st))
            runRuntimeCommand st (CmdStartListener port)
        else do
            let (h, mPort) = parseHostPort val
            runRuntimeCommand st (CmdConnectPeer h mPort)
        ))
-- 3 = Group (multiple peers)
handleNewConnDlg st (KeyChar '3') = startGroupPrompt st
handleNewConnDlg _ _ = pure ()

-- | Groups are unreachable in the strict MVP profile (S1, release R3.1):
-- the capability gate refuses before any prompt opens.
startGroupPrompt :: AppState -> IO ()
startGroupPrompt st = case requireCapability CapGroups of
    Left reason -> closeDialog st >> setStatus st reason
    Right () -> openGroupPrompt st

openGroupPrompt :: AppState -> IO ()
openGroupPrompt st = do
    writeIORef (asDialogBuf st) ""
    writeIORef (asDialogMode st) (Just (DlgPrompt "Group" $ \val -> do
        let peers = filter (not . null) $ splitOn ',' val
        runRuntimeCommand st (CmdConnectGroup peers)
        ))

strip' :: String -> String
strip' = dropWhile (== ' ')
