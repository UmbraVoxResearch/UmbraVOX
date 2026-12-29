-- SPDX-License-Identifier: Apache-2.0
-- | Cursor, selection, copy, cut and paste on the screen: the message box,
-- the text fields of dialogs, and messages and dialog text.  The editing
-- itself is in the @UmbraVox.Edit@ modules.  A passphrase is never copied,
-- and the terminal's clipboard is never read.
module UmbraVox.TUI.Editing
    ( editingKey, composerKey, fieldKey
    , pressComposer, pressDialog, pressChat, dragText, composerDragRow
    , composerLine, composerMask, putComposer, composerVertical, composerReplace
    , pasteField
    , selectMessages
    , releasePointer, openSelectedLink
    , fieldOverlay, markDialog, markChatRows
    ) where

import Control.Monad (forM_, mfilter, when)
import Data.IORef (IORef, modifyIORef', readIORef, writeIORef)
import Data.List (intercalate, findIndex, isInfixOf)
import Data.Maybe (fromMaybe, isNothing)
import GHC.Clock (getMonotonicTimeNSec)
import System.IO (hFlush, stdout)

import UmbraVox.Edit.Clicks
import UmbraVox.App.OpenLink
import UmbraVox.Edit.Line
import UmbraVox.Edit.Links (shownAddress, siteOf)
import UmbraVox.Edit.Markup (eraseSpan, copySpan)
import UmbraVox.Edit.Pick
import UmbraVox.Edit.Words
import UmbraVox.TUI.ChatWrap (entrySpan, linkAt, paneEntries, shownCells, shownText)
import UmbraVox.Protocol.Encoding (splitOn)
import UmbraVox.Edit.Copied (copied)
import UmbraVox.TUI.Composer (whenComposer)
import UmbraVox.TUI.Constants (composerFullNote, fieldTooLongNote, fitsComposer, maxDialogBufLen)
import UmbraVox.TUI.Dialog (DialogView(..), Overlay(..), overlayView)
import UmbraVox.TUI.InputBuffer
import qualified UmbraVox.TUI.Layout as Layout
import UmbraVox.TUI.Overlay (overlayOf)
import UmbraVox.TUI.RichText
import UmbraVox.TUI.Terminal (clipboardSequence)
import UmbraVox.TUI.Text (displayWidth)
import UmbraVox.TUI.Types

note :: AppState -> String -> IO ()
note st = writeIORef (asStatusMsg st)

edit :: AppState -> (EditUi -> EditUi) -> IO ()
edit st = modifyIORef' (asEdit st)

nothingSelected :: String
nothingSelected = "Nothing selected. Ctrl+Q quits."

-- The message box ----------------------------------------------------------

composerLine :: AppState -> IO Line
composerLine st = do
    buf <- readIORef (asInputBuf st)
    at <- readIORef (asInputCursor st)
    rich <- readIORef (asRichText st)
    lay <- readIORef (asLayout st)
    anchor <- readIORef (asSelectionStart st)
    let at' = if rich && isNothing anchor
                then richClampCursor (richLayout lay buf) at else clampInputCursor buf at
    pure (Line buf at' anchor)

plainLayout :: Layout -> String -> InputBufferLayout
plainLayout lay = computeInputBufferLayout bodyW rows
  where (_, _, bodyW, rows) = Layout.inputEntryBounds lay

richLayout :: Layout -> String -> RichInputLayout
richLayout lay = computeRichInputLayout bodyW rows
  where (_, _, bodyW, rows) = Layout.inputEntryBounds lay

-- | The text with what rich mode hides as NUL, for finding words.
composerMask :: AppState -> String -> IO String
composerMask st buf = do
    rich <- readIORef (asRichText st)
    lay <- readIORef (asLayout st)
    let shown = concatMap wrlChars (rilWrapped (richLayout lay buf))
        keep = [ rcRawBefore c | c <- shown ]
        hide (i, c) = if c == '\n' || i `elem` keep then c else '\0'
    pure (if rich then map hide (zip [0 ..] buf) else buf)

-- | Put a line into the message box, with the cursor in view.
putComposer :: AppState -> Line -> IO ()
putComposer st l = do
    old <- readIORef (asInputBuf st)
    if not (fitsComposer old (lnText l))
        then note st composerFullNote
        else do
            rich <- readIORef (asRichText st)
            lay <- readIORef (asLayout st)
            off <- readIORef (asInputScroll st)
            let buf = lnText l
                at = max 0 (min (length buf) (lnCursor l))
                -- After an edit the position is found from the bottom.
                from = if old == buf then off else 0
                (at', off')
                    | rich = let r = richLayout lay buf
                                 a = if isNothing (lnAnchor l) then richClampCursor r at else at
                             in (a, richEnsureCursorVisible r from a)
                    | otherwise = (at, ensureCursorVisible (plainLayout lay buf) from at)
            writeIORef (asInputBuf st) buf
            writeIORef (asInputCursor st) at'
            writeIORef (asInputScroll st) off'
            writeIORef (asSelectionStart st) (lnAnchor l)

-- | Up or down one wrapped row, extending the selection.
composerVertical :: AppState -> Int -> IO ()
composerVertical st delta = do
    l <- composerLine st
    rich <- readIORef (asRichText st)
    lay <- readIORef (asLayout st)
    let buf = lnText l
        target
            | rich = let r = richLayout lay buf
                         row = richCursorLineIndex r (lnCursor l) + delta
                     in richCursorIndexForLineColumn r row (richCursorTextDisplayCol r (lnCursor l))
            | otherwise = let p = plainLayout lay buf
                              row = cursorLineIndex p (lnCursor l) + delta
                          in cursorIndexForLineColumn p row (cursorTextDisplayCol p (lnCursor l))
    putComposer st (moveTo True target l)

-- | Where a key would take the cursor of the message box.
stepped :: AppState -> Line -> Int -> IO Int
stepped st l d = do
    rich <- readIORef (asRichText st)
    lay <- readIORef (asLayout st)
    let r = richLayout lay (lnText l)
        move = if d < 0 then richMoveCursorLeft else richMoveCursorRight
    pure (if rich then move r (richClampCursor r (lnCursor l)) else lnCursor l + d)

-- | Put @new@ instead of the selection, or at the cursor.  In rich mode no
-- mark is left without its other half.
composerReplace :: AppState -> String -> Line -> IO ()
composerReplace st new l = do
    rich <- readIORef (asRichText st)
    let cut' = do
            (a, b) <- lineSpan l
            (text, at) <- if rich then eraseSpan a b new (lnText l) else Nothing
            Just (Line text at Nothing)
    putComposer st (maybe (replace new l) id cut')

-- | Delete (@forward@) or Backspace.  In rich mode the character that is
-- shown before or after the cursor goes, never a mark alone.
composerErase :: AppState -> Bool -> Line -> IO ()
composerErase st forward l = do
    rich <- readIORef (asRichText st)
    mask <- composerMask st (lnText l)
    case lineSpan l of
        Just _ -> composerReplace st "" l
        Nothing
            | rich -> do
                let at = lnCursor l
                    shown = [ i | (i, c) <- zip [0 ..] mask, c /= '\0' ]
                    found | forward = take 1 (filter (>= at) shown)
                          | otherwise = take 1 (reverse (filter (< at) shown))
                mapM_ (\i -> composerReplace st "" l { lnAnchor = Just i, lnCursor = i + 1 }) found
            | otherwise -> putComposer st (if forward then eraseForward l else eraseBack l)

-- | The editing keys of the message box; 'False' for any other key.
composerKey :: AppState -> InputEvent -> IO Bool
composerKey st key = do
    l <- composerLine st
    mask <- composerMask st (lnText l)
    let to extend i = putComposer st (moveTo extend i l) >> pure True
        end = length (lnText l)
    case key of
        KeyChar c -> whenComposer st (composerReplace st [c] l) >> pure True
        KeyBackspace -> whenComposer st (composerErase st False l) >> pure True
        KeyDelete -> whenComposer st (composerErase st True l) >> pure True
        KeyLeft -> stepped st l (-1) >>= to False
        KeyRight -> stepped st l 1 >>= to False
        KeyShiftLeft -> stepped st l (-1) >>= to True
        KeyShiftRight -> stepped st l 1 >>= to True
        KeyHome -> to False 0
        KeyEnd -> to False end
        KeyShiftHome -> to True 0
        KeyShiftEnd -> to True end
        KeyWordLeft -> to False (wordLeft mask (lnCursor l))
        KeyWordRight -> to False (wordRight mask (lnCursor l))
        KeyShiftWordLeft -> to True (wordLeft mask (lnCursor l))
        KeyShiftWordRight -> to True (wordRight mask (lnCursor l))
        KeyCtrlA -> putComposer st (selectAll l) >> pure True
        _ -> pure False

-- | The character position under a screen cell of the message box; 'Nothing'
-- outside it, unless @clamped@ (a drag that left the box).
composerIndexAt :: AppState -> Bool -> Int -> Int -> IO (Maybe Int)
composerIndexAt st clamped row col = do
    lay <- readIORef (asLayout st)
    buf <- readIORef (asInputBuf st)
    rich <- readIORef (asRichText st)
    off <- readIORef (asInputScroll st)
    let (row0, col0, _, h) = Layout.inputEntryBounds lay
        (bar, width)
            | rich = (False, richContentW (richLayout lay buf))
            | otherwise = let p = plainLayout lay buf in (iblShowScrollbar p, iblBodyW p)
        right = col0 + width - (if bar then 1 else 0) - 1
        inside = row >= row0 && row < row0 + h && col >= col0 && col <= right
        r = max 0 (min (h - 1) (row - row0))
        c = max 0 (col - col0)
        at | rich = let x = richLayout lay buf
                    -- Not held to the stops: a word begins after its hidden markers.
                    in richCursorIndexForScreenOffset x off r c
           | otherwise = clampInputCursor buf (cursorIndexForScreenOffset (plainLayout lay buf) off r c)
    pure (if inside || clamped then Just at else Nothing)

-- | The click count of a press.
clicked :: AppState -> Int -> Int -> IO Int
clicked st row col = do
    now <- getMonotonicTimeNSec
    ui <- readIORef (asEdit st)
    let c = nextClick (euClick ui) row col now
    edit st (\u -> u { euClick = Just c, euPick = Nothing, euDrag = Nothing })
    pure (clCount c)

-- | The span a press takes: nothing, a word or run, or a line.
pressed :: Int -> String -> Int -> Span
pressed 2 mask i = runAt mask (min (length mask - 1) (i + length (takeWhile (== '\0') (drop i mask))))
pressed 3 mask i = visible mask (lineAt mask i)
pressed _ _ i = (i, i)

-- | A selection in rich mode begins and ends on characters that are shown.
visible :: String -> Span -> Span
visible mask (a, b) = (a', max a' (b - length (takeWhile (== '\0') (reverse (take (b - a') (drop a' mask))))))
  where a' = a + length (takeWhile (== '\0') (take (b - a) (drop a mask)))

-- | Anchor and cursor moved off the hidden characters between them.
shownEnds :: String -> (Int, Int) -> (Int, Int)
shownEnds mask (a, c)
    | a <= c = visible mask (a, c)
    | otherwise = let (lo, hi) = visible mask (c, a) in (hi, lo)

pressComposer :: AppState -> Int -> Int -> IO ()
pressComposer st row col = composerIndexAt st False row col >>= mapM_ (\i -> do
    n <- clicked st row col
    l <- composerLine st
    mask <- composerMask st (lnText l)
    let (a, b) = pressed n mask i
    putComposer st (if n == 1 then moveTo False i l else selectSpan a b l)
    edit st (\u -> u { euDrag = Just (DragComposer n (a, b)) }))

-- | Where a drag to @i@ puts anchor and cursor.
dragged :: Int -> Span -> String -> Int -> (Int, Int)
dragged 1 (a, _) _ i = (a, i)
dragged n first mask i = growBy (pressed n mask) first i

-- Fields of dialogs --------------------------------------------------------

data Field = Field
    { fdKey :: String
    , fdRef :: IORef String
    , fdRow :: Int       -- ^ the field's line in the dialog
    }

field :: AppState -> IO (Maybe Field)
field st = do
    mode <- readIORef (asDialogMode st)
    focus <- readIORef (asLinkFocus st)
    case mode of
        Just (DlgPrompt title _) -> do
            lns <- maybe [] ovLines <$> overlayOf st (DlgPrompt title (\_ -> pure ()))
            pure (Field title (asDialogBuf st) <$> findIndex ("\x25B8 " `isInfixOf`) lns)
        Just DlgInsertLink
            | focus == 0 -> pure (Just (Field "link-text" (asLinkText st) 1))
            | focus == 1 -> pure (Just (Field "link-url" (asLinkUrl st) 2))
        _ -> pure Nothing

fieldLine :: AppState -> Field -> IO Line
fieldLine st f = do
    text <- readIORef (fdRef f)
    FieldCursor key len at anchor <- euField <$> readIORef (asEdit st)
    pure $ if key == fdKey f && len == length text
        then Line text at anchor
        else Line text (length text) Nothing

putField :: AppState -> Field -> Line -> IO ()
putField st f l
    | length (lnText l) > maxDialogBufLen = note st fieldTooLongNote
    | otherwise = do
        writeIORef (fdRef f) (lnText l)
        edit st (\u -> u { euField =
            FieldCursor (fdKey f) (length (lnText l)) (lnCursor l) (lnAnchor l) })

-- | The editing keys of the focused field; 'False' for any other key.
fieldKey :: AppState -> InputEvent -> IO Bool
fieldKey st key = field st >>= maybe (pure False) (\f -> do
    l <- fieldLine st f
    let put x = putField st f x >> pure True
        to extend i = put (moveTo extend i l)
        text = lnText l
    case key of
        KeyChar c | c >= ' ' -> put (replace [c] l)
        KeyBackspace -> put (eraseBack l)
        KeyDelete -> put (eraseForward l)
        KeyLeft -> to False (lnCursor l - 1)
        KeyRight -> to False (lnCursor l + 1)
        KeyShiftLeft -> to True (lnCursor l - 1)
        KeyShiftRight -> to True (lnCursor l + 1)
        KeyHome -> to False 0
        KeyEnd -> to False (length text)
        KeyShiftHome -> to True 0
        KeyShiftEnd -> to True (length text)
        KeyWordLeft -> to False (wordLeft text (lnCursor l))
        KeyWordRight -> to False (wordRight text (lnCursor l))
        KeyShiftWordLeft -> to True (wordLeft text (lnCursor l))
        KeyShiftWordRight -> to True (wordRight text (lnCursor l))
        KeyCtrlA -> put (selectAll l)
        _ -> pure False)

-- | A paste into the focused field, over its selection.
pasteField :: AppState -> IORef String -> String -> IO ()
pasteField st ref new = field st >>= \mf -> case mf of
    Just f -> fieldLine st f >>= putField st f . replace new
    Nothing -> modifyIORef' ref (++ new)

isSecretDialog :: DialogMode -> Bool
isSecretDialog (DlgPassphrase _ _) = True
isSecretDialog (DlgFlow _ _) = True
isSecretDialog _ = False

-- Dialog text --------------------------------------------------------------

-- | The open dialog: its text, and for each screen row of it the screen
-- row, the line it shows and the place of each character in that line.
dialogCells :: AppState -> IO ([String], Int, [(Int, Int, [Maybe Int], String)])
dialogCells st = do
    lay <- readIORef (asLayout st)
    mode <- readIORef (asDialogMode st)
    scroll <- readIORef (asDialogScroll st)
    -- A passphrase dialog is never selected or copied (D25-43).
    ov <- maybe (pure Nothing) (overlayOf st) (mfilter (not . isSecretDialog) mode)
    pure $ case ov of
        Nothing -> ([], 0, [])
        Just o -> cells (ovLines o) (overlayView lay o scroll)
  where
    cells lns view =
        let (r0, c0, _, h) = dvBox view
            rows = dvRows view
            aligned = concat
                [ zip3 (repeat i) (align doc shown) shown
                | (i, doc) <- zip [0 ..] lns, let shown = [ s | (j, s) <- rows, j == i ] ]
            -- Title rows stand first and belong to no line.
            lead = length (takeWhile ((< 0) . fst) rows)
            placed = [ (r0 + 1 + k, i, m, s)
                     | (k, (i, m, s)) <- zip [lead - dvOffset view ..] aligned
                     , k >= 0, k < h - 2 ]
        in (lns, c0 + 2, placed)

-- | The character of @s@ at display column @col@.
charAt :: String -> Int -> Int
charAt s col = length (takeWhile (<= col) (drop 1 (scanl (\w c -> w + displayWidth [c]) 0 s)))

-- | The line and place in it under a screen cell of the dialog.
dialogPos :: AppState -> Int -> Int -> IO (Maybe Pos)
dialogPos st row col = do
    (_, col0, rows) <- dialogCells st
    pure $ case [ (i, m, s) | (r, i, m, s) <- rows, r == row ] of
        (i, m, s) : _ -> Pos i <$> offsetAt m (charAt s (col - col0))
        [] -> Nothing

-- | A place in the field's line as a place in its text.
fieldIndex :: String -> String -> Int -> Int
fieldIndex line text off = max 0 (min (length text) (off - start + hidden))
  where
    start = length (takeWhile (/= '\x25B8') line) + 2
    -- A long value shows "..." and its end.
    hidden = if length text > 500 && "\x25B8 ..." `isInfixOf` line then length text - 503 else 0

pressDialog :: AppState -> Int -> Int -> IO ()
pressDialog st row col = dialogPos st row col >>= mapM_ (\p -> do
    n <- clicked st row col
    mf <- field st
    (lns, _, _) <- dialogCells st
    case mf of
        Just f | fdRow f == poDoc p -> do
            l <- fieldLine st f
            let text = lnText l
                i = fieldIndex (lns !! poDoc p) text (poOff p)
                (a, b) = pressed n text i
            putField st f (if n == 1 then moveTo False i l else selectSpan a b l)
            edit st (\u -> u { euDrag = Just (DragField n (a, b)) })
        _ -> edit st (\u -> u { euDrag = Just (DragPick p) }))

-- Messages -----------------------------------------------------------------

shownSession :: AppState -> IO Int
shownSession st = maybe (-1) fst . coShown <$> readIORef (asComposer st)

chatPos :: AppState -> Int -> Int -> IO (Maybe Pos)
chatPos st row col = do
    lay <- readIORef (asLayout st)
    cache <- readIORef (asPane st)
    let (row0, col0, _, h) = Layout.chatPaneBounds lay
        cells = shownCells cache h
        docs = map snd (paneEntries cache)
    pure $ case drop (row - row0) cells of
        (i, m) : _ | row >= row0 -> Pos i <$> offsetAt m (charAt (rowText (docs !! i) m) (col - col0))
        _ -> Nothing

pressChat :: AppState -> Int -> Int -> IO ()
pressChat st row col = chatPos st row col >>= mapM_ (\p -> do
    _ <- clicked st row col
    edit st (\u -> u { euDrag = Just (DragPick p) }))

-- | The held button has moved.
dragText :: AppState -> Int -> Int -> IO ()
dragText st row col = edit st (\u -> u { euHeld = (row, col) }) >> readIORef (asEdit st) >>= \ui -> case euDrag ui of
    Just (DragComposer n first) -> composerIndexAt st True row col >>= mapM_ (\i -> do
        l <- composerLine st
        mask <- composerMask st (lnText l)
        let (a, c) = shownEnds mask (dragged n first mask i)
        putComposer st (selectSpan a c l))
    Just (DragField n first) -> field st >>= mapM_ (\f -> dialogPos st row col >>= mapM_ (\p -> do
        l <- fieldLine st f
        (lns, _, _) <- dialogCells st
        when (poDoc p == fdRow f) $ do
            let (a, c) = dragged n first (lnText l) (fieldIndex (lns !! poDoc p) (lnText l) (poOff p))
            putField st f (selectSpan a c l)))
    Just (DragPick from) -> do
        dlg <- readIORef (asDialogMode st)
        sid <- shownSession st
        at <- maybe (chatPos st row col) (const (dialogPos st row col)) dlg
        forM_ at $ \p -> do
            let pick = maybe (PickChat sid from p) (const (PickDialog from p)) dlg
            when (p /= from || euPick ui /= Nothing) $ edit st (\u -> u { euPick = Just pick })
    Nothing -> pure ()

-- | A drag in the message box goes one wrapped row further, to column
-- @col@; the box scrolls to keep it in view.
composerDragRow :: AppState -> Int -> Int -> IO ()
composerDragRow st delta col = readIORef (asEdit st) >>= \ui -> case euDrag ui of
    Just (DragComposer n first) -> do
        l <- composerLine st
        mask <- composerMask st (lnText l)
        rich <- readIORef (asRichText st)
        lay <- readIORef (asLayout st)
        let (_, col0, _, _) = Layout.inputEntryBounds lay
            x = max 0 (col - col0)
            buf = lnText l
            i | rich = let r = richLayout lay buf
                       in richCursorIndexForLineColumn r (richCursorLineIndex r (lnCursor l) + delta) x
              | otherwise = let p = plainLayout lay buf
                            in cursorIndexForLineColumn p (cursorLineIndex p (lnCursor l) + delta) x
            (a, c) = shownEnds mask (dragged n first mask i)
        putComposer st (selectSpan a c l)
    _ -> pure ()

-- | Shift+Up and Down with an empty message box: whole messages.
selectMessages :: AppState -> Int -> IO ()
selectMessages st delta = do
    cache <- readIORef (asPane st)
    sid <- shownSession st
    lay <- readIORef (asLayout st)
    ui <- readIORef (asEdit st)
    let newest = length (paneEntries cache) - 1
        (anchor, at) = case euPick ui of
            Just (PickMessages s a h) | s == sid -> (a, max 0 (min newest (h + delta)))
            _ -> (newest, newest)
    when (newest >= 0) $ do
        edit st (\u -> u { euPick = Just (PickMessages sid anchor at) })
        writeIORef (asChatScroll st) (entrySpan cache (lChatH lay) at)

-- | The selected text of messages or a dialog, as the screen shows it.
pickedText :: AppState -> Pick -> IO (Maybe String)
pickedText st pick = do
    cache <- readIORef (asPane st)
    sid <- shownSession st
    (lns, _, _) <- dialogCells st
    mode <- readIORef (asDialogMode st)
    let entries = paneEntries cache
        joined = case mode of
            Just (DlgModal m) -> mdJoined m
            _ -> []
        -- One message: its text; several: each with time and name.
        whole a b e = drop (if a == b then length (entryPrefix e) else 0)
            (shownText cache e { heText = copied (heText e) })
        text = case pick of
            PickDialog a b -> perLine (copyText joined lns (a, b))
            PickChat s a b | s == sid ->
                perLine (copyMessages [ (length (entryPrefix e), t) | (e, t) <- entries ] (a, b))
            PickMessages s a b | s == sid ->
                intercalate "\n" [ whole a b e
                                 | (i, (e, _)) <- zip [0 ..] entries, i >= min a b, i <= max a b ]
            _ -> ""
        -- A break between two messages or lines stays.
        perLine = intercalate "\n" . map copied . splitOn '\n'
    pure (if null text then Nothing else Just text)

-- Copy, cut and paste ------------------------------------------------------

copyOut :: AppState -> String -> IO ()
copyOut st text = do
    putStr (clipboardSequence text)
    hFlush stdout
    edit st (\u -> u { euClip = text })
    modifyIORef' (asCover st) (\u -> u { cuCopied = True })
    note st "Copy requested (your terminal may ignore it)"

-- | Copy, or with @andCut@ cut, the selection.
copy :: AppState -> Bool -> IO ()
copy st andCut = do
    ui <- readIORef (asEdit st)
    mf <- field st
    mode <- readIORef (asDialogMode st)
    picked <- maybe (pure Nothing) (pickedText st) (euPick ui)
    let none = note st (if andCut then "Nothing selected: nothing was cut" else nothingSelected)
        take' l put
            | andCut = either (const none) (\(s, rest) -> copyOut st s >> put rest) (cut l)
            | otherwise = either (const none) (copyOut st) (selectedText l)
    case (picked, mf, mode) of
        (Just s, _, _) | not andCut -> copyOut st s
        (_, Just f, _) -> fieldLine st f >>= \l -> take' l (putField st f)
        (_, _, Just d) | isSecretDialog d -> note st "A passphrase cannot be copied or cut"
        (_, Nothing, Just _) -> none
        (_, Nothing, Nothing) -> do
            l <- composerLine st
            rich <- readIORef (asRichText st)
            -- With its marks closed, never one mark alone.
            let marked s = fromMaybe s
                    (if rich then lineSpan l >>= \(a, b) -> copySpan a b (lnText l) else Nothing)
            either (const none) (\s -> copyOut st (marked s) >> when andCut
                    (whenComposer st (composerReplace st "" l)))
                (selectedText l)

-- | The right-click menu.  Its buttons send the same keys, once the dialog
-- under it is back.
openMenu :: AppState -> (InputEvent -> IO ()) -> IO ()
openMenu st send = do
    under <- readIORef (asDialogMode st)
    let back = writeIORef (asDialogMode st) under
        item label key = (label, back >> send key)
        secret = maybe False isSecretDialog under
        items = [ item "Cut" KeyCtrlX | not secret ] ++ [ item "Copy" KeyCtrlC | not secret ]
            ++ [ item "Paste" KeyCtrlV, item "Select all" KeyCtrlA ]
    case under of
        Just (DlgFull _) -> pure ()
        Just (DlgModal m) | mdId m == "edit-menu" -> pure ()
        _ -> writeIORef (asDialogMode st) (Just (DlgModal
            (Modal "edit-menu" "Edit" [] items Nothing back Nothing [] [])))

-- | Copy, cut, paste, the menu and Esc on a selection.  'True' when the key
-- is used up.
editingKey :: AppState -> (InputEvent -> IO ()) -> InputEvent -> IO Bool
editingKey st send key = do
    ui <- readIORef (asEdit st)
    anchor <- readIORef (asSelectionStart st)
    mode <- readIORef (asDialogMode st)
    when (forgets key) $ edit st (\u -> u { euPick = Nothing })
    case key of
        KeyCtrlC -> copy st False >> pure True
        KeyCtrlX -> copy st True >> pure True
        KeyCtrlV -> do
            if null (euClip ui) then note st "Nothing copied yet" else send (KeyPaste (euClip ui))
            pure True
        KeyMouseRight _ _ -> openMenu st send >> pure True
        KeyEscape
            | Just _ <- euPick ui -> edit st (\u -> u { euPick = Nothing }) >> pure True
            | Nothing <- mode, Just _ <- anchor -> writeIORef (asSelectionStart st) Nothing >> pure True
        _ -> pure False
  where
    forgets k = case k of
        KeyChar _ -> True
        KeyBackspace -> True
        KeyDelete -> True
        KeyTab -> True
        KeyPaste _ -> True
        _ -> False

-- Drawing ------------------------------------------------------------------

-- | A field's line draws its own block cursor at the end; elsewhere the
-- block is dropped and 'markDialog' marks the cell.
fieldOverlay :: AppState -> Overlay -> IO Overlay
fieldOverlay st ov = field st >>= maybe (pure ov) (\f -> do
    l <- fieldLine st f
    let inside = lnCursor l < length (lnText l)
        drop' (i, s)
            | i == fdRow f, inside = filter (/= '\x2588') s
            | otherwise = s
    pure ov { ovLines = map drop' (zip [0 ..] (ovLines ov)) })

-- | The dialog's rows with selection and field cursor inverted.
markDialog :: AppState -> Paint -> IO Paint
markDialog st paint = do
    ui <- readIORef (asEdit st)
    mf <- field st
    (lns, col0, rows) <- dialogCells st
    fieldMarks <- case mf of
        Nothing -> pure []
        Just f -> do
            l <- fieldLine st f
            let line = concat (take 1 (drop (fdRow f) lns))
                sel = maybe (lnCursor l, lnCursor l + 1) id (lineSpan l)
                shown i = let j = fieldIndex line (lnText l) i
                          in i >= length (takeWhile (/= '\x25B8') line) + 2 && j >= fst sel && j < snd sel
                wanted = lineSpan l /= Nothing || lnCursor l < length (lnText l)
            pure [ (fdRow f, shown) | wanted ]
    let pickMarks = case euPick ui of
            Just (PickDialog a b) ->
                [ (d, \i -> maybe False (\(x, y) -> i >= x && i < y) (spanIn (a, b) d (length doc)))
                | (d, doc) <- zip [0 ..] lns ]
            _ -> []
        marks = fieldMarks ++ pickMarks
        rowCols r = concat
            [ [ col0 + w + e
              | (Just i, c, w) <- zip3 m s (scanl (\w c -> w + displayWidth [c]) 0 s)
              , any (\(d', p) -> d' == d && p i) marks, e <- [0 .. displayWidth [c] - 1] ]
            | (r', d, m, s) <- rows, r' == r ]
    pure paint { paintRows = [ (r, c, invertAt c (rowCols r) s) | (r, c, s) <- paintRows paint ] }

-- | Invert the cells of a painted row that starts at column @c0@, stepping
-- over the colour sequences in it.
invertAt :: Int -> [Int] -> String -> String
invertAt _ [] s = s
invertAt c0 cells s = go c0 s
  where
    go _ [] = []
    go c ('\ESC' : more) = let (a, b) = break (== 'm') more
                           in '\ESC' : a ++ take 1 b ++ go c (drop 1 b)
    go c (x : more)
        | c `elem` cells = "\ESC[7m" ++ x : "\ESC[27m" ++ go (c + displayWidth [x]) more
        | otherwise = x : go (c + displayWidth [x]) more

-- | The message rows with the selection marked.
markChatRows :: AppState -> Int -> [[RichChar]] -> IO [[RichChar]]
markChatRows st height rows = do
    ui <- readIORef (asEdit st)
    cache <- readIORef (asPane st)
    sid <- shownSession st
    let lengths = [ (length (entryPrefix e), length t) | (e, t) <- paneEntries cache ]
        marked i o = case euPick ui of
            Just (PickChat s a b) | s == sid ->
                maybe False (\(x, y) -> o >= x && o < y)
                    (uncurry (messageSpan (a, b) i) (lengths !! i))
            Just (PickMessages s a b) | s == sid -> i >= min a b && i <= max a b
            _ -> False
        mark (i, m) row = zipWith (one i) (m ++ repeat Nothing) row
        one i (Just o) ch | marked i o = ch { rcStyle = (rcStyle ch) { rsSelected = True } }
        one _ _ ch = ch
    pure (zipWith mark (shownCells cache height) rows ++ drop (length (shownCells cache height)) rows)

-- Links --------------------------------------------------------------------

-- | A press on a link of a message that was not dragged opens its dialog.
releasePointer :: AppState -> IO ()
releasePointer st = do
    ui <- readIORef (asEdit st)
    edit st (\u -> u { euDrag = Nothing })
    mode <- readIORef (asDialogMode st)
    cache <- readIORef (asPane st)
    case (euDrag ui, euPick ui, mode) of
        (Just (DragPick (Pos i off)), Nothing, Nothing) ->
            mapM_ (openLinkView st) (linkAt cache i (Just off))
        _ -> pure ()

-- | Enter on a selected message: its first link.  'False' when no message
-- is selected.
openSelectedLink :: AppState -> IO Bool
openSelectedLink st = do
    ui <- readIORef (asEdit st)
    cache <- readIORef (asPane st)
    sid <- shownSession st
    case euPick ui of
        Just (PickMessages s _ i) | s == sid -> do
            maybe (note st "No link in that message") (openLinkView st) (linkAt cache i Nothing)
            pure True
        _ -> pure False

-- | The address as it really is, and what may be done with it.
openLinkView :: AppState -> String -> IO ()
openLinkView st url = do
    writeIORef (asDialogScroll st) 0
    writeIORef (asDialogMode st) (Just (DlgModal (Modal "link" "Link" body actions Nothing (pure ()) Nothing [] [])))
  where
    body =
        [ shownAddress url, ""
        , "Site: " ++ shownAddress (siteOf url), ""
        , "If you open it, the site will see your internet address." ]
    close = writeIORef (asDialogMode st) Nothing
    actions = [ ("Copy address", close >> copyOut st (copied url))
              , ("Open in browser", close >> open') ]
    open' = openAddress "xdg-open" url >>= note st . either refusal (const "Opening the link in your browser")
    refusal NotAWebAddress = "Not opened: only http and https addresses are opened"
    refusal NoOpener = "Not opened: xdg-open is not installed. Copy the address instead."
