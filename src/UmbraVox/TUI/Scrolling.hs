-- SPDX-License-Identifier: Apache-2.0
-- | The mouse on what scrolls: where each scrollbar is, and moving it by
-- the thumb, the track or the wheel.
module UmbraVox.TUI.Scrolling
    ( pressScrollbar
    , dragScrollbar
    , wheelPane
    , dragTick
    ) where

import Control.Monad (forM_, when)
import Data.IORef (modifyIORef', readIORef, writeIORef)
import qualified Data.Map.Strict as Map

import UmbraVox.TUI.ChatWrap (PaneView(..))
import UmbraVox.TUI.Dialog (DialogView(..), overlayScrollbarBounds, overlayView)
import UmbraVox.TUI.Draft (syncComposer)
import UmbraVox.TUI.Editing (composerDragRow, dragText)
import qualified UmbraVox.TUI.InputBuffer as InputBuffer
import qualified UmbraVox.TUI.Layout as Layout
import UmbraVox.TUI.Overlay (overlayOf)
import UmbraVox.TUI.Render (paneNow, render)
import qualified UmbraVox.TUI.RichText as RichText
import UmbraVox.TUI.Scrollbar
import UmbraVox.TUI.Types

-- | The scrollbar of @target@ as it is now; 'Nothing' when it is not there.
barFor :: AppState -> ScrollTarget -> IO (Maybe Bar)
barFor st target = do
    lay <- readIORef (asLayout st)
    case target of
        ScrollDialog -> dialogBar st lay
        ScrollContacts -> do
            total <- Map.size <$> readIORef (cfgSessions (asConfig st))
            off <- readIORef (asContactScroll st)
            let (row0, _, _, _) = Layout.contactsPaneBounds lay
            pure (Just (Bar (lLeftW lay - 1) row0 (Layout.contactRows lay) total off))
        ScrollChat -> do
            view <- syncComposer st >>= paneNow st lay
            let (row0, _, _, len) = Layout.chatPaneBounds lay
                total = pvTotal view
            pure (Just (Bar (lCols lay - 1) row0 len total (max 0 (total - len - pvScroll view))))
        ScrollInput -> do
            (total, maxOff) <- inputExtent st lay
            below <- readIORef (asInputScroll st)
            let (row0, _, _, len) = Layout.inputEntryBounds lay
            pure (Just (Bar (lCols lay - 1) row0 len total (max 0 (maxOff - below))))

dialogBar :: AppState -> Layout -> IO (Maybe Bar)
dialogBar st lay = do
    dlg <- readIORef (asDialogMode st)
    ov <- maybe (pure Nothing) (overlayOf st) dlg
    off <- readIORef (asDialogScroll st)
    pure $ do
        view <- (\o -> overlayView lay o off) <$> ov
        let total = length (dvRows view)
        (col, top, bot) <- overlayScrollbarBounds lay total off
        pure (Bar col top (bot - top + 1) total (dvOffset view))

-- | The lines of the message box and how far it scrolls.
inputExtent :: AppState -> Layout -> IO (Int, Int)
inputExtent st lay = do
    buf <- readIORef (asInputBuf st)
    rich <- readIORef (asRichText st)
    let (_, _, bodyW, rows) = Layout.inputEntryBounds lay
        maxOff
            | rich = RichText.richMaxScroll (RichText.computeRichInputLayout bodyW rows buf)
            | otherwise = InputBuffer.iblMaxScroll (InputBuffer.computeInputBufferLayout bodyW rows buf)
    pure (rows + maxOff, maxOff)

-- | Show @target@ from line @off@ on.
scrollTo :: AppState -> ScrollTarget -> Bar -> Int -> IO ()
scrollTo st target bar off = case target of
    ScrollDialog -> writeIORef (asDialogScroll st) new
    ScrollContacts -> writeIORef (asContactScroll st) new
    ScrollChat -> writeIORef (asChatScroll st) below
    ScrollInput -> writeIORef (asInputScroll st) below
  where
    maxOff = max 0 (barTotal bar - barLen bar)
    new = max 0 (min maxOff off)
    below = maxOff - new

-- | A press on one of the scrollbars of @targets@: the thumb is held, the
-- track pages.  'False' when the press is on none.
pressScrollbar :: AppState -> [ScrollTarget] -> Int -> Int -> IO Bool
pressScrollbar st targets row col = do
    writeIORef (asDrag st) Nothing
    go targets
  where
    go [] = pure False
    go (target : rest) = do
        found <- barFor st target
        case found of
            Just bar | onBar bar row col -> do
                case press bar row of
                    Left grab -> writeIORef (asDrag st) (Just (target, grab))
                    Right off -> scrollTo st target bar off
                pure True
            _ -> go rest

-- | The pointer moved with the button down: the held thumb follows it, in
-- whatever column it is.  A dialog holds back what is under it.
dragScrollbar :: AppState -> Int -> IO ()
dragScrollbar st row = do
    held <- readIORef (asDrag st)
    dlg <- readIORef (asDialogMode st)
    forM_ held $ \(target, grab) -> when (maybe True (const (target == ScrollDialog)) dlg) $ do
        found <- barFor st target
        forM_ found $ \bar -> scrollTo st target bar (dragTo bar grab row)

-- | The wheel over the main screen moves what is under the pointer by
-- @delta@ lines; negative is up, towards older lines.
wheelPane :: AppState -> Int -> Int -> Int -> IO ()
wheelPane st row col delta = do
    lay <- readIORef (asLayout st)
    let inside (r0, c0, w, h) = row >= r0 && row < r0 + h && col >= c0 && col < c0 + w
        (contactsRow0, contactsCol0, contactsW, contactsH) = Layout.contactsPaneBounds lay
        target
            | inside (contactsRow0, contactsCol0, contactsW, contactsH) = Just ScrollContacts
            | inside (Layout.chatPaneBounds lay) = Just ScrollChat
            | inside (Layout.inputEntryBounds lay) = Just ScrollInput
            | otherwise = Nothing
    forM_ target $ \t -> do
        found <- barFor st t
        forM_ found $ \bar -> scrollTo st t bar (barOffset bar + delta)

-- | A tick while the button is held: a drag that left what it selects in
-- scrolls it one row on, and goes on selecting.
dragTick :: AppState -> IO ()
dragTick st = do
    ui <- readIORef (asEdit st)
    dlg <- readIORef (asDialogMode st)
    lay <- readIORef (asLayout st)
    let (row, col) = euHeld ui
        -- One row towards the pointer, and the row at that edge.
        past (top, len)
            | row < top = Just (-1, top)
            | row >= top + len = Just (1, top + len - 1)
            | otherwise = Nothing
        rows (r0, _, _, h) = (r0, h)
        on target area = forM_ (past area) $ \(delta, edge) -> do
            found <- barFor st target
            forM_ found $ \bar -> scrollTo st target bar (barOffset bar + delta)
            render st
            dragText st edge col
            -- The pointer stays where it is, for the next tick.
            modifyIORef' (asEdit st) (\u -> u { euHeld = (row, col) })
    case (euDrag ui, dlg) of
        (Just (DragPick _), Nothing) -> on ScrollChat (rows (Layout.chatPaneBounds lay))
        (Just (DragPick _), Just _) -> do
            bar <- barFor st ScrollDialog
            mapM_ (\b -> on ScrollDialog (barTop b, barLen b)) bar
        (Just (DragComposer _ _), Nothing) -> do
            let (r0, h) = rows (Layout.inputEntryBounds lay)
            forM_ (past (r0, h)) $ \(delta, _) -> do
                composerDragRow st delta col
                render st
        _ -> pure ()
