-- SPDX-License-Identifier: Apache-2.0
-- | Scrollbars and dialog boxes: wheel direction, dragging a thumb, paging
-- on a track, and titles and buttons of every dialog at several sizes.
module Test.TUI.Scroll (runTests) where

import Control.Monad (forM, forM_)
import Data.IORef (readIORef, writeIORef)
import Data.List (isInfixOf, isSuffixOf)

import Test.TUI.Screens (Screen, base, dialogs, shot, textAt)
import Test.TUI.Sim.Util
import Test.Util (assertEq)
import UmbraVox.TUI.Ascii (Scan(..), scan)
import UmbraVox.TUI.Dialog
import UmbraVox.TUI.Input (handleEvent, handleNewConnDlg)
import UmbraVox.TUI.Layout (calcLayout, chatPaneBounds, contactsToolbarLabels)
import UmbraVox.TUI.Overlay (overlayOf)
import UmbraVox.TUI.Text (displayWidth)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = do
    putStrLn "[scroll] scrollbars and dialog boxes"
    and <$> sequence
        [ testWheelDirection, testThumbDrag, testTrackPages, testContactsReachEnd
        , testWheelKeepsSelection, testConnectTitle
        , testDialogThumb, testEveryTitle, testEveryDialogBox ]

size :: (Int, Int)
size = (24, 80)

-- | A chat of 200 lines, drawn at 80x24.
chat :: IO AppState
chat = do
    st <- mkTestState
    _ <- addTestSessionWithHistory (asConfig st) "peer" [ "line " ++ show i | i <- [1 .. 200 :: Int] ]
    writeIORef (asFocus st) ChatPane
    _ <- shot st size
    pure st

-- | The rows of column @col@ that hold the thumb of a scrollbar.
thumbRows :: Screen -> Int -> [Int] -> [Int]
thumbRows sc col rows = [ r | r <- rows, textAt sc r col col == "\x2588" ]

chatScrollbar :: AppState -> IO (Int, [Int], [Int])
chatScrollbar st = do
    sc <- shot st size
    lay <- readIORef (asLayout st)
    let (r0, _, _, h) = chatPaneBounds lay
        rows = [r0 .. r0 + h - 1]
        col = snd size - 1
    pure (col, rows, thumbRows sc col rows)

testWheelDirection :: IO Bool
testWheelDirection = do
    st <- chat
    handleEvent st (KeyMouseScrollUp 5 50)
    up <- readIORef (asChatScroll st)
    handleEvent st (KeyMouseScrollDown 5 50)
    down <- readIORef (asChatScroll st)
    assertEq "wheel up shows older messages, wheel down newer" (3, 0) (up, down)

testThumbDrag :: IO Bool
testThumbDrag = do
    st <- chat
    writeIORef (asChatScroll st) 90
    (col, rows, thumb) <- chatScrollbar st
    case thumb of
        [] -> assertEq "a thumb is drawn" True False
        (top : _) -> do
            handleEvent st (KeyMouseLeft top col)
            handleEvent st (KeyMouseDrag top col)
            held <- readIORef (asChatScroll st)
            a <- assertEq "pressing the thumb and staying moves nothing" 90 held
            handleEvent st (KeyMouseDrag (top + 3) 3)
            away <- readIORef (asChatScroll st)
            b <- assertEq "the drag goes on away from the column" True (away < 90)
            handleEvent st (KeyMouseDrag (last rows + 9) col)
            end <- readIORef (asChatScroll st)
            c <- assertEq "past the end it stops at the newest" 0 end
            handleEvent st (KeyMouseRelease top col)
            handleEvent st (KeyMouseDrag (minimum rows) col)
            after <- readIORef (asChatScroll st)
            d <- assertEq "after the release a drag does not move it" 0 after
            pure (a && b && c && d)

testTrackPages :: IO Bool
testTrackPages = do
    st <- chat
    (col, rows, _) <- chatScrollbar st
    handleEvent st (KeyMouseLeft (minimum rows) col)
    off <- readIORef (asChatScroll st)
    assertEq "a click on the track above the thumb goes up a page" (length rows) off

testContactsReachEnd :: IO Bool
testContactsReachEnd = do
    st <- mkTestState
    forM_ [1 .. 40 :: Int] $ \i -> addTestSession (asConfig st) ("c" ++ show i ++ "x")
    _ <- shot st size
    lay <- readIORef (asLayout st)
    let col = lLeftW lay - 1
        visible = max 1 (lChatH lay - lIdentityH lay - 1 - length (contactsToolbarLabels (lLeftW lay - 2)))
    sc <- shot st size
    case thumbRows sc col [2 .. visible + 1] of
        [] -> assertEq "the contact list has a thumb" True False
        (top : _) -> do
            handleEvent st (KeyMouseLeft top col)
            handleEvent st (KeyMouseDrag 40 col)
            end <- shot st size
            off <- readIORef (asContactScroll st)
            a <- assertEq "the list drags to its end" (40 - visible) off
            b <- assertEq "and the last contact is shown" True
                (any (\r -> "c40x" `isInfixOf` textAt end r 1 (lLeftW lay)) [2 .. visible + 1])
            pure (a && b)

testWheelKeepsSelection :: IO Bool
testWheelKeepsSelection = do
    st <- mkTestState
    forM_ [1 .. 40 :: Int] $ \i -> addTestSession (asConfig st) ("c" ++ show i ++ "x")
    _ <- shot st size
    forM_ [1 .. 5 :: Int] $ \_ -> handleEvent st (KeyMouseScrollDown 4 5)
    _ <- shot st size
    sel <- readIORef (asSelected st)
    off <- readIORef (asContactScroll st)
    a <- assertEq "the wheel scrolls the list and keeps the conversation" (0, 15) (sel, off)
    handleEvent st KeyDown
    _ <- shot st size
    sel' <- readIORef (asSelected st)
    off' <- readIORef (asContactScroll st)
    b <- assertEq "an arrow key brings the selection into view" (1, 1) (sel', off')
    pure (a && b)

testConnectTitle :: IO Bool
testConnectTitle = do
    st <- mkTestState
    handleNewConnDlg st (KeyChar '2')
    dlg <- readIORef (asDialogMode st)
    assertEq "the typed-address prompt has a short title"
        "DlgPrompt \"Connect by address\" <callback>" (maybe "" show dlg)

testDialogThumb :: IO Bool
testDialogThumb = do
    st <- mkTestState
    writeIORef (asDialogMode st) (Just DlgHelp)
    _ <- shot st size
    lay <- readIORef (asLayout st)
    let total = length (dvRows (dialogView lay helpOverlayLines 0))
    case overlayScrollbarBounds lay total 0 of
        Nothing -> assertEq "help scrolls at 80x24" True False
        Just (col, top, bot) -> do
            handleEvent st (KeyMouseLeft bot col)
            paged <- readIORef (asDialogScroll st)
            a <- assertEq "a click on the track pages down" (bot - top + 1) paged
            sc <- shot st size
            case thumbRows sc col [top .. bot] of
                [] -> assertEq "help has a thumb" True False
                (grab : _) -> do
                    handleEvent st (KeyMouseLeft grab col)
                    handleEvent st (KeyMouseDrag grab col)
                    held <- readIORef (asDialogScroll st)
                    b <- assertEq "pressing the thumb and staying moves nothing" paged held
                    handleEvent st (KeyMouseDrag 1 1)
                    home <- readIORef (asDialogScroll st)
                    c <- assertEq "dragged past the top it shows the start" 0 home
                    pure (a && b && c)

-- | Text of a drawn row without its colour sequences.
plain :: String -> String
plain ('\ESC' : rest) = plain (drop 1 (dropWhile (/= 'm') rest))
plain (c : rest) = c : plain rest
plain [] = []

asciiRow :: String -> String
asciiRow = go Plain
  where
    go _ [] = []
    go s (c : cs) = let (s', out) = scan s c in out ++ go s' cs

allSizes :: [(Int, Int)]
allSizes = [(24, 80), (30, 100), (60, 200)]

-- | Every title a dialog is opened with.
titles :: [String]
titles =
    [ "a title far too long for the border of a dialog at the smallest size, shown in the body"
    , "Connect by address", "Relays", "Create group", "Relay for contacts", "Group", "Clear history?"
    , "Add Contact", "Import list", "Rename contact", "Selection color", "Import Identity Key"
    , "Invite to group", "Remove from group", "Unlock: enter the passphrase"
    , "Reset identity: enter the passphrase" ]

testEveryTitle :: IO Bool
testEveryTitle = do
    bad <- forM [ (s, t) | s <- allSizes, t <- titles ] $ \(s@(rows, cols), t) -> do
        let lay = calcLayout rows cols
            paint = paintOverlay lay (overlay t ["Enter value:", "", "[ OK ]  [ Cancel ]"]) 0
            (_, _, w, _) = paintBox paint
            drawn = [ plain x | (_, _, x) <- paintRows paint ]
            top = concat (take 1 drawn)
            inner = unwords (concatMap (words . filter (/= '\x2502')) (drop 1 drawn))
            whole = t `isInfixOf` top || unwords (words t) `isInfixOf` inner
        pure $ map (\what -> (s, t, what :: String)) $ [ "title not whole" | not whole ]
            ++ [ "title touches [X]" | not (" [X]\x2510" `isSuffixOf` top) ]
            ++ [ "row width" | any ((/= w) . displayWidth) drawn ]
    assertEq "every title is whole, clear of [X], in a box of one width" [] (take 6 (concat bad))

-- | A label such as @[ OK ]@ in a line.
hasButton :: String -> Bool
hasButton l = "[ " `isInfixOf` l && " ]" `isInfixOf` l

-- | The column (from 0) and label of each @[ label ]@ in a drawn row.
buttonsAt :: String -> [(Int, String)]
buttonsAt = go 0
  where
    go _ [] = []
    go col ('[' : ' ' : rest)
        | (label, ']' : after) <- break (== ']') rest =
            (col, reverse (dropWhile (== ' ') (reverse label))) : go (col + displayWidth label + 3) after
    go col (c : rest) = go (col + displayWidth [c]) rest

testEveryDialogBox :: IO Bool
testEveryDialogBox = do
    st <- base
    bad <- forM [ (s, d) | s <- allSizes, d <- dialogs ] $ \(s@(rows, cols), (name, dlg)) -> do
        let lay = calcLayout rows cols
        writeIORef (asDialogMode st) (Just dlg)
        Just ov <- overlayOf st dlg
        let paint = paintOverlay lay ov 0
            (_, _, w, _) = paintBox paint
            drawn = [ plain x | (_, _, x) <- paintRows paint ]
            footer = reverse (ovLines ov)
            gap = case footer of
                (l : _) | hasButton l -> all (null . words) (take 1 (dropWhile hasButton footer))
                _ -> True
            -- Scrolled to the end, every button of the dialog's last rows
            -- is where a click finds it.
            view = overlayView lay ov 100000
            (r0, c0, _, h) = dvBox view
            end = [ plain x | (_, _, x) <- paintRows (paintOverlay lay ov 100000) ]
            unhit = [ label | (i, line) <- zip [1 .. h - 2] (drop 1 end)
                    , (col, label) <- buttonsAt line
                    , fmap snd (viewButtonAt view (r0 + i) (c0 + col + 1)) /= Just label ]
            wanted = case footer of
                (l : _) | hasButton l -> map snd (concatMap buttonsAt (takeWhile hasButton footer))
                _ -> []
            missing = filter (`notElem` concatMap (map snd . buttonsAt) end) wanted
        pure $ map (\what -> (s, name, what :: String)) $ [ "row width" | any ((/= w) . displayWidth) drawn ]
            ++ [ "ascii width" | any ((/= w) . displayWidth . asciiRow) drawn ]
            ++ [ "no blank row above the buttons" | not gap ]
            ++ [ "click misses " ++ b | b <- unhit ]
            ++ [ "button out of reach " ++ b | b <- missing ]
    assertEq "every dialog: rows of the box's width, a blank row above the buttons" [] (concat bad)
