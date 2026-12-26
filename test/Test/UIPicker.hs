-- SPDX-License-Identifier: Apache-2.0
-- | The emoji picker by keys and mouse, and choices that are drawn in other
-- dialogs.
module Test.UIPicker (runTests, clickText, dialogRows) where

import Data.IORef (readIORef, writeIORef)
import Data.List (findIndex, isInfixOf, isPrefixOf, nub, tails)

import Test.TUI.Sim.Util
import Test.Util (assertEq)
import UmbraVox.TUI.Dialog (DialogView(..), overlayView)
import UmbraVox.TUI.EmojiPicker (emojiByCategory)
import UmbraVox.TUI.Input (handleEvent)
import UmbraVox.TUI.Overlay (overlayOf)
import UmbraVox.TUI.Render (render)
import UmbraVox.TUI.RuntimeCommand (runRuntimeCommand)
import UmbraVox.TUI.Text (displayWidth)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = do
    putStrLn "[ui-picker] choosing by keys and mouse"
    and <$> sequence
        [ testLetters, testSearch, testArrows, testClicks, testAligned, testOtherChoices ]

-- | The rows of the open dialog with the screen row and column each starts
-- at.
dialogRows :: AppState -> IO [(Int, Int, String)]
dialogRows st = do
    lay <- readIORef (asLayout st)
    scroll <- readIORef (asDialogScroll st)
    mode <- readIORef (asDialogMode st)
    ov <- maybe (pure Nothing) (overlayOf st) mode
    pure $ case ov of
        Nothing -> []
        Just o ->
            let view = overlayView lay o scroll
                (r0, c0, _, h) = dvBox view
            in [ (r0 + 1 + k, c0 + 2, s)
               | (k, (_, s)) <- zip [0 ..] (take (h - 2) (drop (dvOffset view) (dvRows view))) ]

-- | Click the cell @into@ columns after the start of the first @text@ drawn.
clickText :: AppState -> String -> Int -> IO Bool
clickText st text into = do
    rows <- dialogRows st
    case [ (r, c + displayWidth before + into)
         | (r, c, s) <- rows, Just i <- [findIndex (text `isPrefixOf`) (tails s)]
         , let before = take i s ] of
        (r, c) : _ -> handleEvent st (KeyMouseLeft r c) >> pure True
        [] -> pure False

picker :: IO AppState
picker = do
    st <- mkChatState
    writeIORef (asRichText st) False
    writeIORef (asFocus st) ChatPane
    render st
    runRuntimeCommand st CmdInsertEmoji
    pure st

value :: AppState -> IO String
value = readIORef . asInputBuf

open :: AppState -> IO Bool
open st = (== Just DlgEmojiPicker) <$> readIORef (asDialogMode st)

nth :: Int -> Int -> String
nth cat i = fst (emojiByCategory cat !! i)

testLetters :: IO Bool
testLetters = do
    st <- picker
    handleEvent st (KeyChar 'b')
    assertEq "a letter still picks" (nth 0 1) =<< value st

testSearch :: IO Bool
testSearch = do
    st <- picker
    mapM_ (handleEvent st) (map KeyChar "/fire")
    a <- assertEq "after '/' letters type the search" ("fire", "")
        =<< ((,) <$> readIORef (asEmojiSearch st) <*> value st)
    handleEvent st KeyEscape
    b <- assertEq "Esc leaves the search, not the picker" (True, "")
        =<< ((,) <$> open st <*> readIORef (asEmojiSearch st))
    mapM_ (handleEvent st) (map KeyChar "/collision")
    handleEvent st KeyEnter
    c <- assertEq "Enter inserts the found one" "\x1F4A5" =<< value st
    st2 <- picker
    _ <- clickText st2 "Search: [" 10
    mapM_ (handleEvent st2) (map KeyChar "dizzy")
    d <- assertEq "a click on the box starts a search too" "dizzy" =<< readIORef (asEmojiSearch st2)
    pure (a && b && c && d)

testArrows :: IO Bool
testArrows = do
    st <- picker
    mapM_ (handleEvent st) [KeyRight, KeyDown, KeyEnter]
    a <- assertEq "arrows move, Enter inserts" (nth 0 7) =<< value st
    st2 <- picker
    mapM_ (handleEvent st2) [KeyTab, KeyTab, KeyShiftTab, KeyEnter]
    b <- assertEq "Tab and Shift+Tab change the category" (nth 1 0) =<< value st2
    st3 <- picker
    handleEvent st3 KeyShiftTab
    c <- assertEq "and go round" 7 =<< readIORef (asEmojiCategory st3)
    st4 <- picker
    handleEvent st4 KeyRight
    rows <- dialogRows st4
    d <- assertEq "the highlighted one is marked" True
        (any (\(_, _, s) -> ("*[B " ++ nth 0 1) `isInfixOf` s) rows)
    pure (a && b && c && d)

testClicks :: IO Bool
testClicks = do
    st <- picker
    _ <- clickText st "[Flags]" 2
    a <- assertEq "a click opens a category" 7 =<< readIORef (asEmojiCategory st)
    _ <- clickText st "[Right >]" 2
    b <- assertEq "a click pages" 1 =<< readIORef (asEmojiPage st)
    _ <- clickText st "[< Left]" 2
    _ <- clickText st "[F " 4
    c <- assertEq "a click inserts the emoji shown" (nth 7 5) =<< value st
    pure (a && b && c)

-- | Every row of the grid has its cells at the same columns.
testAligned :: IO Bool
testAligned = and <$> mapM one [0 .. 7]
  where
    one cat = do
        st <- picker
        writeIORef (asEmojiCategory st) cat
        rows <- dialogRows st
        let columns s = [ displayWidth (take i s)
                        | (i, '[' : k : ' ' : _) <- zip [0 ..] (tails s), k `elem` ['A' .. 'Z'] ++ ['0' .. '9'] ]
            grid = [ columns s | (_, _, s) <- rows, length (columns s) == 6 ]
        assertEq ("aligned cells, category " ++ show cat) (True, 1)
            (not (null grid), length (nub grid))

testOtherChoices :: IO Bool
testOtherChoices = do
    st <- mkTestState
    let openLink = do
            writeIORef (asDialogMode st) (Just DlgInsertLink)
            writeIORef (asLinkFocus st) 0
    openLink
    _ <- clickText st "[ Cancel ]" 2
    a <- assertEq "Insert Link: Cancel is clickable" Nothing =<< readIORef (asDialogMode st)
    openLink
    writeIORef (asLinkUrl st) "http://a.b"
    _ <- clickText st "[ Insert ]" 2
    b <- assertEq "Insert Link: Insert is clickable" Nothing =<< readIORef (asDialogMode st)
    writeIORef (asDialogMode st) (Just DlgBridgeAuth)
    _ <- clickText st "[ Cancel ]" 2
    c <- assertEq "Bridge sign-in: Cancel is clickable" Nothing =<< readIORef (asDialogMode st)
    writeIORef (asDialogMode st) (Just DlgBridgeSelect)
    _ <- clickText st "1. Signal Bridge" 3
    d <- assertEq "the provider's line is clickable" True . (/= Just DlgBridgeSelect)
        =<< readIORef (asDialogMode st)
    pure (a && b && c && d)
