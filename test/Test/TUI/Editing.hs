-- SPDX-License-Identifier: Apache-2.0
-- | Selecting and editing with the mouse and keys that every terminal sends.
module Test.TUI.Editing (runTests) where

import Data.IORef (readIORef, writeIORef)

import Test.TUI.Sim.Util
import Test.Util (assertEq)
import UmbraVox.TUI.Contacts.ShareViews (clipboardSequence)
import UmbraVox.TUI.Input (handleEvent)
import UmbraVox.TUI.Layout (inputEntryBounds)
import UmbraVox.TUI.Render (render)
import UmbraVox.TUI.RuntimeCommand (runRuntimeCommand)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = do
    putStrLn "[editing] selection in the message box"
    and <$> sequence
        [ testReplace, testMouse, testWords, testFormat, testCtrlX, testField, testClipboardUtf8 ]

-- | A chat whose message box holds @text@, cursor at the end.
box :: String -> IO AppState
box text = do
    st <- mkChatState
    writeIORef (asRichText st) False
    writeIORef (asFocus st) ChatPane
    render st
    mapM_ (handleEvent st . KeyChar) text
    pure st

value :: AppState -> IO String
value = readIORef . asInputBuf

press, drag :: AppState -> Int -> IO ()
press st i = at st i KeyMouseLeft
drag st i = at st i KeyMouseDrag

-- | The screen cell of character @i@ of the first row.
at :: AppState -> Int -> (Int -> Int -> InputEvent) -> IO ()
at st i ev = do
    lay <- readIORef (asLayout st)
    let (row, col, _, _) = inputEntryBounds lay
    handleEvent st (ev row (col + 3 + i))

testReplace :: IO Bool
testReplace = do
    st <- box "hello"
    mapM_ (handleEvent st) [KeyShiftLeft, KeyShiftLeft, KeyChar 'X']
    a <- assertEq "typing replaces the selection" "helX" =<< value st
    mapM_ (handleEvent st) [KeyShiftLeft, KeyShiftLeft, KeyBackspace]
    b <- assertEq "Backspace removes the selection" "he" =<< value st
    handleEvent st KeyShiftHome
    handleEvent st (KeyPaste "new")
    c <- assertEq "a paste replaces the selection" "new" =<< value st
    pure (a && b && c)

testMouse :: IO Bool
testMouse = do
    st <- box "one two three"
    press st 4
    drag st 6
    handleEvent st (KeyChar '_')
    a <- assertEq "a drag selects exact letters" "one _o three" =<< value st
    st2 <- box "one two three"
    press st2 5
    press st2 5
    handleEvent st2 (KeyChar '_')
    b <- assertEq "a double click selects the word" "one _ three" =<< value st2
    st3 <- box "one two three"
    press st3 5
    press st3 5
    drag st3 1
    handleEvent st3 (KeyChar '_')
    c <- assertEq "dragging after a double click takes whole words" "_ three" =<< value st3
    st4 <- box "one two three"
    press st4 5
    press st4 5
    press st4 5
    handleEvent st4 (KeyChar '_')
    d <- assertEq "a triple click selects the line" "_" =<< value st4
    pure (a && b && c && d)

testWords :: IO Bool
testWords = do
    st <- box "don't \1087\1088\1080\1074\1077\1090, \55357"
    press st 1
    press st 1
    handleEvent st (KeyChar 'x')
    a <- assertEq "an apostrophe between letters stays in the word"
        "x \1087\1088\1080\1074\1077\1090, \55357" =<< value st
    press st 3
    press st 3
    handleEvent st (KeyChar 'y')
    b <- assertEq "a non-Latin word, without its comma" "x y, \55357" =<< value st
    pure (a && b)

testFormat :: IO Bool
testFormat = do
    st <- box "say word"
    runRuntimeCommand st CmdInsertBold
    a <- assertEq "Bold takes the word at the cursor" "say **word**" =<< value st
    runRuntimeCommand st CmdInsertItalic
    b <- assertEq "a second format follows" "say ***word***" =<< value st
    runRuntimeCommand st CmdInsertBold
    c <- assertEq "Bold again takes bold off" "say *word*" =<< value st
    st2 <- box " word "
    mapM_ (handleEvent st2) [KeyShiftHome, KeyCtrlB]
    d <- assertEq "blanks stay outside the markers" " **word** " =<< value st2
    pure (a && b && c && d)

testCtrlX :: IO Bool
testCtrlX = do
    st <- box "keep cut"
    handleEvent st KeyCtrlX
    a <- assertEq "Ctrl+X without a selection changes nothing" "keep cut" =<< value st
    mapM_ (handleEvent st) [KeyShiftLeft, KeyShiftLeft, KeyShiftLeft, KeyCtrlX]
    b <- assertEq "Ctrl+X cuts the selection" "keep " =<< value st
    pure (a && b)

testField :: IO Bool
testField = do
    st <- box ""
    writeIORef (asDialogMode st) (Just (DlgPrompt "Set Port" (\_ -> pure ())))
    mapM_ (handleEvent st) [KeyChar '1', KeyChar '3', KeyLeft, KeyChar '2']
    a <- assertEq "a dialog field has a cursor" "123" =<< readIORef (asDialogBuf st)
    mapM_ (handleEvent st) [KeyHome, KeyShiftEnd, KeyChar '9']
    b <- assertEq "and a selection" "9" =<< readIORef (asDialogBuf st)
    pure (a && b)

testClipboardUtf8 :: IO Bool
testClipboardUtf8 =
    assertEq "the clipboard gets UTF-8" "\ESC]52;c;0L8=\a" (clipboardSequence "\1087")
