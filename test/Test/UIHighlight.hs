-- SPDX-License-Identifier: Apache-2.0
-- | One look for what is chosen, and a heavy border on the active pane.
module Test.UIHighlight (runTests) where

import Data.IORef (readIORef, writeIORef)
import Data.List (isInfixOf)

import Test.TUI.Redraw (written)
import Test.TUI.Sim.Util
import Test.Util (assertEq)
import UmbraVox.Edit.Highlight
import UmbraVox.TUI.Ascii (asciiChar)
import UmbraVox.TUI.Input (handleEvent)
import UmbraVox.TUI.Render (render)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = do
    putStrLn "[ui-highlight] chosen now, active pane"
    and <$> sequence [ testChoice, testProbe, testBorders, testChosen, testPreference ]

testChoice :: IO Bool
testChoice = assertEq "automatic by the terminal, overridden by the choice, plain in ascii"
    [Inverse, Colour, Inverse, Inverse, Colour, Inverse]
    [ styleOf (Look c a s) | (c, a, s) <-
        [ (Automatic, False, False), (Automatic, True, False), (Automatic, True, True)
        , (AlwaysInverse, True, False), (AlwaysColour, False, False), (AlwaysColour, True, True) ] ]

testProbe :: IO Bool
testProbe = assertEq "the terminal's answer, ended by its device attributes"
    [Just True, Just False, Nothing]
    [ probeAnswer "\ESC]4;1;rgb:cccc/0000/0000\a\ESC[?62;22c"
    , probeAnswer "\ESC[?6c"
    , probeAnswer "\ESC]4;1;rgb:cccc/0000/0000\a" ]

shown :: Look -> (AppState -> IO ()) -> IO String
shown look act = do
    st <- mkChatState
    writeIORef (asLook st) look
    act st
    writeIORef (asLastRenderToken st) Nothing
    writeIORef (asDrawn st) Nothing
    written (render st)

testBorders :: IO Bool
testBorders = do
    let heavy = ('\x2503' `elem`)
    a <- assertEq "inverse look: the chat pane's border is heavy" True . heavy
        =<< shown (Look AlwaysInverse False False) (\st -> writeIORef (asFocus st) ChatPane)
    b <- assertEq "so is the contacts' border" True . heavy
        =<< shown (Look AlwaysInverse False False) (\st -> writeIORef (asFocus st) ContactPane)
    c <- assertEq "colour look: coloured, not heavy" False . heavy
        =<< shown (Look AlwaysColour True False) (\st -> writeIORef (asFocus st) ChatPane)
    d <- assertEq "ascii forms" ("#", "=") (asciiChar '\x2503', asciiChar '\x2501')
    pure (a && b && c && d)

testChosen :: IO Bool
testChosen = do
    let menu st = mapM_ (handleEvent st) [KeyF4]
        button st = do
            writeIORef (asDialogMode st) (Just DlgHelp)
            handleEvent st KeyEscape
            writeIORef (asDialogMode st) (Just DlgEmojiPicker)
        cyan = "\ESC[44;97m"
    a <- assertEq "inverse look: the menu entry" True . ("\ESC[7m> " `isInfixOf`)
        =<< shown (Look AlwaysInverse False False) menu
    b <- assertEq "colour look: the menu entry" True . ((cyan ++ "> ") `isInfixOf`)
        =<< shown (Look AlwaysColour True False) menu
    c <- assertEq "inverse look: the chosen emoji in a dialog" True . ("\ESC[7m*[A" `isInfixOf`)
        =<< shown (Look AlwaysInverse False False) button
    d <- assertEq "colour look: the same" True . ((cyan ++ "*[A") `isInfixOf`)
        =<< shown (Look AlwaysColour True False) button
    e <- assertEq "the selected contact" True . ((cyan ++ " \x25B8 ") `isInfixOf`)
        =<< shown (Look AlwaysColour True False) (\_ -> pure ())
    pure (and [a, b, c, d, e])

testPreference :: IO Bool
testPreference = do
    st <- mkChatState
    writeIORef (asDialogMode st) (Just DlgSettings)
    handleEvent st (KeyChar 'h')
    a <- assertEq "h: always inverse" AlwaysInverse . lkChoice =<< readIORef (asLook st)
    handleEvent st (KeyChar 'h')
    handleEvent st (KeyChar 'h')
    b <- assertEq "and round" Automatic . lkChoice =<< readIORef (asLook st)
    pure (a && b)
