-- SPDX-License-Identifier: Apache-2.0
-- | Follow-ups on selecting, formats, dragging past an edge, copying split
-- values, the menu over a dialog and the link opener.
module Test.UIRound (runTests) where

import Control.Concurrent (forkIO, threadDelay)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import System.IO (hFlush, hPutStr)
import System.Timeout (timeout)
import System.Directory
    ( createDirectoryIfMissing, doesFileExist, getCurrentDirectory
    , getPermissions, removeFile, setOwnerExecutable, setPermissions )
import Control.Monad (when)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map

import Test.TUI.Sim.Util
import Test.TUI.Redraw (withStdinPipe)
import Test.UIPicker (dialogRows)
import Test.Util (assertEq)
import UmbraVox.App.OpenLink
import UmbraVox.Edit.Words
import UmbraVox.TUI.Input (handleEvent, readKey)
import UmbraVox.TUI.Layout (chatPaneBounds, inputEntryBounds)
import UmbraVox.TUI.Render (render)
import UmbraVox.TUI.RichText (RichChar(..), RichStyle(..), richBody)
import UmbraVox.TUI.Scrolling (dragTick)
import UmbraVox.Edit.Pick (Pos(..))
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = do
    putStrLn "[ui-followups] formats, edges, split values"
    and <$> sequence
        [ testFormatKeys, testUnderline, testNoLoneMarker, testDragChat, testDragBox
        , testDragDialog, testSplitValue, testMenuClose, testSession, testPunctuation
        , testCopyMessages, testEditLink, testLateAnswer, testCopyMarks ]

box :: Bool -> String -> IO AppState
box rich text = do
    st <- mkChatState
    writeIORef (asRichText st) rich
    writeIORef (asFocus st) ChatPane
    render st
    mapM_ (handleEvent st . KeyChar) text
    pure st

title :: AppState -> IO String
title st = do
    mode <- readIORef (asDialogMode st)
    pure $ case mode of
        Just (DlgPrompt t _) -> t
        _ -> "no prompt"

testFormatKeys :: IO Bool
testFormatKeys = and <$> mapM one
    [ (KeyCtrlB, "Bold text"), (KeyCtrlU, "Underline text"), (KeyCtrlT, "Italic text") ]
  where
    one (key, want) = do
        st <- box False "a "
        handleEvent st key
        a <- assertEq ("no word: " ++ want) want =<< title st
        b <- assertEq "no empty markers" "a " =<< readIORef (asInputBuf st)
        handleEvent st (KeyChar 'x')
        handleEvent st KeyEnter
        c <- assertEq "the answer is put in" True . (/= "a ") =<< readIORef (asInputBuf st)
        pure (a && b && c)

testUnderline :: IO Bool
testUnderline = assertEq "underline is drawn, its tags are not"
    [('a', False), ('b', True), ('c', False)]
    [ (rcChar c, rsUnderline (rcStyle c)) | c <- richBody "a<u>b</u>c" ]

-- | Select from @anchor@ to @cursor@ (positions in the text with its marks)
-- in rich mode and press @key@.
after :: String -> Int -> Int -> InputEvent -> IO String
after text anchor cursor key = do
    st <- box True ""
    writeIORef (asInputBuf st) text
    writeIORef (asInputCursor st) cursor
    writeIORef (asSelectionStart st) (Just anchor)
    render st
    handleEvent st key
    readIORef (asInputBuf st)

testNoLoneMarker :: IO Bool
testNoLoneMarker = and <$> sequence
    [ is "bold, all of it" " x" =<< after "**bold** x" 2 6 KeyDelete
    , is "bold, cut in half" "a **bo**b" =<< after "a **bold** b" 6 11 KeyBackspace
    , is "italic" "*a*d" =<< after "*ab* cd" 2 6 KeyDelete
    , is "underline" "<u>a</u>d" =<< after "<u>ab</u> cd" 4 11 KeyDelete
    , is "colour, replaced" "<font color=\"red\">x</font>"
        =<< after "<font color=\"red\">ab</font>" 18 20 (KeyChar 'x')
    , is "link" " cd" =<< after "[ab](http://x.y) cd" 1 3 KeyDelete
    , is "cut" "" =<< after "**bold**" 2 6 KeyCtrlX
    , is "bold and italic" "" =<< after "***ab***" 3 5 KeyDelete
    , is "a paste" "**n**" =<< after "**ab**" 2 4 (KeyPaste "n")
    , do st <- box True ""
         writeIORef (asInputBuf st) "**c**"
         writeIORef (asInputCursor st) 3
         render st
         handleEvent st KeyBackspace
         is "Backspace on the last letter" "" =<< readIORef (asInputBuf st)
    ]
  where is = assertEq

history :: IO AppState
history = do
    st <- mkTestState
    _ <- addTestSessionWithHistory (asConfig st) "Ann" [ "line " ++ show i | i <- [1 .. 80 :: Int] ]
    writeIORef (asFocus st) ChatPane
    render st
    pure st

testDragChat :: IO Bool
testDragChat = do
    st <- history
    lay <- readIORef (asLayout st)
    let (row, col, _, h) = chatPaneBounds lay
    mapM_ (handleEvent st) [KeyMouseLeft (row + h - 3) (col + 4), KeyMouseDrag (row - 1) (col + 4)]
    dragTick st
    dragTick st
    a <- assertEq "above the pane: two ticks, two rows older" 2 =<< readIORef (asChatScroll st)
    handleEvent st (KeyMouseDrag (row + h) (col + 4))
    dragTick st
    b <- assertEq "below it: back" 1 =<< readIORef (asChatScroll st)
    handleEvent st (KeyMouseRelease (row + h) (col + 4))
    dragTick st
    c <- assertEq "released: no more" 1 =<< readIORef (asChatScroll st)
    pure (a && b && c)

testDragBox :: IO Bool
testDragBox = do
    st <- box False (concat (replicate 200 "word "))
    render st
    lay <- readIORef (asLayout st)
    let (row, col, _, _) = inputEntryBounds lay
    mapM_ (handleEvent st) [KeyMouseLeft (row + 1) (col + 6), KeyMouseDrag (row - 2) (col + 6)]
    render st
    before <- readIORef (asInputScroll st)
    first <- readIORef (asInputCursor st)
    mapM_ (const (dragTick st >> render st)) [1 .. 3 :: Int]
    a <- assertEq "the box scrolls on" True . (> before) =<< readIORef (asInputScroll st)
    b <- assertEq "and the selection goes on" True . (< first) =<< readIORef (asInputCursor st)
    pure (a && b)

testDragDialog :: IO Bool
testDragDialog = do
    st <- mkTestState
    writeIORef (asDialogMode st) (Just DlgHelp)
    render st
    lay <- readIORef (asLayout st)
    let mid = lRows lay `div` 2
        col = lCols lay `div` 2
    mapM_ (handleEvent st) [KeyMouseLeft mid col, KeyMouseDrag (lRows lay) col]
    dragTick st
    dragTick st
    assertEq "a dialog scrolls on" 2 =<< readIORef (asDialogScroll st)

testSplitValue :: IO Bool
testSplitValue = do
    st <- mkTestState
    let dialog = Modal "t" "T" ["Link:", "umbravox://card#AAAA", "BBBB", "CCCC", "end"] []
            Nothing (pure ()) Nothing [] [(2, ""), (3, "")]
    writeIORef (asDialogMode st) (Just (DlgModal dialog))
    render st
    rows <- dialogRows st
    case [ (r, c) | (r, c, line) <- rows, line == "umbravox://card#AAAA" ] of
        (r, c) : _ -> do
            mapM_ (handleEvent st) [KeyMouseLeft r c, KeyMouseDrag (r + 2) (c + 3), KeyCtrlC]
            assertEq "one value, copied without breaks" "umbravox://card#AAAABBBBCCCC"
                . euClip =<< readIORef (asEdit st)
        [] -> assertEq "the value is drawn" True False

testMenuClose :: IO Bool
testMenuClose = do
    st <- mkTestState
    closed <- newIORef False
    let dialog = Modal "t" "T" ["body"] [] Nothing (writeIORef closed True) Nothing [] []
    writeIORef (asDialogMode st) (Just (DlgModal dialog))
    render st
    mapM_ (handleEvent st) [KeyMouseRight 10 40, KeyCtrlQ]
    assertEq "the dialog under the menu is closed too" True =<< readIORef closed

testSession :: IO Bool
testSession = do
    here <- getCurrentDirectory
    let dir = here ++ "/build/test-tmp"
        script = dir ++ "/opener.sh"
        out = dir ++ "/opener.out"
    createDirectoryIfMissing True dir
    old <- doesFileExist out
    when old (removeFile out)
    writeFile script ("#!/bin/sh\nread -r a b c d e s rest < /proc/$$/stat\necho \"$$ $s\" > '" ++ out ++ ".t'\nmv '"
        ++ out ++ ".t' '" ++ out ++ "'\n")
    getPermissions script >>= setPermissions script . setOwnerExecutable True
    _ <- openAddress script "https://a.example"
    let wait n = do
            there <- doesFileExist out
            if there || n == (0 :: Int) then pure there else threadDelay 20000 >> wait (n - 1)
    there <- wait 250
    ids <- if there then words <$> readFile out else pure []
    assertEq "the opener has its own session" True
        (case ids of [pid, sid] -> pid == sid; _ -> False)

testPunctuation :: IO Bool
testPunctuation = assertEq "the word before a comma" (Just (0, 4)) (wordAt "word, x" 4)

-- | Two messages from a peer, "[12:00] Peer: hello" and "... world".
twoMessages :: IO (AppState, Int)
twoMessages = do
    st <- mkChatState
    sessions <- readIORef (cfgSessions (asConfig st))
    let sid = fst (Map.findMin sessions)
    mapM_ (\si -> writeIORef (siHistory si) [peerEntry "12:00" "world", peerEntry "12:00" "hello"])
        (Map.elems sessions)
    writeIORef (asFocus st) ChatPane
    render st
    pure (st, sid)

copied :: AppState -> Pick -> IO String
copied st pick = do
    modifyIORef' (asEdit st) (\u -> u { euPick = Just pick, euClip = "" })
    handleEvent st KeyCtrlC
    euClip <$> readIORef (asEdit st)

testCopyMessages :: IO Bool
testCopyMessages = do
    (st, sid) <- twoMessages
    let n = length ("[12:00] Peer: " :: String)
    a <- assertEq "one message: its text only, the time marked or not" "hel"
        =<< copied st (PickChat sid (Pos 0 2) (Pos 0 (n + 2)))
    b <- assertEq "only time and name marked: nothing" ""
        =<< copied st (PickChat sid (Pos 0 0) (Pos 0 5))
    c <- assertEq "across messages: each with time and name, cut as marked"
        "[12:00] Peer: llo\n[12:00] Peer: wo"
        =<< copied st (PickChat sid (Pos 0 (n + 2)) (Pos 1 (n + 1)))
    d <- assertEq "one whole message by keys: text only" "world"
        =<< copied st (PickMessages sid 1 1)
    e <- assertEq "several by keys: with time and name" "[12:00] Peer: hello\n[12:00] Peer: world"
        =<< copied st (PickMessages sid 0 1)
    pure (and [a, b, c, d, e])

testEditLink :: IO Bool
testEditLink = do
    let text = "see [here](http://a.b) now"
    st <- box True ""
    writeIORef (asInputBuf st) text
    writeIORef (asInputCursor st) 7
    render st
    handleEvent st KeyCtrlK
    a <- assertEq "the dialog opens, nothing is removed" (True, text)
        =<< ((,) <$> ((== Just DlgInsertLink) <$> readIORef (asDialogMode st))
                 <*> readIORef (asInputBuf st))
    b <- assertEq "with the text and the address" ("here", "http://a.b")
        =<< ((,) <$> readIORef (asLinkText st) <*> readIORef (asLinkUrl st))
    render st
    shown <- map (\(_, _, l) -> l) <$> dialogRows st
    c <- assertEq "and a button to remove it" True (any ("[ Remove link ]" `isInfixOf`) shown)
    writeIORef (asLinkUrl st) "http://c.d"
    writeIORef (asLinkFocus st) 2
    handleEvent st KeyEnter
    d <- assertEq "saving replaces the link" "see [here](http://c.d) now" =<< readIORef (asInputBuf st)
    writeIORef (asInputCursor st) 7
    render st
    handleEvent st KeyCtrlK
    writeIORef (asLinkFocus st) 4
    handleEvent st KeyEnter
    e <- assertEq "Remove link keeps the text" "see here now" =<< readIORef (asInputBuf st)
    pure (and [a, b, c, d, e])

-- | A terminal's answer that comes after the question was given up is read
-- whole and dropped, also in pieces.
testLateAnswer :: IO Bool
testLateAnswer = and <$> mapM one
    [ ("colour, ended by BEL", ["\ESC]4;1;rgb:cccc/0000/0000\a"])
    , ("colour, ended by ESC backslash", ["\ESC]4;1;rgb:cccc/0000/0000\ESC\\"])
    , ("in pieces", ["\ESC]4;1;r", "gb:cccc/00", "00/0000\a"])
    , ("device attributes, in pieces", ["\ESC[?62;", "22c"])
    , ("a lone Alt+] does not hang", ["\ESC]"]) ]
  where
    one (name, pieces) = withStdinPipe $ \w -> do
        let put p = hPutStr w p >> hFlush w
        mapM_ put (take 1 pieces)
        _ <- forkIO (mapM_ (\p -> threadDelay 30000 >> put p) (drop 1 pieces))
        first <- timeout 30000000 readKey
        put "z"
        next <- timeout 30000000 readKey
        assertEq name (True, True) (first == Just KeyUnknown, next == Just (KeyChar 'z'))

testCopyMarks :: IO Bool
testCopyMarks = and <$> sequence
    [ is "inside a bold word" "**ol**" =<< copyOf "a **bold** b" 5 7
    , is "into a bold word" "a **bo**" =<< copyOf "a **bold** b" 0 6
    , is "out of an italic word" "*b* c" =<< copyOf "*ab* c" 2 6
    , is "colour" "<font color=\"red\">b</font>" =<< copyOf "<font color=\"red\">ab</font>" 19 20
    , is "cut" "**ol**" =<< do
        st <- selecting "a **bold** b" 5 7
        handleEvent st KeyCtrlX
        euClip <$> readIORef (asEdit st)
    ]
  where
    is = assertEq
    selecting text from to = do
        st <- box True ""
        writeIORef (asInputBuf st) text
        writeIORef (asInputCursor st) to
        writeIORef (asSelectionStart st) (Just from)
        render st
        pure st
    copyOf text from to = do
        st <- selecting text from to
        handleEvent st KeyCtrlC
        euClip <$> readIORef (asEdit st)
