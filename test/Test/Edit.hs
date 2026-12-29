-- SPDX-License-Identifier: Apache-2.0
-- | The editing modules, and copy, cut, paste and the new keys on screen.
module Test.Edit (runTests) where

import Control.Exception (evaluate)
import Data.IORef (readIORef, writeIORef)
import System.Timeout (timeout)
import Data.List (isInfixOf, isPrefixOf, tails)
import Data.Maybe (listToMaybe)

import Test.TUI.Redraw (written)
import Test.TUI.Sim.Util
import Test.Util (assertEq)
import UmbraVox.Edit.Format
import UmbraVox.App.OpenLink
import UmbraVox.Edit.Line
import UmbraVox.Edit.Links
import UmbraVox.Edit.Pick
import UmbraVox.Edit.Words
import UmbraVox.TUI.ChatWrap (paneEntries, shownCells)
import UmbraVox.TUI.Draft (dropDrafts)
import UmbraVox.TUI.Input (handleEvent)
import UmbraVox.TUI.Layout (chatPaneBounds, inputEntryBounds)
import UmbraVox.TUI.Render (render)
import UmbraVox.TUI.RuntimeCommand (runRuntimeCommand)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = do
    putStrLn "[edit] words, formats, selecting and the copy buffer"
    and <$> sequence
        [ testWords, testFormats, testAlign, testKeys, testSecret, testMessages, testMenu
        , testDialogText, testLinks, testOpen, testLinkClick
        , testRich, testWrapped, testLinkWord
        , testCopyClean, testLinkHosts, testLongLinks, testZeroWidthRow ]

testWords :: IO Bool
testWords = do
    a <- assertEq "word touched at its end, none among blanks" (Just (0, 3), Nothing)
        (wordAt "abc  d" 3, wordAt "abc  d" 4)
    b <- assertEq "marks and joiners" (Just (0, 4), Just (0, 5))
        (wordAt "e\769-f g" 1, wordAt "a_b'c-" 0)
    c <- assertEq "a run of signs" (3, 6) (runAt "see?!.x" 4)
    d <- assertEq "the line between breaks" (3, 5) (lineAt "ab\ncd\nef" 4)
    e <- assertEq "by word, over an emoji" (4, 3) (wordRight "ab \128512 cd" 2, wordLeft "ab \128512 cd" 5)
    pure (and [a, b, c, d, e])

testFormats :: IO Bool
testFormats = do
    let on f t i = either (const "no word") lnText (applyFormat f t (Line t i Nothing))
    a <- assertEq "no word" "no word" (on Bold "  " 1)
    b <- assertEq "markers just outside the word come off" "a b" (on Bold "a **b**" 4)
    c <- assertEq "colour on and off" ("<font color=\"red\">x</font>", "x")
        (on (Color "red") "x" 0, on (Color "red") "<font color=\"red\">x</font>" 18)
    d <- assertEq "another colour replaces it" "<font color=\"blue\">x</font>"
        (on (Color "blue") "<font color=\"red\">x</font>" 18)
    e <- assertEq "a link comes off" "see here" (on (Link "") "see [here](http://a.b)" 6)
    pure (and [a, b, c, d, e])

testAlign :: IO Bool
testAlign = do
    let doc = "one two three"
    a <- assertEq "wrapped rows point into the text"
        [[Just 0, Just 1, Just 2], [Nothing, Nothing, Just 4, Just 5, Just 6]]
        (align doc ["one", "  two"])
    b <- assertEq "copied without wrapping or indent" "two\nthree"
        (copyText [] ["one two", "  three"] (Pos 0 4, Pos 1 6))
    pure (a && b)

box :: String -> IO AppState
box text = do
    st <- mkChatState
    writeIORef (asRichText st) False
    writeIORef (asFocus st) ChatPane
    render st
    mapM_ (handleEvent st . KeyChar) text
    pure st

testKeys :: IO Bool
testKeys = do
    st <- box "alpha beta"
    mapM_ (handleEvent st) [KeyShiftWordLeft, KeyCtrlC]
    a <- assertEq "Ctrl+C copies the selection" "beta" . euClip =<< readIORef (asEdit st)
    mapM_ (handleEvent st) [KeyHome, KeyCtrlV]
    b <- assertEq "Ctrl+V pastes the copy" "betaalpha beta" =<< readIORef (asInputBuf st)
    mapM_ (handleEvent st) [KeyDelete, KeyCtrlA, KeyDelete]
    c <- assertEq "Delete, Ctrl+A" "" =<< readIORef (asInputBuf st)
    handleEvent st KeyCtrlC
    d <- assertEq "Ctrl+C with nothing says what quits" "Nothing selected. Ctrl+Q quits."
        =<< readIORef (asStatusMsg st)
    dropDrafts st
    e <- assertEq "lock, quit and reset wipe the copy" "" . euClip =<< readIORef (asEdit st)
    pure (and [a, b, c, d, e])

testSecret :: IO Bool
testSecret = do
    st <- box ""
    writeIORef (asDialogMode st) (Just (DlgPassphrase "Unlock: enter the passphrase" (\_ -> pure True)))
    mapM_ (handleEvent st) [KeyPaste "secret", KeyCtrlA, KeyCtrlC]
    clip <- euClip <$> readIORef (asEdit st)
    mapM_ (handleEvent st) [KeyCtrlX]
    buf <- typedSecret st
    assertEq "a passphrase is pasted, never copied or cut" ("", "secret") (clip, buf)

testMessages :: IO Bool
testMessages = do
    st <- mkTestState
    _ <- addTestSessionWithHistory (asConfig st) "Ann" ["first message", "second message"]
    writeIORef (asFocus st) ChatPane
    render st
    mapM_ (handleEvent st) [KeyShiftUp, KeyShiftUp, KeyCtrlC]
    a <- assertEq "Shift+Up selects whole messages" "second message\nfirst message" . euClip
        =<< readIORef (asEdit st)
    render st
    handleEvent st KeyEscape
    b <- assertEq "Esc clears" Nothing . euPick =<< readIORef (asEdit st)
    lay <- readIORef (asLayout st)
    let (row, col, _, _) = chatPaneBounds lay
    mapM_ (handleEvent st) [KeyMouseLeft row col, KeyMouseDrag (row + 1) (col + 80), KeyCtrlC]
    copied <- euClip <$> readIORef (asEdit st)
    c <- assertEq "a drag over messages copies their text" True
        (not (null copied) && '\n' `elem` copied)
    pure (a && b && c)

testMenu :: IO Bool
testMenu = do
    st <- box "menu"
    mapM_ (handleEvent st) [KeyShiftHome, KeyMouseRight 5 40]
    mode <- readIORef (asDialogMode st)
    a <- assertEq "right click opens the menu" (Just "Edit") (modalTitle mode)
    -- Close, Cut: two Tabs, Enter.
    mapM_ (handleEvent st) [KeyTab, KeyTab, KeyEnter]
    text <- readIORef (asInputBuf st)
    clip <- euClip <$> readIORef (asEdit st)
    b <- assertEq "Cut from the menu" ("", "menu") (text, clip)
    pure (a && b)

-- | Dialog text is selected, drawn inverted and copied as written; the
-- dialog stays open.
testDialogText :: IO Bool
testDialogText = do
    st <- mkTestState
    render st
    let words' = "alpha beta gamma delta "
        line = concat (replicate 6 words')
    writeIORef (asDialogMode st) (Just (DlgGuide "Text" [line]))
    render st
    paint <- readIORef (asDrawn st)
    (r0, c0) <- case paint of
        Just (Paint (r, c, _, _) _) -> pure (r, c)
        Nothing -> pure (0, 0)
    mapM_ (handleEvent st) [KeyMouseLeft (r0 + 1) (c0 + 2), KeyMouseDrag (r0 + 2) (c0 + 6)]
    render st
    drawn <- maybe [] paintRows <$> readIORef (asDrawn st)
    a <- assertEq "the selection is drawn inverted" True (any (\(_, _, s) -> "\ESC[7m" `isInfixOf` s) drawn)
    handleEvent st KeyCtrlC
    copied <- euClip <$> readIORef (asEdit st)
    b <- assertEq "copied without the wrapping" (True, True)
        (length copied > 70 && copied `isPrefixOf` line, '\n' `notElem` copied)
    open <- readIORef (asDialogMode st)
    c <- assertEq "the dialog stays" (Just "Text") (case open of
        Just (DlgGuide t _) -> Just t
        _ -> Nothing)
    pure (a && b && c)

testLinks :: IO Bool
testLinks = do
    a <- assertEq "a bare address, without the sentence's marks"
        [Hyperlink 4 27 "https://a.example/x_(1)"] (linksIn "see https://a.example/x_(1)). ")
    b <- assertEq "a labelled link goes to its address, whatever the label says"
        [Hyperlink 1 17 "https://evil.example"] (linksIn "[https://bank.com](https://evil.example)")
    c <- assertEq "only web addresses" [] (linksIn "[x](file:///etc/passwd) ftp://a javascript:alert(1)")
    d <- assertEq "nothing hides in a shown address" "https://\\u{430}.com/\\u{1b}[2J"
        (shownAddress "https://\1072.com/\ESC[2J")
    e <- assertEq "the site is what follows a user name" "evil.example"
        (siteOf "https://bank.com@evil.example/bank.com")
    pure (and [a, b, c, d, e])

testOpen :: IO Bool
testOpen = do
    a <- assertEq "not a web address: nothing is run" (Left NotAWebAddress)
        =<< openAddress "true" "file:///etc/passwd"
    b <- assertEq "a missing opener is said" (Left NoOpener)
        =<< openAddress "umbravox-no-such-opener" "https://a.example"
    c <- assertEq "a shell's signs are part of the one argument" (Right ())
        =<< openAddress "true" "https://a.example/;rm$(x)"
    pure (a && b && c)

testLinkClick :: IO Bool
testLinkClick = do
    st <- mkTestState
    _ <- addTestSessionWithHistory (asConfig st) "Ann" ["go to https://a.example/page now"]
    writeIORef (asFocus st) ChatPane
    render st
    lay <- readIORef (asLayout st)
    let (row, col, _, _) = chatPaneBounds lay
    cache <- readIORef (asPane st)
    let shown = concatMap (map (maybe ' ' (const 'x')) . snd) (take 1 (shownCells cache 1))
        line = maybe "" snd (listToMaybe (paneEntries cache))
        at = length (takeWhile (not . ("https" `isPrefixOf`)) (tails line))
    let press = KeyMouseLeft row (col + at + 2)
    mapM_ (handleEvent st) [press, KeyMouseRelease row (col + at + 2)]
    a <- assertEq "a click on a link opens the dialog" (Just "Link") . modalTitle
        =<< readIORef (asDialogMode st)
    mapM_ (handleEvent st) [KeyEscape, KeyShiftUp, KeyEnter]
    b <- assertEq "Enter on a selected message opens it too" (Just "Link") . modalTitle
        =<< readIORef (asDialogMode st)
    mapM_ (handleEvent st) [KeyTab, KeyTab, KeyEnter]
    c <- assertEq "Copy address copies it" "https://a.example/page" . euClip =<< readIORef (asEdit st)
    pure (a && b && c && not (null shown))

-- | A double click on the first @row@ and column of the text in the box.
double :: AppState -> Int -> Int -> IO ()
double st down column = do
    lay <- readIORef (asLayout st)
    let (row, col, _, _) = inputEntryBounds lay
        press = KeyMouseLeft (row + down) (col + 3 + column)
    mapM_ (handleEvent st) [press, press]

testRich :: IO Bool
testRich = do
    st <- box "say **bold** end"
    writeIORef (asRichText st) True
    render st
    double st 0 5
    handleEvent st (KeyChar 'X')
    a <- assertEq "rich mode: the word, its hidden markers kept" "say **X** end"
        =<< readIORef (asInputBuf st)
    double st 0 4
    runRuntimeCommand st CmdInsertBold
    b <- assertEq "rich mode: bold taken off" "say X end" =<< readIORef (asInputBuf st)
    pure (a && b)

testWrapped :: IO Bool
testWrapped = do
    let text = concat (replicate 30 "word ") ++ "last"
    st <- box text
    render st
    double st 1 1
    handleEvent st (KeyChar '_')
    buf <- readIORef (asInputBuf st)
    assertEq "a word on a wrapped row" (length text - 3, True) (length buf, "_" `isInfixOf` buf)

testLinkWord :: IO Bool
testLinkWord = do
    st <- box "see docs"
    handleEvent st KeyCtrlK
    a <- assertEq "the Link dialog gets the word" "docs" =<< readIORef (asLinkText st)
    handleEvent st (KeyPaste "http://a.b")
    handleEvent st KeyEnter
    handleEvent st KeyEnter
    b <- assertEq "and the word becomes the link" "see [docs](http://a.b)" =<< readIORef (asInputBuf st)
    st2 <- box "a   "
    mapM_ (handleEvent st2) [KeyShiftLeft, KeyShiftLeft]
    runRuntimeCommand st2 CmdInsertBold
    c <- assertEq "only blanks selected: the prompt opens" (Just "Bold text") . fmap promptTitle
        =<< readIORef (asDialogMode st2)
    pure (a && b && c)
  where
    promptTitle (DlgPrompt t _) = t
    promptTitle _ = ""

-- | What a copied message holds: what the screen shows, nothing hidden.
testCopyClean :: IO Bool
testCopyClean = do
    st <- mkTestState
    let hostile = "see\ESC[201~\r\nrm x\n\x202E\x2066\x200B\x200E\xFEFF\x2028\&end\t!"
        family = "\x1F468\x200D\x1F469\x200D\x1F467"
    _ <- addTestSessionWithHistory (asConfig st) "Ann" [hostile ++ family]
    writeIORef (asFocus st) ChatPane
    render st
    mapM_ (handleEvent st) [KeyShiftUp, KeyCtrlC]
    one <- euClip <$> readIORef (asEdit st)
    a <- assertEq "one message: no control, override or hidden character"
        ("see[201~ rm x  end !" ++ family) one
    handleEvent st KeyEscape
    render st
    lay <- readIORef (asLayout st)
    let (row, col, _, _) = chatPaneBounds lay
    mapM_ (handleEvent st) [KeyMouseLeft row col, KeyMouseDrag (row + 3) (col + 100), KeyCtrlC]
    dragged <- euClip <$> readIORef (asEdit st)
    b <- assertEq "a drag: nothing hidden either" []
        [ c | c <- dragged, c `elem` ("\ESC\r\x202E\x2066\x200B\x200E\xFEFF\x2028\t" :: String) ]
    c <- assertEq "the drag took something" True ("end" `isInfixOf` dragged)
    pure (a && b && c)

testLinkHosts :: IO Bool
testLinkHosts = do
    let empty = [ "https:////evil.example/login", "https:///evil.example", "http://\\evil.example"
                , "https://", "https://user@/x", "https://:443/x", "https://?q", "https://#f" ]
    a <- assertEq "no address without a host is opened" [] [ u | u <- empty, openable u ]
    b <- assertEq "nor linked, bare or labelled" []
        [ u | u <- empty, not (null (linksIn u)) || not (null (linksIn ("[bank](" ++ u ++ ")"))) ]
    c <- assertEq "usual ones are" [True, True, True]
        (map openable ["http://a.example", "https://u@[::1]:8/x", "HTTPS://A.EXAMPLE:443"])
    pure (a && b && c)

-- | @act@ ends within ten seconds; quadratic work on these sizes does not.
quickly :: String -> IO Bool -> IO Bool
quickly what act = timeout 10000000 act
    >>= maybe (assertEq (what ++ " in under ten seconds") True False) pure

testLongLinks :: IO Bool
testLongLinks = quickly "links in a long text" $ do
    let many c = replicate 200000 c
        long = [ "http://a" ++ many ')', "http://a" ++ many '.', concat (replicate 40000 "http:////")
               , concat (replicate 20000 "[a](http://") ]
    n <- evaluate (sum [ length (lkUrl l) + 1 | t <- long, l <- linksIn t ])
    assertEq "links in long texts are found" True (n > 0)

testZeroWidthRow :: IO Bool
testZeroWidthRow = quickly "a press and a drag on a long row of zero-width characters" $ do
    st <- mkTestState
    _ <- addTestSessionWithHistory (asConfig st) "Ann" ['x' : replicate 100000 '\x0301']
    writeIORef (asFocus st) ChatPane
    writeIORef (asRunning st) True
    _ <- written (render st)
    lay <- readIORef (asLayout st)
    cache <- readIORef (asPane st)
    let (row0, col, _, h) = chatPaneBounds lay
        row = row0 + length (takeWhile (null . snd) (shownCells cache h))
    mapM_ (handleEvent st) [KeyMouseLeft row col, KeyMouseDrag row (col + 60), KeyCtrlC]
    n <- length . euClip <$> readIORef (asEdit st)
    assertEq "something of the row is copied" True (n > 0)
