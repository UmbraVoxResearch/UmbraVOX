-- SPDX-License-Identifier: Apache-2.0
-- | The start screen (D25-64) and the unlock: the fields, what they keep, the
-- unlock's waits, and how they are drawn and clicked at 80x24.
module Test.App.StartFlow (runTests) where

import Control.Monad (foldM)
import Data.List (isInfixOf)

import Test.Util (assertEq)
import UmbraVox.App.Backoff
import UmbraVox.App.SecretField
import UmbraVox.App.StartFlow
import UmbraVox.Edit.Line (Line(..))
import UmbraVox.TUI.Dialog
import UmbraVox.TUI.Layout (calcLayout)
import UmbraVox.TUI.Text (displayWidth)
import UmbraVox.TUI.FlowView (startEvent, startOverlay)
import UmbraVox.TUI.Types (InputEvent(..), Layout)

runTests :: IO Bool
runTests = do
    putStrLn "[start-flow] first start screen and unlock"
    and <$> sequence
        [ testGenerated, testTyped, testKept, testQuit, testUnlockWaits, testField, testDrawn
        , testYesNoKeys, testWaitQuit ]

send :: Flow -> [Event] -> IO (Flow, Outcome)
send flow = foldM (\(f, o) e -> if o == Going then update 0 e f else pure (f, o)) (flow, Going)

at :: [Event] -> IO Flow
at events = firstStart >>= \f -> fst <$> send f events

strong :: String
strong = "correct horse battery staple orbit lantern"

passphraseOf :: Flow -> IO String
passphraseOf = secretText . chosenPassphrase

testGenerated :: IO Bool
testGenerated = do
    -- From the passphrase field: Tab, Tab, Tab is "Make one for me".
    f <- at [ETab, ETab, ETab, EEnter]
    a <- assertEq "the words are on the same screen" (StartScreen, False) (flStep f, flOwn f)
    words' <- maybe (pure "") secretText (flWords f)
    b <- assertEq "eight words" 8 (length (words words'))
    (g, o) <- send f [EType "not the words", EEnter]
    c <- assertEq "they must be typed back" (Going, 0) (o, secretLength (flAgain g))
    (h, o') <- send g [EType words', EEnter]
    pass <- passphraseOf h
    d <- assertEq "done with the words" (Done, words') (o', pass)
    pure (a && b && c && d)

testTyped :: IO Bool
testTyped = do
    (f, o) <- firstStartNamed "Quiet Heron" >>= \x -> send x [EType strong, EEnter, EType strong, EEnter]
    pass <- passphraseOf f
    a <- assertEq "passphrase, Enter, again, Enter" (Done, strong, "Quiet Heron") (o, pass, lnText (flName f))
    w <- at [EType "1234", EEnter, EType "1234", EEnter]
    b <- assertEq "a weak one asks, No chosen" (WeakPass, "No")
        (flStep w, buttonLabel w (buttons WeakPass !! flFocus w))
    (_, y) <- send w [EType "y"]
    c <- assertEq "yes starts" Done y
    v <- at [EType "1234", EEnter, EType "1234", EEnter]
    (n, _) <- send v [EType "n"]
    d <- assertEq "no: back, both empty" (StartScreen, 0, 0)
        (flStep n, secretLength (flPass n), secretLength (flAgain n))
    pure (a && b && c && d)

testKept :: IO Bool
testKept = do
    f <- firstStartNamed "Quiet Heron" >>= \x -> fst <$> send x [EType strong, EEnter, EType "different", EEnter]
    pass <- secretText (flPass f)
    a <- assertEq "a mistake keeps the first entry and the name, on the second field"
        (strong, 0, "Quiet Heron", 2) (pass, secretLength (flAgain f), lnText (flName f), flFocus f)
    g <- firstStartNamed "Quiet Heron" >>= \x -> fst <$> send x [EBackTab, EType "Ada"]
    b <- assertEq "typing replaces the filled-in name" "Ada" (lnText (flName g))
    pure (a && b)

testQuit :: IO Bool
testQuit = do
    states <- mapM at [[], [EType "a", EEnter], [EType "1", EEnter, EType "1", EEnter]]
    outcomes <- mapM (\f -> snd <$> update 0 EQuit f) states
    assertEq "Quit ends it anywhere" (replicate 3 Quit) outcomes

testUnlockWaits :: IO Bool
testUnlockWaits = do
    f <- unlockStart
    (e, o) <- update 0 EEnter f
    a <- assertEq "an empty entry is no miss" (Going, 0, True)
        (o, remaining 0 (flMisses e), any ("Enter your passphrase" `isInfixOf`) (flNote e))
    g <- foldM (\x _ -> wrongEntry 100 x) f [1 :: Int, 2, 3]
    b <- assertEq "three misses: one second" 1 (remaining 100 (flMisses g))
    h <- wrongEntry 200 g
    c <- assertEq "four: two" 2 (remaining 200 (flMisses h))
    d <- assertEq "up to thirty" [0, 0, 1, 2, 4, 8, 16, 30, 30] (map waitAfter [1 .. 9])
    (i, o') <- update 200.5 (EType "abc") h
    v <- view 200.5 h
    e' <- assertEq "keys are ignored, the wait is shown" (Going, 0, True)
        (o', secretLength (flPass i), any ("Wait 2 seconds" `isInfixOf`) (vwBody v))
    (_, q) <- update 200.5 EQuit h
    f' <- assertEq "Quit still works" Quit q
    pure (a && b && c && d && e' && f')

testField :: IO Bool
testField = do
    f <- unlockStart
    (g, _) <- send f [EType "ab\r\ncd", ELeft, EBackspace]
    text <- secretText (flPass g)
    a <- assertEq "paste loses line breaks; editing at the cursor" "abd" text
    v <- view 0 g
    b <- assertEq "dots, not the text" (True, False)
        (any ("\x25CF\x25CF" `isInfixOf`) (vwBody v), any ("abd" `isInfixOf`) (vwBody v))
    (s, _) <- send g [EShow]
    v' <- view 0 s
    c <- assertEq "Show reveals it" True (any ("ab" `isInfixOf`) (vwBody v'))
    (t, _) <- at [EType strong, EShow, EEnter] >>= \x -> pure (x, Going)
    d <- assertEq "leaving the field hides it" False (flShown t)
    pure (a && b && c && d)

lay80 :: Layout
lay80 = calcLayout 24 80

testDrawn :: IO Bool
testDrawn = do
    weak <- at [EType "1234", EEnter, EType "1234", EEnter]
    flows <- sequence
        [ firstStart, at [ETab, ETab, ETab, EEnter], pure weak
        , unlockStart >>= wrongEntry 0 >>= wrongEntry 0 >>= wrongEntry 0 ]
    fits <- mapM (\f -> do
        ov <- startOverlay 0 f
        let shown = overlayView lay80 ov 0
            (_, _, w, h) = dvBox shown
        -- The border holds the title and a space before [X].
        pure (length (dvRows shown) <= h - 2 && displayWidth (ovTitle ov) <= w - 9)) flows
    a <- assertEq "every step fits 80x24 without scrolling, title whole" (replicate (length flows) True) fits
    clicks <- mapM (\f -> do
        ov <- startOverlay 0 f
        let shown = overlayView lay80 ov 0
            (r0, c0, w, h) = dvBox shown
            found = [ e | row <- [r0 .. r0 + h], col <- [c0 .. c0 + w]
                        , Just e <- [startEvent lay80 ov f (KeyMouseLeft row col)] ]
        pure (all (\btn -> EPress btn `elem` found) (flowButtons f) && EQuit `elem` found)) flows
    b <- assertEq "every button and [X] can be clicked" (replicate (length flows) True) clicks
    pure (a && b)

-- | y and n answer the question; a paste never does.
testYesNoKeys :: IO Bool
testYesNoKeys = do
    let weak = at [EType "1234", EEnter, EType "1234", EEnter]
        answer key = weak >>= \f -> send f [key]
    y <- mapM (fmap (\(f, o) -> (flStep f, o)) . answer . EType) ["y", "Y", "n", "N", "x"]
    a <- assertEq "weak: y yes, n no"
        [(WeakPass, Done), (WeakPass, Done), (StartScreen, Going), (StartScreen, Going), (WeakPass, Going)] y
    p <- mapM (fmap (flStep . fst) . answer . EPaste) ["y", "n", "yes"]
    b <- assertEq "weak: a paste does nothing" (replicate 3 WeakPass) p
    w <- weak
    ov <- startOverlay 0 w
    c <- assertEq "it shows y/N" True ("y/N" `isInfixOf` ovHint ov)
    d <- assertEq "a paste is told from a typed key" (Just (EPaste "y"))
        (startEvent lay80 ov w (KeyPaste "y"))
    pure (a && b && c && d)

-- | While the wait runs the keyboard can still choose and press Quit.
testWaitQuit :: IO Bool
testWaitQuit = do
    f <- unlockStart >>= wrongEntry 0 >>= wrongEntry 0 >>= wrongEntry 0
    let press events = foldM (\(x, o) e -> if o == Going then update 0.5 e x else pure (x, o)) (f, Going) events
    (_, o) <- press [ETab, EEnter]
    a <- assertEq "Tab to Quit, Enter" Quit o
    (_, o') <- press [EBackTab, EBackTab, ETab, ETab, ETab, EEnter]
    b <- assertEq "Shift+Tab and Tab move" Quit o'
    (x, o'') <- press [EEnter, EType "abc", EShow, EPress BUnlock, ELeft, EEsc]
    c <- assertEq "the rest stays ignored" (Going, 0, False, 1)
        (o'', secretLength (flPass x), flShown x, flFocus x)
    pure (a && b && c)
