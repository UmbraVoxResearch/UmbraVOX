-- SPDX-License-Identifier: Apache-2.0
-- | The start dialogs (D25-28 to D25-31): the steps, what they keep, the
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
    putStrLn "[start-flow] first start dialogs and unlock"
    and <$> sequence
        [ testGenerated, testTyped, testBack, testQuit, testUnlockWaits, testField, testDrawn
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
    f <- at [EEnter, EType "Ada", EEnter, EEnter]
    a <- assertEq "Make one for me is the default: the words are shown" ShowWords (flStep f)
    words' <- maybe (pure "") secretText (flWords f)
    b <- assertEq "eight words" 8 (length (words words'))
    (g, _) <- send f [EEnter, EType "not the words", EEnter]
    c <- assertEq "they must be typed back" TypeWords (flStep g)
    (h, _) <- send g [EType words', EEnter]
    d <- assertEq "then who may ask you, default no" (AskWho, "No (default)")
        (flStep h, buttonLabel h (buttons AskWho !! flFocus h))
    (i, o) <- send h [EEnter]
    pass <- passphraseOf i
    e <- assertEq "done with the words and no requests" (Done, False, words', "Ada")
        (o, flAllow i, pass, lnText (flName i))
    pure (a && b && c && d && e)

testTyped :: IO Bool
testTyped = do
    f <- at [EEnter, EEnter, ETab, EEnter]
    a <- assertEq "Type my own" TypePass (flStep f)
    (w, _) <- send f [EType "1234", EEnter]
    b <- assertEq "a weak one asks, No chosen" (WeakPass, "No")
        (flStep w, buttonLabel w (buttons WeakPass !! flFocus w))
    -- A new flow for No: the buffers of a flow are wiped as it goes on.
    (y, _) <- send w [ETab, EEnter, EType "1234", EEnter]
    d <- assertEq "yes: confirmed and on" AskWho (flStep y)
    v <- at [EEnter, EEnter, ETab, EEnter, EType "1234", EEnter]
    (n, _) <- send v [EEnter]
    c <- assertEq "no: typed again from empty" (TypePass, 0) (flStep n, secretLength (flPass n))
    f' <- at [EEnter, EEnter, ETab, EEnter]
    (g, _) <- send f' [EType strong, EEnter, EType "different", EEnter]
    e <- assertEq "a different second entry stays and is asked again" (ConfirmPass, 0)
        (flStep g, secretLength (flAgain g))
    (h, o) <- send g [EType strong, EEnter, ETab, EEnter]
    pass <- passphraseOf h
    i <- assertEq "yes to requests" (Done, True, strong) (o, flAllow h, pass)
    pure (a && b && c && d && e && i)

testBack :: IO Bool
testBack = do
    f <- at [EEnter, EType "Ada", EEnter, ETab, EEnter, EType strong, EEnter, EType strong, EEnter, EEsc]
    a <- assertEq "Back from the last step: confirm again, from empty" (ConfirmPass, 0, strong)
        . (,,) (flStep f) (secretLength (flAgain f)) =<< secretText (flPass f)
    (g, _) <- send f [EEsc, EEsc, EEsc]
    b <- assertEq "Back to the name keeps it" (NameStep, "Ada") (flStep g, lnText (flName g))
    pure (a && b)

testQuit :: IO Bool
testQuit = do
    states <- mapM at [[], [EEnter], [EEnter, EEnter], [EEnter, EEnter, EEnter]]
    outcomes <- mapM (\f -> snd <$> update 0 EQuit f) states
    assertEq "Quit ends it at any step" (replicate 4 Quit) outcomes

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
    (t, _) <- at [EEnter, EEnter, ETab, EEnter] >>= \x -> send x [EType strong, EShow, EEnter]
    d <- assertEq "leaving the step hides it" False (flShown t)
    pure (a && b && c && d)

lay80 :: Layout
lay80 = calcLayout 24 80

testDrawn :: IO Bool
testDrawn = do
    words' <- at [EEnter, EEnter, EEnter]
    weak <- at [EEnter, EEnter, ETab, EEnter, EType "1234", EEnter]
    flows <- sequence
        [ firstStart, at [EEnter], at [EEnter, EEnter], at [EEnter, EEnter, ETab, EEnter]
        , pure weak, at [EEnter, EEnter, ETab, EEnter, EType strong, EEnter], pure words'
        , fst <$> send words' [EEnter], at [EEnter, EEnter, ETab, EEnter, EType strong, EEnter, EType strong, EEnter]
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
        pure (all (\btn -> EPress btn `elem` found) (buttons (flStep f)) && EQuit `elem` found)) flows
    b <- assertEq "every button and [X] can be clicked" (replicate (length flows) True) clicks
    pure (a && b)

-- | y and n answer the two questions; a paste never does.
testYesNoKeys :: IO Bool
testYesNoKeys = do
    let weak = at [EEnter, EEnter, ETab, EEnter, EType "1234", EEnter]
        who = at [EEnter, EEnter, ETab, EEnter, EType strong, EEnter, EType strong, EEnter]
        answer flow key = flow >>= \f -> send f [key]
    y <- mapM (fmap (flStep . fst) . answer weak . EType) ["y", "Y", "n", "N", "x"]
    a <- assertEq "weak: y yes, n no" [ConfirmPass, ConfirmPass, TypePass, TypePass, WeakPass] y
    p <- mapM (fmap (flStep . fst) . answer weak . EPaste) ["y", "n", "yes"]
    b <- assertEq "weak: a paste does nothing" (replicate 3 WeakPass) p
    w <- mapM (fmap (\(f, o) -> (o, flAllow f)) . answer who . EType) ["y", "Y", "n", "N", "x"]
    c <- assertEq "who may ask: y yes, n no"
        [(Done, True), (Done, True), (Done, False), (Done, False), (Going, False)] w
    v <- fmap (snd) (answer who (EPaste "y"))
    d <- assertEq "who may ask: a paste does nothing" Going v
    hints <- mapM (\f -> ovHint <$> (f >>= startOverlay 0)) [weak, who]
    e <- assertEq "both show y/N" [True, True] (map ("y/N" `isInfixOf`) hints)
    w' <- who
    ov <- startOverlay 0 w'
    f <- assertEq "a paste is told from a typed key" (Just (EPaste "y"))
        (startEvent lay80 ov w' (KeyPaste "y"))
    pure (a && b && c && d && e && f)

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
