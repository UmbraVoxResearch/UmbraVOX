-- SPDX-License-Identifier: Apache-2.0
-- | The review mark (D22-48, L22-02): the source value, every surface that
-- must carry it, and the documents, so none can drift.
module Test.App.ReviewMark (runTests) where

import Control.Monad (forM)
import Data.List (isInfixOf, isPrefixOf, tails)

import Test.Util (assertEq)
import UmbraVox.App.Cli (uiUsage)
import UmbraVox.ReviewMark
import UmbraVox.Runtime.Headless (headlessUsage)
import UmbraVox.TUI.Dialog (aboutOverlayLines, helpOverlayLines, lockedPassphraseLines)
import UmbraVox.TUI.Input (menuTabAtColumn)
import UmbraVox.TUI.Render (lockScreenLines, menuBarFill)
import UmbraVox.TUI.Types (MenuTab, menuTabLabel)
import UmbraVox.Version (version)

runTests :: IO Bool
runTests = do
    putStrLn "Test.App.ReviewMark"
    putStrLn (replicate 40 '-')
    results <- sequence [testValue, testSurfaces, testMenuBar, testDocs]
    pure (and results)

sentences :: [String]
sentences =
    [ "UmbraVOX has not been independently verified."
    , "No outside experts have checked its security yet." ]

testValue :: IO Bool
testValue = do
    let review v = Just (Review "r" "2027-01-01" "00" v)
    a <- assertEq "no outside review of this version yet" (True, Nothing)
        (noticeApplies version reviewed, fmap rvVersion reviewed)
    b <- assertEq "a review hides the notice for its own version only"
        (False, True) (noticeApplies version (review version), noticeApplies version (review "0.0.1"))
    c <- assertEq "the sentences" sentences reviewNoticeLines
    d <- assertEq "the short mark, without the word used for contacts" (Just "No outside review") reviewShortMark
    pure (a && b && c && d)

testSurfaces :: IO Bool
testSurfaces = do
    let has ls = all (\s -> any (s `isInfixOf`) ls) sentences
    results <- forM
        [ ("Help", helpOverlayLines), ("About", aboutOverlayLines)
        , ("--help", lines uiUsage), ("headless --help", lines headlessUsage)
        , ("lock screen", lockScreenLines False), ("unlock prompt", lockedPassphraseLines "Unlock" (False, "")) ]
        (\(name, ls) -> assertEq (name ++ " carries the notice") True (has ls))
    near <- assertEq "About: the notice is near the version" True
        (any (\ls -> version `isInfixOf` concat (take 2 ls)
                    && or [ s `isInfixOf` l | s <- take 1 sentences, l <- take 4 ls ])
            (tails aboutOverlayLines))
    pure (and (near : results))

-- | At 80 columns the mark is in the bar's filler and each menu click still
-- lands on its item.
testMenuBar :: IO Bool
testMenuBar = do
    let tabs = [minBound .. maxBound] :: [MenuTab]
        labels = map menuTabLabel tabs
        fillW = 80 - (1 + sum (map ((+ 1) . length) labels)) - 2
        (dashes, mark) = menuBarFill fillW reviewShortMark
        bar = "\x256D" ++ dashes ++ mark ++ "\x2502" ++ concatMap (++ "\x2502") labels ++ "\x256E"
        column label = sum (take 1 [ n | (n, t) <- zip [1 ..] (tails bar), label `isPrefixOf` t ])
    a <- assertEq "the bar is 80 columns and holds the mark" (80, True)
        (length bar, "No outside review" `isInfixOf` bar)
    b <- assertEq "clicks on each tab's first and last column" (map Just (concatMap (\t -> [t, t]) tabs))
        (concatMap (\l -> map (menuTabAtColumn 80) [column l, column l + length l - 1]) labels)
    c <- assertEq "a bar too narrow keeps its width and drops no tab" ("\x2500\x2500", "")
        (menuBarFill 2 reviewShortMark)
    pure (a && b && c)

testDocs :: IO Bool
testDocs = do
    results <- forM
        [ "README.md", "doc/QUICKSTART.md", "doc/USER-GUIDE.md", "packaging/linux-x86_64/INSTALL.txt"
        , "scripts/dist-package-linux.sh" ]
        (\path -> do
            text <- readFile path
            let plain = filter (/= '*') text
            assertEq (path ++ " states the notice word for word") True
                (all (\s -> s `isInfixOf` plain) reviewNoticeLines))
    pure (and results)
