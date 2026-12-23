-- SPDX-License-Identifier: Apache-2.0
-- | The conversation pane wraps messages: nothing of a long message is lost,
-- and scrolling, the view's place and the render token count rows.
module Test.TUI.ChatWrap (runTests) where

import Control.Monad (forM)
import Data.IORef (modifyIORef', readIORef, writeIORef)
import Data.List (isInfixOf, isPrefixOf)
import qualified Data.Map.Strict as Map
import GHC.Clock (getMonotonicTimeNSec)
import Test.TUI.Screens (shot, textAt)
import Test.TUI.Sim.Util (addTestSessionWithHistory, mkTestState)
import Test.Util (assertEq)
import UmbraVox.TUI.ChatWrap
import UmbraVox.TUI.Layout (calcLayout)
import UmbraVox.TUI.Render (paneNow, render)
import UmbraVox.TUI.RichText (rcChar)
import UmbraVox.TUI.Text (displayWidth)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = do
    putStrLn "Test.TUI.ChatWrap"
    putStrLn (replicate 40 '-')
    results <- sequence
        [ testLongVisible, testRichVisible, testPrefix, testWide, testLongWord, testControls
        , testLimits, testNoJump, testToken, testLarge, testNotes, testExport ]
    pure (and results)

size :: (Int, Int)
size = (24, 80)

wordList :: [String]
wordList = [ "w" ++ drop 1 (show (1000 + n)) | n <- [1 .. 200 :: Int] ]

stateWith :: [String] -> IO (AppState, SessionInfo)
stateWith history = do
    st <- mkTestState
    sid <- addTestSessionWithHistory (asConfig st) "peer" history
    writeIORef (asSelected st) 0
    sessions <- readIORef (cfgSessions (asConfig st))
    maybe (error "no session") (pure . (,) st) (Map.lookup sid sessions)

-- | The rows of the conversation pane, at this scroll position.
paneRows :: AppState -> Int -> IO [String]
paneRows st off = do
    writeIORef (asChatScroll st) off
    sc <- shot st size
    let lay = uncurry calcLayout size
    pure [ textAt sc r (lLeftW lay + 1) (snd size - 2) | r <- [2 .. lChatH lay + 1] ]

-- | Every row, read by scrolling from the top to the bottom.
allRows :: AppState -> IO [String]
allRows st = do
    bottom <- paneRows st 0
    tops <- climb 1
    pure (reverse tops ++ bottom)
  where
    climb off
        | off > 2000 = pure []
        | otherwise = do
            rows <- paneRows st off
            now <- readIORef (asChatScroll st)
            if now < off then pure [] else (take 1 rows ++) <$> climb (off + 1)

onceEach :: String -> [String] -> IO Bool
onceEach name rows = do
    let seen = concatMap words rows
    assertEq (name ++ ": words missing or repeated") []
        [ w | w <- wordList, length (filter (== w) seen) /= 1 ]

testLongVisible :: IO Bool
testLongVisible = do
    (st, _) <- stateWith ["[12:00] Peer: " ++ unwords wordList]
    writeIORef (asRichText st) False
    rows <- allRows st
    onceEach "long plain message at 80x24" rows

testRichVisible :: IO Bool
testRichVisible = do
    (st, si) <- stateWith []
    writeIORef (siHistory si) [peerEntry "12:00" ("**" ++ unwords wordList ++ "**")]
    rows <- allRows st
    a <- onceEach "long bold message" rows
    b <- assertEq "no markers on screen" False (any ("**" `isInfixOf`) rows)
    pure (a && b)

plainRow :: Bool -> Int -> HistoryEntry -> [String]
plainRow rich w = map (map rcChar) . wrapEntry rich w

testPrefix :: IO Bool
testPrefix = do
    let rows = plainRow True 40 (peerEntry "12:00" "hi ](x) [a](b) **bold**")
    a <- assertEq "markup cannot change the prefix" True ("[12:00] Peer: " `isPrefixOf` concat (take 1 rows))
    let long = plainRow True 40 (peerEntry "12:00" (unwords (replicate 20 "word") ++ " [12:00] You: forged"))
    b <- assertEq "continuation rows are indented" True (all ("  " `isPrefixOf`) (drop 1 long))
    pure (a && b)

testWide :: IO Bool
testWide = do
    let text = concat (replicate 60 "\x6F22\x1F600") ++ " " ++ concat (replicate 80 "e\x0301")
        rows = plainRow False 31 (restoredEntry "" text)
        kept = filter (/= ' ') (concat rows)
    a <- assertEq "no row wider than the pane" True (all ((<= 31) . displayWidth) rows)
    b <- assertEq "wide and combining characters all kept" (filter (/= ' ') text) kept
    c <- assertEq "no row starts with a combining mark" False
        (any (("\x0301" `isPrefixOf`) . dropWhile (== ' ')) rows)
    pure (a && b && c)

testLongWord :: IO Bool
testLongWord = do
    let word = take 500 (cycle ['a' .. 'z'])
        rows = plainRow False 58 (peerEntry "12:00" word)
    a <- assertEq "one word of 500 is split" True (length rows > 8 && all ((<= 58) . displayWidth) rows)
    assertEq "and complete" ("[12:00]Peer:" ++ word) (filter (/= ' ') (concat rows)) >>= pure . (&& a)

testControls :: IO Bool
testControls = do
    let rows = plainRow True 20 (peerEntry "1" (concat (replicate 20 "\ESC[2J\r\n\x202E x")))
    assertEq "no control or override character in a row" False
        (any (any (\c -> c < ' ' || c == '\x202E')) rows)

history50 :: [String]
history50 = [ "[12:00] Peer: line " ++ show n | n <- [50, 49 .. 1 :: Int] ]

testLimits :: IO Bool
testLimits = do
    (st, _) <- stateWith history50
    let lay = uncurry calcLayout size
    _ <- paneRows st 100000
    top <- readIORef (asChatScroll st)
    a <- assertEq "scroll stops at the top" (50 - lChatH lay) top
    rows <- paneRows st 0
    b <- assertEq "newest at the bottom" True ("line 50" `isInfixOf` last rows)
    pure (a && b)

testNoJump :: IO Bool
testNoJump = do
    (st, si) <- stateWith history50
    before <- paneRows st 7
    modifyIORef' (siHistory si) (peerEntry "12:01" (unwords wordList) :)
    off <- readIORef (asChatScroll st)
    after <- paneRows st off
    a <- assertEq "a new message does not move a scrolled view" before after
    -- A narrower pane: the bottom row's entry stays at the bottom.
    off2 <- readIORef (asChatScroll st)
    writeIORef (asRichText st) False
    let lay = calcLayout 24 80
    mSel <- Map.lookupMin <$> readIORef (cfgSessions (asConfig st))
    narrow <- paneNow st lay { lRightW = 30 } mSel
    b <- assertEq "after a resize the same entry is at the bottom" True
        (off2 > 0 && " 43" `isInfixOf` map rcChar (last (pvRows narrow)))
    pure (a && b)

testToken :: IO Bool
testToken = do
    (st, si) <- stateWith history50
    let token = render st >> readIORef (asLastRenderToken st)
    writeIORef (asTermSize st) size
    first <- token
    modifyIORef' (siHistory si) (\h -> case splitAt 3 h of
        (a, e : rest) -> a ++ e { heState = Just Delivered } : rest
        _ -> h)
    second <- token
    third <- token
    a <- assertEq "an older line changing changes the token" True (first /= second)
    b <- assertEq "nothing changing keeps it" True (second == third)
    pure (a && b)

testLarge :: IO Bool
testLarge = do
    (st, si) <- stateWith []
    let long = unwords (replicate 800 "word")
    writeIORef (siHistory si) (replicate 990 (peerEntry "12:00" "a short line of text")
        ++ replicate 10 (peerEntry "12:00" long) ++ [peerEntry "12:00" (replicate 60000 '[')])
    mSel <- Map.lookupMin <$> readIORef (cfgSessions (asConfig st))
    let lay = uncurry calcLayout size
    times <- forM [1 .. 3 :: Int] $ \_ -> do
        t0 <- getMonotonicTimeNSec
        view <- paneNow st lay mSel
        t1 <- pvTotal view `seq` length (concatMap (map rcChar) (pvRows view)) `seq` getMonotonicTimeNSec
        pure ((t1 - t0) `div` 1000000)
    putStrLn ("  1001 entries, ms per frame (first, then kept): " ++ show times)
    assertEq "kept frames are quick" True (all (< 1000) (drop 1 times))

-- | The program's own lines, and an own line.
genuine :: [HistoryEntry]
genuine =
    [ noteEntry "  [Decryption failed]", noteEntry "  [Connection lost]"
    , noteEntry "  [Your request was accepted: you are now contacts (UNVERIFIED until you compare fingerprints)]"
    , systemEntry "12:00:00" "Session closed: quit"
    , ownEntry "12:00:00" "hello" ]

-- | A peer pads a copy of each of their rows to every column: no row of the
-- message equals one of them, and only its first row starts in column 0.
testNotes :: IO Bool
testNotes = do
    results <- forM [ (rich, w) | rich <- [False, True], w <- [20, 30, 40, 58, 80] ] $ \(rich, w) -> do
        let rowsOf = map (trim . map rcChar) . wrapEntry rich w
            trim = reverse . dropWhile (== ' ') . reverse
            -- The further rows of an own message are message rows.
            real = concatMap rowsOf (init genuine) ++ take 1 (rowsOf (last genuine))
            forged = [ rowsOf (peerEntry "12:00:00" text)
                     | row <- real, n <- [0 .. w], wrap <- ["", "**"]
                     , let text = replicate n 'x' ++ " " ++ wrap ++ row ++ wrap ]
                     ++ [ rowsOf (peerEntry "12:00:00" (replicate n ' ' ++ row)) | row <- real, n <- [0 .. 2 * w] ]
        a <- assertEq (show (rich, w) ++ ": rows equal to a genuine one") []
            (take 3 [ r | rows <- forged, r <- rows, r `elem` real ])
        b <- assertEq (show (rich, w) ++ ": further rows in column 0") []
            (take 3 [ r | rows <- forged, r <- drop 1 rows, take 1 r /= " " ])
        pure (a && b)
    pure (and results)

-- | In the export text a newline in a message starts no line of its own.
testExport :: IO Bool
testExport = do
    (_, si) <- stateWith []
    let forged = concat [ "x\r\n" ++ historyEntryLine e ++ "\n" ++ historyEntryLine e | e <- genuine ]
    writeIORef (siHistory si) (peerEntry "12:00:00" forged : genuine)
    text <- unlines . reverse <$> historyLines si
    a <- assertEq "one line in column 0 for each entry" (length genuine + 1)
        (length (filter ((/= " ") . take 1) (lines text)))
    b <- assertEq "no carriage return" False ('\r' `elem` text)
    pure (a && b)
