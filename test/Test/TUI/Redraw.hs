-- SPDX-License-Identifier: Apache-2.0
-- | Terminal input and drawing: what the mouse reports, how fast and how
-- often the event loop redraws, and what a redraw writes.
module Test.TUI.Redraw (runTests, written, withStdinPipe) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, bracket, finally, try)
import Control.Monad (forM_, unless)
import Data.Char (isDigit)
import Data.IORef (readIORef, writeIORef)
import Data.List (isInfixOf)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import System.Directory (removeFile)
import System.FilePath ((</>))
import System.IO
import System.Process (createPipe)

import Test.TUI.Sim.Util
import Test.Util (assertEq, getProjectTmpDir)
import UmbraVox.TUI.Dialog (DialogView(..), dialogView, helpOverlayLines, promptOverlayLines)
import UmbraVox.TUI.Input (eventLoop, handleEvent, readKey)
import UmbraVox.TUI.Layout (calcLayout)
import UmbraVox.TUI.Render (render)
import UmbraVox.TUI.Terminal (withRawMode)
import UmbraVox.TUI.Types

runTests :: IO Bool
runTests = do
    putStrLn "[redraw] mouse reports, key latency and redraws"
    and <$> sequence
        [ testMouseReports, testEditKeys, testMouseModes, testKeyLatency, testWheelBurst
        , testPromptRedraw, testScrollRedraw, testLockedRedraw ]

-- | Run @act@ with standard input read from a pipe; it gets the writer.
withStdinPipe :: (Handle -> IO a) -> IO a
withStdinPipe act = do
    (readEnd, writeEnd) <- createPipe
    bracket (hDuplicate stdin) (\old -> hDuplicateTo old stdin >> hClose old) $ \_ -> do
        hDuplicateTo readEnd stdin
        hSetBuffering stdin NoBuffering
        hSetEncoding stdin utf8
        hSetBuffering writeEnd NoBuffering
        act writeEnd `finally` (hClose writeEnd >> hClose readEnd)

-- | What @act@ writes to standard output.
written :: IO () -> IO String
written act = do
    dir <- getProjectTmpDir
    let path = dir </> "redraw.txt"
    bracket (openFile path WriteMode) hClose $ \file -> do
        hSetEncoding file utf8
        hFlush stdout
        bracket (hDuplicate stdout) (\old -> hDuplicateTo old stdout >> hClose old) $ \_ -> do
            hDuplicateTo file stdout
            act
            hFlush stdout
    out <- withFile path ReadMode $ \h -> do
        hSetEncoding h utf8
        s <- hGetContents h
        length s `seq` pure s
    removeFile path
    pure out

testMouseReports :: IO Bool
testMouseReports = withStdinPipe $ \w -> do
    let event s = hPutStr w s >> hFlush w >> readKey
    release <- event "\ESC[<0;10;5m"
    drag <- event "\ESC[<32;11;6M"
    right <- event "\ESC[<2;10;5M"
    a <- assertEq "the release of the left button" True (release == KeyMouseRelease 5 10)
    b <- assertEq "a drag with the left button" True (drag == KeyMouseDrag 6 11)
    c <- assertEq "the right button is read" True (right /= KeyIgnored && right /= KeyUnknown)
    pure (a && b && c)

testEditKeys :: IO Bool
testEditKeys = withStdinPipe $ \w -> do
    let event s = hPutStr w s >> hFlush w >> readKey
    got <- mapM event
        [ "\ESC[3~", "\ESC[1;5D", "\ESC[1;5C", "\ESC[1;6D", "\ESC[1;6C", "\ESC[1;2A", "\ESC[1;2B"
        , "\SOH", "\ETX", "\SYN" ]
    assertEq "the editing keys are read" True (got ==
        [ KeyDelete, KeyWordLeft, KeyWordRight, KeyShiftWordLeft, KeyShiftWordRight, KeyShiftUp, KeyShiftDown
        , KeyCtrlA, KeyCtrlC, KeyCtrlV ])

testMouseModes :: IO Bool
testMouseModes = withStdinPipe $ \_ -> do
    out <- written (() <$ (try (withRawMode (pure ())) :: IO (Either SomeException ())))
    a <- assertEq "motion with a button held is asked for" True ("\ESC[?1002h" `isInfixOf` out)
    b <- assertEq "and switched off again" True ("\ESC[?1002l" `isInfixOf` out)
    pure (a && b)

-- | Wait up to two seconds for @done@.
await :: IO Bool -> IO ()
await done = go (2000 :: Int)
  where
    go n = done >>= \ok -> unless (ok || n == 0) (threadDelay 1000 >> go (n - 1))

-- | Run the event loop over a pipe while @drive@ types into it; what the
-- loop wrote.
looping :: AppState -> (Handle -> IO ()) -> IO String
looping st = loopingFrom st ""

-- | The same, with @waiting@ already in the pipe when the loop first reads.
loopingFrom :: AppState -> String -> (Handle -> IO ()) -> IO String
loopingFrom st waiting drive = withStdinPipe $ \w -> written $ do
    hPutStr w waiting >> hFlush w
    over <- newEmptyMVar
    _ <- forkIO (eventLoop st `finally` putMVar over ())
    drive w
    threadDelay 400000
    writeIORef (asRunning st) False
    hPutStr w "x" >> hFlush w
    takeMVar over

chatState :: IO AppState
chatState = do
    st <- mkChatState
    writeIORef (asFocus st) ChatPane
    writeIORef (asTermSize st) (40, 120)
    _ <- written (render st)
    pure st

-- | A loop that answers a key only at its next tick (250 ms) needs more than
-- two seconds each time; a busy machine is slow only now and then, so the
-- best of at most three tries counts.
testKeyLatency :: IO Bool
testKeyLatency = go (3 :: Int)
  where
    go left = do
        secs <- tenKeys
        putStrLn ("  ten keys, one at a time: " ++ show secs ++ " s")
        if secs >= 1.0 && left > 1
            then go (left - 1)
            else assertEq "a key is taken when it arrives (ten keys under 1 s)" True (secs < 1.0)

-- | Seconds for ten keys, each typed when the one before was taken.
tenKeys :: IO Double
tenKeys = do
    st <- chatState
    spent <- newEmptyMVar
    _ <- looping st $ \w -> do
        threadDelay 100000
        start <- getMonotonicTimeNSec
        forM_ [1 .. 10] $ \n -> do
            threadDelay 20000
            hPutStr w "a" >> hFlush w
            await ((>= n) . length <$> readIORef (asInputBuf st))
        end <- getMonotonicTimeNSec
        putMVar spent (fromIntegral (end - start) / 1e9)
    takeMVar spent

testWheelBurst :: IO Bool
testWheelBurst = do
    let run n = do
            st <- mkTestState
            _ <- addTestSessionWithHistory (asConfig st) "peer" [ "line " ++ show i | i <- [1 .. 400 :: Int] ]
            writeIORef (asFocus st) ChatPane
            writeIORef (asTermSize st) (40, 120)
            writeIORef (asChatScroll st) 160
            _ <- written (render st)
            loopingFrom st (concat (replicate n "\ESC[<65;60;10M")) $ \_ ->
                await ((\o -> abs (o - 160) >= 3 * n) <$> readIORef (asChatScroll st))
    one <- length <$> run 1
    many <- length <$> run 50
    putStrLn ("  bytes drawn: one wheel step " ++ show one ++ ", fifty waiting " ++ show many)
    assertEq "fifty waiting wheel events are drawn once" True (one > 0 && many <= 2 * one)

-- | The cursor positions a frame writes to.
moves :: String -> [(Int, Int)]
moves ('\ESC' : '[' : rest)
    | (r@(_ : _), ';' : more) <- span isDigit rest, (c@(_ : _), 'H' : after) <- span isDigit more =
        (read r, read c) : moves after
moves (_ : rest) = moves rest
moves [] = []

-- | What the redraw after @key@ writes, and whether it stayed in the box of
-- the dialog with these lines.
dialogRedraw :: DialogMode -> InputEvent -> IO [String] -> IO Bool
dialogRedraw dlg key linesNow = do
    st <- chatState
    writeIORef (asTermSize st) (24, 80)
    writeIORef (asDialogMode st) (Just dlg)
    _ <- written (render st)
    handleEvent st key
    out <- written (render st)
    lns <- linesNow
    let (r0, c0, w, h) = dvBox (dialogView (calcLayout 24 80) lns 0)
        outside = [ p | p@(r, c) <- moves out, r < r0 || r >= r0 + h || c < c0 || c >= c0 + w ]
    a <- assertEq (show dlg ++ ": something is drawn") True (not (null (moves out)))
    b <- assertEq (show dlg ++ ": no row outside the box is written") [] (take 3 outside)
    c <- assertEq (show dlg ++ ": the screen is not cleared") False ("\ESC[2J" `isInfixOf` out)
    d <- assertEq (show dlg ++ ": one synchronized frame") True
        ("\ESC[?2026h" `isInfixOf` out && "\ESC[?2026l" `isInfixOf` out)
    pure (a && b && c && d)

testPromptRedraw :: IO Bool
testPromptRedraw = dialogRedraw (DlgPrompt "Set Port" (\_ -> pure ())) (KeyChar '7')
    (pure (promptOverlayLines "Set Port" "7"))

testScrollRedraw :: IO Bool
testScrollRedraw = dialogRedraw DlgHelp KeyDown (pure helpOverlayLines)

testLockedRedraw :: IO Bool
testLockedRedraw = do
    st <- chatState
    writeIORef (cfgLocked (asConfig st)) True
    writeIORef (asTermSize st) (24, 80)
    handleEvent st KeyEnter
    _ <- written (render st)
    handleEvent st (KeyChar 'p')
    out <- written (render st)
    a <- assertEq "locked prompt: the dot is drawn" True ("\x25CF" `isInfixOf` out)
    b <- assertEq "locked prompt: the screen is not cleared" False ("\ESC[2J" `isInfixOf` out)
    pure (a && b)
