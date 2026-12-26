-- SPDX-License-Identifier: Apache-2.0
-- | Draws the start dialogs ('UmbraVox.App.StartFlow') with the frame of the
-- app's dialogs and runs them, before the client has any state.  Each run
-- enters the alternate screen and restores the terminal before it returns,
-- so that whatever is printed afterwards is printed on the normal screen.
module UmbraVox.TUI.StartDialog
    ( runFirstStart
    , newUnlockDialog
    , runUnlock
    , refuseUnlock
    ) where

import Control.Concurrent (threadWaitRead)
import Control.Exception (bracket_)
import Control.Monad (forM_, when)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import GHC.Clock (getMonotonicTime)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hFlush, hReady, stdin, stdout)
import System.Timeout (timeout)

import UmbraVox.App.Backoff (Misses(..))
import UmbraVox.App.StartFlow
import UmbraVox.TUI.Dialog
import UmbraVox.TUI.FlowView
import UmbraVox.TUI.Input (dropTyped, readKey)
import UmbraVox.TUI.Layout (calcLayout, clampSize)
import UmbraVox.TUI.Render (sizeWarningLines)
import UmbraVox.TUI.Terminal
import UmbraVox.TUI.Types

-- | Run @flow@ until it ends; @size@ is kept up to date by the caller's
-- resize handler.  The terminal is as before on return.
run :: IORef (Int, Int) -> Flow -> IO (Flow, Outcome)
run size flow0 = withRawMode $ bracket_ enter leave (loop size Nothing flow0)
  where
    enter = putStr "\ESC[?1049h" >> clearScreen
    leave = clearScreen >> putStr "\ESC[?1049l" >> hFlush stdout

loop :: IORef (Int, Int) -> Maybe ((Int, Int), [(Int, Int, String)]) -> Flow -> IO (Flow, Outcome)
loop size drawn flow = do
    (rows, cols) <- readIORef size
    now <- getMonotonicTime
    let small = rows < 24 || cols < 80
        (r, c) = clampSize rows cols
        lay = calcLayout r c
    ov <- startOverlay now flow
    let painted
            | small = [ (i, 1, l) | (i, l) <- zip [1 ..] (sizeWarningLines cols rows False) ]
            | otherwise = paintRows (paintOverlay lay ov 0)
        this = Just ((rows, cols), painted)
    when (this /= drawn) $ frame $ do
        when (fmap fst drawn /= Just (rows, cols)) clearScreen
        when (not small && fmap (length . snd) drawn /= Just (length painted)) clearScreen
        forM_ painted $ \(row, col, t) -> goto row col >> putStr t
    ready <- hReady stdin
    if not ready
        then timeout 200000 (threadWaitRead 0) >> loop size this flow
        else do
            key <- readKey
            -- Only Quit works while the terminal is too small to show what
            -- the other keys would do.
            case startEvent lay ov flow key of
                Just event | not small || event == EQuit -> do
                    at <- getMonotonicTime
                    (flow', outcome) <- update at event flow
                    -- Keys typed before a question is drawn do not answer it.
                    when (flStep flow' /= flStep flow && isQuestion (flStep flow')) dropTyped
                    if outcome == Going
                        then loop size this flow'
                        else pure (flow', outcome)
                _ -> loop size this flow

finish :: Flow -> Outcome -> IO Flow
finish flow Quit = wipeFlow flow >> exitSuccess
finish flow _ = pure flow

-- | The first start's five steps; Quit ends the program with nothing made.
runFirstStart :: IORef (Int, Int) -> IO Flow
runFirstStart size = firstStart >>= run size >>= uncurry finish

-- | The unlock dialog, kept between tries so that wrong entries count.
newUnlockDialog :: IO (IORef Flow)
newUnlockDialog = unlockStart >>= newIORef

runUnlock :: IORef (Int, Int) -> IORef Flow -> IO Flow
runUnlock size ref = do
    (ended, outcome) <- readIORef ref >>= run size
    -- Quit after a wrong entry is a refused start: status 1.
    case (outcome, flMisses ended) of
        (Quit, Misses n _) | n > 0 -> wipeFlow ended >> exitFailure
        _ -> pure ()
    flow <- finish ended outcome
    writeIORef ref flow
    pure flow

refuseUnlock :: IORef Flow -> IO ()
refuseUnlock ref = do
    now <- getMonotonicTime
    readIORef ref >>= wrongEntry now >>= writeIORef ref
