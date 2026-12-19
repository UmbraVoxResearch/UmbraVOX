-- SPDX-License-Identifier: Apache-2.0
module UmbraVox.TUI.RuntimeEvent
    ( RuntimeEvent(..)
    , applyRuntimeEvent
    , applyRuntimeEvents
    ) where

import Control.Monad (forM_, unless)
import Data.IORef (readIORef, writeIORef)
import UmbraVox.TUI.Types

data RuntimeEvent
    = EventSetStatus String
    | EventSetDialog (Maybe DialogMode)
    | EventSetInput String
    | EventSetDialogTab Int
    | EventResetBrowse
    deriving stock (Eq, Show)

applyRuntimeEvent :: AppState -> RuntimeEvent -> IO ()
applyRuntimeEvent st evt =
    case evt of
        EventSetStatus msg -> do
            -- A status from before the lock (a thread that ended late)
            -- never reaches the locked screen (WF-09).
            locked <- readIORef (cfgLocked (asConfig st))
            unless locked (writeIORef (asStatusMsg st) msg)
        EventSetDialog mode -> do
            writeIORef (asDialogMode st) mode
            writeIORef (asDialogScroll st) 0
        EventSetInput buf ->
            writeIORef (asInputBuf st) buf
            >> writeIORef (asInputCursor st) (length buf)
            >> writeIORef (asInputScroll st) 0
        EventSetDialogTab tabIx ->
            writeIORef (asDialogTab st) tabIx
        EventResetBrowse -> do
            writeIORef (asBrowsePage st) 0
            writeIORef (asBrowseFilter st) ""

applyRuntimeEvents :: AppState -> [RuntimeEvent] -> IO ()
applyRuntimeEvents st evts = forM_ evts (applyRuntimeEvent st)
