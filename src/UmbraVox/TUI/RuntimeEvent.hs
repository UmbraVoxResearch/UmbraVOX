-- SPDX-License-Identifier: Apache-2.0
module UmbraVox.TUI.RuntimeEvent
    ( RuntimeEvent(..)
    , applyRuntimeEvent
    , applyRuntimeEvents
    ) where

import Control.Monad (forM_, unless)
import Data.IORef (readIORef, writeIORef)
import UmbraVox.TUI.SecretEntry (wipeDialogSecrets)
import UmbraVox.TUI.Types

data RuntimeEvent
    = EventSetStatus String
    | EventSetDialog (Maybe DialogMode)
    | EventSetInput String
    | EventSetDialogTab Int
    deriving stock (Eq, Show)

applyRuntimeEvent :: AppState -> RuntimeEvent -> IO ()
applyRuntimeEvent st evt =
    case evt of
        EventSetStatus msg -> do
            -- A status from before the lock (a thread that ended late)
            -- never reaches the locked screen or the cover (WF-09).
            hidden <- behindCover st
            unless hidden (writeIORef (asStatusMsg st) msg)
        EventSetDialog mode -> do
            -- Nothing opens behind the cover; a passphrase field that is
            -- replaced keeps nothing.
            hidden <- behindCover st
            unless hidden $ do
                readIORef (asDialogMode st) >>= wipeDialogSecrets st
                writeIORef (asDialogMode st) mode
                writeIORef (asDialogScroll st) 0
        EventSetInput buf ->
            writeIORef (asInputBuf st) buf
            >> writeIORef (asInputCursor st) (length buf)
            >> writeIORef (asInputScroll st) 0
        EventSetDialogTab tabIx ->
            writeIORef (asDialogTab st) tabIx

applyRuntimeEvents :: AppState -> [RuntimeEvent] -> IO ()
applyRuntimeEvents st evts = forM_ evts (applyRuntimeEvent st)
