-- SPDX-License-Identifier: Apache-2.0
-- | What "UmbraVox.App.InviteWait" does in the TUI: dial and say.
module UmbraVox.TUI.InviteWaiting
    ( startInviteWaiting
    ) where

import Control.Concurrent (ThreadId)
import Data.IORef (newIORef)

import UmbraVox.App.InviteWait (WaitActions(..), WaitTimes, startWaiter)
import UmbraVox.TUI.RuntimeEvent (RuntimeEvent(..), applyRuntimeEvents)
import UmbraVox.TUI.RuntimeNetwork (redialContactWaiting)
import UmbraVox.TUI.Types

startInviteWaiting :: WaitTimes -> AppState -> IO ThreadId
startInviteWaiting times st = do
    warned <- newIORef []
    startWaiter times (asConfig st) WaitActions
        { waDial = redialContactWaiting warned st
        , waSay = \m -> applyRuntimeEvents st [EventSetStatus m]
        }
