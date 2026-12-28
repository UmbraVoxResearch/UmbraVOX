-- SPDX-License-Identifier: Apache-2.0
-- | What "UmbraVox.App.KeepSession" does in the TUI: send a keepalive and
-- dial a contact again.
module UmbraVox.TUI.KeepChats
    ( startChatKeeping
    ) where

import Control.Concurrent (ThreadId)
import Control.Monad (forM_, void)
import Data.IORef (newIORef, readIORef)
import qualified Data.Map.Strict as Map

import UmbraVox.App.KeepSession (KeepActions(..), KeepTimes, startKeeper)
import UmbraVox.Protocol.ControlPayload (keepAlivePingPayload)
import UmbraVox.TUI.Actions.Session (localSenderId, sendToSession)
import UmbraVox.TUI.RuntimeNetwork (redialContactWaiting)
import UmbraVox.TUI.Types

startChatKeeping :: KeepTimes -> AppState -> IO ThreadId
startChatKeeping times st = do
    warned <- newIORef []
    startKeeper times (asConfig st) KeepActions
        { kaPing = ping
        , kaDial = redialContactWaiting warned st
        }
  where
    ping sid = do
        sessions <- readIORef (cfgSessions (asConfig st))
        forM_ (Map.lookup sid sessions) $ \si -> do
            sId <- localSenderId (asConfig st)
            void (sendToSession sId si keepAlivePingPayload)
