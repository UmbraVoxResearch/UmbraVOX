-- SPDX-License-Identifier: Apache-2.0
-- | A change of the bootstrap lists, typed nodes or ticks acts at once:
-- discovery is restarted, dropping its nodes and connections, and the relay
-- runtime plans its parking again.  Nothing is started that was not already on.
module UmbraVox.TUI.BootstrapApply
    ( applyBootstrapChange
    ) where

import Control.Monad (unless)
import Data.IORef (readIORef)

import UmbraVox.TUI.RuntimeEvent (RuntimeEvent(..), applyRuntimeEvents)
import UmbraVox.TUI.RuntimeNetwork (startDHTParticipation, stopDHTParticipation)
import UmbraVox.TUI.RuntimeRelay (ensureRelayRuntime, nudgeRelayRuntime)
import UmbraVox.TUI.Types

applyBootstrapChange :: AppState -> IO ()
applyBootstrapChange st = do
    let cfg = asConfig st
    locked <- readIORef (cfgLocked cfg)
    if locked then pure () else do
        dhtOn <- readIORef (cfgDHTEnabled cfg)
        if not dhtOn then pure () else do
            stopDHTParticipation st
            startDHTParticipation st >>= either
                (\e -> applyRuntimeEvents st [EventSetStatus ("DHT: " ++ e)]) pure
        -- The parking plan is made again (workers for a relay no longer in
        -- use end); a first relay starts the runtime, never while offline.
        nudgeRelayRuntime cfg
        offline <- readIORef (cfgOffline cfg)
        unless offline $ readIORef (cfgIdentity cfg) >>= mapM_ (ensureRelayRuntime st)
