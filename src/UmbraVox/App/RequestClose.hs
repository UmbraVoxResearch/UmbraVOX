-- SPDX-License-Identifier: Apache-2.0
-- | Closing waiting contact requests.  Its own module so that the listener
-- can use it ('UmbraVox.App.Shutdown', which re-exports it, imports the
-- listener).
module UmbraVox.App.RequestClose
    ( closeRequestSession
    , closeRequestsWhere
    ) where

import Control.Concurrent (killThread)
import Control.Exception (SomeException, catch)
import Data.IORef (atomicModifyIORef')
import qualified Data.Map.Strict as Map

import UmbraVox.App.Config (AppConfig(..), PendingRequest(..))
import UmbraVox.App.Types (SessionInfo(..))
import UmbraVox.Network.TransportClass (anyClose)

-- | Close a request's session (its receive thread and transport).
closeRequestSession :: PendingRequest -> IO ()
closeRequestSession pr = do
    let si = prSession pr
    maybe (pure ()) killThread (siRecvTid si)
    maybe (pure ()) (\t -> anyClose t `catch` \(_ :: SomeException) -> pure ()) (siTransport si)

-- | Take the requests @pick@ selects out of the table and close them;
-- returns how many.
closeRequestsWhere :: AppConfig -> (PendingRequest -> Bool) -> IO Int
closeRequestsWhere cfg pick = do
    taken <- atomicModifyIORef' (cfgRequests cfg) (Map.partition (not . pick))
    mapM_ closeRequestSession (Map.elems taken)
    pure (Map.size taken)
