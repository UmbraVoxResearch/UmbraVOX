-- SPDX-License-Identifier: Apache-2.0
-- | Expiry of bootstrap lists during a run.  A DHT start takes the nodes of
-- the lists in date; a watcher looks again every maintenance period and
-- restarts discovery when the listed nodes are no longer those.
module UmbraVox.TUI.RuntimeBootstrap
    ( watchBootstrap
    , bootstrapStep
    , listedPeersNow
    , expiryNotice
    , startupNotice
    , expiredStatus
    , noticeExpiry
    ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Monad (void, when)
import Data.IORef (atomicModifyIORef', readIORef)
import Data.Time.Clock.POSIX (getPOSIXTime)
import qualified Data.Set as Set
import Data.Word (Word64)

import UmbraVox.App.Config (BootstrapRun(..))
import UmbraVox.App.Shutdown (dhtGeneration)
import UmbraVox.Identity.Bootstrap (Entry)
import UmbraVox.Identity.BootstrapStore (BootstrapState(..), StoredList(..), droppedNotice, tickedEntries)
import UmbraVox.Identity.BootstrapTrust (ListStatus(..), listStatus)
import UmbraVox.Identity.Store (identityStoreBootstrap)
import UmbraVox.TUI.RuntimeEvent (RuntimeEvent(..), applyRuntimeEvents)
import UmbraVox.TUI.Types

-- | The maintenance period of the DHT service, in seconds.
stepSeconds :: Int
stepSeconds = 60

-- | The listed peers a start at @now@ would use.
listedPeersNow :: AppConfig -> Word64 -> IO [Entry]
listedPeersNow cfg now = do
    mStore <- readIORef (cfgIdentityStore cfg)
    case mStore of
        Nothing -> pure []
        Just store -> fst . tickedEntries now <$> identityStoreBootstrap store

expiredStatus :: String
expiredStatus = "A bootstrap list expired: its nodes are no longer used (F2 > Bootstrap Peers and Relays)"

-- | One look: 'False' when the watcher of generation @g@ is done, because a
-- stop or newer start happened, discovery may not run, or the listed peers
-- changed and @restart@ ran.  @restart@ checks again under the DHT lock.
bootstrapStep :: AppState -> Int -> [Entry] -> Word64 -> IO () -> IO Bool
bootstrapStep st g used now restart = do
    let cfg = asConfig st
    current <- dhtGeneration cfg
    running <- readIORef (cfgDHTEnabled cfg)
    offline <- readIORef (cfgOffline cfg)
    locked <- readIORef (cfgLocked cfg)
    mode <- currentReachMode cfg
    if current /= g || not running || offline || locked || mode == Penumbra then pure False else do
        noticeExpiry cfg now >>= mapM_ (\m -> applyRuntimeEvents st [EventSetStatus m])
        listed <- listedPeersNow cfg now
        if listed == used then pure True else do
            restart
            pure False

-- | The expiry status, when a list expired or expires soon and that was not
-- said for it in this run.
noticeExpiry :: AppConfig -> Word64 -> IO (Maybe String)
noticeExpiry cfg now = do
    mStore <- readIORef (cfgIdentityStore cfg)
    case mStore of
        Nothing -> pure Nothing
        Just store -> do
            state <- identityStoreBootstrap store
            let due = [ ((slBytes l, status == ListExpired), l) | l <- bsLists state
                      , let status = listStatus now (slManifest l), status /= ListValid ]
            new <- atomicModifyIORef' (cfgBootstrapRun cfg) $ \r ->
                ( r { brNoticed = foldr (Set.insert . fst) (brNoticed r) due }
                , [ l | (k, l) <- due, not (Set.member k (brNoticed r)) ])
            pure (expiryNotice now state { bsLists = new })

watchBootstrap :: AppState -> Int -> [Entry] -> IO () -> IO ()
watchBootstrap st g used restart = void (forkIO loop)
  where
    loop = do
        threadDelay (stepSeconds * 1000000)
        now <- floor <$> getPOSIXTime
        more <- bootstrapStep st g used now restart
        when more loop

-- | The status line for lists that expired or expire within 14 days.
expiryNotice :: Word64 -> BootstrapState -> Maybe String
expiryNotice now state
    | ListExpired `elem` statuses = Just expiredStatus
    | ListExpiresSoon `elem` statuses = Just
        "A bootstrap list expires within 14 days: import a newer one, or add a node (F2)"
    | otherwise = Nothing
  where
    statuses = map (listStatus now . slManifest) (bsLists state)

-- | What the start says about saved lists: one dropped, else one expiring.
startupNotice :: AppConfig -> BootstrapState -> IO (Maybe String)
startupNotice cfg state = do
    now <- floor <$> getPOSIXTime
    due <- noticeExpiry cfg now
    pure (maybe due Just (droppedNotice state))
