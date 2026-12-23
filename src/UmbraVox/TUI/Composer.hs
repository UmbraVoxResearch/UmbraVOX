-- SPDX-License-Identifier: Apache-2.0
-- | Whether the composer can take text now (review R21): only for a live
-- session or the local notes.  Otherwise it takes and sends nothing, keeps
-- the typed draft and says why.
module UmbraVox.TUI.Composer
    ( composerBlock, rowBlock, whenComposer
    ) where

import Data.IORef (readIORef, writeIORef)
import qualified Data.Map.Strict as Map

import UmbraVox.Identity.Pin (Fingerprint(..))
import UmbraVox.Identity.Store
    ( ContactState(..), StoredContact(..), identityStoreContacts, lookupContact )
import UmbraVox.TUI.Draft (syncComposer)
import UmbraVox.TUI.Types

-- | Run an edit of the composer only when it takes text; else say why.
whenComposer :: AppState -> IO () -> IO ()
whenComposer st act = composerBlock st >>= maybe act (writeIORef (asStatusMsg st))

-- | Why the composer is disabled for the selected row; 'Nothing' when it
-- takes text.
composerBlock :: AppState -> IO (Maybe String)
composerBlock st = syncComposer st >>= rowBlock st

-- | The same for the row the caller already resolved.
rowBlock :: AppState -> Maybe (SessionId, SessionInfo) -> IO (Maybe String)
rowBlock st row = do
    let cfg = asConfig st
    locked <- readIORef (cfgLocked cfg)
    gone <- coGone <$> readIORef (asComposer st)
    none <- Map.null <$> readIORef (cfgSessions cfg)
    case row of
        _ | locked -> pure (Just "Locked")
        Nothing
            | gone && not none -> pure (Just "That conversation is gone: choose one")
            | otherwise -> pure (Just "No conversation: press Ctrl+N")
        Just (sid, si) -> sessionBlock cfg sid si

sessionBlock :: AppConfig -> SessionId -> SessionInfo -> IO (Maybe String)
sessionBlock cfg sid si = do
    status <- readIORef (siStatus si)
    offline <- readIORef (cfgOffline cfg)
    pending <- peerPending cfg sid
    pure (statusBlock status offline pending)

-- | The notes are local, so they take text in every state but locked.
statusBlock :: ContactStatus -> Bool -> Bool -> Maybe String
statusBlock status offline pending
    | status == Local = Nothing
    | offline = Just "You are offline"
    | pending = Just "Request pending: not accepted yet"
    | status == Offline = Just "Session offline: reconnect first"
    | otherwise = Nothing

-- | The session's contact has not accepted us yet.
peerPending :: AppConfig -> SessionId -> IO Bool
peerPending cfg sid = do
    peer <- Map.lookup sid <$> readIORef (cfgSessionPeers cfg)
    mStore <- readIORef (cfgIdentityStore cfg)
    case (peer, mStore) of
        (Just fpb, Just store) -> do
            found <- lookupContact (Fingerprint fpb) <$> identityStoreContacts store
            pure (fmap scState found == Just ContactPending)
        _ -> pure False
