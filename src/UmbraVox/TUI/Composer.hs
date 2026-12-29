-- SPDX-License-Identifier: Apache-2.0
-- | Whether the composer can take text now (review R21): only for a live
-- session or the local notes.  Otherwise it takes and sends nothing, keeps
-- the typed draft and says why.
module UmbraVox.TUI.Composer
    ( waitingForApp, waitingFor, waitingForWhom, unconfirmedContacts, rowWaits
    , composerBlock, rowBlock, whenComposer
    , notConfirmed, notConfirmedNotice
    ) where

import Control.Applicative ((<|>))
import qualified Data.ByteString as BS
import Data.IORef (readIORef, writeIORef)
import Data.List (stripPrefix)
import qualified Data.Map.Strict as Map
import Data.Maybe (isNothing)
import Data.Word (Word64)

import UmbraVox.App.Delivery (unheard)
import UmbraVox.App.KeepSession (redialling)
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
    waiting <- rowWaits cfg (sid, si)
    redial <- redialling cfg sid
    let waits = if waiting then Just waitingForApp else Nothing
    pure (statusBlock status offline pending redial <|> waits)

-- | Whether the row's chat has a text without a confirmation for 30 seconds
-- at @now@ (L22-23): only a live chat that takes text, so never before
-- acceptance.  It is shown, and blocks nothing.
notConfirmed :: AppConfig -> Word64 -> (SessionId, SessionInfo) -> IO Bool
notConfirmed cfg now (sid, si) = do
    status <- readIORef (siStatus si)
    blocked <- sessionBlock cfg sid si
    late <- unheard (siDelivery si) now
    pure (status == Online && isNothing blocked && late)

notConfirmedNotice :: String
notConfirmedNotice = "Not confirmed yet by their app. They may be offline."

-- | Whether the row's chat waits for their app to confirm.
rowWaits :: AppConfig -> (SessionId, SessionInfo) -> IO Bool
rowWaits cfg (sid, si) = do
    status <- readIORef (siStatus si)
    unconfirmed' <- peerUnconfirmed cfg sid
    pure (status /= Local && unconfirmed')

-- | The notes are local, so they take text in every state but locked.
statusBlock :: ContactStatus -> Bool -> Bool -> Bool -> Maybe String
statusBlock status offline pending redial
    | status == Local = Nothing
    | offline = Just "You are offline"
    | pending = Just "Request pending: not accepted yet"
    | status == Offline && redial = Just "Reconnecting: you can send once it is back"
    | status == Offline = Just "Not connected: F4, Reconnect Contacts"
    | otherwise = Nothing

-- | Acceptance is two-sided (L22-21): what is said until their notice came.
waitingForApp :: String
waitingForApp = "Waiting for their app to confirm"

-- | The status after Accept, naming the contact by its short fingerprint
-- (the chat it is about may not be the selected one).  Whole at 80 columns
-- beside the privacy tag.
waitingFor :: String -> String
waitingFor short = "Waiting for " ++ short ++ " to confirm"

-- | The short fingerprint a 'waitingFor' status names.
waitingForWhom :: String -> Maybe String
waitingForWhom status = do
    rest <- stripPrefix "Waiting for " status
    let short = takeWhile (/= ' ') rest
    if status == waitingFor short then Just short else Nothing

-- | The contacts we accepted whose own acceptance notice has not arrived
-- (no capability of theirs yet).  A session or a delivery ACK is not one.
unconfirmedContacts :: AppConfig -> IO [Fingerprint]
unconfirmedContacts cfg = readIORef (cfgIdentityStore cfg) >>= maybe (pure []) (\store ->
    map scFingerprint . filter waits <$> identityStoreContacts store)
  where
    waits c = scState c == ContactAccepted && BS.null (scCapability c)

peerUnconfirmed :: AppConfig -> SessionId -> IO Bool
peerUnconfirmed cfg sid = do
    peer <- Map.lookup sid <$> readIORef (cfgSessionPeers cfg)
    waiting <- unconfirmedContacts cfg
    pure (maybe False ((`elem` waiting) . Fingerprint) peer)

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
