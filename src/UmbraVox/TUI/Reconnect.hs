-- SPDX-License-Identifier: Apache-2.0
-- | Connect to contacts again, one or all, when the user says so: nothing
-- connects by itself.
module UmbraVox.TUI.Reconnect
    ( openReconnect, offerReconnect, refreshReconnect, reconnectAll
    ) where

import Control.Monad (filterM, when)
import Data.IORef (readIORef, writeIORef)
import Data.Maybe (isJust, isNothing)

import UmbraVox.Chat.Contacts (Contact(..), contactListToList)
import UmbraVox.Identity.Pin (shortFingerprint)
import UmbraVox.Identity.Store (ContactState(..))
import UmbraVox.TUI.Contacts.NewConversation (liveSession)
import UmbraVox.TUI.Contacts.View
import UmbraVox.TUI.RuntimeNetwork (connectToContact)
import UmbraVox.TUI.Types

-- | 'openReconnect', if there is anybody to reconnect and nothing else is
-- waiting: an identity warning or an open dialog is never covered.  (The
-- unlock runs from the passphrase dialog, which is finished then.)
offerReconnect :: AppState -> IO ()
offerReconnect st = do
    contacts <- contactListToList <$> readIORef (cfgContacts (asConfig st))
    warnings <- readIORef (cfgIdentityWarnings (asConfig st))
    mode <- readIORef (asDialogMode st)
    let free = case mode of
            Nothing -> True
            Just (DlgPassphrase _ _) -> True
            _ -> False
    when (free && null warnings && any ((== ContactAccepted) . contactState) contacts) $ openReconnect st

-- | Connect to every accepted contact that has no open chat.
reconnectAll :: AppState -> IO ()
reconnectAll st = do
    waiting <- notConnected st
    if null waiting
        then setStatus st "No contact to reconnect"
        else mapM_ (connectToContact st . contactFingerprint) waiting

accepted :: AppState -> IO [Contact]
accepted st = filter ((== ContactAccepted) . contactState) . contactListToList
    <$> readIORef (cfgContacts (asConfig st))

notConnected :: AppState -> IO [Contact]
notConnected st = accepted st >>= filterM (\c -> isNothing <$> liveSession st (contactFingerprint c))

-- | The accepted contacts with their state; a row connects to one.
openReconnect :: AppState -> IO ()
openReconnect st = reconnectList st >>= showModal st

-- | Keep the open list true while contacts come and go: it closes when the
-- last one missing is connected, since a chat may be waiting behind it.
refreshReconnect :: AppState -> IO ()
refreshReconnect st = readIORef (asDialogMode st) >>= \mode -> case mode of
    Just (DlgModal m) | mdId m == reconnectView -> do
        now <- reconnectList st
        when (mdBody now /= mdBody m) $
            if null (mdRows now) then leaveModal st
                else writeIORef (asDialogMode st) (Just (DlgModal now))
    _ -> pure ()

reconnectView :: String
reconnectView = "reconnect"

reconnectList :: AppState -> IO Modal
reconnectList st = do
    contacts <- accepted st
    live <- mapM (fmap isJust . liveSession st . contactFingerprint) contacts
    let dial fp = leaveModal st >> connectToContact st fp
        line c on = claimedName 14 (contactDisplayName c) ++ " " ++ shortFingerprint (contactFingerprint c)
            ++ (if on then "  connected" else "  not connected - Reconnect")
        body
            | null contacts = [ "No contacts to connect to yet." ]
            | otherwise = "Choose a contact to reconnect:" : "" : zipWith line contacts live
        rows = [ (i, dial (contactFingerprint c)) | (i, c, False) <- zip3 [2 ..] contacts live ]
        actions = [ ("Reconnect all", leaveModal st >> reconnectAll st) | not (and live) ]
    pure (plainModal reconnectView "Your Contacts" body actions) { mdRows = rows }
