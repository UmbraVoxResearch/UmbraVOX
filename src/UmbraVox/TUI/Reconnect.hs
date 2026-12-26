-- SPDX-License-Identifier: Apache-2.0
-- | Connect to contacts again, one or all, when the user says so: nothing
-- connects by itself.
module UmbraVox.TUI.Reconnect
    ( openReconnect, offerReconnect
    ) where

import Control.Monad (when)
import Data.IORef (readIORef)
import Data.Maybe (isJust)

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

-- | The accepted contacts with their state; a row connects to one.
openReconnect :: AppState -> IO ()
openReconnect st = do
    contacts <- filter ((== ContactAccepted) . contactState) . contactListToList
        <$> readIORef (cfgContacts (asConfig st))
    live <- mapM (fmap isJust . liveSession st . contactFingerprint) contacts
    let fingerprints = [ contactFingerprint c | (c, False) <- zip contacts live ]
        dial fp = leaveModal st >> connectToContact st fp
        line c on = claimedName 14 (contactDisplayName c) ++ " " ++ shortFingerprint (contactFingerprint c)
            ++ (if on then "  connected" else "  not connected - Reconnect")
        body
            | null contacts = [ "No contacts to connect to yet." ]
            | otherwise = "Choose a contact to reconnect:" : "" : zipWith line contacts live
        rows = [ (i, dial (contactFingerprint c)) | (i, c, False) <- zip3 [2 ..] contacts live ]
        actions = [ ("Reconnect all", leaveModal st >> mapM_ (connectToContact st) fingerprints)
                  | not (null fingerprints) ]
    showModal st (plainModal "reconnect" "Your Contacts" body actions) { mdRows = rows }
