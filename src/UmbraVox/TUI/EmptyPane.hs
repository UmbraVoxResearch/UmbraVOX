-- SPDX-License-Identifier: Apache-2.0
-- | What the chat pane says while no chat is open (L22-24): how to go on,
-- that locking closed the chats, or that a contact could not be reached.
-- Memory only: nothing here is stored or sent.
module UmbraVox.TUI.EmptyPane
    ( emptyPaneLines
    , unreachableLines
    ) where

import Data.IORef (readIORef)
import Data.List (intercalate)
import Data.Maybe (fromMaybe, isJust)

import UmbraVox.App.Config (AppConfig(..))
import UmbraVox.App.InviteWait (pendingWaits, waitLine)
import UmbraVox.Identity.Store (StoredContact(..))
import UmbraVox.App.SessionTrust (contactShownName)
import UmbraVox.Chat.Contacts (Contact(..), ContactList, contactListToList, lookupContact)
import UmbraVox.Identity.Pin (Fingerprint, shortFingerprint)

emptyPaneLines :: AppConfig -> IO [String]
emptyPaneLines cfg = do
    contacts <- readIORef (cfgContacts cfg)
    unreachable <- readIORef (cfgUnreachable cfg)
    closed <- readIORef (cfgLockClosed cfg)
    autoSave <- readIORef (cfgAutoSaveMessages cfg)
    saved <- (autoSave &&) . isJust <$> readIORef (cfgAnthonyDB cfg)
    waits <- pendingWaits cfg
    let waiting = [ waitLine (contactShownName contacts (scFingerprint c)) False | (c, _) <- waits ]
    pure (waiting ++ fromMaybe (openLines closed saved contacts) (unreachable >>= unreachableLines contacts))

openLines :: Bool -> Bool -> ContactList -> [String]
openLines closed saved contacts
    | closed = ["No open chats. Locking closed them.", "F4, Reconnect Contacts opens them again."]
        ++ ["Messages were not saved." | not saved] ++ next ++ keptLines contacts
    | null (contactListToList contacts) = next
    | otherwise = "No open chats." : next ++ keptLines contacts
  where
    next
        | null (contactListToList contacts) = ["No contacts yet.", "Press F4 to add one."]
        | otherwise = ["Press Ctrl+N to open a chat with a contact."]

-- | That the contacts are still there: at most five names, then a count.
keptLines :: ContactList -> [String]
keptLines contacts
    | null names = []
    | otherwise = ["Your contacts are kept: " ++ intercalate ", " (take shownNames names) ++ more]
  where
    names = [ contactShownName contacts (contactFingerprint c) | c <- contactListToList contacts ]
    shownNames = 5
    more
        | length names > shownNames = " and " ++ show (length names - shownNames) ++ " more"
        | otherwise = ""

-- | 'Nothing' when @fp@ is no longer a contact.  Only for a contact that
-- could not be reached: another identity, a block and relay-only have
-- their own texts.
unreachableLines :: ContactList -> Fingerprint -> Maybe [String]
unreachableLines contacts fp = describe <$> lookupContact fp contacts
  where
    describe c =
        let short = shortFingerprint fp
            name = fromMaybe "" (contactDisplayName c)
            who = if null name then short else name ++ " (" ++ short ++ ")"
            them = if null name then short else name
        in [ "Try again when they are online."
           , who ++ " cannot be reached. Their app may be closed or locked, or their address or identity changed."
           , "\"Update addresses\" is offered for a new card from the same identity. "
                ++ "If that does not help, check with " ++ them ++ " by voice or in person." ]
