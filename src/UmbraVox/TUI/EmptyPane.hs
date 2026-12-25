-- SPDX-License-Identifier: Apache-2.0
-- | What the chat pane says while no chat is open (L22-24): how to go on,
-- that locking closed the chats, or that a contact could not be reached.
-- Memory only: nothing here is stored or sent.
module UmbraVox.TUI.EmptyPane
    ( emptyPaneLines
    , unreachableLines
    ) where

import Data.IORef (readIORef)
import Data.Maybe (fromMaybe, isJust)

import UmbraVox.App.Config (AppConfig(..))
import UmbraVox.Chat.Contacts (Contact(..), ContactList, contactListToList, lookupContact)
import UmbraVox.Identity.Pin (Fingerprint, shortFingerprint)

emptyPaneLines :: AppConfig -> IO [String]
emptyPaneLines cfg = do
    contacts <- readIORef (cfgContacts cfg)
    unreachable <- readIORef (cfgUnreachable cfg)
    closed <- readIORef (cfgLockClosed cfg)
    autoSave <- readIORef (cfgAutoSaveMessages cfg)
    saved <- (autoSave &&) . isJust <$> readIORef (cfgAnthonyDB cfg)
    pure (fromMaybe (openLines closed saved contacts) (unreachable >>= unreachableLines contacts))

openLines :: Bool -> Bool -> ContactList -> [String]
openLines closed saved contacts
    | closed = ["No open chats. Locking closed them."]
        ++ ["Messages were not saved." | not saved] ++ next
    | null (contactListToList contacts) = next
    | otherwise = "No open chats." : next
  where
    next
        | null (contactListToList contacts) = ["No contacts yet.", "Press F4 to add one."]
        | otherwise = ["Press Ctrl+N to open a chat with a contact."]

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
        in [ who ++ " cannot be reached. Their app may be closed or locked, or their address or identity changed."
           , "Try again later. A new card from the same identity offers \"Update addresses\". "
                ++ "If it does not, check with " ++ them ++ " by voice or in person." ]
