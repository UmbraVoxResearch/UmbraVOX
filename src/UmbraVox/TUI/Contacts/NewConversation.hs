-- SPDX-License-Identifier: Apache-2.0
-- | New Conversation (UX contract, review of v0.7.0 section 3; A7 part 2):
-- an accepted contact or Add Contact.  Availability is shown apart from
-- verification.  A development build keeps the older choices (typed
-- address, listen, group) behind "Other...".
module UmbraVox.TUI.Contacts.NewConversation
    ( openNewConversation
    , openChat
    , liveSession
    ) where

import Data.Maybe (listToMaybe)
import Data.IORef (readIORef, writeIORef)
import qualified Data.Map.Strict as Map

import UmbraVox.TUI.Composer (unconfirmedContacts, waitingForApp)
import UmbraVox.BuildProfile (mvpStrictProfile)
import UmbraVox.Chat.Contacts (Contact(..), contactListToList, lookupContact)
import UmbraVox.Identity.Pin (Fingerprint(..), shortFingerprint)
import UmbraVox.Identity.Store (ContactState(..))
import UmbraVox.TUI.Actions.Session (addSecureNotes)
import UmbraVox.TUI.Contacts.View
import UmbraVox.TUI.RuntimeEvent (RuntimeEvent(..), applyRuntimeEvents)
import UmbraVox.TUI.RuntimeNetwork (connectToContact)
import UmbraVox.TUI.Types
import UmbraVox.TUI.Draft (selectSession)

pageSize :: Int
pageSize = 6

-- | @addContact@ opens Add Contact.
openNewConversation :: AppState -> IO () -> IO ()
openNewConversation st addContact = listView st addContact 0

listView :: AppState -> IO () -> Int -> IO ()
listView st addContact page = do
    contacts <- filter ((== ContactAccepted) . contactState) . contactListToList
        <$> readIORef (cfgContacts (asConfig st))
    let (page', shown) = paged pageSize page contacts
    waiting <- unconfirmedContacts (asConfig st)
    rows <- mapM (contactLine st waiting) shown
    let body
            | null contacts = [ "No accepted contacts yet.", ""
                              , "Add Contact, then send a request." ]
            | otherwise = "Your accepted contacts:" : "" : rows
        actions =
            [ ("Chat " ++ show n, openChat st (contactFingerprint c)) | (n, c) <- shown ]
            ++ pageButtons pageSize page' (length contacts) (listView st addContact)
            ++ [ ("Add Contact", addContact)
               , ("Private Notes", leaveModal st >> addSecureNotes st) ]
            ++ [ ("Other...", writeIORef (asDialogMode st) (Just DlgNewConn)) | not mvpStrictProfile ]
    showModal st (plainModal ("conversation-" ++ show page') "New Conversation" body actions)

contactLine :: AppState -> [Fingerprint] -> (Int, Contact) -> IO String
contactLine st waiting (n, c) = do
    live <- liveSession st (contactFingerprint c)
    let state
            | contactFingerprint c `elem` waiting = " " ++ waitingForApp
            | otherwise = (if contactVerified c then " verified" else " unverified")
                ++ maybe "" (const ", connected") live
    pure (show n ++ ". " ++ claimedName 14 (contactDisplayName c) ++ " "
        ++ shortFingerprint (contactFingerprint c) ++ state)

-- | A connected session with @fp@.
liveSession :: AppState -> Fingerprint -> IO (Maybe SessionId)
liveSession st (Fingerprint fp) = do
    peers <- readIORef (cfgSessionPeers (asConfig st))
    sessions <- Map.toList <$> readIORef (cfgSessions (asConfig st))
    states <- mapM (readIORef . siStatus . snd) sessions
    pure (listToMaybe [ sid | ((sid, _), Online) <- zip sessions states, Map.lookup sid peers == Just fp ])

-- | Open the chat with @fp@, if it is still an accepted contact.
openChat :: AppState -> Fingerprint -> IO ()
openChat st fp = do
    leaveModal st
    found <- lookupContact fp <$> readIORef (cfgContacts (asConfig st))
    case found of
        Just c | contactState c == ContactAccepted -> do
            live <- liveSession st fp
            case live of
                Just sid -> do
                    selectSession st sid
                    writeIORef (asFocus st) ChatPane
                Nothing -> connectToContact st fp
        _ -> applyRuntimeEvents st
            [EventSetStatus "Not an accepted contact any more: nothing was opened"]
