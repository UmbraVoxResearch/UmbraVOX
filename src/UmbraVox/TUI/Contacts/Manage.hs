-- SPDX-License-Identifier: Apache-2.0
-- | Manage Contacts (UX contract, review of v0.7.0 section 3; A7 part 3):
-- accepted and pending contacts, and for each one Open Chat, Rename, Verify,
-- Remove and Block.  Every screen and action holds the full fingerprint,
-- never a list position, and reads the contact again when it runs.
-- Verification is only ever set by Mark Verified, from the pinned keys:
-- never from a claimed name or a stored address.
module UmbraVox.TUI.Contacts.Manage
    ( openManageContacts
    , openRemoveContact
    , renameFromChat
    ) where

import Control.Monad (forM_, unless, void)
import Data.IORef (readIORef, writeIORef)
import Data.Maybe (isJust, isNothing)
import qualified Data.Map.Strict as Map

import UmbraVox.App.ContactMatch
import UmbraVox.TUI.Composer (unconfirmedContacts, waitingForApp)
import UmbraVox.Network.LookupCache (forgetOwner)
import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.App.Startup
    (markPersistentContactVerified, removePersistentContact, syncContactsFromStore)
import UmbraVox.Chat.Contacts (Contact(..), contactListToList, lookupContact)
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Identity.Pin
    (Fingerprint(..), identityFingerprint, sanitizeDisplayName, shortFingerprint)
import UmbraVox.Identity.Store
    ( BlockedKey(..), ContactState(..), IdentityStore, identityStoreBlock
    , identityStoreSetContactName )
import UmbraVox.Protocol.QRCode (generateSafetyNumber, renderSafetyNumber)
import UmbraVox.TUI.Contacts.NewConversation (liveSession, openChat)
import UmbraVox.TUI.Contacts.View
import UmbraVox.TUI.IdentityWarning (fingerprintRows)
import UmbraVox.TUI.Requests (ignoreRequest)
import UmbraVox.TUI.RuntimeNetwork (connectToContact)
import UmbraVox.TUI.RuntimeRelay (nudgeRelayRuntime)
import UmbraVox.TUI.Types

pageSize :: Int
pageSize = 6

openManageContacts :: AppState -> IO ()
openManageContacts st = listView st 0

listView :: AppState -> Int -> IO ()
listView st page = do
    contacts <- contactListToList <$> readIORef (cfgContacts (asConfig st))
    waiting <- unconfirmedContacts (asConfig st)
    let (page', shown) = paged pageSize page contacts
        body
            | null contacts = [ "No contacts yet.", "", "Add one with Add Contact (F4)." ]
            | otherwise = "Your contacts:" : "" : map (contactLine waiting) shown
        actions =
            [ ("View " ++ show n, detailView st (contactFingerprint c)) | (n, c) <- shown ]
            ++ pageButtons pageSize page' (length contacts) (listView st)
    showModal st (plainModal ("manage-" ++ show page') "Manage Contacts" body actions)
        { mdRows = [ (i, detailView st (contactFingerprint c)) | (i, (_, c)) <- zip [2 ..] shown ] }

openRemoveContact :: AppState -> IO ()
openRemoveContact st = do
    contacts <- contactListToList <$> readIORef (cfgContacts (asConfig st))
    removeList st "Your contacts:" contacts 0

-- | Choose whom to remove, from @contacts@.
removeList :: AppState -> String -> [Contact] -> Int -> IO ()
removeList st heading contacts page = do
    let again = removeList st heading contacts page
    waiting <- unconfirmedContacts (asConfig st)
    let (page', shown) = paged pageSize page contacts
        body
            | null contacts = [ "No contacts yet." ]
            | otherwise = heading : "" : map (contactLine waiting) shown
        actions = [ ("By fingerprint", askFingerprint st again) | not (null contacts) ]
            ++ pageButtons pageSize page' (length contacts) (removeList st heading contacts)
    showModal st (plainModal ("remove-list-" ++ show page') "Remove Contact" body actions)
        { mdRows = [ (i, confirmRemoveFrom st again (contactFingerprint c)) | (i, (_, c)) <- zip [2 ..] shown ] }

askFingerprint :: AppState -> IO () -> IO ()
askFingerprint st back = do
    writeIORef (asDialogBuf st) ""
    writeIORef (asDialogScroll st) 0
    writeIORef (asDialogMode st) . Just $ DlgPrompt "Remove by fingerprint" $ \typed -> do
        contacts <- contactListToList <$> readIORef (cfgContacts (asConfig st))
        case matchFingerprint typed (map contactFingerprint contacts) of
            Left why -> showModal st (plainModal "remove-refused" "Remove Contact"
                (matchRefusalText why) [ ("Back", openRemoveContact st) ])
            Right [fp] -> confirmRemoveFrom st back fp
            Right several -> removeList st "Several match. Choose one:"
                [ c | c <- contacts, contactFingerprint c `elem` several ] 0

contactLine :: [Fingerprint] -> (Int, Contact) -> String
contactLine waiting (n, c) = show n ++ ". " ++ claimedName 14 (contactDisplayName c) ++ " "
    ++ shortFingerprint (contactFingerprint c) ++ " "
    ++ (if contactFingerprint c `elem` waiting then waitingForApp else stateWord c)

stateWord :: Contact -> String
stateWord c
    | contactState c /= ContactAccepted = "pending"
    | contactVerified c = "verified"
    | otherwise = "unverified"

-- | Run @act@ on the contact @fp@ as it is now, if it still is one.
withContact :: AppState -> Fingerprint -> (Contact -> IO ()) -> IO ()
withContact st fp act = do
    found <- lookupContact fp <$> readIORef (cfgContacts (asConfig st))
    case found of
        Just c -> act c
        Nothing -> do
            listView st 0
            setStatus st "That contact is gone: nothing was done"

-- | 'withContact' for what only an accepted contact has.
withAccepted :: AppState -> Fingerprint -> (Contact -> IO ()) -> IO ()
withAccepted st fp act = withContact st fp $ \c ->
    if contactState c == ContactAccepted then act c
    else do
        detailView st fp
        setStatus st "Not accepted yet: nothing was done"

detailView :: AppState -> Fingerprint -> IO ()
detailView st fp = withContact st fp $ \c -> do
    live <- liveSession st fp
    waiting <- unconfirmedContacts (asConfig st)
    let accepted = contactState c == ContactAccepted
        body =
            [ "Name (yours, or claimed by them; no proof):"
            , "  " ++ claimedName 32 (contactDisplayName c)
            , "Fingerprint:" ] ++ map ("  " ++) (fingerprintRows fp) ++
            [ if accepted then "Accepted contact." else "Pending: they have not accepted you yet."
            , if contactVerified c then "Verified." else "Not verified."
            , if isJust live then "Connected now." else "Not connected." ]
            ++ concat [ [ waitingForApp, "If this stays, ask them to choose Send again", "while you are online." ]
                      | fp `elem` waiting ]
        actions =
            [ ("Open Chat", openChat st fp) | accepted ]
            ++ [ ("Reconnect", leaveModal st >> connectToContact st fp) | accepted, isNothing live ]
            ++ [ ("Rename", askName st fp) ]
            ++ [ ("Verify", verifyView st fp) | accepted ]
            ++ [ ("Remove", confirmRemove st fp), ("Block", confirmBlock st fp)
               , ("Back", listView st 0) ]
    showModal st (joinValue " " (fingerprintRows fp)
        $ plainModal ("contact-" ++ shortFingerprint fp) "Manage Contact" body actions)

-- Rename --------------------------------------------------------------------

askName :: AppState -> Fingerprint -> IO ()
askName st fp = askNameThen st fp (rename st fp)

-- | The side panel's Rename: the same prompt, checks and store change; the
-- result is said on the status line.
renameFromChat :: AppState -> Fingerprint -> IO ()
renameFromChat st fp = askNameThen st fp $ \raw ->
    withContact st fp $ \_ -> renameStored st fp raw (setStatus st)

askNameThen :: AppState -> Fingerprint -> (String -> IO ()) -> IO ()
askNameThen st fp act = withContact st fp $ \_ -> do
    writeIORef (asDialogBuf st) ""
    writeIORef (asDialogScroll st) 0
    writeIORef (asDialogMode st) . Just $
        DlgPrompt "Rename contact" act

rename :: AppState -> Fingerprint -> String -> IO ()
rename st fp raw = withContact st fp $ \_ ->
    renameStored st fp raw (\msg -> detailView st fp >> setStatus st msg)

renameStored :: AppState -> Fingerprint -> String -> (String -> IO ()) -> IO ()
renameStored st fp raw done = case sanitizeDisplayName raw of
    Nothing -> done "No name typed: nothing changed"
    Just name -> withStore st "Renaming" $ \store -> do
        r <- identityStoreSetContactName store fp name
        syncContactsFromStore (asConfig st) store
        done (either (\e -> "Rename failed: " ++ show e) (const "Renamed (only you see this name)") r)

withStore :: AppState -> String -> (IdentityStore -> IO ()) -> IO ()
withStore st what act =
    readIORef (cfgIdentityStore (asConfig st))
        >>= maybe (setStatus st (what ++ " needs the identity store (start without --ephemeral)")) act

-- Verify --------------------------------------------------------------------

-- | The number both sides see, from the two long-term identities.
safetyNumberFor :: AppState -> Fingerprint -> IO (Maybe String)
safetyNumberFor st (Fingerprint theirs) = do
    mIk <- readIORef (cfgIdentity (asConfig st))
    ours <- maybe (pure Nothing)
        (\ik -> identityFingerprint (ikEd25519Public ik) (ikX25519Public ik)) mIk
    pure (fmap (\(Fingerprint a) -> generateSafetyNumber a theirs) ours)

verifyView :: AppState -> Fingerprint -> IO ()
verifyView st fp = withAccepted st fp $ \c -> do
    mNumber <- safetyNumberFor st fp
    case mNumber of
        Nothing -> setStatus st "No identity of your own to compare with"
        Just number -> do
            let body =
                    [ "Compare over another channel you trust"
                    , "(in person, or a call where you know them)."
                    , "Their fingerprint:" ] ++ map ("  " ++) (fingerprintRows fp) ++
                    [ "Safety number (you both see the same):" ] ++ renderSafetyNumber number ++
                    [ if contactVerified c then "Marked verified." else "Not verified." ]
            showModal st (joinValue " " (fingerprintRows fp)
                $ joinValue " " (renderSafetyNumber number)
                $ plainModal ("verify-" ++ shortFingerprint fp) "Verify Contact" body
                [ ("Mark Verified", markVerified st fp number), ("They differ", mismatch st fp)
                , ("Back", detailView st fp) ])

-- | Mark the contact verified, if the number that was compared still holds.
markVerified :: AppState -> Fingerprint -> String -> IO ()
markVerified st fp shown = withAccepted st fp $ \_ -> do
    now <- safetyNumberFor st fp
    msg <- if now /= Just shown then pure "Your identity changed: not marked, compare again"
        else do
            r <- markPersistentContactVerified (asConfig st) fp True
            pure (either (\e -> "Verify failed: " ++ show e)
                         (const ("Contact verified: " ++ shortFingerprint fp)) r)
    detailView st fp
    setStatus st msg

-- | The comparison failed: any verified mark goes.
mismatch :: AppState -> Fingerprint -> IO ()
mismatch st fp = withAccepted st fp $ \_ -> do
    r <- markPersistentContactVerified (asConfig st) fp False
    showModal st (plainModal ("differ-" ++ shortFingerprint fp) "Not Verified"
        [ "What you compared does not match."
        , either (const "The old verified mark could NOT be removed.")
                 (const "This contact is not marked verified.") r
        , "Do not send anything private until you know"
        , "why. Remove or Block are on the contact."
        , "Ask them again over another channel and compare"
        , "once more; if it still differs, someone may be"
        , "in between." ]
        [ ("Back", detailView st fp) ])

-- Remove and Block ------------------------------------------------------------

confirmRemove :: AppState -> Fingerprint -> IO ()
confirmRemove st fp = confirmRemoveFrom st (detailView st fp) fp

-- | The question; @back@ returns to where it was asked from.
confirmRemoveFrom :: AppState -> IO () -> Fingerprint -> IO ()
confirmRemoveFrom st back fp = withContact st fp $ \c ->
    showModal st (joinValue " " (fingerprintRows fp) $ plainModal ("remove-" ++ shortFingerprint fp) "Remove Contact"
        ([ "Remove this contact?", "  " ++ claimedName 32 (contactDisplayName c), "Fingerprint:" ]
            ++ map ("  " ++) (fingerprintRows fp) ++
        [ "Your saved keys, name and verified mark for"
        , "them are deleted and the chat is closed."
        , "Nothing is deleted on their side." ])
        [ ("Remove now", remove st fp), ("Back", back) ])

remove :: AppState -> Fingerprint -> IO ()
remove st fp = withContact st fp $ \_ -> do
    leaveModal st
    removed <- removePersistentContact (asConfig st) fp
    case removed of
        Left e -> setStatus st ("Remove failed: " ++ show e)
        Right () -> do
            closeSessionsOf st fp
            setStatus st ("Contact removed: " ++ shortFingerprint fp)

confirmBlock :: AppState -> Fingerprint -> IO ()
confirmBlock st fp = withContact st fp $ \_ ->
    showModal st (plainModal ("block-" ++ shortFingerprint fp) "Block Contact"
        [ "Block " ++ shortFingerprint fp ++ "?"
        , "They are removed, the chat is closed and this"
        , "identity gets no request or session again"
        , "until you unblock it." ]
        [ ("Block now", block st fp), ("Back", detailView st fp) ])

block :: AppState -> Fingerprint -> IO ()
block st fp = withContact st fp $ \c -> withStore st "Blocking" $ \store -> do
    leaveModal st
    let cfg = asConfig st
    r <- identityStoreBlock store (BlockedKey (contactEd25519 c) (contactX25519 c))
    let Fingerprint fpb = fp
    forgetOwner (cfgLookupCache cfg) fpb
    syncContactsFromStore cfg store
    case r of
        Left e -> setStatus st ("Block failed: " ++ show e)
        Right () -> do
            nudgeRelayRuntime cfg
            closeSessionsOf st fp
            closeRequestsOf st (contactX25519 c)
            logEvent cfg "contact.blocked" []
            setStatus st ("Blocked: " ++ shortFingerprint fp)
  where
    -- A request from the same key that is waiting goes too.
    closeRequestsOf s x = do
        waiting <- Map.toList <$> readIORef (cfgRequests (asConfig s))
        unless (null waiting) $ forM_ [ sid | (sid, p) <- waiting, prX25519 p == x ] $
            void . ignoreRequest (asConfig s)
