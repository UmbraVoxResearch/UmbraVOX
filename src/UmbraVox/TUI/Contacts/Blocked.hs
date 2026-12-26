-- SPDX-License-Identifier: Apache-2.0
-- | Blocked Contacts (UX contract, review of v0.7.0 section 3; A7 part 3):
-- the blocked identities, their details and Unblock.  Only keys are stored
-- for a block, so a fingerprint is all there is to show.  Unblocking
-- removes the block and nothing else: no contact, session or verified mark
-- comes back.
module UmbraVox.TUI.Contacts.Blocked
    ( openBlockedContacts
    ) where

import Data.IORef (readIORef)
import Data.Maybe (catMaybes)

import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.Identity.Pin (Fingerprint, identityFingerprint, shortFingerprint)
import UmbraVox.Identity.Store
    (BlockedKey(..), IdentityStore, identityStoreBlocked, identityStoreUnblock)
import UmbraVox.TUI.Contacts.View
import UmbraVox.TUI.IdentityWarning (fingerprintRows)
import UmbraVox.TUI.Types

pageSize :: Int
pageSize = 6

openBlockedContacts :: AppState -> IO ()
openBlockedContacts st = listView st 0

blockedKeys :: AppState -> IO [(Fingerprint, (IdentityStore, BlockedKey))]
blockedKeys st = do
    mStore <- readIORef (cfgIdentityStore (asConfig st))
    case mStore of
        Nothing -> pure []
        Just store -> do
            keys <- identityStoreBlocked store
            catMaybes <$> mapM (\b -> fmap (\fp -> (fp, (store, b)))
                <$> identityFingerprint (bkEd25519Public b) (bkX25519Public b)) keys

listView :: AppState -> Int -> IO ()
listView st page = do
    keys <- blockedKeys st
    let (page', shown) = paged pageSize page (map fst keys)
        body
            | null keys = [ "Nobody is blocked." ]
            | otherwise = "Blocked identities:" : ""
                : [ show n ++ ". " ++ shortFingerprint fp | (n, fp) <- shown ]
        actions =
            [ ("View " ++ show n, detailView st fp) | (n, fp) <- shown ]
            ++ pageButtons pageSize page' (length keys) (listView st)
    showModal st (plainModal ("blocked-" ++ show page') "Blocked Contacts" body actions)

-- | Run @act@ only while @fp@ is still blocked.
whileBlocked :: AppState -> Fingerprint -> ((IdentityStore, BlockedKey) -> IO ()) -> IO ()
whileBlocked st fp act = do
    found <- lookup fp <$> blockedKeys st
    case found of
        Just entry -> act entry
        Nothing -> do
            listView st 0
            setStatus st "That identity is not blocked any more: nothing was done"

detailView :: AppState -> Fingerprint -> IO ()
detailView st fp = whileBlocked st fp $ \_ ->
    showModal st (joinValue " " (fingerprintRows fp) $ plainModal ("blocked-" ++ shortFingerprint fp) "Blocked Identity"
        ([ "Fingerprint:" ] ++ map ("  " ++) (fingerprintRows fp) ++
         [ "Only the keys are kept: no name or address." ])
        [ ("Unblock", confirmUnblock st fp), ("Back", listView st 0) ])

confirmUnblock :: AppState -> Fingerprint -> IO ()
confirmUnblock st fp = whileBlocked st fp $ \_ ->
    showModal st (plainModal ("unblock-" ++ shortFingerprint fp) "Unblock"
        [ "Unblock " ++ shortFingerprint fp ++ "?"
        , "Unblocking lets them ask again; it does not"
        , "make them a contact." ]
        [ ("Unblock now", unblock st fp), ("Back", detailView st fp) ])

unblock :: AppState -> Fingerprint -> IO ()
unblock st fp = whileBlocked st fp $ \(store, key) -> do
    leaveModal st
    r <- identityStoreUnblock store (bkX25519Public key)
    case r of
        Left e -> setStatus st ("Unblock failed: " ++ show e)
        Right () -> do
            logEvent (asConfig st) "contact.unblocked" []
            setStatus st ("Not verified, not a contact: unblocked " ++ shortFingerprint fp)
