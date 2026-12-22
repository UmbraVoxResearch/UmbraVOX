-- SPDX-License-Identifier: Apache-2.0
-- | Add Contact and the Card Preview (UX contract, review of v0.7.0 section
-- 3; A7 part 2).  A pasted card or invitation is checked and shown; nothing
-- is stored, and nothing is connected, until the user chooses.  Sending a
-- request is its own action.
module UmbraVox.TUI.Contacts.AddContact
    ( openAddContact
    ) where

import Data.Char (isSpace)
import Data.IORef (readIORef, writeIORef)
import Data.List (dropWhileEnd, isPrefixOf)

import UmbraVox.App.KnockKeys (isBlockedFingerprint)
import UmbraVox.App.Shutdown (lockedRefused)
import UmbraVox.Identity.Card (CardDates(..), ContactCard(..), cardFingerprint, parseContactCardURI)
import UmbraVox.Identity.CardAddress (HostClass(..), classifyHost)
import UmbraVox.Identity.Link (cleanPastedLink)
import UmbraVox.Identity.Pin
    ( Fingerprint, InvEndpoint(..), Invitation(..), invitationFingerprint, parseInvitationURI
    , shortFingerprint, verifyInvitation )
import UmbraVox.Identity.Store
    (StoredContact(..), identityStoreContacts, identityStoreFingerprint, lookupContact, storedAccepted)
import UmbraVox.TUI.ContactCard (addContactFromCard, cardDateRefusal, cardDay)
import UmbraVox.TUI.Contacts.View
import UmbraVox.TUI.IdentityWarning (fingerprintRows)
import UmbraVox.TUI.RuntimeEvent (RuntimeEvent(..), applyRuntimeEvents)
import UmbraVox.TUI.RuntimeNetwork (connectWithCard)
import UmbraVox.TUI.Types

-- | Ask for the link.  @importInvitation@ stores a confirmed invitation.
openAddContact :: AppState -> (String -> IO ()) -> IO ()
openAddContact st importInvitation = do
    writeIORef (asDialogBuf st) ""
    writeIORef (asDialogScroll st) 0
    writeIORef (asDialogMode st) . Just $
        DlgPrompt "Add Contact: paste a card or invitation link" (preview st importInvitation . trim)
  where
    trim = dropWhileEnd isSpace . dropWhile isSpace

preview :: AppState -> (String -> IO ()) -> String -> IO ()
preview st importInvitation raw
    | "umbravox://card#" `isPrefixOf` raw = previewCard st (cleanPastedLink raw) []
    | otherwise = previewInvitation st importInvitation raw

previewCard :: AppState -> String -> [InvEndpoint] -> IO ()
previewCard st raw ticked = do
    mCard <- parseContactCardURI raw
    mfp <- maybe (pure Nothing) cardFingerprint mCard
    case (mCard, mfp) of
        (Just card, Just fp) -> previewable st fp $ \known -> do
            refusal <- cardDateRefusal card
            case refusal of
                Just why | not (maybe False storedAccepted known) -> refuseCard st fp why
                _ -> showCard st raw ticked card fp known
        _ -> status st "Not a valid contact card (umbravox://card#...)"

-- | A card whose dates rule it out: why, and nothing to do with it.
refuseCard :: AppState -> Fingerprint -> String -> IO ()
refuseCard st fp why = do
    let (what, advice) = break (== ':') why
    showModal st (plainModal ("card-date-" ++ shortFingerprint fp) "Card Not Usable"
        [what, dropWhile (`elem` (": " :: String)) advice, "Nothing was stored or sent."] [])

showCard :: AppState -> String -> [InvEndpoint] -> ContactCard -> Fingerprint -> Maybe StoredContact
         -> IO ()
showCard st raw ticked card fp known = do
    routes <- routeLines st ticked (ccEndpoints card)
    let send = leaveModal st >> sendRequest st ticked raw
        save = leaveModal st >> addContactFromCard st ticked raw
        toggle e = if e `elem` ticked then filter (/= e) ticked else e : ticked
        tick n e = ( (if e `elem` ticked then "Untick " else "Tick ") ++ show (n :: Int)
                   , previewCard st raw (toggle e) )
        ticks
            | maybe False storedAccepted known = []
            | otherwise = [ tick n e | (n, e) <- zip [1 ..] (ccEndpoints card), isLocal e ]
        (relation, actions) = case known of
            Nothing -> ("Nothing is stored or sent until you choose."
                       , [("Send Request", send), ("Save only", save)])
            Just c | storedAccepted c -> ("Already your contact: nothing to send.", [])
            Just _ -> ("Saved already; they have not accepted you yet.", [("Send Request", send)])
    showModal st (plainModal ("card-" ++ shortFingerprint fp) "Contact Card"
        (identityLines (ccName card) fp ++ routes ++ validityLines card ++ [relation]) (actions ++ ticks))

isLocal :: InvEndpoint -> Bool
isLocal = (== HostLocal) . classifyHost . invHost

previewInvitation :: AppState -> (String -> IO ()) -> String -> IO ()
previewInvitation st importInvitation raw = do
    mInv <- parseInvitationURI raw
    ok <- maybe (pure False) verifyInvitation mInv
    mfp <- maybe (pure Nothing) invitationFingerprint mInv
    case (mInv, ok, mfp) of
        (Nothing, _, _) -> status st "Invalid invitation URI"
        (_, False, _) -> status st "Invitation signature verification failed"
        (Just inv, True, Just fp) -> previewable st fp $ \known -> do
            routes <- routeLines st (invEndpoints inv) (invEndpoints inv)
            let (relation, label) = maybe
                    ("Nothing is stored until you choose.", "Save contact")
                    (const ("Already saved: this updates their addresses.", "Update contact")) known
            showModal st (plainModal ("invite-" ++ shortFingerprint fp) "Invitation"
                (identityLines (invName inv) fp ++ routes ++ ["", relation])
                [(label, leaveModal st >> importInvitation raw)])
        _ -> status st "Invitation identity keys are malformed"

-- | Refuse our own and a blocked identity; else show it with its stored row.
previewable :: AppState -> Fingerprint -> (Maybe StoredContact -> IO ()) -> IO ()
previewable st fp view = do
    mStore <- readIORef (cfgIdentityStore (asConfig st))
    own <- maybe (pure Nothing) identityStoreFingerprint mStore
    blocked <- isBlockedFingerprint (asConfig st) fp
    contacts <- maybe (pure []) identityStoreContacts mStore
    if own == Just fp then status st "That is your own link"
    else if blocked
        then status st (shortFingerprint fp ++ " is blocked: nothing was stored or sent")
        else view (lookupContact fp contacts)

identityLines :: Maybe String -> Fingerprint -> [String]
identityLines name fp =
    [ "Claimed name (untrusted: anyone can write any name):"
    , "  " ++ claimedName 32 name
    , "Fingerprint:" ] ++ map ("  " ++) (fingerprintRows fp)

-- | The addresses the link carries, and what stands in the way now.
routeLines :: AppState -> [InvEndpoint] -> [InvEndpoint] -> IO [String]
routeLines st ticked endpoints = do
    offline <- readIORef (cfgOffline (asConfig st))
    mode <- currentReachMode (asConfig st)
    relays <- length <$> readIORef (cfgRelayEntries (asConfig st))
    let listed
            | null endpoints = ["No address in it: needs a lookup or a relay."]
            | otherwise = "Addresses in it:" :
                [ row n e | (n, e) <- zip [1 :: Int ..] (take 4 endpoints) ]
        row n e@(InvEndpoint h p)
            | not (isLocal e) = "  " ++ safeText 40 h ++ ":" ++ show p
            | otherwise = (if e `elem` ticked then "  [x] " else "  [ ] ") ++ show (n :: Int) ++ " "
                ++ safeText 30 h ++ ":" ++ show p ++ " local network"
        ready
            | offline = ["You are offline: go online before sending."]
            | mode /= Penumbra = []
            | relays == 0 = ["Relay-only is on and you have no relay."]
            | otherwise = ["Relay-only is on: only your relays are used."]
    pure (listed ++ ready)

-- | Until when the card may be used for a request (D22-14).
validityLines :: ContactCard -> [String]
validityLines card = ["Card valid until " ++ cardDay (cdExpires (ccDates card)) ++ " (UTC)."]

-- | The explicit request: the card's identity is stored pending and dialled.
sendRequest :: AppState -> [InvEndpoint] -> String -> IO ()
sendRequest st ticked raw = do
    locked <- readIORef (cfgLocked (asConfig st))
    offline <- readIORef (cfgOffline (asConfig st))
    if locked then status st lockedRefused
    else if offline then status st "Offline: go online first (o in the Privacy panel, F5)"
    else connectWithCard st ticked raw

status :: AppState -> String -> IO ()
status st m = applyRuntimeEvents st [EventSetStatus m]
