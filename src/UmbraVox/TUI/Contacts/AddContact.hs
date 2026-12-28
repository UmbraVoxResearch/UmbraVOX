-- SPDX-License-Identifier: Apache-2.0
-- | Add Contact and the Card Preview (UX contract, review of v0.7.0 section
-- 3; A7 part 2).  A pasted card is checked and shown; nothing
-- is stored, and nothing is connected, until the user chooses.  Sending a
-- request is its own action.
module UmbraVox.TUI.Contacts.AddContact
    ( openAddContact, previewCard, isOldInviteLink, oldInviteRefusal
    ) where

import Data.Char (isSpace)
import Data.IORef (readIORef, writeIORef)
import Data.List (dropWhileEnd, isPrefixOf)
import Data.Maybe (isNothing)

import UmbraVox.App.KnockKeys (isBlockedFingerprint)
import UmbraVox.App.Relays (relayCount)
import UmbraVox.App.Shutdown (lockedRefused)
import UmbraVox.Identity.Card
    (CardDates(..), CardReadError(..), ContactCard(..), cardFingerprint, cardReadProblem, readContactCard)
import UmbraVox.Identity.CardAddress (HostClass(..), classifyHost)
import UmbraVox.Identity.Link (cleanPastedLink)
import UmbraVox.Identity.Pin
    (Fingerprint, InvEndpoint(..), shortFingerprint)
import UmbraVox.Identity.Store
    (StoredContact(..), identityStoreContacts, identityStoreFingerprint, lookupContact, storedAccepted)
import UmbraVox.TUI.ContactCard
    (addContactFromCard, cardDateRefusal, cardDay, updateContactAddresses, usableCard)
import UmbraVox.TUI.Contacts.View
import UmbraVox.TUI.IdentityWarning (fingerprintRows)
import UmbraVox.TUI.RuntimeEvent (RuntimeEvent(..), applyRuntimeEvents)
import UmbraVox.TUI.RuntimeNetwork (connectWithCard)
import UmbraVox.TUI.Types

-- | Ask for the link.
openAddContact :: AppState -> IO ()
openAddContact st = do
    writeIORef (asDialogBuf st) ""
    writeIORef (asDialogScroll st) 0
    writeIORef (asDialogMode st) . Just $
        DlgPrompt "Add Contact" (preview st . trim)
  where
    trim = dropWhileEnd isSpace . dropWhile isSpace

preview :: AppState -> String -> IO ()
preview st raw
    | "umbravox://card#" `isPrefixOf` raw = previewCard st (cleanPastedLink raw) []
    | isOldInviteLink raw = showModal st (plainModal "old-invite" "Old Invitation Link"
        [ "Invitation links are no longer used."
        , "Ask them for their contact card"
        , "(their Share My Card), then add it here."
        , "Nothing was stored or sent." ] [])
    | otherwise = status st invalidCard

-- | A link of the invitations that contact cards replaced (D22-27).  It is
-- recognised to say what to do, and read no further.
isOldInviteLink :: String -> Bool
isOldInviteLink = isPrefixOf "umbravox://invite#" . cleanPastedLink

-- | The same advice in one status line.
oldInviteRefusal :: String
oldInviteRefusal = "Invitations are no longer used: ask for their contact card"

invalidCard :: String
invalidCard = "Not a valid contact card (umbravox://card#...)"

previewCard :: AppState -> String -> [InvEndpoint] -> IO ()
previewCard st raw ticked = do
    read' <- readContactCard raw
    let mCard = either (const Nothing) Just read'
        unread = if read' == Left CardOldVersion then cardReadProblem CardOldVersion else invalidCard
    mfp <- maybe (pure Nothing) cardFingerprint mCard
    case (mCard, mfp) of
        (Just card, Just fp) -> previewable st fp $ \known -> do
            refusal <- cardDateRefusal card
            case refusal of
                Just why | not (maybe False storedAccepted known) -> refuseCard st fp why
                _ -> showCard st raw ticked card fp known refusal
        _ -> status st unread

-- | A card whose dates rule it out: why, and nothing to do with it.
refuseCard :: AppState -> Fingerprint -> String -> IO ()
refuseCard st fp why = do
    let (what, advice) = break (== ':') why
    showModal st (plainModal ("card-date-" ++ shortFingerprint fp) "Card Not Usable"
        [what, dropWhile (`elem` (": " :: String)) advice, "Nothing was stored or sent."] [])

-- | @refusal@ is why the card's dates rule it out, only ever given here for
-- an accepted contact.
showCard :: AppState -> String -> [InvEndpoint] -> ContactCard -> Fingerprint -> Maybe StoredContact
         -> Maybe String -> IO ()
showCard st raw ticked card fp known refusal = do
    routes <- routeLines st ticked (ccEndpoints card)
    own <- readIORef (cfgDisplayName (asConfig st))
    let send = leaveModal st >> sendRequest st ticked raw
        save = leaveModal st >> addContactFromCard st ticked raw
        toggle e = if e `elem` ticked then filter (/= e) ticked else e : ticked
        tick n e = ( (if e `elem` ticked then "Untick " else "Tick ") ++ show (n :: Int)
                   , previewCard st raw (toggle e) )
        -- A stored contact may take the addresses of a card in date (WF-02).
        update = [ ("Update addresses", leaveModal st >> updateContactAddresses st ticked raw)
                 | isNothing refusal, hasRoutes (usableCard ticked card) ]
        hasRoutes c = not (null (ccEndpoints c) && null (ccRelays c))
        ticks
            | not (isNothing refusal) = []
            | otherwise = [ tick n e | (n, e) <- zip [1 ..] (ccEndpoints card), isLocal e ]
        (relation, actions) = case known of
            Nothing -> ("Nothing is stored or sent until you choose."
                       , [("Send Request", send), ("Save only", save)])
            Just c | storedAccepted c -> ("Already your contact: nothing to send.", update)
            Just _ -> ("Saved already; they have not accepted you yet.", ("Send Request", send) : update)
        goes = if "Send Request" `elem` map fst actions then nameGoesRows own else []
    showModal st (joinValue " " (fingerprintRows fp) $ plainModal ("card-" ++ shortFingerprint fp) "Contact Card"
        (identityLines (ccName card) fp ++ routes ++ validityLines card ++ [relation] ++ goes) (actions ++ ticks))

isLocal :: InvEndpoint -> Bool
isLocal = (== HostLocal) . classifyHost . invHost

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
    relays <- relayCount (asConfig st)
    let listed
            | null endpoints = ["No address in it: it has to be looked up."]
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
    let locals = any isLocal endpoints
        explain = [ line | locals, line <-
            [ "Tick a local address only if you are both in"
            , "the same network." ]
            ++ concat [ [ "Internet addresses are used anyway."
                        , "Nothing ticked is fine when there are others." ]
                      | not (all isLocal endpoints) ] ]
    pure (listed ++ explain ++ ready)

-- | Until when the card may be used for a request (D22-14).
validityLines :: ContactCard -> [String]
validityLines card = ["Card valid until " ++ cardDay (cdExpires (ccDates card)) ++ " (UTC)."]

-- | The explicit request: the card's identity is stored pending and dialled.
sendRequest :: AppState -> [InvEndpoint] -> String -> IO ()
sendRequest st ticked raw = do
    hidden <- behindCover st
    offline <- readIORef (cfgOffline (asConfig st))
    if hidden then status st lockedRefused
    else if offline then status st "Offline: go online first (o in the Privacy panel, F5)"
    else connectWithCard st ticked raw

status :: AppState -> String -> IO ()
status st m = applyRuntimeEvents st [EventSetStatus m]
