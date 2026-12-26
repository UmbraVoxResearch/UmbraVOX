-- SPDX-License-Identifier: Apache-2.0
-- | Contact Requests and their details (UX contract, review of v0.7.0
-- section 3; A7 part 2): incoming requests, and outgoing ones (pending
-- contacts).
--
-- Finding (A7 review, 2026-12-22): a request was answered by its position
--   in a list made earlier (@1 a@).
-- Vulnerability: a request that expired or arrived in between moved the
--   others up, so the answer accepted or blocked somebody else.
-- Fix: every screen and action holds the session id of an incoming request,
--   and the fingerprint of an outgoing one; both are checked again when the
--   action runs.
-- Verified: contacts testDetailsSurviveReorder, testExpiredWhileOpen,
--   testCancelAfterAccept.
module UmbraVox.TUI.Contacts.Requests
    ( openRequests
    ) where

import Data.IORef (readIORef)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Data.Time.Clock.POSIX (getPOSIXTime)

import UmbraVox.App.Startup (removePersistentContact)
import UmbraVox.Chat.Contacts
    (Contact(..), contactListToList, lookupContact)
import UmbraVox.App.SessionTrust (quotedName)
import UmbraVox.Identity.Pin
    (Fingerprint(..), NameClash(..), identityFingerprint, nameClash, shortFingerprint)
import qualified UmbraVox.Identity.Store as Store
import UmbraVox.Identity.Store (ContactState(..))
import UmbraVox.TUI.Contacts.View
import UmbraVox.TUI.IdentityWarning (fingerprintRows)
import UmbraVox.TUI.Requests (acceptRequestShown, blockRequest, ignoreRequest)
import UmbraVox.TUI.RuntimeNetwork (connectToContact)
import UmbraVox.TUI.Types

data Entry = Incoming SessionId PendingRequest | Outgoing Contact

pageSize :: Int
pageSize = 6

openRequests :: AppState -> IO ()
openRequests st = listView st 0

pendingContacts :: AppState -> IO [Contact]
pendingContacts st =
    filter ((== ContactPending) . contactState) . contactListToList <$> readIORef (cfgContacts (asConfig st))

listView :: AppState -> Int -> IO ()
listView st page = do
    requests <- Map.toList <$> readIORef (cfgRequests (asConfig st))
    outgoing <- pendingContacts st
    let entries = map (uncurry Incoming) requests ++ map Outgoing outgoing
        (page', shown) = paged pageSize page entries
    rows <- mapM (entryLine st) shown
    let header = "Incoming: " ++ show (length requests) ++ "   Outgoing, not accepted yet: "
            ++ show (length outgoing)
        body
            | null entries = [ "No contact requests.", ""
                             , "Send one with Add Contact (F4)." ]
            | otherwise = header : "" : rows
        actions = [ ("View " ++ show n, entryView st e) | (n, e) <- shown ]
            ++ pageButtons pageSize page' (length entries) (listView st)
    showModal st (plainModal ("requests-" ++ show page') "Contact Requests" body actions)

entryLine :: AppState -> (Int, Entry) -> IO String
entryLine _ (n, Incoming _ r) = do
    fp <- requestFingerprint r
    age <- minutesSince (prSince r)
    let who = maybe (" from " ++ safeText 21 (prAddress r))
            (\name -> " claims " ++ claimedName 24 (Just name)) (prClaimedName r)
    pure (show n ++ ". IN  " ++ maybe "????????" shortFingerprint fp ++ who
        ++ ", " ++ age ++ (if prByNearby r then ", nearby" else ""))
entryLine _ (n, Outgoing c) =
    pure (show n ++ ". OUT " ++ shortFingerprint (contactFingerprint c) ++ " "
        ++ claimedName 24 (contactDisplayName c))

entryView :: AppState -> Entry -> IO ()
entryView st (Incoming sid _) = incomingView st sid
entryView st (Outgoing c) = outgoingView st (contactFingerprint c)

requestFingerprint :: PendingRequest -> IO (Maybe Fingerprint)
requestFingerprint r = identityFingerprint (prEd25519 r) (prX25519 r)

minutesSince :: Int -> IO String
minutesSince since = do
    now <- round <$> getPOSIXTime
    pure (show (max 0 (now - since) `div` 60) ++ " min")

-- | The list again, saying why.
gone :: AppState -> String -> IO ()
gone st why = do
    listView st 0
    setStatus st why

incomingView :: AppState -> SessionId -> IO ()
incomingView st sid = do
    found <- Map.lookup sid <$> readIORef (cfgRequests (asConfig st))
    case found of
        Nothing -> gone st "That request is gone (it expired or left)"
        Just r -> do
            fp <- requestFingerprint r
            held <- length <$> readIORef (siHistory (prSession r))
            age <- minutesSince (prSince r)
            claim <- claimRows st fp (prClaimedName r)
            let answer act = do
                    leaveModal st
                    done <- act (asConfig st) sid
                    setStatus st (either ("Request: " ++) id done)
                body =
                    [ "Somebody asks to become your contact."
                    , "Fingerprint:" ] ++ map ("  " ++) (maybe ["(malformed)"] fingerprintRows fp) ++
                    claim ++
                    [ "From: " ++ safeText 40 (prAddress r)
                    , "With your contact card: " ++ (if prByCard r then "yes" else "no")
                        ++ (if prByNearby r then " (nearby user)" else "")
                    , "Waiting " ++ age ++ ", " ++ show held ++ " message(s) held, not shown."
                    , ""
                    , "NOT verified: compare the fingerprint over"
                    , "another channel before you trust it." ]
            showModal st (maybe id (joinValue " " . fingerprintRows) fp
                $ plainModal ("request-" ++ show sid) "Contact Request" body
                [ ("Accept", answer (\cfg -> acceptRequestShown cfg (prClaimedName r)))
                , ("Decline", answer ignoreRequest)
                , ("Block", answer blockRequest), ("Back", listView st 0) ])

-- | What the request details say of the claimed name, with the warning
-- when it is somebody else's (L22-22).
claimRows :: AppState -> Maybe Fingerprint -> Maybe String -> IO [String]
claimRows _ _ Nothing = pure ["No name sent."]
claimRows st fp (Just name) = do
    own <- readIORef (cfgDisplayName (asConfig st))
    contacts <- contactListToList <$> readIORef (cfgContacts (asConfig st))
    let rows = [ (contactFingerprint c, contactDisplayName c) | c <- contacts ]
        clash = fp >>= \peer -> nameClash own rows peer name
        shown = "Claims to be: " ++ quotedName 64 name ++ " (not checked)"
        claim
            | length shown <= 70 = [shown]
            | otherwise = ["Claims to be (not checked):", "  " ++ quotedName 64 name]
    pure (claim ++ maybe [] warning clash)
  where
    warning ClashOwn = ["WARNING: that is your own name.", "This request has a DIFFERENT identity."]
    warning (ClashContact other) =
        [ "WARNING: you already have a contact named"
        , quotedName 40 name ++ " (" ++ shortFingerprint other ++ ")."
        , "This request has a DIFFERENT identity." ]

-- | The pending contact @fp@, if it still is one.
stillPending :: AppState -> Fingerprint -> IO (Maybe Contact)
stillPending st fp = do
    found <- lookupContact fp <$> readIORef (cfgContacts (asConfig st))
    pure (found >>= \c -> if contactState c == ContactPending then Just c else Nothing)

-- | Run @act@ only while @fp@ is still pending.
whilePending :: AppState -> Fingerprint -> (Contact -> IO ()) -> IO ()
whilePending st fp act =
    stillPending st fp >>= maybe (gone st "That request is not pending any more: nothing was done") act

outgoingView :: AppState -> Fingerprint -> IO ()
outgoingView st fp = whilePending st fp $ \c -> do
    sendable <- hasRoute st fp
    nameRows <- if sendable then routedByCard st fp >>= goingName st else pure []
    let body =
            [ "Claimed name (untrusted): " ++ claimedName 24 (contactDisplayName c)
            , "Fingerprint:" ] ++ map ("  " ++) (fingerprintRows fp) ++
            "" : if sendable
                then "Not accepted yet. You can send the request again." : nameRows
                else ["No contact card or address is stored, so no", "request can be sent: add their contact card."]
        resend = whilePending st fp (\_ -> leaveModal st >> connectToContact st fp)
    showModal st (joinValue " " (fingerprintRows fp)
        $ plainModal ("outgoing-" ++ shortFingerprint fp) "Outgoing Request" body
        ([ ("Send again", resend) | sendable ]
         ++ [ ("Cancel request", confirmCancel st fp), ("Back", listView st 0) ]))

-- | A request can go out again: by their card, or (a nearby or typed
-- address request) to the stored address.
hasRoute :: AppState -> Fingerprint -> IO Bool
hasRoute st fp = do
    row <- storedRow st fp
    pure (maybe False routed row)
  where
    routed c = not (BS.null (Store.scCardToken c)) || not (null (Store.scEndpoints c))

-- | The request goes by their card.
routedByCard :: AppState -> Fingerprint -> IO Bool
routedByCard st fp = maybe False (not . BS.null . Store.scCardToken) <$> storedRow st fp

storedRow :: AppState -> Fingerprint -> IO (Maybe Store.StoredContact)
storedRow st fp = do
    mStore <- readIORef (cfgIdentityStore (asConfig st))
    rows <- maybe (pure []) Store.identityStoreContacts mStore
    pure (Store.lookupContact fp rows)

-- | What goes with it: with a card our name, else nothing before they accept.
goingName :: AppState -> Bool -> IO [String]
goingName st True = nameGoesRows <$> readIORef (cfgDisplayName (asConfig st))
goingName _ False = pure [nameAfterAccept]

confirmCancel :: AppState -> Fingerprint -> IO ()
confirmCancel st fp = whilePending st fp $ \_ ->
    showModal st (plainModal ("cancel-" ++ shortFingerprint fp) "Cancel Request"
        [ "Cancel the request to " ++ shortFingerprint fp ++ "?"
        , "The saved contact is forgotten and a later"
        , "acceptance from them changes nothing." ]
        [ ("Cancel it now", cancelRequest st fp), ("Back", outgoingView st fp) ])

-- | Forget the pending contact and close what is connected to it.
cancelRequest :: AppState -> Fingerprint -> IO ()
cancelRequest st fp = whilePending st fp $ \_ -> do
    leaveModal st
    removed <- removePersistentContact (asConfig st) fp
    case removed of
        Left e -> setStatus st ("Cancel failed: " ++ show e)
        Right () -> do
            closeSessionsOf st fp
            setStatus st ("Request cancelled: " ++ shortFingerprint fp)
