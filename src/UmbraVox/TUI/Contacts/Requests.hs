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

import Control.Exception (SomeException, catch)
import Control.Monad (forM_)
import Data.IORef (readIORef)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Data.Time.Clock.POSIX (getPOSIXTime)

import UmbraVox.App.Startup (removePersistentContact)
import UmbraVox.Chat.Contacts
    (Contact(..), contactListToList, lookupContact)
import UmbraVox.Identity.Pin (Fingerprint(..), identityFingerprint, shortFingerprint)
import qualified UmbraVox.Identity.Store as Store
import UmbraVox.Identity.Store (ContactState(..), StoredContact(scCardToken))
import UmbraVox.Network.TransportClass (anyClose)
import UmbraVox.TUI.Contacts.View
import UmbraVox.TUI.IdentityWarning (fingerprintRows)
import UmbraVox.TUI.Requests (acceptRequest, blockRequest, ignoreRequest)
import UmbraVox.TUI.RuntimeEvent (RuntimeEvent(..), applyRuntimeEvents)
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
    pure (show n ++ ". IN  " ++ maybe "????????" shortFingerprint fp ++ " from "
        ++ safeText 21 (prAddress r) ++ ", " ++ age)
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
    status st why

incomingView :: AppState -> SessionId -> IO ()
incomingView st sid = do
    found <- Map.lookup sid <$> readIORef (cfgRequests (asConfig st))
    case found of
        Nothing -> gone st "That request is gone (it expired or left)"
        Just r -> do
            fp <- requestFingerprint r
            held <- length <$> readIORef (siHistory (prSession r))
            age <- minutesSince (prSince r)
            let answer act = do
                    leaveModal st
                    done <- act (asConfig st) sid
                    status st (either ("Request: " ++) id done)
                body =
                    [ "Somebody asks to become your contact."
                    , "Fingerprint:" ] ++ map ("  " ++) (maybe ["(malformed)"] fingerprintRows fp) ++
                    [ "From: " ++ safeText 40 (prAddress r)
                    , "With your contact card: " ++ (if prByCard r then "yes" else "no")
                    , "Waiting " ++ age ++ ", " ++ show held ++ " message(s) held, not shown."
                    , ""
                    , "NOT verified: compare the fingerprint over"
                    , "another channel before you trust it." ]
            showModal st (plainModal ("request-" ++ show sid) "Contact Request" body
                [ ("Accept", answer acceptRequest), ("Decline", answer ignoreRequest)
                , ("Block", answer blockRequest), ("Back", listView st 0) ])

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
    sendable <- hasCard st fp
    let body =
            [ "Claimed name (untrusted): " ++ claimedName 24 (contactDisplayName c)
            , "Fingerprint:" ] ++ map ("  " ++) (fingerprintRows fp) ++
            "" : if sendable
                then ["Not accepted yet. You can send the request again."]
                else ["No contact card is stored, so no request can", "be sent: add their contact card."]
        resend = whilePending st fp (\_ -> leaveModal st >> connectToContact st fp)
    showModal st (plainModal ("outgoing-" ++ shortFingerprint fp) "Outgoing Request" body
        ([ ("Send again", resend) | sendable ]
         ++ [ ("Cancel request", confirmCancel st fp), ("Back", listView st 0) ]))

hasCard :: AppState -> Fingerprint -> IO Bool
hasCard st fp = do
    mStore <- readIORef (cfgIdentityStore (asConfig st))
    rows <- maybe (pure []) Store.identityStoreContacts mStore
    pure (maybe False (not . BS.null . scCardToken) (Store.lookupContact fp rows))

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
        Left e -> status st ("Cancel failed: " ++ show e)
        Right () -> do
            closeSessionsOf st fp
            status st ("Request cancelled: " ++ shortFingerprint fp)

closeSessionsOf :: AppState -> Fingerprint -> IO ()
closeSessionsOf st (Fingerprint fp) = do
    peers <- readIORef (cfgSessionPeers (asConfig st))
    sessions <- readIORef (cfgSessions (asConfig st))
    forM_ [ t | (sid, peer) <- Map.toList peers, peer == fp
              , Just si <- [Map.lookup sid sessions], Just t <- [siTransport si] ] $ \t ->
        anyClose t `catch` \(_ :: SomeException) -> pure ()

status :: AppState -> String -> IO ()
status st m = applyRuntimeEvents st [EventSetStatus m]
