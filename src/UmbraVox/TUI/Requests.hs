-- SPDX-License-Identifier: Apache-2.0
-- | Contact requests (owner decision 2026-12-18, "Contact cards, Daylight
-- and Glare", as replaced by MVP-S08; doc/recovery/CONTACT-CARD.md section
-- 4).
--
-- With requests set to card, an unknown identity that completes the
-- handshake with our contact card's knock (Twilight) becomes a request: its session waits
-- in 'cfgRequests', out of the session list, with at most
-- 'maxHeldPerRequest' messages held unseen, for at most
-- 'requestLifetimeSeconds'.  The user accepts it (an UNVERIFIED contact,
-- the held messages shown), blocks it (closed, the key on the blocked list)
-- or ignores it (closed).  Nothing is accepted automatically.
module UmbraVox.TUI.Requests
    ( registerRequest
    , registerRequestSince
    , acceptRequest
    , acceptRequestShown
    , blockRequest
    , ignoreRequest
    , closeRequestsFor
    , closeAllRequests
    , requestTakenBy
    ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Monad (forM_, unless, void, when)
import qualified Data.ByteString as BS
import Data.IORef (atomicModifyIORef', readIORef, writeIORef)
import qualified Data.Map.Strict as Map

import UmbraVox.TUI.Composer (waitingFor)
import UmbraVox.Network.LookupCache (forgetOwner)
import UmbraVox.App.Defaults (requestLifetimeSeconds)
import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.App.Shutdown (closeRequestSession, closeRequestsWhere, networkEpoch, registerSession)
import UmbraVox.Chat.Session (ChatSession)
import UmbraVox.Identity.Pin (Fingerprint(..), identityFingerprint)
import qualified UmbraVox.Identity.Pin as Pin
import UmbraVox.App.CardUse (cardUseFor, closeSpentRequests, somebodyElseTriedLine)
import UmbraVox.App.Startup (acceptPersistentRequest, adoptContactName, syncContactsFromStore)
import UmbraVox.Identity.Store
    (BlockedKey(..), CardUse(..), ContactState(..), StoreError(..), StoredContact(..), identityStoreBlock)
import UmbraVox.Network.TransportClass (AnyTransport)
import UmbraVox.App.Delivery (release)
import UmbraVox.App.KeepSession (noteSession)
import UmbraVox.TUI.Actions.Session
    (addRequestSince, adoptLabel, sendAcceptNotice, sendRelayNotice, startAcks)
import UmbraVox.TUI.Types

-- | Register a request and close it when its lifetime ends unanswered.
registerRequest :: AppConfig -> AnyTransport -> ChatSession -> String -> (SessionInfo -> PendingRequest)
                -> IO SessionId
registerRequest cfg t session peerName mkRequest = do
    g <- networkEpoch cfg
    registerRequestSince g cfg t session peerName mkRequest

-- | 'registerRequest' for a connection that began under generation @g@.
registerRequestSince :: Int -> AppConfig -> AnyTransport -> ChatSession -> String
                     -> (SessionInfo -> PendingRequest) -> IO SessionId
registerRequestSince g cfg t session peerName mkRequest = do
    sid <- addRequestSince g cfg t session peerName mkRequest
    void . forkIO $ do
        threadDelay (requestLifetimeSeconds * 1000000)
        r <- takeRequest cfg sid
        case r of
            Nothing -> pure ()
            Just pr -> closeRequestSession pr >> logEvent cfg "request.expired" [("session_id", show sid)]
    pure sid

-- | Take a request out of the table, if it is still there.
takeRequest :: AppConfig -> SessionId -> IO (Maybe PendingRequest)
takeRequest cfg sid = atomicModifyIORef' (cfgRequests cfg) $ \m -> (Map.delete sid m, Map.lookup sid m)

-- | Accept: the identity becomes an accepted, UNVERIFIED contact (in the
-- store and the in-memory list, so it can be verified at once; a pending
-- row of the same identity, from crossed requests, is promoted), the
-- session moves into the session list with its held messages, and the
-- peer is told at once (acceptance notice, MVP-S04).  The requester's
-- request was its consent, ours is this, so the relationship is accepted
-- on both sides.  'Left' when there is no such request, the identity is
-- blocked, or it cannot be stored (the request is closed then).
acceptRequest :: AppConfig -> SessionId -> IO (Either String String)
acceptRequest cfg = acceptRequestShown cfg Nothing

-- | 'acceptRequest' from a screen: @shown@ is the claimed name that was on
-- it when Accept was pressed (L22-22); only that one becomes the contact's
-- name here.
acceptRequestShown :: AppConfig -> Maybe String -> SessionId -> IO (Either String String)
acceptRequestShown cfg shown sid = do
    g <- networkEpoch cfg
    mr <- takeRequest cfg sid
    mfp <- maybe (pure Nothing) (\r -> identityFingerprint (prEd25519 r) (prX25519 r)) mr
    case (mr, mfp) of
        (Nothing, _) -> pure (Left "no such request (it may have expired or left)")
        (Just r, Nothing) -> closeRequestSession r >> pure (Left "malformed identity: the request was closed")
        (Just r, Just fp) -> do
            use <- cardUseFor cfg (prCard r)
            added <- acceptPersistentRequest cfg use (unverifiedContact fp r)
            -- Used up, or found dead: the others waiting on it are closed.
            _ <- closeSpentRequests cfg (prCard r)
            case added of
                Left e -> closeRequestSession r >> pure (Left (notAccepted e))
                Right () -> do
                    -- Somebody else was waiting on the card just used up.
                    when (maybe False cuAgain use) $
                        writeIORef (cfgNameNotice cfg) (Just somebodyElseTriedLine)
                    let Fingerprint fpb = fp
                    atomicModifyIORef' (cfgSessionPeers cfg) (\m -> (Map.insert sid fpb m, ()))
                    moved <- registerSession cfg g sid (prSession r)
                    if moved then accepted fp r else do
                        -- The pin made above goes too, also after the lock's wipe.
                        taken <- Map.member sid <$> readIORef (cfgSessions cfg)
                        unless taken $ atomicModifyIORef' (cfgSessionPeers cfg) (\m -> (Map.delete sid m, ()))
                        closeRequestSession r
                        pure (Left "locked or identity reset meanwhile: the request was closed")
  where
    accepted fp r = do
        -- A clash is computed again here; a failed write changes nothing
        -- else of the acceptance.
        forM_ shown $ \name -> when (prClaimedName r == Just name) $
            adoptContactName cfg fp name >>= \res -> logEvent cfg "request.name" [("result", adoptLabel res)]
        -- In this order: the requester takes our relays only
        -- once it has read that we accepted it.
        -- Kept up from here on; they dialled it.
        noteSession cfg sid False
        sendAcceptNotice cfg sid
        sendRelayNotice cfg sid
        -- After the notices: what was held is acknowledged now.
        let tracker = siDelivery (prSession r)
        release tracker >>= (`when` startAcks cfg sid tracker)
        logEvent cfg "request.accepted" [("session_id", show sid)]
        -- Nothing is sent until their app confirms (L22-21).
        pure (Right (waitingFor (Pin.shortFingerprint fp)))

notAccepted :: StoreError -> String
notAccepted (StoreCardRefused _) =
    "the one-use card of this request is used, cancelled or expired: not accepted, the request was closed"
notAccepted e = "could not store the contact: " ++ show e

-- | The contact an accepted request becomes: no name, no endpoint, no
-- capability or relay, accepted, not verified.
unverifiedContact :: Fingerprint -> PendingRequest -> StoredContact
unverifiedContact fp r = StoredContact
    { scFingerprint = fp
    , scEd25519Public = prEd25519 r
    , scX25519Public = prX25519 r
    , scName = Nothing
    , scVerified = False
    , scEndpoints = []
    , scCapability = BS.empty
    , scRelays = []
    , scState = ContactAccepted
    , scCardToken = BS.empty
    }

-- | Block: the session closes and the key joins the blocked list.
blockRequest :: AppConfig -> SessionId -> IO (Either String String)
blockRequest cfg sid = do
    mr <- takeRequest cfg sid
    case mr of
        Nothing -> pure (Left "no such request (it may have expired or left)")
        Just r -> do
            closeRequestSession r
            mStore <- readIORef (cfgIdentityStore cfg)
            res <- maybe (pure (Left "no identity store")) (\s -> do
                        b <- identityStoreBlock s (BlockedKey (prEd25519 r) (prX25519 r))
                        syncContactsFromStore cfg s
                        identityFingerprint (prEd25519 r) (prX25519 r)
                            >>= mapM_ (\(Fingerprint fpb) -> forgetOwner (cfgLookupCache cfg) fpb)
                        pure (either (Left . show) Right b)) mStore
            logEvent cfg "request.blocked" [("session_id", show sid)]
            pure (either (\e -> Left ("closed, but not blocked: " ++ e))
                         (const (Right "Blocked; the request is closed")) res)

-- | Ignore: the session closes; nothing is kept.
ignoreRequest :: AppConfig -> SessionId -> IO (Either String String)
ignoreRequest cfg sid = do
    mr <- takeRequest cfg sid
    case mr of
        Nothing -> pure (Left "no such request (it may have expired or left)")
        Just r -> do
            closeRequestSession r
            logEvent cfg "request.ignored" [("session_id", show sid)]
            pure (Right "Declined. They can ask again.")

-- | Whether the request setting takes a request: with requests set to
-- card one that came with our card, relay-only or not (a card request
-- arrives through a relay in relay-only since A5, 2026-12-19; the direct
-- listener takes none there).  A nearby request is not governed by this
-- setting ("UmbraVox.App.Nearby" ends those).
requestTakenBy :: RequestPolicy -> PendingRequest -> Bool
requestTakenBy RequestsCard r = prByCard r || prByNearby r
requestTakenBy RequestsNone r = prByNearby r

-- | Close the requests the new setting does not take; returns how many.
closeRequestsFor :: AppConfig -> RequestPolicy -> IO Int
closeRequestsFor cfg policy = closeRequestsWhere cfg (not . requestTakenBy policy)

-- | Close every request (going offline); returns how many.
closeAllRequests :: AppConfig -> IO Int
closeAllRequests cfg = closeRequestsWhere cfg (const True)

-- 'closeRequestSession' lives in "UmbraVox.App.Shutdown" since WF-09
-- (the lock and Quit close the requests through it).
