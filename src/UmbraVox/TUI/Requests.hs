-- SPDX-License-Identifier: Apache-2.0
-- | Contact requests (owner decision 2026-12-18, "Contact cards, Daylight
-- and Glare"; doc/recovery/CONTACT-CARD.md section 4).
--
-- An unknown identity that completes the handshake in Twilight (with our
-- contact card's knock) or in Daylight becomes a request: its session waits
-- in 'cfgRequests', out of the session list, with at most
-- 'maxHeldPerRequest' messages held unseen, for at most
-- 'requestLifetimeSeconds'.  The user accepts it (an UNVERIFIED contact,
-- the held messages shown), blocks it (closed, the key on the blocked list)
-- or ignores it (closed).  Nothing is accepted automatically.
module UmbraVox.TUI.Requests
    ( registerRequest
    , acceptRequest
    , blockRequest
    , ignoreRequest
    , closeRequestsFor
    , closeAllRequests
    , requestsPrompt
    , answerRequests
    , requestTakenBy
    ) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Exception (SomeException, catch)
import Control.Monad (void)
import qualified Data.ByteString as BS
import Data.Char (isDigit, isSpace, toLower)
import Data.IORef (atomicModifyIORef', readIORef)
import qualified Data.Map.Strict as Map
import Data.Time.Clock.POSIX (getPOSIXTime)

import UmbraVox.App.Defaults (requestLifetimeSeconds)
import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.Chat.Session (ChatSession)
import UmbraVox.Identity.Pin (Fingerprint(..), formatFingerprint, identityFingerprint, shortFingerprint)
import UmbraVox.App.Startup (acceptPersistentContact, syncContactsFromStore)
import UmbraVox.Identity.Store
    (BlockedKey(..), ContactState(..), StoredContact(..), identityStoreBlock)
import UmbraVox.Network.TransportClass (AnyTransport, anyClose)
import UmbraVox.TUI.Actions.Session (addRequestSession, sendAcceptNotice)
import UmbraVox.TUI.Types

-- | Register a request and close it when its lifetime ends unanswered.
registerRequest :: AppConfig -> AnyTransport -> ChatSession -> String -> (SessionInfo -> PendingRequest)
                -> IO SessionId
registerRequest cfg t session peerName mkRequest = do
    sid <- addRequestSession cfg t session peerName mkRequest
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

closeRequestSession :: PendingRequest -> IO ()
closeRequestSession pr = do
    let si = prSession pr
    maybe (pure ()) killThread (siRecvTid si)
    maybe (pure ()) (\t -> anyClose t `catch` \(_ :: SomeException) -> pure ()) (siTransport si)

-- | Accept: the identity becomes an accepted, UNVERIFIED contact (in the
-- store and the in-memory list, so it can be verified at once; a pending
-- row of the same identity, from crossed requests, is promoted), the
-- session moves into the session list with its held messages, and the
-- peer is told at once (acceptance notice, MVP-S04).  The requester's
-- request was its consent, ours is this, so the relationship is accepted
-- on both sides.  'Left' when there is no such request, the identity is
-- blocked, or it cannot be stored (the request is closed then).
acceptRequest :: AppConfig -> SessionId -> IO (Either String String)
acceptRequest cfg sid = do
    mr <- takeRequest cfg sid
    mfp <- maybe (pure Nothing) (\r -> identityFingerprint (prEd25519 r) (prX25519 r)) mr
    case (mr, mfp) of
        (Nothing, _) -> pure (Left "no such request (it may have expired or left)")
        (Just r, Nothing) -> closeRequestSession r >> pure (Left "malformed identity: the request was closed")
        (Just r, Just fp) -> do
            added <- acceptPersistentContact cfg (unverifiedContact fp r)
            case added of
                Left e -> closeRequestSession r >> pure (Left ("could not store the contact: " ++ show e))
                Right () -> do
                    let Fingerprint fpb = fp
                    atomicModifyIORef' (cfgSessionPeers cfg) (\m -> (Map.insert sid fpb m, ()))
                    atomicModifyIORef' (cfgSessions cfg) (\m -> (Map.insert sid (prSession r) m, ()))
                    sendAcceptNotice cfg sid
                    held <- length <$> readIORef (siHistory (prSession r))
                    logEvent cfg "request.accepted" [("session_id", show sid)]
                    pure (Right ("Accepted " ++ shortFingerprint fp ++ " as a contact (UNVERIFIED); "
                        ++ show held ++ " held message(s) shown; compare the fingerprint to verify"))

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
            pure (Right "Ignored; the request is closed")

-- | Whether a stop takes a request: Daylight and Glare any, Twilight only
-- one that came with our card, the others none.
requestTakenBy :: ReachMode -> PendingRequest -> Bool
requestTakenBy stop r = case stop of
    Glare -> True
    Daylight -> True
    Twilight -> prByCard r
    _ -> False

-- | Close the requests a new stop does not take; returns how many.
closeRequestsFor :: AppConfig -> ReachMode -> IO Int
closeRequestsFor cfg stop = closeWhere cfg (not . requestTakenBy stop)

-- | Close every request (going offline); returns how many.
closeAllRequests :: AppConfig -> IO Int
closeAllRequests cfg = closeWhere cfg (const True)

closeWhere :: AppConfig -> (PendingRequest -> Bool) -> IO Int
closeWhere cfg pick = do
    taken <- atomicModifyIORef' (cfgRequests cfg) (Map.partition (not . pick))
    mapM_ closeRequestSession (Map.elems taken)
    pure (Map.size taken)

-- | The request prompt: every pending request with its full fingerprint,
-- address, how it came, its age and its held messages, and how to answer.
requestsPrompt :: AppConfig -> IO String
requestsPrompt cfg = do
    rs <- Map.toList <$> readIORef (cfgRequests cfg)
    now <- (round <$> getPOSIXTime) :: IO Int
    ls <- mapM (requestLine now) (zip [1 :: Int ..] rs)
    pure $ if null rs
        then "No contact requests pending. (Press Enter to close.)"
        else "Contact requests (nothing is shown until you accept; compare the fingerprint before you trust it): "
            ++ unwords ls
            ++ " Type its number and a, b or i (accept as UNVERIFIED, block, ignore), e.g. 1 a:"

requestLine :: Int -> (Int, (SessionId, PendingRequest)) -> IO String
requestLine now (i, (_, r)) = do
    mfp <- identityFingerprint (prEd25519 r) (prX25519 r)
    held <- length <$> readIORef (siHistory (prSession r))
    pure ("[" ++ show i ++ "] " ++ maybe "?" formatFingerprint mfp ++ " from " ++ prAddress r
        ++ (if prByCard r then " (with your card)" else " (no card)")
        ++ ", " ++ show ((now - prSince r) `div` 60) ++ " min, " ++ show held ++ " held.")

-- | Answer a request from the prompt: @<number> a|b|i@.
answerRequests :: AppConfig -> String -> IO String
answerRequests cfg raw = do
    rs <- Map.keys <$> readIORef (cfgRequests cfg)
    case parseAnswer raw of
        Nothing -> pure "Nothing done (type a number and a, b or i, e.g. 1 a)"
        Just (n, act) | n >= 1 && n <= length rs -> do
            let sid = rs !! (n - 1)
            r <- act cfg sid
            pure (either ("Request: " ++) id r)
        Just _ -> pure "No request with that number"

parseAnswer :: String -> Maybe (Int, AppConfig -> SessionId -> IO (Either String String))
parseAnswer raw = case words (map toLower raw) of
    [n, a] | all isDigit n, not (null n), Just act <- lookup a actions -> Just (read n, act)
    [na] | (n@(_ : _), a) <- span isDigit na, Just act <- lookup (dropWhile isSpace a) actions -> Just (read n, act)
    _ -> Nothing
  where
    actions = [("a", acceptRequest), ("b", blockRequest), ("i", ignoreRequest)]
