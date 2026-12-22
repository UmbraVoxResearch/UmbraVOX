-- SPDX-License-Identifier: Apache-2.0
module UmbraVox.TUI.Actions.Session
    ( addSession, addSessionFor, addRequestSession, sendRelayNotice, sendAcceptNotice
    , addLoopbackSession, recvLoopTUI
    , directDialAllowed, refuseDirectInPenumbra
    , withDirectDial, abortDirectDials, DirectDialAborted(..)
      -- ^ 'abortDirectDials' and 'DirectDialAborted' live in
      -- "UmbraVox.App.Shutdown" since WF-09 (re-exported here).
    , sendToSession, sendCurrentMessage
    , SendResult(..), sendOrQueue, localSenderId
    , addSecureNotes
    ) where

import Control.Concurrent (forkIO, killThread, myThreadId)
import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, withMVar)
import Control.Exception (bracket_, catch, onException, SomeException, throwIO, try)
import Control.Monad (when, unless)
import qualified Data.ByteString as BS
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef, modifyIORef')
import qualified Data.Map.Strict as Map
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word8, Word64)
import System.Directory (doesFileExist, canonicalizePath, getHomeDirectory)
import Data.List (isPrefixOf)
import Data.Maybe (isJust)
import UmbraVox.App.SessionTrust (sessionPeerVerified)
import UmbraVox.App.Defaults (maxHeldPerRequest, maxPendingRequests)
import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.App.KnockKeys (isBlockedFingerprint)
import UmbraVox.App.Shutdown
    ( DirectDialAborted(..), abortDirectDials, lockedRefused, networkEpoch, refuseStale )
import UmbraVox.Chat.OutboundQueue (newQueue, maxQueueDepth, maxMessageAge, drainQueue)
import UmbraVox.TUI.Composer (composerBlock)
import UmbraVox.TUI.Types
import UmbraVox.TUI.Render (isPfx)
import UmbraVox.Chat.Session
    (ChatSession(..), initChatSession, sendChatMessage, recvChatMessage)
import UmbraVox.Crypto.Random (randomBytes)
import qualified UmbraVox.Crypto.Generated.FFI.SHA256 as SHA256FFI
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Network.TransportClass
    (AnyTransport, anyClose, anyInfo, anySend, anyRecv)
import UmbraVox.Protocol.CBOR (encodeMessage)
import UmbraVox.Protocol.ControlPayload
    ( decodeAcceptNotice, decodeRelayNotice, encodeAcceptNotice, encodeRelayNotice, isAcceptNotice
    , isControlPayload, isRelayNotice, isSessionStart, sessionStartPayload )
import UmbraVox.App.Startup (acceptPersistentContact)
import UmbraVox.Crypto.Signal.DoubleRatchet (RatchetError(..), RatchetState(..))
import UmbraVox.Identity.Pin
    (Fingerprint(..), InvRelay(..), deriveInvitationCapability, invitationMaxRelays)
import UmbraVox.Crypto.SecureBytes (toByteString)
import UmbraVox.Identity.Store
    ( ContactState(..), IdentityStore, StoredContact(..), identityStoreContacts, identityStoreSetContactRelays
    , identityStoreIdentity, identityStoreSetContactCapability, lookupContact, storedAccepted )
import UmbraVox.Network.LiveRelay.Protocol (RelayEntry(..))
import UmbraVox.Protocol.UTF8 (encodeStringUtf8, decodeUtf8String)
import UmbraVox.Storage.Anthony (saveMessage, saveConversation)
import UmbraVox.TUI.Handshake (getW32BE, timestamp)

data SendResult = SendDelivered | SendStoredLocal | SendQueued | SendUnavailable
    deriving stock (Eq, Show)
    -- ^ 'SendQueued': the responder before the initiator's first message;
    -- sent when it arrives ('sendOrQueue').

-- | Most messages a responder may queue before the initiator's first
-- message; beyond it a send is refused.
maxPendingBeforeStart :: Int
maxPendingBeforeStart = 64

-- | Add a new remote session with a transport and chat session.
addSession :: AppConfig -> AnyTransport -> ChatSession -> String -> IO SessionId
addSession cfg t session peerName = addSessionFor cfg t session peerName Nothing

-- | A blocked identity never gets a session, whatever the route that
-- reached it and whenever the block happened: the connection is closed.
refuseBlockedPeer :: AppConfig -> AnyTransport -> Maybe BS.ByteString -> IO ()
refuseBlockedPeer cfg t mFp = do
    blocked <- maybe (pure False) (isBlockedFingerprint cfg . Fingerprint) mFp
    when blocked $ do
        logEvent cfg "session.blocked_refused" []
        _ <- try (anyClose t) :: IO (Either SomeException ())
        ioError (userError "Refused: this identity is blocked")

-- | 'addSession' for a session pinned to a known contact (full fingerprint
-- bytes).  The contact is recorded before the receive loop starts, so a
-- relay notice arriving first is attributed; we then send ours (T04 item
-- 5B).
addSessionFor :: AppConfig -> AnyTransport -> ChatSession -> String -> Maybe BS.ByteString
              -> IO SessionId
addSessionFor cfg t session peerName mFp = do
    -- Finding (security review 2026-12-17, H1): a handshake or dial that
    --   started before relay-only was turned on could finish after it and
    --   add a direct session, which relay-only forbids.
    -- Fix: the stop is checked where every session registers; in Penumbra
    --   only a relay circuit registers, anything else is closed and
    --   refused (the caller reports the failure).  The switch writes the
    --   stop before it closes sessions, so nothing slips between the two.
    -- Verified: reach-mode testLateDirectSessionRefused.
    refuseDirectInPenumbra cfg t peerName
    refuseBlockedPeer cfg t mFp
    sid <- atomicModifyIORef' (cfgNextId cfg) (\n -> (n + 1, n))
    mapM_ (\fp -> atomicModifyIORef' (cfgSessionPeers cfg) (\m -> (Map.insert sid fp m, ()))) mFp
    ref <- newIORef session; histRef <- newIORef []; stRef <- newIORef Online
    lock <- newMVar ()
    tid <- forkIO (recvLoopTUI cfg sid peerName t ref lock histRef)
    oq <- newQueue maxQueueDepth maxMessageAge
    let si = SessionInfo (Just t) (RatchetCrypto ref) lock (Just tid) peerName histRef stRef oq
    atomicModifyIORef' (cfgSessions cfg) (\m -> (Map.insert sid si m, ()))
    -- A block that ran since the check above takes the session out again.
    refuseBlockedPeer cfg t mFp `onException` do
        atomicModifyIORef' (cfgSessions cfg) (\m -> (Map.delete sid m, ()))
        atomicModifyIORef' (cfgSessionPeers cfg) (\m -> (Map.delete sid m, ()))
        killThread tid
    -- Persist conversation to DB (graceful on failure)
    mDb <- readIORef (cfgAnthonyDB cfg)
    case mDb of
        Just db -> (do
            now <- round <$> getPOSIXTime :: IO Int
            saveConversation db sid "" peerName now
            ) `catch` (\(_ :: SomeException) -> pure ())
        Nothing -> pure ()
    -- M28.1.3: drain queued messages from any prior session with the same peer
    existingSessions <- readIORef (cfgSessions cfg)
    let priorQueues = [ siOutboundQueue s
                      | (sid', s) <- Map.toList existingSessions
                      , sid' /= sid
                      , siPeerName s == peerName
                      ]
    drained <- sum <$> mapM (\q -> drainQueue q (anySend t)) priorQueues
    when (drained > 0) $
        logEvent cfg "queue.drain.reconnect"
            [ ("session_id", show sid)
            , ("peer", peerName)
            , ("drained", show drained)
            ]
    logEvent cfg "session.established.remote"
        [ ("session_id", show sid)
        , ("peer", peerName)
        ]
    -- The initiator (it knows the responder's ratchet key and has sent
    -- nothing) gives the responder its sending chain at once.
    let rs = csRatchet session
    when (rsDHRecv rs /= Nothing && rsSendN rs == 0 && rsRecvN rs == 0) $ do
        sId <- localSenderId cfg
        r <- sendToSession sId si sessionStartPayload
            `catch` \(_ :: SomeException) -> pure SendUnavailable
        logEvent cfg "session.start.sent" [("session_id", show sid), ("result", sendResultLabel r)]
    -- The acceptance first: a peer whose row is still pending takes our
    -- relays only after it.
    when (mFp /= Nothing) (sendAcceptNotice cfg sid >> sendRelayNotice cfg sid)
    pure sid

-- | Register a contact request's session (owner decision 2026-12-18,
-- CONTACT-CARD.md section 4): in 'cfgRequests', never in the session list,
-- so nothing of it is shown until the user accepts it.  It is registered
-- before its receive loop starts, so a message that arrives at once is
-- held.  Refused (the transport closed) when 'maxPendingRequests' are
-- pending or the stop forbids the connection.
addRequestSession :: AppConfig -> AnyTransport -> ChatSession -> String -> (SessionInfo -> PendingRequest)
                  -> IO SessionId
addRequestSession cfg t session peerName mkRequest = do
    refuseDirectInPenumbra cfg t peerName
    sid <- atomicModifyIORef' (cfgNextId cfg) (\n -> (n + 1, n))
    ref <- newIORef session; histRef <- newIORef []; stRef <- newIORef Online
    lock <- newMVar ()
    oq <- newQueue maxQueueDepth maxMessageAge
    let si = SessionInfo (Just t) (RatchetCrypto ref) lock Nothing peerName histRef stRef oq
    added <- atomicModifyIORef' (cfgRequests cfg) $ \m ->
        if Map.size m >= maxPendingRequests then (m, False) else (Map.insert sid (mkRequest si) m, True)
    unless added $ do
        anyClose t `catch` \(_ :: SomeException) -> pure ()
        logEvent cfg "request.refused" [("reason", "limit")]
        throwIO (userError ("too many contact requests pending (" ++ show maxPendingRequests ++ ")"))
    tid <- forkIO (recvLoopTUI cfg sid peerName t ref lock histRef)
    atomicModifyIORef' (cfgRequests cfg) $ \m ->
        (Map.adjust (\r -> r { prSession = (prSession r) { siRecvTid = Just tid } }) sid m, ())
    logEvent cfg "request.pending" [("session_id", show sid)]
    pure sid

-- | A message of a pending request: held in its history, not shown,
-- persisted or answered; beyond 'maxHeldPerRequest' it is dropped.
holdRequestMessage :: AppConfig -> SessionId -> PendingRequest -> String -> IO ()
holdRequestMessage cfg sid r line = do
    held <- length <$> readIORef (siHistory (prSession r))
    if held >= maxHeldPerRequest
        then logEvent cfg "request.held_dropped" [("session_id", show sid)]
        else modifyIORef' (siHistory (prSession r)) (line :)

-- | Whether a direct dial may start now: not with relay-only on, not
-- offline and not locked (WF-09).  Checked before every direct dial, so
-- work started before relay-only was turned on, the user went offline or
-- locked does not dial afterwards (security review 2026-12-17, H1).
directDialAllowed :: AppConfig -> IO Bool
directDialAllowed cfg = do
    relayOnly <- readIORef (cfgRelayOnly cfg)
    offline <- readIORef (cfgOffline cfg)
    locked <- readIORef (cfgLocked cfg)
    pure (not relayOnly && not offline && not locked)

-- | Run a direct dial registered as in flight (security review 2026-12-17,
-- H1; owner decision "a stop generation so in-flight work aborts"):
-- @check@ refuses before dialling, @connect@ dials, @k@ runs the handshake
-- and registers the session.  The dial is registered before @check@ reads
-- the stop and the switch writes the stop before 'abortDirectDials' reads
-- the registry, so every dial either sees the new stop or is aborted.
-- The lock generation is read with the registration ('networkEpoch') and
-- checked once the transport exists ('refuseStale'): a dial that connected
-- across a lock registers nothing (WF-09).  The transport closes on any
-- exception, an abort included.
withDirectDial :: AppConfig -> IO () -> String -> IO AnyTransport -> (AnyTransport -> IO a) -> IO a
withDirectDial cfg check peerName connect k = do
    tid <- myThreadId
    bracket_ (atomicModifyIORef' (cfgDirectDials cfg) (\m -> (Map.insert tid () m, ())))
             (atomicModifyIORef' (cfgDirectDials cfg) (\m -> (Map.delete tid m, ()))) $ do
        g <- networkEpoch cfg
        check
        t <- connect
        (refuseStale cfg g t >> refuseDirectInPenumbra cfg t peerName >> k t)
            `onException` (anyClose t `catch` \(_ :: SomeException) -> pure ())

-- | Close and refuse a direct transport while relay-only is on (a relay
-- circuit passes), and refuse every transport while offline or locked
-- (WF-09: a handshake that completed before the lock registers nothing).
-- Called after a dial connects, before the handshake, and where every
-- session registers (H1).
refuseDirectInPenumbra :: AppConfig -> AnyTransport -> String -> IO ()
refuseDirectInPenumbra cfg t peerName = do
    relayOnly <- readIORef (cfgRelayOnly cfg)
    offline <- readIORef (cfgOffline cfg)
    locked <- readIORef (cfgLocked cfg)
    let refuse why = do
            anyClose t `catch` \(_ :: SomeException) -> pure ()
            logEvent cfg "session.refused" [("peer", peerName), ("reason", why)]
            throwIO (userError why)
    -- Locked refuses every session, before offline and relay-only.
    when locked (refuse lockedRefused)
    -- Offline refuses every session, relayed ones too.
    when offline (refuse "Offline: a connection is refused (go online first)")
    when (relayOnly && not ("relay:" `isPrefixOf` anyInfo t)) $
        refuse "Relay-only: a direct connection is refused (the setting changed while it connected)"

sendResultLabel :: SendResult -> String
sendResultLabel r = case r of
    SendDelivered -> "delivered"
    SendStoredLocal -> "stored"
    SendQueued -> "queued"
    SendUnavailable -> "unavailable"

-- | Send, or queue while the session has no sending chain yet (the
-- responder before the initiator's first message); the queue is sent by
-- 'flushPending' when that message arrives.
sendOrQueue :: AppConfig -> SessionId -> BS.ByteString -> SessionInfo -> BS.ByteString -> IO SendResult
sendOrQueue cfg sid sId si msg = do
    qv <- sessionQueue cfg sid
    modifyMVar qv $ \q ->
        if not (null q)
            -- Behind what already waits, so nothing is overtaken.
            then pure (enqueue q)
            else do
                r <- sendToSessionWith sId si msg
                case r of
                    Left NoSendingChain -> pure (enqueue q)
                    Left _ -> pure (q, SendUnavailable)
                    Right res -> pure (q, res)
  where
    enqueue q
        | length q >= maxPendingBeforeStart = (q, SendUnavailable)
        | otherwise = (q ++ [msg], SendQueued)

-- | This session's queue, made on first use.
sessionQueue :: AppConfig -> SessionId -> IO (MVar [BS.ByteString])
sessionQueue cfg sid = do
    fresh <- newMVar []
    atomicModifyIORef' (cfgPendingPlain cfg) $ \m -> case Map.lookup sid m of
        Just q -> (m, q)
        Nothing -> (Map.insert sid fresh m, fresh)

-- | Send what was queued for this session before it had a sending chain,
-- in order; stops at the first failure and keeps the rest.  Holds the
-- session's queue throughout, so a message queued meanwhile is neither
-- lost nor sent ahead.
flushPending :: AppConfig -> SessionId -> IO ()
flushPending cfg sid = do
    mq <- Map.lookup sid <$> readIORef (cfgPendingPlain cfg)
    sessions <- readIORef (cfgSessions cfg)
    case (mq, Map.lookup sid sessions) of
        (Just qv, Just si) -> do
            sId <- localSenderId cfg
            sent <- modifyMVar qv $ \pending -> do
                let go [] = pure []
                    go (x : rest) = do
                        r <- sendToSessionWith sId si x
                        case r of
                            Right _ -> go rest
                            Left _ -> pure (x : rest)
                remaining <- go pending
                pure (remaining, length pending - length remaining)
            when (sent > 0) $
                logEvent cfg "session.pending.flushed" [("session_id", show sid), ("sent", show sent)]
        _ -> pure ()

-- | Add a local-only loopback session (Private Notes): kept in memory only.
addLoopbackSession :: AppConfig -> String -> IO SessionId
addLoopbackSession cfg label = do
    sid <- readIORef (cfgNextId cfg); writeIORef (cfgNextId cfg) (sid+1)
    secret <- randomBytes 32; dhSec <- randomBytes 32; peerPub <- randomBytes 32
    -- Random keys are never all-zero, so initChatSession cannot return Nothing here.
    mSession <- initChatSession secret dhSec peerPub
    let session = case mSession of
                      Just s  -> s
                      Nothing -> error "addLoopbackSession: ratchet init with random keys returned Nothing (impossible)"
    ref <- newIORef session; histRef <- newIORef []; stRef <- newIORef Local
    lock <- newMVar ()
    oq <- newQueue maxQueueDepth maxMessageAge
    let si = SessionInfo Nothing (RatchetCrypto ref) lock Nothing label histRef stRef oq
    modifyIORef' (cfgSessions cfg) (Map.insert sid si)
    logEvent cfg "session.established.local"
        [ ("session_id", show sid)
        , ("peer", label)
        ]
    pure sid

-- | Send a bytestring to a session (remote or loopback).
-- The 32-byte @sId@ (identity key hash) is prepended inside the
-- encrypted payload per M23.1.1d.
sendToSession :: BS.ByteString -> SessionInfo -> BS.ByteString -> IO SendResult
sendToSession sId si msg = either (const SendUnavailable) id <$> sendToSessionWith sId si msg

-- | 'sendToSession' reporting the ratchet's refusal.
sendToSessionWith :: BS.ByteString -> SessionInfo -> BS.ByteString -> IO (Either RatchetError SendResult)
sendToSessionWith sId si msg = case siCrypto si of
    BridgeCrypto _bs -> putStrLn "warning: BridgeCrypto send not yet implemented" >> pure (Right SendUnavailable)
    RatchetCrypto ref ->
      withMVar (siSessionLock si) $ \_ -> do
        session <- readIORef ref
        wallNow <- floor <$> getPOSIXTime :: IO Word64
        sendResult <- sendChatMessage session sId msg wallNow
        case sendResult of
          Left ratchetErr -> pure (Left ratchetErr)
          Right (session', wire) -> Right <$> do
            writeIORef ref session'
            case siTransport si of
              Just t  -> anySend t (encodeMessage wire) >> pure SendDelivered
              Nothing -> do
                status <- readIORef (siStatus si)
                case status of
                  Local -> do
                    session2 <- readIORef ref
                    recvResult <- recvChatMessage session2 Nothing wire
                    case recvResult of
                        Left _ratchetErr2                    -> pure ()
                        Right (Just (session3, _sid, _pt))   -> writeIORef ref session3
                        Right Nothing                        -> pure ()
                    pure SendStoredLocal
                  _ -> pure SendUnavailable

-- | Tell the contact of a pinned session which relays we wait at (our
-- configured relays; T04 item 5B).  Only to an accepted contact (MVP-S06:
-- accepted, verified or not); a session without a recorded contact gets
-- nothing.  Errors are logged.
sendRelayNotice :: AppConfig -> SessionId -> IO ()
sendRelayNotice cfg sid = do
    peers <- readIORef (cfgSessionPeers cfg)
    sessions <- readIORef (cfgSessions cfg)
    mStore <- readIORef (cfgIdentityStore cfg)
    relays <- readIORef (cfgRelayEntries cfg)
    case (Map.lookup sid peers, Map.lookup sid sessions, mStore) of
        (Just fpb, Just si, Just store) | maybe False (const True) (siTransport si) -> do
            contacts <- identityStoreContacts store
            let accepted = any (\c -> storedAccepted c && scFingerprint c == Fingerprint fpb) contacts
                inv = [ InvRelay (reHost e) (fromIntegral (rePort e)) (reKey e)
                      | e <- take invitationMaxRelays relays ]
            case encodeRelayNotice inv of
                Just notice | accepted -> do
                    sId <- localSenderId cfg
                    r <- sendOrQueue cfg sid sId si notice `catch` \(_ :: SomeException) -> pure SendUnavailable
                    logEvent cfg "relay.notice.sent"
                        [("session_id", show sid), ("relays", show (length inv))
                        , ("result", sendResultLabel r)]
                _ -> pure ()
        _ -> pure ()

-- | A relay notice from the contact of this session replaces the relays we
-- know it waits at, in the identity store and for this run.  Refused when
-- the session has no recorded, verified contact or the notice is
-- malformed; never shown as a message.
receiveRelayNotice :: AppConfig -> SessionId -> BS.ByteString -> IO ()
receiveRelayNotice cfg sid payload = do
    peers <- readIORef (cfgSessionPeers cfg)
    mStore <- readIORef (cfgIdentityStore cfg)
    case (Map.lookup sid peers, mStore, decodeRelayNotice payload) of
        (Just fpb, Just store, Just relays) -> do
            contacts <- identityStoreContacts store
            if any (\c -> storedAccepted c && scFingerprint c == Fingerprint fpb) contacts
                then do
                    r <- identityStoreSetContactRelays store (Fingerprint fpb) relays
                    modifyIORef' (cfgContactRelays cfg) (Map.insert fpb
                        [ RelayEntry (irHost x) (fromIntegral (irPort x)) (irKey x) | x <- relays ])
                    logEvent cfg "relay.notice.received"
                        [("session_id", show sid), ("relays", show (length relays))
                        , ("saved", either show (const "yes") r)]
                else logEvent cfg "relay.notice.refused" [("reason", "contact not accepted")]
        (_, _, Nothing) -> logEvent cfg "relay.notice.refused" [("reason", "malformed")]
        _ -> logEvent cfg "relay.notice.refused" [("reason", "no pinned contact")]

-- | Tell the contact of a pinned session that we have accepted it (MVP-S04;
-- 'UmbraVox.Protocol.ControlPayload.acceptNoticePayload').  Sent only in a
-- session pinned to an accepted contact: at every session start (so an
-- acceptance interrupted before the peer heard of it is reconciled at the
-- next session with the exact peer) and when the user accepts a request.
sendAcceptNotice :: AppConfig -> SessionId -> IO ()
sendAcceptNotice cfg sid = do
    peers <- readIORef (cfgSessionPeers cfg)
    sessions <- readIORef (cfgSessions cfg)
    mStore <- readIORef (cfgIdentityStore cfg)
    case (Map.lookup sid peers, Map.lookup sid sessions, mStore) of
        (Just fpb, Just si, Just store) | isJust (siTransport si) -> do
            contacts <- identityStoreContacts store
            secret <- toByteString (ikEd25519Secret (identityStoreIdentity store))
            issued <- deriveInvitationCapability secret (Fingerprint fpb)
            case (lookupContact (Fingerprint fpb) contacts, encodeAcceptNotice issued) of
                (Just c, Just notice) | storedAccepted c -> do
                    sId <- localSenderId cfg
                    r <- sendOrQueue cfg sid sId si notice
                        `catch` \(_ :: SomeException) -> pure SendUnavailable
                    logEvent cfg "relationship.accept.sent"
                        [("session_id", show sid), ("result", sendResultLabel r)]
                _ -> pure ()
        _ -> pure ()

-- | The peer of this session accepted us.  Our row for that exact pinned
-- identity becomes accepted only when it is pending, and only on a session
-- we dialed: our own consent is the request we sent.  A pinned session
-- with a pending row is always one we dialed (the listener admits only
-- accepted contacts, WF-04), and an inbound request is not pinned until
-- we accept it; a notice on a session that is still a request
-- ('cfgRequests') is refused explicitly as well.  A session with no
-- pinned identity, or whose identity is not stored or is blocked, changes
-- nothing; an accepted row stays as it is (idempotent).
receiveAcceptNotice :: AppConfig -> SessionId -> IORef [String] -> BS.ByteString -> IO ()
receiveAcceptNotice cfg sid histRef payload = do
    peers <- readIORef (cfgSessionPeers cfg)
    mStore <- readIORef (cfgIdentityStore cfg)
    isRequest <- Map.member sid <$> readIORef (cfgRequests cfg)
    case (Map.lookup sid peers, mStore, decodeAcceptNotice payload) of
        (_, _, Nothing) -> logEvent cfg "relationship.accept.refused" [("reason", "malformed")]
        _ | isRequest -> logEvent cfg "relationship.accept.refused" [("reason", "request session")]
        (Just fpb, Just store, Just cap) -> do
            contacts <- identityStoreContacts store
            case lookupContact (Fingerprint fpb) contacts of
                Just c | scState c == ContactPending -> do
                    r <- acceptPersistentContact cfg c
                    logEvent cfg "relationship.accept.received"
                        [("session_id", show sid), ("saved", either show (const "yes") r)]
                    case r of
                        Right () -> do
                            keepCapability cfg store sid (Fingerprint fpb) cap
                            modifyIORef' histRef
                                ("  [Your request was accepted: you are now contacts \
                                 \(UNVERIFIED until you compare fingerprints)]" :)
                            sendAcceptNotice cfg sid
                            sendRelayNotice cfg sid
                        Left _ -> pure ()
                Just c | scCapability c /= cap -> keepCapability cfg store sid (Fingerprint fpb) cap
                Just _ -> pure ()
                Nothing -> logEvent cfg "relationship.accept.refused" [("reason", "not stored")]
        _ -> logEvent cfg "relationship.accept.refused" [("reason", "no pinned contact")]

-- | Keep the capability an accepted contact issued us (MVP-S05: the
-- reciprocal discovery credential, exchanged only after both accepted).
keepCapability :: AppConfig -> IdentityStore -> SessionId -> Fingerprint -> BS.ByteString -> IO ()
keepCapability cfg store sid fp cap = do
    r <- identityStoreSetContactCapability store fp cap
    logEvent cfg "relationship.capability.received"
        [("session_id", show sid), ("saved", either show (const "yes") r)]

-- | Derive the 32-byte sender identity hash from the local identity key.
-- Returns all-zero bytes when no identity is loaded (loopback / test).
localSenderId :: AppConfig -> IO BS.ByteString
localSenderId cfg = do
    mIk <- readIORef (cfgIdentity cfg)
    case mIk of
        Nothing -> pure (BS.replicate 32 0)
        Just ik -> SHA256FFI.sha256 (ikEd25519Public ik)

-- | Send the current input buffer as a message.
sendCurrentMessage :: AppState -> IO ()
sendCurrentMessage st = do
    buf <- readIORef (asInputBuf st)
    unless (null buf) $ do
        let cfg = asConfig st
        sid' <- localSenderId cfg
        sessions <- readIORef (cfgSessions cfg)
        sel <- readIORef (asSelected st)
        let entries = Map.toList sessions
        case drop sel entries of
          [] -> composerBlock st >>= mapM_ (setStatusLocal st)
          ((sid, si) : _) -> do
            refusal <- sendRefusal st sid si buf
            if isJust refusal then mapM_ (setStatusLocal st) refusal
            else if isPfx "/file " buf then do
                let path = drop 6 buf
                exists <- doesFileExist path
                if exists then do
                    canonPath <- canonicalizePath path
                    homeDir   <- getHomeDirectory
                    cwd       <- canonicalizePath "."
                    let allowed = homeDir `isPrefixOf` canonPath
                                  || cwd   `isPrefixOf` canonPath
                    if not allowed
                        then setStatusLocal st "Access denied: file must be under home or working directory"
                        else do
                            contents <- BS.readFile canonPath
                            result <- sendOrQueue cfg sid sid' si (encodeFilePayload canonPath contents)
                            case result of
                                SendUnavailable ->
                                    setStatusLocal st ("Session offline; reconnect required for " ++ siPeerName si)
                                _ -> do
                                    when (result == SendQueued) $ setStatusLocal st
                                        ("Queued until " ++ siPeerName si ++ "'s first message")
                                    now <- timestamp
                                    modifyIORef' (siHistory si)
                                        (("["++now++"] You: [sent file "++canonPath++"]"):)
                                    logEvent cfg "message.send.file"
                                        [ ("session_id", show sid)
                                        , ("peer", siPeerName si)
                                        , ("path", canonPath)
                                        , ("bytes", show (BS.length contents))
                                        ]
                                    writeIORef (asInputBuf st) ""
                                    writeIORef (asInputCursor st) 0
                                    writeIORef (asChatScroll st) 0
                                    persistSent cfg sid si buf
                else setStatusLocal st "File not found"
            else sendText st sid sid' si buf

-- | Send the composed line to the selected session.
sendText :: AppState -> SessionId -> BS.ByteString -> SessionInfo -> String -> IO ()
sendText st sid sid' si buf = do
    let cfg = asConfig st
    result <- sendOrQueue cfg sid sid' si (encodeStringUtf8 buf)
    case result of
        SendUnavailable ->
            setStatusLocal st ("Session offline; reconnect required for " ++ siPeerName si)
        _ -> do
            when (result == SendQueued) $ setStatusLocal st
                ("Queued until " ++ siPeerName si ++ "'s first message")
            now <- timestamp
            modifyIORef' (siHistory si) (("["++now++"] You: "++buf):)
            logEvent cfg "message.send"
                [ ("session_id", show sid)
                , ("peer", siPeerName si)
                , ("bytes", show (length buf))
                ]
            writeIORef (asInputBuf st) ""
            writeIORef (asInputCursor st) 0
            writeIORef (asChatScroll st) 0
            persistSent cfg sid si buf

-- | Why this text is not sent, if it is not.
sendRefusal :: AppState -> SessionId -> SessionInfo -> String -> IO (Maybe String)
sendRefusal st sid si buf = do
    verified <- sessionPeerVerified (asConfig st) sid
    -- Owner decision 2026-12-18 (CONTACT-CARD.md W7): no file goes to an
    -- UNVERIFIED peer.
    if isPfx "/file " buf && isJust (siTransport si) && not verified
        then pure (Just "Files go only to verified contacts: compare fingerprints, then Verify")
        else composerBlock st

-- | Save a sent message where saving is on; the notes are never saved.
persistSent :: AppConfig -> SessionId -> SessionInfo -> String -> IO ()
persistSent cfg sid si buf = do
    status <- readIORef (siStatus si)
    unless (status == Local) $ persistMessageIfEnabled cfg sid "You" buf

-- | Add the Private Notes row, or select it.
addSecureNotes :: AppState -> IO ()
addSecureNotes st = do
    rows <- Map.elems <$> readIORef (cfgSessions (asConfig st))
    case [ i | (i, si) <- zip [0 ..] rows, siPeerName si == privateNotesName ] of
        (i : _) -> do
            writeIORef (asSelected st) i
            writeIORef (asFocus st) ChatPane
            writeIORef (asChatScroll st) 0
        [] -> addLoopbackSession (asConfig st) privateNotesName >> selectLastLocal st
    setStatusLocal st "Private Notes: for this run only, not saved"

-- | The one row of the notes (R19, REV-D3).
privateNotesName :: String
privateNotesName = "Private Notes (not saved)"

-- | Background receive loop for a remote transport.
recvLoopTUI
    :: AppConfig
    -> SessionId
    -> String
    -> AnyTransport
    -> IORef ChatSession
    -> MVar ()
    -> IORef [String]
    -> IO ()
recvLoopTUI cfg sid peerName t ref lock histRef = go `catch` handler where
    go = do
        lenBs <- anyRecv t 4
        if BS.length lenBs < 4
            then markDisconnected "transport.peer_disconnected" "  [Peer disconnected]"
            else do
                let !len = fromIntegral (getW32BE lenBs)
                payload <- anyRecv t len
                result <- withMVar lock $ \_ -> do
                    session <- readIORef ref
                    result <- recvChatMessage session Nothing payload
                    case result of
                        Left _ratchetErr             -> pure Nothing
                        Right Nothing                -> pure Nothing
                        Right (Just (session', _sid, plaintext)) -> do
                            writeIORef ref session'
                            pure (Just plaintext)
                case result of
                    Nothing -> modifyIORef' histRef ("  [Decryption failed]":) >> go
                    Just plaintext | isControlPayload plaintext -> do
                        if isRelayNotice plaintext
                            then receiveRelayNotice cfg sid plaintext
                            else if isAcceptNotice plaintext
                            then receiveAcceptNotice cfg sid histRef plaintext
                            else unless (isSessionStart plaintext) $
                                logEvent cfg "session.control.unknown" [("session_id", show sid)]
                        flushPending cfg sid
                        go
                    Just plaintext -> do
                        now <- timestamp
                        let content = either (const "[invalid UTF-8 message]") id (payloadHistoryText plaintext)
                            line = "[" ++ now ++ "] Peer: " ++ content
                        pending <- Map.lookup sid <$> readIORef (cfgRequests cfg)
                        maybe (receivedLine cfg sid peerName histRef line content (BS.length plaintext))
                              (\r -> holdRequestMessage cfg sid r line) pending
                        go
    handler :: SomeException -> IO ()
    handler _ = markDisconnected "transport.connection_lost" "  [Connection lost]"

    markDisconnected :: String -> String -> IO ()
    markDisconnected eventName banner = do
        markSessionOffline cfg sid
        -- A request whose peer left is gone.
        atomicModifyIORef' (cfgRequests cfg) (\m -> (Map.delete sid m, ()))
        logEvent cfg eventName
            [ ("session_id", show sid)
            , ("peer", peerName)
            ]
        modifyIORef' histRef (banner:)

-- | A message of a session in the list: shown, logged, persisted when
-- enabled, and the responder's queue flushed.
receivedLine :: AppConfig -> SessionId -> String -> IORef [String] -> String -> String -> Int -> IO ()
receivedLine cfg sid peerName histRef line content bytes = do
    modifyIORef' histRef (line :)
    logEvent cfg "message.recv"
        [ ("session_id", show sid)
        , ("peer", peerName)
        , ("bytes", show bytes)
        ]
    persistMessageIfEnabled cfg sid peerName content
    flushPending cfg sid

-- Internal helpers (duplicated to avoid circular imports) -----------------

persistMessageIfEnabled :: AppConfig -> SessionId -> String -> String -> IO ()
persistMessageIfEnabled cfg sid sender content = do
    autoSave <- readIORef (cfgAutoSaveMessages cfg)
    when autoSave $ do
        mDb <- readIORef (cfgAnthonyDB cfg)
        case mDb of
            Just db -> (do
                t <- round <$> getPOSIXTime
                saveMessage db sid sender content t
                logEvent cfg "persistence.message_saved"
                    [ ("session_id", show sid)
                    , ("sender", sender)
                    , ("bytes", show (length content))
                    ]
                ) `catch` (\(_ :: SomeException) -> pure ())
            Nothing -> pure ()

setStatusLocal :: AppState -> String -> IO ()
setStatusLocal st msg = writeIORef (asStatusMsg st) msg

selectLastLocal :: AppState -> IO ()
selectLastLocal st = do
    n <- Map.size <$> readIORef (cfgSessions (asConfig st))
    writeIORef (asSelected st) (max 0 (n-1))
    writeIORef (asFocus st) ChatPane
    writeIORef (asChatScroll st) 0

markSessionOffline :: AppConfig -> SessionId -> IO ()
markSessionOffline cfg sid = do
    sessions <- readIORef (cfgSessions cfg)
    case Map.lookup sid sessions of
        Nothing -> pure ()
        Just si -> do
            writeIORef (siStatus si) Offline
            let si' = si { siTransport = Nothing, siRecvTid = Nothing }
            writeIORef (cfgSessions cfg) (Map.insert sid si' sessions)

encodeFilePayload :: FilePath -> BS.ByteString -> BS.ByteString
encodeFilePayload path contents = encodeStringUtf8 ("/file:" ++ path ++ ":") <> contents

payloadHistoryText :: BS.ByteString -> Either String String
payloadHistoryText payload
    | filePrefix `BS.isPrefixOf` payload =
        case BS.break (== fileSep) (BS.drop (BS.length filePrefix) payload) of
            (pathBs, rest) ->
                case BS.uncons rest of
                    Just (_, contents) -> do
                        path <- decodeUtf8String pathBs
                        pure ("[received file " ++ path ++ " (" ++ show (BS.length contents) ++ " bytes)]")
                    Nothing -> decodeUtf8String payload
    | otherwise = decodeUtf8String payload
  where
    filePrefix = encodeStringUtf8 "/file:"
    fileSep :: Word8
    fileSep = 58
