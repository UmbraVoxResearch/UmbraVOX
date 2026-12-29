-- SPDX-License-Identifier: Apache-2.0
module UmbraVox.TUI.Actions.Session
    ( addSession, addSessionFor, addSessionSince, addRequestSession, addRequestSince, sendRelayNotice
    , sendAcceptNotice, sendCardName
    , adoptLabel
    , addLoopbackSession, recvLoopTUI
    , directDialAllowed, refuseDirectInPenumbra
    , withDirectDial, abortDirectDials, DirectDialAborted(..)
      -- ^ 'abortDirectDials' and 'DirectDialAborted' live in
      -- "UmbraVox.App.Shutdown" since WF-09 (re-exported here).
    , sendToSession, sendCurrentMessage, startAcks
    , SendResult(..), sendOrQueue, localSenderId
    , addSecureNotes
    ) where

import UmbraVox.App.SessionTrust (quotedName, sessionShownName)
import Control.Concurrent (forkIO, killThread, myThreadId, threadDelay)
import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, withMVar)
import Control.Exception (IOException, bracket_, catch, onException, SomeException, throwIO, try)
import Control.Monad (forM_, void, when, unless)
import qualified Data.ByteString as BS
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word64)
import Data.List (isPrefixOf)
import Data.Maybe (fromMaybe, isJust, isNothing)
import UmbraVox.App.Defaults (maxFrameSize, maxHeldPerRequest, maxPendingRequests)
import UmbraVox.Identity.LiveCards (cardQueueFull)
import UmbraVox.Chat.Wire (headerSize, innerSize, tagSize)
import UmbraVox.App.Relays (offCallerIfLookup, pairRelays)
import UmbraVox.App.RuntimeLog (logEvent)
import UmbraVox.App.KnockKeys (isBlockedFingerprint)
import UmbraVox.App.Shutdown
    ( DirectDialAborted(..), StaleWork(..), abortDirectDials, lockedRefused, lockedSince, networkEpoch, refuseStale
    , registerSession )
import UmbraVox.Chat.OutboundQueue (newQueue, maxQueueDepth, maxMessageAge)
import UmbraVox.TUI.Composer (rowBlock)
import UmbraVox.TUI.Draft (selectSession, syncComposer)
import UmbraVox.TUI.Types
import UmbraVox.TUI.Render (isPfx)
import UmbraVox.Chat.Session
    (ChatSession(..), initChatSession, sendChatMessage, recvChatMessage, wipeChatSession)
import UmbraVox.Crypto.Random (randomBytes)
import qualified UmbraVox.Crypto.Generated.FFI.SHA256 as SHA256FFI
import UmbraVox.Crypto.Signal.X3DH (IdentityKey(..))
import UmbraVox.Network.TransportClass
    (AnyTransport, anyClose, anyInfo, anySend, anyRecv, anyShutdown)
import UmbraVox.Protocol.CBOR (encodeMessage)
import UmbraVox.Protocol.ControlPayload
    ( decodeAcceptNotice, decodeRelayNotice, encodeAcceptNotice, encodeRelayNotice, isAcceptNotice
    , isControlPayload, isRelayNotice, isSessionStart, sessionStartPayload
    , decodeDeliveryAck, encodeDeliveryAck, isDeliveryAck, decodeNameNotice, encodeNameNotice, isNameNotice
    , isKeepAlivePing, isKeepAlivePong, keepAlivePongPayload )
import GHC.Clock (getMonotonicTimeNSec)
import UmbraVox.App.Delivery
import UmbraVox.App.TitleChats (noteArrival)
import UmbraVox.App.KeepSession (isKept, noteHeard, noteSession, sessionLost)
import UmbraVox.App.Startup (acceptPersistentContact, adoptContactName, nudgeRelayRuntime)
import qualified UmbraVox.Chat.Contacts as Contacts
import UmbraVox.Chat.Contacts (contactState)
import UmbraVox.Crypto.Signal.DoubleRatchet (RatchetError(..), RatchetState(..))
import UmbraVox.Identity.Pin
    (Fingerprint(..), InvRelay(..), deriveInvitationCapability, invitationMaxRelays, sanitizeDisplayName)
import qualified UmbraVox.Identity.Pin as Pin
import UmbraVox.Crypto.SecureBytes (toByteString)
import UmbraVox.Identity.Store
    ( ContactState(..), IdentityStore, StoredContact(..), identityStoreContacts, identityStoreSetContactRelays
    , identityStoreIdentity, identityStoreSetContactCapability, lookupContact, storedAccepted
    , NameRefusal(..), StoreError )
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
    g <- networkEpoch cfg
    addSessionSince g cfg t session peerName mFp

-- | 'addSessionFor' for a connection that began under lock generation @g@:
-- after a lock or an identity reset since then it registers nothing.
addSessionSince :: Int -> AppConfig -> AnyTransport -> ChatSession -> String -> Maybe BS.ByteString
                -> IO SessionId
addSessionSince g cfg t session peerName mFp = do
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
    mapM_ (\fp -> atomicModifyIORef' (cfgSessionPeers cfg) (\m -> (Map.insertWith (\_ old -> old) sid fp m, ()))) mFp
    ref <- newIORef session; histRef <- newIORef []; stRef <- newIORef Online
    lock <- newMVar ()
    tracker <- newTracker False
    tid <- forkIO (recvLoopTUI cfg sid peerName t ref lock histRef tracker)
    oq <- newQueue maxQueueDepth maxMessageAge
    let si = SessionInfo (Just t) (RatchetCrypto ref) lock (Just tid) peerName histRef stRef oq tracker
    registered <- registerSession cfg g sid si
    unless registered $ do
        taken <- Map.member sid <$> readIORef (cfgSessions cfg)
        unless taken $ atomicModifyIORef' (cfgSessionPeers cfg) (\p -> (Map.delete sid p, ()))
        killThread tid
        anyClose t `catch` \(_ :: SomeException) -> pure ()
        stale <- lockedSince cfg g
        logEvent cfg "session.refused" [("reason", if stale then "lock or reset" else "session number in use")]
        locked <- readIORef (cfgLocked cfg)
        if stale && not locked then throwIO StaleWork else throwIO (userError lockedRefused)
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
    logEvent cfg "session.established.remote"
        [ ("session_id", show sid)
        , ("peer", peerName)
        ]
    -- The initiator (it knows the responder's ratchet key and has sent
    -- nothing) gives the responder its sending chain at once.
    let rs = csRatchet session
        initiator = rsDHRecv rs /= Nothing && rsSendN rs == 0 && rsRecvN rs == 0
    noteSession cfg sid initiator
    when initiator $ do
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
    g <- networkEpoch cfg
    addRequestSince g cfg t session peerName mkRequest

-- | 'addRequestSession' for a connection that began under generation @g@.
addRequestSince :: Int -> AppConfig -> AnyTransport -> ChatSession -> String -> (SessionInfo -> PendingRequest)
                -> IO SessionId
addRequestSince g cfg t session peerName mkRequest = do
    refuseDirectInPenumbra cfg t peerName
    sid <- atomicModifyIORef' (cfgNextId cfg) (\n -> (n + 1, n))
    ref <- newIORef session; histRef <- newIORef []; stRef <- newIORef Online
    lock <- newMVar ()
    oq <- newQueue maxQueueDepth maxMessageAge
    tracker <- newTracker True
    let si = SessionInfo (Just t) (RatchetCrypto ref) lock Nothing peerName histRef stRef oq tracker
    let refuse reason why = do
            anyClose t `catch` \(_ :: SomeException) -> pure ()
            logEvent cfg "request.refused" [("reason", reason)]
            throwIO (userError why)
    refusal <- atomicModifyIORef' (cfgRequests cfg) (admitRequest sid (mkRequest si))
    mapM_ (uncurry refuse) refusal
    -- A lock since the start: its closing of the requests may have run already.
    stale <- lockedSince cfg g
    when stale $ do
        atomicModifyIORef' (cfgRequests cfg) (\m -> (Map.delete sid m, ()))
        refuse "locked" lockedRefused
    tid <- forkIO (recvLoopTUI cfg sid peerName t ref lock histRef tracker)
    atomicModifyIORef' (cfgRequests cfg) $ \m ->
        (Map.adjust (\r -> r { prSession = (prSession r) { siRecvTid = Just tid } }) sid m, ())
    logEvent cfg "request.pending" [("session_id", show sid)]
    pure sid

-- | Check and insert a request in one step: one per identity, at most
-- 'maxPendingRequests' in all and a card's share of them
-- ('UmbraVox.Identity.LiveCards.cardWaitingMax'), and none replaced.  'Just'
-- the reason when refused.
admitRequest :: SessionId -> PendingRequest -> Map.Map SessionId PendingRequest
             -> (Map.Map SessionId PendingRequest, Maybe (String, String))
admitRequest sid r m
    | any ((== prX25519 r) . prX25519) (Map.elems m) =
        (m, Just ("pending", "Refused a contact request (one already waits)"))
    | cardQueueFull (prCard r) (map prCard (Map.elems m)) =
        (m, Just ("limit", "too many contact requests pending with one card"))
    | Map.size m >= maxPendingRequests =
        (m, Just ("limit", "too many contact requests pending (" ++ show maxPendingRequests ++ ")"))
    | Map.member sid m = (m, Just ("number", "Refused a contact request (session number in use)"))
    | otherwise = (Map.insert sid r m, Nothing)

-- | A message of a pending request: held in its history, not shown,
-- persisted or answered; beyond 'maxHeldPerRequest' it is dropped.
holdRequestMessage :: AppConfig -> SessionId -> PendingRequest -> HistoryEntry -> IO Bool
holdRequestMessage cfg sid r line = do
    held <- atomicModifyIORef' (siHistory (prSession r)) $ \es ->
        if length es >= maxHeldPerRequest then (es, False) else (line : es, True)
    unless held $ logEvent cfg "request.held_dropped" [("session_id", show sid)]
    pure held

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
sendOrQueue cfg sid sId si = sendOrQueueAs Nothing cfg sid sId si

-- | 'sendOrQueue' for a message whose delivery is tracked under this number.
sendOrQueueAs :: Maybe Int -> AppConfig -> SessionId -> BS.ByteString -> SessionInfo -> BS.ByteString
              -> IO SendResult
sendOrQueueAs number cfg sid sId si msg = do
    qv <- sessionQueue cfg sid
    modifyMVar qv $ \q ->
        if not (null q)
            -- Behind what already waits, so nothing is overtaken.
            then pure (enqueue q)
            else do
                r <- sendToSessionWith number sId si msg
                case r of
                    Left NoSendingChain -> pure (enqueue q)
                    Left _ -> pure (q, SendUnavailable)
                    Right res -> pure (q, res)
  where
    enqueue q
        | length q >= maxPendingBeforeStart = (q, SendUnavailable)
        | otherwise = (q ++ [(number, msg)], SendQueued)

-- | This session's queue, made on first use.
sessionQueue :: AppConfig -> SessionId -> IO (MVar [(Maybe Int, BS.ByteString)])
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
                    go (x@(number, m) : rest) = do
                        r <- sendToSessionWith number sId si m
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
    g <- networkEpoch cfg
    secret <- randomBytes 32; dhSec <- randomBytes 32; peerPub <- randomBytes 32
    -- Random keys are never all-zero, so initChatSession cannot return Nothing here.
    mSession <- initChatSession secret BS.empty dhSec peerPub
    let session = case mSession of
                      Just s  -> s
                      Nothing -> error "addLoopbackSession: ratchet init with random keys returned Nothing (impossible)"
    ref <- newIORef session; histRef <- newIORef []; stRef <- newIORef Local
    lock <- newMVar ()
    oq <- newQueue maxQueueDepth maxMessageAge
    tracker <- newTracker False
    let si = SessionInfo Nothing (RatchetCrypto ref) lock Nothing label histRef stRef oq tracker
    -- A number in use is skipped, never taken over: a note must not land in
    -- another conversation.  After a lock nothing is registered.
    let claim = do
            sid <- atomicModifyIORef' (cfgNextId cfg) (\n -> (n + 1, n))
            added <- registerSession cfg g sid si
            stale <- lockedSince cfg g
            if added || stale then pure sid else claim
    sid <- claim
    logEvent cfg "session.established.local"
        [ ("session_id", show sid)
        , ("peer", label)
        ]
    pure sid

-- | Send a bytestring to a session (remote or loopback).
-- The 32-byte @sId@ (identity key hash) is prepended inside the
-- encrypted payload per M23.1.1d.
sendToSession :: BS.ByteString -> SessionInfo -> BS.ByteString -> IO SendResult
sendToSession sId si msg = either (const SendUnavailable) id <$> sendToSessionWith Nothing sId si msg

-- | 'sendToSession' reporting the ratchet's refusal.
sendToSessionWith :: Maybe Int -> BS.ByteString -> SessionInfo -> BS.ByteString
                  -> IO (Either RatchetError SendResult)
sendToSessionWith number sId si msg = case siCrypto si of
    BridgeCrypto _bs -> pure (Right SendUnavailable)
    RatchetCrypto ref ->
      -- The write lock keeps frames in ratchet order; the session lock,
      -- which the receiver also takes, is not held while the socket blocks.
      -- Encrypting and writing are one step: the other side counts the
      -- post-quantum pieces, so a frame that is not written ends the session.
      withMVar (trWrite (siDelivery si)) $ \_ ->
        sendFrame ref `onException` mapM_ (abandon ref) (siTransport si)
  where
    sendFrame ref = do
        sendResult <- encryptForSend ref sId si msg
        case sendResult of
          Nothing -> Right <$> maybe (pure SendUnavailable) notSent number
          Just (Left ratchetErr) -> do
            when (exchangeEnded ratchetErr) $ mapM_ (abandon ref) (siTransport si)
            pure (Left ratchetErr)
          Just (Right wire) -> Right <$> do
            case siTransport si of
              Just t  -> writeTracked ref t wire
              -- A local row: nothing reads the frame.
              Nothing -> withMVar (siSessionLock si) $ \_ -> do
                status <- readIORef (siStatus si)
                over <- ended (siDelivery si)
                pure $ case status of
                  Local | not over -> SendStoredLocal
                  _ -> SendUnavailable
    exchangeEnded err = case err of
        ExchangeRefused _ -> True
        _ -> False
    -- Wipe, then wake the receive loop, which takes the session down and
    -- dials again.
    abandon ref t = do
        withMVar (siSessionLock si) $ \_ -> wipeChatSession =<< readIORef ref
        anyShutdown t `catch` \(_ :: SomeException) -> pure ()
    -- Registered as waiting before the frame is written.  A session that
    -- is over gets no frame.
    writeTracked ref t wire = case number of
        Nothing -> anySend t (encodeMessage wire) >> pure SendDelivered
        Just n -> do
            mid <- messageId wire
            when (confirmable msg) (getMonotonicTimeNSec >>= noteSent (siDelivery si))
            register (siDelivery si) mid n >>= maybe (notSent n) (writeNumbered ref t wire n)
    notSent n = setState (siHistory si) [n] NotSent >> pure SendUnavailable
    -- A failed write cannot tell what left: delivery unknown.
    writeNumbered ref t wire n old = do
        setState (siHistory si) old DeliveryUnknown
        written <- try (anySend t (encodeMessage wire))
        case written of
            Right () -> markSent (siDelivery si) (siHistory si) n
            Left (_ :: IOException) -> do
                setState (siHistory si) [n] DeliveryUnknown
                abandon ref t
        pure SendDelivered

-- | The next frame of this session, under its lock.  'Nothing' when the
-- session is over: it uses no key, its ratchet may be zeroed ('wipeSession',
-- which holds the same lock).
encryptForSend :: IORef ChatSession -> BS.ByteString -> SessionInfo -> BS.ByteString
               -> IO (Maybe (Either RatchetError BS.ByteString))
encryptForSend ref sId si msg = withMVar (siSessionLock si) $ \_ -> do
    over <- ended (siDelivery si)
    if over then pure Nothing else do
        session <- readIORef ref
        wallNow <- floor <$> getPOSIXTime :: IO Word64
        r <- sendChatMessage session sId msg wallNow
        mapM_ (writeIORef ref . fst) r
        pure (Just (snd <$> r))

-- | Tell the contact of a pinned session which relays we wait at (our
-- configured relays; T04 item 5B).  Only to an accepted contact (MVP-S06:
-- accepted, verified or not); a session without a recorded contact gets
-- nothing.  Errors are logged.
sendRelayNotice :: AppConfig -> SessionId -> IO ()
sendRelayNotice cfg sid = offCallerIfLookup cfg (relayNoticeNow cfg sid)

relayNoticeNow :: AppConfig -> SessionId -> IO ()
relayNoticeNow cfg sid = do
    peers <- readIORef (cfgSessionPeers cfg)
    sessions <- readIORef (cfgSessions cfg)
    mStore <- readIORef (cfgIdentityStore cfg)
    relays <- pairRelays cfg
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
                    let learned = [ RelayEntry (irHost x) (fromIntegral (irPort x)) (irKey x) | x <- relays ]
                    atomicModifyIORef' (cfgContactRelays cfg) (\m -> (Map.insert fpb learned m, ()))
                    logEvent cfg "relay.notice.received"
                        [("session_id", show sid), ("relays", show (length relays))
                        , ("saved", either show (const "yes") r)]
                else logEvent cfg "relay.notice.refused" [("reason", "contact not accepted")]
        (_, _, Nothing) -> logEvent cfg "relay.notice.refused" [("reason", "malformed")]
        _ -> logEvent cfg "relay.notice.refused" [("reason", "no pinned contact")]

-- | Send our display name in a session (L22-22); nothing without one.
sendNameNotice :: AppConfig -> SessionId -> SessionInfo -> IO ()
sendNameNotice cfg sid si = do
    own <- readIORef (cfgDisplayName cfg)
    forM_ (sanitizeDisplayName own >>= encodeNameNotice) $ \notice -> do
        sId <- localSenderId cfg
        r <- sendOrQueue cfg sid sId si notice `catch` \(_ :: SomeException) -> pure SendUnavailable
        logEvent cfg "name.sent" [("session_id", show sid), ("result", sendResultLabel r)]

-- | Our name goes with a request made with a contact card (L22-22): only
-- while the peer's row is pending and holds the card's token.  A request
-- from Find Nearby or to a typed address has none and carries no name.
sendCardName :: AppConfig -> SessionId -> IO ()
sendCardName cfg sid = do
    peers <- readIORef (cfgSessionPeers cfg)
    sessions <- readIORef (cfgSessions cfg)
    mStore <- readIORef (cfgIdentityStore cfg)
    case (Map.lookup sid peers, Map.lookup sid sessions, mStore) of
        (Just fpb, Just si, Just store) | isJust (siTransport si) -> do
            row <- lookupContact (Fingerprint fpb) <$> identityStoreContacts store
            let byCard c = scState c == ContactPending && not (BS.null (scCardToken c))
            when (maybe False byCard row) (sendNameNotice cfg sid si)
        _ -> pure ()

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
                    -- After it: their row is accepted when the name arrives.
                    sendNameNotice cfg sid si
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
receiveAcceptNotice :: AppConfig -> SessionId -> IORef [HistoryEntry] -> BS.ByteString -> IO ()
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
                            _ <- confirmContact cfg store sid histRef (Fingerprint fpb) cap
                            addHistory histRef
                                [ noteEntry "  [Your request was accepted: you are now contacts \
                                           \(UNVERIFIED until you compare fingerprints)]" ]
                            sendAcceptNotice cfg sid
                            sendRelayNotice cfg sid
                        Left e -> addHistory histRef
                            [ noteEntry ("  [Their acceptance could not be saved: " ++ show e ++ "]") ]
                Just c | scCapability c /= cap -> do
                    saved <- confirmContact cfg store sid histRef (Fingerprint fpb) cap
                    when (saved && BS.null (scCapability c)) $ addHistory histRef
                        [ noteEntry "  [Confirmed by their app: you are now contacts \
                                    \(UNVERIFIED until you compare fingerprints)]" ]
                Just _ -> pure ()
                Nothing -> logEvent cfg "relationship.accept.refused" [("reason", "not stored")]
        _ -> logEvent cfg "relationship.accept.refused" [("reason", "no pinned contact")]

-- | Keep the capability an accepted contact issued us (MVP-S05: the
-- reciprocal discovery credential, exchanged only after both accepted).
-- It also confirms the contact (L22-21): 'False', and said, when it cannot
-- be saved.
confirmContact :: AppConfig -> IdentityStore -> SessionId -> IORef [HistoryEntry] -> Fingerprint
               -> BS.ByteString -> IO Bool
confirmContact cfg store sid histRef fp cap = do
    r <- identityStoreSetContactCapability store fp cap
    -- A used card kept for this contact has its slot given up now.
    nudgeRelayRuntime cfg
    logEvent cfg "relationship.capability.received"
        [("session_id", show sid), ("saved", either show (const "yes") r)]
    case r of
        Right () -> pure True
        Left e -> do
            addHistory histRef
                [ noteEntry ("  [Their confirmation could not be saved: " ++ show e ++ "]") ]
            pure False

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
    -- The recipient is decided once, with the draft that is shown.
    row <- syncComposer st
    buf <- readIORef (asInputBuf st)
    unless (null buf) $ do
        let cfg = asConfig st
        sid' <- localSenderId cfg
        case row of
          Nothing -> rowBlock st row >>= mapM_ (setStatusLocal st)
          Just (sid, si)
            -- A file line holds a local path; no file is sent (attachments
            -- are outside the MVP), so the line never leaves as text either.
            | isPfx "/file " buf || isPfx "/file:" buf -> setStatusLocal st "UmbraVOX sends no files: nothing was sent"
            | otherwise -> do
                refusal <- rowBlock st (Just (sid, si))
                maybe (sendText st sid sid' si buf) (setStatusLocal st) refusal

-- | Send the composed line to the selected session.
sendText :: AppState -> SessionId -> BS.ByteString -> SessionInfo -> String -> IO ()
sendText st sid sid' si buf = do
    status <- readIORef (siStatus si)
    now <- timestamp
    -- A remote message is in the history before it is sent, so that an
    -- acknowledgement that comes at once finds it.
    number <- if status /= Local && isRatchet (siCrypto si)
        then Just <$> nextNumber (siDelivery si)
        else pure Nothing
    if isJust number && chatFrameBytes (BS.length (encodeStringUtf8 buf)) > maxChatFrameBytes
        then setStatusLocal st "Not sent: the message is too long. Your text is still in the box."
        else sendEntry st sid sid' si number now buf

-- | Put the text into the history and send it.
sendEntry :: AppState -> SessionId -> BS.ByteString -> SessionInfo -> Maybe Int -> String -> String -> IO ()
sendEntry st sid sid' si number now buf = do
    let cfg = asConfig st
    let entry = (ownEntry now buf) { heState = Waiting <$ number, heSeq = number }
        add = atomicModifyIORef' (siHistory si) (\es -> (entry : es, ()))
    forM_ number (const add)
    sent <- sendOrQueueAs number cfg sid sid' si (encodeStringUtf8 buf)
    over <- ended (siDelivery si)
    -- Queued for a session that is over: it never leaves.
    let result = if over && sent == SendQueued then SendUnavailable else sent
    who <- fromMaybe (siPeerName si) <$> sessionShownName cfg sid
    case result of
        SendUnavailable -> do
            forM_ number $ \n -> atomicModifyIORef' (siHistory si) (\es -> (filter ((/= Just n) . heSeq) es, ()))
            setStatusLocal st ("Not sent: " ++ who ++ " is not connected. Your text is still in the box.")
        _ -> do
            when (result == SendQueued) $ setStatusLocal st
                ("Queued until " ++ who ++ "'s first message")
            when (isNothing number) add
            logEvent cfg "message.send"
                [ ("session_id", show sid)
                , ("peer", siPeerName si)
                , ("bytes", show (length buf))
                ]
            writeIORef (asInputBuf st) ""
            writeIORef (asInputCursor st) 0
            writeIORef (asChatScroll st) 0
            persistSent cfg sid si buf

isRatchet :: SessionCrypto -> Bool
isRatchet (RatchetCrypto _) = True
isRatchet _ = False

-- | Save a sent message where saving is on; the notes are never saved.
persistSent :: AppConfig -> SessionId -> SessionInfo -> String -> IO ()
persistSent cfg sid si buf = do
    status <- readIORef (siStatus si)
    unless (status == Local) $ persistMessageIfEnabled cfg sid "You" buf

-- | Add the Private Notes row, or select it.
addSecureNotes :: AppState -> IO ()
addSecureNotes st = do
    rows <- Map.toList <$> readIORef (cfgSessions (asConfig st))
    sid <- case [ k | (k, si) <- rows, siPeerName si == privateNotesName ] of
        (k : _) -> pure k
        [] -> addLoopbackSession (asConfig st) privateNotesName
    selectSession st sid
    writeIORef (asFocus st) ChatPane
    setStatusLocal st "NOT SAVED: Private Notes last this run only"

-- | The one row of the notes (R19, REV-D3).
privateNotesName :: String
privateNotesName = "Private Notes (not saved)"

-- | The largest chat frame sent or read, as for the Noise transport.
maxChatFrameBytes :: Int
maxChatFrameBytes = fromIntegral maxFrameSize

-- | The length a peer declares, if it is one we read.
frameLength :: BS.ByteString -> Maybe Int
frameLength prefix
    | len == 0 || len > maxChatFrameBytes = Nothing
    | otherwise = Just len
  where
    len = fromIntegral (getW32BE prefix)

-- | The frame a text of this many bytes is sent as.
chatFrameBytes :: Int -> Int
chatFrameBytes n = headerSize + innerSize n + tagSize

-- | Background receive loop for a remote transport.
recvLoopTUI
    :: AppConfig
    -> SessionId
    -> String
    -> AnyTransport
    -> IORef ChatSession
    -> MVar ()
    -> IORef [HistoryEntry]
    -> Tracker
    -> IO ()
recvLoopTUI cfg sid peerName t ref lock histRef tracker = do
    names <- newIORef (NameSeen False False)
    go names `catch` handler
  where
    go names = do
        lenBs <- anyRecv t 4
        if BS.length lenBs < 4
            then peerGone
            else do
                -- The length is the peer's: checked before anything is read.
                maybe refuseFrame (receive names) (frameLength lenBs)
    receive names len = do
                payload <- anyRecv t len
                -- Cut off in the middle of a frame: not a bad frame.
                if BS.length payload < len then peerGone >> dropSession else taken names payload
    taken names payload = do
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
                    -- A frame not taken ends the session: the post-quantum
                    -- exchange cannot go on past it.
                    Nothing -> do
                        addHistory histRef [noteEntry "  [Decryption failed]"]
                        markDisconnected True "transport.frame_refused" "  [Connection closed]"
                        dropSession
                    Just plaintext | isControlPayload plaintext -> do
                        heard tracker
                        noteHeard cfg sid
                        receiveControl cfg sid histRef tracker names plaintext
                        flushPending cfg sid
                        go names
                    Just plaintext -> do
                        heard tracker
                        noteHeard cfg sid
                        now <- timestamp
                        let content = either (const "[invalid UTF-8 message]") id (payloadHistoryText plaintext)
                            line = peerEntry now content
                        pending <- Map.lookup sid <$> readIORef (cfgRequests cfg)
                        shown <- maybe
                            (receivedLine cfg sid peerName histRef line content (BS.length plaintext) >> pure True)
                            (\r -> holdRequestMessage cfg sid r line) pending
                        when (shown && confirmable plaintext) $ do
                            mid <- messageId payload
                            noteReceived tracker mid >>= (`when` startAcks cfg sid tracker)
                        go names
    handler :: SomeException -> IO ()
    handler _ = markDisconnected True "transport.connection_lost" "  [Connection lost]"

    peerGone = markDisconnected True "transport.peer_disconnected" "  [Peer disconnected]"

    dropSession = do
        withMVar lock $ \_ -> wipeChatSession =<< readIORef ref
        anyClose t `catch` \(_ :: SomeException) -> pure ()

    refuseFrame = do
        markDisconnected False "transport.frame_refused"
            "[Connection closed: the other side sent something this version does not accept]"
        dropSession

    markDisconnected :: Bool -> String -> String -> IO ()
    markDisconnected mayKeep eventName banner = do
        kept <- sessionOver cfg sid mayKeep
        -- A request whose peer left is gone.
        atomicModifyIORef' (cfgRequests cfg) (\m -> (Map.delete sid m, ()))
        logEvent cfg eventName
            [ ("session_id", show sid)
            , ("peer", peerName)
            ]
        if kept
            then anyClose t `catch` \(_ :: SomeException) -> pure ()
            else addHistory histRef [noteEntry banner]

-- | A control payload: never shown; an unknown one is logged and dropped.
receiveControl :: AppConfig -> SessionId -> IORef [HistoryEntry] -> Tracker -> IORef NameSeen
               -> BS.ByteString -> IO ()
receiveControl cfg sid histRef tracker names plaintext
    | isKeepAlivePing plaintext = answerKeepAlive cfg sid
    | isKeepAlivePong plaintext = pure ()
    | isNameNotice plaintext = receiveNameNotice cfg sid names plaintext
    | isRelayNotice plaintext = receiveRelayNotice cfg sid plaintext
    | isAcceptNotice plaintext = receiveAcceptNotice cfg sid histRef plaintext
    | isDeliveryAck plaintext = case decodeDeliveryAck plaintext of
        Nothing -> logEvent cfg "delivery.ack.refused" [("session_id", show sid)]
        Just ids -> acknowledged tracker ids >>= \ns -> setState histRef ns Delivered
    | otherwise = unless (isSessionStart plaintext) $
        logEvent cfg "session.control.unknown" [("session_id", show sid)]

-- | Mark a session whose reader ended as offline; 'True' when it ended and
-- is being brought back.  One taken from the list (offline, lock, Quit) has
-- no transport there; a removed or blocked contact 'sessionLost' refuses.
sessionOver :: AppConfig -> SessionId -> Bool -> IO Bool
sessionOver cfg sid mayKeep = do
    held <- maybe False (isJust . siTransport) . Map.lookup sid <$> readIORef (cfgSessions cfg)
    markSessionOffline cfg sid
    if mayKeep && held then sessionLost cfg sid else isKept cfg sid

-- | Answer a keepalive, in a session of the list only (a request gets
-- nothing), without holding up the reader.
answerKeepAlive :: AppConfig -> SessionId -> IO ()
answerKeepAlive cfg sid = do
    sessions <- readIORef (cfgSessions cfg)
    forM_ (Map.lookup sid sessions) $ \si -> void $ forkIO $ do
        sId <- localSenderId cfg
        void (sendToSession sId si keepAlivePongPayload) `catch` \(_ :: SomeException) -> pure ()

-- | What a session has already done about name notices, so that repeats
-- write no store and no log line.
data NameSeen = NameSeen
    { nsMalformed :: !Bool   -- ^ a malformed one was logged
    , nsSettled   :: !Bool   -- ^ the accepted contact's row was decided
    }

-- | A name notice (L22-22).  On a pending request the first name is kept
-- with the request; it is no held message.  On an accepted contact it is
-- taken only where the contact has none ('adoptContactName'), and the
-- status line says so: no screen showed it.  The name is never logged.
receiveNameNotice :: AppConfig -> SessionId -> IORef NameSeen -> BS.ByteString -> IO ()
receiveNameNotice cfg sid names payload = case decodeNameNotice payload of
    Nothing -> do
        first <- atomicModifyIORef' names (\s -> (s { nsMalformed = True }, not (nsMalformed s)))
        when first $ logEvent cfg "name.refused" [("session_id", show sid), ("reason", "malformed")]
    Just name -> do
        claimed <- atomicModifyIORef' (cfgRequests cfg) $ \m -> case Map.lookup sid m of
            Just r | isNothing (prClaimedName r) ->
                (Map.insert sid r { prClaimedName = Just name } m, Just True)
            Just _ -> (m, Just False)
            Nothing -> (m, Nothing)
        case claimed of
            Just fresh -> when fresh $ logEvent cfg "request.name.received" [("session_id", show sid)]
            Nothing -> settled <$> readIORef names >>= \done -> unless done (contactName name)
  where
    settled = nsSettled
    contactName name = do
        peers <- readIORef (cfgSessionPeers cfg)
        cl <- readIORef (cfgContacts cfg)
        forM_ (Fingerprint <$> Map.lookup sid peers) $ \fp ->
            when (maybe False ((== ContactAccepted) . contactState) (Contacts.lookupContact fp cl)) $ do
                atomicModifyIORef' names (\s -> (s { nsSettled = True }, ()))
                res <- adoptContactName cfg fp name
                logEvent cfg "contact.name" [("session_id", show sid), ("result", adoptLabel res)]
                when (res == Right Nothing) $ writeIORef (cfgNameNotice cfg)
                    (Just (Pin.shortFingerprint fp ++ " gave the name " ++ quotedName 64 name
                        ++ " (not checked)"))

-- | What the log says of 'adoptContactName': never the name.
adoptLabel :: Either StoreError (Maybe NameRefusal) -> String
adoptLabel r = case r of
    Right Nothing -> "stored"
    Right (Just NameNotAccepted) -> "not accepted"
    Right (Just NameHeld) -> "has a name"
    Right (Just (NameTaken _)) -> "clash"
    Left _ -> "not saved"

-- | The acknowledging thread of a session: after a random 0.2 to 1.0 s,
-- up to 'maxAckIds' ids at a time, until none is left.  A failed send
-- loses the ids of that batch only.
startAcks :: AppConfig -> SessionId -> Tracker -> IO ()
startAcks cfg sid tracker = void (forkIO loop)
  where
    loop = do
        r <- randomBytes 2
        let n = sum [ fromIntegral b * m | (b, m) <- zip (BS.unpack r) [256, 1] ] :: Int
        threadDelay (1000 * (200 + n `mod` 801))
        ids <- takeBatch tracker
        forM_ (encodeDeliveryAck ids) $ \ack -> do
            sessions <- readIORef (cfgSessions cfg)
            sId <- localSenderId cfg
            forM_ (Map.lookup sid sessions) $ \si ->
                -- Never to another session that has the number now.
                when (trState (siDelivery si) == trState tracker) $
                    void (sendToSessionWith Nothing sId si ack) `catch` \(_ :: SomeException) -> pure ()
        unless (null ids) loop

-- | A message of a session in the list: shown, logged, persisted when
-- enabled, and the responder's queue flushed.
receivedLine :: AppConfig -> SessionId -> String -> IORef [HistoryEntry] -> HistoryEntry -> String -> Int -> IO ()
receivedLine cfg sid peerName histRef line content bytes = do
    atomicModifyIORef' histRef (\es -> (line : es, ()))
    writeIORef (cfgArrived cfg) True
    noteArrival cfg sid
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

markSessionOffline :: AppConfig -> SessionId -> IO ()
markSessionOffline cfg sid = do
    sessions <- readIORef (cfgSessions cfg)
    forM_ (Map.lookup sid sessions) $ \si -> do
        writeIORef (siStatus si) Offline
        endDelivery si
        -- Only this entry, and only if it is still there.
        atomicModifyIORef' (cfgSessions cfg) $ \m ->
            (Map.adjust (\s -> s { siTransport = Nothing, siRecvTid = Nothing }) sid m, ())

-- | Whether the other side acknowledges this text: a placeholder, an
-- invalid or a blank one is not.
confirmable :: BS.ByteString -> Bool
confirmable plaintext = case payloadHistoryText plaintext of
    Right s -> ackable s && not (encodeStringUtf8 "/file:" `BS.isPrefixOf` plaintext)
    Left _ -> False

-- | The history text of a received payload.  A file payload (an older or
-- hostile peer) is one fixed line: nothing of its path or contents is shown,
-- logged or written.
payloadHistoryText :: BS.ByteString -> Either String String
payloadHistoryText payload
    | encodeStringUtf8 "/file:" `BS.isPrefixOf` payload = Right "[a file was sent; this version takes no files]"
    | otherwise = decodeUtf8String payload
