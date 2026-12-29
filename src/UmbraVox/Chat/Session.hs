-- SPDX-License-Identifier: Apache-2.0
-- | Chat session state: the Signal Double Ratchet with the sparse ML-KEM
-- ratchet beside it ("UmbraVox.Crypto.Signal.PQRatchet").
module UmbraVox.Chat.Session
  ( ChatSession(..)
  , initChatSession
  , initChatSessionBob
  , sendChatMessage
  , sendChatMessageWith
  , recvChatMessage
  , recvChatMessageWith
  , wipeChatSession
  ) where

import Data.ByteString (ByteString)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import Data.Word (Word32, Word64)

import UmbraVox.Chat.Wire (decodeWire, encodeWire, encodeInnerPayload, decodeInnerPayload)

import UmbraVox.Crypto.Random (freshRandomBytes)
import UmbraVox.Crypto.SecureBytes (zeroAndFree)
import UmbraVox.Crypto.Signal.DoubleRatchet
    ( RatchetError(..)
    , RatchetHeader(..)
    , RatchetState(..)
    , ratchetDecryptWith
    , ratchetEncryptWith
    , ratchetInitAlice
    , ratchetInitBob
    )
import UmbraVox.Crypto.Signal.PQRatchet
    ( PQRefusal(..)
    , PQRole(..)
    , PQState(..)
    , Random
    , initPQ
    , pqEpochKey
    , pqReceive
    , pqSend
    , splitSession
    , wipePQ
    )

import UmbraVox.Protocol.RouteToken
    ( RouteTokenState(..)
    , checkAndRotate
    , matchesRecvToken
    )

-- | An active chat session.
--
-- When @csRouteTokens@ is 'Just', hybrid token rotation is active:
-- the message counter is incremented after each send and tokens are
-- rotated when the counter or wall-clock threshold is reached.
data ChatSession = ChatSession
    { csRatchet     :: !RatchetState
    , csPQ          :: !PQState
    , csEnded       :: !(IORef Bool)  -- ^ set once, by 'wipeChatSession'
    , csRouteTokens :: !(Maybe RouteTokenState)
    }

newSession :: RatchetState -> PQState -> IO ChatSession
newSession ratchet pq = do
    ended <- newIORef False
    pure ChatSession { csRatchet = ratchet, csPQ = pq, csEnded = ended, csRouteTokens = Nothing }

-- | The session of the party that started the handshake, from the session
-- secret and the transcript hash.  'Nothing' if the initial DH output is
-- all-zero (low-order point).
initChatSession :: ByteString  -- ^ Session secret of the handshake (32 bytes)
                -> ByteString  -- ^ Handshake transcript hash
                -> ByteString  -- ^ Our DH secret key (32 bytes)
                -> ByteString  -- ^ Peer's DH public key (32 bytes)
                -> IO (Maybe ChatSession)
initChatSession secret transcript ourDHSecret peerDHPub = do
    (rootDR, pr0, k0) <- splitSession secret transcript
    mSt <- ratchetInitAlice rootDR peerDHPub ourDHSecret
    traverse (\st -> newSession st (initPQ FirstMaker pr0 k0)) mSt

-- | The session of the responder.  Its chains are filled when the
-- initiator's first message arrives.
initChatSessionBob :: ByteString  -- ^ Session secret of the handshake (32 bytes)
                   -> ByteString  -- ^ Handshake transcript hash
                   -> ByteString  -- ^ Our signed prekey secret (32 bytes)
                   -> IO ChatSession
initChatSessionBob secret transcript spkSecret = do
    (rootDR, pr0, k0) <- splitSession secret transcript
    st <- ratchetInitBob rootDR spkSecret
    newSession st (initPQ FirstAnswerer pr0 k0)

-- | Zero every key of the session.  It sends and receives nothing
-- afterwards.
wipeChatSession :: ChatSession -> IO ()
wipeChatSession session = do
    writeIORef (csEnded session) True
    wipeRatchet (csRatchet session)
    wipePQ (csPQ session)

wipeRatchet :: RatchetState -> IO ()
wipeRatchet rs = do
    zeroAndFree (fst (rsDHSend rs))
    zeroAndFree (rsRootKey rs)
    zeroAndFree (rsSendChain rs)
    zeroAndFree (rsRecvChain rs)
    mapM_ (\(mk, ck, _, _) -> zeroAndFree mk >> zeroAndFree ck) (Map.elems (rsSkippedKeys rs))

-- | A refusal by the post-quantum exchange ends the session.
refuse :: ChatSession -> PQRefusal -> IO (Either RatchetError a)
refuse session why = do
    wipeChatSession session
    pure (Left (ExchangeRefused (show why)))

-- | Encrypt a chat message.  The sender's 32-byte identity hash and the
-- post-quantum field go inside the encrypted payload.
--
-- The returned frame MUST be written to the peer, in the order of the
-- calls; a frame that is not written ends the session.
sendChatMessage :: ChatSession
                -> ByteString  -- ^ 32-byte sender identity hash
                -> ByteString  -- ^ application plaintext
                -> Word64      -- ^ current wall-clock seconds (monotonic)
                -> IO (Either RatchetError (ChatSession, ByteString))
sendChatMessage = sendChatMessageWith freshRandomBytes

-- | 'sendChatMessage' with the source of a new ML-KEM key pair.
sendChatMessageWith :: Random -> ChatSession -> ByteString -> ByteString -> Word64
                    -> IO (Either RatchetError (ChatSession, ByteString))
sendChatMessageWith random session senderId plaintext wallNow = do
    ended <- readIORef (csEnded session)
    if ended then pure (Left SessionEnded) else do
        stepped <- pqSend random (csPQ session)
        case stepped of
            Left why -> refuse session why
            Right (pq, field) -> sealFrame session pq (encodeInnerPayload senderId field plaintext) wallNow

-- | Encrypt under the epoch of the new post-quantum state.  On a ratchet
-- refusal that state is dropped and the session is as before.
sealFrame :: ChatSession -> PQState -> ByteString -> Word64
          -> IO (Either RatchetError (ChatSession, ByteString))
sealFrame session pq inner wallNow =
    case pqEpochKey pq (pqSendEpoch pq) of
        Nothing -> refuse session EpochOutsideWindow
        Just finish -> do
            result <- ratchetEncryptWith (pqSendEpoch pq) finish (csRatchet session) inner
            case result of
                Left err -> pure (Left err)
                Right (st', hdr, ct, tag) -> do
                    rts' <- traverse (`checkAndRotate` wallNow) (csRouteTokens session)
                    pure (Right ( session { csRatchet = st', csPQ = pq, csRouteTokens = rts' }
                                , encodeWire hdr ct tag ))

-- | Decrypt a received chat message: @(session, sender, plaintext)@.
--
-- @Right Nothing@ or @Left@ means the frame was not taken.  On an ordered
-- stream the caller then ends the session ('wipeChatSession'): a piece of
-- the post-quantum exchange may be missing.  A frame that authenticates and
-- is then refused has already ended it here.
--
-- When a 'RouteTokenState' is present and an @inboundToken@ is provided,
-- the token is validated before decryption.
recvChatMessage :: ChatSession
                -> Maybe ByteString  -- ^ optional inbound route token to validate
                -> ByteString        -- ^ wire bytes
                -> IO (Either RatchetError (Maybe (ChatSession, ByteString, ByteString)))
recvChatMessage = recvChatMessageWith freshRandomBytes

-- | 'recvChatMessage' with the source of new DH and encapsulation
-- randomness.
recvChatMessageWith :: Random -> ChatSession -> Maybe ByteString -> ByteString
                    -> IO (Either RatchetError (Maybe (ChatSession, ByteString, ByteString)))
recvChatMessageWith random session mInboundToken wire = do
    ended <- readIORef (csEnded session)
    if ended then pure (Left SessionEnded) else
        -- When route tokens are active, reject if token doesn't match
        case (csRouteTokens session, mInboundToken) of
            (Just rts, Just tok)
                | not (matchesRecvToken rts tok) -> pure (Right Nothing)
            _ -> maybe (pure (Right Nothing)) (openWire random session) (decodeWire wire)

openWire :: Random -> ChatSession -> (RatchetHeader, ByteString, ByteString)
         -> IO (Either RatchetError (Maybe (ChatSession, ByteString, ByteString)))
openWire random session (hdr, ct, tag) = do
    result <- ratchetDecryptWith random (pqEpochKey (csPQ session)) (csRatchet session) hdr ct tag
    case result of
        Left err -> pure (Left err)
        Right Nothing -> pure (Right Nothing)
        Right (Just (st', pt)) -> takeInner random session { csRatchet = st' } (rhEpoch hdr) pt

-- | The authenticated plaintext: the field is checked and taken.
takeInner :: Random -> ChatSession -> Word32 -> ByteString
          -> IO (Either RatchetError (Maybe (ChatSession, ByteString, ByteString)))
takeInner random session epoch pt =
    case decodeInnerPayload pt of
        Nothing -> wipeChatSession session >> pure (Right Nothing)
        Just (sid, field, appData) -> do
            taken <- pqReceive random (csPQ session) epoch field
            case taken of
                Left why -> refuse session why
                Right pq -> pure (Right (Just (session { csPQ = pq }, sid, appData)))
