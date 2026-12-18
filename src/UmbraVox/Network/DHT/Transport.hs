-- SPDX-License-Identifier: Apache-2.0
-- | Noise IK transport for DHT RPCs (DHT-NET M24.4.4 / MVP-NET-DHT).
--
-- Every DHT message travels as application data inside a Noise IK
-- session; no cleartext DHT protocol ever touches the wire.  The
-- decrypted payload is @[AppDHT:1][DHTMessage bytes]@ and each
-- Noise frame (ciphertext || tag) is wrapped in the same 4-byte
-- big-endian length prefix the handshake uses, bounded by
-- 'maxFrameSize'.
--
-- Node identity binding (DHT-NET §1.7): a node's 'NodeId' is
-- @SHA-256(static public key)@.  Noise IK needs the responder's
-- static key a priori, so a routing-table entry is only dialable when
-- it carries a 32-byte 'dhtPublicKey' whose hash equals its
-- 'dhtNodeId'; everything else fails closed before any connection is
-- opened.  On the inbound side the handshake-authenticated peer key
-- is handed to 'handleMessageFrom', which drops any message whose
-- claimed sender 'NodeId' does not match the handshake key.
--
-- Protocol discipline: one request frame yields exactly one response
-- frame.  A request the DHT layer answers with 'Nothing' (an accepted
-- 'Store', or a message dropped by policy) is acknowledged with a
-- 'Pong' carrying the responder's own 'NodeId', so the initiator never
-- waits out its timeout and never learns whether a store was accepted.
-- Any frame that fails to decrypt, decode, or carry the 'AppDHT'
-- prefix terminates the connection (the Noise counters can no longer
-- be trusted to be in step).
module UmbraVox.Network.DHT.Transport
    ( -- * Application-data payload codec
      encodeDHTPayload
    , decodeDHTPayload
    , maxDHTPayloadSize
      -- * Length-prefixed frame exchange over an 'AnyTransport'
    , frameHeaderSize
    , sendFrame
    , recvFrame
      -- * Node transport identity
    , DHTNodeIdentity(..)
    , mkNodeIdentity
    , genNodeIdentity
    , verifiedPeerKey
      -- * Outbound session pool
    , DHTTransportConfig(..)
    , defaultDHTTransportConfig
    , DHTTransport
    , newDHTTransport
    , dhtSendRPC
    , dhtSessionCount
    , closeDHTTransport
      -- * Inbound connection server
    , DHTServeLimits(..)
    , defaultDHTServeLimits
    , serveDHTConnection
    ) where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, putMVar, tryTakeMVar, withMVar)
import Control.Exception (SomeException, try)
import Control.Monad (join, void, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.List (find, partition)
import Data.Maybe (fromMaybe)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word32, Word64)
import System.Timeout (timeout)

import UmbraVox.App.Defaults (maxFrameSize)
import qualified UmbraVox.Crypto.Generated.FFI.X25519 as X25519FFI
import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Network.DHT (DHTState(..), handleMessageFrom)
import UmbraVox.Network.DHT.RPC (decodeDHTMessage, encodeDHTMessage, maxDHTMessageSize)
import UmbraVox.Network.DHT.Types
    ( DHTMessage(..)
    , DHTNode(..)
    , NodeId
    , deriveNodeId
    , verifyNodeId
    )
import UmbraVox.Network.Noise
    ( NoiseState
    , noiseDecrypt
    , noiseEncrypt
    , noiseHandshakeInitiator
    , noiseHandshakeResponder
    )
import UmbraVox.Network.Protocol (AppMessageType(..), appMessageTypeByte, parseAppMessageType)
import UmbraVox.Network.TransportClass (AnyTransport, anyClose, anyRecv, anySend)
import UmbraVox.Protocol.Encoding (getWord32BE, putWord32BE)

------------------------------------------------------------------------
-- Application-data payload codec
------------------------------------------------------------------------

-- | Encode a 'DHTMessage' as Noise application data: @0x02 || message@.
encodeDHTPayload :: DHTMessage -> ByteString
encodeDHTPayload msg =
    BS.singleton (appMessageTypeByte AppDHT) <> encodeDHTMessage msg

-- | Decode Noise application data into a 'DHTMessage'.
--
-- Fails unless the first byte is the 'AppDHT' tag and the remainder is
-- a complete, well-formed DHT message with no trailing bytes.
decodeDHTPayload :: ByteString -> Maybe DHTMessage
decodeDHTPayload bs
    | BS.null bs = Nothing
    | otherwise = case parseAppMessageType (BS.index bs 0) of
        Just AppDHT -> decodeDHTMessage (BS.drop 1 bs)
        _           -> Nothing

-- | Largest accepted application payload: tag byte plus the DHT
-- message ceiling.
maxDHTPayloadSize :: Int
maxDHTPayloadSize = 1 + maxDHTMessageSize

------------------------------------------------------------------------
-- Length-prefixed frame exchange
------------------------------------------------------------------------

-- | Size of the frame length prefix (4 bytes, big-endian).
frameHeaderSize :: Int
frameHeaderSize = 4

-- | 'maxFrameSize' as an 'Int' for comparisons.
maxFrameBytes :: Int
maxFrameBytes = fromIntegral maxFrameSize

-- | Send one length-prefixed frame.  Empty and oversized payloads are
-- rejected: empty frames cannot be distinguished from end-of-stream and
-- oversized ones exceed the handshake framing contract.
sendFrame :: AnyTransport -> ByteString -> IO ()
sendFrame t payload
    | BS.null payload = ioError (userError "sendFrame: empty frame")
    | BS.length payload >= maxFrameBytes =
        ioError (userError "sendFrame: frame exceeds maxFrameSize")
    | otherwise =
        anySend t (putWord32BE (fromIntegral (BS.length payload) :: Word32) <> payload)

-- | Receive one length-prefixed frame.
--
-- Returns 'Nothing' on end-of-stream, a zero or oversized length, or a
-- truncated payload.
recvFrame :: AnyTransport -> IO (Maybe ByteString)
recvFrame t = do
    hdr <- recvExactly t frameHeaderSize
    if BS.length hdr /= frameHeaderSize
        then pure Nothing
        else do
            let len = fromIntegral (getWord32BE hdr) :: Int
            if len <= 0 || len >= maxFrameBytes
                then pure Nothing
                else do
                    payload <- recvExactly t len
                    pure (if BS.length payload == len then Just payload else Nothing)

-- | Read exactly @n@ bytes, tolerating short reads.  Returns fewer
-- bytes only at end-of-stream.
recvExactly :: AnyTransport -> Int -> IO ByteString
recvExactly t n = go n []
  where
    go 0 acc = pure (BS.concat (reverse acc))
    go remaining acc = do
        chunk <- anyRecv t remaining
        if BS.null chunk
            then pure (BS.concat (reverse acc))
            else go (remaining - BS.length chunk) (chunk : acc)

------------------------------------------------------------------------
-- Node transport identity
------------------------------------------------------------------------

-- | The static Noise IK identity of a DHT node.
--
-- @niNodeId@ is bound to the public key by construction
-- (@SHA-256(niPublic)@).  A 'DHTState' is reachable over this
-- transport only when its @dhSelfId@ equals @niNodeId@; the server
-- refuses to handshake otherwise (fail closed) rather than accepting
-- traffic addressed to a different node id.
data DHTNodeIdentity = DHTNodeIdentity
    { niSecret :: !ByteString  -- ^ 32-byte X25519 static secret key
    , niPublic :: !ByteString  -- ^ 32-byte X25519 static public key
    , niNodeId :: !NodeId      -- ^ SHA-256(niPublic)
    } deriving stock (Eq, Show)

-- | Derive the node identity for a 32-byte static secret key.
--
-- Returns 'Nothing' for a malformed secret length or a low-order
-- point result.
mkNodeIdentity :: ByteString -> IO (Maybe DHTNodeIdentity)
mkNodeIdentity sec
    | BS.length sec /= 32 = pure Nothing
    | otherwise = do
        mPub <- X25519FFI.x25519 sec X25519FFI.x25519Basepoint
        case mPub of
            Nothing  -> pure Nothing
            Just pub -> do
                nid <- deriveNodeId pub
                pure (Just DHTNodeIdentity { niSecret = sec, niPublic = pub, niNodeId = nid })

-- | Generate a fresh node identity (32 random bytes).
--
-- A per-boot identity generated this way keeps DHT presence unlinkable
-- across sessions while preserving the NodeId-to-key binding that
-- Noise IK verification depends on.
genNodeIdentity :: IO DHTNodeIdentity
genNodeIdentity = do
    sec <- randomBytes 32
    mIdent <- mkNodeIdentity sec
    case mIdent of
        Just ident -> pure ident
        Nothing    -> genNodeIdentity  -- all-zero output has negligible probability

-- | The static key a node must present for Noise IK, if it is dialable.
--
-- The node must carry a 32-byte key whose SHA-256 equals its 'NodeId'.
-- Bootstrap placeholders without a key, and records with a mismatched
-- key, are not dialable over this transport.
verifiedPeerKey :: DHTNode -> IO (Maybe ByteString)
verifiedPeerKey node
    | BS.length (dhtPublicKey node) /= 32 = pure Nothing
    | otherwise = do
        ok <- verifyNodeId (dhtNodeId node) (dhtPublicKey node)
        pure (if ok then Just (dhtPublicKey node) else Nothing)

------------------------------------------------------------------------
-- Sessions
------------------------------------------------------------------------

-- | One established Noise IK session with a peer, serialising a
-- lockstep request/response exchange per connection.
data Session = Session
    { sesTransport :: !AnyTransport
    , sesState     :: !(MVar NoiseState)
    , sesPeer      :: !NodeId
    }

-- | Extract the sender 'NodeId' claimed by a message.
messageSender :: DHTMessage -> NodeId
messageSender (Ping nid)             = nid
messageSender (Pong nid)             = nid
messageSender (FindNode nid _)       = nid
messageSender (FindNodeReply nid _)  = nid
messageSender (Store nid _ _)        = nid
messageSender (FindValue nid _)      = nid
messageSender (FindValueReply nid _) = nid
messageSender (SampleNodes nid)        = nid
messageSender (SampleNodesReply nid _) = nid

isStoreMessage :: DHTMessage -> Bool
isStoreMessage Store{} = True
isStoreMessage _       = False

-- | Encrypt and send one application payload, advancing the session's
-- send counter.  Returns 'False' (state unchanged) if the nonce space
-- is exhausted or the send raises; the caller must discard the session.
sendEncrypted :: Session -> ByteString -> IO Bool
sendEncrypted sess payload = modifyMVar (sesState sess) $ \st ->
    case noiseEncrypt st payload of
        Nothing      -> pure (st, False)
        Just (st1, ct) -> do
            r <- try (sendFrame (sesTransport sess) ct)
            case r of
                Left (_ :: SomeException) -> pure (st1, False)
                Right ()                  -> pure (st1, True)

-- | Receive and decrypt one application payload, advancing the
-- session's receive counter only on successful decryption.
recvDecrypted :: Session -> IO (Maybe ByteString)
recvDecrypted sess = modifyMVar (sesState sess) $ \st -> do
    mFrame <- recvFrame (sesTransport sess)
    case mFrame of
        Just frame -> case noiseDecrypt st frame of
            Just (st1, pt) -> pure (st1, Just pt)
            Nothing        -> pure (st, Nothing)
        Nothing -> pure (st, Nothing)

-- | A pooled session not currently mid-exchange.
isIdle :: Session -> IO Bool
isIdle sess = do
    mSt <- tryTakeMVar (sesState sess)
    case mSt of
        Nothing  -> pure False
        Just st  -> putMVar (sesState sess) st >> pure True

------------------------------------------------------------------------
-- Outbound transport
------------------------------------------------------------------------

-- | Tunables for the outbound session pool.
data DHTTransportConfig = DHTTransportConfig
    { dtcTimeoutUs   :: !Int  -- ^ request/response round-trip timeout (µs)
    , dtcMaxSessions :: !Int  -- ^ pooled sessions before idle ones are closed
    } deriving stock (Show, Eq)

-- | 5-second round trip, 64 pooled sessions.
defaultDHTTransportConfig :: DHTTransportConfig
defaultDHTTransportConfig = DHTTransportConfig
    { dtcTimeoutUs   = 5 * 1000000
    , dtcMaxSessions = 64
    }

-- | Outbound DHT transport: a Noise IK identity, a connector from a
-- node address to a raw transport, and a pool of established
-- sessions keyed by peer 'NodeId'.
data DHTTransport = DHTTransport
    { dtIdentity :: !DHTNodeIdentity
    , dtConnect  :: !(String -> IO AnyTransport)
    , dtCfg      :: !DHTTransportConfig
    , dtPool     :: !(MVar [Session])
    }

-- | Build an outbound transport.  The connector owns address parsing
-- and provider selection and may throw; failures become 'Nothing'
-- results rather than propagating to the lookup layer.
newDHTTransport
    :: DHTNodeIdentity
    -> (String -> IO AnyTransport)
    -> DHTTransportConfig
    -> IO DHTTransport
newDHTTransport ident connect cfg = do
    pool <- newMVar []
    pure DHTTransport
        { dtIdentity = ident
        , dtConnect  = connect
        , dtCfg      = cfg
        , dtPool     = pool
        }

-- | Close a session, ignoring transport errors.
closeSession :: Session -> IO ()
closeSession sess = void (try (anyClose (sesTransport sess)) :: IO (Either SomeException ()))

-- | Drop the pooled session for a peer, closing it.
evictSession :: DHTTransport -> NodeId -> IO ()
evictSession dt nid = do
    dropped <- modifyMVar (dtPool dt) $ \pool ->
        let (gone, kept) = partition ((== nid) . sesPeer) pool
        in pure (kept, gone)
    mapM_ closeSession dropped

-- | Number of currently pooled sessions.
dhtSessionCount :: DHTTransport -> IO Int
dhtSessionCount dt = withMVar (dtPool dt) (pure . length)

-- | Close every pooled session.
closeDHTTransport :: DHTTransport -> IO ()
closeDHTTransport dt = do
    pool <- modifyMVar (dtPool dt) (\pool -> pure ([], pool))
    mapM_ closeSession pool

-- | Connect to a node and complete the Noise IK handshake as initiator.
openSession :: DHTTransport -> DHTNode -> ByteString -> IO (Maybe Session)
openSession dt node key = do
    r <- try (dtConnect dt (dhtAddress node))
    case r of
        Left (_ :: SomeException) -> pure Nothing
        Right t -> do
            let ident = dtIdentity dt
                trustCheck k = pure (k == key)
            -- A peer that accepts the connection but never answers the
            -- handshake costs one round-trip timeout (defect 3).
            mSt <- try (timeout (dtcTimeoutUs (dtCfg dt))
                        (noiseHandshakeInitiator (niSecret ident) (niPublic ident) key trustCheck t))
                :: IO (Either SomeException (Maybe (Maybe NoiseState)))
            case mSt of
                Right (Just (Just st)) -> do
                    v <- newMVar st
                    pure (Just Session { sesTransport = t, sesState = v, sesPeer = dhtNodeId node })
                _ -> do
                    void (try (anyClose t) :: IO (Either SomeException ()))
                    pure Nothing

-- | Run one request/response exchange over a session.
--
-- The session lock is held across send and receive so that exchanges
-- on one connection never interleave.  A response is accepted only if
-- it decrypts, decodes as DHT payload and claims the peer's own
-- 'NodeId' as sender.
exchange :: DHTTransportConfig -> Session -> DHTMessage -> IO (Maybe DHTMessage)
exchange cfg sess msg = modifyMVar (sesState sess) $ \st ->
    case noiseEncrypt st (encodeDHTPayload msg) of
        Nothing        -> pure (st, Nothing)
        Just (st1, ct) -> do
            r <- try (sendFrame (sesTransport sess) ct)
            case r of
                Left (_ :: SomeException) -> pure (st1, Nothing)
                Right () -> do
                    mFrame <- timeout (dtcTimeoutUs cfg) (recvFrame (sesTransport sess))
                    case mFrame of
                        Just (Just frame) -> case noiseDecrypt st1 frame of
                            Nothing         -> pure (st1, Nothing)
                            Just (st2, pt)  -> pure (st2, decodeDHTPayload pt >>= fromPeer)
                        _ -> pure (st1, Nothing)
  where
    fromPeer resp
        | messageSender resp == sesPeer sess = Just resp
        | otherwise                          = Nothing

-- | Find a pooled session for the node or establish one; 'True' when the
-- session was just opened.
--
-- The pool lock is not held while connecting (security review
-- 2026-12-18, defect 3): an address that never answers then delays only
-- the request that dials it, never every other RPC.  Two requests to the
-- same new peer may both connect; the second to finish uses the pooled
-- session and closes its own.  When the pool is at capacity the idle
-- sessions are closed first; a pool made entirely of busy sessions is
-- allowed to exceed the cap rather than interrupting exchanges in flight.
acquireSession :: DHTTransport -> DHTNode -> ByteString -> IO (Maybe (Session, Bool))
acquireSession dt node key = do
    pooled <- withMVar (dtPool dt) (pure . find ((== dhtNodeId node) . sesPeer))
    case pooled of
        Just sess -> pure (Just (sess, False))
        Nothing -> do
            mSess <- openSession dt node key
            case mSess of
                Nothing   -> pure Nothing
                Just sess -> Just . (\s' -> (s', True)) <$> addToPool dt sess

-- | Pool a new session, unless a concurrent request pooled one for the
-- same peer first: then that one is used and the new one closed.
addToPool :: DHTTransport -> Session -> IO Session
addToPool dt sess = do
    (use, extra) <- modifyMVar (dtPool dt) $ \pool ->
        case find ((== sesPeer sess) . sesPeer) pool of
            Just other -> pure (pool, (other, Just sess))
            Nothing -> do
                pool' <- trimPool (dtcMaxSessions (dtCfg dt)) pool
                pure (sess : pool', (sess, Nothing))
    mapM_ closeSession extra
    pure use

-- | Close idle sessions until the pool is below the cap.
trimPool :: Int -> [Session] -> IO [Session]
trimPool cap pool
    | length pool < cap = pure pool
    | otherwise = do
        flags <- mapM isIdle pool
        let (idle, busy) = partition fst (zip flags pool)
        mapM_ (closeSession . snd) idle
        pure (map snd busy)

-- | 'SendRPC' over Noise IK.
--
-- Fails closed ('Nothing') without connecting when the node has no
-- address or its static key does not match its 'NodeId'.  An exchange
-- that fails on a pooled session evicts it and retries exactly once on
-- a fresh connection, so a peer that restarted is survived.  A failure on
-- a session just opened is not retried (security review 2026-12-18,
-- defect 3): an address that does not answer costs one connect, not two.
dhtSendRPC :: DHTTransport -> DHTNode -> DHTMessage -> IO (Maybe DHTMessage)
dhtSendRPC dt node msg = do
    mKey <- verifiedPeerKey node
    case mKey of
        Nothing -> pure Nothing
        Just key
            | null (dhtAddress node) -> pure Nothing
            | otherwise -> do
                (first, retry) <- attempt key
                case first of
                    Just resp -> pure (Just resp)
                    Nothing | retry -> fst <$> attempt key
                            | otherwise -> pure Nothing
  where
    attempt key = do
        mSess <- acquireSession dt node key
        case mSess of
            Nothing  -> pure (Nothing, False)
            Just (sess, fresh) -> do
                r <- try (exchange (dtCfg dt) sess msg)
                    :: IO (Either SomeException (Maybe DHTMessage))
                case r of
                    Right (Just resp) -> pure (Just resp, False)
                    _ -> do
                        evictSession dt (dhtNodeId node)
                        pure (Nothing, not fresh)


------------------------------------------------------------------------
-- Inbound connection server
------------------------------------------------------------------------

-- | Per-connection limits for the inbound server.
data DHTServeLimits = DHTServeLimits
    { slMaxFramesPerConn    :: !Int  -- ^ requests served before closing
    , slMaxStoresPerConn    :: !Int  -- ^ STORE requests accepted before closing
    , slHandshakeTimeoutUs  :: !Int  -- ^ time to complete the Noise handshake
    , slIdleTimeoutUs       :: !Int  -- ^ time to wait for the next request
    } deriving stock (Show, Eq)

-- | 256 frames and 10 STOREs per connection (DHT-NET §1.3: 10 stores per
-- minute per source), 10 s for the handshake and 120 s between requests
-- (security review 2026-12-18, defect 2: before, a silent connection held
-- its slot for ever).  The listener caps connections in all and per
-- network ('UmbraVox.Network.DHT.Service').
defaultDHTServeLimits :: DHTServeLimits
defaultDHTServeLimits = DHTServeLimits
    { slMaxFramesPerConn   = 256
    , slMaxStoresPerConn   = 10
    , slHandshakeTimeoutUs = 10 * 1000000
    , slIdleTimeoutUs      = 120 * 1000000
    }

-- | Current POSIX time in seconds.
wallClock :: IO Word64
wallClock = floor <$> getPOSIXTime

-- | Serve DHT requests on one accepted connection.
--
-- Fails closed before any handshake if the state's node id does not
-- match the identity presented.  After the Noise IK handshake every
-- request is dispatched through 'handleMessageFrom' with the
-- handshake-authenticated peer key, so a message whose claimed sender
-- 'NodeId' differs from @SHA-256(peer key)@ is dropped without
-- touching routing or storage.  The connection is closed after the
-- frame or store cap, on any undecryptable or non-DHT payload, at
-- end-of-stream, when the handshake takes longer than
-- 'slHandshakeTimeoutUs' or no request comes for 'slIdleTimeoutUs'; the
-- transport is always closed on exit.  The source network (IPv4 /24, IPv6
-- /48; 'Nothing' for loopback) is what 'handleMessageFrom' rate-limits
-- node-exchange requests by.
serveDHTConnection
    :: DHTState -> DHTNodeIdentity -> DHTServeLimits -> Maybe String -> AnyTransport -> IO ()
serveDHTConnection st ident limits mSource t = do
    _ <- try body :: IO (Either SomeException ())
    void (try (anyClose t) :: IO (Either SomeException ()))
  where
    body = do
        bound <- verifyNodeId (dhSelfId st) (niPublic ident)
        when bound $ do
            mHs <- timeout (slHandshakeTimeoutUs limits)
                (noiseHandshakeResponder (niSecret ident) (niPublic ident) t)
            case join mHs of
                Nothing -> pure ()
                Just (ns0, peerPub) -> do
                    peerId <- deriveNodeId peerPub
                    v <- newMVar ns0
                    loop (Session t v peerId) peerPub 0 0

    loop sess peerPub frames stores
        | frames >= slMaxFramesPerConn limits = pure ()
        | otherwise = do
            mPt <- timeout (slIdleTimeoutUs limits) (recvDecrypted sess)
            case join mPt >>= decodeDHTPayload of
                Nothing -> pure ()
                Just msg
                    | isStoreMessage msg && stores >= slMaxStoresPerConn limits -> pure ()
                    | otherwise -> do
                        now <- wallClock
                        resp <- handleMessageFrom st msg (Just peerPub) mSource now
                        let reply = fromMaybe (Pong (dhSelfId st)) resp
                        sent <- sendEncrypted sess (encodeDHTPayload reply)
                        when sent $
                            loop sess peerPub (frames + 1) (stores + fromEnum (isStoreMessage msg))
