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
-- is handed to 'handleMessageObserved', which drops any message whose
-- claimed sender 'NodeId' does not match the handshake key.  The peer's
-- address as the listener saw it answers an 'ObservedAddr' request
-- (WF-08: a client learns the address others see it at).
--
-- Protocol discipline: one request frame yields exactly one response
-- frame.  A request the DHT layer answers with 'Nothing' (an accepted
-- 'Store', a 'StemStore' whether it is relayed or refused, or a message
-- dropped by policy) is acknowledged with a 'Pong' carrying the
-- responder's own 'NodeId', so the initiator never waits out its
-- timeout and never learns whether a store was accepted.  The relay of a
-- 'StemStore' (Dandelion++, "UmbraVox.Network.DHT.Stem") runs on in the
-- background after that acknowledgement.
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
    , setConnectedHook
    , dhtSendRPC
    , probeNode
    , dhtSessionCount
    , closeDHTTransport
      -- * Inbound connection server
    , DHTServeLimits(..)
    , defaultDHTServeLimits
    , serveDHTConnection
    , serveDHTConnectionObserved
      -- * The address a peer is seen at (WF-08)
    , observedAddrOf
    , observedAddrHost
    ) where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, putMVar, tryTakeMVar, withMVar)
import Control.Exception (SomeException, finally, try)
import Control.Monad (join, void, when)
import Data.Bits (shiftR, (.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.List (intercalate, partition)
import Numeric (showHex)
import Data.Maybe (fromMaybe)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word32, Word64)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import System.Timeout (timeout)
import qualified Network.Socket as NS

import UmbraVox.App.Defaults (inboundHandshakeTimeoutUs, maxFrameSize)
import qualified UmbraVox.Crypto.Generated.FFI.X25519 as X25519FFI
import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Network.DHT (DHTState(..), handleMessageObserved)
import UmbraVox.Network.DHT.RPC
    ( decodeDHTMessage, decodeObservedAddr, encodeDHTMessage, encodeObservedAddr
    , maxDHTMessageSize, observedAddrV4, observedAddrV6 )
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
import UmbraVox.Network.TransportClass
    ( AnyTransport, anyClose, anyRefuse, anyRecv, anySend, anyPeerAddress, anyLocalAddress )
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
    , sesAddress   :: !(Maybe ByteString)  -- ^ where an outbound one went
    , sesLocal     :: !(Maybe ByteString)  -- ^ and from which own address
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
messageSender (ObservedAddr nid)       = nid
messageSender (ObservedAddrReply nid _) = nid
messageSender (StemStore nid _ _ _)     = nid
messageSender (StemCheck nid _ _ _)     = nid
messageSender (StemCheckReply nid _ _)  = nid
messageSender (AnnounceSelf nid _)      = nid
messageSender (AnnounceSelfReply nid _) = nid
messageSender (ListRelays nid)          = nid
messageSender (ListRelaysReply nid _)   = nid

-- | A request that carries a record to store: a 'Store', or a 'StemStore'
-- (Dandelion++, NODE-EXCHANGE.md section 4) whether this node keeps it or
-- relays it.  Both count against the per-connection store cap.
isStoreMessage :: DHTMessage -> Bool
isStoreMessage Store{}     = True
isStoreMessage StemStore{} = True
isStoreMessage _           = False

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
    , dtClosed   :: !(IORef Bool)
        -- ^ set by 'closeDHTTransport': nothing is dialled after it
    , dtOnAnswer :: !(IORef (NodeId -> Maybe ByteString -> Maybe ByteString -> IO ()))
        -- ^ told where each answered exchange went, and from where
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
    closed <- newIORef False
    onAnswer <- newIORef (\_ _ _ -> pure ())
    pure DHTTransport
        { dtIdentity = ident
        , dtConnect  = connect
        , dtCfg      = cfg
        , dtPool     = pool
        , dtClosed   = closed
        , dtOnAnswer = onAnswer
        }

-- | Set what is told, for every exchange a node answered (after its
-- Noise handshake), the address the connection went to and this node's
-- source address.
setConnectedHook
    :: DHTTransport -> (NodeId -> Maybe ByteString -> Maybe ByteString -> IO ()) -> IO ()
setConnectedHook dt = writeIORef (dtOnAnswer dt)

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

-- | Close every pooled session, for good: work that still holds the
-- transport (it runs in threads of its own) gets no new one.
closeDHTTransport :: DHTTransport -> IO ()
closeDHTTransport dt = do
    writeIORef (dtClosed dt) True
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
            -- A node that does not answer must not hold the pool.
            mSt <- try (timeout (dtcTimeoutUs (dtCfg dt))
                    (noiseHandshakeInitiator (niSecret ident) (niPublic ident) key trustCheck t))
                :: IO (Either SomeException (Maybe (Maybe NoiseState)))
            case mSt of
                Right (Just (Just st)) -> do
                    v <- newMVar st
                    local <- anyLocalAddress t
                    pure (Just Session
                        { sesLocal = local, sesTransport = t, sesState = v, sesPeer = dhtNodeId node
                        , sesAddress = anyPeerAddress t })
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

-- | Find a pooled session for the node or establish one.
--
-- The pool lock is held while connecting so that concurrent lookups
-- share one handshake per peer instead of racing to open several.
-- When the pool is at capacity the idle sessions are closed first; a
-- pool made entirely of busy sessions is allowed to exceed the cap
-- rather than interrupting exchanges in flight.
acquireSession :: DHTTransport -> DHTNode -> ByteString -> IO (Maybe Session)
acquireSession dt node key = modifyMVar (dtPool dt) $ \pool -> do
    closed <- readIORef (dtClosed dt)
    case filter ((== dhtNodeId node) . sesPeer) pool of
        _ | closed -> pure (pool, Nothing)
        (sess : _) -> pure (pool, Just sess)
        [] -> do
            pool' <- trimPool (dtcMaxSessions (dtCfg dt)) pool
            mSess <- openWhileOpen dt node key
            pure (maybe pool' (: pool') mSess, mSess)

-- | 'openSession', discarding one whose connect was still under way when the
-- transport was closed.
openWhileOpen :: DHTTransport -> DHTNode -> ByteString -> IO (Maybe Session)
openWhileOpen dt node key = do
    mSess <- openSession dt node key
    closed <- readIORef (dtClosed dt)
    if closed
        then mapM_ closeSession mSess >> pure Nothing
        else pure mSess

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
-- a fresh connection, so a peer that restarted is survived without
-- doubling the cost of ordinary lookups.
dhtSendRPC :: DHTTransport -> DHTNode -> DHTMessage -> IO (Maybe DHTMessage)
dhtSendRPC dt node msg = do
    mKey <- verifiedPeerKey node
    case mKey of
        Nothing -> pure Nothing
        Just key
            | null (dhtAddress node) -> pure Nothing
            | otherwise -> do
                first <- attempt key
                case first of
                    Just resp -> pure (Just resp)
                    Nothing -> do
                        evictSession dt (dhtNodeId node)
                        attempt key
  where
    attempt key = do
        mSess <- acquireSession dt node key
        case mSess of
            Nothing  -> pure Nothing
            Just sess -> do
                r <- try (exchange (dtCfg dt) sess msg)
                    :: IO (Either SomeException (Maybe DHTMessage))
                case r of
                    Right (Just resp) -> do
                        hook <- readIORef (dtOnAnswer dt)
                        hook (dhtNodeId node) (sesAddress sess) (sesLocal sess)
                        pure (Just resp)
                    _ -> do
                        evictSession dt (dhtNodeId node)
                        pure Nothing

-- | Whether a node with that key answers at that address: a connection of
-- its own, never a pooled one, closed at once (D22-06).
probeNode :: DHTTransport -> DHTNode -> IO Bool
probeNode dt node = do
    mKey <- verifiedPeerKey node
    closed <- readIORef (dtClosed dt)
    case mKey of
        Just key | not closed, not (null (dhtAddress node)) -> do
            mSess <- openSession dt node key
            case mSess of
                Nothing -> pure False
                Just sess -> answers sess `finally` void (try (anyRefuse (sesTransport sess))
                    :: IO (Either SomeException ()))
        _ -> pure False
  where
    answers sess = do
        r <- exchange (dtCfg dt) sess (Ping (niNodeId (dtIdentity dt)))
        case r of
            Just (Pong _) -> do
                hook <- readIORef (dtOnAnswer dt)
                hook (dhtNodeId node) (sesAddress sess) (sesLocal sess)
                pure True
            _ -> pure False

------------------------------------------------------------------------
-- Inbound connection server
------------------------------------------------------------------------

-- | Per-connection limits for the inbound server.
data DHTServeLimits = DHTServeLimits
    { slMaxFramesPerConn :: !Int  -- ^ requests served before closing
    , slMaxStoresPerConn :: !Int  -- ^ STORE requests accepted before closing
    , slHandshakeUs      :: !Int  -- ^ a connection that has not shaken hands is closed
    , slIdleUs           :: !Int  -- ^ and one that sends no request
    } deriving stock (Show, Eq)

-- | 256 frames and 10 STOREs per connection (DHT-NET §1.3: 10 stores
-- per minute per source; connections are per-IP capped by the
-- listener).
defaultDHTServeLimits :: DHTServeLimits
defaultDHTServeLimits = DHTServeLimits
    { slMaxFramesPerConn = 256
    , slMaxStoresPerConn = 10
    , slHandshakeUs      = inboundHandshakeTimeoutUs
    , slIdleUs           = 300 * 1000000
    }

-- | Current POSIX time in seconds.
wallClock :: IO Word64
wallClock = floor <$> getPOSIXTime

-- | Serve DHT requests on one accepted connection whose address the
-- listener does not know (no 'ObservedAddr' answer: the requester gets the
-- usual acknowledgement).
serveDHTConnection :: DHTState -> DHTNodeIdentity -> DHTServeLimits -> AnyTransport -> IO ()
serveDHTConnection st ident limits t = serveDHTConnectionObserved st ident limits Nothing t

-- | The address a TCP peer came from, as an 'ObservedAddrReply' carries it
-- ('encodeObservedAddr'): the raw IPv4 or IPv6 address, no port.  'Nothing'
-- for any other socket family; a name is never looked up.
observedAddrOf :: NS.SockAddr -> Maybe ByteString
observedAddrOf (NS.SockAddrInet _ host) =
    let (a, b, c, d) = NS.hostAddressToTuple host
    in Just (encodeObservedAddr observedAddrV4 (BS.pack [a, b, c, d]))
observedAddrOf (NS.SockAddrInet6 _ _ host _) =
    let (a, b, c, d, e, f, g, h) = NS.hostAddress6ToTuple host
        w16 w = [fromIntegral (w `shiftR` 8), fromIntegral (w .&. 0xff)]
    in Just (encodeObservedAddr observedAddrV6 (BS.pack (concatMap w16 [a, b, c, d, e, f, g, h])))
observedAddrOf _ = Nothing

-- | The host an observed address names, rendered as an IP literal (IPv4
-- dotted, IPv6 in eight groups): what a dial and a presence hint carry.
-- 'Nothing' unless it is a well-formed observed address.
observedAddrHost :: ByteString -> Maybe String
observedAddrHost bs = do
    (family, raw) <- decodeObservedAddr bs
    if family == observedAddrV4
        then pure (intercalate "." (map show (BS.unpack raw)))
        else pure (drop 1 (concatMap (\w -> ':' : showHex w "") (words16 raw)))
  where
    words16 :: ByteString -> [Int]
    words16 s
        | BS.length s < 2 = []
        | otherwise = fromIntegral (BS.index s 0) * 256 + fromIntegral (BS.index s 1) : words16 (BS.drop 2 s)

-- | Serve DHT requests on one accepted connection.
--
-- Fails closed before any handshake if the state's node id does not
-- match the identity presented.  After the Noise IK handshake every
-- request is dispatched through 'handleMessageObserved' with the
-- handshake-authenticated peer key and the address the peer came from
-- (WF-08), so a message whose claimed sender 'NodeId' differs from
-- @SHA-256(peer key)@ is dropped without touching routing or storage.
-- The connection is closed after the frame or store cap, on any
-- undecryptable or non-DHT payload, or at end-of-stream; the transport
-- is always closed on exit.
serveDHTConnectionObserved
    :: DHTState -> DHTNodeIdentity -> DHTServeLimits -> Maybe ByteString -> AnyTransport -> IO ()
serveDHTConnectionObserved st ident limits observed t = do
    _ <- try body :: IO (Either SomeException ())
    void (try (anyClose t) :: IO (Either SomeException ()))
  where
    body = do
        bound <- verifyNodeId (dhSelfId st) (niPublic ident)
        when bound $ do
            mHs <- join <$> timeout (slHandshakeUs limits)
                (noiseHandshakeResponder (niSecret ident) (niPublic ident) t)
            case mHs of
                Nothing -> pure ()
                Just (ns0, peerPub) -> do
                    peerId <- deriveNodeId peerPub
                    v <- newMVar ns0
                    loop (Session t v peerId Nothing Nothing) peerPub 0 0

    loop sess peerPub frames stores
        | frames >= slMaxFramesPerConn limits = pure ()
        | otherwise = do
            mPt <- join <$> timeout (slIdleUs limits) (recvDecrypted sess)
            case mPt >>= decodeDHTPayload of
                Nothing -> pure ()
                Just msg
                    | isStoreMessage msg && stores >= slMaxStoresPerConn limits -> pure ()
                    | otherwise -> do
                        now <- wallClock
                        resp <- handleMessageObserved st msg (Just peerPub) observed now
                        let reply = fromMaybe (Pong (dhSelfId st)) resp
                        sent <- sendEncrypted sess (encodeDHTPayload reply)
                        when sent $
                            loop sess peerPub (frames + 1) (stores + fromEnum (isStoreMessage msg))
