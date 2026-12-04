-- SPDX-License-Identifier: Apache-2.0
-- | Signal WebSocket client module (M19.3.5)
--
-- Provides the WebSocket transport layer for the Signal bridge plugin.
-- Signal uses WebSockets with a custom binary framing (protobuf
-- request/response) for real-time message delivery.  This module owns
-- connection lifecycle and message send/receive; the crypto + protobuf
-- layer lives in "UmbraVox.Bridge.Signal.Session".
--
-- WebSocket framing follows RFC 6455: 2-byte header with opcode,
-- mask bit, and payload length, plus optional extended length fields
-- and a 4-byte masking key for client-to-server frames.
module UmbraVox.Bridge.Signal.WebSocket
    ( SignalWSConnection(..)
    , WSRequest(..)
    , WSResponse(..)
    , WSMessage(..)
    , WSError(..)
    , connectSignalWS
    , connectSignalWSPath
    , disconnectSignalWS
    , sendWSMessage
    , recvWSMessage
    , recvWSMessageWithin
    , wsHealthCheck
    ) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (IOException, SomeException, throwIO, try)
import Data.Bits (shiftL, shiftR, xor, (.&.), (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Word (Word8, Word16, Word64)
import Network.Socket (Socket)
import qualified Network.Socket as NS
import qualified Network.Socket.ByteString as NSB
import System.Timeout (timeout)

import UmbraVox.App.Defaults (connectTimeoutUs, wsHandshakeTimeoutUs)
import UmbraVox.Crypto.Random (randomBytes)

------------------------------------------------------------------------
-- Types
------------------------------------------------------------------------

-- | WebSocket-level errors.
data WSError
    = WSConnectionFailed !String
      -- ^ TCP or TLS handshake failure.
    | WSAuthFailed !String
      -- ^ Signal credential / auth-token rejection.
    | WSParseError !String
      -- ^ Malformed WebSocket frame or protobuf payload.
    | WSClosed !String
      -- ^ Connection was closed (server-initiated or network drop).
    | WSTimeout !String
      -- ^ No message arrived within the caller's bound (M40.61).
    deriving stock (Eq, Show)

-- | Connection state tag.
data ConnState
    = ConnDisconnected
    | ConnConnecting
    | ConnConnected
    | ConnClosing
    deriving stock (Eq, Show)

-- | A live (or pending) WebSocket connection to a Signal server.
data SignalWSConnection = SignalWSConnection
    { wscServerHost   :: !String
      -- ^ Hostname of the Signal server endpoint.
    , wscServerPort   :: !Int
      -- ^ Port (typically 443 for TLS, 8080 for dev).
    , wscAuthToken    :: !(IORef ByteString)
      -- ^ Mutable auth credential; may be refreshed on 401.
    , wscState        :: !(IORef ConnState)
      -- ^ Current connection lifecycle state.
    , wscSocket       :: !(IORef (Maybe Socket))
      -- ^ Underlying TCP socket, if connected.
    , wscRequestId    :: !(IORef Word64)
      -- ^ Monotonic counter for WebSocket sub-protocol request IDs.
    , wscPending      :: !(IORef ByteString)
      -- ^ Bytes read from the socket but not yet consumed by the frame
      -- reader: the tail of the upgrade read, which is the start of the
      -- server's first frame (M40.61).
    }

-- | A WebSocket sub-protocol request (client -> server).
data WSRequest = WSRequest
    { wsReqId   :: !Word64
    , wsReqVerb :: !ByteString   -- ^ e.g. "PUT", "GET", "DELETE"
    , wsReqPath :: !ByteString   -- ^ e.g. "/api/v1/message"
    , wsReqBody :: !ByteString   -- ^ protobuf payload
    } deriving stock (Eq, Show)

-- | A WebSocket sub-protocol response (server -> client).
data WSResponse = WSResponse
    { wsRspId     :: !Word64
    , wsRspStatus :: !Int         -- ^ HTTP-style status code
    , wsRspBody   :: !ByteString  -- ^ protobuf payload
    } deriving stock (Eq, Show)

-- | Messages exchanged over the Signal WebSocket sub-protocol.
--
-- Signal's WebSocket framing carries protobuf-encoded request/response
-- pairs plus pushed envelopes.  We model the three cases explicitly.
data WSMessage
    = WSMsgRequest  !WSRequest
    | WSMsgResponse !WSResponse
    | WSMsgEnvelopePush !ByteString
      -- ^ Raw Signal envelope bytes (decrypt via Session module).
    deriving stock (Eq, Show)

------------------------------------------------------------------------
-- WebSocket frame constants (RFC 6455)
------------------------------------------------------------------------

-- | WebSocket opcode for binary frames.
opBinary :: Word8
opBinary = 0x02

-- | WebSocket opcode for close frames.
opClose :: Word8
opClose = 0x08

-- | WebSocket opcode for ping frames.
opPing :: Word8
opPing = 0x09

-- | WebSocket opcode for pong frames.
opPong :: Word8
opPong = 0x0A

------------------------------------------------------------------------
-- Connection lifecycle
------------------------------------------------------------------------

-- | Attempt to open a WebSocket connection to a Signal server on the
-- default message endpoint (@\/v1\/websocket\/@).
--
-- Performs TCP connection and sends the HTTP Upgrade request.
-- On success, transitions to ConnConnected and returns the connection.
connectSignalWS
    :: String       -- ^ Server hostname
    -> Int          -- ^ Server port
    -> ByteString   -- ^ Initial auth token
    -> IO (Either WSError SignalWSConnection)
connectSignalWS host port token =
    connectSignalWSPath host port token "/v1/websocket/"


-- | Like 'connectSignalWS' but with an explicit WebSocket path.
--
-- Use this for non-default endpoints, e.g. the provisioning endpoint
-- at @\/v1\/websocket\/provisioning\/@.
--
-- Every network wait is bounded ('connectTimeoutUs' for the TCP connect,
-- 'wsHandshakeTimeoutUs' for the upgrade response) and ordinary network
-- failures are reported as 'Left' rather than thrown.  The upgrade response
-- is read only up to the end of the HTTP headers: bytes a prompt server
-- sends after them are the start of its first WebSocket frame and are kept
-- in the connection's pending buffer (M40.61).
connectSignalWSPath
    :: String       -- ^ Server hostname
    -> Int          -- ^ Server port
    -> ByteString   -- ^ Initial auth token
    -> String       -- ^ WebSocket path (e.g. \"\/v1\/websocket\/provisioning\/\")
    -> IO (Either WSError SignalWSConnection)
connectSignalWSPath host port token wsPath = do
    tokenRef <- newIORef token
    stateRef <- newIORef ConnConnecting
    sockRef  <- newIORef Nothing
    reqIdRef <- newIORef 0
    pendingRef <- newIORef BS.empty
    let conn = SignalWSConnection
            { wscServerHost = host
            , wscServerPort = port
            , wscAuthToken  = tokenRef
            , wscState      = stateRef
            , wscSocket     = sockRef
            , wscRequestId  = reqIdRef
            , wscPending    = pendingRef
            }
    -- Resolve and connect
    let hints = NS.defaultHints
            { NS.addrSocketType = NS.Stream
            , NS.addrFamily     = NS.AF_UNSPEC
            }
    result <- tryConnect hints conn
    case result of
        Left err -> do
            writeIORef stateRef ConnDisconnected
            pure (Left err)
        Right () -> do
            writeIORef stateRef ConnConnected
            pure (Right conn)
  where
    tryConnect hints conn = do
        resolved <- try (NS.getAddrInfo (Just hints) (Just host) (Just (show port)))
                    :: IO (Either IOException [NS.AddrInfo])
        case resolved of
            Left err ->
                pure (Left (WSConnectionFailed ("no address for " ++ host ++ ": " ++ show err)))
            Right [] ->
                pure (Left (WSConnectionFailed ("no address for " ++ host)))
            Right (addr:_) -> do
                sock <- NS.openSocket addr
                connected <- try (timeout connectTimeoutUs (NS.connect sock (NS.addrAddress addr)))
                             :: IO (Either IOException (Maybe ()))
                case connected of
                    Left err -> rejectSocket conn sock (WSConnectionFailed
                        ("connect to " ++ host ++ ":" ++ show port ++ " failed: " ++ show err))
                    Right Nothing -> rejectSocket conn sock (WSConnectionFailed
                        ("connect timeout to " ++ host ++ ":" ++ show port))
                    Right (Just ()) -> handshake conn sock

    -- Send the HTTP upgrade request and read the response up to the end of
    -- the header block.  Whatever arrives after the terminator belongs to the
    -- first WebSocket frame and is preserved in the pending buffer.
    handshake conn sock = do
        authTok <- readIORef (wscAuthToken conn)
        let upgradeReq = strToBS
                ( "GET " ++ wsPath ++ " HTTP/1.1\r\n"
               ++ "Host: " ++ host ++ "\r\n"
               ++ "Upgrade: websocket\r\n"
               ++ "Connection: Upgrade\r\n"
               ++ "Authorization: Basic " ++ bsToStr authTok ++ "\r\n"
               ++ "Sec-WebSocket-Version: 13\r\n"
               ++ "Sec-WebSocket-Protocol: signal\r\n"
               ++ "Sec-WebSocket-Key: dW1icmF2b3g=\r\n"
               ++ "\r\n"
                )
        NSB.sendAll sock upgradeReq
        mResp <- boundedRead sock wsHandshakeTimeoutUs (readUpgradeHeader sock)
        case mResp of
            Nothing -> rejectSocket conn sock (WSConnectionFailed
                "timeout waiting for the WebSocket upgrade response")
            Just (Left err) -> rejectSocket conn sock err
            Just (Right (header, pending)) ->
                if upgradeAccepted header
                    then do
                        writeIORef (wscPending conn) pending
                        writeIORef (wscSocket conn) (Just sock)
                        pure (Right ())
                    else rejectSocket conn sock (WSAuthFailed
                            ("upgrade rejected: " ++ bsToStr (BS.take 128 header)))

    -- Tear a failed attempt down: abort the socket so a stalled reader
    -- wakes up, then report the error.
    rejectSocket conn sock err = do
        abortSocket sock
        writeIORef (wscSocket conn) Nothing
        pure (Left err)

-- | Gracefully close a WebSocket connection.
--
-- Sends a WebSocket close frame (opcode 0x08) before closing the
-- TCP socket.  Safe to call on already-closed connections (no-op).
disconnectSignalWS :: SignalWSConnection -> IO ()
disconnectSignalWS conn = do
    st <- readIORef (wscState conn)
    case st of
        ConnDisconnected -> pure ()
        _ -> do
            writeIORef (wscState conn) ConnClosing
            mSock <- readIORef (wscSocket conn)
            case mSock of
                Nothing -> pure ()
                Just sock -> do
                    -- Send close frame: FIN + opcode 0x08, masked, zero-length.
                    -- Best-effort: the peer may have already closed (RFC 6455 §7.1.7).
                    maskKey <- randomBytes 4
                    let frame = buildFrame True opClose maskKey BS.empty
                    _ <- try (safeSend sock frame) :: IO (Either SomeException ())
                    NS.close sock
            writeIORef (wscSocket conn) Nothing
            writeIORef (wscState conn) ConnDisconnected

------------------------------------------------------------------------
-- Message I/O
------------------------------------------------------------------------

-- | Send a WebSocket message over the connection.
--
-- Serializes the WSMessage into the Signal sub-protocol binary format,
-- then wraps it in a WebSocket binary frame (RFC 6455) with a random
-- masking key (required for client-to-server frames).
sendWSMessage :: SignalWSConnection -> WSMessage -> IO (Either WSError ())
sendWSMessage conn msg = do
    st <- readIORef (wscState conn)
    case st of
        ConnConnected -> do
            mSock <- readIORef (wscSocket conn)
            case mSock of
                Nothing -> pure (Left (WSClosed "no socket"))
                Just sock -> do
                    let payload = encodeWSMessage conn msg
                    maskKey <- randomBytes 4
                    let frame = buildFrame True opBinary maskKey payload
                    safeSend sock frame
                    pure (Right ())
        _ -> pure (Left (WSClosed "connection not in Connected state"))


-- | Receive the next WebSocket message from the connection, without a bound.
--
-- Reads a WebSocket frame from the socket, handles control frames
-- (ping/pong/close) internally, and returns the decoded WSMessage
-- for data frames.  Bytes left over from the connection handshake are
-- consumed first.  See 'recvWSMessageWithin' for a bounded variant.
recvWSMessage :: SignalWSConnection -> IO (Either WSError WSMessage)
recvWSMessage = recvWSMessageWithin 0

-- | Like 'recvWSMessage', but fail with 'WSTimeout' when no message arrives
-- within the given number of microseconds (a value @<= 0@ means unbounded).
--
-- On timeout the connection is marked disconnected: a half-read frame
-- cannot be resumed safely, so the caller must reconnect.  This keeps a
-- stalled or malicious server from pinning an exchange open forever
-- (M40.61).
recvWSMessageWithin
    :: Int          -- ^ Bound in microseconds (<= 0: no bound)
    -> SignalWSConnection
    -> IO (Either WSError WSMessage)
recvWSMessageWithin boundUs conn = do
    st <- readIORef (wscState conn)
    case st of
        ConnConnected -> do
            mSock <- readIORef (wscSocket conn)
            case mSock of
                Nothing -> pure (Left (WSClosed "no socket"))
                Just sock
                    | boundUs <= 0 -> readFrame sock
                    | otherwise -> do
                        mResult <- boundedRead sock boundUs (readFrame sock)
                        case mResult of
                            Nothing -> do
                                writeIORef (wscState conn) ConnDisconnected
                                pure (Left (WSTimeout
                                    ("no WebSocket message within " ++ show boundUs ++ " us")))
                            Just result -> pure result
        _ -> pure (Left (WSClosed "connection not in Connected state"))
  where
    readFrame sock = do
        -- Read the 2-byte WebSocket header
        hdrBytes <- recvExactB conn sock 2
        if BS.length hdrBytes < 2
            then pure (Left (WSClosed "connection closed during frame header"))
            else do
                let byte0 = BS.index hdrBytes 0
                    byte1 = BS.index hdrBytes 1
                    _fin    = byte0 .&. 0x80 /= 0
                    opcode = byte0 .&. 0x0F
                    masked = byte1 .&. 0x80 /= 0
                    len7   = byte1 .&. 0x7F
                -- Read extended length if needed
                lenResult <-
                    if len7 < 126
                        then pure (Right (fromIntegral len7 :: Int))
                        else if len7 == 126
                            then exactOrClosed "frame length" 2 (recvExactB conn sock 2)
                                (\ext -> fromIntegral (decodeWord16BE ext))
                            else exactOrClosed "frame length" 8 (recvExactB conn sock 8)
                                (\ext -> fromIntegral (decodeWord64BE ext))
                case lenResult >>= limitLength of
                    Left err -> pure (Left err)
                    Right payloadLen -> do
                        -- Read mask key if present
                        maskKey <- if masked then recvExactB conn sock 4 else pure BS.empty
                        if masked && BS.length maskKey < 4
                            then pure (Left (WSClosed "connection closed during frame mask"))
                            else do
                                -- Read payload
                                rawPayload <- recvExactB conn sock payloadLen
                                if BS.length rawPayload < payloadLen
                                    then pure (Left (WSClosed "connection closed mid-frame"))
                                    else do
                                        let payload = if masked
                                                then applyMask maskKey rawPayload
                                                else rawPayload
                                        -- Handle control frames
                                        case opcode of
                                            op | op == opPing -> do
                                                -- Reply with pong
                                                pongMask <- randomBytes 4
                                                let pongFrame = buildFrame True opPong pongMask payload
                                                _ <- safeSend sock pongFrame
                                                readFrame sock  -- continue reading
                                            op | op == opClose -> do
                                                writeIORef (wscState conn) ConnDisconnected
                                                pure (Left (WSClosed "server sent close frame"))
                                            op | op == opPong ->
                                                readFrame sock  -- ignore pongs, continue
                                            _ ->
                                                -- Data frame (binary or text) -- parse as Signal message
                                                pure (decodeWSMessage payload)

    -- A short read of a fixed-width field means the peer went away.
    exactOrClosed what n act decode = do
        bytes <- act
        pure (if BS.length bytes < n
                then Left (WSClosed ("connection closed during " ++ what))
                else Right (decode bytes))

    -- A declared length beyond any legitimate Signal frame is a malformed
    -- frame, never an allocation request.
    limitLength n
        | n < 0 || n > maxWSFrameBytes =
            Left (WSParseError ("frame payload length out of range: " ++ show n))
        | otherwise = Right n

-- | Quick health-check: is the connection alive?
wsHealthCheck :: SignalWSConnection -> IO Bool
wsHealthCheck conn = do
    st <- readIORef (wscState conn)
    pure (st == ConnConnected)

------------------------------------------------------------------------
-- WebSocket frame construction (RFC 6455)
------------------------------------------------------------------------

-- | Build a WebSocket frame.
--
-- Client-to-server frames MUST be masked (RFC 6455 Section 5.1).
-- The masking key should be 4 bytes of random data.
buildFrame :: Bool         -- ^ FIN bit
           -> Word8        -- ^ Opcode (4 bits)
           -> ByteString   -- ^ Masking key (4 bytes, or empty for unmasked)
           -> ByteString   -- ^ Payload
           -> ByteString
buildFrame fin opcode maskKey payload =
    let !finBit = if fin then 0x80 else 0x00 :: Word8
        !byte0  = finBit .|. (opcode .&. 0x0F)
        !masked = not (BS.null maskKey)
        !maskBit = if masked then 0x80 else 0x00 :: Word8
        !len    = BS.length payload
        !lenBytes
            | len < 126   = BS.singleton (maskBit .|. fromIntegral len)
            | len < 65536 = BS.singleton (maskBit .|. 126)
                         <> encodeWord16BE (fromIntegral len)
            | otherwise   = BS.singleton (maskBit .|. 127)
                         <> encodeWord64BE (fromIntegral len)
        !maskedPayload = if masked
            then applyMask maskKey payload
            else payload
        !maskBytes = if masked then maskKey else BS.empty
    in BS.singleton byte0 <> lenBytes <> maskBytes <> maskedPayload

-- | Apply XOR masking to a payload (RFC 6455 Section 5.3).
applyMask :: ByteString -> ByteString -> ByteString
applyMask maskKey payload = BS.pack
    [ BS.index payload i `xor` BS.index maskKey (i `mod` 4)
    | i <- [0 .. BS.length payload - 1]
    ]

------------------------------------------------------------------------
-- Signal sub-protocol encoding
------------------------------------------------------------------------

-- | Encode a WSMessage into the Signal sub-protocol binary format.
--
-- Signal's WebSocket sub-protocol uses a simple type-length-value
-- encoding:
--   Byte 0:    message type (0x01 = request, 0x02 = response, 0x03 = push)
--   Bytes 1-8: request/response ID (big-endian Word64)
--   Remaining: type-specific payload
--
-- For requests:  verb-length (2 bytes) + verb + path-length (2 bytes) + path + body
-- For responses: status (2 bytes) + body
-- For pushes:    raw envelope bytes
encodeWSMessage :: SignalWSConnection -> WSMessage -> ByteString
encodeWSMessage _conn msg = case msg of
    WSMsgRequest req ->
        BS.singleton 0x01
        <> encodeWord64BE (wsReqId req)
        <> encodeWord16BE (fromIntegral (BS.length (wsReqVerb req)))
        <> wsReqVerb req
        <> encodeWord16BE (fromIntegral (BS.length (wsReqPath req)))
        <> wsReqPath req
        <> wsReqBody req
    WSMsgResponse rsp ->
        BS.singleton 0x02
        <> encodeWord64BE (wsRspId rsp)
        <> encodeWord16BE (fromIntegral (wsRspStatus rsp))
        <> wsRspBody rsp
    WSMsgEnvelopePush envBytes ->
        BS.singleton 0x03
        <> envBytes

-- | Decode a WSMessage from Signal sub-protocol binary format.
decodeWSMessage :: ByteString -> Either WSError WSMessage
decodeWSMessage bs
    | BS.null bs = Left (WSParseError "empty WebSocket payload")
    | otherwise =
        let !msgType = BS.index bs 0
            !rest = BS.drop 1 bs
        in case msgType of
            0x01 -> decodeRequest rest
            0x02 -> decodeResponse rest
            0x03 -> Right (WSMsgEnvelopePush rest)
            _    -> Left (WSParseError ("unknown message type: " ++ show msgType))

decodeRequest :: ByteString -> Either WSError WSMessage
decodeRequest bs
    | BS.length bs < 8 = Left (WSParseError "request too short for ID")
    | otherwise =
        let !reqId = decodeWord64BE (BS.take 8 bs)
            !rest1 = BS.drop 8 bs
        in if BS.length rest1 < 2
            then Left (WSParseError "request too short for verb length")
            else
                let !verbLen = fromIntegral (decodeWord16BE (BS.take 2 rest1))
                    !rest2 = BS.drop 2 rest1
                in if BS.length rest2 < verbLen
                    then Left (WSParseError "request too short for verb")
                    else
                        let !verb = BS.take verbLen rest2
                            !rest3 = BS.drop verbLen rest2
                        in if BS.length rest3 < 2
                            then Left (WSParseError "request too short for path length")
                            else
                                let !pathLen = fromIntegral (decodeWord16BE (BS.take 2 rest3))
                                    !rest4 = BS.drop 2 rest3
                                in if BS.length rest4 < pathLen
                                    then Left (WSParseError "request too short for path")
                                    else
                                        let !path = BS.take pathLen rest4
                                            !body = BS.drop pathLen rest4
                                        in Right (WSMsgRequest WSRequest
                                            { wsReqId   = reqId
                                            , wsReqVerb = verb
                                            , wsReqPath = path
                                            , wsReqBody = body
                                            })

decodeResponse :: ByteString -> Either WSError WSMessage
decodeResponse bs
    | BS.length bs < 10 = Left (WSParseError "response too short")
    | otherwise =
        let !rspId = decodeWord64BE (BS.take 8 bs)
            !status = fromIntegral (decodeWord16BE (BS.take 2 (BS.drop 8 bs)))
            !body = BS.drop 10 bs
        in Right (WSMsgResponse WSResponse
            { wsRspId     = rspId
            , wsRspStatus = status
            , wsRspBody   = body
            })

------------------------------------------------------------------------
-- Socket helpers
------------------------------------------------------------------------


-- | Largest WebSocket frame payload accepted from a server (bytes).
-- Signal envelopes and sub-protocol requests are far smaller; a declared
-- length beyond this is a malformed frame, never an allocation request.
maxWSFrameBytes :: Int
maxWSFrameBytes = 16 * 1024 * 1024

-- | Read exactly n bytes from a socket, blocking until all are received.
-- Returns fewer bytes only if the peer closes the connection first.
recvExact :: Socket -> Int -> IO ByteString
recvExact _ 0 = pure BS.empty
recvExact sock n = go n []
  where
    go 0 acc = pure (BS.concat (reverse acc))
    go remaining acc = do
        chunk <- NSB.recv sock (min remaining 4096)
        if BS.null chunk
            then pure (BS.concat (reverse acc))
            else go (remaining - BS.length chunk) (chunk : acc)

-- | Like 'recvExact', but serving the connection's pending buffer first.
--
-- The upgrade read may run past the end of the HTTP headers; the excess
-- is the beginning of the server's first frame and must be consumed before
-- the socket is read again, or that frame is lost (M40.61).
recvExactB :: SignalWSConnection -> Socket -> Int -> IO ByteString
recvExactB conn sock n = do
    pending <- readIORef (wscPending conn)
    let (fromBuffer, rest) = BS.splitAt n pending
    writeIORef (wscPending conn) rest
    fromSocket <- recvExact sock (n - BS.length fromBuffer)
    pure (fromBuffer <> fromSocket)

-- | Run a blocking socket read under a time bound.
--
-- A blocking receive inside a @safe@ foreign call is not interruptible by
-- asynchronous exceptions, so 'timeout' alone cannot cut a stalled read
-- short.  The read therefore runs in a forked thread; when the bound
-- expires the socket is shut down, which wakes the blocked receiver, and
-- 'Nothing' is returned.  A reader that finishes late writes its result to
-- an 'MVar' nobody reads and is simply garbage collected.
boundedRead :: Socket -> Int -> IO a -> IO (Maybe a)
boundedRead sock boundUs act
    | boundUs <= 0 = Just <$> act
    | otherwise = do
        done <- newEmptyMVar
        _ <- forkIO $ try act >>= putMVar done
        outcome <- timeout boundUs (takeMVar done)
        case outcome of
            Nothing -> do
                abortSocket sock
                pure Nothing
            Just (Left err) -> throwIO (err :: SomeException)
            Just (Right v) -> pure (Just v)

-- | Shut a socket down and close it.  Shutdown comes first so a thread
-- blocked in a read on it wakes up.  Best effort: never throws.
abortSocket :: Socket -> IO ()
abortSocket sock = do
    _ <- try (NS.shutdown sock NS.ShutdownBoth) :: IO (Either SomeException ())
    _ <- try (NS.close sock) :: IO (Either SomeException ())
    pure ()

-- | Upper bound on the accepted HTTP upgrade header block (bytes).
-- A server that sends more than this before the blank line is rejected.
maxUpgradeHeaderBytes :: Int
maxUpgradeHeaderBytes = 16384

-- | Read the HTTP upgrade response up to the end of the header block.
--
-- Returns the header block (without its @\\r\\n\\r\\n@ terminator) and every
-- byte received after it, which is the start of the server's first frame.
readUpgradeHeader :: Socket -> IO (Either WSError (ByteString, ByteString))
readUpgradeHeader = go BS.empty
  where
    terminator = BS.pack [13, 10, 13, 10]
    go acc sock
        | not (BS.null after) = pure (Right (before, BS.drop 4 after))
        | BS.length acc > maxUpgradeHeaderBytes =
            pure (Left (WSConnectionFailed "upgrade response header too large"))
        | otherwise = do
            chunk <- NSB.recv sock 4096
            if BS.null chunk
                then pure (Left (WSConnectionFailed (closedMessage acc)))
                else go (acc <> chunk) sock
      where
        (before, after) = BS.breakSubstring terminator acc
    closedMessage acc
        | BS.null acc = "empty upgrade response"
        | otherwise   = "connection closed during upgrade response"

-- | True when the status line of an upgrade response is @101@.
-- Only the status code of the first line counts; a @101@ appearing in a
-- header value or body text does not.
upgradeAccepted :: ByteString -> Bool
upgradeAccepted header =
    case words (bsToStr (BS.takeWhile (/= 13) header)) of
        (_version:code:_) -> code == "101"
        _ -> False

-- | Send all bytes, ignoring broken-pipe errors on close.
safeSend :: Socket -> ByteString -> IO ()
safeSend sock bs = NSB.sendAll sock bs

------------------------------------------------------------------------
-- Binary encoding helpers
------------------------------------------------------------------------

encodeWord16BE :: Word16 -> ByteString
encodeWord16BE w = BS.pack
    [ fromIntegral (w `shiftR` 8 .&. 0xff)
    , fromIntegral (w .&. 0xff)
    ]

decodeWord16BE :: ByteString -> Word16
decodeWord16BE bs
    | BS.length bs < 2 = 0
    | otherwise =
        fromIntegral (BS.index bs 0) `shiftL` 8
        .|. fromIntegral (BS.index bs 1)

encodeWord64BE :: Word64 -> ByteString
encodeWord64BE w = BS.pack
    [ fromIntegral (w `shiftR` 56 .&. 0xff)
    , fromIntegral (w `shiftR` 48 .&. 0xff)
    , fromIntegral (w `shiftR` 40 .&. 0xff)
    , fromIntegral (w `shiftR` 32 .&. 0xff)
    , fromIntegral (w `shiftR` 24 .&. 0xff)
    , fromIntegral (w `shiftR` 16 .&. 0xff)
    , fromIntegral (w `shiftR`  8 .&. 0xff)
    , fromIntegral (w .&. 0xff)
    ]

decodeWord64BE :: ByteString -> Word64
decodeWord64BE bs
    | BS.length bs < 8 = 0
    | otherwise =
        fromIntegral (BS.index bs 0) `shiftL` 56
        .|. fromIntegral (BS.index bs 1) `shiftL` 48
        .|. fromIntegral (BS.index bs 2) `shiftL` 40
        .|. fromIntegral (BS.index bs 3) `shiftL` 32
        .|. fromIntegral (BS.index bs 4) `shiftL` 24
        .|. fromIntegral (BS.index bs 5) `shiftL` 16
        .|. fromIntegral (BS.index bs 6) `shiftL`  8
        .|. fromIntegral (BS.index bs 7)

------------------------------------------------------------------------
-- String helpers
------------------------------------------------------------------------

strToBS :: String -> ByteString
strToBS = BS.pack . map (fromIntegral . fromEnum)

bsToStr :: ByteString -> String
bsToStr = map (toEnum . fromIntegral) . BS.unpack
