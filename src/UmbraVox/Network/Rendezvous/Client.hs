-- SPDX-License-Identifier: Apache-2.0
-- | Rendezvous service client (MVP-NET-03, D05-B).
--
-- The client side of the opt-in private rendezvous protocol.  It is
-- deliberately transport-thin: one request, one bounded response frame.
--
-- == Trust model
--
-- The service is /untrusted/.  It sees only an opaque capability-derived
-- lookup key, the record owner's public key and the encrypted payload; it
-- never sees a display name, a stable fingerprint or the capability.  A
-- client must therefore:
--
--   * verify every returned record's signature, namespace, freshness and
--     bounds before using it ('verifiedLookupRecords');
--   * treat endpoint hints as untrusted and never auto-connect from them;
--   * bound every frame ('rendezvousMaxMessageSize') and time out.
--
-- Nothing here authenticates identity: an invitation capability is the
-- only authorization, and record signatures bind the payload to the
-- owner's long-term key.
module UmbraVox.Network.Rendezvous.Client
    ( -- * Targets
      RendezvousTarget(..)
    , defaultRendezvousTarget
      -- * Errors
    , RendezvousClientError(..)
      -- * Operations
    , publishRecord
    , lookupRecords
    , lookupVerifiedRecords
      -- * Record verification
    , verifiedLookupRecords
      -- * Endpoint payloads
    , encodeEndpointPayload
    , decodeEndpointPayload
    , decodeEndpointPayloads
      -- * Framing (exported for tests)
    , parseFrameHeader
    , buildFrame
    , frameHeaderSize
    ) where

import Control.Exception (SomeException, finally, try)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.Word (Word8, Word32, Word64)

import UmbraVox.Identity.Pin (InvEndpoint(..))
import UmbraVox.Network.DHT.Record
    ( RecordError(..), SignedRecord(..), verifyRecord )
import UmbraVox.Network.Rendezvous
    ( RendezvousConfig(..), RendezvousError(..), RendezvousMessage(..)
    , decodeResponse, defaultRendezvousConfig, encodeLookup, encodeRegister
    , rendezvousMaxMessageSize )
import UmbraVox.Network.Transport (TCPTransport, close, connect, recv, send)
import UmbraVox.Protocol.Encoding (putWord16BE)

-- | A rendezvous service endpoint.
data RendezvousTarget = RendezvousTarget
    { rtHost :: !String
    , rtPort :: !Int
    , rtNamespace :: !ByteString
      -- ^ Expected record namespace; records in any other namespace are
      -- dropped even if their signature is valid.
    } deriving stock (Eq, Show)

-- | Default project rendezvous endpoint (opt-in; never required).
--
-- The hostname is intentionally not resolved here: callers must obtain
-- explicit consent before contacting any project-operated service.
defaultRendezvousTarget :: RendezvousTarget
defaultRendezvousTarget = RendezvousTarget
    { rtHost = "rendezvous.umbravox.org"
    , rtPort = 8443
    , rtNamespace = "rendezvous"
    }

-- | Fail-closed client errors.
data RendezvousClientError
    = RendezvousTransport !String
      -- ^ Connect, send or receive failure.
    | RendezvousProtocolError !RendezvousError
      -- ^ Malformed or unexpected response frame.
    | RendezvousServiceError !RendezvousError
      -- ^ The service answered with an ERROR frame.
    | RendezvousRecordInvalid !RecordError
      -- ^ A returned record failed signature/freshness verification.
    | RendezvousResponseTooLarge
      -- ^ A frame exceeded the hard bound.
    deriving stock (Eq, Show)

------------------------------------------------------------------------
-- Endpoint payload codec
------------------------------------------------------------------------

-- | Payload magic for a rendezvous endpoint record.
endpointMagic :: ByteString
endpointMagic = "UVEP1"

endpointVersion :: Word8
endpointVersion = 1

-- | Encode a reachable endpoint as a signed-record payload.
--
-- > "UVEP1" || version(1) || hostLen(1) || host || port(2 BE)
encodeEndpointPayload :: InvEndpoint -> ByteString
encodeEndpointPayload (InvEndpoint host port) =
    endpointMagic
        <> BS.singleton endpointVersion
        <> BS.singleton (fromIntegral (BS.length hostB))
        <> hostB
        <> putWord16BE port
  where
    hostB = C8.pack host

-- | Strictly decode an endpoint payload.  Rejects wrong magic, unknown
-- version, bad lengths, empty hosts and out-of-range ports.
decodeEndpointPayload :: ByteString -> Maybe InvEndpoint
decodeEndpointPayload bs
    | BS.length bs < magicLen + 1 + 1 + 2 = Nothing
    | BS.take magicLen bs /= endpointMagic = Nothing
    | BS.index bs magicLen /= endpointVersion = Nothing
    | otherwise =
        -- M40.48: the offsets below assumed a six-byte magic, but "UVEP1" is
        -- five bytes, so every well-formed payload decoded to Nothing.  Derive
        -- the offsets from the magic instead of hard-coding them.
        let hostLen = fromIntegral (BS.index bs (magicLen + 1)) :: Int
            rest = BS.drop (magicLen + 2) bs
        in if hostLen == 0 || BS.length rest /= hostLen + 2
            then Nothing
            else
                let host = C8.unpack (BS.take hostLen rest)
                    port = fromIntegral (BS.index rest hostLen) * 256
                         + fromIntegral (BS.index rest (hostLen + 1)) :: Int
                in if null host || port < 1 || port > 65535
                    then Nothing
                    else Just (InvEndpoint host (fromIntegral port))
  where
    magicLen = BS.length endpointMagic

-- | Decode a payload carrying one or more 'encodeEndpointPayload' entries.
-- Fails closed unless the whole payload is a sequence of well-formed
-- entries; at least one entry is required.
decodeEndpointPayloads :: ByteString -> Maybe [InvEndpoint]
decodeEndpointPayloads = go []
  where
    go acc bs
        | BS.null bs = case reverse acc of
            [] -> Nothing
            eps -> Just eps
        | otherwise = case entryLen bs of
            Nothing -> Nothing
            Just n -> case decodeEndpointPayload (BS.take n bs) of
                Nothing -> Nothing
                Just ep -> go (ep : acc) (BS.drop n bs)
    entryLen bs
        | BS.length bs < magicLen + 2 = Nothing
        | BS.take magicLen bs /= endpointMagic = Nothing
        | BS.index bs magicLen /= endpointVersion = Nothing
        | otherwise =
            let hostLen = fromIntegral (BS.index bs (magicLen + 1)) :: Int
            in if hostLen == 0 then Nothing else Just (magicLen + 2 + hostLen + 2)
    magicLen = BS.length endpointMagic

------------------------------------------------------------------------
-- Framing
------------------------------------------------------------------------

-- | Fixed frame header size: magic(6) + version(1) + type(1) + length(4).
frameHeaderSize :: Int
frameHeaderSize = 12

-- | Build a frame with the given type and payload.
buildFrame :: Word8 -> ByteString -> ByteString
buildFrame ty payload =
    "UVREN1"
        <> BS.singleton 1
        <> BS.singleton ty
        <> word32 (fromIntegral (BS.length payload))
        <> payload
  where
    word32 :: Word32 -> ByteString
    word32 w = BS.pack
        [ fromIntegral ((w `div` 0x1000000) `mod` 0x100)
        , fromIntegral ((w `div` 0x10000) `mod` 0x100)
        , fromIntegral ((w `div` 0x100) `mod` 0x100)
        , fromIntegral (w `mod` 0x100)
        ]

-- | Parse a frame header into (type, payload length).
--
-- Rejects wrong magic, wrong version and payload lengths that exceed the
-- hard frame bound.
parseFrameHeader :: ByteString -> Maybe (Word8, Int)
parseFrameHeader bs
    | BS.length bs < frameHeaderSize = Nothing
    | BS.take 6 bs /= "UVREN1" = Nothing
    | BS.index bs 6 /= 1 = Nothing
    | otherwise =
        let len = fromIntegral (word32At bs 8) :: Int
        in if len < 0 || len > rendezvousMaxMessageSize - frameHeaderSize
            then Nothing
            else Just (BS.index bs 7, len)
  where
    word32At b i = foldl (\acc w -> acc * 256 + fromIntegral w) 0
        (BS.unpack (BS.take 4 (BS.drop i b))) :: Word32

-- | Receive exactly @n@ bytes; an empty result means EOF.
recvAll :: TCPTransport -> Int -> IO ByteString
recvAll _ 0 = pure BS.empty
recvAll t n = do
    chunk <- recv t n
    if BS.null chunk
        then pure BS.empty
        else do
            rest <- recvAll t (n - BS.length chunk)
            pure (chunk <> rest)

-- | Receive one complete frame, enforcing the hard size bound.
recvFrame :: TCPTransport -> IO (Either RendezvousClientError ByteString)
recvFrame t = do
    header <- recvAll t frameHeaderSize
    if BS.length header /= frameHeaderSize
        then pure (Left (RendezvousTransport "connection closed before frame header"))
        else case parseFrameHeader header of
            Nothing -> pure (Left (RendezvousProtocolError RendezvousMalformed))
            Just (_, len) -> do
                body <- recvAll t len
                if BS.length body /= len
                    then pure (Left (RendezvousTransport "connection closed mid-frame"))
                    else if frameHeaderSize + len > rendezvousMaxMessageSize
                        then pure (Left RendezvousResponseTooLarge)
                        else pure (Right (header <> body))

-- | Run one request/response exchange against a rendezvous service.
exchange
    :: RendezvousTarget
    -> ByteString
    -> IO (Either RendezvousClientError RendezvousMessage)
exchange target request = do
    er <- try (do
        t <- connect (rtHost target) (rtPort target)
        result <- (do
            send t request
            recvFrame t) `finally` close t
        pure result) :: IO (Either SomeException (Either RendezvousClientError ByteString))
    case er of
        Left e -> pure (Left (RendezvousTransport (show e)))
        Right (Left e) -> pure (Left e)
        Right (Right frame) -> pure $ case decodeResponse frame of
            Left e -> Left (RendezvousProtocolError e)
            Right msg -> Right msg

------------------------------------------------------------------------
-- Operations
------------------------------------------------------------------------

-- | Publish a signed record under an opaque lookup key.
--
-- The record must already be signed and must carry the target namespace;
-- the service performs its own namespace, signature, freshness and replay
-- checks and answers 'OK' or 'Error'.
publishRecord
    :: RendezvousTarget
    -> ByteString          -- ^ opaque lookup key
    -> SignedRecord        -- ^ signed record
    -> IO (Either RendezvousClientError ())
publishRecord target key record = do
    er <- exchange target (encodeRegister key record)
    pure $ case er of
        Left e -> Left e
        Right OK -> Right ()
        Right (Error e) -> Left (RendezvousServiceError e)
        Right _ -> Left (RendezvousProtocolError RendezvousMalformed)

-- | Look up the records stored under an opaque key.
--
-- The returned records are /not/ verified by this function; callers must
-- use 'lookupVerifiedRecords' (or 'verifiedLookupRecords') before acting
-- on any endpoint hint.
lookupRecords
    :: RendezvousTarget
    -> ByteString
    -> IO (Either RendezvousClientError [SignedRecord])
lookupRecords target key = do
    er <- exchange target (encodeLookup key)
    pure $ case er of
        Left e -> Left e
        Right (Response records) -> Right records
        Right (Error e) -> Left (RendezvousServiceError e)
        Right _ -> Left (RendezvousProtocolError RendezvousMalformed)

-- | Like 'lookupRecords' but verifies every record before returning it.
lookupVerifiedRecords
    :: RendezvousTarget
    -> ByteString
    -> Word64               -- ^ current POSIX seconds
    -> IO (Either RendezvousClientError [SignedRecord])
lookupVerifiedRecords target key now = do
    er <- lookupRecords target key
    case er of
        Left e -> pure (Left e)
        Right records -> do
            verified <- verifiedLookupRecords
                (defaultRendezvousConfig { rvNamespace = rtNamespace target })
                now records
            pure (Right verified)

-- | Keep only records that are fresh, correctly signed and in the expected
-- namespace.  Invalid records are dropped rather than failing the whole
-- lookup: one poisoned record must not hide the others.
verifiedLookupRecords
    :: RendezvousConfig -> Word64 -> [SignedRecord] -> IO [SignedRecord]
verifiedLookupRecords cfg now = foldr step (pure [])
  where
    step r acc
        | srNamespace r /= rvNamespace cfg = acc
        | otherwise = do
            ok <- verifyRecord r now
            case ok of
                Left _ -> acc
                Right () -> (r :) <$> acc
