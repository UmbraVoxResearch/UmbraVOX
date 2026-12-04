-- SPDX-License-Identifier: Apache-2.0
-- | Authenticated DHT records (MVP-NET-DHT, DHT-NET:M24.4 / M40).
--
-- Every value stored in the peer-operated DHT is a signed record:
--
--   * The owner signs a canonical encoding with their Ed25519 identity key.
--   * The record carries a namespace, a monotonic timestamp, an expiry and
--     a random nonce.  Verification enforces signature, freshness window,
--     TTL bound, namespace and size limits.
--   * Lookup keys are opaque: @SHA-256(domain || namespace || capability)@.
--     No stable fingerprint, display name or private address is published.
--
-- This module does not route, bootstrap or authenticate a transport; it is
-- the record layer used by the authenticated RPC/dispatch path.  Bootstrap
-- nodes and routing peers learn only what the record reveals; no anonymity,
-- Sybil resistance or global-deletion guarantee is claimed.
module UmbraVox.Network.DHT.Record
    ( -- * Records
      SignedRecord(..)
    , RecordError(..)
      -- * Bounds
    , recordMaxSize
    , recordMaxPayload
    , recordMaxNamespace
    , recordMaxTTL
    , recordMaxFutureSkew
      -- * Construction and verification
    , signRecord
    , verifyRecord
      -- * Encoding
    , encodeRecord
    , decodeRecord
      -- * Opaque lookup
    , recordLookupKey
      -- * Replay protection
    , ReplayWindow
    , newReplayWindow
    , replayWindowCapacity
    , checkAndRecord
    ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.List (foldl)
import Data.Word (Word8, Word16, Word64)

import qualified UmbraVox.Crypto.Generated.FFI.Ed25519Extended as Ed25519FFI
import qualified UmbraVox.Crypto.Generated.FFI.SHA256 as SHA256FFI
import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Protocol.Encoding (putWord16BE, putWord64BE)

-- | Bounds.
recordMaxSize, recordMaxPayload, recordMaxNamespace :: Int
recordMaxSize = 2048
recordMaxPayload = 1024
recordMaxNamespace = 64

-- | Maximum record lifetime in seconds (24 hours).
recordMaxTTL :: Word64
recordMaxTTL = 86400

-- | Allowed clock skew into the future in seconds.
recordMaxFutureSkew :: Word64
recordMaxFutureSkew = 300

recordMagic :: ByteString
recordMagic = "UVDHT1"

recordVersion :: Word8
recordVersion = 1

nonceLen, sigLen :: Int
nonceLen = 16
sigLen = 64

-- | An authenticated DHT record.
data SignedRecord = SignedRecord
    { srNamespace  :: !ByteString  -- ^ 1..64 bytes
    , srOwner      :: !ByteString  -- ^ 32-byte Ed25519 public key
    , srTimestamp  :: !Word64      -- ^ POSIX seconds
    , srExpiry     :: !Word64      -- ^ POSIX seconds
    , srPayload    :: !ByteString  -- ^ <= 1024 bytes
    , srNonce      :: !ByteString  -- ^ 16 bytes, unique per record
    , srSignature  :: !ByteString  -- ^ 64-byte Ed25519 signature
    } deriving stock (Eq, Show)

-- | Fail-closed record errors.
data RecordError
    = RecordMalformed !String
    | RecordBadSignature
    | RecordExpired
    | RecordNotYetValid
    | RecordTTLTooLong
    | RecordReplay
    | RecordWindowFull
    | RecordTooLarge
    deriving stock (Eq, Show)

------------------------------------------------------------------------
-- Encoding
------------------------------------------------------------------------

-- | Unsigned canonical body.
recordBody :: ByteString -> ByteString -> Word64 -> Word64 -> ByteString -> ByteString -> ByteString
recordBody ns owner ts expiry payload nonce =
    recordMagic
        <> BS.singleton recordVersion
        <> BS.singleton (fromIntegral (BS.length ns)) <> ns
        <> owner
        <> putWord64BE ts
        <> putWord64BE expiry
        <> putWord16BE (fromIntegral (BS.length payload)) <> payload
        <> nonce

-- | Encode a signed record.
encodeRecord :: SignedRecord -> ByteString
encodeRecord r =
    recordBody (srNamespace r) (srOwner r) (srTimestamp r) (srExpiry r)
        (srPayload r) (srNonce r)
        <> srSignature r

-- | Strictly decode a record (signature is verified separately).
decodeRecord :: ByteString -> Either RecordError SignedRecord
decodeRecord bs
    | BS.null bs = Left (RecordMalformed "empty record")
    | BS.length bs > recordMaxSize = Left RecordTooLarge
    | BS.length bs < 6 + 1 + 1 + 32 + 8 + 8 + 2 + nonceLen + sigLen =
        Left (RecordMalformed "truncated record")
    | BS.take 6 bs /= recordMagic = Left (RecordMalformed "bad magic")
    | BS.index bs 6 /= recordVersion = Left (RecordMalformed "unsupported version")
    | otherwise =
        let nsLen = fromIntegral (BS.index bs 7) :: Int
        in if nsLen == 0 || nsLen > recordMaxNamespace
            then Left (RecordMalformed "bad namespace length")
            else
                let ns = BS.take nsLen (BS.drop 8 bs)
                    owner = BS.take 32 (BS.drop (8 + nsLen) bs)
                    ts = word64 (BS.take 8 (BS.drop (40 + nsLen) bs))
                    expiry = word64 (BS.take 8 (BS.drop (48 + nsLen) bs))
                    payloadLen = fromIntegral (word16 (BS.take 2 (BS.drop (56 + nsLen) bs))) :: Int
                    rest0 = BS.drop (58 + nsLen) bs
                in if payloadLen > recordMaxPayload
                    then Left RecordTooLarge
                    else if BS.length rest0 /= payloadLen + nonceLen + sigLen
                        then Left (RecordMalformed "inconsistent lengths")
                        else
                            let payload = BS.take payloadLen rest0
                                nonce = BS.take nonceLen (BS.drop payloadLen rest0)
                                sig = BS.take sigLen (BS.drop (payloadLen + nonceLen) rest0)
                            in Right SignedRecord
                                { srNamespace = ns
                                , srOwner = owner
                                , srTimestamp = ts
                                , srExpiry = expiry
                                , srPayload = payload
                                , srNonce = nonce
                                , srSignature = sig
                                }
  where
    word16 b = foldl (\acc w -> acc * 256 + fromIntegral w) 0 (BS.unpack b) :: Word16
    word64 b = foldl (\acc w -> acc * 256 + fromIntegral w) 0 (BS.unpack b) :: Word64

------------------------------------------------------------------------
-- Signing and verification
------------------------------------------------------------------------

-- | Sign a record with the owner's Ed25519 secret key.
signRecord
    :: ByteString      -- ^ namespace
    -> ByteString      -- ^ owner Ed25519 secret key (32 bytes)
    -> Word64          -- ^ timestamp
    -> Word64          -- ^ expiry
    -> ByteString      -- ^ payload
    -> IO (Either RecordError SignedRecord)
signRecord ns secret ts expiry payload
    | BS.null ns || BS.length ns > recordMaxNamespace =
        pure (Left (RecordMalformed "bad namespace"))
    | BS.length secret /= 32 = pure (Left (RecordMalformed "bad owner secret"))
    | BS.null payload || BS.length payload > recordMaxPayload =
        pure (Left RecordTooLarge)
    | expiry <= ts = pure (Left (RecordMalformed "expiry must be after timestamp"))
    | expiry - ts > recordMaxTTL = pure (Left RecordTTLTooLong)
    | otherwise = do
        owner <- Ed25519FFI.ed25519PublicKey secret
        nonce <- randomBytes nonceLen
        let body = recordBody ns owner ts expiry payload nonce
        sig <- Ed25519FFI.ed25519Sign secret body
        pure (Right SignedRecord
            { srNamespace = ns
            , srOwner = owner
            , srTimestamp = ts
            , srExpiry = expiry
            , srPayload = payload
            , srNonce = nonce
            , srSignature = sig
            })

-- | Verify signature, bounds and freshness against @now@.
verifyRecord :: SignedRecord -> Word64 -> IO (Either RecordError ())
verifyRecord r now
    | BS.null (srNamespace r) || BS.length (srNamespace r) > recordMaxNamespace =
        pure (Left (RecordMalformed "bad namespace"))
    | BS.length (srOwner r) /= 32 =
        pure (Left (RecordMalformed "bad owner key"))
    | BS.null (srPayload r) || BS.length (srPayload r) > recordMaxPayload =
        pure (Left RecordTooLarge)
    | BS.length (srNonce r) /= nonceLen || BS.length (srSignature r) /= sigLen =
        pure (Left (RecordMalformed "bad nonce or signature length"))
    | srExpiry r <= srTimestamp r =
        pure (Left (RecordMalformed "expiry must be after timestamp"))
    | srExpiry r - srTimestamp r > recordMaxTTL =
        pure (Left RecordTTLTooLong)
    | srTimestamp r > now + recordMaxFutureSkew = pure (Left RecordNotYetValid)
    | srExpiry r <= now = pure (Left RecordExpired)
    | otherwise = do
        ok <- Ed25519FFI.ed25519Verify (srOwner r)
            (recordBody (srNamespace r) (srOwner r) (srTimestamp r) (srExpiry r)
                (srPayload r) (srNonce r))
            (srSignature r)
        pure (if ok then Right () else Left RecordBadSignature)

------------------------------------------------------------------------
-- Opaque lookup keys
------------------------------------------------------------------------

-- | Derive an opaque lookup key from a namespace and a high-entropy
-- capability.  The capability is shared only through an invitation; it is
-- never published in the record itself.
recordLookupKey :: ByteString -> ByteString -> IO ByteString
recordLookupKey ns capability
    | BS.null ns || BS.length ns > recordMaxNamespace =
        ioError (userError "recordLookupKey: bad namespace")
    | BS.null capability || BS.length capability > 128 =
        ioError (userError "recordLookupKey: bad capability")
    | otherwise =
        SHA256FFI.sha256 ("UmbraVox-DHT-RecordKey-v1" <> ns <> capability)

------------------------------------------------------------------------
-- Replay window
------------------------------------------------------------------------

-- | Bounded per-(namespace, owner) replay window.
--
-- A record is accepted only if its timestamp is strictly greater than the
-- last accepted timestamp for the same (namespace, owner) and its nonce has
-- not been seen.  The window is bounded; when full it fails closed rather
-- than growing without limit.
newtype ReplayWindow = ReplayWindow
    (IORef (Map.Map (ByteString, ByteString) (Word64, Set.Set ByteString)))

-- | Maximum tracked (namespace, owner) pairs.
replayWindowCapacity :: Int
replayWindowCapacity = 512

-- | Maximum nonces remembered per owner.
replayNonceCapacity :: Int
replayNonceCapacity = 64

-- | Create an empty replay window.
newReplayWindow :: IO ReplayWindow
newReplayWindow = ReplayWindow <$> newIORef Map.empty

-- | Verify freshness/replay and record the acceptance.
--
-- The signature must already have been verified by 'verifyRecord'; this
-- function only tracks monotonic timestamps and nonces.
checkAndRecord :: ReplayWindow -> SignedRecord -> IO (Either RecordError ())
checkAndRecord (ReplayWindow ref) r = do
    window <- readIORef ref
    let key = (srNamespace r, srOwner r)
    case Map.lookup key window of
        Just (lastTs, nonces)
            | srTimestamp r <= lastTs -> pure (Left RecordReplay)
            | Set.member (srNonce r) nonces -> pure (Left RecordReplay)
            | otherwise -> do
                let nonces' = Set.insert (srNonce r) (trimNonces nonces)
                writeIORef ref (Map.insert key (srTimestamp r, nonces') window)
                pure (Right ())
        Nothing
            | Map.size window >= replayWindowCapacity -> pure (Left RecordWindowFull)
            | otherwise -> do
                writeIORef ref (Map.insert key (srTimestamp r, Set.singleton (srNonce r)) window)
                pure (Right ())
  where
    trimNonces s
        | Set.size s >= replayNonceCapacity = Set.deleteMin s
        | otherwise = s
