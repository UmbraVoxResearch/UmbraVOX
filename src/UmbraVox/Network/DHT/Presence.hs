-- SPDX-License-Identifier: Apache-2.0
-- | Encrypted presence records with per-epoch slots (presence v2).
--
-- Owner decision 2026-12-16 (T04 package 1, `doc/recovery/OWNER-DECISIONS.md`
-- "T04 connectivity"): presence records are encrypted and their lookup keys
-- rotate.  Design and review status: @doc/recovery/PRESENCE-V2.md@.
--
-- Finding it fixes: version 1 records were signed by the owner's long-term
-- identity key and carried the endpoints in plaintext under a lookup key
-- fixed for the life of the invitation, so every node storing or returning
-- one saw the identity key next to the addresses, and could follow the slot
-- over time.
--
-- A slot is one direction of one invitation: the invitee publishes, the
-- inviter looks up; both hold the 32-byte capability C.  For each epoch e
-- (one hour):
--
-- > PRK      = HKDF-Extract(salt = "UmbraVox_PresenceSlot_v2", IKM = C)
-- > seed_e   = HKDF-Expand(PRK, "slot-sign" || BE64(e), 32)   -- Ed25519 seed
-- > encKey_e = HKDF-Expand(PRK, "slot-enc"  || BE64(e), 32)   -- AES-256-GCM key
-- > slotPub  = Ed25519 public key of seed_e
-- > K_e      = SHA-256("UmbraVox-DHT-PresenceSlot-v2" || slotPub)  -- DHT key
--
-- The stored value is a 'SignedRecord' in 'presenceNamespace' whose owner is
-- slotPub (not the identity) and whose payload is
--
-- > nonce(12) || AES-256-GCM(encKey_e, nonce, AAD, inner) || tag(16)
-- > AAD   = namespace || slotPub || BE64(e)
-- > inner = idSig(64) || endpoints
-- > idSig = Ed25519(identity secret, "UmbraVox_PresenceInner_v2" || slotPub
-- >                 || BE64(timestamp) || BE64(expiry) || endpoints)
--
-- A storer checks that the key it is asked to store under is K for the
-- record's owner, so only holders of C can write a slot; it sees a random
-- per-epoch key, times and a ciphertext.  The inviter derives the same slot,
-- opens the record and checks idSig against the identity it pinned.
module UmbraVox.Network.DHT.Presence
    ( presenceNamespace
    , presenceEpochSeconds
    , presenceEpoch
    , SlotKeys(..)
    , deriveSlotKeys
    , slotStorageKey
    , sealPresence
    , openPresence
    , presenceMaxEndpoints
    ) where

import Data.Bits (shiftR)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Word (Word64)

import qualified UmbraVox.Crypto.Generated.FFI.Ed25519Extended as Ed25519FFI
import qualified UmbraVox.Crypto.Generated.FFI.GCM as GCMFFI
import qualified UmbraVox.Crypto.Generated.FFI.HKDF as HKDFFFI
import qualified UmbraVox.Crypto.Generated.FFI.SHA256 as SHA256FFI
import UmbraVox.Crypto.ConstantTime (constantEq)
import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Network.DHT.Record
    ( RecordError(..), SignedRecord(..), decodeRecord, recordMaxPayload
    , signRecord, verifyRecord )

-- | Namespace of presence v2 records (the DHT stores nothing else).
presenceNamespace :: ByteString
presenceNamespace = "uv-presence-v2"

-- | Length of a slot epoch in seconds.
presenceEpochSeconds :: Word64
presenceEpochSeconds = 3600

-- | The epoch of a POSIX time.
presenceEpoch :: Word64 -> Word64
presenceEpoch now = now `div` presenceEpochSeconds

-- | The keys of one slot in one epoch.  Secret: 'skSignSeed', 'skEncKey'.
data SlotKeys = SlotKeys
    { skEpoch      :: !Word64
    , skSignSeed   :: !ByteString  -- ^ Ed25519 seed of the slot (32 bytes)
    , skSignPub    :: !ByteString  -- ^ slot public key (the record owner)
    , skEncKey     :: !ByteString  -- ^ AES-256-GCM key (32 bytes)
    , skStorageKey :: !ByteString  -- ^ DHT key K (32 bytes)
    }

nonceLen, tagLen, sigLen :: Int
nonceLen = 12
tagLen = 16
sigLen = 64

-- | Largest endpoint payload a record can carry.
presenceMaxEndpoints :: Int
presenceMaxEndpoints = recordMaxPayload - nonceLen - tagLen - sigLen

be64 :: Word64 -> ByteString
be64 w = BS.pack [fromIntegral (w `shiftR` s) | s <- [56, 48 .. 0]]

-- | Derive a slot's keys for an epoch; 'Nothing' unless the capability is
-- 32 bytes.
deriveSlotKeys :: ByteString -> Word64 -> IO (Maybe SlotKeys)
deriveSlotKeys capability epoch
    | BS.length capability /= 32 = pure Nothing
    | otherwise = do
        prk <- HKDFFFI.hkdfSHA256Extract "UmbraVox_PresenceSlot_v2" capability
        seed <- HKDFFFI.hkdfSHA256Expand prk ("slot-sign" <> be64 epoch) 32
        enc <- HKDFFFI.hkdfSHA256Expand prk ("slot-enc" <> be64 epoch) 32
        pub <- Ed25519FFI.ed25519PublicKey seed
        key <- slotStorageKey pub
        pure (Just SlotKeys
            { skEpoch = epoch, skSignSeed = seed, skSignPub = pub
            , skEncKey = enc, skStorageKey = key })

-- | The DHT key a slot public key may be stored under.
slotStorageKey :: ByteString -> IO ByteString
slotStorageKey pub = SHA256FFI.sha256 ("UmbraVox-DHT-PresenceSlot-v2" <> pub)

aadFor :: SlotKeys -> ByteString
aadFor keys = presenceNamespace <> skSignPub keys <> be64 (skEpoch keys)

innerMessage :: ByteString -> Word64 -> Word64 -> ByteString -> ByteString
innerMessage slotPub ts expiry endpoints =
    "UmbraVox_PresenceInner_v2" <> slotPub <> be64 ts <> be64 expiry <> endpoints

-- | Seal a presence record for the slot of @capability@ in the epoch of
-- @now@: returns the DHT key and the record.
sealPresence
    :: ByteString      -- ^ owner identity Ed25519 secret seed (32 bytes)
    -> ByteString      -- ^ capability (32 bytes)
    -> Word64          -- ^ now (POSIX seconds)
    -> Word64          -- ^ lifetime in seconds
    -> ByteString      -- ^ endpoint payload
    -> IO (Either RecordError (ByteString, SignedRecord))
sealPresence identitySecret capability now ttl endpoints
    | BS.length identitySecret /= 32 = pure (Left (RecordMalformed "bad identity secret"))
    | BS.null endpoints || BS.length endpoints > presenceMaxEndpoints =
        pure (Left RecordTooLarge)
    | ttl == 0 = pure (Left (RecordMalformed "expiry must be after timestamp"))
    | otherwise = do
        mKeys <- deriveSlotKeys capability (presenceEpoch now)
        case mKeys of
            Nothing -> pure (Left (RecordMalformed "bad capability"))
            Just keys -> do
                let expiry = now + ttl
                idSig <- Ed25519FFI.ed25519Sign identitySecret
                    (innerMessage (skSignPub keys) now expiry endpoints)
                nonce <- randomBytes nonceLen
                (ct, tag) <- GCMFFI.gcmEncrypt (skEncKey keys) nonce (aadFor keys)
                    (idSig <> endpoints)
                er <- signRecord presenceNamespace (skSignSeed keys) now expiry
                    (nonce <> ct <> tag)
                pure (fmap (\r -> (skStorageKey keys, r)) er)

-- | Open a raw value found under a slot's key: the record must be a fresh,
-- well-signed presence v2 record owned by the slot key, it must decrypt
-- under the slot's key, and its inner signature must verify under the
-- pinned identity.  Returns the endpoint payload; fails closed otherwise.
openPresence
    :: ByteString      -- ^ pinned owner identity Ed25519 public key
    -> SlotKeys
    -> Word64          -- ^ now (POSIX seconds)
    -> ByteString      -- ^ raw value
    -> IO (Either RecordError ByteString)
openPresence pinned keys now raw =
    case decodeRecord raw of
        Left e -> pure (Left e)
        Right record
            | srNamespace record /= presenceNamespace ->
                pure (Left (RecordMalformed "not a presence record"))
            | not (constantEq (srOwner record) (skSignPub keys)) ->
                pure (Left (RecordMalformed "not this slot"))
            | BS.length (srPayload record) < nonceLen + sigLen + tagLen ->
                pure (Left (RecordMalformed "presence payload too short"))
            | otherwise -> do
                vr <- verifyRecord record now
                case vr of
                    Left e -> pure (Left e)
                    Right () -> do
                        let p = srPayload record
                            nonce = BS.take nonceLen p
                            body = BS.drop nonceLen p
                            ct = BS.take (BS.length body - tagLen) body
                            tag = BS.drop (BS.length body - tagLen) body
                        mInner <- GCMFFI.gcmDecrypt (skEncKey keys) nonce (aadFor keys) ct tag
                        case mInner of
                            Nothing -> pure (Left (RecordMalformed "presence does not open"))
                            Just inner -> do
                                let idSig = BS.take sigLen inner
                                    endpoints = BS.drop sigLen inner
                                ok <- Ed25519FFI.ed25519Verify pinned
                                    (innerMessage (skSignPub keys) (srTimestamp record)
                                        (srExpiry record) endpoints)
                                    idSig
                                pure $ if not ok
                                    then Left RecordBadSignature
                                    else if BS.null endpoints
                                        then Left (RecordMalformed "no endpoints")
                                        else Right endpoints
