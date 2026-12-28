-- SPDX-License-Identifier: Apache-2.0
-- | Noise_IK handshake protocol implementation.
--
-- Pattern:
--   -> e, es, s, ss
--   <- e, ee, se
--
-- After handshake, both sides share symmetric send/recv keys
-- derived via HKDF from the chained DH outputs.
module UmbraVox.Network.Noise.Handshake
  ( noiseHandshakeInitiator
  , noiseHandshakeInitiatorWhy
  , noiseHandshakeResponder
  -- * With another prologue than the default
  , noiseHandshakeInitiatorWhyWith
  , noiseHandshakeResponderWith
  -- * Helpers (exported for testing)
  , hkdfCK
  , splitKeys
  , encryptAndTag
  , decryptAndVerify
  , initHash
  , initCK
  , mixHash
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Word (Word32)
import System.IO.Unsafe (unsafePerformIO)

import UmbraVox.App.Defaults (maxFrameSize)
import UmbraVox.Crypto.ChaChaPoly (chachaPolyEncrypt, chachaPolyDecrypt)
import qualified UmbraVox.Crypto.Generated.FFI.HKDF as HKDFFFI
import qualified UmbraVox.Crypto.Generated.FFI.X25519 as X25519FFI
import qualified UmbraVox.Crypto.Generated.FFI.SHA256 as SHA256FFI
import UmbraVox.Crypto.Random (randomBytes)
import UmbraVox.Network.Noise.State
    ( NoiseState(..)
    , prologue
    , protocolName
    , packASCII
    )
import UmbraVox.Network.TransportClass (AnyTransport, anySend, anyRecv)
import UmbraVox.Protocol.Encoding (putWord32BE, getWord32BE)

------------------------------------------------------------------------
-- Handshake: Initiator
------------------------------------------------------------------------

-- | Perform the Noise_IK handshake as initiator.
--
-- The initiator already knows the responder's static public key.
-- Sends message 1, receives message 2, derives session keys.
--
-- The @trustCheck@ callback is invoked with the responder's static public
-- key after the handshake DH computations succeed, allowing the caller to
-- verify the responder's identity matches expectations (e.g. pinned key,
-- TOFU database). Return 'True' to accept, 'False' to abort.
noiseHandshakeInitiator
    :: ByteString   -- ^ Our static secret key (32 bytes)
    -> ByteString   -- ^ Our static public key (32 bytes)
    -> ByteString      -- ^ Responder's static public key (32 bytes)
    -> (ByteString -> IO Bool) -- ^ Trust check: verify responder's static key
    -> AnyTransport    -- ^ Network transport
    -> IO (Maybe NoiseState)
noiseHandshakeInitiator iStaticSec iStaticPub rStaticPub trustCheck transport =
    either (const Nothing) Just
        <$> noiseHandshakeInitiatorWhy iStaticSec iStaticPub rStaticPub trustCheck transport

-- | 'noiseHandshakeInitiator' with the reason of a failure (diagnostics:
-- the live-relay finding of 2026-12-18, TODO list E).
noiseHandshakeInitiatorWhy
    :: ByteString -> ByteString -> ByteString -> (ByteString -> IO Bool) -> AnyTransport
    -> IO (Either String NoiseState)
noiseHandshakeInitiatorWhy = noiseHandshakeInitiatorWhyWith prologue

-- | 'noiseHandshakeInitiatorWhy' with the given prologue; both sides must
-- name the same one.
noiseHandshakeInitiatorWhyWith
    :: ByteString -> ByteString -> ByteString -> ByteString -> (ByteString -> IO Bool) -> AnyTransport
    -> IO (Either String NoiseState)
noiseHandshakeInitiatorWhyWith context iStaticSec iStaticPub rStaticPub trustCheck transport = do
    -- M7.1.3 Identity binding: Both parties' static keys are bound into the
    -- handshake hash early, per the Noise IK pattern:
    --   - Responder's static key: mixed into h as a pre-message (h2 below)
    --   - Initiator's static key: encrypted under es key and mixed in msg 1
    -- This ensures the handshake transcript commits to both identities before
    -- the ephemeral key exchange completes, preventing identity misbinding.

    -- Initialize handshake hash: h = SHA256(protocolName padded to 32)
    let !h0 = initHash
    -- Mix in prologue
    let !h1 = mixHash h0 context
    -- Mix in responder's static public key (pre-message: <- s)
    let !h2 = mixHash h1 rStaticPub
    -- Initialize chaining key
    let !ck0 = initCK

    -- Generate ephemeral keypair; x25519 returns Nothing on all-zero (low-order point)
    eSec <- randomBytes 32
    mEPub <- X25519FFI.x25519 eSec X25519FFI.x25519Basepoint
    case mEPub of
      Nothing   -> pure (Left "ephemeral key")
      Just !ePub -> do
        -- -> e: send ephemeral public, mix into hash
        let !h3 = mixHash h2 ePub

        -- -> es: DH(e, rs); reject all-zero (low-order point)
        mDhES <- X25519FFI.x25519 eSec rStaticPub
        case mDhES of
          Nothing    -> pure (Left "es all zero")
          Just !dhES -> do
            (!ck1, !k1) <- hkdfCK ck0 dhES

            -- -> s: encrypt and send initiator's static public key
            let !encStaticPub = encryptAndTag k1 h3 iStaticPub
            let !h4 = mixHash h3 encStaticPub

            -- -> ss: DH(s, rs); reject all-zero (low-order point)
            mDhSS <- X25519FFI.x25519 iStaticSec rStaticPub
            case mDhSS of
              Nothing    -> pure (Left "ss all zero")
              Just !dhSS -> do
                (!ck2, !_k2) <- hkdfCK ck1 dhSS

                -- Build and send message 1: ePub || encStaticPub
                let !msg1 = ePub <> encStaticPub
                sendFrame transport msg1

                initiatorMessage2 iStaticSec rStaticPub trustCheck transport eSec h4 ck2

-- | The initiator's second half: message 2 (the responder's ephemeral key
-- and the tag of the empty payload), ee, se, the trust check and the keys.
initiatorMessage2
    :: ByteString -> ByteString -> (ByteString -> IO Bool) -> AnyTransport
    -> ByteString -> ByteString -> ByteString -> IO (Either String NoiseState)
initiatorMessage2 iStaticSec rStaticPub trustCheck transport eSec h4 ck2 = do
    -- Receive message 2: rEPub
    mMsg2 <- recvFrame transport
    case mMsg2 of
      Nothing -> pure (Left "message 2: no frame (closed or malformed)")
      Just msg2
        -- Validate message length: msg2 is exactly the responder's
        -- ephemeral key and the tag of the empty payload.
        -- Reject short messages and trailing bytes that could indicate injection.
        | BS.length msg2 /= 32 + hsTagLen -> pure (Left "message 2: wrong length")
        | otherwise -> do
            let !rEPub = BS.take 32 msg2

            -- <- e: mix responder ephemeral into hash
            -- M10.1.6: h5, then h6 with the tag of message 2, is the final hash; carried into
            -- transport phase as channel-binding associated data.
            let !h5 = mixHash h4 rEPub

            -- <- ee: DH(e_i, e_r); reject all-zero
            mDhEE <- X25519FFI.x25519 eSec rEPub
            case mDhEE of
              Nothing    -> pure (Left "ee all zero")
              Just !dhEE -> do
                (!ck3, !_k3) <- hkdfCK ck2 dhEE

                -- Finding: Noise IK `se` leg used the wrong keys, computing
                --   DH(e_i, s_r) instead of the spec-required DH(s_i, e_r).
                --   This produced the same DH output as the `es` leg (modulo
                --   key-role symmetry), collapsing two independent DH
                --   contributions into one, weakening the handshake's
                --   forward-secrecy and identity-binding guarantees.
                -- Vulnerability: Because ck4 was derived from a duplicate DH
                --   value rather than a fresh independent one, an adversary who
                --   learns the initiator's static secret can recover ck4 without
                --   knowledge of the initiator's ephemeral secret.  This breaks
                --   the mutual-auth property of Noise IK: the session keys no
                --   longer cryptographically bind both the initiator's static and
                --   ephemeral keys to the transcript.
                -- Fix: Compute se = DH(s_i, e_r) = x25519 iStaticSec rEPub,
                --   where iStaticSec is the initiator's static secret (available
                --   throughout the initiator path) and rEPub is the responder's
                --   ephemeral public key extracted from msg2 above.  This matches
                --   the Noise IK spec: the `se` token always means "initiator
                --   static x responder ephemeral" from the initiator's perspective.
                -- Verified: matches noiseHandshakeResponder which correctly
                --   computes x25519 rStaticSec iEPub (= DH(s_r, e_i)), the same
                --   value from the responder's side.
                -- Low-order point: also reject all-zero DH (x25519 returns Maybe).
                mDhSE <- X25519FFI.x25519 iStaticSec rEPub
                case mDhSE of
                  Nothing    -> pure (Left "se all zero")
                  Just !dhSE -> do
                    (!ck4, !k4) <- hkdfCK ck3 dhSE

                    -- Finding (2026-12-18, list F): message 2 was the
                    --   responder's ephemeral key alone, without the
                    --   payload the Noise specification gives it.
                    -- Vulnerability: the initiator got no key
                    --   confirmation; a responder with another
                    --   static key (or none) showed only as a silent
                    --   close at the first transport message.
                    -- Fix: message 2 carries the empty payload
                    --   encrypted under the key after se; the
                    --   initiator refuses a tag that does not verify.
                    -- Verified: m11-protocol PL-005 (a fake
                    --   responder is refused), noise suite.
                    let !tag2 = BS.drop 32 msg2
                        !h6 = mixHash h5 tag2
                    if decryptAndVerify k4 h5 tag2 /= Just BS.empty
                      then pure (Left "message 2: tag does not verify")
                      else do
                    -- Verify responder identity before committing to session keys.
                    -- In IK pattern the responder's static key is pre-known, but the
                    -- trust callback lets the caller enforce pinning / TOFU policy.
                      trusted <- trustCheck rStaticPub
                      if not trusted
                        then pure (Left "responder key not trusted")
                        else do
                          -- Derive final send/recv keys (one per direction)
                          (!sendEncKey, !recvEncKey) <- splitKeys ck4
                          pure (Right NoiseState
                              { nsSendEncKey    = sendEncKey
                              , nsRecvEncKey    = recvEncKey
                              , nsSendN         = 0
                              , nsRecvN         = 0
                              , nsHandshakeHash = h6
                              })

------------------------------------------------------------------------
-- Handshake: Responder
------------------------------------------------------------------------

-- | Perform the Noise_IK handshake as responder.
--
-- Receives message 1, sends message 2, derives session keys.
noiseHandshakeResponder
    :: ByteString   -- ^ Our static secret key (32 bytes)
    -> ByteString      -- ^ Our static public key (32 bytes)
    -> AnyTransport    -- ^ Network transport
    -> IO (Maybe (NoiseState, ByteString))
noiseHandshakeResponder = noiseHandshakeResponderWith prologue

-- | 'noiseHandshakeResponder' with the given prologue.
noiseHandshakeResponderWith
    :: ByteString -> ByteString -> ByteString -> AnyTransport
    -> IO (Maybe (NoiseState, ByteString))
noiseHandshakeResponderWith context rStaticSec rStaticPub transport = do
    -- Initialize handshake hash and chaining key (same as initiator)
    let !h0 = initHash
    let !h1 = mixHash h0 context
    -- Mix in our (responder's) static public key (pre-message: <- s)
    let !h2 = mixHash h1 rStaticPub
    let !ck0 = initCK

    -- Receive message 1: iEPub || encStaticPub
    mMsg1 <- recvFrame transport
    case mMsg1 of
      Nothing -> pure Nothing
      Just msg1
        -- Validate message length: need at least 32 (ephemeral) + 32 (ct) + 16 (Poly1305 tag)
        | BS.length msg1 < (32 + 32 + hsTagLen) -> pure Nothing
        | otherwise -> do
            let !iEPub        = BS.take 32 msg1
                !encStaticPub = BS.drop 32 msg1

            -- -> e: mix initiator ephemeral into hash
            let !h3 = mixHash h2 iEPub

            -- -> es: DH(e_i, s_r) — responder computes DH(s_r, e_i); reject all-zero
            mDhES <- X25519FFI.x25519 rStaticSec iEPub
            case mDhES of
              Nothing    -> pure Nothing
              Just !dhES -> do
                (!ck1, !k1) <- hkdfCK ck0 dhES

                -- -> s: decrypt initiator's static public key
                case decryptAndVerify k1 h3 encStaticPub of
                  Nothing         -> pure Nothing
                  Just iStaticPub -> do
                    let !h4 = mixHash h3 encStaticPub

                    -- -> ss: DH(s_r, s_i) — responder computes DH(s_r, s_i); reject all-zero
                    mDhSS <- X25519FFI.x25519 rStaticSec iStaticPub
                    case mDhSS of
                      Nothing    -> pure Nothing
                      Just !dhSS -> do
                        (!ck2, !_k2) <- hkdfCK ck1 dhSS

                        -- Generate responder ephemeral keypair
                        eSec <- randomBytes 32
                        mEPub <- X25519FFI.x25519 eSec X25519FFI.x25519Basepoint
                        case mEPub of
                          Nothing    -> pure Nothing
                          Just !ePub -> do
                            -- <- e: send ephemeral public, mix into hash
                            -- M10.1.6: h5, then h6 with the tag of message 2, is the final hash; carried into
                            -- transport phase as channel-binding associated data.
                            let !h5 = mixHash h4 ePub

                            -- <- ee: DH(e_r, e_i); reject all-zero
                            mDhEE <- X25519FFI.x25519 eSec iEPub
                            case mDhEE of
                              Nothing    -> pure Nothing
                              Just !dhEE -> do
                                (!ck3, !_k3) <- hkdfCK ck2 dhEE

                                -- <- se: DH(e_r, s_i) — responder's ephemeral, initiator's static.
                                -- The `se` token means sender-ephemeral x recipient-static from
                                -- the responder's side: x25519(e_r_sec, s_i_pub).
                                -- Mirrors the initiator's DH(s_i, e_r) = x25519(iStaticSec, rEPub).
                                mDhSE <- X25519FFI.x25519 eSec iStaticPub
                                case mDhSE of
                                  Nothing    -> pure Nothing
                                  Just !dhSE -> do
                                    (!ck4, !k4) <- hkdfCK ck3 dhSE

                                    -- Send message 2: ePub || tag of the empty
                                    -- payload under the key after se.
                                    let !tag2 = encryptAndTag k4 h5 BS.empty
                                        !h6 = mixHash h5 tag2
                                    sendFrame transport (ePub <> tag2)

                                    -- Derive final send/recv keys (one per direction).
                                    -- Responder's send = initiator's recv and vice versa.
                                    (!iSendEncKey, !iRecvEncKey) <- splitKeys ck4
                                    let !noiseState = NoiseState
                                            { nsSendEncKey    = iRecvEncKey
                                            , nsRecvEncKey    = iSendEncKey
                                            , nsSendN         = 0
                                            , nsRecvN         = 0
                                            , nsHandshakeHash = h6
                                            }
                                    pure (Just (noiseState, iStaticPub))

------------------------------------------------------------------------
-- Handshake helpers
------------------------------------------------------------------------

-- | Initial handshake hash from protocol name.
-- If protocolName <= 32 bytes, pad to 32; otherwise hash it.
initHash :: ByteString
initHash
    | BS.length protocolName <= 32 =
        protocolName <> BS.replicate (32 - BS.length protocolName) 0
    | otherwise = sha256 protocolName

-- | Initial chaining key (same as initHash per Noise spec).
initCK :: ByteString
initCK = initHash

-- | Mix data into the handshake hash: h = SHA256(h || data).
mixHash :: ByteString -> ByteString -> ByteString
mixHash !h !dat = sha256 (h <> dat)

-- | SHA-256 on the runtime path: our extracted C through the generated
-- binding (UmbraVox.Crypto.Generated.FFI.SHA256).  Until 2026-12-15 this
-- module called the Haskell reference UmbraVox.Crypto.SHA256, an oracle
-- (D06-C: no production crypto from the references; TODO M36D.PROV).  The
-- pure interface stays: the C function is a deterministic function of its
-- input with no observable effect, so 'unsafePerformIO' is sound here, and
-- NOINLINE keeps GHC from duplicating or floating the call (the precedent
-- of UmbraVox.Crypto.ChaChaPoly, M38.4.1).
sha256 :: ByteString -> ByteString
sha256 msg = unsafePerformIO (SHA256FFI.sha256 msg)
{-# NOINLINE sha256 #-}

-- | Derive new chaining key and encryption key from a DH result.
-- ck', k = HKDF(ck, dh_result)
hkdfCK :: ByteString -> ByteString -> IO (ByteString, ByteString)
hkdfCK !ck !ikm = do
    !prk <- HKDFFFI.hkdfSHA256Extract ck ikm
    !out <- HKDFFFI.hkdfSHA256Expand prk BS.empty 64
    pure (BS.take 32 out, BS.drop 32 (BS.take 64 out))

-- | Derive final send and recv keys from the final chaining key.
-- Returns (sendEncKey, recvEncKey) from initiator's perspective.
-- With ChaCha20-Poly1305 AEAD a single key per direction suffices; the
-- Poly1305 one-time key is derived internally from the encryption key.
splitKeys :: ByteString -> IO (ByteString, ByteString)
splitKeys !ck = do
    !prk        <- HKDFFFI.hkdfSHA256Extract ck BS.empty
    !sendEncKey <- HKDFFFI.hkdfSHA256Expand prk (packASCII "enc-send") 32
    !recvEncKey <- HKDFFFI.hkdfSHA256Expand prk (packASCII "enc-recv") 32
    pure (sendEncKey, recvEncKey)

-- | Poly1305 tag length (16 bytes, per RFC 8439 / Noise spec §11.1).
hsTagLen :: Int
hsTagLen = 16

-- | Encrypt data with a handshake key using ChaChaPoly AEAD (RFC 8439).
--
-- Finding    — The handshake previously used ChaCha20 + separate HMAC-SHA256,
--              departing from the Noise spec §11.1 which requires the same AEAD
--              cipher (ChaChaPoly1305) in both handshake and transport phases.
-- Vulnerability: Non-standard AEAD composition is harder to audit and
--              incompatible with reference Noise implementations.
-- Fix:       Use chachaPolyEncrypt with the handshake hash as AAD and a zero
--            nonce (each handshake key is used at most once).
-- Verified:  Round-trips correctly with decryptAndVerify; tag is 16 bytes.
--
-- Uses a zero nonce since each handshake key is used only once.
-- The handshake hash @h@ is passed as associated data (AAD).
encryptAndTag :: ByteString -> ByteString -> ByteString -> ByteString
encryptAndTag !k !h !plaintext =
    let !nonce    = BS.replicate 12 0
        (!ct, !tag) = chachaPolyEncrypt k nonce h plaintext
    in ct <> tag

-- | Decrypt data with a handshake key using ChaChaPoly AEAD, verifying
-- the Poly1305 tag.  Returns 'Nothing' if authentication fails.
decryptAndVerify :: ByteString -> ByteString -> ByteString -> Maybe ByteString
decryptAndVerify !k !h !cipherTag
    | BS.length cipherTag < hsTagLen = Nothing
    | otherwise =
        let !ctLen = BS.length cipherTag - hsTagLen
            !ct    = BS.take ctLen cipherTag
            !tag   = BS.drop ctLen cipherTag
            !nonce = BS.replicate 12 0
        in chachaPolyDecrypt k nonce h ct tag

------------------------------------------------------------------------
-- Framing: length-prefixed messages over transport
------------------------------------------------------------------------

-- | Send a length-prefixed frame (4-byte big-endian length + payload).
sendFrame :: AnyTransport -> ByteString -> IO ()
sendFrame t payload = do
    let !len = fromIntegral (BS.length payload) :: Word32
    anySend t (putWord32BE len)
    anySend t payload

-- | Receive a length-prefixed frame. Returns 'Nothing' if the length
-- prefix is too short or the frame exceeds 64 KiB (prevents DoS via
-- large allocations without crashing the process).
recvFrame :: AnyTransport -> IO (Maybe ByteString)
recvFrame t = do
    lenBS <- anyRecv t 4
    if BS.length lenBS < 4
        then pure Nothing
        else do
            let !len = getWord32BE lenBS
            if len >= maxFrameSize
                then pure Nothing
                else do
                    payload <- anyRecv t (fromIntegral len)
                    if BS.length payload < fromIntegral len
                        then pure Nothing
                        else pure (Just payload)
