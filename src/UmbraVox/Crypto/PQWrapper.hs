-- SPDX-License-Identifier: Apache-2.0
-- | Post-quantum outer encryption layer (M21.1.4)
--
-- Composes ML-KEM-768 key encapsulation with AES-256-GCM symmetric
-- encryption via HKDF-SHA-256 key derivation.
--
-- Wire format: kemCiphertext (1088 bytes) || gcmCiphertext || gcmTag (16 bytes)
--
-- See: doc/spec/crypto.md
-- M40.71b: the encapsulation inside uses the WARNING-tagged variable-time ML-KEM
-- reference; ./uv check mvp-reachability keeps this module out of every shipped
-- executable (through the ML-KEM reference, T13), so the expected deprecation
-- warnings are silenced here only.  Not part of the MVP.
{-# OPTIONS_GHC -Wno-deprecations #-}
module UmbraVox.Crypto.PQWrapper
  ( pqEncrypt
  , pqDecrypt
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS

import qualified UmbraVox.Crypto.Generated.FFI.GCM as GCMFFI
import qualified UmbraVox.Crypto.Generated.FFI.HKDF as HKDFFFI
import UmbraVox.Crypto.MLKEM
    ( MLKEMEncapKey(..)
    , MLKEMDecapKey(..)
    , MLKEMCiphertext(..)
    , mlkemEncaps
    , mlkemDecaps
    )
import UmbraVox.Crypto.Random (randomBytes)

------------------------------------------------------------------------
-- Constants
------------------------------------------------------------------------

-- | ML-KEM-768 ciphertext size (bytes).
kemCtLen :: Int
kemCtLen = 1088

-- | AES-256-GCM authentication tag size (bytes).
gcmTagLen :: Int
gcmTagLen = 16

-- | HKDF info string for the encryption key.
keyInfo :: ByteString
keyInfo = "UmbraVox_PQ_v1"

-- | HKDF info string for the GCM nonce.
nonceInfo :: ByteString
nonceInfo = "UmbraVox_PQ_v1_nonce"

------------------------------------------------------------------------
-- Key derivation
------------------------------------------------------------------------

-- | Derive a 32-byte AES-256 key and 12-byte GCM nonce from the KEM
-- shared secret using HKDF-SHA-256.
deriveKeyNonce :: ByteString -> IO (ByteString, ByteString)
deriveKeyNonce sharedSecret = do
    !key   <- HKDFFFI.hkdfSHA256 sharedSecret sharedSecret keyInfo   32
    !nonce <- HKDFFFI.hkdfSHA256 sharedSecret sharedSecret nonceInfo 12
    pure (key, nonce)

------------------------------------------------------------------------
-- Public API
------------------------------------------------------------------------

-- | Apply the post-quantum outer encryption layer.
--
-- Input: recipient ML-KEM-768 encapsulation key (1184 bytes) and plaintext.
-- Output: kemCiphertext (1088) || gcmCiphertext || gcmTag (16).
pqEncrypt :: ByteString -> ByteString -> IO (Maybe ByteString)
pqEncrypt encapKeyBS plaintext = do
    rand <- randomBytes 32
    -- 'Nothing' when the key fails the FIPS 203 checks (UVX-SEC-001 D3).
    case mlkemEncaps (MLKEMEncapKey encapKeyBS) rand of
        Nothing -> pure Nothing
        Just (MLKEMCiphertext kemCt, sharedSecret) -> do
            (key, nonce) <- deriveKeyNonce sharedSecret
            (gcmCt, tag) <- GCMFFI.gcmEncrypt key nonce BS.empty plaintext
            pure $! Just $! kemCt <> gcmCt <> tag

-- | Remove the post-quantum outer encryption layer.
--
-- Input: recipient ML-KEM-768 decapsulation key (2400 bytes) and combined
-- ciphertext.  Returns 'Nothing' on authentication failure or malformed input.
pqDecrypt :: ByteString -> ByteString -> IO (Maybe ByteString)
pqDecrypt decapKeyBS combined
    | BS.length decapKeyBS /= 2400             = pure Nothing
    | BS.length combined < kemCtLen + gcmTagLen = pure Nothing
    | otherwise = do
        let kemCt      = BS.take kemCtLen combined
            gcmPayload = BS.drop kemCtLen combined
            gcmCt      = BS.take (BS.length gcmPayload - gcmTagLen) gcmPayload
            tag        = BS.drop (BS.length gcmPayload - gcmTagLen) gcmPayload
            dk           = MLKEMDecapKey decapKeyBS
            sharedSecret = mlkemDecaps dk (MLKEMCiphertext kemCt)
        (key, nonce) <- deriveKeyNonce sharedSecret
        GCMFFI.gcmDecrypt key nonce BS.empty gcmCt tag
