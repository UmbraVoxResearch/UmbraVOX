-- SPDX-License-Identifier: Apache-2.0
-- | AES-256-GCM FFI bridge: UmbraVOX's own verified implementation.
--
-- Calls csrc/extracted/aesgcm.c, the adapter over the C that
-- @scripts/fstar-extract.sh@ extracts with KaRaMeL from the Low* implementation
-- in @test/evidence/formal-proofs/fstar/Impl.AES256GCM.*.fst@.  The F* gate
-- (@./uv verify@) proves that implementation functionally correct and memory
-- safe.  Its constant-time behaviour is by construction of the Low* code (no
-- branch and no access that depends on secret data), which is a reviewed
-- property of the code, not a theorem.  @csrc/extracted/MANIFEST.txt@ ties the
-- C to its sources.
--
-- One code path on every CPU (no AES-NI, no cpuid dispatch), so nothing here
-- depends on the host's instruction set.  The implementation is portable C and
-- deliberately slow (an S-box computed by inversion, a bit-serial GHASH); calls
-- are @safe@ so the RTS keeps running other Haskell threads meanwhile.
--
-- Replaced (M40.87) the HACL* EverCrypt AES-NI path of M38.2, which threw
-- 'error' on every CPU without AES-NI.
{-# LANGUAGE ForeignFunctionInterface #-}
module UmbraVox.Crypto.Generated.FFI.GCM
    ( ffiLinked
    , gcmEncrypt
    , gcmDecrypt
    ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BSU
import Data.Word (Word8, Word32)
import Foreign.C.Types (CInt(..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr, castPtr)

import UmbraVox.Crypto.FFILength (len32)

-- Return codes of the adapter (the values the M38.2 bridge used, so no caller
-- changed):
-- 0 = success, 3 = authentication failure (decrypt), 4 = IV length other than 12.
-- There is no "unsupported algorithm" code any more: the code path never varies.

foreign import ccall "umbravox_aesgcm_link_probe"
    c_aesgcm_link_probe :: IO CInt

foreign import ccall safe "umbravox_aes256gcm_encrypt"
    c_aes256gcm_encrypt
        :: Ptr Word8            -- key (32 bytes)
        -> Ptr Word8 -> Word32  -- iv, iv_len
        -> Ptr Word8 -> Word32  -- aad, aad_len
        -> Ptr Word8 -> Word32  -- plaintext, plain_len
        -> Ptr Word8            -- cipher_out (plain_len bytes, caller-allocated)
        -> Ptr Word8            -- tag_out (16 bytes, caller-allocated)
        -> IO CInt

foreign import ccall safe "umbravox_aes256gcm_decrypt"
    c_aes256gcm_decrypt
        :: Ptr Word8            -- key (32 bytes)
        -> Ptr Word8 -> Word32  -- iv, iv_len
        -> Ptr Word8 -> Word32  -- aad, aad_len
        -> Ptr Word8 -> Word32  -- ciphertext, cipher_len
        -> Ptr Word8            -- tag (16 bytes)
        -> Ptr Word8            -- plain_out (cipher_len bytes, caller-allocated)
        -> IO CInt

ffiLinked :: IO Bool
ffiLinked = (/= 0) <$> c_aesgcm_link_probe

-- | AES-256-GCM authenticated encryption.
--
-- @gcmEncrypt key nonce aad plaintext@ returns @(ciphertext, tag)@.
-- Key: 32 bytes. Nonce: 12 bytes. Tag: 16 bytes.
-- Throws 'error' on invalid sizes.
gcmEncrypt :: ByteString -> ByteString -> ByteString -> ByteString
           -> IO (ByteString, ByteString)
gcmEncrypt key nonce aad plaintext
    | BS.length key /= 32   = error "AES-256-GCM: key must be 32 bytes"
    | BS.length nonce /= 12 = error "AES-256-GCM: nonce must be 12 bytes"
    | otherwise =
        let !plainLen = BS.length plaintext
        in allocaBytes (max 1 plainLen) $ \cipherPtr ->
           allocaBytes 16 $ \tagPtr ->
           BSU.unsafeUseAsCStringLen key     $ \(keyPtr,   _)       ->
           BSU.unsafeUseAsCStringLen nonce   $ \(ivPtr,    ivLen)   ->
           BSU.unsafeUseAsCStringLen aad     $ \(aadPtr,   aadLen)  ->
           BSU.unsafeUseAsCStringLen plaintext $ \(plainPtr, _)     -> do
               rc <- c_aes256gcm_encrypt
                       (castPtr keyPtr)
                       (castPtr ivPtr)  (fromIntegral ivLen)
                       (castPtr aadPtr) (len32 aadLen)
                       (castPtr plainPtr) (len32 plainLen)
                       cipherPtr
                       tagPtr
               case rc of
                   0 -> do
                       !ct  <- BS.packCStringLen (castPtr cipherPtr, plainLen)
                       !tag <- BS.packCStringLen (castPtr tagPtr,    16)
                       pure (ct, tag)
                   _ -> error ("AES-256-GCM: encrypt failed with code " ++ show rc)

-- | AES-256-GCM authenticated decryption.
-- Returns @Just plaintext@ if tag verifies, @Nothing@ on authentication failure.
-- On a tag mismatch the adapter has already zeroed its output buffer; nothing
-- of the plaintext is returned.  Throws 'error' on invalid sizes.
gcmDecrypt :: ByteString -> ByteString -> ByteString -> ByteString
           -> ByteString -> IO (Maybe ByteString)
gcmDecrypt key nonce aad ciphertext tag
    | BS.length key /= 32   = error "AES-256-GCM: key must be 32 bytes"
    | BS.length nonce /= 12 = error "AES-256-GCM: nonce must be 12 bytes"
    | BS.length tag /= 16   = pure Nothing
    | otherwise =
        let !cipherLen = BS.length ciphertext
        in allocaBytes (max 1 cipherLen) $ \plainPtr ->
           BSU.unsafeUseAsCStringLen key        $ \(keyPtr,    _)          ->
           BSU.unsafeUseAsCStringLen nonce      $ \(ivPtr,     ivLen)      ->
           BSU.unsafeUseAsCStringLen aad        $ \(aadPtr,    aadLen)     ->
           BSU.unsafeUseAsCStringLen ciphertext $ \(cipherPtr, _)          ->
           BSU.unsafeUseAsCStringLen tag        $ \(tagPtr,    _)          -> do
               rc <- c_aes256gcm_decrypt
                       (castPtr keyPtr)
                       (castPtr ivPtr)    (fromIntegral ivLen)
                       (castPtr aadPtr)   (len32 aadLen)
                       (castPtr cipherPtr) (len32 cipherLen)
                       (castPtr tagPtr)
                       plainPtr
               case rc of
                   0 -> do
                       !plain <- BS.packCStringLen (castPtr plainPtr, cipherLen)
                       pure (Just plain)
                   3 -> pure Nothing  -- authentication failure
                   _ -> error ("AES-256-GCM: decrypt failed with code " ++ show rc)
