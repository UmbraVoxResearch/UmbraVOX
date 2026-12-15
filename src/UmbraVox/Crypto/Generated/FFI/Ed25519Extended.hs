-- SPDX-License-Identifier: Apache-2.0
-- | Auto-generated FFI bridge bindings by CryptoGen. DO NOT EDIT.
{-# LANGUAGE ForeignFunctionInterface #-}
module UmbraVox.Crypto.Generated.FFI.Ed25519Extended
    ( ffiLinked
    , ed25519Sign
    , ed25519Verify
    , ed25519PublicKey
    ) where

import Data.Word (Word8, Word32)
import Foreign.C.Types (CInt(..))
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Marshal.Alloc (allocaBytes)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BSU

-- Bridge: calls umbravox_ed25519_* (csrc/hacl/bridge_ed25519.c over HACL* Hacl_Ed25519, M36E.1).
-- Verification is RFC 8032 5.1.7 (cofactorless) and refuses small-order A and R (M23.4.1).
-- INTERIM PRODUCTION (D06-C): superseded by our own extracted Ed25519 after the MVP (M36E.BF.9).
foreign import ccall "ed25519extended_link_probe" c_ed25519extended_link_probe :: IO CInt

foreign import ccall safe "umbravox_ed25519_public_key"
    c_umbravox_ed25519_public_key :: Ptr Word8 -> Ptr Word8 -> IO ()

foreign import ccall safe "umbravox_ed25519_sign"
    c_umbravox_ed25519_sign :: Ptr Word8 -> Ptr Word8 -> Ptr Word8 -> Word32 -> IO ()

foreign import ccall safe "umbravox_ed25519_verify"
    c_umbravox_ed25519_verify :: Ptr Word8 -> Ptr Word8 -> Word32 -> Ptr Word8 -> IO CInt

ffiLinked :: IO Bool
ffiLinked = (/= 0) <$> c_ed25519extended_link_probe

-- | The C API takes a uint32_t message length.
maxMessage :: Int
maxMessage = fromIntegral (maxBound :: Word32)

-- | Ed25519 signature (RFC 8032 5.1.6).  The C API reads exactly 32 bytes of
-- secret key: another length, or a message longer than 'maxMessage', is a
-- caller error and raises an IOError instead of reaching C.  The message is
-- copied ('BS.useAsCStringLen'), so C never sees a null pointer.
ed25519Sign :: ByteString -> ByteString -> IO ByteString
ed25519Sign sk msg
    | BS.length sk /= 32 = ioError (userError "ed25519Sign: the secret key must be 32 bytes")
    | BS.length msg > maxMessage = ioError (userError "ed25519Sign: message too long")
    | otherwise =
        allocaBytes 64 $ \outPtr ->
        BSU.unsafeUseAsCStringLen sk $ \(skPtr, _) ->
        BS.useAsCStringLen msg $ \(mPtr, mLen) -> do
            c_umbravox_ed25519_sign outPtr (castPtr skPtr) (castPtr mPtr) (fromIntegral mLen)
            BS.packCStringLen (castPtr outPtr, 64)

-- | Ed25519 verification: True only for a 32-byte public key, a 64-byte
-- signature and a signature valid under the rules of the C adapter.  Wrong
-- lengths are refused here and never reach C.
ed25519Verify :: ByteString -> ByteString -> ByteString -> IO Bool
ed25519Verify pk msg sig
    | BS.length pk /= 32 || BS.length sig /= 64 || BS.length msg > maxMessage = pure False
    | otherwise =
        BSU.unsafeUseAsCStringLen pk $ \(pkPtr, _) ->
        BS.useAsCStringLen msg $ \(mPtr, mLen) ->
        BSU.unsafeUseAsCStringLen sig $ \(sPtr, _) -> do
            r <- c_umbravox_ed25519_verify (castPtr pkPtr) (castPtr mPtr) (fromIntegral mLen)
                                           (castPtr sPtr)
            pure (r == 1)

-- | Public key of a 32-byte secret key (RFC 8032 5.1.5); another length
-- raises an IOError.
ed25519PublicKey :: ByteString -> IO ByteString
ed25519PublicKey sk
    | BS.length sk /= 32 = ioError (userError "ed25519PublicKey: the secret key must be 32 bytes")
    | otherwise =
        allocaBytes 32 $ \outPtr ->
        BSU.unsafeUseAsCStringLen sk $ \(skPtr, _) -> do
            c_umbravox_ed25519_public_key outPtr (castPtr skPtr)
            BS.packCStringLen (castPtr outPtr, 32)
