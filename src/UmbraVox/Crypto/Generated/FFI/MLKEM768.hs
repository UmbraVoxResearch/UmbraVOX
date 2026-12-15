-- SPDX-License-Identifier: Apache-2.0
-- | Auto-generated FFI bridge bindings by CryptoGen. DO NOT EDIT.
{-# LANGUAGE ForeignFunctionInterface #-}
module UmbraVox.Crypto.Generated.FFI.MLKEM768
    ( ffiLinked
    , mlkemKeyGen
    , mlkemEncaps
    , mlkemDecaps
    , MLKEMEncapKey(..)
    , MLKEMDecapKey(..)
    , MLKEMCiphertext(..)
    ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BSU
import Data.Word (Word8)
import Foreign.C.Types (CInt(..), CSize(..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr, castPtr)
import UmbraVox.Crypto.MLKEM.Types
    ( MLKEMEncapKey(..), MLKEMDecapKey(..), MLKEMCiphertext(..) )
import qualified UmbraVox.Crypto.Generated.FFI.Keccak as Keccak

-- Calls the mlkem-native adapter csrc/mlkem-native/integration/umbravox/mlkem768.c
-- (decision T13, TODO M36E.8): mlkem-native's portable C with FIPS 202 from
-- HACL*.  The Haskell UmbraVox.Crypto.MLKEM is an oracle only, never called here.
foreign import ccall "mlkem768_link_probe" c_mlkem768_link_probe :: IO CInt

foreign import ccall safe "umbravox_mlkem768_keypair"
    c_keypair :: Ptr Word8 -> Ptr Word8 -> Ptr Word8 -> Ptr Word8 -> IO CInt

foreign import ccall safe "umbravox_mlkem768_enc"
    c_enc :: Ptr Word8 -> Ptr Word8 -> Ptr Word8 -> Ptr Word8 -> IO CInt

foreign import ccall safe "umbravox_mlkem768_dec"
    c_dec :: Ptr Word8 -> Ptr Word8 -> Ptr Word8 -> IO CInt

foreign import ccall unsafe "umbravox_secure_zero"
    c_secure_zero :: Ptr Word8 -> CSize -> IO ()

ekLen, dkLen, ctLen, symLen :: Int
ekLen = 1184
dkLen = 2400
ctLen = 1088
symLen = 32

ffiLinked :: IO Bool
ffiLinked = (/= 0) <$> c_mlkem768_link_probe

-- | KeyGen_internal(d, z) of FIPS 203.  Seeds of any length but 32 bytes are
-- an error, never a key.  The decapsulation key is wiped from the C buffer
-- once copied out.
mlkemKeyGen :: ByteString -> ByteString -> IO (MLKEMEncapKey, MLKEMDecapKey)
mlkemKeyGen d z
    | BS.length d /= symLen || BS.length z /= symLen =
        ioError (userError "mlkemKeyGen: d and z must be 32 bytes")
    | otherwise =
        allocaBytes ekLen $ \ekPtr ->
        allocaBytes dkLen $ \dkPtr ->
        BSU.unsafeUseAsCString d $ \dPtr ->
        BSU.unsafeUseAsCString z $ \zPtr -> do
            rc <- c_keypair ekPtr dkPtr (castPtr dPtr) (castPtr zPtr)
            if rc /= 0
                then do
                    c_secure_zero dkPtr (fromIntegral dkLen)
                    ioError (userError ("mlkemKeyGen: mlkem-native returned " ++ show rc))
                else do
                    ek <- BS.packCStringLen (castPtr ekPtr, ekLen)
                    dk <- BS.packCStringLen (castPtr dkPtr, dkLen)
                    c_secure_zero dkPtr (fromIntegral dkLen)
                    pure (MLKEMEncapKey ek, MLKEMDecapKey dk)

-- | Encaps_internal(ek, m) of FIPS 203.  Nothing when the key is not 1184
-- bytes or fails the modulus check of section 7.2, or m is not 32 bytes.
mlkemEncaps :: MLKEMEncapKey -> ByteString -> IO (Maybe (MLKEMCiphertext, ByteString))
mlkemEncaps (MLKEMEncapKey ek) m
    | BS.length ek /= ekLen || BS.length m /= symLen = pure Nothing
    | otherwise =
        allocaBytes ctLen $ \ctPtr ->
        allocaBytes symLen $ \ssPtr ->
        BSU.unsafeUseAsCString ek $ \ekPtr ->
        BSU.unsafeUseAsCString m $ \mPtr -> do
            rc <- c_enc ctPtr ssPtr (castPtr ekPtr) (castPtr mPtr)
            if rc /= 0
                then pure Nothing
                else do
                    ct <- BS.packCStringLen (castPtr ctPtr, ctLen)
                    ss <- BS.packCStringLen (castPtr ssPtr, symLen)
                    c_secure_zero ssPtr (fromIntegral symLen)
                    pure (Just (MLKEMCiphertext ct, ss))

-- | Decaps of FIPS 203, with implicit rejection.  A ciphertext of the wrong
-- length is rejected implicitly, J(z || c) (the type check of section 7.3),
-- as the reference does.  A decapsulation key that is not 2400 bytes or fails
-- the hash check of section 7.3 is an error: it is always our own key.
mlkemDecaps :: MLKEMDecapKey -> MLKEMCiphertext -> IO ByteString
mlkemDecaps (MLKEMDecapKey dk) (MLKEMCiphertext ct)
    | BS.length dk /= dkLen =
        ioError (userError "mlkemDecaps: the decapsulation key must be 2400 bytes")
    | BS.length ct /= ctLen =
        Keccak.shake256 (BS.drop (dkLen - symLen) dk <> ct) symLen
    | otherwise =
        allocaBytes symLen $ \ssPtr ->
        BSU.unsafeUseAsCString ct $ \ctPtr ->
        BSU.unsafeUseAsCString dk $ \dkPtr -> do
            rc <- c_dec ssPtr (castPtr ctPtr) (castPtr dkPtr)
            if rc /= 0
                then ioError (userError "mlkemDecaps: the decapsulation key fails the FIPS 203 hash check")
                else do
                    ss <- BS.packCStringLen (castPtr ssPtr, symLen)
                    c_secure_zero ssPtr (fromIntegral symLen)
                    pure ss
