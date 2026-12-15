-- SPDX-License-Identifier: Apache-2.0
-- | Lengths handed to the C cryptography, whose interfaces take @uint32_t@.
--
-- Finding (2026-12-14): the FFI wrappers converted every 'ByteString' length
-- to 'Word32' with 'fromIntegral', which wraps modulo 2^32.  A message of
-- 4 GiB + 3 bytes was hashed, authenticated or encrypted as its first three
-- bytes: the result was the correct output for a different input, and
-- nothing failed.
-- Fix: every such length goes through 'len32', which refuses a length that
-- does not fit before the C function is called (the FFI evaluates its
-- arguments first).  Callers of these primitives have no use for inputs of
-- that size; refusing is the fail-closed answer.
module UmbraVox.Crypto.FFILength
    ( len32
    ) where

import Data.Word (Word32)

-- | The length as a 'Word32'; an error if it is negative or larger than
-- 2^32 - 1, never a wrapped value.
len32 :: Int -> Word32
len32 n
    | n < 0 || toInteger n > toInteger (maxBound :: Word32) =
        error ("crypto FFI: a length of " ++ show n
               ++ " bytes exceeds the 2^32 - 1 byte limit of the C interface")
    | otherwise = fromIntegral n
