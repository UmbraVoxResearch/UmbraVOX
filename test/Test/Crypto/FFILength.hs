-- SPDX-License-Identifier: Apache-2.0
-- | The length guard of the crypto FFI wrappers ('UmbraVox.Crypto.FFILength').
--
-- A length that does not fit the @uint32_t@ of the C interfaces must be
-- refused, never wrapped modulo 2^32 (which would process a different,
-- shorter input).  The guard is tested directly: a 4 GiB input is not
-- practical in the test VM.
module Test.Crypto.FFILength (runTests) where

import Control.Exception (ErrorCall, evaluate, try)
import Data.Word (Word32)

import Test.Util (assertEq)
import UmbraVox.Crypto.FFILength (len32)

runTests :: IO Bool
runTests = do
    putStrLn "[FFILength] Running the 32-bit length guard tests..."
    results <- sequence
        [ assertEq "len32 0" 0 (len32 0)
        , assertEq "len32 1088" 1088 (len32 1088)
        , assertEq "len32 (2^32 - 1) = maxBound" (maxBound :: Word32) (len32 (2 ^ (32 :: Int) - 1))
        , refused "len32 2^32 is refused (would wrap to 0)" (2 ^ (32 :: Int))
        , refused "len32 (2^32 + 3) is refused (would wrap to 3)" (2 ^ (32 :: Int) + 3)
        , refused "len32 (-1) is refused" (-1)
        , refused "len32 maxBound :: Int is refused" maxBound
        ]
    let passed = length (filter id results)
    putStrLn $ "[FFILength] " ++ show passed ++ "/" ++ show (length results) ++ " passed."
    pure (and results)

-- | The guard must raise; returning any value (a wrapped length) fails.
refused :: String -> Int -> IO Bool
refused name n = do
    r <- try (evaluate (len32 n)) :: IO (Either ErrorCall Word32)
    case r of
        Left _  -> putStrLn ("  PASS: " ++ name) >> pure True
        Right v -> putStrLn ("  FAIL: " ++ name ++ ": returned " ++ show v) >> pure False
