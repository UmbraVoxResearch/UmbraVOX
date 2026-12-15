-- SPDX-License-Identifier: Apache-2.0
-- | Safety number test suite.
--
-- Tests determinism, symmetry, and distinctness of generateSafetyNumber, and
-- (since 2026-12-15, when it moved from the Haskell HMAC/HKDF references to
-- the runtime bindings) that it equals the same derivation computed with the
-- references.
module Test.Protocol.SafetyNumber (runTests) where

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)

import Test.Util
import UmbraVox.Crypto.HKDF (hkdfSHA256Expand)
import UmbraVox.Crypto.HMAC (hmacSHA256)
import UmbraVox.Protocol.QRCode (generateSafetyNumber)

runTests :: IO Bool
runTests = do
    putStrLn "[SafetyNumber] Running safety number tests..."
    results <- sequence
        [ testDeterministic
        , testSymmetric
        , testDifferentKeys
        , propSymmetry
        , propMatchesReference
        ]
    let passed = length (filter id results)
        total  = length results
    putStrLn $ "[SafetyNumber] " ++ show passed ++ "/" ++ show total ++ " passed."
    pure (and results)

-- | Same inputs produce the same safety number.
testDeterministic :: IO Bool
testDeterministic = do
    let keyA = BS.replicate 32 0x01
        keyB = BS.replicate 32 0x02
        sn1 = generateSafetyNumber keyA keyB
        sn2 = generateSafetyNumber keyA keyB
    r1 <- assertEq "deterministic output" sn1 sn2
    r2 <- assertEq "safety number is 60 digits" 60 (length sn1)
    pure (r1 && r2)

-- | SN(A,B) == SN(B,A) — symmetry.
testSymmetric :: IO Bool
testSymmetric = do
    let keyA = hexDecode "a546e36bf0527c9d3b16154b82465edd62144c0ac1fc5a18506a2244ba449ac4"
        keyB = hexDecode "4b66e9d4d1b4673c5ad22691957d6af5c11b6421e0ea01d42ca4169e7918ba0d"
        snAB = generateSafetyNumber keyA keyB
        snBA = generateSafetyNumber keyB keyA
    assertEq "SN(A,B) == SN(B,A)" snAB snBA

-- | Different keys produce different safety numbers.
testDifferentKeys :: IO Bool
testDifferentKeys = do
    let keyA = BS.replicate 32 0x01
        keyB = BS.replicate 32 0x02
        keyC = BS.replicate 32 0x03
        snAB = generateSafetyNumber keyA keyB
        snAC = generateSafetyNumber keyA keyC
    assertEq "different keys -> different numbers" True (snAB /= snAC)

-- | Property: symmetry holds for random key pairs.
propSymmetry :: IO Bool
propSymmetry = checkProperty "symmetry (100 random key pairs)" 100 $ \g ->
    let (keyA, g1) = nextBytes 32 g
        (keyB, _)  = nextBytes 32 g1
    in generateSafetyNumber keyA keyB == generateSafetyNumber keyB keyA

-- | The derivation recomputed with the Haskell references (an oracle: the
-- runtime uses HACL*'s HMAC/HKDF through the generated bindings).
referenceSafetyNumber :: ByteString -> ByteString -> String
referenceSafetyNumber a b =
    let (lo, hi) = if a <= b then (a, b) else (b, a)
        prk = hmacSHA256 (lo <> hi) (strToBS "UmbraVox_SafetyNumber_v2")
        okm = hkdfSHA256Expand prk (strToBS "digits") 60
    in take 60 (map (\w -> toEnum (fromEnum '0' + fromIntegral (w `mod` 10))) (BS.unpack okm))

-- | Property: runtime safety number = reference derivation (100 random pairs).
propMatchesReference :: IO Bool
propMatchesReference = checkProperty "runtime = Haskell reference derivation (100 random key pairs)" 100 $ \g ->
    let (keyA, g1) = nextBytes 32 g
        (keyB, _)  = nextBytes 32 g1
    in generateSafetyNumber keyA keyB == referenceSafetyNumber keyA keyB
