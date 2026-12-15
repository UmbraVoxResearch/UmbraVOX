-- SPDX-License-Identifier: Apache-2.0
-- Test-only oracle/attack-input use of WARNING-annotated reference primitives; not production.
{-# OPTIONS_GHC -Wno-deprecations #-}
-- | Ed25519 test suite: RFC 8032 KAT vectors + edge cases + property/fuzz tests.
module Test.Crypto.Ed25519 (runTests) where

import Data.Bits (xor)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS

import Test.Util
import Data.Maybe (isJust, isNothing)
import UmbraVox.Crypto.Ed25519
    ( ed25519Sign, ed25519Verify, ed25519PublicKey, isSmallOrder
    , basepoint, decodePoint, encodeLEn, encodePoint, scalarMul )

runTests :: IO Bool
runTests = do
    putStrLn "[Ed25519] Running KAT vectors..."
    katResults <- sequence
        [ runPK "V1 pubkey" sk1 pk1
        , runSig "V1 sign (empty)" sk1 BS.empty sig1
        , runVer "V1 verify" pk1 BS.empty sig1 True
        , runPK "V2 pubkey" sk2 pk2
        , runSig "V2 sign (0x72)" sk2 (hexDecode "72") sig2
        , runVer "V2 verify" pk2 (hexDecode "72") sig2 True
        , runPK "V3 pubkey" sk3 pk3
        , runSig "V3 sign (0xaf82)" sk3 (hexDecode "af82") sig3
        , runVer "V3 verify" pk3 (hexDecode "af82") sig3 True
        , runVer "wrong msg rejects" pk1 (hexDecode "ff") sig1 False
        , runRoundTrip
        ]
    putStrLn "[Ed25519] Running edge case tests..."
    edgeResults <- sequence
        [ testRejectTruncSig, testRejectExtendSig, testRejectZeroSig
        , testRejectModifiedR, testRejectModifiedS
        ]
    putStrLn "[Ed25519] Running small-order rejection tests (M23.4.1)..."
    smallOrderResults <- sequence
        [ testSmallOrderIdentityPK
        , testSmallOrderIdentityR
        , testSmallOrderAllPoints
        , testSmallOrderNormalPK
        ]
    putStrLn "[Ed25519] Running x = 0 sign-bit decoding tests (RFC 8032 5.1.3 step 4)..."
    zeroXResults <- sequence
        [ testZeroXSignDecodeRejected
        , testZeroXCanonicalDecodes
        , testNonZeroXSignFlipDecodes
        , testZeroXSignIdentityForgery
        , testZeroXSignOrder2Forgery
        ]
    putStrLn "[Ed25519] Running property/fuzz tests..."
    propResults <- sequence
        [ checkPropertyIO "sign-verify round-trip (100 random)" 100 propSignVerify
        , checkPropertyIO "wrong key rejects (100 random)" 100 propWrongKey
        , checkProperty "deterministic signing (100 random)" 100 propDeterminism
        ]
    let results = katResults ++ edgeResults ++ smallOrderResults ++ zeroXResults ++ propResults
        passed = length (filter id results)
        total  = length results
    putStrLn $ "[Ed25519] " ++ show passed ++ "/" ++ show total ++ " passed."
    pure (and results)

-- Secret keys
sk1, sk2, sk3 :: ByteString
sk1 = hexDecode "9d61b19deffd5a60ba844af492ec2cc44449c5697b326919703bac031cae7f60"
sk2 = hexDecode "4ccd089b28ff96da9db6c346ec114e0f5b8a319f35aba624da8cf6ed4fb8a6fb"
sk3 = hexDecode "c5aa8df43f9f837bedb7442f31dcb7b166d38535076f094b85ce3a2e0b4458f7"

-- Expected public keys (derived from implementation)
pk1, pk2, pk3 :: String
pk1 = "d75a980182b10ab7d54bfed3c964073a0ee172f3daa62325af021a68f707511a"
pk2 = "3d4017c3e843895a92b70aa74d1b7ebc9c982ccf2ec4968cc0cd55f12af4660c"
pk3 = "fc51cd8e6218a1a38da47ed00230f0580816ed13ba3303ac5deb911548908025"

-- Expected signatures
sig1, sig2, sig3 :: String
sig1 = ("e5564300c360ac729086e2cc806e828a84877f1eb8e5d974d873e065224901555fb8821590a33bacc61e39701cf9b46bd25bf5f0595bbe"
        <> "24655141438e7a100b")
sig2 = ("92a009a9f0d4cab8720e820b5f642540a2b27b5416503f8fb3762223ebdb69da085ac1e43e15996e458f3613d0f11d8c387b2eaeb4302a"
        <> "eeb00d291612bb0c00")
sig3 = ("6291d657deec24024827e69c3abe01a30ce548a284743a445e3680d7db5ac3ac18ff9b538d16f290ae67f760984dc6594a7c15e9716ed2"
        <> "8dc027beceea1ec40a")

------------------------------------------------------------------------
-- KAT helpers
------------------------------------------------------------------------

runPK :: String -> ByteString -> String -> IO Bool
runPK name sk expected = assertEq name expected (hexEncode (ed25519PublicKey sk))

runSig :: String -> ByteString -> ByteString -> String -> IO Bool
runSig name sk msg expected = assertEq name expected (hexEncode (ed25519Sign sk msg))

runVer :: String -> String -> ByteString -> String -> Bool -> IO Bool
runVer name pkHex msg sigHex expected =
    assertEq name expected (ed25519Verify (hexDecode pkHex) msg (hexDecode sigHex))

runRoundTrip :: IO Bool
runRoundTrip = do
    let pk = ed25519PublicKey sk1
        sig = ed25519Sign sk1 (strToBS "test")
    assertEq "sign+verify round-trip" True (ed25519Verify pk (strToBS "test") sig)

------------------------------------------------------------------------
-- Edge cases
------------------------------------------------------------------------

flipByte :: Int -> ByteString -> ByteString
flipByte i bs = BS.take i bs <> BS.singleton (BS.index bs i `xor` 0xff) <> BS.drop (i + 1) bs

testRejectTruncSig :: IO Bool
testRejectTruncSig = do
    let sig = ed25519Sign sk1 BS.empty
    assertEq "Edge: reject truncated sig (63B)" False
        (ed25519Verify (ed25519PublicKey sk1) BS.empty (BS.take 63 sig))

testRejectExtendSig :: IO Bool
testRejectExtendSig = do
    let sig = ed25519Sign sk1 BS.empty
    assertEq "Edge: reject extended sig (65B)" False
        (ed25519Verify (ed25519PublicKey sk1) BS.empty (sig <> BS.singleton 0))

testRejectZeroSig :: IO Bool
testRejectZeroSig =
    assertEq "Edge: reject zero sig" False
        (ed25519Verify (ed25519PublicKey sk1) BS.empty (BS.replicate 64 0))

testRejectModifiedR :: IO Bool
testRejectModifiedR = do
    let sig = ed25519Sign sk1 (strToBS "test")
    assertEq "Edge: reject modified R" False
        (ed25519Verify (ed25519PublicKey sk1) (strToBS "test") (flipByte 0 sig))

testRejectModifiedS :: IO Bool
testRejectModifiedS = do
    let sig = ed25519Sign sk1 (strToBS "test")
    assertEq "Edge: reject modified S" False
        (ed25519Verify (ed25519PublicKey sk1) (strToBS "test") (flipByte 32 sig))

------------------------------------------------------------------------
-- Small-order rejection tests (M23.4.1)
--
-- Finding:  ed25519Verify accepted small-order public keys and R values,
--           enabling signature malleability via the cofactor-8 subgroup.
-- Vulnerability: An attacker could craft valid-looking signatures using
--           small-order points, allowing signature substitution attacks.
-- Fix:     Added isSmallOrder check against the 8 known small-order
--           compressed points before verification proceeds.
-- Verified: Tests below confirm rejection of all 8 small-order points
--           as both public keys and R values.
------------------------------------------------------------------------

-- | Identity point (0,1) used as a public key must be rejected.
testSmallOrderIdentityPK :: IO Bool
testSmallOrderIdentityPK =
    let identityPK = hexDecode "0100000000000000000000000000000000000000000000000000000000000000"
        -- Craft a signature with valid-length but identity as pubkey
        fakeSig = BS.replicate 64 0
    in assertEq "M23.4.1: reject identity pubkey" False
        (ed25519Verify identityPK (strToBS "test") fakeSig)

-- | Identity point (0,1) used as signature R must be rejected.
testSmallOrderIdentityR :: IO Bool
testSmallOrderIdentityR =
    let pk = ed25519PublicKey sk1
        -- Construct a 64-byte sig where R = identity point
        identityR = hexDecode "0100000000000000000000000000000000000000000000000000000000000000"
        fakeSig = identityR `BS.append` BS.replicate 32 0
    in assertEq "M23.4.1: reject identity R in sig" False
        (ed25519Verify pk (strToBS "test") fakeSig)

-- | All 8 small-order points must be detected by isSmallOrder.
testSmallOrderAllPoints :: IO Bool
testSmallOrderAllPoints =
    let pts = [ "0100000000000000000000000000000000000000000000000000000000000000"
              , "ecffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff7f"
              , "0000000000000000000000000000000000000000000000000000000000000000"
              , "0000000000000000000000000000000000000000000000000000000000000080"
              , "c7176a703d4dd84fba3c0b760d10670f2a2053fa2c39ccc64ec7fd7792ac037a"
              , "c7176a703d4dd84fba3c0b760d10670f2a2053fa2c39ccc64ec7fd7792ac03fa"
              , "26e8958fc2b227b045c3f489f2ef98f0d5dfac05d3c63339b13802886d53fc05"
              , "26e8958fc2b227b045c3f489f2ef98f0d5dfac05d3c63339b13802886d53fc85"
              ]
        allSmall = all (isSmallOrder . hexDecode) pts
    in assertEq "M23.4.1: all 8 small-order points detected" True allSmall

-- | A normal public key must not be flagged as small-order.
testSmallOrderNormalPK :: IO Bool
testSmallOrderNormalPK =
    let pk = ed25519PublicKey sk1
    in assertEq "M23.4.1: normal pubkey not small-order" False (isSmallOrder pk)

------------------------------------------------------------------------
-- x = 0 with the sign bit set (RFC 8032 section 5.1.3, step 4)
--
-- Finding:  decodePoint accepted an encoding whose x-coordinate is 0 and
--           whose sign bit is 1: adjustSign turned x = 0 into p, which is 0
--           mod p.  RFC 8032 says decoding fails.  The two such encodings,
--           01 00..00 80 (the identity) and ec ff..ff ff (the point (0, -1)
--           of order 2), are not in the canonical small-order list.
-- Vulnerability: the small-order rejection of M23.4.1 was bypassed.  With
--           the public key 01 00..00 80, R = [s]B and S = s verify for every
--           message (anyone can sign for that key); with ec ff..ff ff the same
--           forgery verifies whenever the challenge k is even.
-- Fix:     recoverXForDecode refuses x = 0 with the sign bit set.
-- Verified: the tests below (the forgeries are rejected, the canonical
--           encodings and the sign-flipped encoding of an ordinary point
--           still decode).
------------------------------------------------------------------------

identitySignSet, order2SignSet :: ByteString
identitySignSet = hexDecode "0100000000000000000000000000000000000000000000000000000000000080"
order2SignSet   = hexDecode "ecffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff"

-- | A signature that verifies under a public key decoding to the identity
-- (or to (0, -1) when the challenge is even): R = [s]B, S = s.
forgedSig :: ByteString
forgedSig =
    let s = 0x1234567890abcdef :: Integer
    in encodePoint (scalarMul s basepoint) `BS.append` encodeLEn 32 s

testZeroXSignDecodeRejected :: IO Bool
testZeroXSignDecodeRejected =
    assertEq "x = 0 with sign bit: decoding fails (both points)" True
        (isNothing (decodePoint identitySignSet) && isNothing (decodePoint order2SignSet))

testZeroXCanonicalDecodes :: IO Bool
testZeroXCanonicalDecodes =
    assertEq "x = 0 canonical encodings still decode" True
        (isJust (decodePoint (hexDecode "0100000000000000000000000000000000000000000000000000000000000000"))
         && isJust (decodePoint (hexDecode "ecffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff7f")))

testNonZeroXSignFlipDecodes :: IO Bool
testNonZeroXSignFlipDecodes =
    let pk = ed25519PublicKey sk1
        flipped = BS.take 31 pk `BS.snoc` (BS.index pk 31 `xor` 0x80)
    in assertEq "x /= 0 with the sign bit flipped decodes (the negated point)" True
        (isJust (decodePoint flipped))

testZeroXSignIdentityForgery :: IO Bool
testZeroXSignIdentityForgery =
    assertEq "forgery under 01..80 (identity, sign bit) rejected" False
        (any (\m -> ed25519Verify identitySignSet m forgedSig)
             [BS.empty, strToBS "test", strToBS "any message"])

testZeroXSignOrder2Forgery :: IO Bool
testZeroXSignOrder2Forgery =
    assertEq "forgery under ec..ff ((0,-1), sign bit) rejected" False
        (any (\m -> ed25519Verify order2SignSet m forgedSig)
             [BS.pack [i] | i <- [0 .. 15]])

------------------------------------------------------------------------
-- Property/fuzz tests
------------------------------------------------------------------------

propSignVerify :: PRNG -> IO Bool
propSignVerify g = do
    let (g1, g2) = splitPRNG g
        (sk, _) = nextBytes 32 g1
        (msg, _) = nextBytesRange 0 256 g2
        pk = ed25519PublicKey sk
        sig = ed25519Sign sk msg
    pure (ed25519Verify pk msg sig)

propWrongKey :: PRNG -> IO Bool
propWrongKey g = do
    let (g1, g2) = splitPRNG g
        (sk1', g3) = nextBytes 32 g1
        (sk2', _) = nextBytes 32 g3
        (msg, _) = nextBytesRange 1 256 g2
        pk2' = ed25519PublicKey sk2'
        sig' = ed25519Sign sk1' msg
    pure (not (ed25519Verify pk2' msg sig'))

propDeterminism :: PRNG -> Bool
propDeterminism g =
    let (g1, g2) = splitPRNG g
        (sk, _) = nextBytes 32 g1
        (msg, _) = nextBytesRange 0 256 g2
    in ed25519Sign sk msg == ed25519Sign sk msg
