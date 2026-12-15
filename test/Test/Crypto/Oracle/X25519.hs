-- SPDX-License-Identifier: Apache-2.0
-- The Haskell reference is deprecated as variable-time production code; here it
-- is called on purpose, as one leg of the oracle comparison.
{-# OPTIONS_GHC -Wno-deprecations #-}
-- | X25519 four ways (owner decision D06-C, TODO M36E.2/M36E.4): the runtime
-- binding UmbraVox.Crypto.Generated.FFI.X25519 (HACL*'s portable
-- Hacl_Curve25519_51 behind csrc/hacl/bridge_x25519.c); Monocypher's
-- crypto_x25519 (077a010, contrib/oracles/src/monocypher), the third-party
-- oracle that shares no code with HACL*; csrc/oracle/ladder_x25519.c, the
-- former runtime ladder, hand-written, over genuine fiat-crypto v0.1.6 field
-- code since M36E.2a (csrc/fiat/curve25519_64.c; of unverified origin
-- before); and the Haskell reference
-- UmbraVox.Crypto.Curve25519.  The two oracles are compiled into the test
-- binary only (csrc/PROVENANCE.tsv role test-oracle).  Four different codes;
-- no module is compared with itself.  (The CryptoGen module
-- UmbraVox.Crypto.Generated.X25519 re-exports the reference, and
-- csrc/generated/x25519.c is a link-probe stub, so neither is a fifth leg.)
--
-- Every leg must give the RFC 7748 section 5.2 and 6.1 vectors and the
-- 1- and 1000-iteration values of section 5.2; all four must agree on
-- random and edge inputs (non-canonical u >= p, bit 255 set, small u); the
-- low-order points of the RFC 7748 section 6.1 check must give Nothing on
-- the runtime and the reference and all-zero output from both oracles; the
-- base-point entry points must equal X25519(k, 9); and the runtime binding
-- must refuse inputs that are not 32 bytes.
module Test.Crypto.Oracle.X25519 (runTests) where

import Control.Monad (foldM)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BSU
import Data.ByteString (ByteString)
import Data.Word (Word8)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr, castPtr)

import Data.Maybe (isNothing)

import Test.Util (assertEq, checkPropertyIO, hexDecode, nextBytes)
import qualified UmbraVox.Crypto.Curve25519 as Reference
import qualified UmbraVox.Crypto.Generated.FFI.X25519 as Runtime

foreign import ccall safe "ladder_oracle_x25519"
    c_ladder_x25519 :: Ptr Word8 -> Ptr Word8 -> Ptr Word8 -> IO ()

foreign import ccall safe "ladder_oracle_x25519_base"
    c_ladder_x25519_base :: Ptr Word8 -> Ptr Word8 -> IO ()

foreign import ccall safe "ladder_oracle_x25519_link_probe"
    c_ladder_link_probe :: IO CInt

-- Monocypher: crypto_x25519(raw_shared_secret, your_secret_key, their_public_key).
foreign import ccall safe "crypto_x25519"
    c_mono_x25519 :: Ptr Word8 -> Ptr Word8 -> Ptr Word8 -> IO ()

foreign import ccall safe "crypto_x25519_public_key"
    c_mono_x25519_public_key :: Ptr Word8 -> Ptr Word8 -> IO ()

foreign import ccall safe "umbravox_x25519_base"
    c_runtime_x25519_base :: Ptr Word8 -> Ptr Word8 -> IO ()

-- | An oracle's raw output (32 bytes, all-zero for a low-order u).
rawWith :: (Ptr Word8 -> Ptr Word8 -> Ptr Word8 -> IO ()) -> ByteString -> ByteString -> IO ByteString
rawWith f k u
    | BS.length k /= 32 || BS.length u /= 32 = ioError (userError "oracle X25519: inputs are 32 bytes")
    | otherwise =
        BSU.unsafeUseAsCString k $ \kp ->
        BSU.unsafeUseAsCString u $ \up ->
        allocaBytes 32 $ \out -> do
            f out (castPtr kp) (castPtr up)
            BS.packCStringLen (castPtr out, 32)

-- | An oracle with the RFC 7748 section 6.1 all-zero check of the bindings.
checkedWith :: (Ptr Word8 -> Ptr Word8 -> Ptr Word8 -> IO ()) -> ByteString -> ByteString -> IO (Maybe ByteString)
checkedWith f k u = do
    r <- rawWith f k u
    pure (if BS.all (== 0) r then Nothing else Just r)

mono, ladder :: ByteString -> ByteString -> IO (Maybe ByteString)
mono = checkedWith c_mono_x25519
ladder = checkedWith c_ladder_x25519

baseWith :: (Ptr Word8 -> Ptr Word8 -> IO ()) -> ByteString -> IO ByteString
baseWith f k =
    BSU.unsafeUseAsCString k $ \kp ->
    allocaBytes 32 $ \out -> do
        f out (castPtr kp)
        BS.packCStringLen (castPtr out, 32)

runTests :: IO Bool
runTests = do
    putStrLn ("[X25519 oracle] runtime (HACL* Hacl_Curve25519_51) vs Monocypher"
              ++ " vs former runtime ladder vs Haskell reference")
    probe <- c_ladder_link_probe
    r0 <- assertEq "ladder oracle linked and active" 2 probe
    r1 <- vectors
    r2 <- iterated
    r3 <- lowOrder
    r4 <- edges
    r5 <- checkPropertyIO "X25519 runtime = Monocypher = ladder = reference (300 random scalar/u pairs)" 300 $
      \g0 -> do
        let (k, g1) = nextBytes 32 g0
            (u, _)  = nextBytes 32 g1
        agree k u
    r6 <- checkPropertyIO "X25519 base point: runtime = Monocypher = ladder base = X25519(k, 9) (100 scalars)" 100 $
      \g0 -> do
        let (k, _) = nextBytes 32 g0
        rb <- baseWith c_runtime_x25519_base k
        mb <- baseWith c_mono_x25519_public_key k
        lb <- baseWith c_ladder_x25519_base k
        let ref = Reference.x25519 k Reference.x25519Basepoint
        pure (Just rb == ref && mb == rb && lb == rb)
    r7 <- boundary
    pure (and [r0, r1, r2, r3, r4, r5, r6, r7])

-- | All four legs on one input; prints the input on a mismatch.
agree :: ByteString -> ByteString -> IO Bool
agree k u = do
    rt <- Runtime.x25519 k u
    mo <- mono k u
    la <- ladder k u
    let ref = Reference.x25519 k u
    if rt == ref && mo == ref && la == ref
        then pure True
        else do
            putStrLn ("  X25519 oracle mismatch: k=" ++ hex k ++ " u=" ++ hex u
                      ++ " runtime=" ++ showM rt ++ " monocypher=" ++ showM mo
                      ++ " ladder=" ++ showM la ++ " reference=" ++ showM ref)
            pure False
  where
    showM = maybe "Nothing" hex

hex :: ByteString -> String
hex = concatMap byte . BS.unpack
  where
    byte w = [digit (w `div` 16), digit (w `mod` 16)]
    digit d = "0123456789abcdef" !! fromIntegral d

-- | Every leg gives the expected value.
allGive :: String -> ByteString -> ByteString -> ByteString -> IO Bool
allGive name k u expected = do
    rt <- Runtime.x25519 k u
    mo <- mono k u
    la <- ladder k u
    let ref = Reference.x25519 k u
    -- hexDecode accepts odd-length strings, so a mistyped constant must
    -- fail here rather than shift every byte (it did once, in this suite).
    lens <- assertEq (name ++ " (vector constants are 32 bytes)") [32, 32, 32]
                (map BS.length [k, u, expected])
    a <- assertEq (name ++ " (runtime)") (Just expected) rt
    b <- assertEq (name ++ " (Monocypher)") (Just expected) mo
    c <- assertEq (name ++ " (ladder)") (Just expected) la
    d <- assertEq (name ++ " (reference)") (Just expected) ref
    pure (lens && a && b && c && d)

-- | RFC 7748 section 5.2 (two scalar/u pairs) and section 6.1 (the
-- Diffie-Hellman example: both public keys and the shared secret).
vectors :: IO Bool
vectors = do
    let h = hexDecode
        nine = Reference.x25519Basepoint
        alice = h "77076d0a7318a57d3c16c17251b26645df4c2f87ebc0992ab177fba51db92c2a"
        alicePub = h "8520f0098930a754748b7ddcb43ef75a0dbf3a0d26381af4eba4a98eaa9b4e6a"
        bob = h "5dab087e624a8a4b79e17f8b83800ee66f3bb1292618b6fd1c2f8b27ff88e0eb"
        bobPub = h "de9edb7d7b7dc1b4d35b61c2ece435373f8343c85b78674dadfc7e146f882b4f"
        shared = h "4a5d9d5ba4ce2de1728e3bf480350f25e07e21c947d19e3376f09b3c1e161742"
    results <- sequence
        [ allGive "RFC 7748 5.2 vector 1"
            (h "a546e36bf0527c9d3b16154b82465edd62144c0ac1fc5a18506a2244ba449ac4")
            (h "e6db6867583030db3594c1a424b15f7c726624ec26b3353b10a903a6d0ab1c4c")
            (h "c3da55379de9c6908e94ea4df28d084f32eccf03491c71f754b4075577a28552")
        , allGive "RFC 7748 5.2 vector 2"
            (h "4b66e9d4d1b4673c5ad22691957d6af5c11b6421e0ea01d42ca4169e7918ba0d")
            (h "e5210f12786811d3f4b7959d0538ae2c31dbe7106fc03c3efc4cd549c715a493")
            (h "95cbde9476e8907d7aade45cb4b873f88b595a68799fa152e6f8f7647aac7957")
        , allGive "RFC 7748 6.1 Alice public key" alice nine alicePub
        , allGive "RFC 7748 6.1 Bob public key" bob nine bobPub
        , allGive "RFC 7748 6.1 shared secret (Alice)" alice bobPub shared
        , allGive "RFC 7748 6.1 shared secret (Bob)" bob alicePub shared
        ]
    pure (and results)

-- | RFC 7748 section 5.2 iteration: k = u = 9; then (k, u) := (X25519(k, u), k).
iterated :: IO Bool
iterated = do
    let nine = Reference.x25519Basepoint
        after1 = hexDecode "422c8e7a6227d7bca1350b3e2bb7279f7897b87bb6854b783c60e80311ae3079"
        after1000 = hexDecode "684cf59ba83309552800ef566f2f4d3c1c3887c49360e3875f2eb94d99532c51"
        stepIO f (k, u) _ = do
            r <- f k u
            case r of
                Just k' -> pure (k', k)
                Nothing -> ioError (userError "X25519 iteration produced the all-zero value")
        stepRef (k, u) _ = (\k' -> (k', k)) <$> Reference.x25519 k u
        run f n = fst <$> foldM (stepIO f) (nine, nine) [1 .. n :: Int]
        runRef n = fst <$> foldM stepRef (nine, nine) [1 .. n :: Int]
    rt1 <- run Runtime.x25519 1
    rt1000 <- run Runtime.x25519 1000
    mo1 <- run mono 1
    mo1000 <- run mono 1000
    la1 <- run ladder 1
    la1000 <- run ladder 1000
    results <- sequence
        [ assertEq "RFC 7748 5.2 after 1 iteration (runtime)" after1 rt1
        , assertEq "RFC 7748 5.2 after 1 iteration (Monocypher)" after1 mo1
        , assertEq "RFC 7748 5.2 after 1 iteration (ladder)" after1 la1
        , assertEq "RFC 7748 5.2 after 1 iteration (reference)" (Just after1) (runRef 1)
        , assertEq "RFC 7748 5.2 after 1000 iterations (runtime)" after1000 rt1000
        , assertEq "RFC 7748 5.2 after 1000 iterations (Monocypher)" after1000 mo1000
        , assertEq "RFC 7748 5.2 after 1000 iterations (ladder)" after1000 la1000
        , assertEq "RFC 7748 5.2 after 1000 iterations (reference)" (Just after1000) (runRef 1000)
        ]
    pure (and results)

-- | u-coordinates of small order (RFC 7748 section 6.1 check; the list used
-- by libsodium and others, bit 255 clear): X25519(k, u) is the all-zero
-- value for every k, so the runtime and the reference give Nothing and both
-- oracles all-zero output.
lowOrder :: IO Bool
lowOrder = do
    let points = map hexDecode
            [ "0000000000000000000000000000000000000000000000000000000000000000"
            , "0100000000000000000000000000000000000000000000000000000000000000"
            , "e0eb7a7c3b41b8ae1656e3faf19fc46ada098deb9c32b1fd866205165f49b800"
            , "5f9c95bca3508c24b1d0b1559c83ef5b04445cc4581c8e86d8224eddd09f1157"
            , "ecffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff7f"
            , "edffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff7f"
            , "eeffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff7f"
            ]
        scalars = [BS.replicate 32 0x01, BS.pack [1 .. 32], BS.replicate 32 0xff]
    results <- sequence
        [ do rt <- Runtime.x25519 k u
             mraw <- rawWith c_mono_x25519 k u
             lraw <- rawWith c_ladder_x25519 k u
             pure (isNothing rt && isNothing (Reference.x25519 k u)
                   && BS.all (== 0) mraw && BS.all (== 0) lraw)
        | u <- points, k <- scalars ]
    assertEq "low-order u: runtime and reference Nothing, both oracles all-zero (7 points x 3 scalars)"
        (replicate (length results) True) results

-- | Edge u-coordinates: small values, the non-canonical range p..2^255-1,
-- and the same values with bit 255 set (which RFC 7748 masks).
edges :: IO Bool
edges = do
    let le :: Integer -> ByteString
        le n = BS.pack [fromIntegral ((n `div` (256 ^ i)) `mod` 256) | i <- [0 .. 31 :: Int]]
        p = 2 ^ (255 :: Int) - 19 :: Integer
        small = [le n | n <- [2 .. 10]]
        nearP = [le n | n <- [p - 2, p - 1, p, p + 1, p + 2, p + 9, 2 ^ (255 :: Int) - 1]]
        topSet u = BS.take 31 u <> BS.singleton (BS.index u 31 + 0x80)
        us = small ++ nearP ++ map topSet (small ++ nearP)
        ks = [BS.replicate 32 0x11, BS.pack [255, 254 .. 224], hexDecode
                "77076d0a7318a57d3c16c17251b26645df4c2f87ebc0992ab177fba51db92c2a"]
    results <- sequence [agree k u | u <- us, k <- ks]
    assertEq ("edge u values agree on all four legs (" ++ show (length results) ++ " cases)")
        (replicate (length results) True) results

-- | The runtime binding refuses inputs that are not 32 bytes (M35A).
boundary :: IO Bool
boundary = do
    let k = BS.replicate 32 0x42
        u = Reference.x25519Basepoint
    cases <- sequence
        [ Runtime.x25519 (BS.take 31 k) u
        , Runtime.x25519 (k <> BS.singleton 0) u
        , Runtime.x25519 k (BS.take 31 u)
        , Runtime.x25519 k (u <> BS.singleton 0)
        , Runtime.x25519 BS.empty BS.empty
        ]
    assertEq "runtime binding: inputs that are not 32 bytes give Nothing" (replicate 5 Nothing) cases
