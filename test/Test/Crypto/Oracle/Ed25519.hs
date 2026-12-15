-- SPDX-License-Identifier: Apache-2.0
-- The Haskell reference is deprecated as variable-time production code; here it
-- is called on purpose, as one leg of the oracle comparison.
{-# OPTIONS_GHC -Wno-deprecations #-}
-- | Ed25519 three ways (owner decision D06-C, TODO M36E.1/M36E.4): the runtime
-- binding UmbraVox.Crypto.Generated.FFI.Ed25519Extended (HACL*'s portable
-- Hacl_Ed25519 behind csrc/hacl/bridge_ed25519.c, which adds the small-order
-- refusal of M23.4.1); Monocypher's crypto_ed25519 (077a010,
-- contrib/oracles/src/monocypher/src/optional), the third-party oracle that
-- shares no code with HACL*; and the Haskell reference UmbraVox.Crypto.Ed25519.
-- Monocypher is compiled into the test binary only (csrc/PROVENANCE.tsv role
-- test-oracle).  Three different codes; no module is compared with itself.
--
-- Checks:
--   * RFC 8032 section 7.1 TEST 1-3: public key, signature and verdict on
--     every leg;
--   * 200 random seeds and messages: the same public key and signature from
--     all three, all three accept, and all three refuse the signature with a
--     flipped bit and (for a non-empty message) the message with a flipped bit;
--   * S + L and S = L in place of S (scalar malleability): all three refuse;
--   * UmbraVOX's rules, runtime and reference only, since a third-party
--     library may legitimately differ there: the eight small-order encodings
--     as public key and as R are refused; the identity-key forgery
--     (A = identity, R = [s]B, S = s, valid for every message under RFC 8032
--     cofactorless verification) is refused, while raw Hacl_Ed25519_verify
--     accepts it, so the refusal is the adapter's own; the encodings with
--     x = 0 and the sign bit set (01 00..00 80, ec ff..ff ff; RFC 8032 5.1.3
--     step 4, TODO M36E.0) and the 19 encodings with y >= p are refused as
--     public key;
--   * the binding's length rules: a public key or signature of the wrong
--     length gives False, a secret key of the wrong length raises an IOError.
module Test.Crypto.Oracle.Ed25519 (runTests) where

import Control.Exception (IOException, try)
import Data.Bits (shiftL, xor)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BSU
import Data.ByteString (ByteString)
import Data.Word (Word8, Word32)
import Foreign.C.Types (CBool (..), CInt (..), CSize (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr, castPtr)

import Test.Util (PRNG, assertEq, checkPropertyIO, hexDecode, nextBytes, nextWord32)
import qualified UmbraVox.Crypto.Ed25519 as Reference
import UmbraVox.Crypto.SHA512 (sha512)
import qualified UmbraVox.Crypto.Generated.FFI.Ed25519Extended as Runtime

-- Monocypher (src/optional/monocypher-ed25519.h).  key_pair wipes its seed
-- argument, so it is given a copy.
foreign import ccall safe "crypto_ed25519_key_pair"
    c_mono_key_pair :: Ptr Word8 -> Ptr Word8 -> Ptr Word8 -> IO ()

foreign import ccall safe "crypto_ed25519_sign"
    c_mono_sign :: Ptr Word8 -> Ptr Word8 -> Ptr Word8 -> CSize -> IO ()

foreign import ccall safe "crypto_ed25519_check"
    c_mono_check :: Ptr Word8 -> Ptr Word8 -> Ptr Word8 -> CSize -> IO CInt

-- Raw HACL* verify (the runtime's own code, without the adapter's rule).
foreign import ccall safe "Hacl_Ed25519_verify"
    c_hacl_verify :: Ptr Word8 -> Word32 -> Ptr Word8 -> Ptr Word8 -> IO CBool

-- | Monocypher: (64-byte secret key, public key) of a 32-byte seed.
monoKeyPair :: ByteString -> IO (ByteString, ByteString)
monoKeyPair seed =
    allocaBytes 32 $ \seedCopy ->
    allocaBytes 64 $ \skOut ->
    allocaBytes 32 $ \pkOut ->
    BSU.unsafeUseAsCString seed $ \sp -> do
        copyBytes seedCopy (castPtr sp) 32
        c_mono_key_pair skOut pkOut seedCopy
        sk <- BS.packCStringLen (castPtr skOut, 64)
        pk <- BS.packCStringLen (castPtr pkOut, 32)
        pure (sk, pk)

monoPublicKey :: ByteString -> IO ByteString
monoPublicKey seed = snd <$> monoKeyPair seed

monoSign :: ByteString -> ByteString -> IO ByteString
monoSign seed msg = do
    (sk, _) <- monoKeyPair seed
    allocaBytes 64 $ \sigOut ->
        BSU.unsafeUseAsCString sk $ \skp ->
        BS.useAsCStringLen msg $ \(mp, ml) -> do
            c_mono_sign sigOut (castPtr skp) (castPtr mp) (fromIntegral ml)
            BS.packCStringLen (castPtr sigOut, 64)

monoVerify :: ByteString -> ByteString -> ByteString -> IO Bool
monoVerify pk msg sig
    | BS.length pk /= 32 || BS.length sig /= 64 = pure False
    | otherwise =
        BSU.unsafeUseAsCString sig $ \sp ->
        BSU.unsafeUseAsCString pk $ \pp ->
        BS.useAsCStringLen msg $ \(mp, ml) ->
            (== 0) <$> c_mono_check (castPtr sp) (castPtr pp) (castPtr mp) (fromIntegral ml)

haclVerify :: ByteString -> ByteString -> ByteString -> IO Bool
haclVerify pk msg sig =
    BSU.unsafeUseAsCString pk $ \pp ->
    BS.useAsCStringLen msg $ \(mp, ml) ->
    BSU.unsafeUseAsCString sig $ \sp -> do
        CBool r <- c_hacl_verify (castPtr pp) (fromIntegral ml) (castPtr mp) (castPtr sp)
        pure (r /= 0)

runTests :: IO Bool
runTests = do
    putStrLn ("[Ed25519 oracle] runtime (HACL* Hacl_Ed25519 + small-order refusal) vs Monocypher"
              ++ " vs Haskell reference")
    probe <- Runtime.ffiLinked
    r0 <- assertEq "runtime binding linked" True probe
    r1 <- rfcVectors
    r2 <- checkPropertyIO "Ed25519 runtime = Monocypher = reference (200 random seeds and messages)" 200 agree
    r3 <- malleability
    r4 <- ourRules
    r5 <- lengths
    pure (and [r0, r1, r2, r3, r4, r5])

hex :: ByteString -> String
hex = concatMap byte . BS.unpack
  where
    byte w = [digit (w `div` 16), digit (w `mod` 16)]
    digit d = "0123456789abcdef" !! fromIntegral d

-- | Every leg gives the vector's public key and signature and accepts it.
vector :: String -> ByteString -> ByteString -> ByteString -> ByteString -> IO Bool
vector name seed pk msg sig = do
    -- hexDecode drops an odd trailing digit, so a mistyped constant must fail
    -- here rather than shift every byte.
    lens <- assertEq (name ++ " (vector constants have their lengths)") [32, 32, 64]
                (map BS.length [seed, pk, sig])
    rtPk <- Runtime.ed25519PublicKey seed
    moPk <- monoPublicKey seed
    rtSig <- Runtime.ed25519Sign seed msg
    moSig <- monoSign seed msg
    rtOk <- Runtime.ed25519Verify pk msg sig
    moOk <- monoVerify pk msg sig
    rs <- sequence
        [ assertEq (name ++ " public key (runtime)") pk rtPk
        , assertEq (name ++ " public key (Monocypher)") pk moPk
        , assertEq (name ++ " public key (reference)") pk (Reference.ed25519PublicKey seed)
        , assertEq (name ++ " signature (runtime)") sig rtSig
        , assertEq (name ++ " signature (Monocypher)") sig moSig
        , assertEq (name ++ " signature (reference)") sig (Reference.ed25519Sign seed msg)
        , assertEq (name ++ " verifies (runtime)") True rtOk
        , assertEq (name ++ " verifies (Monocypher)") True moOk
        , assertEq (name ++ " verifies (reference)") True (Reference.ed25519Verify pk msg sig)
        ]
    pure (lens && and rs)

-- | RFC 8032 section 7.1, TEST 1, 2 and 3.
rfcVectors :: IO Bool
rfcVectors = do
    let h = hexDecode
    rs <- sequence
        [ vector "RFC 8032 7.1 TEST 1"
            (h "9d61b19deffd5a60ba844af492ec2cc44449c5697b326919703bac031cae7f60")
            (h "d75a980182b10ab7d54bfed3c964073a0ee172f3daa62325af021a68f707511a")
            BS.empty
            (h ("e5564300c360ac729086e2cc806e828a84877f1eb8e5d974d873e06522490155"
                ++ "5fb8821590a33bacc61e39701cf9b46bd25bf5f0595bbe24655141438e7a100b"))
        , vector "RFC 8032 7.1 TEST 2"
            (h "4ccd089b28ff96da9db6c346ec114e0f5b8a319f35aba624da8cf6ed4fb8a6fb")
            (h "3d4017c3e843895a92b70aa74d1b7ebc9c982ccf2ec4968cc0cd55f12af4660c")
            (h "72")
            (h ("92a009a9f0d4cab8720e820b5f642540a2b27b5416503f8fb3762223ebdb69da"
                ++ "085ac1e43e15996e458f3613d0f11d8c387b2eaeb4302aeeb00d291612bb0c00"))
        , vector "RFC 8032 7.1 TEST 3"
            (h "c5aa8df43f9f837bedb7442f31dcb7b166d38535076f094b85ce3a2e0b4458f7")
            (h "fc51cd8e6218a1a38da47ed00230f0580816ed13ba3303ac5deb911548908025")
            (h "af82")
            (h ("6291d657deec24024827e69c3abe01a30ce548a284743a445e3680d7db5ac3ac"
                ++ "18ff9b538d16f290ae67f760984dc6594a7c15e9716ed28dc027beceea1ec40a"))
        ]
    pure (and rs)

flipBit :: Int -> ByteString -> ByteString
flipBit i bs =
    let (byteIx, bitIx) = (i `div` 8, i `mod` 8)
        (a, b) = BS.splitAt byteIx bs
    in case BS.uncons b of
        Nothing -> bs
        Just (w, rest) -> a <> BS.cons (w `xor` (1 `shiftL` bitIx)) rest

-- | One random seed and message: the same key and signature everywhere, all
-- accept, all refuse a flipped signature bit and a flipped message bit.
agree :: PRNG -> IO Bool
agree g0 = do
    let (seed, g1) = nextBytes 32 g0
        (n, g2) = nextWord32 g1
        (msg, g3) = nextBytes (fromIntegral (n `mod` 300)) g2
        (b1, g4) = nextWord32 g3
        (b2, _) = nextWord32 g4
        sigBit = fromIntegral (b1 `mod` 512)
        msgBit = if BS.null msg then 0 else fromIntegral (b2 `mod` fromIntegral (8 * BS.length msg))
    rtPk <- Runtime.ed25519PublicKey seed
    moPk <- monoPublicKey seed
    rtSig <- Runtime.ed25519Sign seed msg
    moSig <- monoSign seed msg
    let refPk = Reference.ed25519PublicKey seed
        refSig = Reference.ed25519Sign seed msg
        badSig = flipBit sigBit rtSig
        badMsg = flipBit msgBit msg
        verdicts pk m s = do
            a <- Runtime.ed25519Verify pk m s
            b <- monoVerify pk m s
            pure [a, b, Reference.ed25519Verify pk m s]
    good <- verdicts rtPk msg rtSig
    bad1 <- verdicts rtPk msg badSig
    bad2 <- if BS.null msg then pure [False, False, False] else verdicts rtPk badMsg rtSig
    let ok = rtPk == refPk && moPk == refPk && rtSig == refSig && moSig == refSig
             && and good && not (or bad1) && not (or bad2)
    if ok then pure True else do
        putStrLn ("  Ed25519 oracle mismatch: seed=" ++ hex seed ++ " msg=" ++ hex msg
                  ++ " pk(runtime,mono,ref)=" ++ show (map hex [rtPk, moPk, refPk])
                  ++ " sig(runtime,mono,ref)=" ++ show (map hex [rtSig, moSig, refSig])
                  ++ " accept=" ++ show good ++ " flippedSig(bit " ++ show sigBit ++ ")=" ++ show bad1
                  ++ " flippedMsg=" ++ show bad2)
        pure False

-- | S + L and S = L in place of S: refused by all three (RFC 8032 5.1.7: S < L).
malleability :: IO Bool
malleability = do
    let seed = hexDecode "4ccd089b28ff96da9db6c346ec114e0f5b8a319f35aba624da8cf6ed4fb8a6fb"
        msg = hexDecode "72"
        pk = Reference.ed25519PublicKey seed
        sig = Reference.ed25519Sign seed msg
        (r, s) = BS.splitAt 32 sig
        sPlusL = Reference.encodeLEn 32 (Reference.decodeLE s + Reference.groupL)
        sEqL = Reference.encodeLEn 32 Reference.groupL
        refuse name sig' = do
            a <- Runtime.ed25519Verify pk msg sig'
            b <- monoVerify pk msg sig'
            assertEq (name ++ " refused (runtime, Monocypher, reference)") [False, False, False]
                [a, b, Reference.ed25519Verify pk msg sig']
    base <- assertEq "malleability base signature verifies (runtime)" True =<< Runtime.ed25519Verify pk msg sig
    a <- refuse "S + L" (r <> sPlusL)
    b <- refuse "S = L" (r <> sEqL)
    pure (base && a && b)

-- | UmbraVOX's own rules (runtime and reference; see the module header).
ourRules :: IO Bool
ourRules = do
    let seed = hexDecode "c5aa8df43f9f837bedb7442f31dcb7b166d38535076f094b85ce3a2e0b4458f7"
        -- R = [s]B with s = clamp(H(seed)) mod L: R is that seed's public key.
        rPoint = Reference.ed25519PublicKey seed
        sScalar = Reference.clampScalar (BS.take 32 (sha512 seed)) `mod` Reference.groupL
        forgedSig = rPoint <> Reference.encodeLEn 32 sScalar
        identity = BS.cons 1 (BS.replicate 31 0)
        msgs = map hexDecode ["", "00", "72", "af82", "756d627261766f78"]
        honestPk = Reference.ed25519PublicKey seed
        honestSig m = Reference.ed25519Sign seed m
        refuseBoth name pk m sig = do
            a <- Runtime.ed25519Verify pk m sig
            assertEq (name ++ " refused (runtime, reference)") [False, False]
                [a, Reference.ed25519Verify pk m sig]
        smallOrder =
            [ "0100000000000000000000000000000000000000000000000000000000000000"
            , "ecffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff7f"
            , "0000000000000000000000000000000000000000000000000000000000000000"
            , "0000000000000000000000000000000000000000000000000000000000000080"
            , "c7176a703d4dd84fba3c0b760d10670f2a2053fa2c39ccc64ec7fd7792ac037a"
            , "c7176a703d4dd84fba3c0b760d10670f2a2053fa2c39ccc64ec7fd7792ac03fa"
            , "26e8958fc2b227b045c3f489f2ef98f0d5dfac05d3c63339b13802886d53fc05"
            , "26e8958fc2b227b045c3f489f2ef98f0d5dfac05d3c63339b13802886d53fc85"
            ]
        signBitZeroX =
            [ "0100000000000000000000000000000000000000000000000000000000000080"
            , "ecffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff"
            ]
        -- y = p + i for i = 0..18: (0xed + i) ff .. ff 7f
        yAboveP = [ BS.cons (0xed + fromIntegral i) (BS.replicate 30 0xff <> BS.singleton 0x7f)
                  | i <- [0 .. 18 :: Int] ]
    forgeryHacl <- mapM (\m -> haclVerify identity m forgedSig) msgs
    rHacl <- assertEq "identity-key forgery accepted by raw Hacl_Ed25519_verify (RFC 8032 cofactorless)"
                (map (const True) msgs) forgeryHacl
    rForge <- and <$> mapM (\m -> refuseBoth ("identity-key forgery, msg=" ++ hex m) identity m forgedSig) msgs
    rSmallA <- and <$> mapM (\e -> refuseBoth ("small-order public key " ++ e) (hexDecode e) BS.empty
                                     (rPoint <> BS.replicate 32 0)) smallOrder
    rSmallR <- and <$> mapM (\e -> refuseBoth ("small-order R " ++ e) honestPk (hexDecode "72")
                                     (hexDecode e <> BS.drop 32 (honestSig (hexDecode "72")))) smallOrder
    rSign <- and <$> mapM (\e -> refuseBoth ("x = 0 with the sign bit as public key " ++ e) (hexDecode e)
                                     (hexDecode "72") forgedSig) signBitZeroX
    rYp <- and <$> mapM (\e -> refuseBoth ("y >= p as public key " ++ hex e) e (hexDecode "72") forgedSig) yAboveP
    lenOk <- assertEq "rule constants have their lengths" True
                (all ((== 32) . BS.length) (map hexDecode (smallOrder ++ signBitZeroX) ++ yAboveP))
    pure (and [rHacl, rForge, rSmallA, rSmallR, rSign, rYp, lenOk])

-- | Length rules of the runtime binding.
lengths :: IO Bool
lengths = do
    let seed = hexDecode "9d61b19deffd5a60ba844af492ec2cc44449c5697b326919703bac031cae7f60"
    pk <- Runtime.ed25519PublicKey seed
    sig <- Runtime.ed25519Sign seed BS.empty
    v1 <- Runtime.ed25519Verify (BS.take 31 pk) BS.empty sig
    v2 <- Runtime.ed25519Verify (pk <> BS.singleton 0) BS.empty sig
    v3 <- Runtime.ed25519Verify pk BS.empty (BS.take 63 sig)
    v4 <- Runtime.ed25519Verify pk BS.empty (sig <> BS.singleton 0)
    e1 <- try (Runtime.ed25519Sign (BS.take 31 seed) BS.empty) :: IO (Either IOException ByteString)
    e2 <- try (Runtime.ed25519PublicKey (seed <> BS.singleton 0)) :: IO (Either IOException ByteString)
    a <- assertEq "wrong-length public key or signature gives False" [False, False, False, False] [v1, v2, v3, v4]
    b <- assertEq "wrong-length secret key raises (sign, public key)" (True, True) (isLeft e1, isLeft e2)
    pure (a && b)
  where
    isLeft (Left _) = True
    isLeft (Right _) = False
