-- SPDX-License-Identifier: Apache-2.0
-- Test-only oracle/attack-input use of WARNING-annotated reference primitives; not production.
{-# OPTIONS_GHC -Wno-deprecations #-}
-- | ML-KEM-768 three ways (decision T13, TODO M36E.8): the runtime binding
-- UmbraVox.Crypto.Generated.FFI.MLKEM768 (mlkem-native's portable C with
-- HACL*'s SHA-3), PQClean ml-kem-768/clean (commit 202a8f96,
-- contrib/oracles/src/pqclean, byte-identical to upstream, compiled into the
-- test binary only: csrc/PROVENANCE.tsv role test-oracle) and the Haskell
-- reference UmbraVox.Crypto.MLKEM (an oracle).  Three different codes; no
-- module is compared with itself.  (mlkem-native and PQClean both descend
-- from the Kyber reference code: their agreement is not independent
-- evidence on its own, which is why the Haskell reference is the third leg.)
--
-- FIPS 203 is deterministic given its seeds, so every output is compared
-- byte for byte: KeyGen_internal(d, z), Encaps_internal(ek, m), Decaps on
-- the honest ciphertext, on a ciphertext with one bit flipped (implicit
-- rejection, K = J(z || c)) and on a random ciphertext.  Then the runtime's
-- own boundary: a ciphertext of the wrong length is rejected implicitly as
-- the reference does, a key or seed of the wrong length and a decapsulation
-- key that fails the FIPS 203 section 7.3 hash check are errors, an
-- encapsulation key that fails the section 7.2 modulus check gives Nothing.
module Test.Crypto.Oracle.MLKEMPQClean (runTests) where

import qualified Data.ByteString as BS
import Data.Bits (complementBit, xor)
import Data.ByteString (ByteString)
import Data.Word (Word8)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr, castPtr)

import Test.Util (assertEq, checkPropertyIO, nextBytes, nextWord32)
import Control.Exception (SomeException, evaluate, try)
import qualified UmbraVox.Crypto.Generated.FFI.MLKEM768 as Runtime
import UmbraVox.Crypto.MLKEM
    ( MLKEMCiphertext (..), MLKEMDecapKey (..), MLKEMEncapKey (..)
    , mlkemDecaps, mlkemEncaps, mlkemKeyGen
    )

foreign import ccall safe "PQCLEAN_MLKEM768_CLEAN_crypto_kem_keypair_derand"
    c_keypair_derand :: Ptr Word8 -> Ptr Word8 -> Ptr Word8 -> IO CInt

foreign import ccall safe "PQCLEAN_MLKEM768_CLEAN_crypto_kem_enc_derand"
    c_enc_derand :: Ptr Word8 -> Ptr Word8 -> Ptr Word8 -> Ptr Word8 -> IO CInt

foreign import ccall safe "PQCLEAN_MLKEM768_CLEAN_crypto_kem_dec"
    c_dec :: Ptr Word8 -> Ptr Word8 -> Ptr Word8 -> IO CInt

ekLen, dkLen, ctLen, ssLen :: Int
ekLen = 1184
dkLen = 2400
ctLen = 1088
ssLen = 32

-- A non-zero return from PQClean is an error, never a result.
checked :: String -> CInt -> IO ()
checked what rc
    | rc == 0 = pure ()
    | otherwise = ioError (userError (what ++ " returned " ++ show rc))

-- | KeyGen_internal(d, z): coins = d || z.
pqKeyGen :: ByteString -> ByteString -> IO (ByteString, ByteString)
pqKeyGen d z
    | BS.length d /= 32 || BS.length z /= 32 = ioError (userError "pqKeyGen: d and z are 32 bytes")
    | otherwise =
        BS.useAsCStringLen (d <> z) $ \(cp, _) ->
        allocaBytes ekLen $ \pk ->
        allocaBytes dkLen $ \sk -> do
            c_keypair_derand pk sk (castPtr cp) >>= checked "keypair_derand"
            (,) <$> BS.packCStringLen (castPtr pk, ekLen) <*> BS.packCStringLen (castPtr sk, dkLen)

-- | Encaps_internal(ek, m): coins = m.
pqEncaps :: ByteString -> ByteString -> IO (ByteString, ByteString)
pqEncaps ek m
    | BS.length ek /= ekLen || BS.length m /= 32 = ioError (userError "pqEncaps: bad lengths")
    | otherwise =
        BS.useAsCStringLen ek $ \(ep, _) ->
        BS.useAsCStringLen m $ \(mp, _) ->
        allocaBytes ctLen $ \ct ->
        allocaBytes ssLen $ \ss -> do
            c_enc_derand ct ss (castPtr ep) (castPtr mp) >>= checked "enc_derand"
            (,) <$> BS.packCStringLen (castPtr ct, ctLen) <*> BS.packCStringLen (castPtr ss, ssLen)

pqDecaps :: ByteString -> ByteString -> IO ByteString
pqDecaps dk ct
    | BS.length dk /= dkLen || BS.length ct /= ctLen = ioError (userError "pqDecaps: bad lengths")
    | otherwise =
        BS.useAsCStringLen dk $ \(dp, _) ->
        BS.useAsCStringLen ct $ \(cp, _) ->
        allocaBytes ssLen $ \ss -> do
            c_dec ss (castPtr cp) (castPtr dp) >>= checked "dec"
            BS.packCStringLen (castPtr ss, ssLen)

runTests :: IO Bool
runTests = do
    putStrLn "[ML-KEM-768 oracle] runtime (mlkem-native) vs PQClean ml-kem-768/clean vs Haskell reference"
    -- Fixed seeds first, so a failure names a reproducible case.
    let d0 = BS.pack [0 .. 31]
        z0 = BS.pack [32 .. 63]
        m0 = BS.pack [64 .. 95]
    fixed <- compareOne d0 z0 m0 0 (BS.replicate ctLen 0x5a)
    r1 <- assertEq "ML-KEM-768 fixed seeds: keys, encapsulation, decapsulation, implicit rejection" True fixed
    r2 <- checkPropertyIO "ML-KEM-768 runtime = PQClean = reference (100 random seed sets)" 100 $ \g0 -> do
        let (d, g1)   = nextBytes 32 g0
            (z, g2)   = nextBytes 32 g1
            (m, g3)   = nextBytes 32 g2
            (w, g4)   = nextWord32 g3
            (rnd, _)  = nextBytes ctLen g4
        compareOne d z m (fromIntegral (w `mod` fromIntegral (8 * ctLen))) rnd
    r3 <- runtimeBoundary d0 z0 m0
    pure (r1 && r2 && r3)

-- | All comparisons for one seed set; prints the first mismatch.
compareOne :: ByteString -> ByteString -> ByteString -> Int -> ByteString -> IO Bool
compareOne d z m bit rnd = do
    let (MLKEMEncapKey ek, dkKey@(MLKEMDecapKey dk)) = mlkemKeyGen d z
    (pk, sk) <- pqKeyGen d z
    (pct, pss) <- pqEncaps pk m
    (MLKEMEncapKey rek, rdkKey@(MLKEMDecapKey rdk)) <- Runtime.mlkemKeyGen d z
    rEnc <- Runtime.mlkemEncaps (MLKEMEncapKey rek) m
    case (mlkemEncaps (MLKEMEncapKey ek) m, rEnc) of
        (Nothing, _) -> report "reference rejected its own encapsulation key" >> pure False
        (_, Nothing) -> report "runtime rejected its own encapsulation key" >> pure False
        (Just (MLKEMCiphertext ct, ss), Just (MLKEMCiphertext rct, rss)) -> do
            let bad = flipBit bit ct
            pDec <- pqDecaps sk ct
            pBad <- pqDecaps sk bad
            pRnd <- pqDecaps sk rnd
            rDec <- Runtime.mlkemDecaps rdkKey (MLKEMCiphertext ct)
            rBad <- Runtime.mlkemDecaps rdkKey (MLKEMCiphertext bad)
            rRnd <- Runtime.mlkemDecaps rdkKey (MLKEMCiphertext rnd)
            let checks =
                    [ ("encapsulation key", ek == pk && rek == pk)
                    , ("decapsulation key", dk == sk && rdk == sk)
                    , ("ciphertext", ct == pct && rct == pct)
                    , ("shared secret (encaps)", ss == pss && rss == pss)
                    , ( "decaps honest"
                      , mlkemDecaps dkKey (MLKEMCiphertext ct) == pDec && pDec == ss && rDec == pDec )
                    , ( "decaps bit-flipped (implicit rejection)"
                      , mlkemDecaps dkKey (MLKEMCiphertext bad) == pBad && pBad /= ss && rBad == pBad )
                    , ( "decaps random ciphertext"
                      , mlkemDecaps dkKey (MLKEMCiphertext rnd) == pRnd && rRnd == pRnd )
                    ]
            case [name | (name, ok) <- checks, not ok] of
                [] -> pure True
                (name : _) -> report ("mismatch: " ++ name) >> pure False
  where
    report msg = putStrLn ("  ML-KEM-768 oracle " ++ msg)
    flipBit i bs =
        let (q, r) = i `divMod` 8
        in BS.take q bs <> BS.singleton (complementBit (BS.index bs q) r) <> BS.drop (q + 1) bs

-- | The runtime binding's own boundary, which PQClean's fixed-size API cannot
-- express.  Every case states the expected outcome; an exception where a
-- value is expected (or the reverse) fails.
runtimeBoundary :: ByteString -> ByteString -> ByteString -> IO Bool
runtimeBoundary d z m = do
    (ek@(MLKEMEncapKey ekBytes), dk@(MLKEMDecapKey dkBytes)) <- Runtime.mlkemKeyGen d z
    let refDk = snd (mlkemKeyGen d z)
        short = MLKEMCiphertext (BS.replicate (ctLen - 1) 0x11)
        long = MLKEMCiphertext (BS.replicate (ctLen + 7) 0x22)
        empty = MLKEMCiphertext BS.empty
        -- FIPS 203 7.3 hash check: H(ek) is stored at bytes 2336..2367 of dk.
        badHash = BS.take 2336 dkBytes <> BS.map (`xor` 1) (BS.take 1 (BS.drop 2336 dkBytes))
                  <> BS.drop 2337 dkBytes
        -- FIPS 203 7.2 modulus check: the first 12-bit coefficient set to 4095 >= q.
        unreduced = BS.pack [0xff, 0x0f] <> BS.drop 2 ekBytes
    wrongLen <- mapM (\c -> (== mlkemDecaps refDk c) <$> Runtime.mlkemDecaps dk c) [short, long, empty]
    hashErr <- isError (Runtime.mlkemDecaps (MLKEMDecapKey badHash) (MLKEMCiphertext (BS.replicate ctLen 0)))
    dkLenErr <- isError (Runtime.mlkemDecaps (MLKEMDecapKey (BS.take (dkLen - 1) dkBytes)) short)
    seedErr <- isError (Runtime.mlkemKeyGen (BS.take 31 d) z)
    seedErr2 <- isError (Runtime.mlkemKeyGen d (z <> BS.singleton 0))
    encUnreduced <- Runtime.mlkemEncaps (MLKEMEncapKey unreduced) m
    encShortKey <- Runtime.mlkemEncaps (MLKEMEncapKey (BS.take (ekLen - 1) ekBytes)) m
    encShortM <- Runtime.mlkemEncaps ek (BS.take 31 m)
    let checks =
            [ ("wrong-length ciphertexts rejected implicitly as the reference does", and wrongLen)
            , ("decapsulation key failing the hash check is an error", hashErr)
            , ("decapsulation key of the wrong length is an error", dkLenErr)
            , ("seeds of the wrong length are an error", seedErr && seedErr2)
            , ("unreduced encapsulation key gives Nothing", isNothingM encUnreduced)
            , ("encapsulation key of the wrong length gives Nothing", isNothingM encShortKey)
            , ("message of the wrong length gives Nothing", isNothingM encShortM)
            ]
    results <- mapM (\(name, ok) -> assertEq ("ML-KEM-768 runtime boundary: " ++ name) True ok) checks
    pure (and results)
  where
    isNothingM Nothing = True
    isNothingM (Just _) = False
    isError :: IO a -> IO Bool
    isError act = either exceptionRaised (const False) <$> try (act >>= evaluate)
    exceptionRaised :: SomeException -> Bool
    exceptionRaised _ = True
