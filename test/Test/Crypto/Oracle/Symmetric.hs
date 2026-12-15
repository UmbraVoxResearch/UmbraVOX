-- SPDX-License-Identifier: Apache-2.0
-- The Haskell references are deprecated as production code; here they are
-- called on purpose, as one leg of the oracle comparison.
{-# OPTIONS_GHC -Wno-deprecations #-}
-- | Non-HACL* oracles for the HACL* runtime primitives (owner decision
-- D06-C condition C3, TODO M36E.4).  Each runtime binding is compared with a
-- third-party implementation that shares no code with HACL* and with the
-- Haskell reference:
--
--   SHA-512            FFI.SHA512        = Monocypher crypto_sha512 = PQClean sha512 = reference
--   HMAC-SHA-512       FFI.HMAC          = Monocypher crypto_sha512_hmac = reference
--   HKDF-SHA-512       FFI.HKDF          = Monocypher crypto_sha512_hkdf = reference
--   HMAC/HKDF-SHA-256  FFI.HMAC/FFI.HKDF = RFC 2104/5869 composed here over PQClean sha256 = reference
--   ChaCha20 (IETF)    FFI.ChaCha20      = Monocypher crypto_chacha20_ietf = reference
--   Poly1305           FFI.Poly1305      = Monocypher crypto_poly1305 = reference
--   ChaCha20-Poly1305  ChaChaPoly        = Monocypher crypto_aead_init_ietf/write/read
--   SHA3-256/512, SHAKE128/256  FFI.Keccak = PQClean fips202 = reference
--
-- Monocypher (077a010) and PQClean common (202a8f96) are compiled into the
-- test binary only (csrc/PROVENANCE.tsv role test-oracle).  Inputs: fixed
-- lengths around the block sizes (including empty) and random cases.
module Test.Crypto.Oracle.Symmetric (runTests) where

import Data.Bits (xor)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.Word (Word8, Word32)
import Foreign.C.Types (CInt (..), CSize (..))
import Foreign.Marshal.Alloc (allocaBytes, allocaBytesAligned)
import Foreign.Ptr (Ptr, castPtr)

import Test.Util (PRNG, assertEq, checkPropertyIO, nextBytes, nextWord32)
import UmbraVox.Crypto.ChaChaPoly (chachaPolyDecrypt, chachaPolyEncrypt)
import qualified UmbraVox.Crypto.Generated.FFI.ChaCha20 as RtChaCha
import qualified UmbraVox.Crypto.Generated.FFI.HKDF as RtHKDF
import qualified UmbraVox.Crypto.Generated.FFI.HMAC as RtHMAC
import qualified UmbraVox.Crypto.Generated.FFI.Keccak as RtKeccak
import qualified UmbraVox.Crypto.Generated.FFI.Poly1305 as RtPoly
import qualified UmbraVox.Crypto.Generated.FFI.SHA512 as RtSHA512
import qualified UmbraVox.Crypto.HKDF as RefHKDF
import qualified UmbraVox.Crypto.HMAC as RefHMAC
import qualified UmbraVox.Crypto.Keccak as RefKeccak
import qualified UmbraVox.Crypto.Poly1305 as RefPoly
import qualified UmbraVox.Crypto.Random as RefChaCha
import qualified UmbraVox.Crypto.SHA512 as RefSHA512

-- Monocypher ------------------------------------------------------------

foreign import ccall safe "crypto_sha512"
    c_mono_sha512 :: Ptr Word8 -> Ptr Word8 -> CSize -> IO ()
foreign import ccall safe "crypto_sha512_hmac"
    c_mono_hmac512 :: Ptr Word8 -> Ptr Word8 -> CSize -> Ptr Word8 -> CSize -> IO ()
foreign import ccall safe "crypto_sha512_hkdf"
    c_mono_hkdf512 :: Ptr Word8 -> CSize -> Ptr Word8 -> CSize -> Ptr Word8 -> CSize
                   -> Ptr Word8 -> CSize -> IO ()
foreign import ccall safe "crypto_chacha20_ietf"
    c_mono_chacha20 :: Ptr Word8 -> Ptr Word8 -> CSize -> Ptr Word8 -> Ptr Word8 -> Word32
                    -> IO Word32
foreign import ccall safe "crypto_poly1305"
    c_mono_poly1305 :: Ptr Word8 -> Ptr Word8 -> CSize -> Ptr Word8 -> IO ()
foreign import ccall safe "crypto_aead_init_ietf"
    c_mono_aead_init :: Ptr () -> Ptr Word8 -> Ptr Word8 -> IO ()
foreign import ccall safe "crypto_aead_write"
    c_mono_aead_write :: Ptr () -> Ptr Word8 -> Ptr Word8 -> Ptr Word8 -> CSize
                      -> Ptr Word8 -> CSize -> IO ()
foreign import ccall safe "crypto_aead_read"
    c_mono_aead_read :: Ptr () -> Ptr Word8 -> Ptr Word8 -> Ptr Word8 -> CSize
                     -> Ptr Word8 -> CSize -> IO CInt

-- PQClean common (sha2.c, fips202.c) -----------------------------------

foreign import ccall safe "sha256"
    c_pq_sha256 :: Ptr Word8 -> Ptr Word8 -> CSize -> IO ()
foreign import ccall safe "sha512"
    c_pq_sha512 :: Ptr Word8 -> Ptr Word8 -> CSize -> IO ()
foreign import ccall safe "sha3_256"
    c_pq_sha3_256 :: Ptr Word8 -> Ptr Word8 -> CSize -> IO ()
foreign import ccall safe "sha3_512"
    c_pq_sha3_512 :: Ptr Word8 -> Ptr Word8 -> CSize -> IO ()
foreign import ccall safe "shake128"
    c_pq_shake128 :: Ptr Word8 -> CSize -> Ptr Word8 -> CSize -> IO ()
foreign import ccall safe "shake256"
    c_pq_shake256 :: Ptr Word8 -> CSize -> Ptr Word8 -> CSize -> IO ()

-- Marshalling: every input is copied ('BS.useAsCStringLen'), so C never sees
-- a null pointer, also for empty inputs.
withIn :: ByteString -> ((Ptr Word8, CSize) -> IO a) -> IO a
withIn bs f = BS.useAsCStringLen bs $ \(p, n) -> f (castPtr p, fromIntegral n)

out :: Int -> (Ptr Word8 -> IO ()) -> IO ByteString
out n f = allocaBytes (max 1 n) $ \p -> f p >> BS.packCStringLen (castPtr p, n)

hash1 :: Int -> (Ptr Word8 -> Ptr Word8 -> CSize -> IO ()) -> ByteString -> IO ByteString
hash1 n f m = withIn m $ \(mp, ml) -> out n (\o -> f o mp ml)

xof :: (Ptr Word8 -> CSize -> Ptr Word8 -> CSize -> IO ()) -> ByteString -> Int -> IO ByteString
xof f m n = withIn m $ \(mp, ml) -> out n (\o -> f o (fromIntegral n) mp ml)

monoHmac512 :: ByteString -> ByteString -> IO ByteString
monoHmac512 k m =
    withIn k $ \(kp, kl) -> withIn m $ \(mp, ml) -> out 64 (\o -> c_mono_hmac512 o kp kl mp ml)

monoHkdf512 :: ByteString -> ByteString -> ByteString -> Int -> IO ByteString
monoHkdf512 salt ikm info n =
    withIn salt $ \(sp, sl) -> withIn ikm $ \(ip, il) -> withIn info $ \(fp, fl) ->
        out n (\o -> c_mono_hkdf512 o (fromIntegral n) ip il sp sl fp fl)

monoChaCha :: ByteString -> ByteString -> Word32 -> ByteString -> IO ByteString
monoChaCha k nonce ctr pt =
    withIn k $ \(kp, _) -> withIn nonce $ \(np, _) -> withIn pt $ \(pp, pl) ->
        out (BS.length pt) (\o -> () <$ c_mono_chacha20 o pp pl kp np ctr)

monoPoly :: ByteString -> ByteString -> IO ByteString
monoPoly k m =
    withIn k $ \(kp, _) -> withIn m $ \(mp, ml) -> out 16 (\o -> c_mono_poly1305 o mp ml kp)

-- | Monocypher RFC 8439 AEAD: (ciphertext, tag).
monoSeal :: ByteString -> ByteString -> ByteString -> ByteString -> IO (ByteString, ByteString)
monoSeal k nonce ad pt =
    allocaBytesAligned 64 8 $ \ctx ->
    withIn k $ \(kp, _) -> withIn nonce $ \(np, _) ->
    withIn ad $ \(ap, al) -> withIn pt $ \(pp, pl) ->
    allocaBytes (max 1 (BS.length pt)) $ \ct -> allocaBytes 16 $ \tag -> do
        c_mono_aead_init ctx kp np
        c_mono_aead_write ctx ct tag ap al pp pl
        (,) <$> BS.packCStringLen (castPtr ct, BS.length pt) <*> BS.packCStringLen (castPtr tag, 16)

monoOpen :: ByteString -> ByteString -> ByteString -> ByteString -> ByteString
         -> IO (Maybe ByteString)
monoOpen k nonce ad ct tag =
    allocaBytesAligned 64 8 $ \ctx ->
    withIn k $ \(kp, _) -> withIn nonce $ \(np, _) ->
    withIn ad $ \(ap, al) -> withIn ct $ \(cp, cl) ->
    withIn tag $ \(tp, _) -> allocaBytes (max 1 (BS.length ct)) $ \pt -> do
        c_mono_aead_init ctx kp np
        rc <- c_mono_aead_read ctx pt tp ap al cp cl
        if rc == 0 then Just <$> BS.packCStringLen (castPtr pt, BS.length ct) else pure Nothing

-- | HMAC-SHA-256 (RFC 2104) and HKDF-SHA-256 (RFC 5869) composed here over
-- PQClean's SHA-256: neither HACL* nor the Haskell reference HMAC.
pqSha256 :: ByteString -> IO ByteString
pqSha256 = hash1 32 c_pq_sha256

pqHmac256 :: ByteString -> ByteString -> IO ByteString
pqHmac256 k0 m = do
    k1 <- if BS.length k0 > 64 then pqSha256 k0 else pure k0
    let k = k1 <> BS.replicate (64 - BS.length k1) 0
        pad c = BS.map (xor c) k
    inner <- pqSha256 (pad 0x36 <> m)
    pqSha256 (pad 0x5c <> inner)

pqHkdf256 :: ByteString -> ByteString -> ByteString -> Int -> IO ByteString
pqHkdf256 salt ikm info n = do
    prk <- pqHmac256 (if BS.null salt then BS.replicate 32 0 else salt) ikm
    let go prev i acc
            | BS.length acc >= n = pure (BS.take n acc)
            | otherwise = do
                t <- pqHmac256 prk (prev <> info <> BS.singleton i)
                go t (i + 1) (acc <> t)
    go BS.empty (1 :: Word8) BS.empty

-- Checks ------------------------------------------------------------------

-- | Lengths around the block sizes (64 for SHA-256/ChaCha20, 128 for SHA-512,
-- 136/72/168 for the Keccak rates), including empty.
edgeLens :: [Int]
edgeLens = [ 0, 1, 15, 16, 17, 55, 56, 63, 64, 65, 71, 72, 73, 111, 112, 127, 128, 129
           , 135, 136, 137, 167, 168, 169, 255, 256, 1000 ]

msgOfLen :: Int -> ByteString
msgOfLen n = BS.pack [fromIntegral ((i * 31 + 7) `mod` 251) | i <- [0 .. n - 1]]

-- | All legs equal; prints the failing case.
allEqual :: String -> [(String, ByteString)] -> IO Bool
allEqual name legs = case legs of
    [] -> pure False
    ((_, r) : rest)
        | all ((== r) . snd) rest -> pure True
        | otherwise -> do
            putStrLn ("  " ++ name ++ " mismatch: " ++ show [(l, hex v) | (l, v) <- legs])
            pure False

hex :: ByteString -> String
hex = concatMap (\w -> [digit (w `div` 16), digit (w `mod` 16)]) . BS.unpack
  where digit d = "0123456789abcdef" !! fromIntegral d

randLen :: Int -> PRNG -> (Int, PRNG)
randLen hi g = let (w, g') = nextWord32 g in (fromIntegral (w `mod` fromIntegral hi), g')

sha512Case :: ByteString -> IO Bool
sha512Case m = do
    rt <- RtSHA512.sha512 m
    mo <- hash1 64 c_mono_sha512 m
    pq <- hash1 64 c_pq_sha512 m
    allEqual ("SHA-512 len " ++ show (BS.length m))
        [("runtime", rt), ("monocypher", mo), ("pqclean", pq), ("reference", RefSHA512.sha512 m)]

hmacCase :: ByteString -> ByteString -> IO Bool
hmacCase k m = do
    rt512 <- RtHMAC.hmacSHA512 k m
    mo512 <- monoHmac512 k m
    rt256 <- RtHMAC.hmacSHA256 k m
    pq256 <- pqHmac256 k m
    a <- allEqual ("HMAC-SHA-512 key " ++ show (BS.length k) ++ " msg " ++ show (BS.length m))
        [("runtime", rt512), ("monocypher", mo512), ("reference", RefHMAC.hmacSHA512 k m)]
    b <- allEqual ("HMAC-SHA-256 key " ++ show (BS.length k) ++ " msg " ++ show (BS.length m))
        [("runtime", rt256), ("pqclean-composed", pq256), ("reference", RefHMAC.hmacSHA256 k m)]
    pure (a && b)

hkdfCase :: ByteString -> ByteString -> ByteString -> Int -> IO Bool
hkdfCase salt ikm info n = do
    rt512 <- RtHKDF.hkdfSHA512 salt ikm info n
    mo512 <- monoHkdf512 salt ikm info n
    rt256 <- RtHKDF.hkdfSHA256 salt ikm info (min n 8160)
    pq256 <- pqHkdf256 salt ikm info (min n 8160)
    let tag = " salt " ++ show (BS.length salt) ++ " ikm " ++ show (BS.length ikm) ++ " len " ++ show n
    a <- allEqual ("HKDF-SHA-512" ++ tag)
        [("runtime", rt512), ("monocypher", mo512), ("reference", RefHKDF.hkdf salt ikm info n)]
    b <- allEqual ("HKDF-SHA-256" ++ tag)
        [ ("runtime", rt256), ("pqclean-composed", pq256)
        , ("reference", RefHKDF.hkdfSHA256 salt ikm info (min n 8160)) ]
    pure (a && b)

chachaCase :: ByteString -> ByteString -> Word32 -> ByteString -> IO Bool
chachaCase k nonce ctr pt = do
    rt <- RtChaCha.chacha20Encrypt k nonce ctr pt
    mo <- monoChaCha k nonce ctr pt
    allEqual ("ChaCha20 len " ++ show (BS.length pt) ++ " ctr " ++ show ctr)
        [("runtime", rt), ("monocypher", mo), ("reference", RefChaCha.chacha20Encrypt k nonce ctr pt)]

polyCase :: ByteString -> ByteString -> IO Bool
polyCase k m = do
    rt <- RtPoly.poly1305 k m
    mo <- monoPoly k m
    allEqual ("Poly1305 len " ++ show (BS.length m))
        [("runtime", rt), ("monocypher", mo), ("reference", RefPoly.poly1305 k m)]

aeadCase :: ByteString -> ByteString -> ByteString -> ByteString -> IO Bool
aeadCase k nonce ad pt = do
    let (rtCt, rtTag) = chachaPolyEncrypt k nonce ad pt
    (moCt, moTag) <- monoSeal k nonce ad pt
    let name = "ChaCha20-Poly1305 ad " ++ show (BS.length ad) ++ " pt " ++ show (BS.length pt)
    a <- allEqual (name ++ " ciphertext||tag") [("runtime", rtCt <> rtTag), ("monocypher", moCt <> moTag)]
    moOpen <- monoOpen k nonce ad rtCt rtTag
    let rtOpen = chachaPolyDecrypt k nonce ad moCt moTag
        badTag = BS.map (xor 1) (BS.take 1 rtTag) <> BS.drop 1 rtTag
    moBad <- monoOpen k nonce ad rtCt badTag
    let rtBad = chachaPolyDecrypt k nonce ad rtCt badTag
        ok = moOpen == Just pt && rtOpen == Just pt && moBad == Nothing && rtBad == Nothing
    if ok then pure a else do
        putStrLn ("  " ++ name ++ ": cross-open or tamper verdicts differ: monocypher-opens-runtime="
                  ++ show (fmap hex moOpen) ++ " runtime-opens-monocypher=" ++ show (fmap hex rtOpen)
                  ++ " tampered accepted (mono, runtime)=" ++ show (moBad /= Nothing, rtBad /= Nothing))
        pure False

keccakCase :: ByteString -> Int -> IO Bool
keccakCase m n = do
    rt256 <- RtKeccak.sha3_256 m
    rt512 <- RtKeccak.sha3_512 m
    rt128x <- RtKeccak.shake128 m n
    rt256x <- RtKeccak.shake256 m n
    pq256 <- hash1 32 c_pq_sha3_256 m
    pq512 <- hash1 64 c_pq_sha3_512 m
    pq128x <- xof c_pq_shake128 m n
    pq256x <- xof c_pq_shake256 m n
    let tag = " len " ++ show (BS.length m)
    rs <- sequence
        [ allEqual ("SHA3-256" ++ tag)
            [("runtime", rt256), ("pqclean", pq256), ("reference", RefKeccak.sha3_256 m)]
        , allEqual ("SHA3-512" ++ tag)
            [("runtime", rt512), ("pqclean", pq512), ("reference", RefKeccak.sha3_512 m)]
        , allEqual ("SHAKE128" ++ tag ++ " out " ++ show n)
            [("runtime", rt128x), ("pqclean", pq128x), ("reference", RefKeccak.shake128 m n)]
        , allEqual ("SHAKE256" ++ tag ++ " out " ++ show n)
            [("runtime", rt256x), ("pqclean", pq256x), ("reference", RefKeccak.shake256 m n)]
        ]
    pure (and rs)

runTests :: IO Bool
runTests = do
    putStrLn "[Symmetric oracles] HACL* runtime vs Monocypher / PQClean vs Haskell reference"
    let key32 = msgOfLen 32
        nonce12 = BS.drop 3 (msgOfLen 15)
        edge f = and <$> mapM f edgeLens
    r1 <- assertEq "SHA-512 at edge lengths" True =<< edge (sha512Case . msgOfLen)
    r2 <- assertEq "HMAC at edge key and message lengths" True
            =<< (and <$> sequence [ hmacCase (msgOfLen kl) (msgOfLen ml)
                                  | kl <- [0, 1, 32, 64, 65, 128, 129, 200], ml <- [0, 1, 64, 128, 1000] ])
    r3 <- assertEq "HKDF at edge salt, ikm and output lengths" True
            =<< (and <$> sequence [ hkdfCase (msgOfLen sl) (msgOfLen 22) (msgOfLen 10) n
                                  | sl <- [0, 13, 32, 64, 129], n <- [1, 32, 42, 64, 65, 255, 1000] ])
    r4 <- assertEq "ChaCha20 at edge lengths and counters" True
            =<< (and <$> sequence [chachaCase key32 nonce12 c (msgOfLen l) | l <- edgeLens, c <- [0, 1, 7]])
    r5 <- assertEq "Poly1305 at edge lengths" True =<< edge (polyCase (msgOfLen 32) . msgOfLen)
    r6 <- assertEq "ChaCha20-Poly1305 at edge lengths" True
            =<< (and <$> sequence [ aeadCase key32 nonce12 (msgOfLen al) (msgOfLen pl)
                                  | al <- [0, 1, 12, 16, 17], pl <- edgeLens ])
    r7 <- assertEq "Keccak family at edge lengths" True =<< edge (\l -> keccakCase (msgOfLen l) 200)
    r8 <- checkPropertyIO "random cases, every primitive (100)" 100 randomCase
    pure (and [r1, r2, r3, r4, r5, r6, r7, r8])

randomCase :: PRNG -> IO Bool
randomCase g0 = do
    let (ml, g1) = randLen 600 g0
        (m, g2) = nextBytes ml g1
        (kl, g3) = randLen 200 g2
        (k, g4) = nextBytes kl g3
        (key, g5) = nextBytes 32 g4
        (nonce, g6) = nextBytes 12 g5
        (ctrW, g7) = nextWord32 g6
        (adl, g8) = randLen 64 g7
        (ad, g9) = nextBytes adl g8
        (on, _) = randLen 400 g9
        outLen = on + 1
        ctr = ctrW `mod` 1024
    rs <- sequence
        [ sha512Case m, hmacCase k m, hkdfCase k m ad outLen, chachaCase key nonce ctr m
        , polyCase key m, aeadCase key nonce ad m, keccakCase m outLen ]
    pure (and rs)
