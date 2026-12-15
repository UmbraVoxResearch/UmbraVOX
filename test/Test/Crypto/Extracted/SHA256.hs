-- SPDX-License-Identifier: Apache-2.0
-- | SHA-256: the implementation that actually runs, against independent input.
--
-- Since 2026-12-15 (D06-B) the runtime SHA-256 is UmbraVOX's own: the C that
-- @scripts/fstar-extract.sh@ extracts with KaRaMeL from the Low* implementation
-- in @test/evidence/formal-proofs/fstar/Impl.SHA256.*.fst@, reached through
-- "UmbraVox.Crypto.Generated.FFI.SHA256" and the adapter
-- @csrc/extracted/sha256.c@.  The F* gate proves @Impl.SHA256.Api.sha256@
-- equal to @Spec.SHA256.sha256@ with bounds and aliasing for every buffer
-- access.  It does not prove the C compiler, the extraction, the adapter, or
-- that the specification itself is FIPS 180-4.  These tests are that
-- evidence:
--
--   * the FIPS 180-4 examples (@test/vectors/rfc/sha256-nist.json@: empty,
--     "abc", the 448-bit two-block message), the 896-bit message and one
--     million times "a", byte-exact;
--   * a three-way differential against two independent implementations, the
--     Haskell reference ("UmbraVox.Crypto.SHA256") and HACL*'s verified C
--     (@Hacl_Hash_SHA2_hash_256@, linked for SHA-512/HMAC/HKDF and imported
--     here only, as a test oracle), for every length from 0 to 300 bytes (all
--     padding cases: 55/56 bytes in the last block, one and two padding
--     blocks, whole blocks) and for 200 pseudo-random lengths up to 70000;
--   * the same message from different buffers gives the same digest (no
--     dependence on alignment or on the bytes beyond the length);
--   * the length guard: 2^32 bytes would wrap in the C interface and is
--     refused before the call (checked on the guard, without allocating);
--   * a throughput measurement, reported only.
--
-- Nothing here skips: the implementation has one code path on every CPU.
module Test.Crypto.Extracted.SHA256 (runTests) where

import Control.Exception (ErrorCall, evaluate, try)
import Control.Monad (forM, forM_)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (isPrefixOf, tails)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.Word (Word32, Word8)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr, castPtr)
import qualified Data.ByteString.Unsafe as BSU
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory (doesFileExist)

import Test.Util (hexDecode, hexEncode, mkPRNG, nextBytes, nextWord32)
import UmbraVox.Crypto.FFILength (len32)
import qualified UmbraVox.Crypto.SHA256 as Ref
import qualified UmbraVox.Crypto.Generated.FFI.SHA256 as FFI

-- | HACL*'s SHA-256, a test oracle only: never imported outside the tests.
foreign import ccall safe "Hacl_Hash_SHA2_hash_256"
    c_hacl_sha256 :: Ptr Word8 -> Ptr Word8 -> Word32 -> IO ()

haclSHA256 :: ByteString -> IO ByteString
haclSHA256 m =
    allocaBytes 32 $ \out ->
    BSU.unsafeUseAsCStringLen m $ \(p, n) -> do
        c_hacl_sha256 out (castPtr p) (len32 n)
        BS.packCStringLen (castPtr out, 32)

-- | A running tally: passed, failed, and how many failures were printed.
type Tally = IORef (Int, Int, Int)

newTally :: IO Tally
newTally = newIORef (0, 0, 0)

check :: Tally -> String -> Bool -> IO ()
check t label ok = do
    (p, f, s) <- readIORef t
    if ok
        then writeIORef t (p + 1, f, s)
        else if s < 10
            then putStrLn ("  FAIL: " ++ label) >> writeIORef t (p, f + 1, s + 1)
            else writeIORef t (p, f + 1, s)

-- | Report a tally; a group with no checks is a failure (a lost vector file).
finish :: String -> Tally -> IO Bool
finish name t = do
    (p, f, s) <- readIORef t
    putStrLn $ "  [Extracted/SHA256] " ++ name ++ ": " ++ show p ++ "/" ++ show (p + f)
        ++ " passed" ++ (if s < f then " (" ++ show (f - s) ++ " further failures not printed)" else "")
    pure (f == 0 && p > 0)

runTests :: IO Bool
runTests = do
    putStrLn "[Extracted/SHA256] SHA-256, the runtime implementation (extracted from the verified Low* code)"
    linked <- FFI.ffiLinked
    r0 <- do
        t <- newTally
        check t "the C adapter is linked (sha256_link_probe)" linked
        finish "linked" t
    r1 <- testVectors
    r2 <- testDifferential
    r3 <- testBuffers
    r4 <- testLengthGuard
    throughput
    let ok = and [r0, r1, r2, r3, r4]
    putStrLn $ "[Extracted/SHA256] " ++ (if ok then "all groups passed." else "FAILED.")
    pure ok

-- | Pairs of (input_hex, output_hex) from the vector file, in file order.
vectorPairs :: String -> [(String, String)]
vectorPairs s = zip (field "\"input_hex\"") (field "\"output_hex\"")
  where
    field key = [ takeWhile (/= '"') (drop 1 (dropWhile (/= '"') (drop (length key) rest)))
                | rest <- tails s, key `isPrefixOf` rest ]

testVectors :: IO Bool
testVectors = do
    t <- newTally
    let path = "test/vectors/rfc/sha256-nist.json"
    present <- doesFileExist path
    check t (path ++ " is present") present
    pairs <- if present then vectorPairs . C8.unpack <$> BS.readFile path else pure []
    check t (path ++ ": 3 vectors (found " ++ show (length pairs) ++ ")") (length pairs == 3)
    forM_ pairs $ \(i, o) -> do
        d <- FFI.sha256 (hexDecode i)
        check t ("FIPS 180-4 vector, input " ++ take 16 i ++ "...: got " ++ hexEncode d) (hexEncode d == o)
    -- FIPS 180-4 / NIST CSRC examples not in the file.
    let msg896 = C8.pack ("abcdefghbcdefghicdefghijdefghijkefghijklfghijklmghijklmnhijklmno"
                       ++ "ijklmnopjklmnopqklmnopqrlmnopqrsmnopqrstnopqrstu")
    d896 <- FFI.sha256 msg896
    check t "896-bit message" (hexEncode d896 == "cf5b16a778af8380036ce59e7b0492370b249b11e8f07a51afac45037afee9d1")
    dM <- FFI.sha256 (BS.replicate 1000000 0x61)
    check t "one million times 'a'" (hexEncode dM == "cdc76e5c9914fb9281a1c7e284d73e67f1809a48a497200e046d39ccc7112cd0")
    finish "known answers" t

-- | Every length 0..300 and 200 pseudo-random lengths up to 70000, against the
-- independent Haskell implementation.
testDifferential :: IO Bool
testDifferential = do
    t <- newTally
    forM_ [0 .. 300] $ \n -> do
        let (m, _) = nextBytes n (mkPRNG (fromIntegral n + 1000))
        d <- FFI.sha256 m
        h <- haclSHA256 m
        check t ("length " ++ show n ++ ": extracted C /= Haskell reference") (d == Ref.sha256 m)
        check t ("length " ++ show n ++ ": extracted C /= HACL*") (d == h)
    let lens = take 200 (randomLengths (mkPRNG 4242))
    forM_ (zip [0 :: Int ..] lens) $ \(k, n) -> do
        let (m, _) = nextBytes n (mkPRNG (fromIntegral k + 77))
        d <- FFI.sha256 m
        h <- haclSHA256 m
        check t ("random length " ++ show n ++ ": extracted C /= Haskell reference") (d == Ref.sha256 m)
        check t ("random length " ++ show n ++ ": extracted C /= HACL*") (d == h)
    finish "differential vs Haskell reference and HACL*" t
  where
    randomLengths g = let (w, g') = nextWord32 g
                      in fromIntegral (w `mod` 70001) : randomLengths g'

-- | The digest depends on the message bytes only: the same message taken from
-- the middle of larger buffers (different offsets, different surrounding
-- bytes) and from a fresh copy hashes identically.
testBuffers :: IO Bool
testBuffers = do
    t <- newTally
    let (big, _) = nextBytes 4096 (mkPRNG 9)
    rs <- forM [(0, 1000), (1, 1000), (3, 1000), (17, 63), (5, 64), (7, 119), (9, 120)] $ \(off, n) -> do
        let slice = BS.take n (BS.drop off big)
        a <- FFI.sha256 slice
        b <- FFI.sha256 (BS.copy slice)
        pure (off, n, a == b && a == Ref.sha256 slice)
    forM_ rs $ \(off, n, ok) ->
        check t ("offset " ++ show off ++ ", length " ++ show n ++ ": same digest as a fresh copy") ok
    e <- FFI.sha256 BS.empty
    check t "empty message" (hexEncode e == "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855")
    finish "buffers" t

-- | Messages longer than 2^32 - 1 bytes are refused, never wrapped (the C
-- length is a uint32_t).  Checked on the guard every wrapper uses.
testLengthGuard :: IO Bool
testLengthGuard = do
    t <- newTally
    ok <- try (evaluate (len32 4294967295)) :: IO (Either ErrorCall Word32)
    check t "2^32 - 1 bytes accepted" (ok == Right maxBound)
    bad <- try (evaluate (len32 4294967296)) :: IO (Either ErrorCall Word32)
    check t "2^32 bytes refused" (either (const True) (const False) bad)
    finish "length guard" t

-- | Throughput of the extracted C, reported only.
throughput :: IO ()
throughput = do
    let m = BS.replicate (1024 * 1024) 0x5a
    t0 <- getMonotonicTimeNSec
    forM_ [1 .. 4 :: Int] $ \_ -> FFI.sha256 m >>= evaluate . BS.length
    t1 <- getMonotonicTimeNSec
    let secs = fromIntegral (t1 - t0) / 1e9 :: Double
    putStrLn $ "  [Extracted/SHA256] throughput: " ++ show (fromIntegral (4 :: Int) / secs)
        ++ " MB/s (4 x 1 MiB; reported only)"
