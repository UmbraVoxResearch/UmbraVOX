-- SPDX-License-Identifier: Apache-2.0
-- | Shared test utilities: deterministic PRNG, property-based test runner,
-- hex encoding/decoding, and common helpers.
--
-- The PRNG uses a 64-bit LCG (Knuth constants) with seed=42 for
-- reproducible property tests per attic/doc-legacy-2026-04-28/14-code-generation.md.
module Test.Util
    ( -- * Hex helpers
      hexEncode
    , hexDecode
    , strToBS
      -- * Deterministic PRNG
    , PRNG
    , mkPRNG
    , nextWord32
    , nextWord8
    , nextBytes
    , nextBytesRange
    , splitPRNG
      -- * Property test runner
    , checkProperty
    , checkPropertyIO
      -- * Test helpers
    , assertEq
    , requireJust
      -- * Concurrency
    , together
      -- * Exception capture
    , captureSync
      -- * Temp directory
    , getProjectTmpDir, withLoopback
      -- * Readiness
    , retryConnect
    ) where

import UmbraVox.App.Options (Options(..), currentOptions, setOptions)
import Control.Concurrent (forkOn, newEmptyMVar, putMVar, takeMVar, threadDelay, yield)
import Control.Monad (forM, unless)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Control.Exception (IOException, SomeAsyncException, SomeException, bracket_, catch, fromException, throwIO, try)
import Data.Bits ((.&.), shiftR, xor)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Char (digitToInt, intToDigit)
import Data.Maybe (fromMaybe)
import Data.Word (Word8, Word32, Word64)
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory)
import System.Environment (lookupEnv)
import System.FilePath ((</>))

------------------------------------------------------------------------
-- Hex encoding / decoding (consolidated from all test modules)
------------------------------------------------------------------------

hexEncode :: ByteString -> String
hexEncode = concatMap byteToHex . BS.unpack
  where
    byteToHex b = [intToDigit (fromIntegral (b `shiftR` 4)),
                   intToDigit (fromIntegral (b .&. 0x0f))]

hexDecode :: String -> ByteString
hexDecode [] = BS.empty
hexDecode [_] = BS.empty
hexDecode (h:l:r) = BS.cons (fromIntegral (digitToInt h * 16 + digitToInt l) :: Word8)
                            (hexDecode r)

strToBS :: String -> ByteString
strToBS = BS.pack . map (fromIntegral . fromEnum)

------------------------------------------------------------------------
-- Deterministic PRNG (64-bit LCG, Knuth constants)
------------------------------------------------------------------------

-- | Deterministic pseudo-random number generator.
-- Uses a 64-bit linear congruential generator with full period.
newtype PRNG = PRNG Word64

-- | Create a PRNG with the given seed. Default seed is 42.
mkPRNG :: Word64 -> PRNG
mkPRNG = PRNG

-- | Generate a random Word32 and advance the state.
nextWord32 :: PRNG -> (Word32, PRNG)
nextWord32 (PRNG s) =
    let !s' = s * 6364136223846793005 + 1442695040888963407
    in (fromIntegral (s' `shiftR` 32), PRNG s')

-- | Generate a random Word8 and advance the state.
nextWord8 :: PRNG -> (Word8, PRNG)
nextWord8 g = let (w, g') = nextWord32 g in (fromIntegral w, g')

-- | Generate a random ByteString of exactly @n@ bytes.
nextBytes :: Int -> PRNG -> (ByteString, PRNG)
nextBytes n g0 = go n g0 []
  where
    go 0 g acc = (BS.pack (reverse acc), g)
    go !remaining g acc =
        let (!w, !g') = nextWord32 g
            !b0 = fromIntegral w :: Word8
            !b1 = fromIntegral (w `shiftR` 8) :: Word8
            !b2 = fromIntegral (w `shiftR` 16) :: Word8
            !b3 = fromIntegral (w `shiftR` 24) :: Word8
            bytes = [b0, b1, b2, b3]
            take' = take (min 4 remaining) bytes
        in go (remaining - length take') g' (reverse take' ++ acc)

-- | Generate a random ByteString with length in @[lo, hi]@.
nextBytesRange :: Int -> Int -> PRNG -> (ByteString, PRNG)
nextBytesRange lo hi g =
    let (!w, !g') = nextWord32 g
        !len = lo + fromIntegral (w `mod` fromIntegral (hi - lo + 1))
    in nextBytes len g'

-- | Split a PRNG into two independent generators.
splitPRNG :: PRNG -> (PRNG, PRNG)
splitPRNG (PRNG s) =
    let !s1 = s * 6364136223846793005 + 1442695040888963407
        !s2 = s1 * 6364136223846793005 + 1442695040888963407
    in (PRNG (s1 `xor` 0xdeadbeef), PRNG (s2 `xor` 0xcafebabe))

------------------------------------------------------------------------
-- Property test runner
------------------------------------------------------------------------

-- | The generator of iteration @i@ of a property run (base seed 42).
--
-- Each iteration gets its own generator, seeded by the SplitMix64 mix of
-- (42, i).  The runners used to advance one shared generator by one word per
-- iteration, whatever the property consumed, so iteration i+1 saw the stream
-- of iteration i shifted by four bytes: the inputs were almost all the same
-- (audit M7).
iterationPRNG :: Int -> PRNG
iterationPRNG i = PRNG (splitMix64 (42 + fromIntegral (i + 1) * 0x9E3779B97F4A7C15))
  where
    splitMix64 :: Word64 -> Word64
    splitMix64 z0 =
        let z1 = (z0 `xor` (z0 `shiftR` 30)) * 0xBF58476D1CE4E5B9
            z2 = (z1 `xor` (z1 `shiftR` 27)) * 0x94D049BB133111EB
        in z2 `xor` (z2 `shiftR` 31)

-- | Run a pure property test @n@ times with deterministic, per-iteration
-- independent generators ('iterationPRNG').
-- Prints pass/fail with iteration count.
checkProperty :: String -> Int -> (PRNG -> Bool) -> IO Bool
checkProperty name n prop = go 0
  where
    go !i
        | i >= n = do
            putStrLn $ "  PASS: " ++ name ++ " (" ++ show n ++ " iterations)"
            pure True
        | prop (iterationPRNG i) = go (i + 1)
        | otherwise = do
            putStrLn $ "  FAIL: " ++ name ++ " (at iteration " ++ show i ++ ")"
            pure False

-- | Run an IO property test @n@ times with deterministic, per-iteration
-- independent generators ('iterationPRNG').
checkPropertyIO :: String -> Int -> (PRNG -> IO Bool) -> IO Bool
checkPropertyIO name n prop = go 0
  where
    go !i
        | i >= n = do
            putStrLn $ "  PASS: " ++ name ++ " (" ++ show n ++ " iterations)"
            pure True
        | otherwise = do
            ok <- prop (iterationPRNG i)
            if ok
                then go (i + 1)
                else do
                    putStrLn $ "  FAIL: " ++ name ++ " (at iteration " ++ show i ++ ")"
                    pure False

------------------------------------------------------------------------
-- Test assertion helper
------------------------------------------------------------------------

-- | Assert two values are equal, printing a message on failure.
-- | The value of a 'Just' that a test needs as a precondition, such as the
-- encapsulation of a valid ML-KEM key.  'Nothing' aborts the test with an
-- exception, which the harness reports as a named failure (never a pass).
requireJust :: String -> Maybe a -> a
requireJust what = fromMaybe (error ("test precondition failed: " ++ what ++ " gave Nothing"))

assertEq :: (Eq a, Show a) => String -> a -> a -> IO Bool
assertEq name expected got =
    if expected == got
        then putStrLn ("  PASS: " ++ name) >> pure True
        else do
            putStrLn $ "  FAIL: " ++ name
            putStrLn $ "    expected: " ++ show expected
            putStrLn $ "    got:      " ++ show got
            pure False

------------------------------------------------------------------------
-- Exception capture

-- | Runs an action and returns a synchronous exception as 'Left'.  Asynchronous
-- exceptions (timeout, thread kill, user interrupt) are rethrown: they say
-- nothing about the code under test and are never swallowed.
captureSync :: IO a -> IO (Either SomeException a)
captureSync action = (Right <$> action) `catch` \e ->
    case fromException e of
        Just (_ :: SomeAsyncException) -> throwIO e
        Nothing -> pure (Left e)

------------------------------------------------------------------------
-- Project-local temp directory
------------------------------------------------------------------------

-- | Get a writable temporary directory for tests.
--
-- Resolution order:
--   1. UMBRAVOX_TEST_TMPDIR env var, if set (explicit override).
--   2. Inside the hermetic VM (UMBRAVOX_VM=1): the system temp dir
--      (a real tmpfs that supports POSIX fcntl locks + mmap), under an
--      umbravox-test subdir. SQLite-backed tests should run on a known-good
--      local filesystem rather than the copied source tree at /work/umbravox.
--      NOTE: this is defensive hygiene only — the OutboundQueue SQLite hang
--      reproduces even on this tmpfs, so the root cause is in the SQLite
--      layer itself, not the backing filesystem (see UMBRAVOX_SUITE_TIMEOUT).
--   3. Otherwise (host runs): build/test-tmp/, so artifacts stay inspectable.
-- | Run with loopback addresses accepted, as cards on the test machine
-- need (allow_loopback).
withLoopback :: IO a -> IO a
withLoopback act = do
    saved <- currentOptions
    bracket_ (setOptions saved { optAllowLoopback = Just True }) (setOptions saved) act

getProjectTmpDir :: IO FilePath
getProjectTmpDir = do
    mdir <- lookupEnv "UMBRAVOX_TEST_TMPDIR"
    dir <- case mdir of
        Just d  -> pure d
        Nothing -> do
            inVM <- lookupEnv "UMBRAVOX_VM"
            case inVM of
                Just _  -> (</> "umbravox-test") <$> getTemporaryDirectory
                Nothing -> pure "build/test-tmp"
    createDirectoryIfMissing True dir
    pure dir

-- | Connect to a server that a test has just started in another thread:
-- retry the connect on an I/O error (typically "Connection refused" before
-- the server has bound its port), every 50 ms for up to 5 s, then rethrow
-- the last error.  This replaces a fixed 50 ms sleep, which a loaded VM
-- outran (D5, 2026-12-15: suites transport and hardening-tcp aborted with
-- "Connection refused"); a server that never comes up still fails.
retryConnect :: IO a -> IO a
retryConnect act = go (100 :: Int)
  where
    go n = do
        r <- try act
        case r of
            Right x -> pure x
            Left (e :: IOException)
                | n <= 1 -> throwIO e
                | otherwise -> threadDelay 50000 >> go (n - 1)

-- | Run the actions in threads that start at the same moment, spread over the
-- capabilities, and wait for all.  For races on shared state.  An
-- exception of one action is thrown here.
together :: [IO a] -> IO [a]
together actions = do
    ready <- newIORef (0 :: Int)
    dones <- forM (zip [0 ..] actions) $ \(i, act) -> do
        done <- newEmptyMVar
        let start = do
                n <- readIORef ready
                unless (n >= length actions) (yield >> start)
        _ <- forkOn i $ do
            atomicModifyIORef' ready (\n -> (n + 1, ()))
            start
            tried act >>= putMVar done
        pure done
    mapM (\done -> takeMVar done >>= either throwIO pure) dones
  where
    tried :: IO b -> IO (Either SomeException b)
    tried = try
