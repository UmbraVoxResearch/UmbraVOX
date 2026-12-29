-- SPDX-License-Identifier: Apache-2.0
-- | Random module test suite: CSPRNG output quality, readEntropy sanity,
-- and randomBytes basic contract tests.
module Test.Crypto.Random (runTests) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (ErrorCall, try)
import Control.Monad (filterM, forM)
import qualified Data.ByteString as BS
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isInfixOf, isSuffixOf)
import qualified Data.Set as Set
import Data.Word (Word8)
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath ((</>))
import System.Posix.Types (CPid(..))
import System.Timeout (timeout)
import Test.Util
import UmbraVox.Crypto.Random
    ( OSInputs(..), drawFreshFrom, drawFrom, newGenerator, randomBytes, readEntropy
    , seedGenerator )

runTests :: IO Bool
runTests = do
    putStrLn "Test.Crypto.Random"
    putStrLn (replicate 40 '-')
    results <- sequence
        [ testReadEntropyLength
        , testReadEntropyNonZero
        , testReadEntropyDistinct
        , testReadEntropyZeroLength
        , testRandomBytesLength
        , testRandomBytesNonZero
        , testRandomBytesDistinct
        , testRandomBytesZeroLength
        , testRandomBytesNegativeLength
        , testRandomBytesSmall
        , testRandomBytesLarge
        , testRandomBytesEntropyQuality
        , testConcurrentDraws
        , testFailedFirstSeeding
        , testBadLengthReads
        , testFailedCountReseed
        , testFailedTimeReseed
        , testFailedPidReseed
        , testFailedForkReseed
        , testFreshAfterStateCopy
        , testFreshFailingSource
        , testFreshWiring
        , testSeamUnused
        ]
    pure (and results)

-- | readEntropy should return exactly the requested number of bytes.
testReadEntropyLength :: IO Bool
testReadEntropyLength = do
    e16 <- readEntropy 16
    e32 <- readEntropy 32
    e64 <- readEntropy 64
    r1 <- assertEq "readEntropy 16 -> 16 bytes" 16 (BS.length e16)
    r2 <- assertEq "readEntropy 32 -> 32 bytes" 32 (BS.length e32)
    r3 <- assertEq "readEntropy 64 -> 64 bytes" 64 (BS.length e64)
    pure (r1 && r2 && r3)

-- | readEntropy output should not be all zeros (vanishingly unlikely).
testReadEntropyNonZero :: IO Bool
testReadEntropyNonZero = do
    e <- readEntropy 32
    assertEq "readEntropy 32 not all zeros" True (e /= BS.replicate 32 0)

-- | Two calls to readEntropy should produce different output.
testReadEntropyDistinct :: IO Bool
testReadEntropyDistinct = do
    e1 <- readEntropy 32
    e2 <- readEntropy 32
    assertEq "readEntropy produces distinct outputs" True (e1 /= e2)

-- | readEntropy 0 should return empty.
testReadEntropyZeroLength :: IO Bool
testReadEntropyZeroLength = do
    e <- readEntropy 0
    assertEq "readEntropy 0 -> empty" BS.empty e

-- | randomBytes should return exactly the requested number of bytes.
testRandomBytesLength :: IO Bool
testRandomBytesLength = do
    r16 <- randomBytes 16
    r32 <- randomBytes 32
    r64 <- randomBytes 64
    r1 <- assertEq "randomBytes 16 -> 16 bytes" 16 (BS.length r16)
    r2 <- assertEq "randomBytes 32 -> 32 bytes" 32 (BS.length r32)
    r3 <- assertEq "randomBytes 64 -> 64 bytes" 64 (BS.length r64)
    pure (r1 && r2 && r3)

-- | randomBytes output should not be all zeros.
testRandomBytesNonZero :: IO Bool
testRandomBytesNonZero = do
    r <- randomBytes 32
    assertEq "randomBytes 32 not all zeros" True (r /= BS.replicate 32 0)

-- | Two calls to randomBytes should produce different output.
testRandomBytesDistinct :: IO Bool
testRandomBytesDistinct = do
    r1 <- randomBytes 32
    r2 <- randomBytes 32
    assertEq "randomBytes produces distinct outputs" True (r1 /= r2)

-- | randomBytes 0 should return empty.
testRandomBytesZeroLength :: IO Bool
testRandomBytesZeroLength = do
    r <- randomBytes 0
    assertEq "randomBytes 0 -> empty" BS.empty r

-- | randomBytes with negative length should return empty.
testRandomBytesNegativeLength :: IO Bool
testRandomBytesNegativeLength = do
    r <- randomBytes (-5)
    assertEq "randomBytes (-5) -> empty" BS.empty r

-- | randomBytes for small sizes (1, 2, 3 bytes).
testRandomBytesSmall :: IO Bool
testRandomBytesSmall = do
    r1 <- randomBytes 1
    r2 <- randomBytes 2
    r3 <- randomBytes 3
    a <- assertEq "randomBytes 1 -> 1 byte" 1 (BS.length r1)
    b <- assertEq "randomBytes 2 -> 2 bytes" 2 (BS.length r2)
    c <- assertEq "randomBytes 3 -> 3 bytes" 3 (BS.length r3)
    pure (a && b && c)

-- | randomBytes for a larger request spanning multiple ChaCha20 blocks.
testRandomBytesLarge :: IO Bool
testRandomBytesLarge = do
    r <- randomBytes 1024
    assertEq "randomBytes 1024 -> 1024 bytes" 1024 (BS.length r)

-- | Basic entropy quality: check that at least 8 distinct byte values appear
-- in a 256-byte sample (extremely conservative check).
testRandomBytesEntropyQuality :: IO Bool
testRandomBytesEntropyQuality = do
    r <- randomBytes 256
    let bytes = BS.unpack r
        distinctCount = length $ filter id [ any (== w) bytes | w <- [0..255 :: Word8] ]
    -- With 256 random bytes, we expect ~163 distinct values on average.
    -- Requiring at least 8 is extremely conservative.
    assertEq "randomBytes 256 has >= 8 distinct byte values" True (distinctCount >= 8)

-- | Finding 2026-12-17: a draw could put a second state into the CSPRNG
-- while another thread held it, and that thread's put-back then waited for
-- some other draw, indefinitely in a quiet process.  16 threads draw at
-- once, then one draws alone; every draw must finish under the bound, and
-- no 32-byte output may repeat.
testConcurrentDraws :: IO Bool
testConcurrentDraws = do
    let threads = 16 :: Int
        draws = 400 :: Int
    dones <- mapM (const newEmptyMVar) [1 .. threads]
    mapM_ (\done -> forkIO (mapM (const (randomBytes 32)) [1 .. draws] >>= putMVar done)) dones
    outs <- timeout (60 * 1000000) (mapM takeMVar dones)
    lone <- timeout (10 * 1000000) (randomBytes 32)
    let values = maybe [] concat outs
        distinct = Set.size (Set.fromList values)
    assertEq "16 threads x 400 draws, then a lone draw, under the bound; no output repeated"
        (True, True, threads * draws)
        (outs /= Nothing, fmap BS.length lone == Just 32, distinct)

------------------------------------------------------------------------
-- A failing entropy source (UAT-01 claim 7-)
------------------------------------------------------------------------

-- | What the fake source does on its next reads.
data Source = Good | Absent | Short | Long

data Fake = Fake
    { fakeSource :: IORef Source
    , fakeReads  :: IORef Int        -- ^ reads so far; also varies the bytes
    , fakeForked :: IORef Bool
    , fakeTime   :: IORef Int
    , fakePID    :: IORef Int
    }

startTime :: Int
startTime = 1000000

newFake :: IO (Fake, OSInputs)
newFake = do
    f <- Fake <$> newIORef Good <*> newIORef 0 <*> newIORef False
              <*> newIORef startTime <*> newIORef 100
    let readIt n = do
            modifyIORef' (fakeReads f) (+ 1)
            k <- readIORef (fakeReads f)
            src <- readIORef (fakeSource f)
            let bytes m = Just (BS.pack (take m [ fromIntegral (i * 7 + k) | i <- [0 :: Int ..] ]))
            pure $ case src of
                Good -> bytes n
                Absent -> Nothing
                Short -> bytes (n - 1)
                Long -> bytes (n + 1)
    pure (f, OSInputs
        { osEntropy = readIt
        , osForked = do
            v <- readIORef (fakeForked f)
            writeIORef (fakeForked f) False
            pure v
        , osTime = fromIntegral <$> readIORef (fakeTime f)
        , osPID = CPid . fromIntegral <$> readIORef (fakePID f)
        })

-- | An action failed with an error: it returned no value at all.
failsClosed :: String -> IO a -> IO Bool
failsClosed label act = do
    r <- try act
    assertEq label True (either (\(_ :: ErrorCall) -> True) (const False) r)

testFailedFirstSeeding :: IO Bool
testFailedFirstSeeding = do
    (f, os) <- newFake
    gen <- newGenerator
    writeIORef (fakeSource f) Absent
    a <- failsClosed "first seeding, no entropy: seeding fails" (seedGenerator os gen)
    b <- failsClosed "first seeding, no entropy: a draw fails" (drawFrom os gen 32)
    c <- failsClosed "first seeding, no entropy: the next draw fails too" (drawFrom os gen 1)
    reads3 <- readIORef (fakeReads f)
    writeIORef (fakeSource f) Good
    out <- timeout (10 * 1000000) (drawFrom os gen 32)
    d <- assertEq "each failed attempt read the source again; a good read then gives bytes"
            (3, Just 32) (reads3, fmap BS.length out)
    pure (a && b && c && d)

testBadLengthReads :: IO Bool
testBadLengthReads = fmap and . forM [("too few", Short), ("too many", Long)] $ \(name, bad) -> do
    (f, os) <- newFake
    gen <- newGenerator
    writeIORef (fakeSource f) bad
    a <- failsClosed (name ++ " bytes at the first seeding: a draw fails") (drawFrom os gen 32)
    writeIORef (fakeSource f) Good
    out <- drawFrom os gen 32
    writeIORef (fakeTime f) (startTime + 301)
    writeIORef (fakeSource f) bad
    b <- failsClosed (name ++ " bytes at a reseed: a draw fails") (drawFrom os gen 32)
    writeIORef (fakeSource f) Good
    out' <- drawFrom os gen 32
    c <- assertEq (name ++ ": a good read then gives new bytes") True
            (BS.length out' == 32 && out /= out')
    pure (a && b && c)

-- | Seed, make a reseed due with @due@, fail it twice, apply @after@ (what
-- must not bring the old state back), fail again, then recover.
failedReseed :: String -> (Fake -> IO ()) -> (Fake -> IO ()) -> IO Bool
failedReseed name due after = do
    (f, os) <- newFake
    gen <- newGenerator
    first <- drawFrom os gen 1        -- 63 bytes stay buffered
    writeIORef (fakeSource f) Absent
    due f
    a <- failsClosed (name ++ ": the draw fails") (drawFrom os gen 16)
    b <- failsClosed (name ++ ": the next draw fails") (drawFrom os gen 16)
    after f
    c <- failsClosed (name ++ ": still no bytes from the old state") (drawFrom os gen 16)
    before <- readIORef (fakeReads f)
    writeIORef (fakeSource f) Good
    out <- drawFrom os gen 16
    now <- readIORef (fakeReads f)
    d <- assertEq (name ++ ": a good read is taken, and gives new bytes") (before + 1, True)
            (now, BS.length out == 16 && BS.length first == 1)
    pure (a && b && c && d)

testFailedCountReseed :: IO Bool
testFailedCountReseed = do
    (f, os) <- newFake
    gen <- newGenerator
    big <- drawFrom os gen 1048576    -- the reseed interval
    writeIORef (fakeSource f) Absent
    a <- failsClosed "reseed by output count: the draw fails" (drawFrom os gen 16)
    b <- failsClosed "reseed by output count: the next draw fails" (drawFrom os gen 16)
    writeIORef (fakeSource f) Good
    out <- drawFrom os gen 16
    now <- readIORef (fakeReads f)
    c <- assertEq "reseed by output count: a good read is taken, and gives new bytes"
            (4, 16, True) (now, BS.length out, out /= BS.take 16 big)
    pure (a && b && c)

testFailedTimeReseed :: IO Bool
testFailedTimeReseed = failedReseed "reseed by time"
    (\f -> writeIORef (fakeTime f) (startTime + 301))
    (\f -> writeIORef (fakeTime f) startTime)   -- the clock is set back

testFailedPidReseed :: IO Bool
testFailedPidReseed = failedReseed "reseed after a PID change"
    (\f -> writeIORef (fakePID f) 101)
    (const (pure ()))

testFailedForkReseed :: IO Bool
testFailedForkReseed = failedReseed "reseed after the fork flag, same PID"
    (\f -> writeIORef (fakeForked f) True)
    (const (pure ()))

-- | Two generators in one state stand for a generator and a thief's copy.
testFreshAfterStateCopy :: IO Bool
testFreshAfterStateCopy = do
    (f, os) <- newFake
    (thiefF, thiefOS) <- newFake
    gen <- newGenerator
    copy <- newGenerator
    a0 <- drawFrom os gen 1
    b0 <- drawFrom thiefOS copy 1
    a1 <- drawFrom os gen 32
    b1 <- drawFrom thiefOS copy 32
    control <- assertEq "the copy predicts an ordinary draw" (a0, a1) (b0, b1)
    -- The thief does not see the operating system's later bytes.
    writeIORef (fakeReads thiefF) 100
    before <- readIORef (fakeReads f)
    secret <- drawFreshFrom os gen 32
    now <- readIORef (fakeReads f)
    guess <- drawFrom thiefOS copy 32
    guess' <- drawFreshFrom thiefOS copy 32
    r1 <- assertEq "a fresh draw reads the source once" (before + 1) now
    r2 <- assertEq "the copy predicts a fresh draw neither way" (True, True)
            (secret /= guess, secret /= guess')
    second <- drawFreshFrom os gen 32
    third <- readIORef (fakeReads f)
    r3 <- assertEq "each fresh draw reads again" (now + 1, True) (third, second /= secret)
    pure (control && r1 && r2 && r3)

testFreshFailingSource :: IO Bool
testFreshFailingSource = do
    (f, os) <- newFake
    gen <- newGenerator
    _ <- drawFrom os gen 1            -- 63 bytes stay buffered
    writeIORef (fakeSource f) Absent
    a <- failsClosed "fresh draw, no entropy: fails" (drawFreshFrom os gen 16)
    b <- failsClosed "then an ordinary draw fails too: no buffered bytes"
            (drawFrom os gen 16)
    before <- readIORef (fakeReads f)
    writeIORef (fakeSource f) Good
    out <- timeout (10 * 1000000) (drawFrom os gen 16)
    now <- readIORef (fakeReads f)
    c <- assertEq "a good read is taken and gives bytes" (before + 1, Just 16)
            (now, fmap BS.length out)
    pure (a && b && c)

-- | A check of the source text, not of behaviour: the draws of healing keys
-- and handshake ephemerals name the fresh draw.
testFreshWiring :: IO Bool
testFreshWiring = fmap and . forM wanted $ \(path, line) -> do
    text <- readFile path
    assertEq (path ++ ": " ++ line) True (line `isInfixOf` text)
  where
    handshake = "src/UmbraVox/Protocol/Handshake.hs"
    chat = "src/UmbraVox/Chat/Session.hs"
    wanted =
        [ (chat, "sendChatMessage = sendChatMessageWith freshRandomBytes")
        , (chat, "recvChatMessage = recvChatMessageWith freshRandomBytes")
        , ("src/UmbraVox/Crypto/Signal/DoubleRatchet.hs",
           "ratchetDecryptWith freshRandomBytes classicalKeys")
        , (handshake, "spkSec <- freshRandomBytes 32")
        , (handshake, "d <- freshRandomBytes 32; z <- freshRandomBytes 32")
        , (handshake, "firstRatchetSecret <- freshRandomBytes 32")
        , (handshake, "eSec <- freshRandomBytes 32")
        , (handshake, "ekRand <- freshRandomBytes 32; mlkemRand <- freshRandomBytes 32")
        ]

-- | No module of the product names the test seam.
testSeamUnused :: IO Bool
testSeamUnused = do
    files <- concat <$> mapM sources ["src", "app"]
    let own = "src/UmbraVox/Crypto/Random.hs"
        seam = [ "OSInputs", "newGenerator", "seedGenerator", "drawFrom"
               , "drawFreshFrom", "readEntropyFrom" ]
    users <- filterM (\p -> do
                        text <- readFile p
                        pure (any (`isInfixOf` text) seam))
                     (filter (/= own) files)
    a <- assertEq "the scan sees the product sources" (True, True)
            (own `elem` files, length files > 100)
    b <- assertEq "no product module but Random names the test seam" [] users
    pure (a && b)
  where
    sources dir = do
        names <- listDirectory dir
        fmap concat . forM names $ \name -> do
            let p = dir </> name
            isDir <- doesDirectoryExist p
            if isDir then sources p else pure [p | ".hs" `isSuffixOf` p]
