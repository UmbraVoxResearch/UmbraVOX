-- SPDX-License-Identifier: Apache-2.0
-- | Decoy lookups (N3, D22-09).  A real lookup goes out together with
-- 'decoyCount' lookups of random keys, through the same function, in random
-- order, each started up to 'maxStartGapUs' after the one before; and the
-- same bundle with random keys only is sent at random times.  The clock,
-- the randomness and the threads are given by the caller.  A decoy only
-- looks up: its result is dropped.
--
-- Residuals: a node that holds the real record can tell its key from a
-- random one, a lookup that finds its record stops asking early, and
-- whoever sees this host's traffic still sees what is dialled afterwards.
module UmbraVox.Network.DHT.Decoy
    ( DecoyEnv(..)
    , decoyCount
    , maxStartGapUs
    , runBundle
    , backgroundDelayUs
    , backgroundLoop
    ) where

import Control.Monad (replicateM, when)
import Data.Bits (shiftL, (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.List (sortOn)
import Data.Word (Word64)

data DecoyEnv = DecoyEnv
    { deRandom  :: Int -> IO ByteString   -- ^ random bytes
    , deSleep   :: Int -> IO ()           -- ^ microseconds
    , deRunning :: IO Bool                -- ^ whether lookups may still be made
    , deFork    :: IO () -> IO ()
    }

decoyCount :: Int
decoyCount = 2

maxStartGapUs :: Int
maxStartGapUs = 2 * 1000000

word64 :: DecoyEnv -> IO Word64
word64 env = BS.foldl' (\a b -> (a `shiftL` 8) .|. fromIntegral b) 0 <$> deRandom env 8

below :: DecoyEnv -> Int -> IO Int
below env n = fromIntegral . (`mod` fromIntegral n) <$> word64 env

-- | Start @real@ and 'decoyCount' copies of @decoy@ (which is given a
-- random owner key and capability of 32 bytes each).  Returns at once.
-- @real@ 'Nothing' makes one more decoy of it: the background bundle.
runBundle :: DecoyEnv -> (ByteString -> ByteString -> IO ()) -> Maybe (IO ()) -> IO ()
runBundle env decoy real = do
    let random = do
            owner <- deRandom env 32
            cap <- deRandom env 32
            running <- deRunning env
            when running (decoy owner cap)
        jobs = maybe random id real : replicate decoyCount random
    ranked <- mapM (\job -> (,) <$> word64 env <*> pure job) jobs
    gaps <- replicateM (length jobs - 1) (below env (maxStartGapUs + 1))
    let starts = scanl (+) 0 gaps
    mapM_ (\(start, job) -> deFork env (when (start > 0) (deSleep env start) >> job))
        (zip starts (map snd (sortOn fst ranked)))

-- | Mean, floor and cap of the time between background bundles.
meanSeconds, floorSeconds, capSeconds :: Double
meanSeconds = 900
floorSeconds = 60
capSeconds = 3600

-- | The next wait: 'floorSeconds' plus an exponential (memoryless, so the
-- times are not periodic), at most 'capSeconds'.
backgroundDelayUs :: DecoyEnv -> IO Int
backgroundDelayUs env = do
    w <- word64 env
    let u = (fromIntegral (w `div` 2048) + 1) / 9007199254740992 :: Double
        seconds = min capSeconds (floorSeconds - (meanSeconds - floorSeconds) * log u)
    pure (round (seconds * 1000000))

-- | Run @fire@ at random times until lookups may no longer be made.  The
-- wait is in steps of at most a second, so the loop ends soon after a stop.
backgroundLoop :: DecoyEnv -> IO () -> IO ()
backgroundLoop env fire = go =<< backgroundDelayUs env
  where
    go remaining = do
        running <- deRunning env
        when running $
            if remaining > 0
                then deSleep env (min remaining 1000000) >> go (remaining - 1000000)
                else do
                    fire
                    go =<< backgroundDelayUs env
