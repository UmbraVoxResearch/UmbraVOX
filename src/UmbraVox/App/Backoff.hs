-- SPDX-License-Identifier: Apache-2.0
-- | The growing wait after wrong passphrases (D25-31): three misses are
-- free, then 1, 2, 4 and so on to 30 seconds.  Pure; the caller gives the
-- monotonic time in seconds.  Used by the start dialog and by Change
-- passphrase.
module UmbraVox.App.Backoff
    ( Misses(..)
    , noMisses
    , waitAfter
    , missed
    , remaining
    ) where

-- | The misses so far and the time before which no entry is taken.
data Misses = Misses !Int !Double
    deriving stock (Eq, Show)

noMisses :: Misses
noMisses = Misses 0 0

-- | The seconds to wait after the @n@th miss.
waitAfter :: Int -> Int
waitAfter n
    | n < 3 = 0
    | otherwise = min 30 (2 ^ min 5 (n - 3))

missed :: Double -> Misses -> Misses
missed now (Misses n _) = Misses (n + 1) (now + fromIntegral (waitAfter (n + 1)))

-- | Whole seconds still to wait (rounded up).
remaining :: Double -> Misses -> Int
remaining now (Misses _ until') = max 0 (ceiling (until' - now))
