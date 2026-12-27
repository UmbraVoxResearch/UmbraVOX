-- SPDX-License-Identifier: Apache-2.0
-- | The moving screensaver of the covered screen (D25-10).  Pure: where the
-- word stands depends only on the time since covering, the screen's size and
-- the cover's own random seed, never on arrivals or keys.
module UmbraVox.App.Screensaver
    ( saverWord
    , saverSign
    , saverStep
    , saverAt
    ) where

import Data.Bits (shiftR, xor)
import Data.Word (Word64)

saverWord :: String
saverWord = "UmbraVOX"

-- | What moves instead where the screen must not name the program.
saverSign :: String
saverSign = "* * *"

-- | How long the word stays in one place.
stepSeconds :: Double
stepSeconds = 3

-- | The number of the step, @elapsed@ seconds after covering.
saverStep :: Double -> Int
saverStep elapsed = floor (max 0 elapsed / stepSeconds)

-- | Row and column of a text @width@ columns wide at step @n@ on a screen of
-- @(rows, cols)@: above the last row (the hint's), and one column short of the right edge.
saverAt :: Word64 -> Int -> Int -> (Int, Int) -> (Int, Int)
saverAt seed n width (rows, cols) = (1 + pick (mix 1) (rows - 1), 1 + pick (mix 2) (cols - width))
  where
    pick h room = fromIntegral (h `mod` fromIntegral (max 1 room))
    mix k = splitmix (seed + 0x9e3779b97f4a7c15 * (2 * fromIntegral n + k))

splitmix :: Word64 -> Word64
splitmix a = c `xor` (c `shiftR` 31)
  where
    b = (a `xor` (a `shiftR` 30)) * 0xbf58476d1ce4e5b9
    c = (b `xor` (b `shiftR` 27)) * 0x94d049bb133111eb
