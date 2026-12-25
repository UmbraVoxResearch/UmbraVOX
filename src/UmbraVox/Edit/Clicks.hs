-- SPDX-License-Identifier: Apache-2.0
-- | Single, double and triple clicks.
module UmbraVox.Edit.Clicks
    ( Click(..), nextClick
    ) where

import Data.Word (Word64)

data Click = Click
    { clRow :: Int, clCol :: Int
    , clAt :: Word64      -- ^ monotonic nanoseconds
    , clCount :: Int      -- ^ 1 to 3
    }

-- | A press at the same cell within half a second counts up.
nextClick :: Maybe Click -> Int -> Int -> Word64 -> Click
nextClick last' row col now = case last' of
    Just (Click r c t n) | r == row, c == col, now - t <= 500000000 -> Click row col now (n `mod` 3 + 1)
    _ -> Click row col now 1
