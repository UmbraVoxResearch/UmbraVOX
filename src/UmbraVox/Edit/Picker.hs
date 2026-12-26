-- SPDX-License-Identifier: Apache-2.0
-- | The highlight and the search of a paged grid of choices.
module UmbraVox.Edit.Picker
    ( Picker(..), newPicker, gridColumns, pageCells, stepCell
    ) where

data Picker = Picker
    { pkSearching :: Bool  -- ^ letters type into the search
    , pkCell :: Int        -- ^ the highlighted cell of the page
    } deriving stock (Eq, Show)

newPicker :: Picker
newPicker = Picker False 0

gridColumns, pageCells :: Int
gridColumns = 6
pageCells = 36

-- | The page and cell @delta@ cells on, held inside @total@ choices.
stepCell :: Int -> Int -> Int -> Int -> (Int, Int)
stepCell total page cell delta =
    max 0 (min (total - 1) (page * pageCells + cell + delta)) `divMod` pageCells
