-- SPDX-License-Identifier: Apache-2.0
-- | One vertical scrollbar, for dialogs, the message pane, the contact list
-- and the message box: what is drawn is what the mouse hits.  Offsets count
-- lines from the top.
module UmbraVox.TUI.Scrollbar
    ( Bar(..)
    , barGlyph
    , onBar
    , press
    , dragTo
    ) where

data Bar = Bar
    { barCol    :: Int
    , barTop    :: Int  -- ^ first row of the track
    , barLen    :: Int  -- ^ rows of the track, which shows this many lines
    , barTotal  :: Int  -- ^ lines in all
    , barOffset :: Int  -- ^ lines above the first one shown
    }

maxOffset :: Bar -> Int
maxOffset b = max 0 (barTotal b - barLen b)

thumbSize :: Bar -> Int
thumbSize b = max 1 (min (barLen b) (barLen b * barLen b `div` max 1 (barTotal b)))

-- | The track row (from 0) where the thumb starts.
thumbStart :: Bar -> Int
thumbStart b
    | maxOffset b == 0 = 0
    | otherwise = barOffset b * (barLen b - thumbSize b) `div` maxOffset b

-- | Whether the thumb covers track row @i@ (from 0).
inThumb :: Bar -> Int -> Bool
inThumb b i = i >= thumbStart b && i < thumbStart b + thumbSize b

-- | The character of track row @i@.
barGlyph :: Bar -> Int -> Char
barGlyph b i = if inThumb b i then '\x2588' else '\x2502'

-- | Whether a screen position is on the track of a bar that can move.
onBar :: Bar -> Int -> Int -> Bool
onBar b row col = maxOffset b > 0 && col == barCol b && row >= barTop b && row < barTop b + barLen b

-- | A press on the track at @row@: on the thumb, where it was taken hold
-- of; elsewhere, the offset a page further that way.
press :: Bar -> Int -> Either Int Int
press b row
    | inThumb b i = Left (i - thumbStart b)
    | i < thumbStart b = Right (max 0 (barOffset b - barLen b))
    | otherwise = Right (min (maxOffset b) (barOffset b + barLen b))
  where
    i = row - barTop b

-- | The offset with the thumb held at @grab@ rows from its start and the
-- pointer on @row@.  The offset stays when the thumb has not moved.
dragTo :: Bar -> Int -> Int -> Int
dragTo b grab row
    | travel <= 0 || start == thumbStart b = barOffset b
    | otherwise = (start * maxOffset b + travel `div` 2) `div` travel
  where
    travel = barLen b - thumbSize b
    start = max 0 (min travel (row - barTop b - grab))
