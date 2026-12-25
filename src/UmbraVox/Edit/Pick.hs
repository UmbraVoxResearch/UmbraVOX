-- SPDX-License-Identifier: Apache-2.0
-- | Selecting text that cannot be edited (messages, dialog text): a
-- position is a document (a message, a line) and a character in it, so
-- what is copied holds none of the screen's wrapping.
module UmbraVox.Edit.Pick
    ( Pos(..), align, spanIn, copyText, offsetAt
    ) where

import Data.Char (isSpace)
import Data.List (intercalate)

data Pos = Pos { poDoc :: Int, poOff :: Int }
    deriving stock (Eq, Ord, Show)

-- | For each shown row of one document, the document index of each of its
-- characters; 'Nothing' for indents and other added blanks.
align :: String -> [String] -> [[Maybe Int]]
align doc = go (zip [0 ..] doc)
  where
    go _ [] = []
    go left (row : rows) = let (here, left') = line left (dropWhile isSpace row)
                               pad = length row - length (dropWhile isSpace row)
                           in (replicate pad Nothing ++ here) : go left' rows
    line left [] = ([], left)
    line left (c : cs) =
        let skipped = dropWhile (\(_, d) -> d /= c && isSpace d) left
        in case skipped of
            (i, d) : more | d == c -> let (r, l) = line more cs in (Just i : r, l)
            _ -> let (r, l) = line left cs in (Nothing : r, l)

-- | The selected part of document @d@, of length @n@, for a selection from
-- one position to another (both characters included).
spanIn :: (Pos, Pos) -> Int -> Int -> Maybe (Int, Int)
spanIn (x, y) d n
    | d < poDoc lo || d > poDoc hi = Nothing
    | from < to = Just (from, to)
    | otherwise = Nothing
  where
    (lo, hi) = (min x y, max x y)
    from = if d == poDoc lo then poOff lo else 0
    to = min n (if d == poDoc hi then poOff hi + 1 else n)

-- | The selected text as written; later documents lose their indent.
copyText :: [String] -> (Pos, Pos) -> String
copyText docs sel = intercalate "\n"
    [ strip d (take (to - from) (drop from doc))
    | (d, doc) <- zip [0 ..] docs, Just (from, to) <- [spanIn sel d (length doc)] ]
  where strip d = if d == poDoc (uncurry min sel) then id else dropWhile isSpace

-- | The document index at column character @i@ of an aligned row: the
-- character there, else the nearest one before it, else after it.
offsetAt :: [Maybe Int] -> Int -> Maybe Int
offsetAt row i = case [ o | Just o <- reverse (take (i + 1) row) ] ++ [ o | Just o <- drop (i + 1) row ] of
    o : _ -> Just o
    [] -> Nothing
