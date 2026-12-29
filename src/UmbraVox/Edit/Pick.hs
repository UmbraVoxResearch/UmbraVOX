-- SPDX-License-Identifier: Apache-2.0
-- | Selecting text that cannot be edited (messages, dialog text): a
-- position is a document (a message, a line) and a character in it, so
-- what is copied holds none of the screen's wrapping.
module UmbraVox.Edit.Pick
    ( Pos(..), align, spanIn, copyText, copyMessages, messageSpan, offsetAt, rowText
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
-- @joined@ names the documents that go on with the value of the one before,
-- and what stands between the two.
copyText :: [(Int, String)] -> [String] -> (Pos, Pos) -> String
copyText joined docs sel = concat
    [ sep n d ++ strip d (take (to - from) (drop from doc))
    | (n, (d, doc, from, to)) <- zip [0 :: Int ..] picked ]
  where
    picked = [ (d, doc, from, to)
             | (d, doc) <- zip [0 ..] docs, Just (from, to) <- [spanIn sel d (length doc)] ]
    sep n d = if n == 0 then "" else maybe "\n" id (lookup d joined)
    strip d = if d == poDoc (uncurry min sel) then id else dropWhile isSpace

-- | What is marked of the message @d@, whose time and name take the first
-- @p@ of its @n@ characters: in a selection inside one message they are
-- never part of it.
messageSpan :: (Pos, Pos) -> Int -> Int -> Int -> Maybe (Int, Int)
messageSpan sel@(x, y) d p n = case spanIn sel d n of
    Just (from, to)
        | poDoc x /= poDoc y -> Just (from, to)
        | max p from < to -> Just (max p from, to)
    _ -> Nothing

-- | Copy from messages, each given with the length of its time and name:
-- inside one message the marked text only, across several each with its
-- time and name.
copyMessages :: [(Int, String)] -> (Pos, Pos) -> String
copyMessages messages sel@(x, y) = intercalate "\n"
    [ (if poDoc x /= poDoc y then take p doc else "") ++ take (to - max p from) (drop (max p from) doc)
    | (d, (p, doc)) <- zip [0 ..] messages
    , Just (from, to) <- [messageSpan sel d p (length doc)] ]

-- | The document index at column character @i@ of an aligned row: the
-- character there, else the nearest one before it, else after it.
offsetAt :: [Maybe Int] -> Int -> Maybe Int
offsetAt row i = case [ o | Just o <- reverse (take (i + 1) row) ] ++ [ o | Just o <- drop (i + 1) row ] of
    o : _ -> Just o
    [] -> Nothing

-- | The characters of an aligned row of @doc@, a blank where there is none.
-- The indices grow along a row, so @doc@ is gone over once.
rowText :: String -> [Maybe Int] -> String
rowText = go 0
  where
    go _ _ [] = []
    go at doc (Nothing : more) = ' ' : go at doc more
    go at doc (Just i : more) = case drop (i - at) doc of
        here@(c : _) -> c : go i here more
        [] -> ' ' : go at doc more
