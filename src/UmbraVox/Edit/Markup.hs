-- SPDX-License-Identifier: Apache-2.0
-- | The markup of a line, once: drawing and editing read the same parts.
-- Positions are character indices into the text with its marks.
module UmbraVox.Edit.Markup
    ( Mark(..), Node(..), parse, eraseSpan, copySpan, links, selectedLink
    ) where

import Data.Char (toLower)
import Data.List (isPrefixOf, stripPrefix, tails)
import Data.Maybe (listToMaybe)

data Mark = Bold | Italic | BoldItalic | Underline | Colour String | Link
    deriving stock (Eq, Show)

-- | A shown character, or a marked part with its opening and closing marks.
data Node = Glyph Int Char | Span Mark String [Node] String
    deriving stock (Eq, Show)

-- | The parts of @txt@, whose first character is at @start@.
parse :: Int -> String -> [Node]
parse start txt = go start txt
  where
    -- Where the last "](" with a ")" after it begins.  A '[' at or after it
    -- cannot open a link, so it is not searched: else every unmatched '['
    -- reads the rest of the line.
    lastLink = maximum (start - 1 :
        [ i | (i, s) <- zip [start ..] (tails (take linkable txt)), "](" `isPrefixOf` s ])
    linkable = length (dropWhile (/= ')') (reverse txt)) - 1
    go _ [] = []
    go pos s@(c : cs)
        | Just (name, afterOpen) <- parseFontOpen s
        , Just (inner, rest) <- breakOn "</font>" afterOpen =
            marked (Colour name) (take (length s - length afterOpen) s) inner "</font>" rest
        | Just r <- stripPrefix "<u>" s, Just (inner, rest) <- breakOn "</u>" r =
            marked Underline "<u>" inner "</u>" rest
        | Just r <- stripPrefix "***" s, Just (inner, rest) <- breakOn "***" r =
            marked BoldItalic "***" inner "***" rest
        | Just r <- stripPrefix "**" s, Just (inner, rest) <- breakOn "**" r =
            marked Bold "**" inner "**" rest
        | Just r <- stripPrefix "*" s, Just (inner, rest) <- breakOn "*" r =
            marked Italic "*" inner "*" rest
        | pos < lastLink
        , Just r <- stripPrefix "[" s
        , Just (label, afterLabel) <- breakOn "](" r
        , Just (url, rest) <- breakOn ")" afterLabel =
            marked Link "[" label ("](" ++ url ++ ")") rest
        | otherwise = Glyph pos c : go (pos + 1) cs
      where
        marked m open inner close rest =
            let innerStart = pos + length open
            in Span m open (parse innerStart inner) close
               : go (innerStart + length inner + length close) rest

breakOn :: String -> String -> Maybe (String, String)
breakOn needle = go []
  where
    go _ [] = Nothing
    go acc s@(c : cs)
        | Just rest <- stripPrefix needle s = Just (reverse acc, rest)
        | otherwise = go (c : acc) cs

parseFontOpen :: String -> Maybe (String, String)
parseFontOpen s = do
    rest <- blanks <$> stripPrefix "<font" s >>= stripPrefix "color"
    value <- stripPrefix "=" (blanks rest) >>= stripPrefix "\"" . blanks
    let (name, suffix) = break (== '"') value
    after <- stripPrefix "\"" suffix >>= stripPrefix ">" . blanks
    Just (map toLower name, after)
  where blanks = dropWhile (== ' ')

-- | Every link of @txt@: where it starts and ends, its text and address.
links :: String -> [(Int, Int, String, String)]
links txt = go 0 (parse 0 txt)
  where
    go _ [] = []
    go at (n : ns) = here at n ++ go (at + len n) ns
    here _ (Glyph _ _) = []
    here at (Span m open kids close) =
        [ (at, at + len (Span m open kids close), part (at + length open) (sum (map len kids)), url)
        | m == Link, Just url <- [ stripPrefix "](" close >>= stripSuffix ")" ] ]
        ++ go (at + length open) kids
    len (Glyph _ _) = 1
    len (Span _ open kids close) = length open + sum (map len kids) + length close
    part from n = take n (drop from txt)
    stripSuffix s = fmap reverse . stripPrefix (reverse s) . reverse

-- | The link a selection covers exactly, if it does.
selectedLink :: String -> Maybe Int -> Int -> Maybe (Int, Int, String, String)
selectedLink txt anchor cursor = do
    other <- anchor
    listToMaybe [ l | l@(a, b, _, _) <- links txt, a == min other cursor, b == max other cursor ]

-- | The shown characters from @a@ to @b@ with their marks, each closed
-- again, so that a paste keeps the format; 'Nothing' when there are none.
copySpan :: Int -> Int -> String -> Maybe String
copySpan a b text = case concatMap keep (shownNodes text) of
    "" -> Nothing
    kept -> Just kept
  where
    keep (Glyph i c) = [ c | i >= a && i < b ]
    keep (Span _ open kids close) = case concatMap keep kids of
        "" -> ""
        inner -> open ++ inner ++ close

-- | The parts of a text of several lines, the line breaks among them.
shownNodes :: String -> [Node]
shownNodes text = concat (zipWith (++) (zipWith parse starts pieces)
    ([ [Glyph (n - 1) '\n'] | n <- take (length pieces - 1) (drop 1 starts) ] ++ [[]]))
  where
    pieces = splitLines text
    starts = scanl (\n l -> n + length l + 1) 0 pieces
    splitLines s = case break (== '\n') s of
        (l, []) -> [l]
        (l, _ : rest) -> l : splitLines rest

-- | Put @new@ in place of the shown characters from @a@ to @b@, keeping the
-- marks: a part cut in half stays closed around what is left, and one with
-- no text left goes with its marks.  The new text and the cursor after what
-- was put in; 'Nothing' when the range holds no shown character.
eraseSpan :: Int -> Int -> String -> String -> Maybe (String, Int)
eraseSpan a b new text
    | not (any hit flat) = Nothing
    | otherwise = Just (before ++ new ++ concatMap (maybe "" id) after, length before + length new)
  where
    flat = shownNodes text
    -- What is left, with 'Nothing' once where the new text goes.
    (front, after) = break (== Nothing) (fst (cutNodes False flat))
    before = concatMap (maybe "" id) front
    hit (Glyph i _) = i >= a && i < b
    hit (Span _ _ kids _) = any hit kids
    cutNodes done [] = ([], done)
    cutNodes done (n : ns) =
        let (here, done') = cutNode done n
            (rest, done'') = cutNodes done' ns
        in (here ++ rest, done'')
    cutNode done (Glyph i c)
        | i >= a && i < b = ([ Nothing | not done ], True)
        | otherwise = ([Just [c]], done)
    cutNode done (Span _ open kids close) =
        let (inner, done') = cutNodes done kids
            filled = any (/= Nothing) inner || (not (null new) && not (null inner))
        in (if filled then [Just open] ++ inner ++ [Just close] else inner, done')
