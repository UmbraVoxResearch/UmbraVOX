-- SPDX-License-Identifier: Apache-2.0
-- | What a word is, for the mouse, Ctrl+Left/Right and formatting alike:
-- letters, digits and combining marks, with ' - _ between them.  Positions
-- are character indices; a span is half open.
module UmbraVox.Edit.Words
    ( Span, wordAt, runAt, lineAt, wordLeft, wordRight, growBy, trimSpan
    ) where

import Data.Char (isAlphaNum, isMark, isSpace)
import Data.List (find)
import Data.Maybe (listToMaybe)

type Span = (Int, Int)

data Kind = Word | Signs | Blank | Break deriving stock (Eq)

isWordChar :: Char -> Bool
isWordChar c = isAlphaNum c || isMark c

joiner :: Char -> Bool
joiner c = c `elem` ("'-_\x2019" :: String)

-- | The runs of the text in order.  NUL stands for a hidden character.
runs :: String -> [(Span, Kind)]
runs = go 0
  where
    go _ [] = []
    go i s@(c : _)
        | c == '\n' = ((i, i + 1), Break) : go (i + 1) (drop 1 s)
        | isWordChar c = let n = wordLength s in ((i, i + n), Word) : go (i + n) (drop n s)
        | blank c = run Blank blank
        | otherwise = run Signs (\x -> not (blank x || x == '\n' || isWordChar x))
      where
        run k p = let n = length (takeWhile p s) in ((i, i + n), k) : go (i + n) (drop n s)
    blank c = c /= '\n' && (isSpace c || c == '\0')
    wordLength s = case span isWordChar s of
        (a, j : rest@(b : _)) | joiner j, isWordChar b -> length a + 1 + wordLength rest
        (a, _) -> length a

-- | The word the cursor at @i@ is in or touches.
wordAt :: String -> Int -> Maybe Span
wordAt s i = fst <$> (find (inside . fst) found `orElse` find ((== i) . snd . fst) found)
  where
    found = filter ((== Word) . snd) (runs s)
    inside (a, b) = a <= i && i < b
    orElse a b = maybe b Just a

-- | What a double click on the character at @i@ takes.
runAt :: String -> Int -> Span
runAt s i = maybe (i, i) fst (find (\((a, b), _) -> a <= i && i < b) (runs s))

-- | The line around @i@, up to the user's own line breaks.
lineAt :: String -> Int -> Span
lineAt s i = (start, end)
  where
    (before, after) = splitAt i s
    start = length before - length (takeWhile (/= '\n') (reverse before))
    end = i + length (takeWhile (/= '\n') after)

solid :: String -> [Span]
solid s = [ sp | (sp, k) <- runs s, k == Word || k == Signs, any (/= '\0') (cut sp) ]
  where cut (a, b) = take (b - a) (drop a s)

wordLeft, wordRight :: String -> Int -> Int
wordLeft s i = maybe 0 fst (listToMaybe (reverse (filter ((< i) . fst) (solid s))))
wordRight s i = maybe (length s) snd (find ((> i) . snd) (solid s))

-- | A drag that began on @first@ and is now at @at@, growing by @unit@:
-- the anchor and the cursor.  The first unit stays selected.
growBy :: (Int -> Span) -> Span -> Int -> (Int, Int)
growBy unit (a, b) at
    | at < a = (b, fst (unit at))
    | otherwise = (a, max b (if at >= b then snd (unit at) else b))

-- | The span without the blanks at its ends.
trimSpan :: String -> Span -> Span
trimSpan s (a, b) = (a', max a' (b - length (takeWhile isSpace (reverse part))))
  where
    part = take (b - a) (drop a s)
    a' = a + length (takeWhile isSpace part)
