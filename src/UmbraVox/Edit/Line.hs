-- SPDX-License-Identifier: Apache-2.0
-- | One text field: its text, cursor and selection.  Pure; the screens
-- draw it and pass keys.
module UmbraVox.Edit.Line
    ( Line(..), Refusal(..), lineSpan, moveTo, selectSpan, selectAll
    , replace, eraseBack, eraseForward, selectedText, cut
    ) where

import UmbraVox.Edit.Words (Span)

data Line = Line
    { lnText :: String
    , lnCursor :: Int
    , lnAnchor :: Maybe Int
    } deriving stock (Eq, Show)

data Refusal = NothingSelected | NoWord
    deriving stock (Eq, Show)

-- | The selection, when it is not empty.
lineSpan :: Line -> Maybe Span
lineSpan (Line t c a) = case a of
    Just x | clamp x /= clamp c -> Just (min (clamp x) (clamp c), max (clamp x) (clamp c))
    _ -> Nothing
  where clamp = max 0 . min (length t)

-- | Move the cursor; @True@ extends the selection.
moveTo :: Bool -> Int -> Line -> Line
moveTo extend i l = l
    { lnCursor = max 0 (min (length (lnText l)) i)
    , lnAnchor = if extend then Just (maybe (lnCursor l) id (lnAnchor l)) else Nothing }

selectSpan :: Int -> Int -> Line -> Line
selectSpan anchor cursor l = l { lnAnchor = Just anchor, lnCursor = cursor }

selectAll :: Line -> Line
selectAll l = selectSpan 0 (length (lnText l)) l

-- | Put @new@ at the cursor, instead of the selection when there is one.
replace :: String -> Line -> Line
replace new l = Line (before ++ new ++ drop hi (lnText l)) (lo + length new) Nothing
  where
    (lo, hi) = maybe (at, at) id (lineSpan l)
    at = max 0 (min (length (lnText l)) (lnCursor l))
    before = take lo (lnText l)

eraseBack, eraseForward :: Line -> Line
eraseBack l
    | Just _ <- lineSpan l = replace "" l
    | lnCursor l <= 0 = l { lnAnchor = Nothing }
    | otherwise = replace "" (selectSpan (lnCursor l - 1) (lnCursor l) l)
eraseForward l
    | Just _ <- lineSpan l = replace "" l
    | lnCursor l >= length (lnText l) = l { lnAnchor = Nothing }
    | otherwise = replace "" (selectSpan (lnCursor l + 1) (lnCursor l) l)

selectedText :: Line -> Either Refusal String
selectedText l = case lineSpan l of
    Just (a, b) -> Right (take (b - a) (drop a (lnText l)))
    Nothing -> Left NothingSelected

cut :: Line -> Either Refusal (String, Line)
cut l = (\s -> (s, replace "" l)) <$> selectedText l
