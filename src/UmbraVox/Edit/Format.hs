-- SPDX-License-Identifier: Apache-2.0
-- | Put a format around the selection or the word at the cursor, or take
-- it off when it is there already.  The result keeps the text selected.
module UmbraVox.Edit.Format
    ( Format(..), formatTarget, applyFormat
    ) where

import Data.List (isPrefixOf, isSuffixOf, stripPrefix)

import UmbraVox.Edit.Line
import UmbraVox.Edit.Words (Span, trimSpan, wordAt)

data Format = Bold | Italic | Underline | Color String | Link String
    deriving stock (Eq, Show)

markers :: Format -> (String, String)
markers f = case f of
    Bold -> ("**", "**")
    Italic -> ("*", "*")
    Underline -> ("<u>", "</u>")
    Color name -> ("<font color=\"" ++ name ++ "\">", "</font>")
    Link url -> ("[", "](" ++ url ++ ")")

-- | What a format acts on: the selection without blanks at its ends, else
-- the word at the cursor.  @mask@ is the text with hidden characters as NUL.
formatTarget :: String -> Line -> Maybe Span
formatTarget mask l = case lineSpan l of
    Just sel -> let (a, b) = trimSpan (lnText l) sel in if a < b then Just (a, b) else Nothing
    Nothing -> wordAt mask (lnCursor l)

applyFormat :: Format -> String -> Line -> Either Refusal Line
applyFormat f mask l = case formatTarget mask l of
    Nothing -> Left NoWord
    Just (a, b) ->
        let (pre, rest) = splitAt a (lnText l)
            (mid, post) = splitAt (b - a) rest
            (pre', mid', post') = toggle f pre mid post
            from = length pre'
        in Right (Line (pre' ++ mid' ++ post') (from + length mid') (Just from))

toggle :: Format -> String -> String -> String -> (String, String, String)
toggle f pre mid post
    | Just (p, q) <- outside f pre post = (p, mid, q)
    | Just m <- inside f mid = (pre, m, post)
    | otherwise = (pre ++ open, mid, close ++ post)
  where (open, close) = markers f

stars :: String -> Int
stars = length . takeWhile (== '*')

-- | A run of stars holds italic when odd, bold when two or more.
holds :: Format -> Int -> Bool
holds Bold n = n >= 2
holds _ n = odd n

-- | The text around with this format's markers removed, when they are there.
outside :: Format -> String -> String -> Maybe (String, String)
outside f pre post = case f of
    Bold -> starred 2
    Italic -> starred 1
    Underline -> (,) <$> before "<u>" <*> stripPrefix "</u>" post
    Color name -> do
        q <- stripPrefix "</font>" post
        case before (fst (markers f)) of
            Just p -> Just (p, q)
            -- Another colour: its tag goes and ours is put on.
            Nothing -> do
                p <- fontBefore pre
                Just (p ++ fst (markers (Color name)), post)
    Link _ -> do
        p <- before "["
        rest <- stripPrefix "](" post
        case break (== ')') rest of
            (_, ')' : q) -> Just (p, q)
            _ -> Nothing
  where
    before m
        | m `isSuffixOf` pre = Just (take (length pre - length m) pre)
        | otherwise = Nothing
    starred n
        | holds f (min (stars (reverse pre)) (stars post)) =
            Just (take (length pre - n) pre, drop n post)
        | otherwise = Nothing

-- | The text before a colour tag that ends @pre@.
fontBefore :: String -> Maybe String
fontBefore pre = case reverse pre of
    '>' : '"' : r -> case break (== '"') r of
        (_, '"' : more) -> reverse <$> stripPrefix (reverse "<font color=") more
        _ -> Nothing
    _ -> Nothing

-- | The selection without its own markers, when the user selected them too.
inside :: Format -> String -> Maybe String
inside f mid
    | length mid >= length open + length close, matches = Just inner
    | otherwise = Nothing
  where
    (open, close) = markers f
    inner = take (length mid - length open - length close) (drop (length open) mid)
    matches = case f of
        Bold -> starred
        Italic -> starred
        Link _ -> False
        _ -> open `isPrefixOf` mid && close `isSuffixOf` mid
    starred = holds f (min (stars mid) (stars (reverse mid)))
