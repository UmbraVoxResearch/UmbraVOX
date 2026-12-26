-- SPDX-License-Identifier: Apache-2.0
-- | How what is chosen now is shown: inverse, or in colour where the
-- terminal said it has colour.
module UmbraVox.Edit.Highlight
    ( Choice(..), Style(..), Look(..), plainLook, styleOf, nextChoice, choiceName
    , parseChoice, chosen, chosenOn, markChosen, probeQuery, probeAnswer
    ) where

import Data.List (isInfixOf, isPrefixOf, stripPrefix)

data Choice = Automatic | AlwaysInverse | AlwaysColour
    deriving stock (Eq, Show, Enum, Bounded)

data Style = Inverse | Colour
    deriving stock (Eq, Show)

data Look = Look
    { lkChoice :: Choice
    , lkColourAnswered :: Bool  -- ^ the terminal answered a colour query
    , lkAscii :: Bool           -- ^ colours are not written at all
    } deriving stock (Eq, Show)

plainLook :: Look
plainLook = Look Automatic False False

styleOf :: Look -> Style
styleOf (Look choice answered ascii)
    | ascii = Inverse
    | choice == AlwaysColour || (choice == Automatic && answered) = Colour
    | otherwise = Inverse

nextChoice :: Choice -> Choice
nextChoice c = if c == maxBound then minBound else succ c

choiceName :: Choice -> String
choiceName Automatic = "Automatic"
choiceName AlwaysInverse = "Inverse"
choiceName AlwaysColour = "Colour"

parseChoice :: String -> Choice
parseChoice s = case [ c | c <- [minBound .. maxBound], choiceName c == s ] of
    c : _ -> c
    [] -> Automatic

-- | The one look of a chosen menu entry, row, tab, button, field or cell.
chosen :: Style -> String -> String
chosen style s = chosenOn style ++ s ++ off
  where off = if style == Inverse then "\ESC[27m" else "\ESC[49;39m"

chosenOn :: Style -> String
chosenOn Inverse = "\ESC[7m"
chosenOn Colour = "\ESC[44;97m"

-- | 'chosen' for what a dialog's row marks: @*[ ... ]*@ and the field's
-- arrow.
markChosen :: Style -> String -> String
markChosen style = go
  where
    go [] = []
    go s@(c : cs)
        | "*[" `isPrefixOf` s, Just (label, rest) <- closing (drop 2 s) =
            chosen style ("*[" ++ label ++ "]*") ++ go rest
        | c == '\x25B8' = chosen style [c] ++ go cs
        | otherwise = c : go cs
    closing = close ""
    close _ [] = Nothing
    close seen s@(c : cs)
        | Just rest <- stripPrefix "]*" s = Just (reverse seen, rest)
        | otherwise = close (c : seen) cs

-- | Ask for colour 1, then for the device attributes, which every terminal
-- answers: that answer ends the wait.
probeQuery :: String
probeQuery = "\ESC]4;1;?\a\ESC[c"

-- | 'Nothing' while the answer is not complete; else whether colour 1 was
-- told.
probeAnswer :: String -> Maybe Bool
probeAnswer s
    | attributes s = Just ("\ESC]4;1;" `isInfixOf` s)
    | otherwise = Nothing
  where
    attributes [] = False
    attributes t@(_ : rest) = case stripPrefix "\ESC[?" t of
        Just more | (_, 'c' : _) <- span (`elem` ("0123456789;" :: String)) more -> True
        _ -> attributes rest
