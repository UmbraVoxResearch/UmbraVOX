-- SPDX-License-Identifier: Apache-2.0
-- | Links in a message, and how an address is shown before it is opened.
-- The text comes from a peer: what is shown can hide nothing.
module UmbraVox.Edit.Links
    ( Hyperlink(..), linksIn, openable, shownAddress, siteOf
    ) where

import Data.Char (isAscii, isControl, isPrint, isSpace, ord, toLower)
import Data.List (isPrefixOf)
import Numeric (showHex)

-- | The characters @lkFrom@ to before @lkTo@ of a text lead to @lkUrl@.
data Hyperlink = Hyperlink { lkFrom :: Int, lkTo :: Int, lkUrl :: String }
    deriving stock (Eq, Show)

web :: String -> Bool
web s = any (`isPrefixOf` map toLower (take 8 s)) ["http://", "https://"]

-- | @[label](address)@ and bare web addresses, in order.
linksIn :: String -> [Hyperlink]
linksIn = go 0
  where
    go _ [] = []
    go i s@(c : rest)
        | c == '[', Just (label, url, n) <- labelled rest =
            Hyperlink (i + 1) (i + 1 + label) url : go (i + n + 1) (drop n rest)
        | web s = let url = trimEnd (takeWhile inAddress s)
                      n = length url
                  in Hyperlink i (i + n) url : go (i + n) (drop n s)
        | otherwise = go (i + 1) rest
    -- After '[': the label's length, the address, and the characters used.
    labelled s = case break (`elem` ("[]" :: String)) s of
        (label, ']' : '(' : more) -> case break (== ')') more of
            (url, ')' : _) | web url -> Just (length label, url, length label + length url + 3)
            _ -> Nothing
        _ -> Nothing
    inAddress x = not (isSpace x || isControl x || x `elem` ("<>\"" :: String))
    -- Punctuation after an address is the sentence's; a ')' stays when the
    -- address opened it.
    trimEnd u = case reverse u of
        x : before
            | x `elem` (".,;:!?]'*" :: String) -> trimEnd (reverse before)
            | x == ')', count ')' u > count '(' u -> trimEnd (reverse before)
        _ -> u
    count x = length . filter (== x)

-- | Only web addresses without blanks or control characters are opened.
openable :: String -> Bool
openable u = web u && not (any (\c -> isSpace c || isControl c) u)

-- | Every character that is not printable ASCII is written as its code.
shownAddress :: String -> String
shownAddress = concatMap one
  where
    one c
        | isAscii c, isPrint c = [c]
        | otherwise = "\\u{" ++ showHex (ord c) "}"

-- | The host the address really goes to: what follows any user name.
siteOf :: String -> String
siteOf u = reverse (takeWhile (/= '@') (reverse authority))
  where
    authority = takeWhile (`notElem` ("/?#\\" :: String)) (drop 3 (dropWhile (/= ':') u))
