-- SPDX-License-Identifier: Apache-2.0
-- | What of a text may reach the clipboard (D25-60): nothing that the screen
-- does not show.  Line breaks and tabs become spaces; control characters,
-- direction overrides and other invisible format characters are removed.
-- The joiner inside an emoji (U+200D) stays, and so do the tag characters of
-- a flag.
module UmbraVox.Edit.Copied (copied) where

import Data.Char (GeneralCategory(..), generalCategory, ord)

copied :: String -> String
copied ('\r' : '\n' : rest) = ' ' : copied rest
copied ('\x1F3F4' : rest) =
    let (tags, more) = span tag rest
    in '\x1F3F4' : tags ++ copied more
  where tag c = ord c >= 0xE0020 && ord c <= 0xE007F
copied (c : rest)
    | c `elem` ("\n\r\t\v\f\x85\x2028\x2029" :: String) = ' ' : copied rest
    | hidden c = copied rest
    | otherwise = c : copied rest
copied [] = []

hidden :: Char -> Bool
hidden c = case generalCategory c of
    Control -> True
    -- The signs before Arabic numbers and the like are drawn.
    Format -> c /= '\x200D' && not (drawn (ord c))
    _ -> False
  where
    drawn n = n >= 0x600 && n <= 0x605 || n `elem` [0x6DD, 0x70F, 0x8E2, 0x110BD, 0x110CD]
