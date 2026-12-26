-- SPDX-License-Identifier: Apache-2.0
-- | Find contacts by their fingerprint, or a part of it, as a person types
-- or pastes it.
module UmbraVox.App.ContactMatch
    ( MatchRefusal(..), matchFingerprint, matchRefusalText
    ) where

import Data.Char (isHexDigit, toLower)
import Data.List (isInfixOf)

import UmbraVox.Identity.Pin (Fingerprint, formatFingerprint)

data MatchRefusal = TooShort | NotAFingerprint | NoMatch
    deriving stock (Eq, Show)

-- | Spaces, colons and case do not count.  All contacts that hold the part.
matchFingerprint :: String -> [Fingerprint] -> Either MatchRefusal [Fingerprint]
matchFingerprint typed known
    | not (all isHexDigit part) = Left NotAFingerprint
    | length part < 8 = Left TooShort
    | null found = Left NoMatch
    | otherwise = Right found
  where
    part = map toLower (filter (`notElem` (": \t\r\n" :: String)) typed)
    found = [ fp | fp <- known, part `isInfixOf` hex fp ]
    hex = map toLower . filter isHexDigit . formatFingerprint

matchRefusalText :: MatchRefusal -> [String]
matchRefusalText TooShort = ["Too short: type at least 8 characters", "of the fingerprint."]
matchRefusalText NotAFingerprint = ["Not a fingerprint: it has only the", "digits 0-9 and the letters a-f."]
matchRefusalText NoMatch = ["No contact has that fingerprint."]
