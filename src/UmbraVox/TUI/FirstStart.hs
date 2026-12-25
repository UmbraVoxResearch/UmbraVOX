-- SPDX-License-Identifier: Apache-2.0
-- | The one question of a new store (L22-18).  Only "y" or "yes" is yes;
-- anything else, and no answer, is no.  It is kept like the F5 setting.
module UmbraVox.TUI.FirstStart
    ( firstStartQuestion
    , isYes
    ) where

import Control.Monad (when)
import Data.Char (isSpace, toLower)
import Data.IORef (readIORef)

import UmbraVox.TUI.RuntimeReach (toggleRequestPolicy)
import UmbraVox.TUI.Types

questionLines :: [String]
questionLines =
    [ "  Your contact card is what you give to people so that they can reach you."
    , "  May people who have your contact card ask to be your contact? Anyone who"
    , "  gets a copy of the card can ask; nobody is added until you accept. You can"
    , "  change this later (F5). [y/N]" ]

isYes :: String -> Bool
isYes answer = map toLower (trim answer) `elem` ["y", "yes"]
  where
    trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

-- | Ask with @ask@ ('Nothing': end of input), say with @say@.
firstStartQuestion :: IO (Maybe String) -> (String -> IO ()) -> AppState -> IO ()
firstStartQuestion ask say st = do
    mapM_ say questionLines
    answer <- ask
    let policy = readIORef (cfgRequestPolicy (asConfig st))
    before <- policy
    when (maybe False isYes answer && before == RequestsNone) (toggleRequestPolicy st)
    now <- policy
    say (if now == RequestsCard then "  Contact requests: on, card holders only." else "  Contact requests: off.")
    say "  Find Nearby and Internet discovery are off. You can turn on either one in"
    say "  Privacy and Connectivity (F5)."
