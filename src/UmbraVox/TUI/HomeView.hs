-- SPDX-License-Identifier: Apache-2.0
-- | The empty main screen's rows.  No actions here, so that the renderer can
-- use it; they are in "UmbraVox.TUI.Home".
module UmbraVox.TUI.HomeView
    ( homeLines
    , homeActions
    , homeActive
    , homeView
    ) where

import Data.IORef (readIORef)
import qualified Data.Map.Strict as Map

import UmbraVox.Chat.Contacts (contactListToList)
import UmbraVox.TUI.ChatWrap (PaneView(..))
import UmbraVox.TUI.RichText (plainChars)
import UmbraVox.TUI.Types

-- | How many actions there are.
homeActions :: Int
homeActions = length actionLabels

actionLabels :: [String]
actionLabels = ["Invite someone", "I have an invitation or entry code"]

-- | Each row and the action on it.
homeLines :: Int -> [(String, Maybe Int)]
homeLines chosen =
    [ ("", Nothing), ("  Nobody here yet.", Nothing), ("", Nothing) ]
    ++ [ (mark i ++ "[ " ++ l ++ " ]", Just i) | (i, l) <- zip [0 ..] actionLabels ]
    ++ [ ("", Nothing), ("  Up or Down, then Enter; or click.", Nothing) ]
  where
    mark i = if i == chosen then "  > " else "    "

homeActive :: AppState -> IO Bool
homeActive st = do
    sessions <- readIORef (cfgSessions (asConfig st))
    contacts <- readIORef (cfgContacts (asConfig st))
    pure (Map.null sessions && null (contactListToList contacts))

chosenNow :: AppState -> IO Int
chosenNow st = euHome <$> readIORef (asEdit st)

homeView :: AppState -> Layout -> IO (Maybe PaneView)
homeView st lay = homeActive st >>= \case
    False -> pure Nothing
    True -> do
        chosen <- chosenNow st
        let rows = [ plainChars text | (text, _) <- homeLines chosen ]
        pure (Just (PaneView (length rows) 0 (negate (chosen + 1)) (lRightW lay - 1) False rows))
