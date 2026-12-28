-- SPDX-License-Identifier: Apache-2.0
-- | What keys and clicks do on the empty main screen.
module UmbraVox.TUI.Home
    ( homeKey
    , homeClick
    ) where

import Data.IORef (modifyIORef', readIORef, writeIORef)

import UmbraVox.TUI.HomeView
import UmbraVox.TUI.Invite (openInvite)
import qualified UmbraVox.TUI.Layout as Layout
import UmbraVox.TUI.PasteInvite (openPaste)
import UmbraVox.TUI.Types

chosenNow :: AppState -> IO Int
chosenNow st = euHome <$> readIORef (asEdit st)

activate :: AppState -> Int -> IO ()
activate st i = do
    modifyIORef' (asEdit st) (\u -> u { euHome = i })
    if i == 0 then openInvite st (openPaste st) else openPaste st

choose :: AppState -> Int -> IO ()
choose st d = modifyIORef' (asEdit st) (\u -> u { euHome = (euHome u + d) `mod` homeActions })

-- | Whether the key was the home screen's.
homeKey :: AppState -> InputEvent -> IO Bool
homeKey st key = (&&) <$> ((/= IdentityPane) <$> readIORef (asFocus st)) <*> homeActive st >>= \case
    False -> pure False
    True -> case key of
        KeyUp -> used (choose st (-1))
        KeyDown -> used (choose st 1)
        KeyEnter -> used (chosenNow st >>= activate st)
        _ -> pure False
  where
    used act = True <$ act

homeClick :: AppState -> Layout -> Int -> Int -> IO Bool
homeClick st lay row col = homeActive st >>= \case
    False -> pure False
    True -> do
        let (top, left, _, _) = Layout.chatPaneBounds lay
            hit = [ i | (r, (_, Just i)) <- zip [top ..] (homeLines 0), r == row, col >= left ]
        writeIORef (asFocus st) ContactPane
        mapM_ (activate st) hit
        pure (not (null hit))
