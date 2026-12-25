-- SPDX-License-Identifier: Apache-2.0
-- | Dialogs that are their text and their actions ('Modal').  Keyboard and
-- mouse run the same list: Close first, then the dialog's actions, two
-- buttons to a row (they fit the dialog at 80 columns).  The keyboard
-- selects with Tab or the arrows and activates with Enter; nothing is
-- selected when a dialog opens and letters do nothing, so a key typed for
-- the message being written never acts.  Esc and [X] close.  The selected
-- button is marked with stars, visible without colour.
module UmbraVox.TUI.Modal
    ( modalLines
    , modalKey
    , modalClick
    ) where

import Data.IORef (modifyIORef', readIORef, writeIORef)
import Data.List (findIndex, isInfixOf)

import UmbraVox.TUI.Dialog (DialogView(..), overlay, overlayView, viewButtonAt)
import UmbraVox.TUI.Types

-- | The button labels, in the order the keyboard walks them.
modalLabels :: Modal -> [String]
modalLabels m = "Close" : map fst (mdActions m)

-- | The body and the button rows.
modalLines :: Modal -> [String]
modalLines m = mdBody m ++ [""] ++ rows (zipWith button [0 :: Int ..] (modalLabels m))
  where
    button i label
        | mdSelected m == Just i = "*[ " ++ label ++ " ]*"
        | otherwise = "[ " ++ label ++ " ]"
    rows (a : b : rest) = (a ++ "  " ++ b) : rows rest
    rows rest = rest

-- | Run button @i@: Close is the caller's, the others are the dialog's.
activate :: IO () -> Modal -> Int -> IO ()
activate close m i
    | i == 0 = close
    | otherwise = mapM_ snd (take 1 (drop (i - 1) (mdActions m)))

modalKey :: AppState -> IO () -> Modal -> InputEvent -> IO ()
modalKey st close m key = case key of
    KeyTab -> select 1
    KeyRight -> select 1
    KeyDown -> select 1
    KeyLeft -> select (-1)
    KeyUp -> select (-1)
    KeyEnter -> maybe (pure ()) (activate close m) (mdSelected m)
    KeyEscape -> close
    _ -> pure ()
  where
    n = length (modalLabels m)
    select d = do
        let chosen = maybe (if d > 0 then 0 else n - 1) (\i -> (i + d) `mod` n) (mdSelected m)
            next = m { mdSelected = Just chosen }
        writeIORef (asDialogMode st) (Just (DlgModal next))
        lay <- readIORef (asLayout st)
        let view = overlayView lay (overlay (mdTitle next) (modalLines next)) 0
            rows = map snd (dvRows view)
            (_, _, _, h) = dvBox view
            follow off i = max (i + 1 - (h - 2)) (min i off)
        mapM_ (modifyIORef' (asDialogScroll st) . flip follow) (findIndex ("*[ " `isInfixOf`) rows)

-- | A click: the button under it, if any.
modalClick :: AppState -> IO () -> Modal -> DialogView -> Int -> Int -> IO ()
modalClick _ close m view row col =
    case viewButtonAt view row col of
        -- Only the button rows act: body text may hold somebody else's words.
        Just (line, label)
            | fst (dvRows view !! line) > length (mdBody m)
            , Just i <- lookup label (zip (modalLabels m) [0 ..]) -> activate close m i
        _ -> pure ()
