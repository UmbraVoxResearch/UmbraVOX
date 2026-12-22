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

import Data.IORef (writeIORef)

import UmbraVox.TUI.Dialog (overlayButtonAtLine, overlayContentLine, wrapOverlayLines, wrapWidth)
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
    select d = writeIORef (asDialogMode st) . Just . DlgModal $ m
        { mdSelected = Just (maybe (if d > 0 then 0 else n - 1) (\i -> (i + d) `mod` n) (mdSelected m)) }

-- | A click: the button under it, if any.
modalClick :: AppState -> IO () -> Modal -> Layout -> [String] -> Int -> Int -> IO ()
modalClick _ close m lay rawLines row col = do
    let count = length (wrapOverlayLines (wrapWidth lay) rawLines)
        -- Only the button rows act: body text may hold somebody else's words.
        firstRow = length (wrapOverlayLines (wrapWidth lay) (mdBody m ++ [""]))
    case overlayContentLine lay count row col of
        Just line
            | line >= firstRow
            , Just label <- overlayButtonAtLine lay rawLines line row col
            , Just i <- lookup label (zip (modalLabels m) [0 ..]) -> activate close m i
        _ -> pure ()
