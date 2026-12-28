-- SPDX-License-Identifier: Apache-2.0
-- | A passphrase flow ('UmbraVox.App.StartFlow') as a dialog: what is drawn
-- and what a key or click means on it.  Used by the start dialogs and by
-- Change passphrase inside the app.
module UmbraVox.TUI.FlowView
    ( startOverlay
    , startEvent
    ) where

import UmbraVox.App.StartFlow
import UmbraVox.TUI.Dialog
import UmbraVox.TUI.Types

-- | The step as a dialog: its text and one row of buttons.
startOverlay :: Double -> Flow -> IO Overlay
startOverlay now flow = do
    View title body <- view now flow
    let button i b = let label = "[ " ++ buttonLabel flow b ++ " ]"
                     in if i == flFocus flow then "*" ++ label ++ "*" else label
        row = unwords (zipWith button [0 ..] (flowButtons flow))
        hint
            | flStep flow == UnlockStep = "Tab: choose  Ctrl+R: show"
            | isQuestion (flStep flow) = "y/N  Tab: choose  Enter: press"
            | flStep flow == StartScreen = "Tab: choose  Enter: next  Ctrl+R: show"
            | flChange flow && flStep flow == ChoosePass = "Tab: choose  Enter: press  Esc: cancel"
            | otherwise = "Tab: choose  Enter: press  Esc: back"
    pure (Overlay title (body ++ [ "", row ]) 35 hint)

-- | What a key or click means on the drawn dialog.
startEvent :: Layout -> Overlay -> Flow -> InputEvent -> Maybe Event
startEvent lay ov flow key = case key of
    KeyChar c -> Just (EType [c])
    KeyPaste t -> Just (EPaste t)
    KeyBackspace -> Just EBackspace
    KeyDelete -> Just EDelete
    KeyLeft -> Just ELeft
    KeyRight -> Just ERight
    KeyHome -> Just EHome
    KeyEnd -> Just EEnd
    KeyTab -> Just ETab
    KeyDown -> Just ETab
    KeyShiftTab -> Just EBackTab
    KeyUp -> Just EBackTab
    KeyEnter -> Just EEnter
    KeyEscape -> Just EEsc
    KeyCtrlR -> Just EShow
    KeyCtrlC -> Just EQuit
    KeyCtrlQ -> Just EQuit
    KeyCtrlD -> Just EQuit
    KeyMouseLeft row col -> click row col
    _ -> Nothing
  where
    click row col
        | row == r0 && col >= c0 + w - 4 && col <= c0 + w - 2 = Just EQuit
        | Just (ix, label) <- viewButtonAt shown row col
        , fst (dvRows shown !! ix) == dvLast shown =
            EPress <$> lookup label [ (buttonLabel flow b, b) | b <- flowButtons flow ]
        | Just (ix, _) <- viewRowAt shown row col =
            EFocus <$> lookup (fst (dvRows shown !! ix)) (startFieldRows flow)
        | otherwise = Nothing
      where
        shown = overlayView lay ov 0
        (r0, c0, w, _) = dvBox shown
