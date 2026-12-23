-- SPDX-License-Identifier: Apache-2.0
module UmbraVox.TUI.Constants
    ( maxInputLen, maxDialogBufLen, fitsComposer
    , composerFullNote, pasteTooLongNote, maxPasteKept
    , minTermRows, maxTermRows, minTermCols, maxTermCols
    , defaultTermRows, defaultTermCols
    , minLeftPaneW, leftPaneRatio
    , maxOverlayW, overlayMinMargin, minDropdownW
    ) where

maxInputLen, maxDialogBufLen :: Int
maxInputLen = 4096
maxDialogBufLen = 4096

-- | Whether the message box may change from @old@ to @new@: it never grows
-- past 'maxInputLen', whether typed or inserted.
fitsComposer :: String -> String -> Bool
fitsComposer old new = length new <= max maxInputLen (length old)

-- | Said whenever something is left out of the message box.
composerFullNote, pasteTooLongNote :: String
composerFullNote = "The message box is full (4096 characters)."
pasteTooLongNote = "Not pasted: the text is longer than the message box takes."

-- | What of one paste is kept: more than any box takes, so that a longer
-- one is still seen as too long.
maxPasteKept :: Int
maxPasteKept = 2 * maxInputLen

minTermRows, maxTermRows, minTermCols, maxTermCols :: Int
minTermRows = 24; maxTermRows = 100; minTermCols = 80; maxTermCols = 300

defaultTermRows, defaultTermCols :: Int
defaultTermRows = 24; defaultTermCols = 80

minLeftPaneW, leftPaneRatio :: Int
minLeftPaneW = 20; leftPaneRatio = 4

maxOverlayW, overlayMinMargin, minDropdownW :: Int
maxOverlayW = 80; overlayMinMargin = 4; minDropdownW = 16
