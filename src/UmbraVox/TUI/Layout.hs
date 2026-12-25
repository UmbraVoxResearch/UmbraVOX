-- SPDX-License-Identifier: Apache-2.0
module UmbraVox.TUI.Layout
    ( clampSize, sizeValid, calcLayout, dropdownCol, inputAreaRows
    , chatPaneBounds, contactsPaneBounds, contactsToolbarLabels, actionsPaneBounds, inputToolbarBounds, inputEntryBounds
    , contactRows
    ) where

import UmbraVox.TUI.Constants
import UmbraVox.TUI.LayoutGrid (Bounds(..), TrackSpec(..), resolveTrackSizes)
import UmbraVox.TUI.Types (Layout(..), MenuTab(..), menuTabLabel, menuBoxWidth)

inputAreaRows :: Int
inputAreaRows = 7

-- | Clamp terminal dimensions to supported bounds.
clampSize :: Int -> Int -> (Int, Int)
clampSize rows cols = (clamp minTermRows maxTermRows rows,
                       clamp minTermCols maxTermCols cols)
  where clamp lo hi v = max lo (min hi v)

-- | Check whether terminal dimensions are within supported bounds.
sizeValid :: Int -> Int -> Bool
sizeValid rows cols = rows >= minTermRows && rows <= maxTermRows
                   && cols >= minTermCols && cols <= maxTermCols

-- | Height of the identity panel (including the leading separator row): the
-- name, the full fingerprint in groups of four as the width allows and the
-- ephemeral warning.
identityPanelH :: Int -> Int -> Int
identityPanelH chatH leftW = max 0 (min maxAllowed exactRows)
  where
    innerW = max 1 (leftW - 2)
    perRow = max 1 (min 4 ((innerW + 1) `div` 5))
    fpRows = (16 + perRow - 1) `div` perRow
    -- separator, name, heading, fingerprint, warning
    exactRows = 1 + 1 + 1 + fpRows + 1
    -- Contacts get at least 7 visible rows, toolbar included.
    minContacts = 7
    maxAllowed = max 0 (chatH - minContacts)

-- | Compute the layout geometry from terminal dimensions.
-- Row budget: 1 menu + 1 separator + (chatH rows of content) + inputAreaRows + 1 status
-- inputAreaRows includes: 1 toolbar row + 1 box-top + entryRows content + 1 box-bottom
calcLayout :: Int -> Int -> Layout
calcLayout rows cols = Layout
    { lCols        = cols
    , lRows        = rows
    , lLeftW       = leftW
    , lRightW      = rightW
    , lChatH       = chatH
    , lIdentityH   = identityPanelH chatH leftW
    , lToolbarRow  = 2 + chatH + 1  -- contentTop(2) + chatH rows + mid-border(1) = chatH+3
    }
  where
    rowTracks =
        [ Fixed 1
        , Fixed 1
        , Flexible Bounds { bMin = 0, bMax = max 0 rows }
        , Fixed inputAreaRows
        , Fixed 1
        ]
    chatH = case resolveTrackSizes rows rowTracks of
        (_ : _ : h : _) -> h
        _ -> 0
    -- Left pane: just wide enough for the fingerprints (~40 chars).
    -- Formula: max 20 (min 42 (cols/4)) — compact but usable.
    minRightW = 48
    leftW = max minLeftPaneW (min 42 (min (cols `div` 4) (cols - minRightW)))
    rightW = max minRightW (cols - leftW)

-- | Compute the column position for a dropdown menu under the given tab.
-- Tabs are right-justified in the header, so include left-side fill padding.
dropdownCol :: Int -> MenuTab -> Int
dropdownCol totalW tab =
    let labels = map menuTabLabel [minBound..maxBound]
        idx = fromEnum tab
        preceding = take idx labels
        tabsContentW = 1 + sum (map (\l -> length l + 1) labels)
        fillW = max 0 (totalW - tabsContentW - 2)
        anchor = 3 + fillW + sum (map (\l -> length l + 1) preceding)
    -- Moved left where the box would pass the right edge.
    in max 1 (min anchor (totalW - menuBoxWidth tab))

-- | Interior bounds of the chat pane (right side), excluding borders.
-- Returns (row0, col0, width, height).
chatPaneBounds :: Layout -> (Int, Int, Int, Int)
chatPaneBounds lay =
    let r0 = 2                    -- row 1 is menu bar
        c0 = lLeftW lay + 1       -- divider at lLeftW, interior starts after it
        w  = max 1 (lRightW lay - 1)
        h  = max 1 (lChatH lay)
    in (r0, c0, w, h)

-- | Interior bounds of the contacts pane (left side), excluding borders.
-- Returns (row0, col0, width, height).
contactsPaneBounds :: Layout -> (Int, Int, Int, Int)
contactsPaneBounds lay =
    let r0 = 2
        c0 = 2
        w  = max 1 (lLeftW lay - 2)
        h  = max 1 (lChatH lay - lIdentityH lay)
    in (r0, c0, w, h)

-- | Interior bounds of the action strip in the left pane, excluding borders.
-- Returns (row0, col0, width, height).
actionsPaneBounds :: Layout -> (Int, Int, Int, Int)
actionsPaneBounds lay =
    let inputTop = lChatH lay + 3
        actionRows = 4
        r0 = inputTop + max 0 (inputAreaRows - actionRows)
        c0 = 2
        w  = max 1 (lLeftW lay - 2)
        h  = actionRows
    in (r0, c0, w, h)

-- | Interior bounds of the right-side input text-entry box, excluding borders.
-- Row 0 of inputAreaRows is the toolbar; row 1 is the box top border;
-- content starts at row 2.  Height = inputAreaRows - 3 (toolbar + top + bottom).
-- Returns (row0, col0, width, height).
inputEntryBounds :: Layout -> (Int, Int, Int, Int)
inputEntryBounds lay =
    let inputTop = lChatH lay + 3
        c0 = lLeftW lay + 1
        w = max 1 (lRightW lay - 1)
        h = max 1 (inputAreaRows - 3)
    in (inputTop + 2, c0, w, h)

-- | Interior bounds of the right-side input toolbar row, excluding borders.
-- Returns (row0, col0, width, height).
inputToolbarBounds :: Layout -> (Int, Int, Int, Int)
inputToolbarBounds lay =
    let inputTop = lChatH lay + 3
        c0 = lLeftW lay + 1
        w = max 1 (lRightW lay - 1)
    in (inputTop, c0, w, 1)

-- | The button rows under the contact list, @width@ columns wide: one row,
-- else two; the second loses its inner spaces where it would be cut (80x24).
contactsToolbarLabels :: Int -> [[String]]
contactsToolbarLabels width
    | fits (top ++ bottom) = [top ++ bottom]
    | fits bottom = [top, bottom]
    | otherwise = [top, ["[Browse]", "[Verify]"]]
  where
    top = ["[ New ]", "[ Rename ]"]
    bottom = ["[ Browse ]", "[ Verify ]"]
    fits labels = length (unwords labels) <= width

-- | The rows of the contact list: what the pane leaves above the identity
-- panel and the toolbar with its separator line.
contactRows :: Layout -> Int
contactRows lay = max 1 (lChatH lay - lIdentityH lay - 1 - length (contactsToolbarLabels (lLeftW lay - 2)))
