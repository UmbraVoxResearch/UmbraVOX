-- SPDX-License-Identifier: Apache-2.0
-- | The one action list of the Privacy and Connectivity dialog: a row
-- @[key] ...@ is run by its key and by a click on it.  The text is
-- 'UmbraVox.TUI.Dialog.privacyOverlayLines'.
module UmbraVox.TUI.Privacy
    ( privacyCommand
    , privacyClickKey
    ) where

import UmbraVox.TUI.Dialog (overlayContentLine, wrapOverlayLines, wrapWidth)
import UmbraVox.TUI.Types

-- | What each key does.  A findable DHT node (D22-06) and Bootstrap Peers
-- and Relays get their rows here.
privacyCommand :: Char -> Maybe RuntimeCommand
privacyCommand c = lookup c
    [ ('1', CmdToggleRequests), ('2', CmdToggleRelayOnly), ('n', CmdToggleNearby)
    , ('d', CmdToggleDHT), ('l', CmdToggleMDNS), ('p', CmdTogglePath)
    , ('r', CmdOpenRequests), ('k', CmdShowContactCard), ('o', CmdToggleOffline)
    , ('x', CmdLock), ('g', CmdOpenDiagnostics) ]

-- | The key of the row clicked at (@row@, @col@), if the row is an action.
privacyClickKey :: Layout -> [String] -> Int -> Int -> Maybe Char
privacyClickKey lay rawLines row col = do
    let wrapped = wrapOverlayLines (wrapWidth lay) rawLines
    line <- overlayContentLine lay (length wrapped) row col
    case drop line wrapped of
        (' ' : '[' : key : ']' : _) : _ -> Just key
        _ -> Nothing
