-- SPDX-License-Identifier: Apache-2.0
-- | The one action list of the Privacy and Connectivity dialog: a row
-- @[key] ...@ is run by its key and by a click on it.  The text is
-- 'UmbraVox.TUI.Dialog.privacyOverlayLines'.
module UmbraVox.TUI.Privacy
    ( privacyCommand
    , privacyRowKey
    ) where

import UmbraVox.TUI.Types

-- | What each key does.  Bootstrap Peers and Relays
-- get their rows here.
privacyCommand :: Char -> Maybe RuntimeCommand
privacyCommand c = lookup c
    [ ('1', CmdToggleRequests), ('2', CmdToggleRelayOnly), ('n', CmdToggleNearby)
    , ('d', CmdToggleDHT), ('a', CmdToggleFindable), ('l', CmdToggleMDNS), ('p', CmdTogglePath)
    , ('r', CmdOpenRequests), ('k', CmdShowContactCard), ('o', CmdToggleOffline)
    , ('x', CmdLock), ('g', CmdOpenDiagnostics), ('b', CmdOpenBootstrap) ]

-- | The key of an action row, taken from the unwrapped line, so a click on
-- its continuation acts too.
privacyRowKey :: String -> Maybe Char
privacyRowKey (' ' : '[' : key : ']' : _) = Just key
privacyRowKey _ = Nothing
