-- SPDX-License-Identifier: Apache-2.0
-- | Getting Started and Troubleshooting (UX contract, review of v0.7.0
-- section 3, F1 Help).  Only what the active profile offers; no advice here
-- weakens privacy to make a connection work.
module UmbraVox.TUI.Guides
    ( gettingStarted
    , troubleshooting
    ) where

import UmbraVox.TUI.Types (DialogMode(..))

gettingStarted :: DialogMode
gettingStarted = DlgGuide "Getting Started"
    [ " No account or registration is needed."
    , ""
    , " 1. Invite someone"
    , "    On the empty main screen, Invite someone. Copy the link, show the"
    , "    QR code or save it, send it to your friend and keep UmbraVOX running."
    , " 2. Or use an invitation you were given"
    , "    I have an invitation or entry code: paste it, then Connect."
    , " 3. Chat"
    , "    Type and press Enter. Messages are not saved; both of you must be"
    , "    online."
    , " 4. Verify"
    , "    Ctrl+P shows the safety number. Compare it with your friend over"
    , "    another channel, then Mark Verified."
    , ""
    , " No helper known? An invitation or an entry code from the project page,"
    , " a friend or a local group names one. F4 > Invitations lists yours."
    , ""
    , "[ Close ]" ]

troubleshooting :: DialogMode
troubleshooting = DlgGuide "Troubleshooting"
    [ " No route, or a contact cannot be reached:"
    , ""
    , " - Check that they are online with UmbraVOX open. Then use Retry in"
    , "   Network Diagnostics (F2)."
    , " - Ask them for a new invitation (their address may have changed), or"
    , "   send them a new one of yours."
    , " - F4 > Connection shows your helper and whether it answers."
    , " - Add a relay you trust (F2 > Bootstrap Peers and Relays). A relay"
    , "   sees who connects and when, not what you write."
    , " - Internet discovery (F5) is optional. When on, nodes of the network"
    , "   see your address, so that contacts find you when it changes."
    , " - On the same network you can use Find Nearby (F4). Your network"
    , "   then sees your address, port and a random ID."
    , ""
    , " Network Diagnostics shows what is switched on and what it reached."
    , ""
    , "[ Close ]" ]
