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
    , " 1. Share your card"
    , "    F3 > Share My Card: copy the link, show the QR code or save it."
    , "    Press Take requests there, so that its holders can ask."
    , " 2. Add a contact"
    , "    F4 > Add Contact: paste the card they gave you, then Send Request."
    , " 3. Accept a request"
    , "    F4 > Contact Requests: Accept, Decline or Block."
    , " 4. Chat"
    , "    New (Ctrl+N), choose the contact, type and press Enter."
    , "    Messages are not saved; both of you must be online."
    , " 5. Verify"
    , "    Select the contact and press Verify. Compare the fingerprint over"
    , "    another channel, then Mark Verified."
    , ""
    , "[ Close ]" ]

troubleshooting :: DialogMode
troubleshooting = DlgGuide "Troubleshooting"
    [ " No route, or a contact cannot be reached:"
    , ""
    , " - Check that they are online with UmbraVOX open. Then use Retry in"
    , "   Network Diagnostics (F2)."
    , " - Ask them for a new card (their address may have changed), or send"
    , "   them your new one (F3 > Share My Card)."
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
