# Lane C handoff: A7 (Contacts menu and modals), then A8

Lane C does not edit HANDOFF.md, CHANGELOG, TODO, the status register, the threat model or
QUICKSTART. The lines to fold in are at the end of each dated entry.

## Approved A7 plan (lead, 2026-12-22)

### Gaps against the UX contract (REVIEW-2026-12-18-v0.7.0.md section 3), before part 1
- No F4 Contacts menu (`TUI/Input.hs` KeyF4 opens Identity; contact items sit in F3, `TUI/Types.hs`).
- Add Contact is a `DlgPrompt` that stores at once (`TUI/ContactCard.hs addContactFromCard`): no preview,
  expiry, route or Send Request.
- Share My Contact puts the card text and URI in the dialog TITLE; no QR, copy or save.
- Contact Requests list in a title with an input field even when empty; answers go by list index (an
  expiry can retarget "1 a"); no outgoing list or details.
- Manage: only paste-a-fingerprint Verify and Remove; no list, alias or Block. No Blocked screen.
- New Conversation offers host, card or listen instead of accepted contacts.

### Parts
1. Safety (done 2026-12-22, below): identity warning on every dial path, pinning at typed addresses,
   blocked identities, safety number.
2. Menu and first contact: F4 menu; Add Contact / Card Preview (import never dials; claimed name marked
   untrusted; Send Request); Contact Requests and Incoming Request Details keyed by session id, incoming
   and outgoing, empty state with Close; New Conversation = accepted contacts + Add Contact; Verify says
   what to select. Use `TUI/Modal.hs` (`DlgModal`, built in part 1) and new modules `TUI/Contacts/*`
   rather than growing Dialog/Input/Render. Suites: tui-types, tui-input, tui-render, a contacts suite,
   TUI/Sim Menu/Dialogs/Workflows.
3. Management: Manage Contact, Blocked Contacts (keys only are stored: show the fingerprint), Verify with
   full fingerprint and Mark Verified, Share My Contact with QR (new byte-mode encoder, can be a part 4).
   Needs a store alias setter; Block also closes live sessions and relay parking.

### Rules for every new screen
80x24 without clipping (render test), narrow fallback, keyboard and mouse from one action list,
monochrome, long or hostile values sanitized and kept out of titles.

### Who may cause what (attack -> test)
- Stranger: claimed name labelled claimed and untrusted; preview/import make no connection; reorder or
  expiry during Details cannot retarget Accept.
- Anyone at an address can raise the identity warning (no proof of the claimed key is needed): it shows
  no identity as authentic, changes nothing, repeats coalesce (part 1).
- Pending contact: not offered in New Conversation; Open Chat and Verify refused.
- Blocked: preview, send, redial, re-import refused with no connection; unblock restores nothing.
- Changed key: no session, no new contact, pin and verified flag unchanged (part 1).

### Decisions
- A mismatch on one stored endpoint, card hint or relay refuses that route only; the other routes of the
  same contact are tried, pinned to the same identity. Success gives a status notice; none gives the
  warning. A typed address stops at once. No redial only while the warning is outstanding.
- The warning's Details shows the answering fingerprint as claimed and not proven; no accept, trust, copy
  or re-pin.
- Safety number from both long-term identities.
- Trust on first use for an unknown typed address unchanged; beside a pending contact the dial is pinned to
  it; an address several contacts share never learns a key.
- Alias (part 3) reuses `scName`; test that an alias is never sent to a peer or put in a card.
- Part 1 adds no wire or stored values.
- QR (part 3/4): drawn only when it fits whole, else the dialog says the size needed and offers Copy and
  Save. Copy is an OSC 52 write only on an explicit action, worded "sent to the terminal", not "copied".
  A card URI (about 450 characters typical, 1040 at most) needs 70-110 modules: it cannot fit 80x24. The
  existing encoder (`Protocol/QRCode.hs`) is numeric 25x25 only; the new one needs an independent decode
  check (no QR oracle known in the VM).
- Import of a public QR image needs a decoder (not allowed without review): part 3 saves and imports the
  URI as a text file.
- Copy Link: OSC 52 on an explicit keypress, plus Save.

### Owner answers for parts 2 to 4 (relayed by the lead, 2026-12-22; D22-01..03 and D22-10 in
OWNER-DECISIONS.md on lane-b; not built in part 1)
These replace the QR, copy and image-import lines above where they differ.
1. QR codes get a full-terminal view opened by a menu option. Below 80x24 the app warns that the terminal
   must be at least 80x24; at 80x24 it offers the text version. Saving a QR code without private keys is
   always offered, whatever the size, so an image writer is needed.
2. Cards are imported as text. One written URI standard for all UmbraVOX links, base64url, one valid
   encoding; hex cards are no longer accepted. The binding card fields of FINISH-PRODUCTION-MVP.md
   section 5 (issuance, expiry, scope) belong in the same format change (a wire change: T01/T03 review).
3. Route order for contacts and cards: known addresses, then a DHT lookup, then relays; lane A builds it.
   Part 1 already tries the other pinned routes after a wrong key at one address (owner confirmed).

### Owner items (contract deviations)
- Answered for cards: import is text (answer 2); QR view and image save as in answer 1. A card QR that does
  not fit 80x24 is shown as text there.

## 2026-12-22: A7 part 1

See build/test-tmp/agents/A7-part1-report.md (worktree) for gates and commit text.

Done: `TUI/IdentityWarning.hs`, `TUI/Modal.hs`, `PinMismatch` in `Protocol/Handshake.hs` (no wire change),
typed addresses pinned to every stored contact there, blocked identities refused before each route and at
session registration, safety number from the two identities. Suite `identity-warning`.

Open:
- A changed peer that requires our knock hangs up without a reply: it looks unreachable, no warning.
- The identity panel and Keys dialog still show a "safety number" of our own keys only, which matches no
  Verify number (part 3).
- Relayed inbound on a contact's slot: another identity is refused with a status line only (inbound, not
  a dial).

### Lines to fold
- HANDOFF section 2 / CHANGELOG: "A7 part 1: Contact Identity Changed warning on every dial path; typed
  addresses are pinned to every stored contact there; blocked identities are never given a session;
  the safety number is made from both identities."
- TODO A7: "part 1 (safety) done 2026-12-22; parts 2 (menu, first contact) and 3 (management, QR) open;
  owner items: QR below its size, QR image import."
- Threat model:
  - "A dial pinned to a contact that another identity answers is refused before our identity is sent; the
    warning offers no accept or re-pin. Anyone at the address can raise it (no proof of the claimed key);
    it changes nothing. A route refused this way does not stop the contact's other routes, each pinned."
  - "A blocked identity is not dialled and gets no session, also when blocked during a dial. A typed
    address unknown to the store is connected to before the identity is known; our identity is not sent to
    a blocked one."
  - "The safety number binds both long-term identities (it did not before this change)."
- QUICKSTART: none required (the safety number's meaning is as documented; check the Verify wording).

## 2026-12-22: A7 part 2 (menu and first contact)

See build/test-tmp/agents/A7-part2-report.md (worktree) for gates and commit text.

Done: F4 Contacts menu (Add Contact, Contact Requests with count, Verify Contact, Remove Contact);
Add Contact then Card Preview (nothing stored or dialled before a choice; Send Request separate);
Contact Requests incoming and outgoing, keyed by session id or fingerprint; New Conversation = accepted
contacts and Add Contact; Verify says what to select. New modules `TUI/Contacts/*`, suite `contacts`.
`answerRequests`/`requestsPrompt` (answers by list position) are removed.

Missing until later parts: Find Nearby (no part has its screen; see open points), Manage Contacts and
Blocked Contacts (part 3; Verify and Remove stay in F4 until then), Share My Contact (part 3; F3 still
lists Create Invitation), card expiry and the QR/file import (part 4).

Open points for the lead:
- Find Nearby: the Browse screen dials by address and sends no request, so F4 does not list it.
  Recommendation: give it its own package after part 3.
- New Conversation keeps "Private Notes" in the strict profile (the contract is silent); typed address,
  listen and group are behind "Other..." in development builds only.
- Cancel of an outgoing request is local: a request already received stays with the peer until it
  expires; their acceptance changes nothing here.
- The F4 tab moved the menu tabs; a dropdown that would pass the right edge now opens further left.
- Strict profile: a pending contact made from an invitation (no card) has no dial path left, since the
  typed address is gone from New Conversation. Options: (a) accept, invitations give way to cards with
  Share My Contact in part 3 (recommended, the contract replaces invitations); (b) keep a typed address
  in strict until then; (c) let Outgoing Request dial the invitation's stored address.

### Lines to fold
- HANDOFF section 2 / CHANGELOG: "A7 part 2: F4 Contacts menu; a card or invitation is previewed before
  anything is stored or sent; contact requests (incoming and outgoing) are screens keyed by identity, not
  by list position; New Conversation offers accepted contacts."
- TODO A7: "part 2 (menu, first contact) done 2026-12-22; part 3 (management, QR) open; Find Nearby open."
- Threat model:
  - "Importing a card or invitation stores and connects nothing before the user chooses; the name in it is
    shown as claimed and untrusted."
  - "A contact request is accepted, declined or blocked by its session id: a request that expires or
    arrives while its details are open cannot be answered in its place."
  - "No safety number is shown for a pending contact."
- QUICKSTART:
  - requests row: "(r, then `1 a`, `1 b` or `1 i`: accept, block, ignore)" -> "(F4 > Contact Requests, or
    r: View, then Accept, Decline or Block)".
  - "Add contact with a card" -> "F4 > Add Contact shows the card first; Send Request sends your request,
    Save only stores it pending and sends nothing"; "New connection 2 with the card" -> "Send Request".
  - F3 has no contact items; F4 is Contacts; Ctrl+N lists your accepted contacts.

## 2026-12-22: A7 part 3 (management)

See build/test-tmp/agents/A7-part3-report.md (worktree) for gates and commit text.

Done: F4 is Add Contact, Contact Requests, Manage Contacts, Blocked Contacts, Share My Contact. Manage
(Open Chat, Rename, Verify with Mark Verified / They differ, Remove, Block), keyed by fingerprint and
rechecked when run; Blocked Contacts with confirmed Unblock; Share My Contact (card link in pages, About,
confirmed New card), also in F3 instead of Create Invitation and on Privacy panel k. Verify Contact and
Remove Contact (paste a fingerprint) are removed. New store setter `identityStoreSetContactName` (the
alias reuses `scName`; no format change). Suite `contacts-manage` (shard tui-tools).

Open for the lead:
- tools/pkg/testnet (host Go test, in no `./uv check` gate) is red: already on 5953c045 (part 2 moved
  Add Contact to F4), and part 3 removes Verify Contact and Create Invitation, which its scenarios drive.
  Recommendation: a package of its own that moves the harness to cards, Contact Requests and Manage
  Contacts, and adds the Go tests to a gate. Needed before the next installed-package scenario run.
- No QR in Share: the existing encoder takes 25x25 digits and cannot hold a card (part 4).
- The link in pages inside the dialog border is hard to copy by selecting. Recommendation: Copy Link
  (OSC 52) and Save in part 4, first.
- Share My Contact is in F3 (contract) and F4 (lead's brief). Recommendation: keep both.
- Nothing in the UI creates an invitation now. `CmdCreateInvitation`, its overlay and the invitation
  import in Add Contact remain. Recommendation: remove them once the harness uses cards.
- The identity panel and Keys dialog still show a "safety number" of our own keys (part 1 open item;
  not in this package's brief).
- One `rename` sets the name a card claimed; the two cannot be told apart later (that needs a stored
  flag, a format change). The detail says "yours, or claimed by them".

### Lines to fold
- HANDOFF section 2 / CHANGELOG: "A7 part 3: Manage Contacts (rename, verify, remove, block), Blocked
  Contacts (unblock) and Share My Contact replace the paste-a-fingerprint Verify and Remove items and the
  Create Invitation menu item; every action is keyed by the full fingerprint and rechecked when run."
- TODO A7: "part 3 (management) done 2026-12-22; part 4 (QR view and save, Copy Link, URI format,
  expiry) open; Find Nearby open; testnet harness to be moved to the new screens."
- Threat model:
  - "Remove, Block, Unblock, Mark Verified and New card are confirmed actions on the full fingerprint,
    checked again when run; a contact removed or made pending while a screen is open is not acted on."
  - "Block closes the contact's live sessions and waiting request and re-plans relay parking; unblocking
    restores no contact, session or verified mark."
  - "A local contact name is never sent or put in our card."
  - "Mark Verified is offered only for an accepted contact, from the safety number of the two long-term
    identities; a changed own identity since the number was shown is not marked."
- QUICKSTART:
  - "F4 > Manage Contacts > View: Verify, Rename, Remove, Block" replaces "F4 > Verify Contact / Remove
    Contact"; "F4 > Blocked Contacts" for unblocking.
  - "F3 or F4 > Share My Contact (or F5, k)" replaces the card prompt and F3 > Create Invitation; a new
    card is "New card", then "Make it now" (no longer typing `new`).

## 2026-12-22: A7 part 4a (card format v2, expiry, link form)

See build/test-tmp/agents/A7-part4a-report.md (worktree) for gates and commit text.

Done: card version 2 (network byte, issue and expiry dates, label v2, base64url link), lifetimes
1/7/14/30/90 days, `card.until` forward-only per token, one live-token accessor
(`Identity/CardLease.hs`), local addresses unticked in the preview (`Identity/CardAddress.hs`).
Open: invitation removal (own package); part 4b (QR view, save, copy).

### Lines to fold
- HANDOFF section 2 / CHANGELOG: "A7 part 4a: contact cards expire (14 days by default, 1 to 90), are
  base64url `umbravox://card#` links, and their local-network addresses are used only when ticked.
  Older hex cards stop working."
- TODO A7: "part 4a (card format, expiry, link) done 2026-12-22; invitation removal and part 4b open."
- Threat model:
  - "A card is accepted for a first request only between its signed dates (10 minutes of clock
    difference); the owner accepts its token until the latest expiry issued, which only moves forward."
  - "Residual: a modified client can use an old copy of a card for as long as the owner keeps showing it;
    New card ends all copies."
  - "Residual: a wrong clock at the owner dates cards wrongly; a stored expiry over 90 days ahead is not
    honoured."
  - "A card's local-network addresses are dialled only when the user ticks them; a name in a card is
    dialled only at a public address. Relays named in a card owner's reach record follow the same rule unless the user configured them."
  - "Residual: the stored host names of accepted contacts are resolved and dialled on redial without that
    check."
- QUICKSTART:
  - "A card link is valid for 14 days (Share My Contact > Lifetime: 1 to 90); each time you open Share
    the date is renewed. New card ends every earlier copy."
  - "Add Contact: a local-network address is used only after Tick."
- D22-47 (done in 4a): sharing your own card is F3 > Share My Card only; F4 no longer lists it. The
  test-network harness (from lead's b7807b66, applied uncommitted) opens it by reading the open F3 menu,
  reads base64url links and ticks local addresses before Send Request.
- CHANGELOG: "Share My Contact is now Share My Card, in the Identity menu (F3) only."

## For the next agent: invitation removal, then A7 part 4b (written 2026-12-22 after the 4a review fixes)

State: 4a and its review fixes R1 to R3 are built and uncommitted until the lead commits (report
build/test-tmp/agents/A7-part4a-report.md). Start both packages from that commit.

### Package 1: remove invitations (owner answer of 2026-12-22: completely; D22-24)
Remove creation (`CmdCreateInvitation`, its overlay and handler), preview and import
(`previewInvitation`, the `importInvitation` argument of `openAddContact`, the "or invitation" prompt text),
the `invite` link kind (`Identity/Link.hs`, test `uri-link`, doc/URI-FORMAT.md) and the invitation
functions and tests of `Identity/Pin.hs`. Keep `Fingerprint`, `InvEndpoint`, `InvRelay` and their codecs,
`sanitizeDisplayName`, `toHex`/`fromHex` (cards, store and others use them).
Files that mention the functions (grep of signInvitation, parseInvitationURI, CmdCreateInvitation,
deriveInvitationCapability): src App/KnockKeys, TUI/{RuntimeNetwork,Dialog,Actions/Session,RuntimeCommand,
Types,Contacts/AddContact}, Identity/{Store,Pin}, Network/PresenceSync, Protocol/ControlPayload; test
TUI/{IdentityWarning,Sim/Invitation}, Identity/Pin, Network/{RelayRuntime,ReachMode};
tools/pkg/testnet/testnet_test.go. CHECK FIRST which use `deriveInvitationCapability` and the capability
fields: that derivation is still the contact capability (relay slots, presence) and must stay, as must
stored contacts' capability and relays. Drift tests of tools/ read the Add Contact prompt text
("Add Contact: paste a card or invitation link") and the harness passes it to Term.Prompt: change together
and run the Go tests.

### Package 2: A7 part 4b (QR view, save, copy), owner answers D22-02 and 2026-12-22
- Byte-mode QR encoder, pure Haskell, no dependency (new src/UmbraVox/Protocol/QR/*). Versions 1 to 40,
  level L on screen, M in the file, 4-module quiet zone, half blocks. Sizes in columns x rows plus a hint
  row: typical card (about 262 characters) v10, 65x33 (file v12); largest (699) v18, 97x49 (file v21).
  No card fits 24 rows. The old numeric 25x25 encoder (safety numbers) stays as it is.
- Check: our own decoder in the test, sharing no code or tables (format bits, unmask, de-interleave,
  Reed-Solomon syndromes, payload), plus the ISO/IEC 18004 format/version tables and the Annex I EC
  codewords; the owner scans one with a phone before the release. No outside QR tool.
- View: full terminal, "Show QR" on Share My Card, explicit black on bright white, an "Invert" key. If it
  does not fit: say the size needed, offer Text and Save. 80x24: Text is a borderless full-screen link
  (selecting may need Shift). Below 80x24 the size warning (Render.hs renderUnlocked; the app clamps to
  80x24) still offers "S save QR, Esc close". Ctrl+L removes the view and clears the screen (scrollback may
  still hold it).
- Save: PNG (stored deflate) and a .txt link in one app folder DATA/shared/, name
  card-<short fingerprint>-<expiry date> (never from a name), full path shown, mode 0600, exclusive create,
  symlinks refused, replace only after asking. No private key. Do not reuse
  Actions/Export.resolveContainedPath (prefix check).
- Copy Link: OSC 52 on a button press only, one line saying other programs may see it; "sent to the
  terminal", not "copied".
- One opening of Share My Card is one card: QR, text, copy and save are the same bytes (`Shared` in
  Contacts/Share.hs); New card must not leave the old QR shown.
- Tests: decoded screen cells and decoded PNG equal what Copy and Save give; lock while open; `../` in a
  display name; a symlink at the target; overwrite asks; new card replaces the QR.
- Harness: Share My Card gains buttons; `ReadShare` reads the paged text view (tools/pkg/testnet/modal.go).

## 2026-12-22: invitations removed (D22-27)

See build/test-tmp/agents/A7-invitation-removal-report.md (worktree) for gates and commit text.

Done: creating, reading, previewing and the `invite` link are gone (`Identity/Pin.hs`, `Identity/Link.hs`,
Add Contact, `CmdCreateInvitation`, `identityStoreMergeContact`). An old `umbravox://invite#` link is refused
at Add Contact and at the development builds' typed-address prompt, with nothing stored or dialled. The
contact capability (`deriveInvitationCapability`, label unchanged), `InvEndpoint`, `InvRelay`, their codecs
and the store format are unchanged; names kept. Package 1 above is done; package 2 (QR) is open.

### Lines to fold
- HANDOFF section 2 / CHANGELOG: "Invitations are removed: contact cards are the only link for adding
  people. An old invitation link is refused with the advice to ask for a contact card."
- TODO A7: "invitation removal (D22-27) done 2026-12-22; part 4b (QR view, save, copy) open."
- Threat model: "A link of the removed invitations is recognised by its prefix only: it is not decoded,
  stores nothing and connects nowhere. A contact's addresses and relays can no longer be refreshed by
  an imported link; relays and capability come from a session with it, addresses from presence."
- Status register: any entry that names invitations (creation, import, WF-02 refresh by invitation) now
  reads "removed by D22-27; contact cards".
- QUICKSTART: edited in this change (lead asked for it with the package).

## 2026-12-22: A7 part 4b (address refresh from a card; QR view, save, copy)

See build/test-tmp/agents/A7-part4b-report.md (worktree) for gates and commit text.

### Lines to fold
- CHANGELOG (package 1): "A contact's addresses can be updated from their new contact card: paste it and choose
  Update addresses. Nothing else changes and nothing connects."
- CHANGELOG (package 2): "Share My Card shows a QR code (needs about 80x34 for a typical card), shows the link as
  plain text, saves picture and link in DATA/shared/ and copies the link on request."
- QUICKSTART (contacts): "New addresses of a contact: ask for their card again, Add Contact, Update addresses
  (local-network addresses only after Tick)."
- QUICKSTART (sharing): "Share My Card (F3): Show QR (I inverts, S saves, T text), Text, Save, Copy Link. Saved files
  are DATA/shared/card-<fingerprint>-<expiry>.png and .txt, readable only by you; an existing file is replaced only
  after asking. Copy Link sends the link to the terminal's clipboard (not every terminal supports it)."
- TODO A7: "part 4b done 2026-12-22. Open: the owner's phone scan of a QR code before the release (D22-32)."
- Threat model: "A card that the user chooses to apply replaces the stored addresses of the identity with the same
  keys, nothing else. An old but unexpired card can thus bring back old addresses. Saved card files and a copied
  link hold public keys, name, addresses and the card token: whoever gets them can send a request. The clipboard is
  readable by other programs; the terminal's scrollback may keep the QR code after it is closed."

## 2026-12-23: A8 package 1 (Find Nearby, requests from nearby users)

See build/test-tmp/agents/A8-report.md (worktree) for gates and commit text.

### Lines to fold
- CHANGELOG: "Find Nearby (F4) lists users found on the local network by a random ID and sends them a contact
  request. Requests from nearby users can be taken for 10 minutes at a time (never stored). Changing who may
  send requests no longer switches Internet or local discovery off."
- TODO A8: "package 1 (Find Nearby, nearby requests) done; package 2 (Privacy and Connectivity, Diagnostics) open."
- Threat model:
  - "A83: closed. The local announcement carried no name before either; its ID is now random per start of Find
    Nearby, with no identity input (suite nearby)."
  - "A90 (new): a nearby request. Answered only during the 10-minute switch, with Find Nearby on, not relay-only,
    offline or locked, from a private or link-local source, 3 per address and 16 in all per 10 minutes, at most 8
    waiting (reserved before the reply); nearby and card knocks are remembered apart from contacts' knocks.
    Residual: any device on the network that saw the ID learns our identity keys (the responder's bundle comes
    first in handshake v3) and can know the user again; the status line says when it did (L22-05)."
  - "A91 (new): spoofed or copied announcement. Anyone on the network can announce an ID, also a copied one; both
    addresses are listed, nothing is authenticated, and the screen says so before a request shows our identity to
    whoever answers there. Residual: a non-default listen port can link starts (L22-06)."

## A8 package 2 (Privacy and Connectivity, Network Diagnostics)

- CHANGELOG: "Privacy and Connectivity (F5, F2) shows what is switched on apart from what is happening
  (Off, Joining, Joined, Unavailable with a reason) and the route of the selected conversation; rows work by
  key and click. F2 > Network Diagnostics shows states and counts only. Browse opens Find Nearby."
- TODO A8: "package 2 done; open: wire lane A's findable row, Bootstrap Peers and Relays row (lane B),
  remove the old Browse dialog (reachable only from the browse search prompt and startBrowse)."
- QUICKSTART, Privacy panel sentence: "DHT (d), LAN (l)" becomes "Internet discovery (d), Find Nearby (l),
  Network Diagnostics (g); a click on a row does what its key does".

## Find Nearby consent per network (L22-17, D02-B, A108)

- CHANGELOG: "Find Nearby is turned on per network (L22-17): on a network you have not turned it on for it
  stays off and says why, also after a start, unlock, going online or a change of network. It sends and listens
  on one interface only, never on a VPN link, takes announcements and nearby requests only from its subnet, and
  shows the interface and address. After updating, turn it on once on each network."
- QUICKSTART, in the Find Nearby sentence after "only while Find Nearby is on": ", which you turn on once on each
  network (L22-17); elsewhere it stays off and says so".
- Threat model A108: implemented. Residual: a gateway address can be copied, a bridged VPN looks local, the chat
  port listens on all interfaces. A gateway with no ARP entry is asked with one empty datagram (port 9), only
  while Find Nearby is wanted; a gateway that never answers gives consent for the run only.
