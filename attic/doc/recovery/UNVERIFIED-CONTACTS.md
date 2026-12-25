# Unverified contacts, requests and typed addresses (AT-06)

> **Owner amendment 2026-12-18 — MVP-S01–S12 and MVP-BUILD-01:** Historical v1 card/stops and W1–W9 are implementation context. MVP-S03–S06/S08 supersede inconsistent behavior: one card, explicit acceptance, accepted/pinned chat, separate verification, reciprocal private capabilities, no Glare auto-accept. All knock/transcript and review requirements retained. Use the new plan; do not implement a legacy exception as the first MVP. [Binding execution plan](../../../doc/recovery/FINISH-PRODUCTION-MVP.md). Existing technical/historical content below is retained; it is not evidence of new implementation.

Superseded in part, 2026-12-18: the version 3 handshake's knock means a
stranger cannot reach a knock-protected user, so W2-W5 below are replaced by
`CONTACT-CARD.md` (contact cards, requests in Twilight and Daylight, the
Glare stop); W1 and W6-W9 continue there, adjusted. The rest of this file is
the design history.

Status: design, 2026-12-17. Owner decision: `OWNER-DECISIONS.md`
"Unverified contacts and typed addresses, AT-06" (the whole design in the
MVP). Not implemented yet; work items W1–W9 below, also in TODO M45.3.

## What is wrong today

- A typed `host:port` connect runs an unpinned handshake. Whoever answers
  is accepted, and the session is tied to no contact.
- Inbound, the strict MVP build (`mvp-profile`, not `chaste-build`)
  starts in the **Selective** connection mode. On first contact from a new
  address, Selective accepts any identity automatically and remembers it in
  memory only. That contradicts SECURE-MVP's "no automatic acceptance of
  unknown peers".
- The other modes are no better for this purpose:
  - Swing and Promiscuous accept everyone;
  - Chaste accepts only keys in the legacy trust table, which the identity
    store's contacts never fill.

## Protocol gap: the responder never learns the initiator's fingerprint

Decided 2026-12-17 (owner, P2 and P7 in `OWNER-DECISIONS.md` "Discovery,
handshake and settings details"): the initiator sends a binding certificate
inside its encrypted first handshake message, and the prekey signatures get
domain labels in the same format change. This replaces the identity-proof
control payload below (W2); W5's "waiting for the proof" state goes with it.

- A fingerprint is `SHA-256(domain || Ed25519 public || X25519 public)`
  (`Identity/Pin.hs`).
- In the PQXDH handshake, the initiator sends only its X25519 identity key,
  encrypted. Its Ed25519 key is never sent. So the responder can match a
  known contact's X25519 key, but cannot show an unknown peer's
  fingerprint, and that fingerprint is what a request must show.
- The fix is a new control payload, the **identity proof**
  (`0xFF "UVID" 0x01`, `Protocol/ControlPayload.hs`). Both sides send it
  right after the session start.
- It contains the sender's Ed25519 public key and a signature with that
  key. The signature covers:
  - a domain string;
  - the sender's X25519 key, which the handshake authenticated;
  - the handshake transcript hash.

  This binds the identity to this session, so a proof cannot be replayed
  in another session.
- The receiver checks the signature, then the X25519 key against the one
  the handshake authenticated. Only then does it compute the fingerprint.
- Without a valid proof, an unknown peer stays a bare address and cannot
  become a contact.

## The model

| State | How a peer gets there | What it may do |
|---|---|---|
| Verified contact | invitation plus fingerprint verification, or "Verify" on an unverified contact | everything: relay slot, presence capability, files |
| Unverified contact | a typed `host:port` connect (TOFU), an accepted request, `fingerprint@host:port`, or an added invitation not yet verified | text only; no relay slot, no presence capability, no files (by default); marked UNVERIFIED |
| Request | an unknown peer connected in and proved its identity | nothing until accepted; its first messages are held, not shown |
| Blocked | the user blocked a request or a contact | refused before the PQXDH computation, by X25519 key |

## Work items

- **W1, store.** Payload version 5 gains a blocked list: fingerprint and
  X25519 key, at most 256 entries. `scVerified` keeps the verified and
  unverified states. Version 4 decodes with an empty list.
- **W2, identity proof.** The control payload above, sent by both sides
  after the session start. It is checked as described, and a session whose
  peer was pinned (an outbound connect by fingerprint, or a known contact
  inbound) must prove the pinned identity or be closed.
- **W3, typed `host:port` (TOFU).**
  - If a contact lists that address among its endpoints, the connect is
    pinned to that contact. A different key is refused with a key-change
    warning ("re-verify").
  - Otherwise the handshake runs unpinned. The responder's bundle carries
    both identity keys, so the initiator learns the fingerprint and stores
    an unverified contact with that address and that pin.
- **W4, `fingerprint@host:port`.** The connect prompt accepts it: a pinned
  connect, and an unverified contact if the fingerprint is new.
- **W5, inbound policy (strict build and default).**
  - A blocked key is refused at once.
  - A contact's key, verified or not, is accepted.
  - An unknown key completes the handshake under the existing per-IP and
    connection limits. It becomes a request once its identity proof
    arrives, or is closed after 30 s without one.
  - At most 16 requests are pending, and at most 8 messages are held per
    request.
  - Accepting a request makes an unverified contact and shows the held
    messages. Blocking closes the session and adds the key to the blocked
    list.
- **W6, marking.**
  - UNVERIFIED on the session border, next to the path label;
  - `[?]` in the contact list;
  - a Requests line in the contact list with the count;
  - the request dialog shows the full fingerprint, the address, and
    accept, block or ignore.
- **W7, restrictions.**
  - Relay parking and presence capabilities stay verified-only (already
    true of relay parking).
  - File transfer to and from unverified contacts is refused unless the
    user turns on a per-contact setting.
  - Groups follow after the MVP.
- **W8, upgrade and key change.** "Verify contact" works on unverified
  contacts. A pinned contact presenting another key is always refused,
  with an explicit warning. It is never replaced silently.
- **W9, tests.**
  - unit tests of the proof (tamper, replay with another transcript,
    mismatched X25519 key);
  - the store v5 round trip;
  - listener policy tests: blocked, contact, unknown to request, limits,
    timeout without proof;
  - the TOFU key-change refusal;
  - `fingerprint@host:port` parsing;
  - the testnet `manual` scenario's missing refused-identity case.

## The legacy connection modes (as the code behaves, 2026-12-17)

| Mode | Unknown peer connecting in | Known peer | Key change | Side effects when selected | Problem |
|---|---|---|---|---|---|
| Swing | accepted automatically | accepted | not detected | mDNS on, PEX manual | accepts anyone |
| Promiscuous | accepted automatically | accepted | not detected | mDNS on, PEX off | accepts anyone |
| Selective (strict-build default) | accepted automatically | accepted | never detected: the check is keyed on the peer's source port, new on every connection (T3 below) | mDNS on, PEX off | accepts anyone in practice; breaks "no automatic acceptance"; its comment promises "fingerprint confirmation" that the code never does (stale claim, `App/Config.hs`) |
| Chaste | refused silently unless the key is in the legacy trust table | legacy table only | n/a | mDNS off, PEX off, persistence off | invitation contacts are never in that table, so they cannot connect in |

The modes mix three concerns: the inbound policy, discovery (now Fast/Private
and the discovery toggles) and storage.

Changed 2026-12-17 (first step of the slider): Chaste and Selective accept
exactly the identity-store contacts; Selective refuses other keys until
requests exist (W5); Chaste is the default in every build; a mode no longer
changes mDNS or storage; the legacy trust table and the source-port TOFU
are removed. Swing and Promiscuous are unchanged (development builds only).

## Owner questions

- **Q1 (open).** Replace or add? Proposal: replace. Selective's stated
  intent ("accept with fingerprint confirmation") is exactly the new request
  flow, so Selective becomes the new policy and the default. Chaste is
  repaired as "contacts only": identity-store contacts accepted, unknown
  peers refused with no requests. Swing and Promiscuous stay in the
  development build only. The modes stop changing discovery and storage.
  The owner asked for an expert review before deciding (2026-12-17);
  its suggestions are recorded below when in.
- **Q2 (decided 2026-12-17).** The request dialog shows the first held
  message as plain text (never rich, no files), like Signal's message
  requests; the rest only after accepting.

## Expert review (requested by the owner, 2026-12-17)

Three read-only reviews of this design: protocol, usable security, and
threat model and abuse. AI reviews, not the independent review of WP-15 /
MVP-11. Each suggestion is a proposal until the owner adopts it.

### Usable security

Seen in the code:
- One key (`c`, `TUI/Input.hs`) cycles all four modes, including the two
  that accept everyone. Each step disconnects every session, and Chaste
  also turns persistence off (`TUI/RuntimeSettings.hs` `cycleConnectionMode`).
- "Verify contact" (`TUI/RuntimeCommand.hs` `verifyContactByFingerprint`)
  only confirms a fingerprint that is already pinned. After a key change,
  the only way back is to remove the contact and add it again.
- The identity panel (`TUI/Render.hs`) shows four values to compare: the
  fingerprint, the safety number, its QR code, and separate X25519 and
  Ed25519 fingerprints.
- The status tag of a local session is a lock glyph (`App/Types.hs`).

Suggestions (U = usable security):
- **U1 (must): one value to compare.** Verify with the safety number and
  its QR code only; the per-key fingerprints go under Advanced. Verifying
  asks "They match / They don't match" instead of a paste box, because the
  user can paste the number from the request itself and verify the app
  against itself. Proposed wording: "Compare this number with Alice in
  person or on a call. Do not use a number sent in this chat."
- **U2 (must): trust shown as a mark and a word, never colour alone.**
  - Contact list: `✓` verified, `?` not verified, `!` key changed.
  - Blocked contacts are listed under Settings.
  - "Requests (n)" is a pinned top line.
  - Session border: "NOT VERIFIED · v to verify", next to the path label.
  - Headers say "Encrypted. Identity not verified.", because users read
    "unverified" as "unencrypted".
  - Red is kept for key changes only.
  - No modal for unverified contacts.
  - The lock glyph of local sessions is replaced.
- **U3 (must): close the "pose as a contact" hole.** W5 matches contacts by
  key, so an existing contact with a new key arrives as an ordinary
  request. Accepting it would bypass W8. So the request dialog compares the
  claimed name and the source address with existing contacts and warns
  ("Not your contact Alice: Alice's key is different …"). An accepted
  request never takes an existing contact's name.
- **U4 (must): the request dialog.**
  - Title "Message request".
  - The name the sender chose, labelled as such.
  - The address, with "the address does not prove identity".
  - The full fingerprint.
  - The first message in its own box, labelled as unverified plain text,
    control characters removed, a few lines at most.
  - Actions [A]ccept, [B]lock, [L]ater. Enter does nothing and Esc means
    Later. Block confirms once.
  - Accepting asks for a name the user chooses; the sender's name is not
    the default.
- **U5 (must): "ignore" is "Later".**
  - The request stays listed; its session closes after the window; held
    messages are lost on quit. The dialog says "Requests are kept until you
    quit".
  - A full request list shows "Requests (16, more refused)".
  - Add "Block all" and a one-key switch to "Contacts only".
- **U6 (must): key change and the way back after a reinstall.**
  - The banner says: messages are blocked; the cause can be a reinstall, a
    new device or interception; ask for the new number.
  - Actions: [Compare new number], [Keep blocked], [Remove contact].
  - Comparing successfully replaces the pin and marks the contact verified.
  - There is no one-key "accept anyway" (the SSH "yes" habit).
  - Red and blocking for a verified contact. For a contact never verified,
    a yellow notice that it now goes through the request flow.
- **U7 (must, Q1): remove the mode concept.**
  - Replace it with one setting, chosen explicitly and not cycled: "Who can
    reach me: [Anyone can send a request] (default) / [Contacts only]".
  - Switching never disconnects contacts; at most it drops pending requests.
  - Swing and Promiscuous become a development-only flag, "Accept all peers
    (insecure, testing)", shown in red in the status bar.
  - Retire the names Swing, Promiscuous, Selective and Chaste: they are
    opaque, and Selective's comment makes a promise the code does not keep.
  - The enum may stay internally. The build-profile label becomes
    "Contacts only (locked)".
- **U8 (should):** a typed `host:port` asks "Save as contact? Name: ___ (not
  verified)", with [Save] / [Chat once], so a typo does not become a
  contact.
- **U9 (should):** every restriction gives its reason and the next step
  (for example "Files are off for contacts that are not verified. Press v
  to verify Bob, or allow files for Bob in his contact settings").
- **U10 (could):** a legend of the marks under Help.
- **U11 (could):** `fingerprint@host:port` asks whether it came from the
  person directly. The contact is verified only after the number is
  compared.

### Threat model and abuse

Findings marked "checked" were confirmed in the code by me, after the
review; the rest are the reviewer's inference.

- **T1 (high, checked): the inbound handshake has no time limit.**
  - `Network/Listener.hs` `acceptLoopCore` forks `handshakeResponder`
    without a timeout, and a receive waits for ever.
  - The only limits are 5 connections per address and 64 in all
    (`App/Defaults.hs`).
  - So about 13 addresses holding half-open connections shut out
    everyone, contacts included. This is in the code today, independent of
    AT-06.
  - The relay path has its 30 s bound (`TUI/RuntimeRelay.hs`).
  - Mitigation:
    - one bound of 10–15 s on the handshake plus the identity proof;
    - a smaller separate pool for unknown peers, so they never take
      contacts' slots;
    - counting per IPv6 /64;
    - a limit on new connections per prefix per minute.
- **T2 (high): 16 requests in all are cheap to fill with fresh identities.**
  - At most 1–2 pending requests per IPv4 address or IPv6 /64.
  - When full, evict from the prefix with the most requests, never the
    newest arrival.
  - A "requests off" switch.
  - Later: an optional rotatable request token in
    `fingerprint@host:port#token`.
  - Blocking by key does not stop Sybil identities. Blocking by address is
    kept in memory only and expires.
- **T3 (high, checked): Selective's key-change check never fires.** It keys
  on `anyInfo at`, which is `tcp:IP:port` with the peer's *source* port
  (`Network/Transport.hs` `renderSockAddr`). Every connection comes from a
  new port, so each one is a first contact. This makes the table above
  wrong in the "Key change" column (corrected below): Selective accepts any
  key on every connection.
- **T4 (medium): a blocked peer can tell it is blocked.** The refusal comes
  inside `trustCheck`, before key confirmation, while unknown peers finish
  the handshake. Mitigation:
  - a shadow block: finish, drop everything, close on the same timer as an
    ignored request;
  - no receipts, typing or presence to requests or blocked peers;
  - Ignore keeps no state; Block persists.
- **T5 (medium): anyone who connects learns your identity and that you are
  online.**
  - The responder sends its bundle with both identity keys before reading
    anything, and makes an ML-KEM key pair and a signature per connection.
  - Within SECURE-MVP's non-goals, but the UI should say so.
  - Later: a quiet mode in which the initiator proves it knows the
    responder's key first.
  - Private mode keeps the listening socket and closes each connection,
    so the port still looks open.
- **T6 (medium): short fingerprints are forgeable.** Status lines show 8
  hex digits, and a key that matches them is found in seconds. Requests
  show only the full fingerprint. A request whose short form matches a
  contact's is flagged, and its preview is sanitized and bounded.
- **T7 (medium): store quotas.**
  - The store is limited to 64 KiB and 256 contacts (`Identity/Store.hs`).
  - Unverified contacts and 256 blocked entries (about 16 KiB) compete
    for that space.
  - Mitigation: separate quotas, a blocked list that evicts its oldest
    entry and never refuses a block, and a size test with everything full.
  - A request's address has a random source port and cannot be dialled
    back. The request session stays open, time-bounded, or the identity
    proof carries the sender's reachable addresses.
- **T8 (medium): TOFU on a typed `host:port`.** Anyone on the path at first
  contact can sit in the middle, unseen until the user verifies.
  - Proposed wording: "Not verified. Anyone on the network path could be
    in the middle." The key-change message says the attacker may be there
    now or may have been there at first contact.
  - Key-change choices: verify, or save as a new unverified contact; never
    "accept the new key".
  - Steer users to `fingerprint@host:port`.
- **T9 (low): in Private mode no requests arrive and unverified contacts
  cannot connect.** No direct inbound is allowed, and relay slots are for
  verified contacts only. The UI says so.
- **Q1 view:** replace; do not add a fifth mode.
  - One inbound policy, separate from discovery and storage. The strict
    build has two values: "Contacts only" (Chaste repaired, keyed on the
    identity store) and "Contacts + requests".
  - Contacts + requests becomes the default only once T1, T2 and T4 are
    in; until then the default is Contacts only.
  - Delete the legacy trust table (`cfgTrustedKeys`).
  - A saved legacy mode maps to the safe default in the strict build.
  - Swing and Promiscuous only in the development build, with negative
    tests (configuration, command line, wire) proving the strict build
    cannot select them.

### Protocol

- **P1 (high, checked): the handshake does not bind the Ed25519 half of an
  identity.**
  - `derivePQSecret` (`Crypto/Signal/PQXDH.hs`) puts only the two X25519
    identity keys in its info string. The key-confirmation transcript is
    `SHA-256(initMsg)` (`Protocol/Handshake.hs`), so the responder's
    bundle is not in it.
  - An active attacker can therefore swap the bundle's Ed25519 key for
    their own, sign the responder's prekeys again and relay everything
    else. The session completes with the real responder, and the
    initiator sees the fingerprint `H(Ed_attacker || X_responder)`.
  - No message becomes readable: the attacker lacks the X25519 secret.
  - Pinned connects (contacts, `fingerprint@host:port`) refuse it, because
    the fingerprint does not match.
  - An unpinned TOFU connect (W3) would pin the wrong identity, so W3
    depends on this fix.
  - Fix:
    - both full fingerprints in the key-derivation info;
    - transcript `SHA-256(domain || version || bundle || initMsg)`.
- **P2 (high): a static binding certificate inside the handshake replaces
  the identity-proof payload of W2.**
  - What must be proved is only that `Ed_A` and `X_A` belong together; the
    handshake already proves possession of `X_A`.
  - `cert_A = Sig_EdA("UmbraVOX-IdBind-v1" || Ed_A || X_A)`, sent with
    `X_A` and `Ed_A` inside the encrypted identity key (48 to 144 bytes).
  - It is harmless to replay: whoever replays it still needs `X_A`'s
    secret.
  - It is deniable, unlike a signature over the transcript, which would
    hand the peer a publicly checkable statement that A took part in that
    session.
  - The responder learns the full fingerprint in `trustCheck`, before the
    PQXDH computation. Blocking works by fingerprint, and W5's
    "waiting for the proof" state disappears.
  - The initial message gains a version byte (it has none today); nothing
    is released, so the format change is cheap.
- **P3 (medium, checked):** the missing handshake time limit, as T1.
  - Under TCP, a WireGuard-style cookie adds little: the TCP handshake
    already proves the address. A per-address token bucket for unknown
    identities fits better.
  - Under load, a bundle cached and rotated about every minute.
- **P4 (medium, checked):** Selective's address memory never matches, as
  T3. Remove it rather than repair it.
- **P5 (medium):** request spam, as T2. Also bound held messages by bytes,
  not just count.
- **P6 (medium): TOFU pins the fingerprint, never the address.**
  - Addresses are endpoint hints only. DHCP, NAT, port forwards and reused
    LAN addresses cause false alarms (SSH's `known_hosts` lesson).
  - Another key at an unverified contact's address: "a different identity
    answered at this address". The default is cancel, with an option to
    connect as a new unverified contact; the old contact is never
    overwritten.
  - For verified contacts, a refusal.
  - Key rotation: none today. Later, a statement signed by the old key
    (like OpenSSH `hostkeys-prove`), which still returns the contact to
    unverified.
  - `fingerprint@host:port` takes the full 256-bit fingerprint only.
- **P7 (low, reported):** the prekey signatures have no domain string. The
  signed prekey signs `Ed || SPK` (`Crypto/Signal/X3DH.hs`) and the ML-KEM
  key signs its raw bytes. Add domain strings so the new certificate can
  never collide with them.
- **P8 (low):** the responder shows both identity keys to anyone who
  connects, as T5.
- **Q1 view:** replace and rename.
  - "Requests" (the default) and "Contacts only".
  - Swing and Promiscuous only in the development build.
  - The names Selective and Chaste are not reused.
  - Loading an old configuration fails closed: Chaste becomes Contacts
    only, anything else becomes Requests in the strict build.
  - The legacy trust table and the address memory are removed.

### Where the three reviews agree

- Replace the legacy modes with two named inbound policies, "Contacts +
  requests" and "Contacts only", separate from discovery and storage.
- Swing and Promiscuous only in the development build. The old names are
  retired.
- The legacy trust table and the address memory are removed.
- The handshake gets a time limit and a separate pool for unknown peers
  (T1, P3; in the code today).
- Request limits per address prefix (T2, P5).
- TOFU pins the fingerprint, and a key change is never accepted with one
  key (U6, T8, P6).
- They differ on the default before T1, T2 and T4 are in: the threat
  reviewer says Contacts only until then.

## Decision tables (for the owner, 2026-12-17)

The owner wants to keep the mode names, asked what happens to discovery, and
asked for the handshake change as a table.

### A. Three modes under the kept names (proposal)

| Name | New meaning | Builds | Replaces |
|---|---|---|---|
| Selective | Contacts + requests: contacts connect; unknown peers become requests that the user accepts or blocks; blocked peers refused | all (default) | today's Selective, which accepts anyone |
| Chaste | Contacts only: identity-store contacts connect, unknown peers refused, no requests | all | today's Chaste, keyed on a legacy table invitation contacts are never in |
| Promiscuous | Accept all: anyone connects, no requests, shown in red | development only; the strict build refuses it | today's Swing and Promiscuous (the same policy; Swing differed only in manual PEX, which becomes its own switch) |

The name Swing is retired, or kept as a development alias of Promiscuous.

### B. Discovery and the modes (proposal: modes no longer change discovery)

The strict MVP build starts with mDNS off, PEX off and the DHT off
(`UMBRAVOX_DHT=1` turned it on; since S2, 2026-12-18, the `dht` option) (`App/Startup.hs`). Today a mode switch
silently changes mDNS and PEX, and Chaste also turns storage off
(`TUI/RuntimeSettings.hs` `applyConnectionModeSideEffects`).

| Feature | What it does | Today, by mode | Fast | Private | Proposal |
|---|---|---|---|---|---|
| Direct inbound (listener) | peers connect to your address | every mode | on | refused | the mode decides who; Fast/Private decides whether |
| mDNS (LAN) | announces you on the LAN, finds LAN peers | Swing, Promiscuous, Selective: on; Chaste: off | user switch, off by default | off, refused | user switch only; under Chaste, announcing is pointless (strangers are refused), so the switch says so |
| PEX | swaps peer addresses with connected peers | Swing: manual; others: off | user switch, off by default | off, refused | user switch only; with unverified peers, PEX only after accepting |
| DHT presence | publishes your encrypted presence for contacts, looks up theirs | not tied to modes | opt-in | off | unchanged: only contacts can read presence; unverified contacts get no presence capability (W7) |
| Relays | park at a relay so contacts can reach you behind NAT | not tied to modes | fallback | the only path | unchanged: verified contacts only; requests and unverified contacts cannot use relays (T9) |
| Rendezvous service | optional private lookup service | — | post-MVP | off | after the MVP |
| Persistence (storage) | messages and contacts on disk | Chaste turns it off | own setting | own setting | own setting only; Chaste no longer turns it off |
| Peers found by mDNS/PEX/DHT | a found address you choose to connect to | accepted by mode | — | — | a found address is like a typed `host:port`: TOFU, saved as an unverified contact only after asking (U8); discovery never authenticates |

### C. The handshake identity binding (P1/P2)

| Item | Issue | Pros | Cons | Risks |
|---|---|---|---|---|
| P1 (a): both full fingerprints in the PQXDH key-derivation info; the responder's bundle in the confirmation transcript | today only the X25519 keys are bound; an active attacker can swap the responder's Ed25519 key unseen; a TOFU connect would pin a wrong fingerprint (checked in the code; no message readable) | closes the misbinding for every connect; small change; required before TOFU (W3) can be trusted | changes the key derivation: old and new peers cannot talk (nothing released, so no users affected); crypto-protocol change needs an assurance-matrix entry | an implementation slip breaks all handshakes (caught at once by the tests); the change itself stays unreviewed until the independent review |
| P2 (b): a static binding certificate `Sig_Ed("UmbraVOX-IdBind-v1" || Ed || X)` inside the encrypted initiator message, plus a version byte | the responder never learns the initiator's Ed25519 key, so it cannot show a request's fingerprint or block by fingerprint | the responder knows the full fingerprint before any PQXDH work (cheaper refusals, blocking by fingerprint); deniable; no extra round trip; removes W5's "waiting for proof" state; a version byte allows future changes | wire format change (encrypted identity grows from 48 to 144 bytes); touches the handshake on both sides | a certificate is replayable, which is harmless only because the handshake also proves the X25519 secret; this reasoning needs the independent review |
| Alternative to P2: the identity-proof control payload after the handshake (current design W2) | same as P2 | no change to the handshake itself | a signature over the session transcript is not deniable (a publicly checkable proof that A took part); one more message; the full PQXDH work is done for every unknown peer before the policy can decide | must add a role label, the peer's fingerprint and the extended transcript, or it can be misbound |
| P7: domain strings in the prekey signatures | the prekey signatures have none | the new certificate can never collide with them | one more format change | low |

## Second review: discovery attached to the profiles, "Ambivalent" (2026-12-17)

The owner asked whether network discovery should be attached to the
profiles, and proposed that a profile whose base settings were changed be
called **Ambivalent**. Three read-only AI reviews: usable security, privacy
and threat model, architecture.

### Checked in the code

- **Finding (checked): the strict build reaches the accept-all modes from
  the TUI.**
  - `PluginConnectionModeSelection` is on unless `CHASTE_BUILD`
    (`BuildProfile.hs`), so `cycleConnectionMode` steps through Swing and
    Promiscuous in the `mvp-profile` build.
  - `validateMVPConfig` (`App/MVPGate.hs`) runs once at start-up, in
    `initCoreRuntimeWith` (`Runtime/Headless.hs`), which the TUI also uses
    (`app/umbravox/Main.hs`). It is never run again after a change made
    while the app runs. (Corrected 2026-12-17: this said "only by the
    headless runtime, never by the TUI", which was wrong; the architecture
    reviewer corrected it, and it was checked in the code.)
- Nothing saves the connection mode, Fast/Private, mDNS or PEX today.
  Fast/Private came from `UMBRAVOX_REACH` only (now the `reach` option). So there are no saved
  modes to migrate.
- mDNS and PEX have two records each: the flags `cfgMDNSEnabled` and
  `cfgPEXEnabled`, which the mode switch writes, and the set
  `cfgDiscoverySources`, which the Discovery tab toggles without starting
  or stopping the workers. The two can disagree.
- Cycling the mode under Private sets the mDNS flag on although the worker
  does not run, so Settings shows mDNS ON when it is not.
- Switching back to Fast restores none of what Private turned off.
- Chaste closes the database and turns auto-save off; leaving Chaste
  restores neither.
- Every step of the cycle disconnects every session.
- `startMDNS` announces and browses together; they cannot be switched
  separately.
- `Chat/API.hs` exposes `show mode`, so renaming modes changes the API's
  strings.
- No test covers `cycleConnectionMode` or
  `applyConnectionModeSideEffects`.

### Usable security

- Presets are the right idea only on one scale, from less exposed to more
  convenient, like Tor Browser's security levels or Firefox's
  Standard/Strict/Custom.
- USABLE-MVP §3 still binds them: publishing, lookups and relaying are
  separate consents, off by default, and nothing widens silently. So a
  profile may fix things off, and never turns anything on without asking.
- On "Ambivalent":
  - The word means "undecided", and may be read as "the app is unsure
    about my security".
  - It must never replace the profile's name: "Chaste · Ambivalent: LAN
    announce on".
  - Modified is computed by comparing with the profile's fixed values,
    never stored as a flag.
  - "Reset to Chaste" sits next to the label.
  - Plainer alternatives: "Chaste (modified)" or "Chaste*".
- On switching:
  - A picker replaces the cycling key. It shows the changes before
    applying, with [Apply] / [Cancel].
  - A switch never disconnects contacts and never touches storage.
  - Widening (announce, publish, Promiscuous) needs a confirmation naming
    it; narrowing applies at once with a status line.
- Under Private, the hidden settings show "off (Private)"; they are not
  modifications, and are restored on Fast.

### Architecture

- Model:
  - a preset fixes the inbound policy and default discovery;
  - user overrides cover discovery only, never the policy;
  - the effective settings are build, then reach, then override, then
    preset;
  - Ambivalent is computed from what the user chose (the overrides that
    differ from the preset), not from the effective settings. Otherwise
    Private or the strict build would make every profile Ambivalent.
- The policy cannot be overridden: a Chaste that accepts requests is a
  Selective, and calling it Chaste would be a false security label.
- Relays stay with Fast/Private, and storage stays its own setting.
- Saved in the encrypted identity store (one preset byte and an override
  mask, next payload version). In the strict build, an unknown value or
  Promiscuous refuses to start (exit 2, as a bad `reach` option does). The
  profile is applied before the listener starts.
- One pure `effective` function plus a `reconcile old new` step that starts
  and stops workers from the difference. It replaces the per-mode side
  effects, and only sessions the new policy would refuse are closed.
- Tests:
  - a property over every build × reach × preset × override (strict: never
    accept-all and never PEX; Private: never mDNS, PEX or DHT; the policy
    always the preset's);
  - Ambivalent if and only if the normalised overrides are not empty;
  - the encoding round trip;
  - the workers match the effective settings after `reconcile`;
  - the strict TUI refuses Promiscuous.
- The reviewer's view: independent switches are simpler. If presets carry
  discovery, use the model above.

### Privacy and threat model

- **What each feature leaks:**
  - mDNS announce: presence on the LAN, IP, MAC, port, online times.
  - mDNS browse: nearly nothing, but today it cannot run without
    announcing.
  - PEX: the IP, port and last-seen time of your peers (contact locations,
    the social graph). It also takes in addresses an attacker chooses
    (Sybil, eclipse).
  - DHT publish: IP, timing and roughly the number of contacts.
  - DHT lookup: your IP tied to a contact's epoch key.
  - Direct inbound: your identity keys and when you are online, to anyone
    who connects.
  - Relays: the operator sees your IP, your peers and your traffic volume.
  - Storage: a local risk only.
- **A profile is a ceiling, never a switch that turns things on:**
  - Chaste: mDNS announce and PEX refused; the rest opt-in.
  - Selective: announce opt-in with a warning; PEX refused in the strict
    build.
  - Promiscuous (development): all opt-in.
  - Private overrides all of them.
- **Rules:**
  - C1: Private: no mDNS, PEX, DHT or direct connections, checked as one
    rule on every change.
  - C2: Chaste refuses mDNS announce and PEX.
  - C3: PEX never involves requests or unverified contacts, and is never in
    the strict build.
  - C4: presence capabilities and relay slots are for verified contacts
    only.
  - C5: Selective plus Private means no requests can arrive, with a
    warning.
  - C6: changing profile never turns a feature on.
- **Ambivalent** may hold anything the base profile allows, within C1–C4.
  Going beyond the base means choosing a more open profile, or a refusal.
- **Findings:**
  - F1 (high, checked): as above, the strict TUI reaches Swing and
    Promiscuous.
  - F2 (high, checked): choosing Swing, Promiscuous or Selective silently
    turns mDNS on (`TUI/RuntimeSettings.hs`), although the strict build
    starts with it off.
  - F3 (medium-high, reported): the mDNS record uses a temporary ID
    (`Network/MDNS.hs`). That is undone because the responder sends its
    identity bundle before reading anything, so any LAN host can link the
    device to its long-term identity.
  - F4 (medium, reported): `runMDNS` always forks the announce loop.
  - F5 (low): the false mDNS flag under Private, as above.
  - F6 (medium, reported): each PEX entry carries a peer's IP, port and
    last-seen time.
  - F7 (medium, inferred): DHT publishing, one record per contact from one
    IP, shows the number of contacts and timing until Dandelion++ (MVP2)
    or padding.
- The strict build must enforce, whatever the profile:
  - no Swing or Promiscuous;
  - PEX compiled out;
  - discovery off at start and turned on only by the user;
  - C1–C4;
  - `mvpConfigViolations` checked again after every settings change;
  - T1 in before mDNS announce can be turned on.

### Decision tables D, E and F (for the owner, 2026-12-17)

**D. Per profile, a ceiling.** "Opt-in" means off until the user turns it
on, and is not a modification. "Refused" means the profile keeps it off.

| Feature | Chaste | Selective (default) | Promiscuous (development) | Private (overrides all) |
|---|---|---|---|---|
| mDNS announce | refused | opt-in, warned | opt-in | off |
| mDNS browse | opt-in | opt-in | opt-in | off |
| PEX | refused | refused in the strict build | opt-in | off |
| DHT publish | opt-in | opt-in | opt-in | off |
| DHT lookup | opt-in | opt-in | opt-in | off |
| Direct inbound | contacts only | contacts + requests | everyone | off |
| Relays | verified contacts | verified contacts | verified contacts | the only path |
| Storage | own setting | own setting | own setting | unchanged |

**E. Ambivalent.**
- What makes a profile Ambivalent: the user changed a setting the profile
  leaves open. This is computed against the profile, never stored. Limits
  imposed by Private or by the build do not count.
- Shown next to the name, never instead of it: "Chaste · Ambivalent: DHT
  publish on", with "Reset to Chaste".
- An Ambivalent profile never goes beyond its profile; going beyond means
  choosing a more open one.
- Plainer alternatives: "modified" or "*".
- Switching profile goes through a picker that lists the changes first.
  Widening asks for confirmation. Contacts stay connected and storage is
  never touched.

**F. How to attach discovery.**
1. A profile turns features on (today): it breaks "no silent widening".
2. A profile is a ceiling, and the switches stay separate. Recommended by
   the usable-security and privacy reviews.
3. Independent switches only. The architecture review's preference.

## Third review: fewer modes, "3 modes + custom" (2026-12-17)

The owner wants fewer modes, for ease of use while keeping privacy, ideally
three modes and a custom mode, and is open to other designs. The same AI
reviewers (UX/UI, privacy, security) compared options 1–5 (two modes;
Selective/Chaste/Private; who × path; ceilings plus switches; no profiles)
with new ones:
- a privacy slider (like Tor Browser's levels);
- a first-run question ("How should people reach you?");
- per-network profiles;
- behaviour by contact tier;
- a timed "open for requests" window (like Bluetooth pairing);
- request tokens (`fingerprint@host:port#token`);
- a quiet responder that reveals nothing until the caller proves it knows
  your fingerprint;
- automatic tightening under a request flood;
- relay-first, with direct paths only between verified contacts.

Where they agree:
- Three modes on one scale, each narrower than the next: Selective
  (contacts + requests), Chaste (contacts only, direct and relays) and
  Private (contacts only, relays only). That is option 2, shown as a
  slider.
- A custom state, Ambivalent, computed and never stored. It is shown with
  its base mode and what changed, with a reset. It never goes beyond its
  base mode's ceiling. Promiscuous only in development builds.
- A timed request window (10–15 minutes, capped) instead of a standing open
  mode.
- Announcing on mDNS is off in every mode, because it broadcasts the
  identity.
- Strict-build invariants enforced in one pure function and checked again
  after every change, in the TUI too:
  - never accept everyone;
  - PEX compiled out;
  - Private means no listening socket, no mDNS, no DHT;
  - relays and presence for verified contacts only;
  - nothing widens silently;
  - no silent key change;
  - Selective and the window not selectable before T2, T4 and P2;
  - TOFU not before P1.
- Per-network profiles are rejected: a terminal client cannot reliably tell
  the network, and a network named "Home" would widen exposure.

They differ on two points:
- The default for a new install. Security and privacy: Chaste, with
  discovery off; Selective only once T1's remainder, T2, T4, P1 and P2 are
  in (the security reviewer would keep Chaste plus the window even then).
  UX: Selective.
- Discovery under Selective and Chaste. UX: mDNS browse and DHT presence on
  after the first-run opt-in. Privacy: DHT off until an explicit, remembered
  opt-in.

Request tokens (security 5/5, privacy 4/5) and the quiet responder (privacy
5/5, security 4/5 after the MVP) are protocol work best done with P2.
Automatic tightening under a flood is low-risk (4/5).

## Fourth review: privacy slider, strict build vs toggle, PEX/DHT, re-confirm at start (2026-12-17)

The owner likes the privacy-slider approach and prefers three or four modes.
The owner asked whether to keep the strict build or make it a toggle, for
PEX and the DHT to be reviewed again from the user's side, and suggested an
opt-in that is checked on every restart. Four AI reviews: UX/UI, privacy,
security, architecture.

Checked in the code:
- The MVP gate runs at start-up in the TUI too (`initCoreRuntimeWith`).
  It is never run again after a change made while the app runs. This
  corrects the earlier claim above.
- No release tool builds the strict profile; only
  `./uv test secure-mvp-strict` and scratch scripts do. AT-10 needs the
  installed strict profile.
- No lane builds or tests `chaste-build`.
- The excluded code is compiled and linked in the strict build, and made
  unreachable by constant guards (`mvpStrictProfile`, 45 uses in 12 files).
  Only `BuildProfile.hs` has CPP.
- Start-up order (`app/umbravox/Main.hs`):
  1. configuration, gate and identity unlock;
  2. `discoverPeers`, which already queries static sources and DNS SRV;
  3. reach mode;
  4. listener and mDNS;
  5. DHT and presence, relays;
  6. UI settings from the Anthony database, which is absent in the strict
     build.

  Nothing asks the user before discovery starts.
- `UMBRAVOX_DHT=1` turned the DHT on from the environment at every start (since S2, 2026-12-18: the `dht` option of the configuration file or `--dht`).
  One DHT toggle starts the whole node: routing for others is not separate
  from looking up and publishing.

### Strict build vs toggle

All four recommend the hybrid:
- every release binary is the strict build;
- the development build keeps its toggles;
- the slider runs inside the strict build and can only narrow.

Reasons:
- AT-10 needs excluded features "not reachable", which a runtime toggle
  cannot meet.
- A runtime gate can miss a path (the mode-cycle finding).
- Strict users all answer the network alike, so they cannot be told apart
  by behaviour.
- The attack surface stays the reviewed one.

Work it needs:
- the release command builds with `mvp-profile`, and refuses a binary that
  does not report the strict profile;
- the AT-11 manifest records the cabal flags;
- the gate runs after every change;
- `chaste-build` is retired, since the Chaste stop replaces it.

### PEX and the DHT

Superseded 2026-12-17 by the owner's decision: PEX becomes node exchange
(DHT nodes only, never contacts) with Dandelion++ for publication, both in
the MVP (`OWNER-DECISIONS.md` "Node exchange and Dandelion++",
`NODE-EXCHANGE.md`). The review below is about the chat-peer PEX, which is
removed.

- **PEX: never, at any stop, in a release build.**
  - Users gain almost nothing: at best, peers to start the DHT from.
  - It leaks contacts' IPs, ports and last-seen times.
  - It takes in addresses an attacker chooses (Sybil, eclipse).
  - At most it returns after the MVP between verified contacts, with
    consent on both sides.
- **DHT presence (publish and lookup) is what lets contacts find you after
  an address change.**
  - Without it or a relay, contacts reach you only at the invitation
    address. If both addresses change, neither side can reach the other
    until a new invitation.
  - It costs your IP and online times, visible to DHT nodes. Publishing
    shows roughly your number of contacts until Dandelion++ or padding.
  - UX: on in Selective and Chaste after the first-run choice.
  - Privacy and security: opt-in, never automatic.
  - Routing for others should be a separate opt-in (USABLE-MVP §3); today
    one toggle starts the whole node.
- To check before the review closes: presence records are authenticated
  under the contact's capability, so DHT poisoning can only deny, never
  impersonate.

### Three or four stops

- Three stops:
  - Selective: contacts + requests.
  - Chaste: contacts only, direct and relays.
  - Private: relays only, contacts only.
- Ambivalent, the computed custom state, holds deliberate extras such as
  LAN announce.
- Candidates for a fourth stop:
  - UX: "Outgoing" above Selective (plus mDNS announce). The reviewer
    rejects it, because people pick it "to be reachable" and broadcast
    their identity.
  - Security: "Visible" above Selective (plus mDNS announce and DHT
    publish), because announcing is the most exposing feature and earns
    its own stop.
  - Privacy: "Findable" between Chaste and Selective (DHT presence on).
    Each stop then adds exactly one kind of exposure.
  - UX: a fourth stop between Chaste and Private (Chaste without DHT
    publish). Rejected: contacts losing you after an address change looks
    like a bug.
- UX recommends three stops; privacy and security sketch a best four.
- Promiscuous is a red stop at the end in development builds only.

### Opt-in checked on every restart

- SECURE-MVP ("remembered explicit opt-in"), AT-16 and USABLE-MVP §2
  ("persistent preference") require the choice to be remembered. Asking
  again at every start fits if the choice is remembered and the start-up
  question only confirms it, with No as the default. Not remembering at
  all would need an owner decision that amends SECURE-MVP.
- Variants weighed:
  - ask at every start (fatigue: reflexive "yes");
  - per feature at every start (worst fatigue);
  - remembered, plus a banner at every start with one key to turn it off;
  - remembered for N days (about 30), then asked again;
  - ask again only after an update that changes a stop, or a network
    change while announcing.
- Recommendations:
  - UX: banner plus re-ask on change.
  - Privacy: ask at start with "keep for 30 days", 30-day expiry and a
    status indicator, consent lapsing in long sessions too.
  - Security: store the choice once in the encrypted identity store (a
    plain configuration file cannot widen it), a status line at every
    start, re-ask when the stop or the build changes.
  - Architecture: remembered choice, a per-run confirmation that is never
    stored, No by default, no terminal means No.
- Agreed by all:
  - Nothing goes onto the network before the answer: the question sits
    before `discoverPeers`, the listener, mDNS and the DHT.
  - Dismissed or timed out means off, and the app says what that breaks.
  - The question names each feature.
  - Headless starts fail closed: discovery stays off unless consent is in
    the unlocked store and an explicit flag is given. Environment
    variables only narrow (`=0` always honoured), and each is logged.
  - There is no plaintext way to auto-confirm.

### Slider model (architecture, proposal)

- One enum: `Promiscuous | Selective | Chaste | Private`. `stopsFor` offers
  three in the strict build, and Selective only once T2, T4 and P2 are in.
- `effective` is the meet of the stop's ceiling, the build ceiling, the gate
  ceiling and the preferences confirmed for this run.
- Ambivalent means the preferences differ from the stop's defaults; it is
  computed, never stored.
- One `IORef Choice` and one `reconcile` step replace `cfgConnectionMode`,
  `cfgReachMode`, `cfgMDNSEnabled`, `cfgPEXEnabled` and the duplicate
  discovery state.
- Property tests:
  - the effective settings never exceed the stop's ceiling;
  - the strict build never accepts all;
  - Private means no listener, mDNS or DHT;
  - without confirmation there is no discovery;
  - Ambivalent holds exactly when the preferences differ.
- A recording network layer shows that nothing goes out before the
  confirmation.
