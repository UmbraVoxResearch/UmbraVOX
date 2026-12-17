# Unverified contacts, requests and typed addresses (AT-06)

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
| Selective (strict-build default) | accepted automatically on first contact from an address | accepted at the same address | refused for that address, remembered in memory only (lost on restart) | mDNS on, PEX off | breaks "no automatic acceptance"; its comment promises "fingerprint confirmation" that the code never does (stale claim, `App/Config.hs`) |
| Chaste | refused silently unless the key is in the legacy trust table | legacy table only | n/a | mDNS off, PEX off, persistence off | invitation contacts are never in that table, so they cannot connect in |

The modes mix three concerns: the inbound policy, discovery (now Fast/Private
and the discovery toggles) and storage.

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
