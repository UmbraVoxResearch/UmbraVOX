# T01/T03 review record — acceptance notice (UVRA) and identity store payload v8

Status (2026-12-19): **OPEN — prepared for the independent protocol reviewers and for the owner's
T01 and T03 decisions. This page decides nothing and approves nothing.** It is the evidence the
owner's decision table asks for before a wire or stored value is frozen: the exact bytes, the exact
runtime call graph, the standards mapping, the migration and version plan, the threat-model rows
and the tests behind them, and the questions the reviewers are asked to answer (section 8). It is
review queue item A11 of [REVIEW-2026-12-18-v0.7.0.md](REVIEW-2026-12-18-v0.7.0.md) (HANDOFF.md
section 3, "Immediately next", item (e): its part for the UVRA payload and store v8), done by lane B
as package B6.

Every fact about this tree was read in the code of commit `3bb7d77f` (branch `lane-b`, which is
`main` at `94e99e97` plus the B5 package-provenance commit) on 2026-12-19. Function names are the
stable reference; line numbers are those of that commit. **No source file was changed for this
record.** The suites it cites were run on that tree (section 7.3). Nothing here is the independent
review itself: the reviewers' sign-off is an owner item (T08, charter stage 5).

## 1. Scope

Two values, both built on 2026-12-18 (commit `a752d418`) and both marked "open for T01/T03 review
before wire freeze" where they are defined:

| Value | Kind | Freezes under | Defined in |
|---|---|---|---|
| Acceptance notice `0xFF "UVRA" 0x01 cap(32)` | a session control payload (wire value) | T01 (protocol freeze); T03 for the capability it carries (DHT publication) | `src/UmbraVox/Protocol/ControlPayload.hs` |
| Identity store payload version 8 | a stored format (relationship state and card token per contact) | T01 (migration/version plan); T03 for the stored capability (DHT publication) | `src/UmbraVox/Identity/Store.hs` |

Owner decisions they implement (all APPROVED 2026-12-18): MVP-S04 (unified request, acceptance,
decline, block), MVP-S05 (reciprocal private discovery credentials exchanged upon mutual
acceptance), MVP-S06 (accepted, pinned contacts chat; verification is a separate flag), MVP-S01
(locally generated identity), and the binding plan
[FINISH-PRODUCTION-MVP.md](FINISH-PRODUCTION-MVP.md) sections 4 (relationship lifecycle), 6
(reciprocal discovery) and 8 (migration), work orders UVS-02, UVS-04 and UVS-05.

Not in scope, each with its own record or decision: the handshake that authenticates the session
the notice travels in ([HANDSHAKE-V3.md](HANDSHAKE-V3.md), owner decision 2026-12-18), the contact
card and requests ([CONTACT-CARD.md](CONTACT-CARD.md)), presence records and their slots
([PRESENCE-V2.md](PRESENCE-V2.md)), the store's key derivation (T02/T15), the S08 settings keys and
the card reach label (section 10 lists them with pointers), and the other control payloads
([SESSION-CONTROL.md](SESSION-CONTROL.md)).

What the owner's table requires, and where this record gives it:

| T01: exact runtime call graph | sections 3.3, 3.4, 4.6, 4.7 |
|---|---|
| T01: standards mapping | section 6 |
| T01: migration/version plan | section 5 |
| T01: independent protocol review | **not this page**: the reviewers' (owner item) |
| T03: DHT identity, namespace, privacy, record format; invitation-scoped opaque lookup and authenticated ownership | sections 3.2, 3.6, 6, 8 (questions 16–19) |
| T03: privacy and Sybil/eclipse tests | not changed by these two values: see PRESENCE-V2.md and the DHT suites; the capability's part is section 7 |

## 2. Summary

**The acceptance notice.** Inside an established, authenticated session, one peer tells the other
"I have accepted you", and sends the 32-byte capability by which the receiver will publish its
presence and park at relays, and which the sender will use to look the receiver up. The receiver
takes it only from the peer its session is pinned to, only when its own row for that exact
identity is pending (the request it sent was its own consent), never on a session that is still an
incoming request. A notice cannot promote a stranger, another identity, a blocked identity or a
request the user has not answered; inside one session it can only be repeated with the same
effect.

**Store payload version 8.** The same envelope as before; the plaintext carries, per contact, a
status byte (pending; accepted; accepted and verified) and the token of the card a pending contact
was imported from. Every save writes version 8. Versions 1 to 7 open with a migration that never
promotes an unverified row: verified becomes accepted and verified, everything else becomes
pending, and every capability stored by an older version is dropped. A binary older than version 8
cannot open the store and so cannot write it (no downgrade write). Every authorization point
(knock entries, inbound admission, presence publication and lookup, relay parking, relay notices,
verification) reads accepted contacts only.

## 3. The acceptance notice (wire value)

### 3.1 Bytes

```
0xFF 'U' 'V' 'R' 'A' 0x01 || capability(32)          38 bytes, nothing else
= FF 55 56 52 41 01      || cap
```

- `0xFF` marks a control payload: UTF-8 text never contains that byte, so typed text can never be
  taken for one. `isControlPayload` tests the first byte; `isAcceptNotice` tests the six-byte tag
  (which includes the version byte `0x01`).
- `encodeAcceptNotice cap` returns `Nothing` unless the capability is 32 bytes.
  `decodeAcceptNotice bs` returns the capability only when the tag matches **and** the length is
  exactly 38: 37 or 39 bytes, a capability of 31 or 33 bytes, the tag alone, a shifted copy, a
  notice with trailing bytes are all `Nothing` (`identity-pin` `testAcceptNotice`). It is not
  taken by the other parsers (`isRelayNotice`, `isSessionStart` are false for it).
- The version byte is part of the tag. A future version 2 would be `FF 55 56 52 41 02`: unknown to
  this build, which drops it (3.8).

Carrier: an ordinary chat frame of the session. On the transport, `len(4, big-endian) || frame`;
the frame is the Double Ratchet header, ciphertext and GCM tag with the header as additional
authenticated data (`Chat/Session.hs` `sendChatMessage`, frame built by `Chat/Wire.hs`
`encodeWire`, keys from `Crypto/Signal/DoubleRatchet.hs` `ratchetEncrypt`); the ratchet plaintext
is `senderId(32) || application data` and the application data is the 38 bytes above. So the notice
has the session's authentication and confidentiality, and nothing of it is visible to a relay or a
listener.

### 3.2 Meaning, direction and the capability

The notice means: *the sender of this session has accepted the receiver, and this is the presence
capability the sender issues the receiver.* The capability is

```
cap(A → B) = HKDF-SHA256(IKM = A's Ed25519 identity seed, salt = empty,
                         info = "UmbraVox_InvitationCapability_v1" || fingerprint(B), L = 32)
fingerprint(B) = SHA-256("UmbraVox-Identity-v1" || Ed25519(B) || X25519(B))
```

(`Identity/Pin.hs` `deriveInvitationCapability`, `identityFingerprint`.) It is the capability an
invitation has carried since invitation version 2; the notice reuses the derivation and adds none.
Its direction is fixed by convention, the same in every reader:

| Who | Holds | Publishes under | Looks up under |
|---|---|---|---|
| A (the issuer) | its own seed; derives `cap(A→B)` from B's fingerprint at any time | `cap(B→A)` (received in B's notice, stored in A's row for B) | `cap(A→B)` (derived) |
| B (the receiver) | `cap(A→B)` (received in A's notice, stored in B's row for A) | `cap(A→B)` | `cap(B→A)` (derived) |

So one stored field, `scCapability`, holds exactly one direction: **the capability the peer issued
us**, under which we publish (`RuntimeNetwork.hs` `presenceInputsFast`, `RuntimeRelay.hs`
`reconcile`/`parkWorker`, `KnockKeys.hs` `knockTargetOf` as the knock salt). The other direction is
never stored: it is re-derived from our seed and the peer's fingerprint (`grantedCapability`,
`contactKnockEntry` as the second knock key, `resolveContactHints`). The plan (section 6) said "a
single ambiguous scCapability cannot encode both directions safely": the implementation's answer is
one direction stored, one derived. Question 9 asks the reviewers to confirm it.

What the capability opens (three domains, separated by labels, all opaque to everyone else):

| Use | Derivation | Where |
|---|---|---|
| DHT presence slot, per epoch e (1 h) | `PRK = HKDF-Extract("UmbraVox_PresenceSlot_v2", cap)`; signing seed and AES key per epoch; `K_e = SHA-256("UmbraVox-DHT-PresenceSlot-v2" || slotPub)` | `Network/DHT/Presence.hs` `deriveSlotKeys` |
| Relay rendezvous id at relay R, epoch e | `HKDF-Expand(HKDF-Extract("UmbraVox_RelayRid_v1", cap), "rid" || R || BE64(e))` | `Network/LiveRelay/Protocol.hs` `deriveRid` |
| Pair knock key, salted | `HKDF-SHA256(salt = cap, X25519(x_self, X_peer), "UmbraVOX-knock-key-v1" || min(X) || max(X))` | `Protocol/Knock.hs` `pairKnockKey` |

A holder of the capability is therefore one of the two contacts (it travels only inside their
session, or is derived from the issuer's identity seed). A DHT storer or a relay sees per-epoch
keys bound to it, never the capability.

### 3.3 Who sends it (producers)

| Where | When | Conditions |
|---|---|---|
| `TUI/Requests.hs` `acceptRequest` | the user answers an incoming request with **a** (accept) | the request exists; the identity is not malformed; the store accepted the row (`App/Startup.hs` `acceptPersistentContact`); then the session moves from the request table into the session list, pinned to the requester's fingerprint (`cfgSessionPeers`), and `sendAcceptNotice` (below) runs |
| `TUI/Actions/Session.hs` `addSessionFor` | at the start of **every** session that is pinned to a fingerprint: a dial to a contact (`RuntimeNetwork.hs` `connectToContact` paths, `dialCard`), an inbound session of a contact (`Listener.hs` `registerInbound` → `sessionPeer`), a relayed circuit (`RuntimeRelay.hs` `acceptRelayed` and the join path) | after the relay notice: `when (mFp /= Nothing) (sendRelayNotice cfg sid >> sendAcceptNotice cfg sid)` — so an acceptance whose notice was lost is reconciled at the next session with the exact peer |
| `TUI/Actions/Session.hs` `receiveAcceptNotice` | right after the peer's notice promoted our pending row | we send ours in the same session, so the exchange completes in both directions |

`sendAcceptNotice` sends nothing unless all hold: the session has a recorded fingerprint
(`cfgSessionPeers`), the session is in the session list with a transport, the store is unlocked,
and the stored row for that fingerprint is **accepted** (`storedAccepted`). The capability it
carries is derived from our seed and that fingerprint at the moment of sending; the issuer stores
nothing for it. It goes through `sendOrQueue`: if we are the responder and the initiator's session
start has not arrived, it waits in the session's queue (at most 64 messages) and is flushed when
the first message arrives. The event `relationship.accept.sent` records the session and the send
result only; the capability is never logged.

Consequence of the "every session start" rule: a dial with a card stores the card's identity
**pending** before the first dial (`dialCard` → `addPendingContact`), so the `sendAcceptNotice` of
that session's start sends nothing (the row is pending, no log); the exchange begins when the
peer's notice promotes the row and `receiveAcceptNotice` sends ours. The same holds for the relay
notice, which is sent only to an accepted contact.

### 3.4 Who takes it (consumer) and every refusal

`recvLoopTUI` (the receive loop of every remote session) decrypts a frame; a plaintext that starts
with `0xFF` is never shown and never persisted: `isRelayNotice` → `receiveRelayNotice`; else
`isAcceptNotice` → `receiveAcceptNotice`; else, unless it is the session start,
`session.control.unknown` is logged and the payload dropped.

`receiveAcceptNotice cfg sid histRef payload`:

| Check (in this order) | Refusal: event and reason | State change |
|---|---|---|
| `decodeAcceptNotice` (tag and exactly 38 bytes) | `relationship.accept.refused reason=malformed` | none |
| the session is still an incoming request (`cfgRequests`) | `relationship.accept.refused reason=request session` | none: our consent is ours to give |
| the session has a recorded fingerprint and the store is unlocked | `relationship.accept.refused reason=no pinned contact` | none |
| a row with exactly that fingerprint is stored | `relationship.accept.refused reason=not stored` | none |
| the row is pending | — | `acceptPersistentContact` (4.6): the row becomes accepted, unverified, its card token dropped; a blocked identity is refused by the store (`StoreBlockedContact`) |
| the store write succeeded | `relationship.accept.received saved=yes` | `keepCapability` stores the 32 bytes (`identityStoreSetContactCapability`; `relationship.capability.received`), a line "[Your request was accepted: you are now contacts (UNVERIFIED until you compare fingerprints)]" is shown, and our notice is sent (3.3) |
| the store write failed (blocked, too large, write error) | `relationship.accept.received saved=<error>` | none: the capability is **not** kept |
| the row is accepted and holds a different capability | `relationship.capability.received` | the capability is replaced (the issuer is the pinned peer; the value is deterministic for the pair, so in practice this fills an empty or legacy value) |
| the row is accepted and holds the same capability | — | nothing (idempotent) |

The fingerprint is never taken from the payload. It is the one the session was pinned to when the
session was registered, before its receive loop started (`cfgSessionPeers`, written by
`addSessionFor`), so a notice can only ever act on the row of the peer the handshake authenticated.

### 3.5 What authenticates the peer the notice is pinned to

Handshake version 3 ([HANDSHAKE-V3.md](HANDSHAKE-V3.md) section 3): the initiator's first message
carries a knock under a key only a contact or a card holder can compute (minute-bound, replay
cached); the responder's bundle is bound into the transcript; the initiator sends both identity
keys with a certificate `Ed25519-Sign(ed_I, "UmbraVOX-identity-binding-v1" || Ed_I || X_I)`, and
when its knock matched a stored contact the responder requires `X_I = X_c` and `Ed_I = Ed_c`; both
sides confirm the transcript with HMACs under the PQXDH secret. The session's Double Ratchet then
authenticates every frame with its own key.

How the pinned fingerprint is obtained on each side:

| Side | How `cfgSessionPeers` gets its fingerprint | Authenticated by |
|---|---|---|
| dialler, a contact | the knock target's fingerprint (`KnockKeys.hs` `knockTargetFor`/`knockTargetAt`: an accepted contact's row) | the responder's bundle must match that fingerprint before anything else is sent |
| dialler, a card request (`dialCard`) | the card's fingerprint (`cardFingerprint`) | the card's keys: the knock under the card token, then the pinned bundle check |
| responder, an accepted contact (`Listener.hs` `sessionPeer`) | the stored accepted row whose X25519 key equals the authenticated `X_I` | the handshake matched that contact's knock entry and required both keys equal |
| responder, an accepted request (`acceptRequest`) | the fingerprint of the requester's `Ed_I`/`X_I` shown in the request | the certificate and the knock (card); the user's **accept** is the consent to that fingerprint |

A stored row's fingerprint always equals the hash of its two keys (`contactsConsistent` at every
decode, `validateContact` at every write), so "same fingerprint" is "same key pair".

### 3.6 What the notice does not carry, and why that is argued to be enough

The plan (section 6) asks for control records "bound to exact keys, relationship attempt identifier,
roles, version and freshness" and to "reject substitution, reflection, cross-contact replay,
downgrade and mixed epochs". The notice has no attempt identifier, no epoch, no nonce, no role
byte and no signature of its own. The argument for each property, to be checked by the reviewers:

| Property | Argument |
|---|---|
| Substitution (a notice for B applied to C) | the row is chosen by the session's fingerprint, not by the payload; one session has one peer |
| Reflection (A's own notice back to A) | the row is chosen by the session's pinned fingerprint, which is the peer's on every session A has, so a notice can only ever act on the peer's row; A's own ciphertext sent back on any session fails authentication before it is parsed; a notice the peer composes itself is the peer's own statement about A's row, which is what it is for (whether a store can hold a row for the user's own identity is question 5) |
| Cross-contact replay (the notice B sent, replayed on the session with C) | the frame is ciphertext under the session with B; on the session with C it fails authentication before any parse |
| Replay inside the session | each frame uses one ratchet message key; a replayed frame has none left and fails authentication (`DoubleRatchet.hs` `trySkippedKeys` deletes a consumed key; `ratchetDecrypt` then fails). Should a frame be re-sent by the peer itself, the notice is idempotent: a pending row becomes accepted, an accepted row keeps or gets the same capability |
| Downgrade | there is no negotiation: the notice is not optional for acceptance (a peer without it never learns of the acceptance), and an unknown version is dropped (3.8) |
| Mixed epochs | the notice carries no epoch; the capability it carries is epoch-free and constant for the pair (3.2); epochs exist only in what is derived from it |
| Freshness | the notice is not a one-time event but a state assertion, true as long as the issuer's row is accepted; it is re-sent at every session start for that reason |
| Deniability | nothing in the notice is a publicly checkable statement: it is a ratchet-encrypted frame, like a message |

### 3.7 Reconciliation after an interruption

The plan (section 4): "If interrupted, remain accepting/incomplete and idempotently reconcile only
with the exact pinned peer after restart; never partially publish to a candidate."

- On the accepting side, the local consent and the session move happen first (`acceptRequest`), the
  notice second. If the notice is lost, the row stays accepted on this side only; nothing is
  published for the peer (we publish under the capability the **peer** issues us, which we do not
  have yet), and the peer is still "pending" on its side and publishes nothing.
- On the requesting side, promotion and the capability are two store writes (accept, then
  capability). A crash between them leaves an accepted row with an empty capability: chat works
  (the pair knock with the empty salt), presence and parking do not until the next session, when
  the peer's notice (sent at every session start, 3.3) fills it. Not a partial publication: an
  empty capability publishes nothing (`presenceInputsFast`, `reconcile` skip empty capabilities).
- After a restart on either side the next session with the exact peer re-sends the notice, so the
  state converges without any durable "accepting" state. There is no distributed atomic commit,
  as the plan says not to promise.

### 3.8 Versioning and compatibility

- The tag fixes version `0x01`. There is no capability negotiation and no feature bit.
- A build without the notice (before `a752d418`) receiving one logs `session.control.unknown` and
  drops it: the requester's row stays pending and the accepting side has no way to learn that. Both
  sides must run a build that has the notice. No released build predates it in the field: the
  CHANGELOG entry is UNRELEASED, there is no v0.7.0 tag, and every package is
  UNSIGNED-DEVELOPMENT-NOT-PRODUCTION, so there is no compatibility matrix to keep yet. The same
  holds for the store (5.1).
- A version 2, if ever needed, must use a new version byte (so this build drops it rather than
  misreading it) and must state whether v1 and v2 may coexist in one relationship. Question 6.

### 3.9 Log events (no key material in any of them)

`relationship.accept.sent` (session_id, result); `relationship.accept.received` (session_id,
saved); `relationship.accept.refused` (reason: malformed | request session | not stored | no pinned
contact); `relationship.capability.received` (session_id, saved); `session.control.unknown`
(session_id); `request.accepted`, `request.blocked`, `request.ignored`, `request.expired`
(session_id). The log denies by default: a field's value is written only when its key is in
`safeFieldKeys` (`App/RuntimeLog.hs`: reason, result, count, mode, ...), so `session_id` and
`saved` appear as `[redacted]` and a reader of the log sees the event, the reason and the result
but cannot tie an acceptance to a session (observation 6).

## 4. Identity store payload version 8

### 4.1 Envelope (unchanged since MVP-ID-02)

```
"UVSTORE1" (8) || envelopeVersion (1) = 1 || salt (32) || nonce (12) || ciphertext (n) || tag (16)
```

AES-256-GCM over the payload with additional authenticated data `magic || envelopeVersion`; the key
is `HKDF-SHA256(salt, passphrase, info = "UmbraVox_IdentityStore_v1", 32)` with a per-install
random salt and a fresh nonce per save (`Store.hs` `deriveStoreKey`, `writeStore`). A wrong
passphrase fails the tag (`StoreWrongPassphrase`). The file is at most 65536 bytes, written
atomically (temp file in the same directory, fsync, rename) with mode 0600 in a 0700 directory.
The envelope version did not move: the payload version is the first byte of the plaintext.

### 4.2 Payload layout (byte-exact, version 8)

```
payload  = 0x08 || bodyLen (4, BE) || body || zeros
body     = edSecret(32) || edPub(32) || xSecret(32) || xPub(32)
         || contactCount (2, BE) || contact*
         || dhtLen (1) [|| dhtSecret (32)]
         || settings
         || blockedCount (2, BE) || blocked*
         || cardTokenLen (1) [|| cardToken (16)]
```

- `bodyLen` is the body's length; the whole payload is padded with zero bytes to the next multiple
  of 4096 (or the largest that fits the file: 65467 bytes), so the file's length moves only in
  4 KiB steps (privacy review finding F7, 2026-12-17). `unpadBody` refuses any other padding
  length, a non-zero pad byte or a length out of bounds.
- The identity: both secret keys, both public keys; on decode the public keys are recomputed from
  the secrets (`generateIdentityKey`) and must equal the stored ones.
- `contact*`: at most 256, laid out as in 4.3.
- `dhtLen` is 0 or 32: the X25519 static secret of the user's DHT node, a separate random key
  (version 3). `settings` (version 5): `count(1)` then per entry `keyLen(1) || key ||
  valueLen(2, BE) || value`, keys strictly ascending, 1..32 characters `[a-z0-9._-]`, at most 32
  entries, values at most 512 bytes. `blocked*` (version 7): per entry `Ed25519 pub(32) ||
  X25519 pub(32)`, at most 256, no X25519 key twice. `cardToken` (version 7): the current contact
  card's token, 16 bytes, or absent. Nothing may follow.

### 4.3 Contact layout (byte-exact, version 8)

```
fingerprint (32) || Ed25519 pub (32) || X25519 pub (32)
|| nameLen (1) || name              printable ASCII, at most 64 bytes, sanitised
|| status (1)                       see 4.4
|| endpointCount (1) || endpoint*   at most 8: hostLen(1) || host || port(2, BE)
|| capLen (1) || capability         0 or 32 bytes: the capability the peer issued us (3.2)
|| relays                          count(1) || per relay: hostLen(1) || host || port(2, BE) || key(32); at most 4
|| cardTokenLen (1) || cardToken   0 or 16 bytes: the token of the card a pending contact came from
```

The fingerprint is `SHA-256("UmbraVox-Identity-v1" || Ed25519 pub || X25519 pub)`; on decode every
row's fingerprint is recomputed and compared (`contactsConsistent`), on write too
(`validateContact`). Before version 8 the status byte was the verified flag alone (0 or 1) and
there was no card token; versions 1 to 4 lacked later fields as listed in section 5.

### 4.4 The status byte

| Value | Decodes to | Encodable |
|---|---|---|
| 0 | pending, not verified | yes |
| 2 | accepted, not verified | yes |
| 3 | accepted, verified | yes |
| 1 (verified, pending) | malformed | **no** (`contactFlagsValid`: only an accepted contact can be verified) |
| 4..255 | malformed | no |

"Pending" means: imported from a card or an invitation, or requested by us, and not yet accepted
by both sides. "Accepted" means both consented: we accepted the peer's request, or the peer's
authenticated acceptance of our request arrived. Verification is the user's independent
out-of-band check of an **accepted** contact; it never implies, and is never implied by,
acceptance (`Identity/Relationship.hs`).

### 4.5 Bounds and invariants (all enforced on decode and on write)

| Bound | Value |
|---|---|
| file | 65536 bytes; payload 65467; padding step 4096 |
| contacts | 256 |
| endpoints per contact | 8; host 1..255 bytes, port 1..65535 |
| relays per contact | 4 (`invitationMaxRelays`), host-name characters only |
| capability | 0 or 32 bytes |
| card token | 0 or 16 bytes |
| display name | 0..64 bytes, printable ASCII after `sanitizeDisplayName` (no control characters: nothing can be smuggled into the terminal) |
| blocked identities | 256, no X25519 key twice |
| settings | 32 entries; key 1..32 characters; value 512 bytes |

Invariants: identity public keys equal the ones derived from the secrets; every fingerprint equals
the hash of its row's keys; no duplicate fingerprint (the store API refuses one: the fingerprint is
a hash of both keys, so the same fingerprint is the same key pair); verified implies accepted;
settings canonical; padding exact; no trailing bytes; a malformed anything refuses the whole store
(`StoreCorrupted`), never a partial read.

### 4.6 The store operations and their guards

All changes run under the store's lock (`isLock`) and write the whole file; on a failed write the
previous in-memory value is put back, so memory never differs from disk (`changeAndWrite`,
`replaceContacts`, `identityStoreBlock`, `identityStoreAcceptContact`,
`identityStoreMergeContact`).

| Operation | Guard | Effect on state |
|---|---|---|
| `identityStoreAddContact` | keys 32 bytes; fingerprint matches; not blocked (`StoreBlockedContact`); not a duplicate (`StoreDuplicateContact`); under 256 | adds the row as given (callers set the state) |
| `identityStoreAddPending` | the same, and the row is forced to pending and unverified | a card import, an invitation, a first use: **never** accepted by an import |
| `identityStoreAcceptContact` | validated; blocked checked under the lock | a pending row of the same identity is promoted in place: keeps its local name, endpoints and relays, drops its card token, unverified; a new identity is added accepted and unverified |
| `identityStoreMergeContact` (a signed invitation for a known identity, WF-02) | validated; blocked | refreshes endpoints, capability (if the invitation carries one) and relays only: state, verification, local name and card token are never changed by it; a new identity is added pending |
| `identityStoreMarkVerified` | an accepted row for `True` (`StoreNotAccepted` otherwise); removing the mark is always allowed | the verified flag |
| `identityStoreSetContactCapability` | 32 bytes; an **accepted** row (`StoreNotAccepted`) | the stored capability (the slot the peer issued us) |
| `identityStoreSetContactRelays` | validated | the relays a contact waits at |
| `identityStoreRemoveContact` | the row exists | the row, with its capability: we stop publishing under it, parking for it and admitting its knock |
| `identityStoreBlock` | valid keys; under 256 blocked | the key joins the blocked list **and** its row, pending or accepted, is removed in the same write: a block revokes the local relationship and its capability; re-adding needs an unblock and a fresh request |
| `identityStoreUnblock` | — | removes the key from the list; restores no trust, state or capability |
| `identityStoreSetCardToken` | 0 or 16 bytes | the current card's token; a new token ends the old card (its knock no longer matches) |
| `identityStoreReplaceIdentity` (Reset) | a new identity key | replaces the identity; **keeps contacts, their state and capabilities, the blocked list, settings, DHT secret and card token** (question 11) |
| `writeStore` | always `encodeStorePayloadV8` | every save writes version 8 |

### 4.7 The authorization points (what "accepted only" means in code)

| Path | Reads | Consequence for a pending row |
|---|---|---|
| knock entries of the responder (`KnockKeys.hs` `contactKnockEntries`) | accepted contacts | its knock does not match: it is refused like a stranger (it can only arrive as a card request) |
| inbound admission (`Listener.hs` `inboundDecision`, `isStoredContact`) | accepted contacts; blocked list first | not a contact: with requests set to card it is a request **only** with our card's knock; otherwise refused before a byte is sent |
| presence publication (`RuntimeNetwork.hs` `presenceInputsFast`) | accepted contacts with a capability | publishes nothing under any capability it holds |
| presence lookup (`connectToContact` → `resolveContactHints`; `dialCard` uses the card reach record instead) | accepted contacts | a pending row is never looked up as a contact |
| relay parking (`RuntimeRelay.hs` `reconcile`) | accepted contacts with a capability | parks nothing |
| relay notice (`Session.hs` `sendRelayNotice`, `receiveRelayNotice`) | accepted to send and to take | nothing is sent for it; a notice from it is refused (`relay.notice.refused reason=contact not accepted`) |
| acceptance notice (section 3) | accepted to send; pending to be promoted | — |
| verification (`identityStoreMarkVerified`) | accepted | `StoreNotAccepted` |
| the contact path of a dial (`connectToContact`) | accepted | a pending row sends its card request again instead |
| session marking and files | `scVerified` of the pinned contact (`App/SessionTrust.hs`) | every session whose pinned peer is not verified is marked `[?]` in the session list, pending or accepted; files go only to verified contacts |

### 4.8 Concurrency and failure atomicity

One lock (`isLock`) is held across every change and its write. A change is applied in memory,
written, and rolled back in memory if the write fails. Two relationship steps are two writes by
design (accept, then capability: 3.7). A reader outside the lock (`identityStoreContacts`) sees
either the old or the new list. The in-memory contact list of the app is re-read from the store
after each change (`syncContactsFromStore`), so the two never disagree about a state.

## 5. Migration and version plan

### 5.1 Payload versions and how version 8 opens each

| Version | Added | Opens in a version 8 build as |
|---|---|---|
| 1 | identity, contacts | contacts **pending**, no capability, no relays |
| 2 | per-contact capability | as 1; the capability is **dropped** at decode (`migratedCapability`) |
| 3 | DHT node secret | kept |
| 4 | per-contact relays | kept |
| 5 | settings block | kept, validated |
| 6 | padding | padding checked exactly |
| 7 | blocked list, the store's own card token | kept; a **verified** contact becomes accepted and verified, every other contact pending; no per-contact card token |
| 8 | status flags, per-contact card token | as stored |

Rules, from the module header and FINISH-PRODUCTION-MVP.md section 8:

- **Verified becomes accepted and verified.** In every earlier payload version the bit was set by
  one writer only: the explicit Verify command (`RuntimeCommand.hs` `verifyContactByFingerprint`:
  the user re-enters the full fingerprint compared out of band → `markPersistentContactVerified`
  → `identityStoreMarkVerified`). Checked with `git grep` at the store's first commit `83a7bc59`
  (2026-12-04), the plan's source baseline `adf73048`, `a752d418` and `3bb7d77f`: that is the only
  writer of a true flag, and every constructor of a row (invitation, card, first use, request,
  decoy) sets `scVerified = False`. No application release contains the store: the latest release
  tag, v0.6.3 (2026-05-26), predates it. In the earlier model a verified contact was the one the
  user chatted with, so the user's verification was the explicit consent to that identity; the
  migration keeps that consent and the pin. Question 10 asks the reviewers to confirm the reading.
- **Everything else becomes pending, never accepted.** A card import, a typed-address first use, a
  legacy Glare stranger or an unverified row of any earlier build is not promoted by an upgrade;
  the user re-sends or re-accepts the request. (In the old layouts the status byte is read
  leniently: 1 is verified, any other value is pending, the restrictive reading; the old encoders
  wrote only 0 or 1. In version 8 the same bytes are malformed, 4.4.)
- **Every capability of an older store is dropped.** It was set one-sidedly by an invitation import
  before any mutual acceptance (finding WF-03); nothing is published or parked under it. The
  capability is exchanged again by the acceptance notice at the next session; until then the
  contact is reached by its addresses (the pair knock with the empty salt still names it).
- **Settings:** the privacy stop an earlier build stored under `reach` is read once and written as
  the two settings (MVP-S08, `App/Switches.hs` `migrateReach`); a migration never turns a
  discovery switch on. Other settings keep their meaning.
- **No downgrade write:** every save writes version 8, so a binary that predates the relationship
  state cannot open the store, and so cannot read a pending contact as trusted (COMPAT-01). An
  older binary meets the byte `0x08` as an unknown payload version and refuses the store
  (`StoreCorrupted "malformed payload"`, see section 9, observation 3); it writes nothing.
- **Rollback limitation:** a store written by this build cannot be opened by a build before
  `a752d418`; a downgrade needs a copy of the pre-upgrade file. The migration is computed at
  unlock and written at the first save: a version 7 file that is only read stays a version 7 file.
- **Fail safe:** a truncated, corrupt, oversized or otherwise invalid store is refused
  (`StoreCorrupted`, `StoreTooLarge`), never reset, never re-created over; a wrong passphrase
  changes nothing (threat rows A02b, A63). Migration fixtures are synthetic (identity-store suite).

### 5.2 What the reviewers are asked about versions

- Whether the envelope version should carry the payload generation (today `UVSTORE1` + 1 for every
  payload version), so that an old binary can say "unsupported" rather than "malformed" and a
  future reader can tell what it may write back (question 14).
- Whether status byte values 1 and 4..255 should stay malformed (they are) and whether a future
  version 9 should reserve them (question 12).

## 6. Standards mapping

| Construction | Primitive | Standard | Runtime code and assurance (doc/VERIFIED-C.md section 1) |
|---|---|---|---|
| fingerprint | SHA-256 | FIPS 180-4 | ours: extracted `Impl_SHA256_Api.c` (Low* proved equal to the spec; independent review open) |
| capability | HKDF-SHA256 (extract with empty salt, expand with info) | RFC 5869 | HACL* `Hacl_HKDF.c` with HACL*'s SHA-2 (third-party verified C, interim under D06-C) |
| store key | HKDF-SHA256 | RFC 5869 | as above |
| store, presence record | AES-256-GCM | NIST SP 800-38D | ours: extracted `Impl_AES256GCM_Api.c` (T09; one code path, no AES-NI) |
| knock, handshake MACs | HMAC-SHA256 | RFC 2104 | HACL* `Hacl_HMAC.c` |
| identity binding, card, invitation, slot and inner signatures | Ed25519 | RFC 8032 | HACL* `Hacl_Ed25519.c` via `bridge_ed25519.c` (small-order refusal) |
| knock and relay keys, DHT node | X25519 | RFC 7748 | HACL* `Hacl_Curve25519_51.c` |
| session | PQXDH hybrid establishment + Double Ratchet (AES-256-GCM, SHA-256, HKDF, X25519, Ed25519, ML-KEM-768) | Signal specifications; FIPS 203 for ML-KEM | D08-A: reviewed hybrid, retained; mlkem-native for ML-KEM-768 (T13) |
| control payload framing, the tags `UVSS`/`UVRL`/`UVRA`, the store layout, the status byte | none | own design, no standard | this record |

No new primitive, derivation or label was introduced by these two values: the notice reuses the
invitation capability derivation; the store changed layout, not cryptography. Constant time of
the extracted C is not proved (TODO M36D.CT); the HACL* code is secret-independent as verified by
its authors. Domain separation: every derivation above carries its own label
(`UmbraVox-Identity-v1`, `UmbraVox_InvitationCapability_v1`, `UmbraVox_IdentityStore_v1`,
`UmbraVOX-knock-key-v1`, `UmbraVOX-knock-v1`, `UmbraVox_PresenceSlot_v2`,
`UmbraVox-DHT-PresenceSlot-v2`, `UmbraVox_PresenceInner_v2`, `UmbraVox_RelayRid_v1`), so a key of
one use is never a key of another.

## 7. Threat model and test evidence

### 7.1 Threat-model rows

| Row | Threat | Mitigation as built | Status in the threat model |
|---|---|---|---|
| [A59](MVP-00-THREAT-MODEL.md) | a stored but not accepted identity treated as a contact (knocks, inbound acceptance, presence under a legacy capability, relay parking; WF-03/WF-04) | store v8 relationship state; every path in 4.7 reads accepted contacts only; v1–7 migrate verified → accepted, others → pending | built and tested 2026-12-18; **T01 review of store v8 and the migration open**; independent review open (owner) |
| [A60](MVP-00-THREAT-MODEL.md) | a forged or replayed acceptance notice promotes a pending row or installs an attacker's capability | 3.4 and 3.6 | built 2026-12-18; **new wire value open for T01/T03 review before wire freeze**; the blocked-identity case is covered by the store, not by a network test |
| A47 | rollback of the store file | unchanged by v8; note that a rolled-back acceptance is re-asserted by the peer's notice at the next session (3.3), while a rolled-back **block** is not (an outside copy can put a blocked key back) | as recorded (none in the MVP) |

### 7.2 Tests (positive and negative), by suite

| Suite | Test | Asserts |
|---|---|---|
| `identity-pin` | `testAcceptNotice` | 38 bytes round trip; capabilities of 31 and 33 bytes not encodable; 37 bytes, a trailing byte, the tag alone and a shifted copy refused; not a relay notice, not a session start |
| `hardening-tcp` | `testCardRequestAccepted` | a card holder is a request, not in the session list; the dialler's row is PENDING with the card's 16-byte token, the session marked `[?]`, no file to it, a pending contact cannot be verified; at most 8 held messages; accepting gives a session, an UNVERIFIED contact in the store and in memory, nothing pending; **both sides accepted, each holding the other's 32-byte capability, neither verified**; Verify works afterwards and the `[?]` mark is gone |
| `hardening-tcp` | `testAcceptNoticeOnRequestIgnored` | a notice sent on a session that is still an incoming request (even when the sender's own row is accepted, even when the receiver holds the sender pending): the row stays pending, the request stays open, no capability; the receiver's own answer then accepts |
| `hardening-tcp` | `testPendingRowNotAContact` | a pending row is refused inbound like a stranger; accepted, the same peer connects |
| `hardening-tcp` | `testPendingRowPublishesNothing` | a pending row holding a capability publishes nothing; accepted, it publishes under that capability |
| `hardening-tcp` | `testRequestBlocked`, `testCardRequestInTwilight`, `testTrustOnFirstUse`, `testKeyChangeRefused` | block closes the request and refuses the key when it comes again with the card; a card request only with our card's knock; no typed-address first use; another key at a pinned address never answers |
| `identity-store` | `testRelationshipPayload` | version 8 round trip keeps state, verification and card token; a verified-but-pending contact is not encodable; status bytes 1 and 4 refused, 2 accepted |
| `identity-store` | `testRelationshipMigration` | version 7: unverified → pending, verified → accepted and verified, legacy capabilities dropped |
| `identity-store` | `testRelationshipStore` | pending rows: none accepted, verify and capability refused (`StoreNotAccepted`); accept promotes in place, keeps the local name, unverified, no token; an invitation refresh keeps state, verification, name and capability (WF-02); block removes the row and a blocked identity cannot be accepted or added; accepted and verified state survives an unlock |
| `identity-store` | `testPayloadVersions`, `testPaddedPayload`, `testBlockedPayload`, `testBlockedFile`, `testPaddedFile` | versions 1–7 open; padding and extras exact; wrong counts and trailing bytes refused |
| `identity-store` | `testTamper`, `testTruncated`, `testOversize`, `testWrongPassphrase` | the envelope fails closed |

### 7.3 What ran for this record

On commit `3bb7d77f` plus this documentation, in the lane B VM (2 cores, 8192 MB, after
`vmwait.sh`): `UMBRAVOX_VM_MEM_MB=8192 UMBRAVOX_VM_CORES=2 ./uv exec -- bash scripts/dev/suites.sh
identity-pin identity-store hardening-tcp` — in-VM status 0, `VM_RESULT=PASS`; `identity-pin`
rc=0 (37 PASS, 0 FAIL), `identity-store` rc=0 (65 PASS, 0 FAIL), `hardening-tcp` rc=0 (98 s, 70
PASS, 0 FAIL), each "All tests passed."; the test build's log has no error or warning line
(`grep -nE "error:|Failed to build|Not in scope|Couldn't match|implicit declaration|undefined
reference|warning: \["` matches nothing). Logs: `build/test-tmp/goose/b6-suites.log` (console),
`b6-suite-identity-pin.log`, `b6-suite-identity-store.log`, `b6-suite-hardening-tcp.log`,
`b6-vm-exec.log` (local, not committed). Not run (no source changed): `./uv build`, `./uv test`,
`./uv test secure-mvp-strict`, `./uv check` (the driver's full gates); the installed UAT runs.

### 7.4 Not covered by a test today (for the reviewers and the test plan)

- A malformed notice on the network (any length but 38, or a wrong tag with the `0xFF` prefix):
  covered at the codec (`testAcceptNotice`) and by the receive loop's dispatch order, not by a
  session test asserting `relationship.accept.refused reason=malformed`.
- A notice on a pinned session whose row was removed, or a session without a pinned identity:
  `not stored` and `no pinned contact` are not asserted by a network test.
- A blocked identity as the sender of a notice: the store's `StoreBlockedContact` is tested
  (`testRelationshipStore`), the network path is not (A60 says so). In practice a blocked key has no
  row (block removes it), so the notice would meet `not stored` first.
- The same notice twice in one session (idempotence on an accepted row) and the capability
  replacement branch (`scCapability c /= cap`) have no dedicated test; `testCardRequestAccepted`
  covers the first arrival only.
- Reconciliation after an interruption (3.7): the notice sent at a later session start is
  exercised implicitly by every accepted-contact session, not by a test that drops the first notice.
- An older binary opening a version 8 store (section 9, observation 3): by inspection only.
- Installed-package runs of the above (UAT-05, UAT-07, UAT-08, UAT-11, UAT-24 on the exact
  `dist/` bytes): open (the driver's/owner's).

## 8. Questions for the reviewers

Each question names the fact it rests on. "Accept" means: the value may be frozen as built.

**T01 — protocol suite, transcript and encoding**

1. *Encoding.* Is `0xFF || "UVRA" || version(1) || capability(32)` with a fixed length of 38 an
   acceptable canonical encoding for the acceptance notice, in the family `UVSS`/`UVRL` (tag =
   four ASCII letters plus a version byte, no length field, no type registry)? The alternative
   before freeze would be a typed, length-prefixed record (type, version, fields) shared by all
   control payloads; after freeze every later payload must fit the family as it is.
2. *Binding by session instead of by fields.* The notice carries no attempt identifier, epoch,
   nonce, role or signature (3.6). The session is authenticated by handshake v3 and the ratchet,
   and the row is chosen by the session's pinned fingerprint. Is that sufficient for the plan's
   "reject substitution, reflection, cross-contact replay, downgrade and mixed epochs", or is a
   relationship-attempt identifier or a generation required in the payload?
3. *Reconciliation rule.* A notice at every session start of an accepted contact, and on accept
   (3.3). It makes the state converge after any interruption without a durable "accepting" state
   (3.7), at the price of a 38-byte frame per session and of a receiver that takes a repeated
   assertion as true. Accept, or should the notice be sent once and reconciled by an explicit query?
4. *Two writes on the requesting side.* Accept (row) and capability (field) are separate saves
   (3.7); between them the row is accepted with an empty capability: chat yes, presence and parking
   no, until the next session's notice. Accept, or must they be one write (a combined store
   operation)?
5. *Rows for the user's own identity.* `validateContact` and `identityStoreAddContact` do not
   compare a row's fingerprint with the store's own identity, so a user who imports their own
   card gets a pending row for themselves, and connecting to it dials their own address with
   their own card; by the code paths (not run) the listener answers its own card's knock and
   shows a request from the user's own identity. No notice can act on a self row (3.6), and the
   reset (question 11) changes the identity under such a row. Should the store refuse a self row
   as an invariant? A code change, to make before the freeze or never.
6. *Versioning.* No negotiation; an unknown version is dropped and logged; both peers need a build
   with the notice (3.8). Acceptable while nothing is released? What must a version 2 guarantee?
7. *Names and labels.* The derivation is `UmbraVox_InvitationCapability_v1` although the capability
   now arrives by acceptance, not by invitation (3.2). Renaming the label changes every capability
   and is free only before any store ships; keeping it keeps one derivation for both carriers.
   Which, before freeze? Likewise `StoredContact.scCapability`: its comment still reads "granted to
   this contact by our invitation … or received in theirs" while the code's convention is one
   direction stored (the peer's to us) and one derived (3.2).
8. *Key reuse.* The capability's HKDF takes the issuer's Ed25519 **seed** as IKM (as invitations
   have since version 2). Acceptable key separation from Ed25519 signing (extract is an HMAC with
   an empty salt, then a labelled expand), or should the issuer hash its seed under a label first?
   This would be a new derivation and is therefore a change, not a confirmation.
9. *Direction convention.* One stored capability (the peer's to us) and one derived (ours to the
   peer), never two in one field (3.2). Does this resolve the plan's "a single ambiguous
   scCapability cannot encode both directions safely", and should the field be renamed (for
   example `scIssuedCapability`) before the format is frozen? A rename is a code change only: the
   stored bytes do not change.

**Store v8 — format and migration (T01; T03 for the stored capability)**

10. *The migration's trust reading.* "Verified → accepted and verified" (5.1) rests on the fact that
    the bit had one writer, the explicit Verify command, at the source baseline. Confirm from the
    history you trust that no earlier build set it automatically, and that a user's verification
    of a contact was the consent to chat with it in that model. If either fails, the migration
    must hold verified rows as candidates (pending) instead.
11. *Reset keeps the relationships.* `identityStoreReplaceIdentity` keeps every row accepted with
    its capability (4.6). After a reset our fingerprint changes: the peer's row is pinned to our
    old keys and refuses our new ones, the knock salt it expects is the capability its **old**
    peer held, so no accepted contact is reachable until a new request; and our rows say
    "accepted" for relationships whose other consent was given to another identity. Should a
    reset make every row pending (and drop the capabilities), as the bilateral-consent rule
    (plan section 4) suggests? Not changed here; a decision for the owner after your advice.
12. *Status byte.* Values 0, 2, 3 valid; 1 and 4..255 malformed; verified implies accepted (4.4).
    Accept? Should a version 9 reserve values, or add an explicit "removed/revoked" state?
13. *Card token in the store.* A pending row keeps the 16-byte token of the card it came from so
    the request can be sent again; it is dropped at acceptance (4.3, 4.6). Data minimisation and
    lifetime acceptable? A new card by the peer ends the old token's use (the knock no longer
    matches); the stale token then stays in the pending row until the row goes.
14. *Envelope version.* `UVSTORE1` and envelope version 1 for every payload version 1..8 (5.2).
    Keep (the payload version is authenticated inside), or move the envelope version with the
    payload generation so that an old binary says "unsupported" and not "malformed"?
15. *Settings and extras in the same payload.* Unchanged by v8; listed because the reviewers freeze
    the payload as a whole: settings block (version 5), blocked list and card token (version 7).

**T03 — DHT identity, namespace, privacy, record format**

16. *One capability, three domains.* The same 32 bytes root the presence slot (per-epoch PRF and
    keys), the relay rendezvous id and the salted knock key, separated only by their labels
    (3.2, 6). Accept the cross-use, or derive a sub-key per domain first
    (`HKDF(cap, "presence" | "relay" | "knock")`)? A change of every derivation; before freeze only.
17. *Lifetime and rotation.* The capability is constant for a relationship; only what is derived
    from it rotates (presence epoch 1 h, relay epoch), and it is re-issued at every session start.
    The T04 analysis (requirement 3) wanted tokens "rotated per epoch, bound to one relay": the
    slot keys and the relay id satisfy it; the capability itself does not rotate. Is a
    relationship-level rotation needed before "DHT publication" (what T03 blocks), given that the
    capability is known to two parties and travels only inside their sessions?
18. *Authenticated ownership.* A presence record is accepted only if it opens under the slot
    derived from the capability, is fresh, and its inner signature verifies under the contact's
    pinned Ed25519 key (`Presence.hs` `openPresence`, `PresenceSync.hs`); a storer can only deny
    service. The card reach record (A5) is the public variant with the card token as IKM
    (`UmbraVOX-card-reach-v1`, section 10). Is the ownership binding of the private slot as built
    what T03's "invitation-scoped opaque lookup and authenticated ownership" means, so that the
    capability's exchange by the notice can be frozen with it?
19. *Privacy of the exchange.* The capability never appears outside a ratchet-encrypted frame or
    the encrypted store; a relay or DHT node sees per-epoch keys only. Residual: whoever holds
    the capability (the two contacts, or an attacker who recorded a compromised session's keys
    and the frame) can compute every later slot of that direction; there is no post-compromise
    rotation of the capability (question 17). Record as a residual, or require rotation?

## 9. Observations made while preparing this record

Nothing below was changed in source by this package (no code); they are for the lead, lane A and
the reviewers.

1. `doc/recovery/SESSION-CONTROL.md` listed two control payloads and said a relay notice is
   accepted from a session "pinned to a verified contact". The acceptance notice was missing and
   the rule is "accepted" since store v8. **Corrected in this package** (documentation).
2. `Identity/Store.hs`: the comment of `scCapability` describes the invitation-era semantics
   (question 7); `decodeStorePayloadV7` decodes every version although named for 7. Comment and
   name only; for the next change of that module (lane A or the owner's decision on question 7).
3. An older binary opening a version 8 store gets `StoreCorrupted "malformed payload"`, not
   `StoreUnsupportedVersion`, because the envelope version did not move (question 14). It writes
   nothing: the fail-closed property holds; the error's name does not say why.
4. `doc/recovery/CONTACT-CARD.md` sections 4 and 6 still say an accepted requester "becomes an
   unverified contact" and a card's identity is "stored as an unverified contact pinned to the
   card's keys": before store v8 that was the wording; since v8 the row is **pending** with the
   card's token until the acceptance notice. The file is lane A's (A5); not edited here.
5. Threat row A60 should gain, when the reviewers answer, the two not-yet-tested branches of 7.4
   as explicit open items (the threat model is lane A's; the lines are in attic/doc/recovery/HANDOFF-LANE-B.md).
6. The relationship events log `session_id` and `saved`, whose keys are not in the log's safe
   list, so both are written as `[redacted]` (3.9): the log cannot tie an acceptance to a session
   or say whether the store write succeeded. For the lead to decide (add the keys to the safe
   list, or drop the fields); no security effect either way.

## 10. Register: the other T01/T03 values open before a wire freeze

Listed so that the reviewers see every open value in one place; each is documented where it is
built and is not part of this record's two values.

| Value | Where | Note |
|---|---|---|
| settings keys `requests` (0 none, 1 card), `relay_only` (0 off, 1 on), `dht`, `lan` (0/1), `path` (0 direct first, 1 direct only), `relays` (text list); `reach` (codes 1–5) read once for the migration | `src/UmbraVox/App/Switches.hs` | MVP-S08; no protocol wire value changed; log event `settings.privacy`; chat API `GetStatus` fields `requests`, `relayOnly` |
| card reach label `UmbraVOX-card-reach-v1`: `cap = HKDF-SHA256(salt = X_owner, IKM = card token, info = label, 32)`, used as a presence v2 capability | `src/UmbraVox/Network/CardReach.hs`, CONTACT-CARD.md section 3 | A5 part 1 (2026-12-19); a holder shares the slot's signing key; the reader refuses any record but the owner's at the pin |
| contact card `UVCARD` version 1 at `3bb7d77f`, version 2 in the code since (2026-12-24; version 1 is refused), the card knock `UmbraVOX-card-knock-v1` | `src/UmbraVox/Identity/Card.hs`, `src/UmbraVox/Protocol/Knock.hs` | CONTACT-CARD.md |
| handshake version 3 (knock `UmbraVOX-knock-key-v1`, `UmbraVOX-knock-v1`, transcript v3, identity binding `UmbraVOX-identity-binding-v1`, P7 labels, bundle version 3) | `src/UmbraVox/Protocol/Handshake.hs`, `Knock.hs` | HANDSHAKE-V3.md |
| session start `UVSS`, relay notice `UVRL`; name notice `UVDN` (2026-12-25, L22-22) | `src/UmbraVox/Protocol/ControlPayload.hs` | SESSION-CONTROL.md |
| presence v2 slots and records | `src/UmbraVox/Network/DHT/Presence.hs` | PRESENCE-V2.md |
| relay rid `UmbraVox_RelayRid_v1`, relay protocol | `src/UmbraVox/Network/LiveRelay/*` | LIVE-RELAY.md, T04-RELAY-OPTIONS.md |
| package records `BUILD-INFO.json`, the `provenance` record of `stage.json`/`BUILD-MANIFEST.json`, `sbom.cdx.json`, `BUNDLED-LIBRARIES.txt` | `tools/pkg/dist` (B5, 2026-12-19) | stored formats of the package, not of the app; open per attic/doc/recovery/HANDOFF-LANE-B.md |

## 11. Record

- Tree: `3bb7d77f` (lane-b) + this record, the SESSION-CONTROL.md correction and
  attic/doc/recovery/HANDOFF-LANE-B.md; nothing committed by lane B (the brief forbids it).
- Read for this record: the modules named above; `doc/recovery/FINISH-PRODUCTION-MVP.md`,
  `OWNER-DECISIONS.md` (T01, T03, MVP-S04..S06), `HANDSHAKE-V3.md`, `CONTACT-CARD.md`,
  `SESSION-CONTROL.md`, `PRESENCE-V2.md`, `MVP-00-THREAT-MODEL.md` (A47, A59, A60),
  `attic/doc/recovery/MVP-IMPLEMENTATION-STATUS.md`, `doc/VERIFIED-C.md`; commit `a752d418` (message and diff).
- Run: section 7.3.
- Not done here, by design: the independent review (owner item), the owner's T01/T03 decision,
  any change to a wire or stored value.
