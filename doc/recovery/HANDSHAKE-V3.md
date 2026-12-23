# Chat handshake version 3: knock, hidden identities, P2, P7

> **Owner amendment 2026-12-18 — MVP-S01–S12 and MVP-BUILD-01:** The first production MVP is Linux x86-64 terminal, live one-to-one text, locally generated identity, accepted/pinned contacts with separate optional independent verification, unified signed card/QR/link and explicit requests, reciprocal discovery, opt-in LAN/DHT, automatic permitted direct/relay, simple settings, replaceable signed bootstrap and no central registry. Normal product builds must generate validated distributables for every supported target in repository-root `dist/`, without automatically publishing. The later decisions supersede conflicting earlier first-MVP UX/authorization instructions; D06-C, prior technical/assurance rules, deferred scope and all original charter goals remain.  [Binding execution plan](FINISH-PRODUCTION-MVP.md). Existing technical/historical content below is retained; it is not evidence of new implementation.

Status: DESIGN, owner decisions 2026-12-17 (F1, P2, P7) and 2026-12-18
(option A, "A, build now. R1-R8 and A1-A8"). Implementation: review-fix
list F (doc/TODO.txt). The analysis this design answers is recorded in
OWNER-DECISIONS.md "Knock key (DECIDED 2026-12-18)". It is the
project's own analysis, not the independent review (WP-15), which stays
open.

## 1. What changes and why

Version 2 (today): the responder speaks first and sends its prekey bundle
in the clear, so anyone who connects, and every relay, learns the
responder's identity keys and its IP address (finding F1). The
initiator's X25519 identity key travels wrapped; its Ed25519 key is never
sent (the responder cannot show an unknown peer's full fingerprint, P2).
The prekey signatures carry no domain label (P7).

Version 3:

- The initiator speaks first. Its first message carries a **knock**: a
  MAC under a key only the two contacts can compute (or, since
  2026-12-18, the key of the responder's current contact card,
  CONTACT-CARD.md). Unless the stop is Daylight or Glare, a responder that finds no matching knock closes the
  connection without sending a byte.
- The responder's bundle travels encrypted under the ephemeral-ephemeral
  key: no observer and no relay reads it; a stranger never gets it
  outside Daylight and Glare.
- The initiator's identity (both keys) travels encrypted, with a binding
  certificate (P2).
- Every signature carries a domain label (P7).
- PQXDH (X25519 + ML-KEM-768), the transcript-bound key confirmation and
  the Double Ratchet start are unchanged.

## 2. Knock key (option A, A-4, R4, R6, R7)

For a contact with X25519 identity key `X_c`, with our secret `x`:

```
dh       = X25519(x, X_c)                      -- all-zero: no key (R6)
K(salt)  = HKDF-SHA256(salt, dh,
             "UmbraVOX-knock-key-v1" || min(X_self, X_c) || max(X_self, X_c), 32)
```

`dh` is used only through this HKDF (R4, A-5). Salts (A-4, the
capability mixed in so a recorded knock is not linkable from public keys
alone):

- the initiator uses the capability the responder issued to it (stored
  as the responder's `scCapability`, 32 bytes) when it has one, otherwise
  the empty salt;
- the responder accepts the empty salt and the capability it issued to
  that contact (`deriveInvitationCapability ourSeed fp_c`).

So at most two keys per contact. They are computed once per contact and
cached for the run; the cache follows the contact list on every use
(a removed contact is never scanned and its keys are dropped) and is
never logged (R7).

## 3. Messages

All messages are length-prefixed frames (as today).

**msg1, initiator to responder (69 bytes):**

```
0x03 || minute (4, big-endian, floor(unix time / 60)) || e_I (32) || knock (32)
knock = HMAC-SHA256(K, "UmbraVOX-knock-v1" || X_I || X_R || minute || e_I)    (R1)
```

`X_I || X_R` in that order makes the knock directional: a knock Bob sent
to Alice never matches at Bob (A-1). An initiator without a target (a
typed address, no contact) sends 32 random bytes.

A request to a nearby user (A8, L22-05; for T01/T03 review) knocks with the
random 32-byte ID the responder announces while Find Nearby runs:

```
K_n   = HKDF-SHA256(salt = ID, ikm = ID, info = "UmbraVOX-nearby-knock-v1", 32)
knock = HMAC-SHA256(K_n, "UmbraVOX-knock-v1" || ID || minute || e_I)
```

It proves only that the sender saw the ID. It is answered only during the
10-minute switch, from a local source, within the limits of threat A90.

**Responder, on msg1:**

1. Strict parse (69 bytes, version 3); else close silently.
2. Time (R2, A-2): `|minute - now| <= 10` and `minute >= start minute of
   this process`. The second rule refuses every knock captured before a
   restart; an initiator whose clock is behind waits at most its skew.
3. Scan (R5, A-6): the expected knock for every key of every contact,
   each compared with `constantEq`, no early exit; then the first match.
   Constant work in the number of contacts, not proved constant time.
4. Replay (R3): a matched `e_I` seen before is no match. The cache keeps
   the `e_I` of matched knocks for the accepted window (21 minutes) and
   at most 4096 of them; full after pruning means no match (refused, and
   logged without key material).
5. Policy: unless the stop is Daylight or Glare, no match closes the connection
   without sending anything (and nothing expensive ran: no prekey, no
   ML-KEM).

**msg2, responder to initiator:**

```
e_R (32) || AEAD(k2, nonce 0, aad = h1, bundle)
h1      = SHA-256("UmbraVOX-handshake-v3" || msg1)
k2 || k3 = HKDF-SHA256(h1, X25519(e_R, e_I), "UmbraVOX-hs3-keys", 64)
```

AEAD is ChaCha20-Poly1305 (the Noise transport's). The bundle is version
3 (section 5). A pinned initiator checks the bundle's fingerprint before
it sends anything else; a mismatch closes.

**msg3, initiator to responder:**

```
AEAD(k3, nonce 0, aad = h2, X_I || Ed_I || cert_I (64) || EK (32) || ctLen (4) || ct)
h2     = SHA-256(h1 || msg2)
cert_I = Ed25519-Sign(ed_I, "UmbraVOX-identity-binding-v1" || Ed_I || X_I)   (P2)
```

The version 2 identity wrap (`deriveIKWrapKey`) is gone: msg3 is
encrypted as a whole.

**Responder, on msg3:** decrypt; verify `cert_I`; when a knock matched
contact `c`, require `X_I == X_c` and `Ed_I == Ed_c` (a contact cannot
knock as itself and then claim another identity); the stop's trust check
on `X_I` (as today); PQXDH respond.

**Key confirmation:** as version 2, with the transcript

```
SHA-256("UmbraVOX-handshake-transcript-v3" || msg1 || len(msg2) || msg2 || msg3 plaintext)
```

then the two HMACs (initiator first). The session keys are the PQXDH
secret's, as today.

## 4. Who learns what

| Party | Learns |
|---|---|
| Passive observer, relay | Random-looking bytes; nothing linkable between connections |
| Stranger who connects (not Daylight) | That a TCP port is open; no byte back |
| Stranger in Daylight or Glare (every build since 2026-12-18) | The responder's bundle (identity) |
| Holder of the responder's current contact card, in Twilight (CONTACT-CARD.md) | The bundle; the handshake completes and the holder is identified |
| A contact | What a contact knows today |
| Someone with a captured knock | Nothing after the responder saw it (cache) or after a restart (start minute); before that, inside the window, a reply it cannot read |

## 5. P7: labels in prekey signatures; bundle version 3

```
SPK signature:    Ed25519-Sign(ed, "UmbraVOX-spk-v1"   || Ed || SPK)
PQ key signature: Ed25519-Sign(ed, "UmbraVOX-pqkey-v1" || Ed || PQ key)
```

The PQ signature also binds the identity key (it signed the key alone).
Bundle version 3: the layout of version 2 with these signatures (version 4,
2026-12-23: the same layout; marks a client that pads its payloads, L22-10). The
Signal bridge does not use these functions.

## 6. Residual risks (recorded in the threat model)

- A-2: inside the window, a captured knock replayed to another address
  before the responder sees the original gets a reply (unreadable); this
  confirms the responder's address to whoever captured it.
- A-3: anyone who later learns either identity secret (and the
  capability, where one is mixed in) can link recorded knocks to the
  pair. Only stateful, changing knock keys remove this (post-MVP).
- A-4: a quantum adversary who knows both identity public keys can link
  recorded knocks made with the empty salt; with the capability salt it
  also needs the capability.
- A-8: a removed contact gets silence (not distinguishable from offline).

## 7. Tests (R8)

`knock` suite: directional (reflection refused), replay refused, a
window or pre-restart minute refused, removed contact refused, low-order
key gives no key, capability salt and empty salt both accepted, a
stranger gets zero bytes, the construction against the pure-Haskell
HKDF/HMAC/X25519 references (different code). Handshake suites: version
3 round trip, pinned mismatch closes before msg3, contact identity
mismatch refused, certificate forgery refused, labels (a version 2
signature refused).

## 8. Implementation (2026-12-18)

| Part | Where |
|------|-------|
| Knock message, pair key, knock, window, replay cache, scan, per-process state | `src/UmbraVox/Protocol/Knock.hs` |
| Version 3 messages, `KnockPolicy`, `KnockTarget`, P2 certificate, transcript | `src/UmbraVox/Protocol/Handshake.hs` (`handshakeInitiatorTo`, `handshakeResponderWith`; `handshakeResponderOpen` requires no knock and is for tests) |
| P7 labels | `spkSignedMessage` (X3DH), `pqKeySignedMessage` (PQXDH); signer and verifiers use the same function |
| Keys of the store's contacts, cached and pruned | `src/UmbraVox/App/KnockKeys.hs`, `cfgKnock` |
| Listener | knock required unless the stop is Daylight or Glare (Twilight also takes the current card's knock, CONTACT-CARD.md); a failed handshake now closes the connection (it was left open) |
| Relay accept | only the knock of the contact whose slot it is, in every stop |
| Relay join, contact dial | the contact's `KnockTarget` from the store (salt: the capability it issued to us, else empty) |

Consequences:

- A typed address (Connect to address, group peers) that is an endpoint
  of exactly one stored contact (host, and port when one is typed) knocks
  as that contact and is pinned to it (`knockTargetAt`). Any other typed
  address sends a random knock and reaches only a peer in Daylight; the
  initiator then reports "no reply (the peer answers only its contacts:
  connect to a contact by fingerprint)".
- The listener shows "Refused a connection without a contact's knock" in
  the status line (it showed the refused key before; it no longer learns
  one) and logs `listener.knock_refused`.
- Relay and DHT channels (Noise IK, not this handshake): message 2 now
  carries the tag of the empty payload under the key after `se`, so the
  initiator confirms the responder's key instead of seeing a silent close
  (TODO list F note).
- R7: the store has no lock action, so the knock keys live in process
  memory until the process ends; they are pruned to the contact list on
  every inbound first message.
- Version 2 and version 3 peers do not connect to each other, and there
  is no fallback: a fallback to version 2 would give the leak (F1) back
  to anyone who asks for it.
