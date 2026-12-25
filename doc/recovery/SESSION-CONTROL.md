# Session start and control payloads (2026-12-17)

Status: implemented on `main` (owner decisions 2026-12-17,
`OWNER-DECISIONS.md` "Ratchet start" and "Private mode details"; the
acceptance notice 2026-12-18, MVP-S04/S05). Independent review: open (the
owner's). The acceptance notice is a new wire value open for T01/T03 review
before the wire is frozen; its review record is
[T01-T03-REVIEW-UVRA-STORE-V8.md](T01-T03-REVIEW-UVRA-STORE-V8.md).

## Finding: the responder could send under a key derived from zeros

- **Finding.** After the handshake the responder's Double Ratchet state
  has no sending chain: `ratchetInitBob` sets it to 32 zero bytes, to be
  replaced by the DH ratchet step that the initiator's first message
  triggers.
- **Vulnerability.** `ratchetEncrypt` did not check for it. A message the
  responder sent before receiving one was encrypted under a message key and
  nonce derived from that zero chain, so anyone who saw it could read it.
  Every such session reused the same key and nonce. The initiator's
  receiving chain was the same zero placeholder, so the message decrypted
  normally and nothing looked wrong: `hardening-tcp`'s bidirectional test
  had the responder send first and passed. The Signal-compatible ratchet
  (`signalRatchetEncrypt`, used by the bridge) had the same flaw.
- **Reachable** in the client: on an inbound session, a user who typed
  before the other side did.
- **Fix** (the owner chose all three parts, after asking how WireGuard
  handles it; WireGuard's responder sends nothing until the initiator's
  first transport packet, an empty keepalive if it has no data, and queues
  meanwhile):
  1. `ratchetEncrypt` refuses with `NoSendingChain` until a receiving DH key
     is known, and `signalRatchetEncrypt` refuses the same way;
  2. right after the handshake the initiator sends a session start
     (below), which runs the responder's first DH ratchet step;
  3. what the responder writes before that is queued (`sendOrQueue`, at
     most 64 messages, shown as "Queued until …'s first message") and sent
     when the first message arrives (`flushPending`).
- **Verified** by the `ratchet-start` suite:
  - the ratchet refuses before the first received message and works after
    it;
  - the Signal-compatible ratchet refuses too;
  - over a real handshake, the responder's first message reaches the
    initiator, with no decryption failure;
  - without a session start, the responder's message waits in the queue
    and goes out, readable, when the initiator's first message arrives.

  `hardening-tcp`'s bidirectional test now follows the rule and checks the
  refusal.
- **Messages already sent this way cannot be protected after the fact.**
  Nothing is released yet (UNRELEASED in the CHANGELOG).

## Finding: the handshake did not bind the responder's Ed25519 key

Expert review 2026-12-17 (P1), checked in the code. Owner decision: fix it
(`OWNER-DECISIONS.md` "Handshake identity binding").

- **Finding.** The PQXDH key derivation binds only the two X25519 identity
  keys (`Crypto/Signal/PQXDH.hs` `derivePQSecret`), and the key-confirmation
  transcript was `SHA-256(initMsg)`. Nothing covered the responder's bundle.
- **Vulnerability.**
  - An active attacker replaces the bundle's Ed25519 key with its own and
    signs the signed prekey and the ML-KEM key again. The bundle is then
    consistent and every signature verifies.
  - The handshake completes with the real responder, and the initiator
    sees the fingerprint `H(Ed_attacker || X_responder)`.
  - No message is readable: the attacker lacks the X25519 secret.
  - A pinned connect refuses it; a first-use connect would pin the wrong
    identity.
- **Fix.**
  - The transcript is
    `SHA-256("UmbraVOX-handshake-transcript-v2" || len(bundle) || bundle || initMsg)`,
    where the initiator hashes the bundle exactly as received and the
    responder hashes it exactly as sent (`Protocol/Handshake.hs`
    `handshakeTranscriptHash`, `recvBundleRaw`).
  - A changed bundle gives the two sides different transcripts, so the key
    confirmation fails on both.
  - The bundle version is 2, so a version-1 peer is refused at the bundle.
  - The PQXDH key derivation is unchanged.
- **Verified.**
  - `tui-handshake-edge` `testEd25519SwapDetected`: a relay in the middle
    swaps the Ed25519 key and signs again; the responder refuses at key
    confirmation and the initiator fails.
  - The same test fails on the previous `Handshake.hs`, where the swapped
    handshake completed.
  - The handshake suites pass: `tui-handshake`, `route-token`,
    `fuzz-inputs`, `hardening-tcp`, `live-relay`, `relay-runtime`,
    `reach-mode`, `ratchet-start` and `hardening-recovery`.
- **Not covered.** The initiator's Ed25519 key is still never sent, so the
  responder learns only its X25519 key. A request from an unknown peer
  cannot show its full fingerprint until that is decided (W5).

## Control payloads

Control payloads travel as ordinary encrypted chat payloads, so the
session's authentication covers them. Each starts with the byte `0xFF`,
which UTF-8 text never contains, so typed text can never be taken for one.
A receiver never shows a control payload, and drops one it does not know
(logged). Code: `Protocol/ControlPayload.hs`.

Every payload, text or control, is encrypted as `senderId(32) length(4) payload zeros`, padded to 256, 512 or a
multiple of 1024 bytes; the receiver refuses any other form (L22-10, `DELIVERY-STATUS.md`; bundle version 4).

| Payload | Bytes | Sent by | Effect |
|---|---|---|---|
| Session start | `0xFF "UVSS" 0x01` | the initiator, once, right after the handshake | gives the responder its sending chain; the responder's queue is sent |
| Relay notice | `0xFF "UVRL" 0x01 count(1) relay*` | both sides of a session pinned to an accepted contact (verified or not, MVP-S06): when it opens, and to every open session when the relays change | replaces the relays we know the contact waits at, in the identity store and for the run |
| Acceptance notice | `0xFF "UVRA" 0x01 capability(32)` (38 bytes; owner decisions MVP-S04/S05, 2026-12-18; **open for T01/T03 review before the wire is frozen**) | the side that accepted: when the user accepts a request, and at the start of every session pinned to an accepted contact (so an interrupted acceptance is reconciled at the next session with the exact peer) | acts on the receiver's row for that exact pinned identity only: a pending row becomes accepted (its own request was its consent) and keeps the capability, the slot the sender issued it (MVP-S05); an accepted row only receives the capability (a repeat re-asserts the same one); never on a session that is still a request, never for an identity that is not stored |
| Delivery acknowledgement | `0xFF "UVDA" 0x01 n(1) id(16)*n`, n 1 to 16, exact length (**open for T01/T03 review**) | the receiver, 0.2 to 1.0 s after showing a text; never for control payloads, never before a request is accepted | marks the sender's matching lines delivered; unknown ids change nothing |
| Name notice (L22-22) | `0xFF "UVDN" 0x01 len(1) name(len)`, 1 to 64 printable ASCII characters, exact length, anything else dropped whole (**open for T01/T03 review**) | the requester, once, right after the handshake, when the request was made with a contact card; each side of a session pinned to an accepted contact, after its acceptance notice | on a waiting request: the first one is shown as a claim, outside the held messages. On an accepted contact: stored only where it has no name and nobody else has that name; decided once per session. Never logged, never identifies anybody |

- **Relay notice encoding:** each relay is as in invitation version 3 (host
  length, host, big-endian port, 32-byte key). Rules:
  - a count of 0 says "no relay";
  - at most 4 relays;
  - hosts limited to host-name characters;
  - strict decoding: a malformed relay or trailing bytes refuse the whole
    notice.
- **Acceptance:** a relay notice is accepted only from a session recorded
  as pinned to an accepted contact (`cfgSessionPeers`, set before the
  receive loop starts); an acceptance notice only when its bytes are exactly
  the 38 above, and only from such a session that is not an incoming
  request and whose pinned identity is stored (a pending row is promoted;
  an accepted row keeps or receives the capability; nothing else changes;
  every refusal is logged as `relationship.accept.refused` with its
  reason). The fingerprint is never taken from the payload.
  A control payload this build does not know is dropped and logged
  (`session.control.unknown`).
- **Review record:** the acceptance notice and identity store payload
  version 8 are documented for the independent reviewers in
  [T01-T03-REVIEW-UVRA-STORE-V8.md](T01-T03-REVIEW-UVRA-STORE-V8.md)
  (2026-12-19): bytes, call graph, refusals, migration, tests, questions.
