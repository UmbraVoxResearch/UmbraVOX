# Session start and control payloads (2026-12-17)

Status: implemented on `main` (owner decisions 2026-12-17,
`OWNER-DECISIONS.md` "Ratchet start" and "Private mode details").
Independent review: open (the owner's).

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

## Control payloads

Control payloads travel as ordinary encrypted chat payloads, so the
session's authentication covers them. Each starts with the byte `0xFF`,
which UTF-8 text never contains, so typed text can never be taken for one.
A receiver never shows a control payload, and drops one it does not know
(logged). Code: `Protocol/ControlPayload.hs`.

| Payload | Bytes | Sent by | Effect |
|---|---|---|---|
| Session start | `0xFF "UVSS" 0x01` | the initiator, once, right after the handshake | gives the responder its sending chain; the responder's queue is sent |
| Relay notice | `0xFF "UVRL" 0x01 count(1) relay*` | both sides of a session pinned to a verified contact: when it opens, and to every open session when the relays change | replaces the relays we know the contact waits at, in the identity store and for the run |

- **Relay notice encoding:** each relay is as in invitation version 3 (host
  length, host, big-endian port, 32-byte key). Rules:
  - a count of 0 says "no relay";
  - at most 4 relays;
  - hosts limited to host-name characters;
  - strict decoding: a malformed relay or trailing bytes refuse the whole
    notice.
- **Acceptance:** a notice is accepted only from a session recorded as
  pinned to a verified contact (`cfgSessionPeers`, set before the receive
  loop starts).
