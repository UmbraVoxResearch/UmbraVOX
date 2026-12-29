# Continuous post-quantum renewal of a running chat: design

Date: 2026-12-28. Accepted as the base by the lead. **Built 2026-12-29** (section 6; suites `pq-ratchet`,
`tui-send-failure`, `scripts/dev/pq-cross-check.sh`); F* `Spec.PQRatchet` (key schedule and layouts) and
`Spec.PQRatchetKAT` added and `Spec.DoubleRatchet` changed the same day, each passed the gate on its own; `Spec.SessionState` has
unchanged definitions: it models a layout that is not the program's stored format, before and after this work (now
said in its header; TODO.txt). Owner decision:
this is part of the MVP. The code facts below come from reading the tree at a03da704. Numbers marked "to be measured" are not
measured. Sources and what could not be confirmed are at the end.

## 0. In short

- **Build a sparse ML-KEM ratchet beside the Double Ratchet and combine the two keys per message**, as Signal's
  "Triple Ratchet" does (Double Ratchet specification, revision 4, 2025-11-04, sections 5 to 7), **but with the
  plain ML-KEM-768 interface instead of Signal's "ML-KEM Braid"**, and with plain numbered pieces instead of
  erasure codes. The Braid needs an ML-KEM that can encapsulate in two halves; mlkem-native as integrated here
  offers key generation, encapsulation and decapsulation only (`Crypto/Generated/FFI/MLKEM768.hs:30-37`), and the
  rule "only primitives already allowed" excludes adding another. Erasure codes are for lossy delivery; the chat
  runs over an ordered stream today.
- **Every frame carries a fixed 156-byte field inside the encrypted text** with one piece of an ML-KEM key or
  ciphertext. Frames stay in three size classes; each grows by the same 160 bytes. An observer sees no new
  pattern and no "rekey" event.
- **A fresh ML-KEM secret enters the keys after every 8 frames of one side followed by 8 frames of the other.** In
  a silent chat that is about every 20 minutes (the keepalive drives it); in an active chat about every 16
  frames in each direction. A stolen state heals after at most two such rounds when the frames alternate.
- The Double Ratchet code stays as it is except for one added step where the message key is finished. Its tests
  and the existing fixes keep their meaning.
- It is a change of the message format and of the handshake's key outputs. Old peers are refused.

## 1. Facts from the code

| Question | Answer | Where |
|---|---|---|
| Fresh ML-KEM key pair per handshake? | Yes. The responder makes a new signed X25519 prekey and a new ML-KEM-768 pair for every incoming handshake | `Protocol/Handshake.hs:516-517`, `genPQPreKey` at `:103-105` |
| Does the ML-KEM secret enter the session secret? | Yes, with the three or four X25519 results and a hash of the ciphertext | `Crypto/Signal/PQXDH.hs:127-137`; encapsulation `:215`, decapsulation `:263` |
| Does every reconnect run a full handshake? | Yes. A lost chat is dialled again (`kaDial`), which runs the same handshake; no session state is stored to resume from | `App/KeepSession.hs:76-79`, `TUI/KeepChats.hs:20-23`; `ChatSession` holds only memory state, `Chat/Session.hs:36-39` |
| Does the Double Ratchet use only X25519? | Yes. Its only key-agreement import is X25519; the root step is HKDF over the root key and one X25519 result | `Crypto/Signal/DoubleRatchet.hs:40`, `:288-296`, `:665-702` |
| Which ML-KEM code runs? | mlkem-native's portable C through an adapter. (The comment above `genPQPreKey`, `Handshake.hs:97-102`, still says the binding delegates to the Haskell reference; the binding's own header says otherwise. One of the two is stale: correct it.) | `Crypto/Generated/FFI/MLKEM768.hs:25-37` |
| Is the stream ordered? | Yes today: one framed stream per session (TCP, directly or joined by a relay). The ratchet nevertheless already handles skipped and late messages | `Chat/Session.hs`, `DoubleRatchet.hs:730-860` |
| Frame today | 40 bytes header (X25519 key 32, previous chain length 4, number 4), ciphertext, 16 bytes tag; the plaintext is padded to 256, 512 or a multiple of 1024 | `Chat/Wire.hs:28-43`, `:97-110`; DELIVERY-STATUS.md "Padding" |
| Do frames flow in a silent chat? | Yes: a keepalive is an ordinary ratchet frame, sent after about 75 s of silence and answered | `TUI/KeepChats.hs:24-28`, `App/KeepSession.hs:71-72` |
| Do frames flow back in a one-sided chat? | Yes: delivery acknowledgements are ratchet frames (always on, D25-11), collected for 0.2 to 1.0 s | DELIVERY-STATUS.md, "Acknowledgement" 2 and 4 |

### What is classical only, and what a recorder with a later quantum computer learns

| Part | Protection today | A recorder with a later quantum computer learns |
|---|---|---|
| Message text | X25519 and ML-KEM-768 at each handshake; all later keys descend from it | nothing. This holds already |
| A running session after its state was stolen once | X25519 ratchet only | everything in that session from the theft to its end. **This proposal closes it** |
| The handshake's wrapping of the identities and the prekey bundle | keys from one ephemeral X25519 exchange (`Handshake.hs:514-519`, `hs3Keys` at `:591`) | which two identity keys took part: who talked to whom, as keys, for every recorded handshake. Not text |
| Knock (the first packet to a contact) | a pair key from the two X25519 identity keys (`Protocol/Knock.hs:97-111`) | which knocks belong to the same pair; the threat model lists it as accepted (A50) |
| Connection to a relay | Noise IK over X25519 (`Network/Noise/Handshake.hs`) | the relay layer: meeting-point ids, waiting lists, HELPERS answers, and the relay's static key use. The chat frames inside stay closed |
| Presence and DHT records | Ed25519 signatures; contents sealed with keys derived from X25519 (`Network/Presence.hs:86`, read from the module header only) | old addresses and relays of contacts, long out of date by then |
| Identity, cards, entry codes | Ed25519 signatures | nothing about the past. A quantum computer that exists while the chat happens could forge them; Signal and iMessage are in the same position (Apple states it for PQ3) |

So after this work the remaining classical-only parts leak **metadata** to a future quantum computer, never text.
The largest of them is the identity wrapping in the handshake. It is not part of this proposal; it belongs in the
handshake review (one more ML-KEM step before the identities are sent would close it) and should be recorded as a
threat row now.

## 2. The constructions compared

| | Signal: SPQR in the Triple Ratchet | iMessage PQ3 | SimpleX | Proposed here |
|---|---|---|---|---|
| Source | Double Ratchet spec rev. 4 (2025-11-04) sections 5-7; ML-KEM Braid spec rev. 1 (2025-02-21, updated 2025-09-26); blog 2025-10-02 | Apple security blog, Feb 2024; Stebila's proof and the Tamarin analysis by Basin, Linker, Sasse (eprint 2024/357) | RFC "Post-quantum augmented double ratchet", 2023-09-30; released v5.6, March 2024 | - |
| KEM | ML-KEM-768, used in two halves (encapsulate from a 64-byte key header first, finish when the rest arrives) | Kyber-1024 at the start, Kyber-768 in the ratchet | Streamlined NTRU Prime 761 | ML-KEM-768, whole |
| How the material travels | one small erasure-coded piece per message (32 bytes in the spec's example: 3 + 36 pieces of key, 30 + 5 of ciphertext) | whole, in-band, more than 2 kB extra on such a message | whole key and ciphertext in **every** message header; fits because every message is a 16 kB block | one 148-byte piece in every frame, inside the encrypted text |
| How often a fresh secret | as fast as the pieces flow; "sparse continuous key agreement" | at launch about every 50 messages, at least every 7 days | at every ratchet step | every 8 + 8 frames |
| Combination | two independent ratchets; `KDF_HYBRID`: HKDF with the post-quantum key as salt and the classical message key as input | ECDH and Kyber results fed in turn into HKDF-SHA384 of the session key | KEM secret concatenated with the DH result in the root step | as Signal: independent ratchets, combined per message |
| Tolerates loss and reordering | yes, by erasure codes and acknowledgement states (11 states) | yes | yes, at the price of size | not needed now; pieces are numbered so that repeating them can be added (section 9) |
| Visible to an observer | nothing new: messages grow by a constant | a larger message now and then, hidden only as far as its padding allows | nothing new | nothing new |
| Formal work published | ProVerif models; Rust translated to F* (hax) for panic freedom and correctness of parts; papers at Eurocrypt 2025 and USENIX Security 2025 | reduction proof and Tamarin proofs | refers to the Double Ratchet proof (eprint 2016/1013) | see section 7 |

Why not each as it is:

- **Braid:** needs `Encaps1(header)` and `Encaps2(rest)`. That is a second, unusual entry into ML-KEM, which here
  would mean changing or wrapping mlkem-native's internals: new production cryptography, outside D06-C and T13.
  Its gain (the two sides send at the same time, so an epoch needs about half as many messages) can be had more
  cheaply by a larger piece.
- **Whole keys in one message (PQ3):** a frame of at least 1.2 kB among frames of 0.3 kB shows every renewal to
  the relays, or all frames must grow to that size. And "every 50 messages" is periodic, not continuous.
- **Whole keys in every message (SimpleX):** honest and simple, but every frame, every keepalive and every
  acknowledgement would carry 2.3 kB. That is seven times today's traffic through volunteers' relays.
- **Mixing into the Double Ratchet's root step (SimpleX, PQ3):** it would tie the new exchange to the X25519 step
  and so change the one module that has been corrected most often (`DoubleRatchet.hs`). Two independent ratchets
  whose keys meet only at the message key leave that module's logic alone and match the construction Signal
  published and had analysed.

**Licences.** Signal's specifications state that they are in the public domain; they may be implemented. Signal's
SPQR code is published under the AGPL (to my knowledge AGPL-3.0; not re-read today): **no line of it may be read
into or copied into this Apache-2.0 tree.** The coding agents work from the specifications and this document only.
Apple's text and SimpleX's RFC are descriptions; nothing is taken from their code either.

## 3. The proposal for this setting

### 3.1 The exchange ("lane")

One exchange runs at a time. Epochs are numbered from 1. In odd epochs the party that started the handshake is
the **maker**, in even epochs the other one; the other party is the **answerer**. Nothing is negotiated, so two
sides can never start the same epoch.

```
maker:    makes (ek, dk) with fresh randomness     ek = 1184 bytes
          sends ek as pieces 0..7                  one piece in each of its next 8 frames
answerer: has all 8 -> (ct, ss) = Encaps(ek)       ct = 1088 bytes
          sends ct as pieces 0..7                  one piece in each of its next 8 frames
maker:    has all 8 -> ss = Decaps(dk, ct); erases dk
both:     derive the epoch key (section 4)
answerer: is the maker of the next epoch and starts in its very next frame
```

So after the start each side in turn sends 16 frames with pieces (8 of ciphertext, then 8 of its own new key)
while the other side's frames carry an empty field.

### 3.2 Where the piece travels, and sizes

Inside the encrypted plaintext, directly after the sender id and the length, a field of fixed size:

```
kind(1)  0 = nothing, 1 = key piece, 2 = ciphertext piece
epoch(4) the epoch this piece belongs to
index(1) 0..7
spare(2) zero
piece(148)   1184 = 8 x 148; 1088 = 7 x 148 + 52, the rest of the last piece is zero
             total 156 bytes
```

The plaintext is then `156 + (256 | 512 | n x 1024)`: the text limits of each size class stay exactly as they
are today, and every frame, whatever it carries, grows by 156 bytes plus 4 bytes for the epoch number in the
header:

| Class | Frame today | Frame then |
|---|---|---|
| short (up to 220 bytes of text) | 312 | 472 |
| medium | 568 | 728 |
| long, per 1024 | 1080 | 1240 |

**What an observer or relay sees:** the same three classes, time and direction, as now. The field is encrypted,
present in every frame, and filled or empty without any visible difference. The epoch number in the clear header
rises by one about every 16 frames, which the observer could count anyway. No frame is ever sent only for the
ratchet, so there is no new timing.

Cost: 50 percent more bytes on the short class. A silent chat (one keepalive and answer per 75 s) goes from about
0.7 to about 1.1 MB a day. The figure "512-byte packet" in the cover traffic plan (D25-73) and the relay limits
must be set after this change, not before.

The field could instead sit in the header in clear, authenticated only. Inside the plaintext is better: the
existing AEAD authenticates each piece as coming from the peer without any new MAC, and the outer frame layout
changes by 4 bytes only.

### 3.3 "Continuous", exactly

- **Every frame in both directions takes part.** The side whose turn it is must put the next piece into every
  frame it sends. The other side checks what an ordered stream lets it check (section 5, rule 2). It cannot
  tell an empty frame sent before the answerer had the whole key from one sent after it, so a dishonest peer can
  hold the renewal up by never starting its ciphertext. That gains the peer nothing: it holds the plaintext
  anyway. The rules guard against faults and against anybody in between, not against the peer.
- **A fresh ML-KEM secret enters the keys once per epoch: 8 frames of the maker, then 8 of the answerer.**
- **Active chat, both write:** frames alternate, so one epoch per about 16 frames in each direction.
- **One-sided chat** (one writes, the other's app only acknowledges): each text draws an acknowledgement frame, so
  about one epoch per 16 texts when they are spaced; fewer when a burst is acknowledged in one frame (up to 16
  ids). Lower bound in a fast burst: one epoch per 8 acknowledgement frames, whatever number of texts they cover.
- **Silent chat:** keepalive and answer every 60 to 90 s (four to six fifths of 75 s, with spread): 16 frames per
  direction take about 20 minutes, so **one fresh secret about every 20 minutes without anybody typing.**
- **Healing after a stolen state:** the thief holds at most one unfinished `dk` or one finished secret. The first
  epoch whose key pair **and** encapsulation were both made after the theft shuts the thief out. Worst case: the
  running epoch is lost, the next one heals, then each direction switches once. With alternating frames and no
  delay that is **about 32 frames in each direction, or about 40 minutes in a silent chat**; usually about half.
  (Estimated by hand at 31 to 33; the vector tool's healing test measures it and allows 34.) Delay and one-sided
  bursts add frames, so the general bound is in phases, not in a number of frames.
- **The secrets that heal are drawn after a reseed from the operating system** (`freshRandomBytes`): the ML-KEM
  key seed, the encapsulation randomness, the new X25519 ratchet keys and the handshake's ephemeral keys. A copy of
  the generator state therefore does not predict them. This does not help against a thief who still reads the
  process, or who controls the operating system's random source.
- **The key pair is made at the moment its first piece is sent**, not when the role changes; made earlier, it
  would lie in a stolen state and that epoch would not heal.
- **If the other side sends nothing at all**, nothing can be renewed, with this or any other key-agreement
  ratchet (Signal's specification says the same: unbounded if one party never replies). In a live session this
  does not occur: after 45 s without an answer to a keepalive the session ends and is dialled again, which is a
  full new hybrid handshake.

For comparison: Signal's example needs about 74 messages per epoch at 32-byte pieces; PQ3 renews about every 50
messages. The piece size is a parameter: 296 bytes would give an epoch per 4 + 4 frames at 300 bytes more per
frame. 148 is proposed because it adds less than the smallest class itself; measure before fixing it.

## 4. Key schedule

All derivations use HKDF-SHA-256 (`Crypto/Generated/FFI/HKDF`), ML-KEM-768 through the existing binding,
AES-256-GCM as now. No new primitive.

**Key confirmation.** The HMACs of the handshake are keyed with a key derived for them (HANDSHAKE-V3.md), so the
session secret is only ever an input of HKDF.

**At the handshake.** Today the 32-byte session secret goes straight into the Double Ratchet as its first root key
(`Handshake.hs:354`, `:548`). Split it after key confirmation:

```
(rootDR, PR0, K0) = HKDF(salt = zeros(32), ikm = sessionSecret,
                         info = "UmbraVox_TR_v1 init" || transcriptHash, 96)
```

`rootDR` starts the Double Ratchet, `PR0` is the post-quantum root, `K0` the epoch key of epoch 0.
`sessionSecret` is not used again (not erased, see "Erasure" below). Epoch 0 is already quantum-safe because the session secret is.

**At the end of epoch e** (both sides, when `ss` is known):

```
(PRe, Ke) = HKDF(salt = PR(e-1), ikm = ss,
                 info = "UmbraVox_TR_v1 epoch" || be64(e) || SHA-256(ek) || SHA-256(ct), 64)
```

then `ss`, `PR(e-1)`, the pieces and, at the maker, `dk` are dropped, and their `SecureBytes` copies zeroed. The chain through `PR` means that every
epoch key depends on all earlier secrets and on the handshake; the hashes bind the exact key and ciphertext both
sides used.

**Per message.** The Double Ratchet produces its message key `mk` exactly as today (`kdfCK`). The key given to
AES-256-GCM becomes

```
key = HKDF(salt = Ke, ikm = mk, info = "UmbraVox_TR_v1 msg" || be32(e), 32)
```

This is the instantiation Signal's specification recommends for `KDF_HYBRID` (post-quantum key as salt, classical
key as input). The nonce stays as it is. The associated data becomes the 44-byte header: X25519 key, previous
chain length, number, **epoch e**.

With `Ke` known to a thief and only `mk` secret, the frame key rests on HMAC-SHA-256 being a pseudo-random function
keyed through its message input. This is an assumption, next to those of the Double Ratchet.

**Why breaking one is not enough.**

- X25519 broken, no state stolen: `mk` is still unknown (it descends from the hybrid handshake), and so is `Ke`.
- State stolen and X25519 broken later: the thief follows `mk` for ever, but after healing (3.3) does not know
  `Ke`, hence no key.
- State stolen and ML-KEM broken: the thief follows `Ke`, but the X25519 ratchet heals `mk` as it does today.
- Earlier messages after a theft: old `mk` values are erased and cannot be recomputed from the present chain or
  root (both are one-way steps over hashes, which a quantum computer does not undo), so one `Ke` for a whole epoch
  is enough. This is simpler than Signal's section 5, which ratchets a second chain per message inside each
  epoch; that would repeat the counters and the store of skipped keys for no gain here. **Reviewers should be
  asked to confirm this simplification; the fallback is the chain of the specification.**

**Which epoch a frame uses.** The maker uses `Ke` from the first frame after it decapsulated. The answerer knows
`Ke` earlier but switches only when it receives the first frame marked e (then it knows the maker has it). Each
side accepts every epoch from the highest one authenticated from the peer (the floor) up to the latest one it has
derived, nothing else. "The current one and the one before" is not enough: the answerer sends its ciphertext and
then at once its own next key, all still marked e-1, so the maker can derive e+1 while such frames arrive.

**State and its bounds.** In memory only, in `SecureBytes`, zeroed with the session: `PR` (32), up to three epoch
keys (96), the role and progress (a few bytes), one `dk` (2400) or one partly received key or ciphertext (at most
1184), one outgoing key or ciphertext (at most 1184). Under 5 kB per session, fixed. Nothing is written to the
identity store.

The program also refuses (ends the session) if it would hold more than three epoch keys; the Go implementation only
prunes, and `Spec.PQRatchet` does not model it.

**Erasure is partial.** A drawn secret can also be computed again from the state of the random generator until its
next reseed (the next fresh draw, else up to 300 s), even after the program zeroed it. Only `SecureBytes` copies can be zeroed. The session secret, `ss`, `dk`, `PR`, `Ke`, `mk`
and the frame key pass through `ByteString` values on the garbage-collected heap, which the program cannot zero.
When a step is refused after an epoch was derived, the new root and key are left to the finalizer. Moving these
paths to `SecureBytes` is later work.

**Erasure of old epoch keys.** The kept copy of `K(x)` is zeroed as soon as x is below both the floor and the epoch the own side
sends under. The kept copy of `PR(e-1)` is zeroed when epoch e is derived.

**Order of checks.** An epoch outside the window is refused before any decryption. Nothing of the state (floor,
switch, keys, pieces) changes before the frame's AEAD check has succeeded.

**Skipped and late messages.** The stored skipped keys stay what they are (`mk` before combination); a late frame
names its epoch in the header and is finished with that epoch's key if it is still held, else it is refused.
With an ordered stream this path is not reached; it is specified so that offline delivery later only has to
lengthen how long old epoch keys are kept (bounded like `skippedKeyMaxAgeSecs`, with the loss of forward secrecy
that already applies to skipped keys).

**Both sides at once.** Roles follow from who started the handshake and the epoch's parity. When two sessions
with one contact exist for a moment (reconnect), each has its own state, and the existing rule drops one whole
session.

**Failure.** Any frame that is refused or does not decrypt (today the receive loop notes it and goes on: that must
change, since a numbered piece would be missing), a frame that was encrypted but not written, a key that
mlkem-native refuses, a piece out of turn, an epoch that goes back or jumps, non-zero
spare bytes: the session ends at once, its state is erased, and the reconnect code dials again (a new handshake).
A ciphertext that decapsulates to a different secret cannot be told apart at once (ML-KEM returns a random
value); the next frame under the new epoch then fails to decrypt and ends the session the same way. Never a
continuation without the ratchet.

**Refusing old peers.** The handshake's version byte goes up (bundle layout, `Handshake.hs:112`), and the info
strings above differ from today's, so a peer without the ratchet fails key confirmation at the latest. No
negotiation, no fallback, as with earlier format changes; the app says "Update needed".

## 5. Rules the receiver enforces (each needs a negative test)

1. The field's kind, epoch, index and spare bytes are exactly what the state expects; else end.
   An empty field is 156 zero bytes.
2. While the answerer collects a key, every frame of the maker carries the next piece, from the first frame on
   (the initiator's session-start message carries piece 0). While a side sends its key or its ciphertext, the
   peer's field is empty. A maker waiting for the ciphertext accepts empty fields until piece 0, then no gap.
3. Epoch numbers in headers never fall and never exceed the latest epoch derived here. They can rise by two at
   once, when the peer was silent in between.
4. A frame under an epoch outside the window of section 4 is refused before any decryption work.
5. The last ciphertext piece is zero after byte 52.
6. An encapsulation key that fails ML-KEM's input check ends the session.
7. Epoch 2^32 - 1 is never started (the session ends first; unreachable in practice).

## 6. Files

| File | Change |
|---|---|
| new `Crypto/Signal/PQRatchet.hs` | the exchange as a pure state machine (randomness passed in), the epoch derivation, erasure |
| `Crypto/Signal/DoubleRatchet.hs` | `RatchetHeader` gets the epoch (44 bytes); `ratchetEncrypt` and the three places that open a message (`decryptInReceivingChain`, `trySkippedKeys`, and the encrypt path) take a function "finish this message key for epoch e". No change to chains, steps, skipping or the earlier fixes |
| `Chat/Wire.hs` | header 44 bytes; inner payload with the 156-byte field; `paddedSize` plus 156 |
| `Chat/Session.hs` | `ChatSession` gains the post-quantum state; `sendChatMessage` asks it for the field and the epoch key, `recvChatMessage` checks the field and feeds it |
| `Protocol/Handshake.hs` | the 96-byte split after key confirmation; version byte; who is maker first. Correct the stale comment at `:97-102` |
| `App/Startup.hs:1142`, `TUI/Actions/Session.hs:377` | the other two callers of `initChatSession` (find out what they are for; if test or loopback paths, they follow) |
| `Crypto/RatchetPersist.hs` | not in the MVP profile; must not compile against the old state silently: adapt or keep excluded |
| F*: new `Spec.PQRatchet.fst`; `Spec.DoubleRatchet.fst` | the new key step and header are in `Spec.PQRatchet`; `Spec.DoubleRatchet` points to it and uses the concrete HMAC and HKDF (owner approval 2026-12-29). `Spec.SessionState.fst`: definitions unchanged, header corrected (it never described the program's format) |
| Documents | DELIVERY-STATUS.md (sizes), MVP-00-THREAT-MODEL.md (new rows, the handshake identity row), `doc/assurance-matrix.md` (the assurance gate requires it with any change to crypto sources), README and USER-GUIDE wording, HANDSHAKE-V3.md |
| Limits | `maxFrameSize` 65536 (`App/Defaults.hs:104`) is far above the new sizes; relay limits and the delivery acknowledgement capacity per class are unchanged because the text limits are unchanged |

**Performance on the slow machine.** Per epoch each side does one key generation and one decapsulation, or one
encapsulation: three ML-KEM operations per about 16 frames, plus one HKDF per message. mlkem-native's portable C
needs well under a millisecond per operation on ordinary hardware (my knowledge, not measured here); the nested
build VM is slower. To be measured in the first step with the existing `fuzz` timing as the yardstick; if an
operation takes more than a few milliseconds there, it runs off the interface thread. AES-GCM at 0.10 MB/s in the
VM means 160 more bytes cost under 2 ms per frame.

## 7. Evidence

**Vectors.** A second, independent implementation of the whole schedule as a Go test tool (Go 1.26 has ML-KEM and
HKDF in its standard library; Go is the project's tooling language and runs in the VM). It produces a vector file:
handshake secret and all randomness in, every piece, every epoch key and every frame key out, for a session of
several epochs in both roles. The Haskell code must reproduce it byte for byte, and the Go tool must accept
frames the Haskell code made. Neither side is compared with itself. The Haskell ML-KEM reference serves as a
third voice for the KEM steps.

**Properties (generated tests).**
- Both sides derive the same `Ke` for every e, under any interleaving of the two directions.
- Epochs never go back; a key is never used for two epochs; the state stays under its bound.
- Heal test: copy one side's whole state at a random point, hand the "thief" every X25519 secret from then on,
  and check that it cannot produce the frame key after the bound of 3.3. The mirror test with every ML-KEM
  secret handed over and the X25519 ratchet healing.
- Size test: for any text and any state of the exchange the frame length depends on the text's class only.
- Erasure: after an epoch ends, `dk`, `ss`, the old root and the old epoch key are zero in memory (the existing
  `SecureBytes` test pattern).

**Negative tests.** One per rule of section 5; a flipped bit in any piece; a repeated piece; pieces of the two
kinds swapped; a frame replayed across an epoch change; a peer that answers with the old format; a session lost
in the middle of an exchange and brought back (new handshake, epoch 0 again, nothing carried over).

**Rules to break on purpose** (each must be noticed by a test): leave `ss` out of the epoch derivation; leave
`Ke` out of the frame key; swap salt and input; drop the two hashes; do not zero `dk`; accept an empty field from
the active side; keep using `K(e-1)` for sending; let the epoch go back; make the responder the first maker.

**Formal work realistic before the release.**
- A Lean 4 model of the exchange as a state machine (the project already uses Lean for such models, D09-A):
  agreement on the epoch, no deadlock on an ordered channel, monotonic epochs, bounded state.
- `Spec.PQRatchet`: the schedule of section 4 and the two layouts as pure functions, with lemmas about lengths,
  layouts, epoch arithmetic and that the three info strings differ from one another. It states what is computed, not
  that it is secure or heals. `Spec.PQRatchetKAT` holds evaluations of a few values of the vector file, written by
  `fstar-eval --write-pq-kat`; a Go test fails when the two differ (no `./uv` gate
  runs that test; it runs by hand and in the hosted workflow). Both modules passed the F* gate on 2026-12-29, run on their own.

**What stays open and must be said so.**
- No machine-checked proof of secrecy or healing. The argument rests on Signal's published analysis of the same
  combination (`KDF_HYBRID`, a sparse key agreement beside the Double Ratchet) and on the two differences named
  here: whole ML-KEM instead of the Braid (simpler: the KEM is used exactly as standardised), and one key per
  epoch instead of a chain inside it.
- A symbolic model (ProVerif or Tamarin) would be the right next step; neither tool is in the build image, and
  adding one is infrastructure work. Recommended after the MVP unless the outside reviewer asks for it.
- One key per epoch gives up a second, independent layer of forward secrecy: if an old message key survived in
  memory, the epoch key (alive for up to about three epochs) would not protect it. To be named to the reviewers.
- mlkem-native: memory safety proved, correctness tested, constant time not proved here (T13), as before.

**For the outside reviewers.** The two deviations above; the combination and its labels; that pieces are
authenticated only by the frame's AEAD (no separate MAC as in the Braid specification, which itself allows
dropping it when a higher layer authenticates); the switch rule for epochs; erasure; the enforcement that the peer
keeps renewing; uniform sizes; the behaviour when an exchange is cut off by a reconnect; and the identity
wrapping of the handshake, which stays classical.

## 8. Work split and order

| Step | Contents | Needs |
|---|---|---|
| Q0 | The lead fixes piece size and field placement; approval for touching the two F* specifications; timing of the three ML-KEM operations in the VM | - |
| Q1 | The Go oracle and the vector file, reviewed against this document before any Haskell exists | Q0 |
| Q2 | `PQRatchet.hs`, pure, with the failing tests first: exchange, derivation, erasure, rules 1 to 7 | Q1 |
| Q3 | Handshake split and version byte; Double Ratchet takes the "finish key" step and the epoch in the header; all existing ratchet suites pass with a fixed epoch-0 key | Q1 |
| Q4 | `Chat/Wire.hs` and `Chat/Session.hs`: the field, sizes, enforcement; delivery and padding suites adapted | Q2, Q3 |
| Q5 | Heal, size and mutation tests; the session-level negative tests; reconnect in the middle of an exchange | Q4 |
| Q6 | Lean model, F* specification with the vectors, documents, threat rows, assurance matrix | Q4 |
| Q7 | Lab: two installed clients, a silent chat for two hours (epochs advance on keepalives alone), a one-sided chat, through a relay; frame sizes read at the relay | Q5 |
| Q8 | Adversarial review of the whole, then the full gates | Q7 |

Q2 and Q3 can be written one after the other by one agent; Q6 can run beside Q5.

**Where it fits.** After the first trial version and before the security review, as the lead intends: it changes
the frame and the handshake outputs, so it must be in before the wire is frozen for review (T01, T03) and before
any outside reviewer starts. Two things move earlier than "sometime before the review":

1. **Before relay limits and cover traffic are measured or set** (steps 3 and 5 of the plan), because frame sizes
   change by half.
2. **Q0 and Q1 can start now**: they touch no file of the tree that other parts change.

It does not have to come before the owner's trial; the trial does not depend on it.

## 9. Later: offline delivery, loss and reordering

The design is prepared for it, not built for it. What changes then: pieces can be lost, so the sender repeats the
pieces of the running exchange in turn until the peer's frames show (by the kind of piece they carry, or by an
added one-byte "have all" mark in the spare bytes) that it has them; old epoch keys are kept for a bounded time
for late frames; the state is stored in the encrypted store. That is where Signal's acknowledgement states come
from. Erasure codes would make it faster and are not cryptography; whether they are worth their code is a
question for that design. A session that lives for weeks without a handshake is exactly the case this ratchet is
for, so the offline design should start from it.

## 10. Sources and what was not confirmed

Read 2026-12-28:
- Signal, "The Double Ratchet Algorithm", revision 4, 2025-11-04 (sections 5 SPQR, 6 Triple Ratchet, 7.2
  recommended KDFs, 8.9): https://signal.org/docs/specifications/doubleratchet/
- Signal, "The ML-KEM Braid Protocol", revision 1, 2025-02-21, updated 2025-09-26; states that it is placed in the
  public domain: https://signal.org/docs/specifications/mlkembraid/
- Signal blog, "Signal Protocol and Post-Quantum Ratchets", 2025-10-02: https://signal.org/blog/spqr/
- Apple, "iMessage with PQ3", February 2024: https://security.apple.com/blog/imessage-pq3/ ; formal analysis:
  https://eprint.iacr.org/2024/357
- SimpleX, RFC "Post-quantum augmented double ratchet", 2023-09-30:
  https://github.com/simplex-chat/simplex-chat/blob/stable/docs/rfcs/2023-09-30-pq-double-ratchet.md

Not confirmed:
- These pages were read through a summarising fetch, not line by line. Before Q1, a person or agent should read
  sections 5 to 7 of the Double Ratchet specification in full and check the `KDF_HYBRID` instantiation, the epoch
  switch rule and the rule for clearing old epochs against section 4 above.
- The licence of Signal's SPQR code (AGPL-3.0 to my knowledge) and that the Double Ratchet specification carries
  the same public-domain statement as the Braid specification.
- The two papers behind SPQR (Eurocrypt 2025, "Triple Ratchet"; USENIX Security 2025) were not read; the blog
  names them.
- ML-KEM timing in the build VM; the exact spacing of keepalives under load; how often acknowledgements are
  batched in real use. All three decide the real renewal rate and are for Q0 and Q7.
- What the two further callers of `initChatSession` are for.
- Presence record encryption was read from one module header only.
