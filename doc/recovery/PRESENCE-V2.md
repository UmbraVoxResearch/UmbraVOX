# Presence v2: encrypted records, rotating slots

> **Owner amendment 2026-12-18 — MVP-S01–S12 and MVP-BUILD-01:** The first production MVP is Linux x86-64 terminal, live one-to-one text, locally generated identity, accepted/pinned contacts with separate optional independent verification, unified signed card/QR/link and explicit requests, reciprocal discovery, opt-in LAN/DHT, automatic permitted direct/relay, simple settings, replaceable signed bootstrap and no central registry. Normal product builds must generate validated distributables for every supported target in repository-root `dist/`, without automatically publishing. The later decisions supersede conflicting earlier first-MVP UX/authorization instructions; D06-C, prior technical/assurance rules, deferred scope and all original charter goals remain.  [Binding execution plan](FINISH-PRODUCTION-MVP.md). Existing technical/historical content below is retained; it is not evidence of new implementation.

Status: implemented 2026-12-16 (T04 package 1, MVP item 1; owner decision
2026-12-16 in [OWNER-DECISIONS.md](OWNER-DECISIONS.md) "T04 connectivity").
Code: `src/UmbraVox/Network/DHT/Presence.hs`, `Network/DHT.hs`
(`publishPresence`, `resolvePresence`, the `Store` rule). Independent review:
**open** (owner; the construction is new and has had no review).

## Findings it fixes

1. **Presence was not private** (TODO M45.2, 2026-12-16). A v1 record was
   signed by the owner's long-term identity key and carried the endpoints in
   the clear. Every DHT node that stored or returned one saw the identity key
   next to the addresses. The same identity key in each contact's slot also
   linked all of a person's slots.
2. **Slots never rotated** (TODO M45.2, 2026-12-16). The lookup key was
   `SHA-256(label || namespace || capability)`, fixed for the life of the
   invitation. The nodes holding a slot could follow it over time and see
   both the publisher's address and each looker's address.

## Slot

A slot is one direction of one invitation: the invitee writes it, the
inviter reads it. Both hold the 32-byte capability `C` of the signed
invitation (`deriveInvitationCapability`). Each pair has two slots, one per
direction, so every slot has one writer.

For each epoch `e = floor(now / 3600)`:

```
PRK      = HKDF-Extract(salt = "UmbraVox_PresenceSlot_v2", IKM = C)
seed_e   = HKDF-Expand(PRK, "slot-sign" || BE64(e), 32)   Ed25519 seed
encKey_e = HKDF-Expand(PRK, "slot-enc"  || BE64(e), 32)   AES-256-GCM key
slotPub  = Ed25519 public key of seed_e
K_e      = SHA-256("UmbraVox-DHT-PresenceSlot-v2" || slotPub)   DHT key
```

## Record

The record is a `SignedRecord` in namespace `uv-presence-v2`. Its owner is
`slotPub`, never the identity key. Its payload is:

```
nonce(12) || AES-256-GCM(encKey_e, nonce, AAD, inner) || tag(16)
AAD   = "uv-presence-v2" || slotPub || BE64(e)
inner = idSig(64) || endpoints
idSig = Ed25519(identity key, "UmbraVox_PresenceInner_v2" || slotPub
                || BE64(timestamp) || BE64(expiry) || endpoints)
```

The primitives are the runtime ones: HKDF-SHA-256, Ed25519, AES-256-GCM
(extracted C) and SHA-256 (extracted C). Nothing new is added to the crypto
base.

## Rules

- **A storer keeps a record only if** it is in `uv-presence-v2`, the key is
  `K` of its owner (`slotStorageKey`), and it is well-signed, fresh and not a
  replay. So only holders of `C` can write a slot. The DHT stores nothing
  else: v1 records and other namespaces are dropped.
- **A reader opens a record only if** it is owned by the slot key of the
  epoch, is fresh and well-signed, decrypts under `encKey_e`, and `idSig`
  verifies under the identity the reader pinned. Otherwise it fails closed.
  The reader looks up epochs `e`, `e-1` and `e+1`. Records outlive their
  epoch by up to one hour, and clocks differ.
- **The publisher** seals a fresh record in every announce round (every
  900 s). From the first round of a new epoch, the slot's key is the new
  one.
- **Endpoints are hints only.** Every one still has to pass the pinned Noise
  handshake.

## What a storer, a looker or an observer still sees

- **The publishing node.** Its record goes through a Dandelion++ stem
  since 2026-12-19 (`NODE-EXCHANGE.md` section 4; since 2026-12-22 only
  through nodes of at least 3 networks, else it is not published): the k nodes that store
  it receive the `Store` from the node that fluffed, not from the
  publisher. They do see its fail-safe lookup, a `FindValue` from its own
  address 8-14 s after the record passed, and can time it against the
  store (threat model A69; how the check is made is an owner item). The
  node id is ephemeral per start unless the node is a bootstrap node.
- **The looking node.** Its node id and address are seen by the nodes on the
  lookup path.
- **Within one epoch,** a slot's key, its record times, the ciphertext length
  (which reveals the endpoint list length) and the republish rhythm.
- **Across epochs,** the slots are unlinkable to anyone without `C`. Linking
  them by address, timing or size is still possible for an observer that
  sees the same publisher's address in both epochs.
- **The inviter holds `C`.** It can therefore write the slot it reads. It
  cannot forge presence, because `idSig` is the invitee's. It can only
  overwrite its own view of the slot.

## Not done here

These are tracked work, not claims:

- the relay token in the record (T04 relay core, MVP item 2);
- stem routing of publication (MVP2);
- padding the endpoint list to a fixed size;
- an independent review of the construction (owner).

## Compatibility

v1 and v2 do not interoperate. A node of this build drops v1 records, and a
node of an earlier build cannot open v2 records. Two contacts therefore find
each other's presence only when both run this build or a later one; until
then they connect through the invitation's endpoints (AT-06) or by address.
No migration is provided, because the client is before its first MVP
release.

## Tests

`dht-record`:

- testSlotKeys: deterministic per epoch; rotation; capability separation;
  slot key ≠ identity key; short capability refused; storage key bound to
  the slot key.
- testPresence: owner hidden; endpoints and identity key absent from the
  record; open with the right pin; wrong pin, wrong slot, foreign namespace
  and expiry rejected; altered ciphertext re-signed with the slot key fails
  GCM; a re-timed record fails `idSig`.
- testPresenceRound: loopback publish and resolve; wrong pin; unknown slot;
  short capability.
- testPresenceEpochBoundary: published 10 s before the epoch ends, found
  10 s after it.
- testDHTRejectsForeignRecords: another namespace; a write to another slot's
  key.

`dht`, `dht-adversarial`: the store tests use slot-bound records.
`presence-sync`: the DHT and rendezvous legs over TCP.
