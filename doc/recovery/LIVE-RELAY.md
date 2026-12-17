# Live relay (T04 package 1, MVP item 2)

Status 2026-12-17: the relay core (protocol, server, client) is written and
tested over localhost TCP (`live-relay` suite). It is **not yet used by the
client**: items 3 to 5 of TODO M45.3 (relaying for contacts, public relay
mode, Fast/Private) wire it in. The independent review is **open** (owner).

Code: `src/UmbraVox/Network/LiveRelay/{Protocol,Server,Client}.hs`. This is
not the offline mailbox of `Network/Relay.hs`, which stores messages, uses
the variable-time reference arithmetic and is excluded from the MVP.

Decisions it implements: package 1 and the relay modes, in
[OWNER-DECISIONS.md](OWNER-DECISIONS.md) "T04 connectivity" (2026-12-16) and
[T04-RELAY-OPTIONS.md](T04-RELAY-OPTIONS.md) sections 9, 11 and 13.

## How a relayed connection works

1. **Bob cannot be reached directly.** He keeps a connection open at a
   relay, parked under a rendezvous id (RESERVE). He has one reservation
   per contact slot.
2. **Bob's encrypted presence record for Alice names the relay.** This is
   item 3 of M45.3 (`host:port#key`).
3. **Alice derives the same id and joins it** (CONNECT), using a fresh key.
4. **The relay tells Bob a contact joined** (INCOMING) and from then on
   forwards DATA both ways.
5. **Alice and Bob run the ordinary pinned chat handshake through the
   circuit.**
   - Alice pins Bob's fingerprint.
   - Bob accepts only the key of the contact whose slot the id belongs to.
   - The relay forwards only ciphertext.

## Protocol

**Transport.** TCP to the relay, then Noise IK with the client as initiator
and the relay's static key from the entry. The relay is therefore
authenticated before anything is sent. Each message is one Noise frame,
using the DHT transport's 4-byte length-prefixed framing:

| Message | Bytes | Meaning |
|---|---|---|
| RESERVE | `0x01` rid(32) | park this connection under rid |
| CONNECT | `0x02` rid(32) | join the connection parked under rid |
| RESERVED | `0x81` BE32 seconds | the reservation holds this long |
| CONNECTED | `0x82` | to the joiner: the circuit is open |
| INCOMING | `0x83` | to the parked side: joined |
| REFUSED | `0x8F` reason | quota, not allowed, unavailable, protocol; then close |
| DATA | `0x10` 1–16384 bytes | circuit data |

**Decoding is strict.** A message with an unknown tag, a wrong length or an
unknown reason, or a frame that fails to decrypt, ends the connection.

**Rendezvous id.** It is derived from the slot capability `C` (the presence
slot of [PRESENCE-V2.md](PRESENCE-V2.md)), the relay's key and the hourly
epoch:

```
rid = HKDF-Expand(HKDF-Extract("UmbraVox_RelayRid_v1", C), "rid" || relayKey || BE64(epoch), 32)
```

- It is bound to one relay and one epoch, and unrelated to the slot's DHT
  key.
- Only the slot's two contacts and that relay know it.
- A slot has one writer and one reader (Bob parks, Alice joins).

**Entries.** A relay entry is `host:port#key`: the shape of a DHT bootstrap
entry, with 64 hex digits for the key.

## Server rules

- **It never dials.** No code path opens a connection. It stores nothing,
  logs no addresses, and holds a client's address only to enforce the
  per-address limit while the connection is open.
- **Policy.**
  - `RelayPublic` parks for anyone (public relay mode, item 4).
  - `RelayForKeys check` parks only for clients whose handshake key passes
    the check: relaying for contacts, item 3, where the check is "a verified
    contact's key".
  - Joining needs only the id, so a contact relay also serves contacts of
    its contacts. They cannot read anything, and they reach only the person
    who parked.
- **A reservation joins once.** The circuit consumes it, and the parked side
  parks again.
- **The newest reservation for an id replaces an older one**, so a client
  that reconnects is not locked out by its own stale connection. Only
  holders of `C` (and the relay) can do this. For anyone else it is a denial
  of service against their own contact, never an impersonation, because the
  chat handshake is pinned.
- **While parked, the client must send nothing.** Any message ends the
  reservation.

## Limits

Every limit closes or refuses; none is advisory.

| Limit | Default | Field |
|---|---|---|
| open connections | 1024 | `rlMaxConnections` |
| per source address | 32 | `rlMaxPerAddress` |
| parked per client key | 64 | `rlMaxReservationsPerKey` |
| handshake and first request | 10 s | `rlFirstMessageSeconds` |
| reservation lifetime | 3900 s (one epoch + 5 min) | `rlReservationSeconds` |
| DATA per circuit, both ways | 64 MiB | `rlCircuitBytes` |
| circuit lifetime | 24 h | `rlCircuitSeconds` |
| circuit idle (no DATA) | 2 h | `rlIdleSeconds` |

These defaults are chosen for text chat and are open to review. A public
relay may need lower per-address limits and a proof of work on RESERVE if
floods appear (T04 section 11). Neither is implemented.

## What the relay and others learn

- **The relay** sees both clients' addresses, the timing and size of their
  traffic, and which reservation a join reaches: who talks to whom, though
  not by identity. At a public relay the parked client's key is fresh, so it
  is not linked to an identity. At a contact relay the parked client is the
  relay owner's contact, who already knows them. The joiner always uses a
  fresh key.
- **A network observer** next to the relay can correlate the two
  connections by timing (T04 residual risk; not addressed in the MVP).
- **The relay cannot** read or alter the chat, impersonate either side
  (pinned handshake), or reach a reservation without its id.

## Tests (`live-relay`, real localhost TCP)

| Test | What it checks |
|---|---|
| codec | strict decoding, including oversized and empty DATA |
| rid | determinism; separation by epoch, relay and capability |
| entry | round trips, including IPv6; malformed entries refused |
| circuit | 40000 bytes intact one way, a reply the other way, the reservation consumed, the close propagated |
| refusals | unknown id; a reservation joined twice; a wrong relay key fails the handshake |
| policy | a stranger may not park; anyone with the id may join |
| newest wins | the newer reservation takes over the id |
| per-key quota | parked connections per client key are capped |
| expiry | the reservation ends at its lifetime |
| byte budget | a DATA frame beyond the budget is not forwarded and the circuit ends (a budget spent across several frames is not tested yet) |
| first-message deadline | a silent connection is closed |
| pinned handshake | the real PQXDH/pinned handshake succeeds through a circuit; a pin to another identity fails |

## Open

- items 3 to 5 of M45.3;
- the test-network scenarios (two NATed clients through a relay on the
  WAN, a client without the id, a flood within quotas, no outbound
  connection from the relay);
- the independent review.
