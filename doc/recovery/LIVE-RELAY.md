# Live relay (T04 package 1, MVP item 2)

> **Owner amendment 2026-12-18 — MVP-S01–S12 and MVP-BUILD-01:** The first production MVP is Linux x86-64 terminal, live one-to-one text, locally generated identity, accepted/pinned contacts with separate optional independent verification, unified signed card/QR/link and explicit requests, reciprocal discovery, opt-in LAN/DHT, automatic permitted direct/relay, simple settings, replaceable signed bootstrap and no central registry. Normal product builds must generate validated distributables for every supported target in repository-root `dist/`, without automatically publishing. The later decisions supersede conflicting earlier first-MVP UX/authorization instructions; D06-C, prior technical/assurance rules, deferred scope and all original charter goals remain.  [Binding execution plan](FINISH-PRODUCTION-MVP.md). Existing technical/historical content below is retained; it is not evidence of new implementation.

Status 2026-12-17: the relay core (protocol, server, client) is written and
tested over localhost TCP (`live-relay` suite), and the client uses it
(item 3 of TODO M45.3, `TUI/RuntimeRelay.hs`, `relay-runtime` suite):

- **Presence hints.** `Network/PresenceHint.hs`: direct, via relay, relay
  offer.
- **Parking.** One reservation per (relay, verified contact slot), parked
  again at each epoch; and, with requests set to card and a card made, one
  per configured relay for the card's slot (A5, 2026-12-19; "The card's
  slot" below).
- **Joining.** After the direct endpoints fail; a card request joins the
  card's slot at the relays its record names and those the user configured.
- **Inbound sessions** are accepted only from the slot's contact; a
  circuit on the card's slot only with the card's knock, then as the
  listener decides (a contact a session, otherwise a request).
- **Relaying for contacts.**

It is configured by the `relays` and `relay_for_contacts` options
(configuration file or switches since S2, 2026-12-18; QUICKSTART). Open:

- the Settings screen controls;
- public relay mode (item 4);
- Fast/Private (item 5; since 2026-12-17 the privacy slider's stops);
- the test-network scenarios.

The independent review is **open** (owner).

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
| PUBLISH | `0x03` record (1–2048 bytes) | publish this signed record through your stem (D22-08; NODE-EXCHANGE.md section 4) |
| PUBLISHED | `0x84` | handed to a stem successor; arrival is not confirmed |

PUBLISH is a first message; the answer is PUBLISHED or REFUSED (protocol: not a fresh, well-signed presence
record; not allowed: a contacts-only relay, a client it does not park; quota; unavailable: no DHT node, fewer
than 3 networks or no successor answered), then the connection closes. A relay that does not know it closes
without an answer, which the client takes as refused. Type bytes are T01/T03 values.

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

- **It never dials where a client says.** The one thing that makes it send is
  PUBLISH: its own DHT node gives the record to a successor it picked itself.
  It stores no record for a client. It keeps the hash of what it published for
  at most 300 s, and for 60 s the time and a tag of the source of each
  publication (not together with the hash); both are swept each second. It logs
  no addresses. It holds a client's address while the connection is open (the
  per-address limit), and after a publication a keyed tag of it for 60 s:
  HMAC-SHA-256 under 32 random bytes made at start and never stored, over the
  IPv4 address or the IPv6 /48. That is a pseudonym, not anonymity: who reads
  the relay's memory has the secret too.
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
- **Message order** (findings of 2026-12-17, both found by `relay-runtime`
  as an intermittent stall and fixed):
  - RESERVED is sent before the reservation can be joined, so INCOMING
    never arrives ahead of it.
  - CONNECTED goes to the joiner before INCOMING goes to the parked side,
    so the parked side's first DATA never reaches the joiner ahead of
    CONNECTED.

  `testFastJoin` (20 immediate joins) guards both.
- **A connection is closed only by its own thread** (finding of
  2026-12-19, TODO list E: the rare failures of the fast-join rounds).
  The session thread that reads a connection is the one that closes it;
  every other thread that ends a connection (the other side's pump, a
  replacement reservation, the expiry of a reservation, the circuit's
  watchdog) calls `shutdownChannel`: `shutdown(SHUT_RDWR)`, which wakes a
  blocked reader with the end of the stream and fails a blocked send,
  and leaves the socket open for its owner. A socket closed under its
  reader can have its descriptor number reused, and the reader, woken
  by the IO manager, then reads the new connection (the hazard D5 found
  for UDP). `closeChannel` holds the channel's send lock, so a send in
  progress from another thread has ended before the socket goes.
  `TransportHandle.thShutdown` is the transport's side of this rule.
- **Circuit reads are exact.** A circuit's `recv n` returns exactly `n`
  bytes unless the circuit ends, like the TCP transport. The handshake and
  session framing rely on that, and a message larger than one DATA frame
  would otherwise be read short.
- **Handshakes through a circuit are bounded at 30 s on both sides.**

## Limits

Every limit closes or refuses; none is advisory.

| Limit | Default | Field |
|---|---|---|
| base pool: open connections, all addresses | 1024 | `rlPlaces` |
| base pool: per source address | 32 | `rlPlaces` |
| surplus pool, all addresses (parked or joined only) | 512 | `rlPlaces` |
| surplus pool: per source address | 224 | `rlPlaces` |
| base places parked or joined connections leave to new ones | 8 | `rlPlaces` |
| parked per client key | 64 | `rlMaxReservationsPerKey` |
| handshake and first request | 10 s | `rlFirstMessageSeconds` |
| reservation lifetime | 3900 s (one epoch + 5 min) | `rlReservationSeconds` |
| DATA per circuit, both ways | 64 MiB | `rlCircuitBytes` |
| circuit lifetime | 24 h | `rlCircuitSeconds` |
| circuit idle (no DATA) | 2 h | `rlIdleSeconds` |
| records published per source address (IPv4; IPv6 /48) per 60 s | 64 | `rlPublishPerSource` |
| records published for all clients per 60 s | 100 | `rlPublishTotal` |

The client key is not counted or kept (a client makes a fresh one each time). A source that cannot be told
apart is one source, "unknown". Two sources can still use up the total; others are refused and try again.
Capacity: about 15 users with 100 contacts each per announce period of 900 s. A publication round goes in a new
random order each time, so a limit does not refuse the same contacts every round.

A record published once by this relay is refused for 300 s when a stem brings it back. A path comes back after
a few hops of well under a second each (a hop ends it with probability 0.1; the relays' fail-safes send a
`Store`, not a `StemStore`, within 14 s); 300 s is some hundreds of hops. No strict bound exists. After that,
the same bytes are a stranger's record like any other.

Publishing needs the relay's DHT node: `relay_publish = on` (off by default; already on with
`relay_announce = on`), with `dht_bootstrap` and `relay_dht_port`. Without the announcement the relay is not
listed, but other DHT nodes see its address, it answers and stores for them, and the 3-network rule applies.

**Many clients behind one address (finding WF-05, 2026-12-22).** A client
parks 16 slots per relay (32 above 16 contacts), so 32 places per address
let two clients behind one NAT use them up: neither could join, a third got
nothing (`live-relay`, "clients behind one address").

- Every connection is accepted into the base pool (1024, 32 per address).
- Once its first message has it parked or joined, it stays there while the
  address has at most 24 such connections in it; beyond that it moves to the
  surplus pool (512, 224 per address). With no surplus place it keeps its
  base place. One address holds at most 256.
- **Filling the base pool still takes 32 addresses.** Three addresses can
  use up the surplus; every other address then has the 32 it had before.
- **Unfinished handshakes** hold base places only, each for at most the 10 s
  first-message deadline. They take no place from a parked or joined
  connection, but someone at the same address (another host behind the NAT)
  can keep its free base places busy and so delay that address's new
  connections. With the surplus free, at least 8 places are theirs to
  contest; with the surplus gone, parked connections can take all 32.
- **An address** is an IPv4 address (also as mapped into IPv6) or an IPv6
  /64 (`Network/LiveRelay/Places.hs`; one parser for places and publication
  limits, fed the transport's `tcp:host:port` text). The direct listener
  counts its 5 connections per source the same way.
- **Descriptors.** 1536 places need 1792 open files (256 are left to the
  rest of the process). At start the relay raises its soft limit that far if
  the hard limit allows, else it shrinks the pools, the surplus first (at
  a hard limit of 1024: 768 base, no surplus). A listener that runs out of
  descriptors can stop accepting (`Network/Transport.hs`, `forkAccept`; from
  reading the code, not reproduced; open).
- **The client** parks again after 2 s, doubling to 60 s, spread over half to
  one and a half times that.

These defaults are chosen for text chat and are open to review. A public
relay may need lower per-address limits and a proof of work on RESERVE if
floods appear (T04 section 11). Neither is implemented.

## What the relay and others learn

- **Publication:** a client that asks a relay to publish a record shows it its address together with the record
  and its key. Every configured relay that is asked may see the record next to the address, even when it
  refuses. The nodes that store the record do not see the client's address.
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
| shutdown wakes the reader | from another thread, `shutdownChannel` wakes a reader blocked in `recvMsg` with the end of the stream, its next send fails, the peer sees the end of the stream, the socket stays open until its owner's `closeChannel` closes it (the rule of 2026-12-19 above) |

## Client tests (`relay-runtime`, real identity stores and TCP)

- Bob parks for his slot with Alice, and his presence names the relay.
- Alice reaches Bob only through the relay, with a session on each side.
- Bob parks again after the join.
- Carol, holding the slot's capability, is refused by Bob's contact
  binding.
- A pin to another identity fails.
- Carol's relay for contacts is offered in her presence. A stranger may
  not park there; her verified contact may, with his identity key.

Hints travel in presence over the DHT in `presence-sync` (direct endpoints
and a relay; the rendezvous leg carries the direct endpoints only).

The card's slot (A5, `testCardSlot`, relay on 19451):

- requests none (the default): a card alone parks nothing; requests card:
  the card's slot, padded to 16, with no contact, at the configured relay;
- a stranger holding the slot's capability but not the card (a random
  knock) is refused and no request appears;
- a relay-only holder without a relay is refused with a status; with the
  relay configured, in relay-only on both sides, the request arrives by
  card, out of the session list, and the holder's row is pending with the
  card's token;
- blocking a card request closes it, and the blocked key gets none again;
- accepting makes the holder's row accepted through the circuit; the slot
  is parked again after the joins.

## Public relay mode (item 4)

```
umbravox relay --key-file PATH [--port N] [--host HOST]
```

This is the same program, run as a headless relay for anyone who
configured its entry (`Runtime/RelayNode.hs`, owner decision 2026-12-16,
T04 section 13).

- **What it does not do.** It never opens or unlocks the identity store,
  loads no contacts and starts no chat.
- **Its only secret is the relay key**, kept in its own file:
  - created with mode 0600 from the first byte (O_CREAT|O_EXCL), never
    written and then restricted;
  - a file readable by group or others is refused, so is a malformed one;
  - an existing key is never overwritten.
- **It prints its entry** (`host:port#key`, the host from `--host`) for the
  operator to share. It is announced nowhere unless `relay_announce = on`
  (N1, off by default; owner decision 2026-12-17; NODE-EXCHANGE.md section
  5 "N1 built"): then, with `relay_host` and `dht_bootstrap` (otherwise the
  start is refused), the relay runs a DHT node of its own (a fresh key per
  boot, `relay_dht_port`) that publishes the entry every 15 minutes as a
  signed record; the start prints the warning that the address and key
  are then public and that the process then also serves DHT requests for
  other nodes and stores their sealed records and relay announcements.
  Clients list the announced relays (Settings > Discovery
  > 6) and use one only after the user adds it; the handshake checks the
  key the entry names.
- **Policy:** `RelayPublic`, with the default limits.
- **Limits for strangers.** The per-key limit gives no protection here,
  since parked clients use fresh keys; the per-address and global limits
  are what bound a stranger. A proof of work on RESERVE is not
  implemented (T04 section 11: only if floods appear).
- **Tests** (`relay-runtime`):
  - arguments;
  - the key file is created 0600 and reloads to the same key;
  - a file readable by others is refused;
  - a malformed file is refused and not overwritten;
  - a stranger parks and another joins at a started node;
  - the announcement is off by default and refuses the start without a
    host to announce, then without a bootstrap node (N1; the record, the
    listing and the client are suite `relay-announce`).

## Fast and Private (item 5)

Owner decisions of 2026-12-16 and 2026-12-17 (`OWNER-DECISIONS.md`, "T04
connectivity"); code in `TUI/RuntimeReach.hs`, guards in `RuntimeNetwork`,
`RuntimeCommand`, `RuntimeSettings` and `Network/Listener`.

Since 2026-12-17 Fast and Private are stops of one setting, the privacy
slider (`OWNER-DECISIONS.md` "Reach modes: one slider" and "Slider names,
defaults and switches"): Twilight and Dusk (the default; earlier Selective
and Chaste) reach contacts as "Fast" below, and differ only in who may
connect in; Penumbra (earlier Private) is unchanged.
The `reach` option takes `penumbra`, `dusk` or `twilight`; Settings >
Security > c moves the slider. Umbra is reserved (deferred: hiding the
address and pairing from the relay too).

| | Fast (Twilight, Dusk) | Penumbra |
|---|---|---|
| Reaching a contact | presence (DHT, rendezvous), invitation endpoints, then its relays | only the relays it is known to wait at; no lookup, no endpoint dialled |
| Presence | published (DHT and rendezvous when on) | nothing published anywhere |
| DHT, mDNS, peer exchange | off until the user turns them on | paused; turning them on is refused |
| Direct connections | in and out | none: typed addresses refused, the listener closes every inbound connection |
| Parking | configured relays and relays verified contacts offer | configured relays only (a relay a contact runs would show it our address) |
| Invitation | advertised endpoints | no address |

- **Turning Penumbra on** needs a configured relay (refused otherwise,
  nothing changes). It stops the DHT, presence, mDNS and peer exchange,
  closes every direct session (a system line in its history says so) and
  reconnects their contacts through relays.
- **Any stop change** turns the DHT and LAN switches off (owner decision
  2026-12-17); leaving Penumbra turns nothing on. Moving to a stricter stop
  closes the sessions that are not with a contact.
- **At start:** the stored stop, then the `reach` option, applies
  before any network start. An unknown value, a stop the build does not
  offer, Penumbra without
  a relay, or a malformed `relays` entry stops the start
  (status 2), never a silent wider stop.
- **Settings:** Settings > Security > c (the slider); without a relay,
  Penumbra is refused and the slider moves on past it.
- **The path is shown:** the chat separator reads `[direct]` or
  `[via relay host:port]`, and the contact list marks a relayed session
  `[R]`.
- **Where a contact's relays come from (item 5B, owner decision
  2026-12-17).** Penumbra reaches a contact only through these:
  - **its invitation:** version 3 carries up to 4 relays, inside the signed
    body; we put our configured relays in every invitation we make;
  - **a relay notice:** sent in every session pinned to a verified
    contact, and again when the relays change (`SESSION-CONTROL.md`);
  - **its presence**, resolved in Twilight and Dusk.

  The first two are kept per contact in the identity store (payload
  version 4); presence is kept for the run.
- **Privacy limits, as the UI states them:** the relay sees your address
  and whom you talk to. Joining a contact through the relay it waits at
  shows your address to that relay's operator, whom the contact chose.
- **Tests** (`reach-mode`):
  - parsing;
  - Penumbra refused without a relay;
  - mDNS, peer exchange and the DHT stopped and refused; a stop change
    turns the LAN and DHT switches off;
  - typed addresses refused, and the Penumbra listener takes no connection;
  - a switch closes the direct session (shown `[direct]` before);
  - a Penumbra invitation without an address;
  - Penumbra reaches a contact through its relay (shown
    `[via relay 127.0.0.1:…]`), and with no relay known it dials nothing.

## The card's slot (A5, part 2, 2026-12-19)

The relay path of a card request (`CONTACT-CARD.md` section 3, "The card's
slot"; review R03). Design and code:

- **Slot.** The card reach capability (every holder of the card derives
  it) used with the rid derivation above: `rid = deriveRid C_card relayKey
  epoch`. **A T04 value open for review.** A holder joins it and knocks
  with the card; the relay learns what it learns of any circuit.
- **Parking** (`RuntimeRelay.reconcile`, `cardParkInputs`): with requests
  set to card and a card made, at each relay the user configured (never
  one a contact offered: a decoy takes the slot's place there, so the
  count stays the same), with a fresh key, counted in the padding
  (`paddedSlotCount (contacts + 1)`). Replanned at once when a card is
  made (`nudgeRelayRuntime` from the card prompt).
- **Accepting** (`acceptCardRelayed`): the handshake under the current
  card's knock alone; a circuit of a replaced card meets no entry. Then
  `Network.Listener.inboundDecision`, the listener's rule (blocked key
  refused, contact a session, else a request when requests are set to
  card, else refused), and the listener's registration
  (`registerRequestInbound`, `registerInboundPeer`) through the TUI
  callbacks, under the lock generation. The rule is read from the request
  setting, not the reach mode, so relay-only with requests card takes card
  requests through relays (its listener takes no direct connection).
- **Joining** (`joinCardViaRelays`, `dialCard` → `cardViaRelays`): the
  relays of the card's reach record (Fast only) and those the user
  configured; relay-only joins only its own; direct only joins none. The
  circuit's handshake is the card's knock, pinned to the card's keys.
- **Residual:** a card holder can park in the card's slot too (newest
  reservation wins): denial of service against the owner by someone the
  owner gave the card, never impersonation (threat model A66).

## Limits of the client integration

- **Parking happens only for verified contacts with a capability, and for
  the card's slot with requests set to card and a card made.** A contact
  is one whose invitation we imported; an inviter who never imported the
  invitee's invitation has no slot to park for, the same rule as presence.
- **The card's slot parks at configured relays only** and is joined by a
  holder only at the relays the record names or the holder configured:
  two relay-only users meet at a relay both configured (none is shared by
  default until A6's replaceable defaults exist).
- **At a contact's relay, at most 64 contacts per client** (its per-key
  limit), since we park there with our identity key.
- **A contact relay that is not reachable** is offered but cannot help.
  The offer uses the first advertised host.
- **The relay for contacts gets a new relay key at every start** (or change
  of its port). Contacts learn it from the next presence round, so a
  contact holding the old offer fails to reach it until then.
- **Settings** (Settings > Discovery, 7 relays and 8 relay for contacts)
  apply at once and restart the parking workers; they last for the session
  (TODO M45.3 3c; only rich text and the persistence choice are saved
  today).

## Open

- 3c of M45.3 (persisted settings);
- the test-network scenarios (two NATed clients through a relay on the
  WAN, a client without the id, a flood within quotas, no outbound
  connection from the relay);
- the independent review.
