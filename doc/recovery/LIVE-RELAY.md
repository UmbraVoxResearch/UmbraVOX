# Live relay (T04 package 1, MVP item 2)

Status 2026-12-17: the relay core (protocol, server, client) is written and
tested over localhost TCP (`live-relay` suite), and the client uses it
(item 3 of TODO M45.3, `TUI/RuntimeRelay.hs`, `relay-runtime` suite):

- **Presence hints.** `Network/PresenceHint.hs`: direct and via relay.
- **Parking.** One parked connection per relay, holding a list of rendezvous
  ids: one per accepted contact and, with requests set to card and a card
  made, one for the card's slot (`App/RelayPark.hs`).
- **Joining.** After the direct endpoints fail (`App/RelayJoin.hs`); a card
  request joins the card's slot at the relays its record names and those the
  user configured.
- **Inbound sessions** are accepted only from the slot's contact; a
  circuit on the card's slot only with the card's knock, then as the
  listener decides (a contact a session, otherwise a request).

**Removed 2026-12-28:** relaying for contacts (the option `relay_for_contacts`, Settings > Discovery > 8, the
relay offer in presence, parking at a relay a contact offered, and the relay's `RelayForKeys` policy). Contacts
had already stopped waiting there. The presence entry of the offer (version 3) still decodes and is ignored; the
tag is not reused. A configuration file that still holds the option starts the app, which says that the line is
ignored.

It is configured by the `relays` option
(configuration file or switches since S2, 2026-12-18; QUICKSTART). Open:

- the Settings screen controls;
- public relay mode (item 4);
- Fast/Private (item 5; since 2026-12-17 the privacy slider's stops);
- the test-network scenarios.

The independent review is **open** (owner).

This is relay protocol 2 ([STEP-1.md](STEP-1.md) section 1, 2026-12-27); nothing of the first protocol is kept.

Code: `src/UmbraVox/Network/LiveRelay/{Protocol,Circuit,Meeting,Places,Server,Client}.hs`. This is
not the offline mailbox of `Network/Relay.hs`, which stores messages, uses
the variable-time reference arithmetic and is excluded from the MVP.

Decisions it implements: package 1 and the relay modes, in
[OWNER-DECISIONS.md](OWNER-DECISIONS.md) "T04 connectivity" (2026-12-16) and
[T04-RELAY-OPTIONS.md](T04-RELAY-OPTIONS.md) sections 9, 11 and 13.

## How a relayed connection works

1. **Bob cannot be reached directly.** He keeps one connection open at a
   relay and parks a list of rendezvous ids on it (PARK), one per contact
   slot, filled with decoys to a multiple of 16.
2. **Bob's encrypted presence record for Alice names the relay** (`host:port#key`).
3. **Alice derives the same id and joins it** (CONNECT), using a fresh key.
4. **The relay tells Bob** (INCOMING, with the id and a token). Bob opens a
   second connection (ACCEPT token); the relay sends CONNECTED to both and
   forwards DATA both ways. The parked connection stays parked.
5. **Alice and Bob run the ordinary pinned chat handshake through the
   circuit.**
   - Alice pins Bob's fingerprint.
   - Bob accepts only the key of the contact whose slot the id belongs to.
   - The relay forwards only ciphertext.

## Protocol

**Transport.** TCP to the relay, then Noise IK with the client as initiator
and the relay's static key from the entry, with the prologue
`UmbraVox_relay_v2` (DHT nodes keep theirs). The relay is therefore
authenticated before anything is sent. Each message is one Noise frame,
using the DHT transport's 4-byte length-prefixed framing. The client's first
message is `version(1) = 3 || message`; another version is answered REFUSED
version, and the app says "Update needed". The prologue keeps its old name, so that
a version 2 relay can still give that answer.

| Message | Bytes | Meaning |
|---|---|---|
| CONNECT | `0x02` 1 to 3 ids of 32 | first message; the first id that is parked is joined |
| PARK | `0x06` n(1) n ids | first message or later on the parked connection; n = 16, 32 ... 240; replaces its list |
| PARKED | `0x87` | the list holds |
| INCOMING | `0x83` id(32) token(16) | somebody joined this id |
| ACCEPT | `0x07` token(16) | first message of a second connection |
| CONNECTED | `0x82` | to both sides of a circuit |
| PING / PONG | `0x08` / `0x88` | on the parked connection |
| HELPERS | `0x09` | on the parked connection, at most once a minute |
| HELPERS_ARE | `0x89` n(1) n entries, n <= 16 | entry = addrLen(1: 4 or 16) address port(2) relayKey(32) announceKey(32, zeros if unknown) |
| REFUSED | `0x8F` reason | quota, not allowed, unavailable, protocol, version |
| DATA | `0x10` 1–16384 bytes | circuit data |
| PUBLISH | `0x03` record (1–2048 bytes) | publish this signed record through your stem (D22-08; NODE-EXCHANGE.md section 4) |
| PUBLISHED | `0x84` | handed to a stem successor; arrival is not confirmed |
| REACH | `0x04` flags(1: bit 0 = list me) port(2) | first message of its own connection: dial me back |
| REACHED | `0x85` result(1) addrLen(1) address | result 1 and the 4 or 16 bytes dialled, else 0 and 0 |

| EXTEND | `0x0A` address(16, IPv4 mapped) port(2) relayKey(32) | first message only: connect me to this relay |
| EXTENDED | `0x8A` | the circuit to that relay is open; then DATA |
| TRANSIT | `0x0B` | first message only, from a relay: I forward one client |
| TRANSIT_OK | `0x8B` | accepted; then DATA holds the client's own Noise session, in which only CONNECT is taken |

The type bytes `0x05` and `0x86` are kept free. HELPERS_ARE names up to 16 relays, mixed from three shares:
those the relay's operator listed, those listed by REACH (at most 24) and those learnt from other relays (at
most 24; nothing fills this share yet).

## REACH

A relay asks another to check that it can be reached. It uses its relay key as its Noise static key on that
connection. The other relay dials the **source address of that connection** and no other, at the port named,
with a fresh key, and expects the asker's key there. Only then is the answer 1 and, with "list me", the asker
listed for 75 minutes (it asks again every 30). When a share is full a random entry of that share goes.

- Refused: ports below 1024 and every address that is not public (loopback, private, link-local, carrier NAT,
  multicast, documentation, reserved; IPv6 outside 2000::/3 and 6to4; the same inside IPv4-mapped IPv6).
- Every failure, a refused address or a limit included, is answered with the same bytes 5 s after the request.
- Checks: one at once and 3 an hour per source (IPv4; IPv6 /64), 4 at once and 30 a minute in all.
- The source is kept for that hour as a keyed tag; a listed address stays for its 75 minutes.

PUBLISH is a first message; the answer is PUBLISHED or REFUSED (protocol: not a fresh, well-signed presence
record; not allowed: a contacts-only relay, a client it does not park; quota; unavailable: no DHT node, fewer
than 3 networks or no successor answered), then the connection closes.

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

- **It never dials an address a client names.** Two things make it send:
  REACH, where it dials the asker's own source address (above), and PUBLISH,
  where its own DHT node gives the record to a successor it picked itself.
  It stores no record for a client. It keeps the hash of what it published for
  at most 300 s, and for 60 s the time and a tag of the source of each
  publication (not together with the hash); both are swept each second. It logs
  no addresses. It holds a client's address while the connection is open (the
  per-address limit), and after a publication a keyed tag of it for 60 s:
  HMAC-SHA-256 under 32 random bytes made at start and never stored, over the
  IPv4 address or the IPv6 /48. That is a pseudonym, not anonymity: who reads
  the relay's memory has the secret too.
- **Policy.** Anyone may park (public relay mode, item 4). Joining needs only the id.
- **One id names one parked connection**; the newest PARK holding it wins,
  so a client that reconnects is not locked out by its own stale
  connection. Only holders of `C` (and the relay) can do this. For anyone
  else it is a denial of service against their own contact, never an
  impersonation, because the chat handshake is pinned. A connection left
  without any id is shut down.
- **A join waits at most 8 s for ACCEPT**, decided in one STM transaction
  (`LiveRelay/Meeting.hs`): the acceptor takes the token or the joiner gives
  it up, never both. At most 2 joins wait per id and 16 per parked
  connection; the app keeps the same limits for what it accepts, counting
  the handshake, which has a time limit of 30 s.
- **The order of CONNECTED** (finding of 2026-12-17): it goes to the joiner
  before it goes to the acceptor, so the acceptor's first DATA never
  overtakes it.
- **A connection is closed only by its own thread** (finding of
  2026-12-19, TODO list E: the rare failures of the fast-join rounds).
  The session thread that reads a connection is the one that closes it;
  every other thread that ends a connection (the other side's pump, a
  replacing PARK, the sweeper, a stopping relay) calls `shutdownChannel`: `shutdown(SHUT_RDWR)`, which wakes a
  blocked reader with the end of the stream and fails a blocked send,
  and leaves the socket open for its owner. A socket closed under its
  reader can have its descriptor number reused, and the reader, woken
  by the IO manager, then reads the new connection (the hazard D5 found
  for UDP). `closeChannel` takes the channel's send lock, so a send in
  progress from another thread has ended before the socket goes; if the
  send does not end within 1 s, it shuts the connection down first, which
  fails the send.
  `TransportHandle.thShutdown` is the transport's side of this rule.
- **Circuit reads are exact.** A circuit's `recv n` returns exactly `n`
  bytes unless the circuit ends, like the TCP transport. The handshake and
  session framing rely on that, and a message larger than one DATA frame
  would otherwise be read short.
- **One table of open connections and one sweeper** end what is past its
  first-message deadline, silent limit or circuit limit.
- **Handshakes through a circuit are bounded at 30 s on both sides**; a
  join has 20 s from the first connect to CONNECTED, a whole dial 45 s.

## Limits

Every limit closes or refuses; none is advisory.

| Limit | Default | Field |
|---|---|---|
| base pool: open connections, all addresses | 1024 | `rlPlaces` |
| base pool: per source address | 32 | `rlPlaces` |
| surplus pool, all addresses (parked or joined only) | 512 | `rlPlaces` |
| surplus pool: per source address | 224 | `rlPlaces` |
| base places parked or joined connections leave to new ones | 8 | `rlPlaces` |
| handshake and first request | 10 s | `rlFirstMessageSeconds` |
| parked connection without a message | 180 s | `rlParkedSilentSeconds` |
| a join waiting for ACCEPT | 8 s | `rlJoinWaitSeconds` |
| sending CONNECTED to both sides | 8 s | `rlAcceptSeconds` |
| a parked connection taking INCOMING | 2 s | `rlIncomingMillis` |
| between two HELPERS | 60 s | `rlHelpersSeconds` |
| joins waiting, per id / per parked connection | 2 / 16 | `Meeting` |
| DATA per circuit, both ways | 64 MiB | `rlCircuitBytes` |
| circuit lifetime | 24 h | `rlCircuitSeconds` |
| circuit idle (no DATA) | 2 h | `rlIdleSeconds` |
| EXTEND: circuits, all / per source / per source and target network | 256 / 24 / 8 (home 16 / 6 / 4) | `RelayLimits` |
| EXTEND per source address per minute | 30 (home 10) | `RelayLimits` |
| EXTEND, answer to every failure behind the relay | at 8 s | `RelayLimits` |
| TRANSIT: circuits, all / per relay address | 256 / 64 (home 32 / 16) | `RelayLimits` |
| records published per source address (IPv4; IPv6 /48) per 60 s | 64 | `rlPublishPerSource` |
| records published for all clients per 60 s | 100 | `rlPublishTotal` |
| REACH per source / in all | 1 at once, 3 an hour / 4 at once, 30 a minute | `rlReach` |
| REACH deadline | 5 s | `rlReachDeadlineUs` |
| a learnt helper stays listed | 75 min | `rlHelperEntrySeconds` |
| helpers listed by REACH, one network (IPv4 /16, IPv6 /32) | 2 | `networkMax` |
| messages of a parked connection | 30 at once, 30 a minute, then closed | `rlControlPace` |

**A helper on a home line** (`homeRelayLimits`; starting values, to be measured).
What is not named is as above.

| Limit | Home | Field |
|---|---|---|
| connections: base / surplus; per address; reserve | 96 / 32; 12 and 20; 4 | `rlPlaces` |
| parked connections, all | 64 | `rlParkedTotal` |
| circuits, all | 32 | `rlCircuitsTotal` |
| DATA per circuit | 32 MiB | `rlCircuitBytes` |
| pace per circuit, both ways | 16 KiB/s, burst 256 KiB | `rlCircuitPace` |
| pace, all bytes in and out (what is passed on: half) | 256 KiB/s, burst 512 KiB | `rlTotalPace` |
| all bytes a day, in and out; of one source | 1 GiB; 100 MiB | `rlDayBytes` |
| new connections of one source | 60 at once, 30 a minute | `rlHandshakePace` |
| one source (IPv4 address, IPv6 /48) | a quarter of the parked places and of the circuits | `rlHomeRules` |
| PUBLISH | refused | `rlPublishPerSource`, `rlPublishTotal` |

From 80 % of a day's bytes no new park or join is taken (for the source, or for all); from 90 % of the total
no DATA is passed on and no connection is taken: the rest is for the messages of parked connections. At 100 %
everything ends until the next day. A day is 86400 s of the process's monotonic clock; the counts are in
memory only. Every byte is counted, the handshake included.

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
holds one parked connection per relay, and circuits beside it.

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
- **The client** sends PING every 75 s (15 s either way), takes 180 s of
  silence as the loss, and parks again after 2 s, doubling to 60 s, spread
  over half to one and a half times that. It sends a new list on the same
  connection at each epoch and when contacts or cards change, and still
  knows the slots of the list before. A lock or Quit ends the parked
  connections and the accepting of joins in progress.

These defaults are chosen for text chat and are open to review. A public
relay may need lower per-address limits and a proof of work on PARK if
floods appear (T04 section 11). Neither is implemented.

## What the relay and others learn

- **Publication:** a client that asks a relay to publish a record shows it its address together with the record
  and its key. Every configured relay that is asked may see the record next to the address, even when it
  refuses. The nodes that store the record do not see the client's address.
- **Two relays in a row** (the usual case, [TWO-RELAYS.md](TWO-RELAYS.md)): the joiner's relay sees the joiner's address,
  the other relay, times and sizes, but no id. The parked client's relay sees that client's address, the id and the first
  relay's address. Neither sees both clients' addresses. Two relays that work together do.
- **One relay** (the contact's relay is also the only one of the joiner's own that answers, or a proxy forbids looking its
  name up) sees both clients' addresses, the timing and size of their
  traffic, how many ids a client parks (in steps of 16), and which id a join reaches: who talks to whom, though
  not by identity. At the relay the parked client's key is fresh, so it
  is not linked to an identity. The joiner always uses a fresh key.
- **A network observer** next to the relay can correlate the two
  connections by timing (T04 residual risk; not addressed in the MVP).
- **The relay cannot** read or alter the chat, impersonate either side
  (pinned handshake), or learn which contact an id stands for.

## Tests (`live-relay`, real localhost TCP)

| Modules | What they check |
|---|---|
| `LiveRelay` | rid, entries, circuits, refusals, byte budget, deadlines, pinned handshake, shutdown waking a reader |
| `RelayCodec` | strict decoding of every message, the version byte |
| `RelayClose` | closing never hangs behind a blocked send |
| `RelayMeeting` | the tables: newest wins, the limits of waiting joins, expiry against accept |
| `RelayServe` | lost and taken-over connections, late and stalled peers, stopping, HELPERS, refused first messages |
| `RelayPublish`, `LiveRelayLimits` | publication; the connection places |
| `RelayReach` | REACH and its failures, the listed helpers, the home caps, pace and day limit |

## Client tests (`relay-runtime`, real identity stores and TCP)

- Bob parks for his slot with Alice, and his presence names the relay; Alice
  reaches Bob only through the relay, with a session on each side.
- One parked connection for any number of contacts; a contact added, and the
  next epoch, change the list on the same connection; two joins at once.
- A lock closes the parked connection; a stop ends a join still in its
  handshake; a restarted relay is parked at again; two silent joins on an id
  do not shut out another contact.
- Carol, holding the slot's capability, is refused by Bob's contact binding.
  A pin to another identity fails.
- A relay of another version: the app says that an update is needed.
- The card's slot: nothing parked with requests none; a stranger without the
  card refused; the request arrives by card, also in relay-only; blocking
  and accepting.

Hints travel in presence over the DHT in `presence-sync`.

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
- **Limits for strangers.** Parked clients use fresh keys; the per-address and global limits
  are what bound a stranger. A proof of work on PARK is not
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
| Parking | the configured relays, else the own relay | the configured relays, else the own relay |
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
- **Parking** (`App/RelayPark.hs`, `cardParkInputs`): with requests
  set to card and a card made, at each relay in use, with a fresh key,
  counted in the padding
  (`paddedSlotCount (contacts + 1)`). Replanned at once when a card is
  made (`nudgeRelayRuntime` from the card prompt).
- **Accepting** (`acceptCard` in `App/RelayPark.hs`): the handshake under the current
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
  PARK wins): denial of service against the owner by someone the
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
- **One list holds at most 240 ids**; with more contacts the app says how
  many cannot reach the user through a relay.
- **Settings** (Settings > Discovery, 7 relays)
  apply at once and restart the parking workers; they last for the session
  (TODO M45.3 3c; only rich text and the persistence choice are saved
  today).

## Open

- 3c of M45.3 (persisted settings);
- the test-network scenarios (two NATed clients through a relay on the
  WAN, a client without the id, a flood within quotas, no outbound
  connection from the relay);
- the independent review.
