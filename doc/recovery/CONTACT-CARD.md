# Contact cards, requests and the stops (AT-06 rebuilt on the knock)

> **Owner amendment 2026-12-18 — MVP-S01–S12 and MVP-BUILD-01:** Historical v1 card/stops and W1–W9 are implementation context. MVP-S03–S06/S08 supersede inconsistent behavior: one card, explicit acceptance, accepted/pinned chat, separate verification, reciprocal private capabilities, no Glare auto-accept. All knock/transcript and review requirements retained. Use the new plan; do not implement a legacy exception as the first MVP. [Binding execution plan](FINISH-PRODUCTION-MVP.md). Existing technical/historical content below is retained; it is not evidence of new implementation.

Status: design, 2026-12-18; the card reach record of section 3 built
2026-12-19 (A5, part 1) and its relay path, the card's slot (A5, part 2:
a card request through a relay, relay-only first contact; lane A,
uncommitted when written). Owner decisions:
`OWNER-DECISIONS.md` "Contact cards, Daylight and Glare (DECIDED
2026-12-18)".

> **MVP-S08 (2026-12-18), implemented:** the named stops are replaced by two
> settings kept in the encrypted identity store: `requests` none (default) |
> card, and `relay-only` off (default) | on (the old Penumbra, every
> protection kept). The internal reach mode is derived from them (relay-only
> is Penumbra, card requests Twilight, none Dusk). Daylight and Glare are
> gone (sections 2 and 5 below are history): a knock is required in every
> setting, a stranger with neither a contact's nor the card's knock is
> refused before a byte is sent, and a typed address that is no contact's is
> refused everywhere (no trust on first use). A stored stop migrates once:
> penumbra -> relay-only on, dusk -> none, twilight -> card, daylight and
> glare -> none with a one-time notice, unknown -> the default with a
> notice. Tests: `privacy-switches` (migration, names, codes),
> `reach-mode` (relay-only is the old Penumbra), `hardening-tcp`
> (testCardRequestAccepted, testRequestBlocked, testCardRequestInTwilight,
> testTrustOnFirstUse, testKeyChangeRefused, testUnknownPeerRefusedByDefault),
> `tui-sim-dialogs` (the Privacy panel). Replaces the work items
W2-W5 of `UNVERIFIED-CONTACTS.md` where they assumed a responder that
answers strangers; W1 and W6-W9 stand, adjusted below.

## 1. Why

The version 3 handshake (list F, `HANDSHAKE-V3.md`) closes a first message
without a contact's knock before a byte is sent, unless the stop is
Daylight. AT-06 (2026-12-17) wanted strangers to reach a user: TOFU on a
typed `host:port`, contact requests, `fingerprint@host:port`. A stranger has
no knock key, and a fingerprint is a hash, so none of these could reach a
knock-protected user. Owner, 2026-12-18: option B (a contact card) for the
stranger who was given one; Daylight in every build with requests; a new
stop, Glare, in every build, that accepts strangers automatically.

## 2. The stops (strictest first) — history since MVP-S08

The two settings (MVP-S08): `requests` none | card, `relay-only` off | on.

| Setting | Who can reach me | Unknown peer |
|---|---|---|
| requests none (default), relay-only off | contacts | refused (no reply without a contact's knock) |
| requests card, relay-only off | contacts, plus holders of my current card | a card holder arrives as a **request**; anyone else refused |
| relay-only on, requests none | contacts, through relays only; no direct connection in | refused |
| relay-only on, requests card (since A5, 2026-12-19) | contacts through relays only, plus holders of my current card through a relay I configured (the card's slot, section 3); no direct connection in | a card holder arrives as a **request** through the relay; anyone else refused |

There is no setting for requests from anyone or from nearby users. The
former table:

| Stop | Who can reach me | Unknown peer | Builds |
|---|---|---|---|
| Umbra | reserved (deferred) | | none |
| Penumbra | contacts, through relays only | refused | all |
| Dusk (default) | contacts | refused (no reply without a contact's knock) | all |
| Twilight | contacts, plus holders of my current card | a card holder arrives as a **request** | all |
| Daylight | contacts, plus anyone | anyone arrives as a **request**; no knock needed | all (was development only) |
| Glare | anyone | **accepted at once**, marked UNVERIFIED | all; selecting it asks y/N with a warning |

What a scanner learns: nothing in any setting (zero bytes without a
contact's or the card's knock; the Daylight and Glare bundle is gone).

## 3. The contact card

A card is a signed, shareable object, written as a `umbravox://card#`
link (`doc/URI-FORMAT.md`, base64url; `Identity/Card.hs`). Version 2 (A7
part 4a, D22-03, D22-14, owner answers of 2026-12-22). **Every new wire
value and the `card.until` setting are open for T01/T03 review before wire
freeze.**

```
"UVCARD" (6)                magic
0x02                        version (1 and the hex link form are refused)
0x01                        network; every other value is refused
Ed25519 public key (32)
X25519 public key (32)
token (16)                  random; New card makes another
issued (4), expires (4)     Unix minutes, big-endian
name length (1) || name     printable ASCII, at most 64 bytes
endpoint count (1)          at most 4; each: hostLen (1) || host || port (2, big-endian)
signature (64)              Ed25519 over "UmbraVOX-card-v2" || all of the above
```

At most 512 bytes; decoding is strict (a re-encoding must give the same
bytes) and no field is shown before the signature verifies. A host is made
of letters, digits, `.`, `:` and `-`. The user has one current card.

**Dates.** A lifetime of 1, 7, 14 (default), 30 or 90 days. A decoder
refuses `expires <= issued` or more than 90 days between them. A first
request needs `issued <= now + 10 min` and `now <= expires + 10 min`;
otherwise the holder is told the card's date and this device's date, and
nothing is stored or sent. Since an accepted card is dated at most 10
minutes ahead, no honest decoder accepts one that lasts more than 90 days
and 20 minutes from then. Existing contacts are not affected.

**Each showing is a new issue.** Opening Share My Card (and choosing a
lifetime) signs the card with `issued = now` and the same token; its pages
(and, in part 4b, the QR view, copy and save) are the same bytes. The owner
keeps, per token, the latest expiry issued (`card.until` in the encrypted
store's settings), which only moves forward, and accepts the token until
then. A shorter lifetime does not end earlier copies; **New card** (a new
token) ends all of them. A stored expiry more than 90 days ahead of the
owner's clock (the clock is or was wrong) is not honoured and not
overwritten: the screen says so and offers New card.

Residuals: a modified client can use an old copy for as long as the owner
keeps showing the card (the knock proves the token, not a date); an owner
whose clock is behind issues cards that holders see as older than they are;
a clock that is ahead dates cards in the future, which holders refuse until
that time comes; a published reach record lives up to an hour past the
expiry (its knock is refused).

**Addresses.** Private, unique-local, link-local, shared (100.64/10) and
`.local` addresses are shown as "local network", unticked; only ticked ones
are stored and dialled, and a local address in the owner's reach record is
used only if the same one was ticked in the card. Unspecified, multicast,
reserved, malformed numeric and (without `allow_loopback`) loopback hosts
are refused. A host name is shown as written, not resolved for the preview;
when dialled it is resolved and only a public address is used; nothing is
resolved while a dial is not allowed (offline, relay-only, locked,
blocked). An IPv6 address that carries an IPv4 one (mapped, compatible,
NAT64 64:ff9b::/96, 6to4) is judged by it; 64:ff9b:1::/48 and fec0::/10 are
local, Teredo is refused. A relay named by the owner's reach record follows
the same rule unless the user configured that same relay (host, port and
key). A card whose addresses are all unticked uses the lookup and relays as
usual.

Residual: the stored host names of **accepted** contacts are resolved and
dialled as before, without this check.

**Card knock.** `cardKey = HKDF-SHA256(ikm = token, salt = X_R, info =
"UmbraVOX-card-knock-v1")`, 32 bytes. The knock is the existing `knockMac`
under `cardKey`, with the initiator's identity key left empty (the
responder does not know it yet; the card is a bearer token). The responder
holds the current card as one more knock entry while requests are set to
card (Twilight), so the scan stays constant-work (R5) and a card knock is
replay-checked and time-checked like any other (R2, R3).

**What a card gives.** A request, nothing more: the holder's identity comes
in message 3 (with the P2 certificate), and the user decides. A card does
not carry a presence capability or relays: a request goes to the address
its owner publishes under the card's reach record (next paragraph), then
to the card's addresses, then (since A5, 2026-12-19) through a relay: the
card's slot below, at the relays the record names and those the holder
configured (in relay-only, only the holder's own).

**Card reach record (WF-06, review R03; A5, 2026-12-19).** A card's
addresses are fixed when it is made, and a card made without one (no
`advertised_endpoint` yet) or after a move could not start a request
("no address to connect to"). The owner now also stores their current
advertised addresses under a slot that every holder of the card can compute,
on the DHT the user opted into:

```
capability = HKDF-SHA256(salt = X_owner, IKM = token, info = "UmbraVOX-card-reach-v1", 32)
```

The capability is used exactly as the private pairwise capability of
presence v2 (`UmbraVox.Network.DHT.Presence`): an encrypted record under an
epoch-rotating opaque slot key, signed inside by the owner's Ed25519 key,
which the reader checks against the card's key. So the record is the
presence v2 wire format under a new derivation; **the label and derivation
are a T01/T03 value open for review before wire freeze.** The label differs
from the card knock's, so a knock key is never a lookup key.

- The owner publishes (`UmbraVox.TUI.RuntimeNetwork.cardReachInputs`) only
  when all of these hold: Internet discovery (DHT) on, requests set to
  card, a card made, an address advertised or a relay configured, not
  relay-only, not offline, not locked. It happens in the presence announce
  round (`presence.card.announce`; `presence.card.not_stored` when no DHT
  peer is known). The record carries the advertised addresses and the
  relays the user configured, which are where the card's slot is parked
  (below; none in direct only, where nothing is parked).
- The holder looks the record up before dialling the card's own addresses
  (`dialCard`, `connect.card.reach` in the log), only with Internet
  discovery on; every address, whatever its source, goes through the
  handshake pinned to the card's keys. A record of another identity, under
  another token or stale gives nothing (`card-reach` suite); a holder who
  forges a record into the slot (same capability) only makes the lookup
  fail.
- A new card (a new token) is another slot: the old record expires with its
  lifetime (one hour), and the old card no longer knocks anyway.
- Statuses: with discovery off, no address in the card and no relay to
  try, "The contact card has no address to connect to, and Internet
  discovery is off (a card's owner publishes a current address there)";
  with discovery on and nothing found, "No current address was found for
  this contact card under Internet discovery (its owner publishes one only
  with Internet discovery on and requests set to card), and the card
  carries no address". A record that names relays, or a configured relay,
  sends the request through them instead (next block).

**The card's slot (the relay path of a card request; A5, part 2,
2026-12-19; review R03, REV-05/REV-07; T04).** Behind NAT, or in
relay-only, a card's owner has no address a holder can dial; the request
now goes through a relay:

- **The slot.** The card reach capability `C` (above) is used as a relay
  slot capability: at relay `R` in epoch `E` the rendezvous id is
  `deriveRid C (key R) E`, the derivation of every presence slot
  (`LIVE-RELAY.md`), bound to that relay and epoch and unrelated to the
  knock key and to the DHT slot key. **The reuse of the rid derivation
  with the card capability is a T04 value open for review.** Every holder
  of the card can compute it; that is the point (a holder joins it), and
  also the residual (below).
- **Parking (`UmbraVox.TUI.RuntimeRelay.reconcile`).** With requests set
  to card and a card made, one more reservation per relay the user
  configured (the same worker as a contact's slot, parked with a fresh
  key), counted in the padding of F9: a user with a card and no contact
  parks the padded 16, and at a contact's relay, where the card's slot
  never parks (that contact would see card holders join it, and we park
  there with our identity key), a decoy takes its place. Offline, locked
  and direct only park nothing, as for contacts; relay-only parks it (at
  the configured relays, the only ones relay-only uses). A new card is a
  new slot: the parking is replanned at once (`nudgeRelayRuntime`), and a
  circuit that joined the old slot meets no knock entry and is refused
  before a byte is sent.
- **Accepting a circuit (`acceptCardRelayed`).** The responder handshake
  under the current card's knock alone (replay- and time-checked as
  any knock); then the listener's own decision
  (`UmbraVox.Network.Listener.inboundDecision`, after message 3, before
  the PQXDH work): a blocked key is refused, a contact becomes a session,
  anything else is a request when requests are set to card (at most
  `maxPendingRequests`, one per key), and refused otherwise. The request
  is registered as the listener registers one (`registerRequestInbound`:
  held messages, 10 minutes, accept/block/ignore in the Privacy panel);
  its address reads `relay:host:port`. The rule is read from the request
  setting, not the reach mode, so with relay-only on and requests set to
  card a card request arrives through a relay (the direct listener takes
  none there, before the handshake) and stays while relay-only is on
  (`requestTakenBy`).
- **The holder (`dialCard`, `joinCardViaRelays`).** The record's
  addresses, then the card's addresses, then the relays: those the record
  names (Fast only: joining shows our address to a relay the owner chose,
  as for a contact) and those we configured; relay-only joins only our
  own (finding F2) and takes no direct path; direct only joins none. The
  handshake is the card's knock, pinned to the card's keys, through the
  circuit. Statuses: "Request sent #N with a contact card to X via relay
  host:port: pending until accepted ..."; with relay-only and no relay
  configured, "Relay-only sends a card request only through a relay you
  configured, and there is none: add one (Settings, F2: Discovery, 7) or
  turn relay-only off (Privacy panel, F5, 2)"; when no relay connected,
  "No relay connected for a request to X: its owner waits at the relays
  it configured, so share one (Settings, F2: Discovery, 7), or try again
  later" (the reasons are in the log; a relay entry names its key).
- **What a relay learns:** as for any circuit (`LIVE-RELAY.md`): the two
  addresses, timing and sizes, and which reservation was joined. The
  parked side of the card's slot uses a fresh key, so the relay does not
  link it to the owner's identity; the knock is a MAC it cannot read.
- **Residual.** Every holder of the card can compute the slot, so a
  holder can also park in it and keep the owner's reservation from being
  reached (the relay's "newest reservation wins"): a denial of service by
  someone the owner gave the card, never an impersonation, since the
  handshake is pinned to the card's keys (threat model A66). A public
  relay's limits bound strangers; the request limits bound holders.
- Tests: `relay-runtime` (`testCardSlot`: nothing parked with requests
  none, the padded 16 with requests card, a stranger with the slot's
  capability but no card knock refused, relay-only on both sides, a
  relay-only holder without a relay refused with a status, blocking then
  refusing the key again, accepting through the circuit, parked again
  after the joins); `card-reach` (the record names the relays; relays
  alone are a record; an empty record refused; the consents).
**A learned address (WF-08, 2026-12-19; review R03).** The record
needs an address, and setting `advertised_endpoint` is an advanced
fallback: a card's owner who never set one had no direct address to
publish, so the record named relays only, or nothing was published. The
owner's DHT node now learns the address others see it at and verifies it
(`UmbraVox.Network.AddressLearn`, run first in every announce round of
the DHT node the user runs, so every 15 minutes and at its start):

- **Observe.** Up to three dialable peers of the routing table are asked
  with the DHT request `ObservedAddr` (type byte 0x0A; the reply 0x0B
  carries the address the responder saw the request come from, IPv4 or
  IPv6, no port: a NAT's mapped port is not the listen port). The peer
  learns nothing it did not see (the source of the DHT connection).
- **Refuse what must not be published.** Only a global unicast address
  is a candidate: loopback, private, shared (CGNAT), link-local,
  documentation, multicast and reserved ranges are refused before any
  dial, so a peer on the same network gives no candidate and no private
  address ever reaches the DHT.
- **Verify.** The candidate, on the port of the user's own listener, is
  dialled with the card's knock through a handshake pinned to the user's
  own identity, up to the responder's key confirmation
  (`UmbraVox.Protocol.Handshake.handshakeProbe`). Only the user's own
  listener completes it (the confirmation needs the identity, signed
  prekey and PQ decap secrets; the reply alone could be a replayed
  bundle), so an address a liar named fails whatever it answered, and an
  address that no longer leads to the user fails too. The listener takes
  its own identity as neither a session nor a request
  (`inboundDecision`): the handshake completes, nothing registers, the
  connection closes (event `listener.own_probe`).
- **Publish.** `cardReachInputs` names the learned address when none is
  advertised (an advertised one always wins); a failed round forgets an
  address learned before, and so do a listener restart and the DHT
  stopping (`forgetLearnedAddress`). Events: `address.learned`,
  `address.learn.failed` (the reason; never the address). The learned
  address is not used for the pairwise presence of contacts (open, below).

The consents are those of the record itself (online, unlocked, not
relay-only, requests set to card, a card made), read at every round; the
listener must be open for the probe to succeed (LAN on, or an advertised
endpoint, which makes learning moot): whether turning on Internet
discovery with a card should open the listener so that an address can be
learned is an owner decision (it widens the listener's rule F3/F4).
Behind a NAT without a port forward the probe normally fails (nothing
answers at the public address), and behind a firewall or provider that
admits the host's own connections but not others' an address may pass
that a holder cannot dial; the holder's dial then fails as any address
that does not answer and falls back to the card's addresses and the
relays. Reachability from the Internet is not claimed; the manual
`advertised_endpoint` remains the way to name a port forward's external
port.

**T01/T03 values open for review before the wire freeze:** the
`ObservedAddr`/`ObservedAddrReply` type bytes (0x0A, 0x0B) and layout
(NodeId, then a length byte and `family(1) || raw(4 | 16)`).

- Open (A5, remainder): N1–N3 (the record has been published through a
  Dandelion++ stem since 2026-12-19, and only through nodes of at least 3
  networks since 2026-12-22, else not at all, NODE-EXCHANGE.md section 4); the
  test-network scenarios on the installed package (UAT-13/15/16/18/19);
  whether the learned address also serves the pairwise presence of
  contacts; whether a DHT peer may be asked to dial the address back
  (evidence that the Internet reaches it; an owner decision, with the
  DHT self-announcement, NODE-EXCHANGE.md section 3).

## 4. Requests (W5, rebuilt)

- In Twilight (card knock) and Daylight (any first message), an unknown
  identity completes the handshake under the per-address and connection
  limits and becomes a request. A blocked key is refused at once (after
  message 3, before the PQXDH work: it is known from the P2 certificate).
- At most 16 requests pending; at most 8 messages held per request, not
  shown; a request lasts while its session is open, at most 10 minutes.
- Accept: the peer becomes an unverified contact; held messages are shown.
  Block: the session closes and the key joins the blocked list. Ignore: the
  session closes.

## 5. Glare — removed by MVP-S08 (2026-12-18); history

An unknown peer's session is accepted at once, marked UNVERIFIED on the
session border; it is not added to the contacts (the user may add it as an
unverified contact, or block it). Selecting Glare asks a separate y/N
question with a warning ("anyone who connects gets a chat session with you,
unasked; your identity is shown to anyone who connects"); anything but y or
yes keeps the old stop. The panel text carries the warning too. Glare is not
restored silently at start: a stored Glare starts as Daylight with a notice
(choice made in the build, revisable).

## 6. Outbound

| Connect to | Knock | Result |
|---|---|---|
| a contact (fingerprint, or a typed address that is its endpoint) | pair key | session, pinned |
| a card (imported, or pasted into the connect prompt) | card key | the peer sees a request; we store it as an unverified contact pinned to the card's keys; dialled at the record's addresses, then the card's, then through the relays the record names and those we configured (relay-only: our own only; section 3) |
| a typed `host:port` that is no contact's endpoint | random | refused in every setting since MVP-S08 (no peer answers a random knock; the dialer-side TOFU code is unreachable). Before: TOFU (W3): the answering identity is stored as an unverified contact with that address; another key there later is refused with a key-change warning |

## 7. Work items

1. **W1 store:** payload version 7: the blocked list (fingerprint and X25519
   key, at most 256) and the card token; versions 1-6 still open.
2. **Card:** format, signing, parsing; "Show contact card", "New contact
   card"; import in Add contact and the connect prompt.
3. **Knock:** card knock key and entry; policy per stop (Twilight: contacts
   and card; Daylight, Glare: no knock required).
4. **Stops:** Glare added; Daylight and Glare offered in every build; the
   MVP gate allows them; Glare's y/N confirmation; panel and status text.
5. **W5 requests:** pending table, limits, held messages, accept/block/ignore.
6. **W3 TOFU** on typed addresses; **W8** key-change refusal and "Verify" on
   unverified contacts.
7. **W6 marking** (UNVERIFIED, `[?]`, Requests line, request dialog);
   **W7 restrictions** (relay parking and presence verified-only; files
   refused for unverified contacts unless turned on per contact).
8. **W9 tests**, threat model A53-A57, docs.

Status 2026-12-18: 1 to 5 done (Add contact also takes a card: stored
pending; a stored contact keeps no card token, so a request is sent by
connecting with the card itself); 6 done (trust on first use stores the identity at the
typed address; a pinned address answered by another key is refused with
a warning; Verify works on unverified contacts); 7 done in part (`[?]`
before the session's name and `[UNVERIFIED]` on the separator, computed
each frame; files refused to unverified peers; relay parking and the
presence capability were already verified-only: an unverified contact has
no capability); 8 done except the independent review (owner): tests
listed in threat rows A53-A57, the pending-limit test (tui-sim-dialogs).
Open: a Glare session's peer offered as a contact (or blocked) from the
session; the separate connection pool for unknown peers (T1/P3 rest). Requests are answered from the Privacy panel
(`r`, `<number> a|b|i`); the request leaves when its session closes, when
10 minutes pass, when the settings no longer take it (requests card keeps
card requests only; requests none and relay-only none) and on Go offline.

## 8. Threats (threat model rows A53-A57)

| Row | Threat | Treatment |
|---|---|---|
| A53 | A card is forwarded or leaked: anyone with it can send requests | Requests only, never a session; a new card revokes the old; blocking by key |
| A54 | Daylight and Glare reveal the user's identity to anyone who connects (scanners) | The user's explicit choice; panel and status text say so |
| A55 | Request flooding (many identities, many connections) | 16 pending, 8 held messages each, 10 minutes, the per-address and connection limits; the separate pool for unknown peers (T1/P3 rest) |
| A56 | Glare: any stranger gets a session unasked | Every build, but only by explicit choice with a y/N warning; marked UNVERIFIED; text only (W7); not restored silently at start |
| A57 | First contact by card or TOFU is not authenticated by anything but the card or the network path | The contact stays UNVERIFIED until the fingerprint is compared out of band (W8); a later key change is refused |
