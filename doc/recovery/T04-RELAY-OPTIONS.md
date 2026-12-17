# T04 — reaching peers behind NAT: security analysis and options (OPEN)

Status (2026-12-16): **open, awaiting the owner's decision.**  The owner
kept "NAT traversal with the live relay fallback" in the MVP (S1/S2,
2026-12-15), but no relay code exists (`MVPLiveRelay` is only a name in the
profile allowlist; `Network/Relay.hs` is the excluded offline mailbox).  The
owner asked first for the options, then for a critical security analysis of
them and of other expert recommendations, with the top three.  This page
decides nothing.  Facts about this tree were checked in the code on
2026-12-16; figures about other systems are as their authors report them
and were not measured here.

## 1. Corrections to the first comparison (same day)

- **Dandelion++.**  The first version said Dandelion++ has no effect
  "because nothing uses it".  True of `Network/Dandelion.hs`, but
  `Network/DHT.hs` also has a `routingPolicy` whose comments say presence
  announcements are "stem-routed".  That is false: `routingPolicy` is called
  only by a test, and `publishPresence` sends straight to the k closest
  nodes.  No stem routing happens on any path (finding, TODO M45.2).
- **Presence privacy.**  The first version said only contacts can read a
  presence record.  False: the record is signed, not encrypted
  (`buildPresenceAnnouncement`, `SignedRecord`).  The capability hides only
  the lookup key; every node that stores or returns the record sees the
  owner's long-term Ed25519 identity key (`srOwner`) next to the plaintext
  endpoints, and the same key in every contact's slot (finding, TODO M45.2).
  A relay token put in such a record would be readable by every storer.
- **TURN.**  The first version said TURN needs HMAC-SHA1.  STUN (RFC 8489)
  also defines MESSAGE-INTEGRITY-SHA256; SHA-1 is needed only for
  compatibility with servers that lack it.

## 2. Threat model for this decision

Content is protected in every option by the end-to-end handshake pinned to
the contact's identity and the ratchet: no relay can read or forge messages
without breaking those.  What the options change is:

| Asset | Adversaries |
|---|---|
| Who talks to whom, when, how much (metadata) | relay operator, DHT storers, network observers, Sybil operators |
| IP address ↔ identity (location) | the peer, relay, storers, observers |
| Availability (can I be reached) | relay operator, DHT attacker (eclipse, flood), the NAT |
| The client host (attack surface) | anyone who can open a connection to a client acting as relay |
| The relay operator (abuse, cost, liability) | users who abuse a relay as a proxy or for bulk traffic |

## 3. Requirements for any option (from the analysis)

1. **Encrypt presence records first.**  Payload and owner key under an
   AEAD keyed from the capability; signature checked after decryption.
   Without it, any relay hint leaks to storers.
2. **Relay authenticated by its static key** (Noise IK, as DHT nodes), so a
   network attacker cannot impersonate it (that would cost metadata and
   availability, never content).
3. **Tokens:** unguessable, per contact pair, rotated per epoch, bound to
   one relay; derived from the invitation capability so only the two
   contacts can derive them; never in a public record.  The relay sees
   token pairs, so tokens hide nothing from it; they stop strangers from
   occupying or probing a client's slot.
4. **Limited reservations** (the libp2p circuit relay v2 idea): every
   relayed connection is limited in bytes and time; per-client and global
   quotas; the relay never dials, stores nothing, and parses only the
   framing it needs.  This bounds the operator's cost and abuse.
5. **Relaying is off by default and is its own consent**, separate from
   DHT participation and presence (USABLE-MVP.md section 3).
6. **No downgrade:** the same handshake on every path; the TUI shows
   "relayed via R" (USABLE-MVP.md section 2, item 3); delivery acks come
   from the peer, never the relay.
7. **Optional later:** fixed-size frame padding against size analysis by
   the relay (cost: bandwidth).

## 4. Designs considered

| Design | Verdict |
|---|---|
| A. Configured relay first, public DHT relay offers as fallback | Superseded by option 1 (below): the fallback brings in B's problems |
| B. Public DHT relay offers only | Not recommended for the MVP: Sybil relays, a lookup that marks the looker as a NATed user, no relays until someone runs them, offer floods; the offer list is public by design |
| C. Configured relay only | Safe but often unusable alone; kept inside option 1 |
| libp2p circuit relay v2 + direct upgrade (DCUtR) | Basis of option 2 |
| ICE/STUN/TURN (RFC 8445, 8489, 8656) | Not recommended: built for UDP media and operator-run TURN servers; our sessions are TCP streams; a large new parser surface (STUN/TURN, and TCP allocations, RFC 6062); peer-run TURN is unusual.  Standards-compliance is its only advantage here |
| Tor onion services (as Briar, Cwtch, Ricochet Refresh do) | Option 3 |
| Mixnets (Loopix/Nym class) | Out of scope: latency, and an operated network |

## 5. The top three

### Option 1 — contact-scoped relays, no public relay directory (recommended for the MVP)

A NATed client uses a relay it configured (its own, a friend's, a
community's) or one run by a **verified contact** who opted in.  Relay
offers travel only inside invitations and the (encrypted) presence records,
never in a public DHT key.  Requirements 1–6 above.

- **Pros:**
  - No public directory: no Sybil relay flood, no relay lookup on the DHT.
  - Trust follows the existing model (invitations, verified contacts).
  - Small, reviewable code: a splice with bounds, no new crypto, TCP as today.
  - Can gain a direct upgrade (option 2) and Tor (option 3) later without
    redesign.
- **Cons:**
  - Two NATed users with no reachable relay between them cannot talk: a
    usability gap the TUI must explain.
  - The relay sees both IP addresses and the timing and volume of every
    session it carries, and one relay serves a user over time (linkable).
  - A contact who relays learns whom else you talk to through it.
  - Needs requirement 1 (encrypted presence) before it can ship.

### Option 2 — limited relays to coordinate a direct connection (the libp2p pattern)

Relays (from option 1, or public offers in the DHT) carry only a short,
limited connection, used to agree a simultaneous TCP open (hole punch); the
session then runs direct, falling back to the limited relay only if the
punch fails.  libp2p reports about 70% hole-punch success in its published
measurement campaign (its own stack; not measured here).

- **Pros:**
  - The relay sees only the start of each session, carries little traffic,
    and can be cheap to run, so public relays become viable.
  - Direct paths have lower latency, and the relay cannot throttle them.
  - A well-studied design with public results.
- **Cons:**
  - On success each peer learns the other's IP address, as with any direct
    connection; a user who wants to hide their address must forbid the
    upgrade.
  - With public offers, B's problems return (Sybil, the lookup leak).
  - The most complex option: timing-sensitive simultaneous open; TCP hole
    punching fails behind many symmetric/carrier-grade NATs.
  - More code and test matrix in the MVP (NAT types on the test network).

### Option 3 — Tor onion services through the user's own Tor

Each client is reachable as an onion service; it connects out to Tor, so
any NAT is passed.  The tree already has a SOCKS5 transport; publishing an
onion service needs Tor's control port.

- **Pros:**
  - The strongest metadata protection here: neither the peer nor any relay
    learns either IP address; no UmbraVOX relay to run, trust or abuse.
  - A mature network with an established security record, used by
    messengers for this exact purpose.
- **Cons:**
  - Tor is external code with its own cryptography outside D06-C; whether
    an external transport process is acceptable needs an owner decision
    (our end-to-end layer would be unchanged).
  - Higher latency; depends on the Tor network's availability; blocked or
    conspicuous in some countries; no help on a LAN.
  - Onion-service setup, Tor's own DoS and its configuration become part of
    the product's support and threat model.
  - Probably not MVP-sized; a strong candidate for an opt-in
    "high-privacy reachability" mode after it.

## 6. Recommendation

For the MVP: **option 1**, preceded by requirement 1 (encrypted presence
records, needed anyway).  After the MVP: option 2's direct upgrade as an
opt-in (trading relay exposure for peer exposure), and option 3 as an
opt-in high-privacy mode.  Public DHT relay offers only with a Sybil
analysis of their own, and only if option 2's relays prove too scarce.

Dandelion++ is unaffected by all three for live sessions (it does not
route streams).  It belongs with requirement 1, to hide who publishes
presence records; at present nothing hides that (section 1).

## 7. Better ways, and the long-term architecture (owner's question, 2026-12-16)

No single mechanism is best: the strongest designs in use layer several
and try them in order, cheapest and most direct first.  Two ideas not
in the top three matter for the long term:

- **Port mapping (NAT-PMP, RFC 6886; PCP, RFC 6887):** the client asks
  the home router to open a port, so many home users become directly
  reachable with no relay.  Small binary protocols, opt-in.  UPnP-IGD
  does the same but brings HTTP/XML parsing and a poor security record;
  better left out.
- **Our own Noise over UDP with hole punching, relays as fallback**
  (the WireGuard/Tailscale model): message-oriented, so a datagram per
  message with acknowledgement and retransmission.  The Double Ratchet
  is designed for lost and reordered messages, so a stream is not needed.
  Only charter primitives; QUIC is avoided because it needs a TLS 1.3
  library outside D06-C.  Published hole-punching success rates differ
  by study and NAT mix; ours are to be measured on the test network.

The deeper choice is **reachability against privacy**, and it belongs to
the user, as a setting (Signal's "always relay calls" is the precedent):

| Mode | Paths, in order | Who learns your IP address |
|---|---|---|
| Fast (default) | LAN, direct IPv6/IPv4, port mapping, UDP hole punch, relay | the peer, when direct; the relay, when relayed |
| Private | relay only (contact-scoped), or Tor onion service | the relay only, or no one (Tor) |

Long-term recommendation (each item decided and reviewed on its own):

1. MVP: option 1 (contact-scoped TCP relay) and encrypted presence
   records.
2. After the MVP: the connection manager tries paths in the order above:
   - NAT-PMP/PCP port mapping, opt-in;
   - IPv6 direct;
   - Noise-over-UDP with hole punching coordinated through contacts or
     relays (option 2's idea without public relays);
   - the Fast/Private setting.
3. Later: a Private mode over Tor onion services (needs a decision on an
   external transport process); Dandelion++ for DHT publication; public
   relay offers only with their own Sybil analysis, if relays prove
   scarce.
4. Not recommended: our own onion-routing network.  Anonymity networks
   need large user bases and years of attack research; a small network
   gives a small anonymity set.  Join an existing one (Tor) instead.

## 8. Private mode as contact-scoped relay plus Dandelion++, no Tor (owner's question, 2026-12-16)

The owner kept Fast mode and added UPnP (`OWNER-DECISIONS.md`, "T04
connectivity"), then asked whether Private mode without Tor is worthwhile.

What each part protects, against whom:

| Adversary | Contact-scoped relay | Dandelion++ on DHT publication |
|---|---|---|
| Your contact (the peer) | hides your IP address | nothing more |
| DHT nodes storing your presence | nothing | hides which address published it, against nodes that see only the fluff phase |
| DHT nodes answering a contact's lookup | nothing | nothing: Dandelion++ covers broadcasts, not lookups and their replies |
| The relay operator | sees both addresses, timing, volume, who talks to whom | nothing |
| Your ISP / a network observer | sees you connect to the relay's address | nothing |
| Someone watching both sides of the relay | correlates timing: who talks to whom | nothing |

Finding the analysis rests on (TODO M45.2): a presence slot's lookup key is
fixed for the life of the invitation, so the nodes storing it see the
publisher's address and every looker's address over time.  Dandelion++
would hide the publisher's side only; the looker's side stays exposed.

**The better Private mode: do not publish at all.**  In Private mode the
client publishes nothing to the DHT and looks nothing up.  Its contacts
learn its relay from the invitation, and a change of relay reaches them
over existing sessions (or a new invitation).  Then:

- the DHT learns nothing about a Private user: no record, no lookup, so
  nothing for Dandelion++ to hide and no rotating-key work needed for them;
- the peer never learns the user's address (relayed);
- the relay remains the single party that sees addresses and the social
  link, and a network observer still sees the user reach the relay.

Pros of a Private mode without Tor (relay only, no DHT):
- Hides your address from contacts and from the whole DHT, which is what
  most users mean by "private".
- No external code, no Tor dependency or blocking; low latency; small.
- Fits the trust model: the relay is yours, a friend's or a verified
  contact's, chosen knowingly.

Cons:
- The relay sees everything except content: both addresses, timing,
  volume, and (from shared tokens) who talks to whom.  A contact who
  relays learns your other relayed contacts.
- No protection against a network observer or anyone watching the relay
  from outside: timing correlation links the two sides.  Only mixing
  with cover traffic, or Tor, addresses that.
- Reachability depends on the relay being up; no fallback in Private mode
  without widening exposure (it must never fall back silently).
- If contacts learn the relay only by invitation, losing that relay means
  re-reaching them (a second configured relay mitigates it).

Dandelion++ is then worth adding to **Fast** mode's DHT publication (with
the epoch-rotating key), not to Private mode.  The UI must state the limit
plainly: "Private hides your address from contacts and the DHT; your relay
sees it and can see whom you talk to."

## 9. Complete secure options (owner's request, 2026-12-16)

Each package below is a whole connectivity design: discovery, every path,
both modes, failure behaviour, and how it is tested.  Fast mode and UPnP
are in all three (owner decision 2026-12-16).

### Common to all three (mandatory)

- **Presence:** records encrypted under an AEAD key from the invitation
  capability (owner key inside, signature checked after decryption);
  lookup keys rotate per epoch; a record says nothing a storer can link to
  an identity.
- **Relays:** authenticated by their static key (Noise IK); per-pair,
  per-epoch tokens derived from the capability; limited reservations
  (bytes, time), per-client and global quotas; never dial, never store.
- **Same session security on every path:** one handshake pinned to the
  contact's identity; acknowledgements only from the peer.
- **Consent:** port mapping, DHT routing, presence publication, relaying
  for others and each mode are separate settings, all off until enabled.
- **No silent widening:** a path the mode does not allow is never tried;
  a failure is shown, not worked around.
- **UI:** shows the path (LAN, direct, mapped, relayed via R, onion) and
  what it exposes.
- **UPnP conditions:** opt-in; SSDP only on the LAN interface, answers
  only from the default gateway; bounded fail-closed HTTP/XML parser,
  fuzzed; short lease, renewed, removed on exit; NAT-PMP/PCP preferred
  when the router offers them.
- **Tests:** the test network gains a UPnP/NAT-PMP router (miniupnpd in
  the network VM), a symmetric NAT, and two-NAT scenarios for every path
  and mode, each with a negative case.

### Package 1 — Contacts-only

- **Fast:** LAN, direct (IPv6, IPv4), port mapping, then a relay you
  configured or one run by a verified contact.  Presence in the DHT with
  Dandelion++ on publication.
- **Private:** relay only, nothing published to or looked up in the DHT;
  contacts learn the relay from the invitation or over a session.
- **Relay selection through the DHT, contacts only:** a verified contact
  who relays says so in the encrypted presence record it publishes for
  you; your client may pick among those relays.  It never picks from
  relays advertised publicly by strangers (that is package 2).
- **No public relays, no Tor.**
- **Residual risk:** the relay sees addresses, timing and who talks to
  whom; a network observer can correlate at the relay; two users with no
  relay in common and no mappable router cannot connect (shown, not
  hidden).
- **MVP:** everything above except Dandelion++ (after the MVP).  Changed
  by the owner 2026-12-17: Dandelion++ for DHT publication is in the MVP,
  with node exchange (`NODE-EXCHANGE.md`).

### Package 2 — Contacts first, public relays for reachability

- As package 1, and in **Fast mode only**: when no own or contact relay
  works, a relay from public DHT offers, used briefly to set up a direct
  connection (hole punching), with the limited relay as fallback.
  Offers must prove reachability and are picked across distinct networks;
  the offer lookup is stem-routed.
- **Private:** as package 1; public relays never.
- **Residual risk:** in Fast mode a Sybil operator of public relays sees
  metadata of the sessions it carries; hole punching shows each peer the
  other's address; the most code and testing of the three.
- **MVP:** package 1's scope; public relays and hole punching after it.

### Package 3 — Contacts-only, with Tor for Private

- **Fast:** as package 1.
- **Private:** an onion service through the user's own Tor (no peer,
  relay or DHT node learns the address); "Private (relay)" from package 1
  as an option where Tor is blocked or unwanted.
- **Residual risk:** Tor's own (external code and cryptography outside
  D06-C: needs an owner decision), latency, Tor blocked in some places.
- **MVP:** package 1's scope; Tor Private after it.

### Comparison

| | 1 Contacts-only | 2 + public relays | 3 + Tor Private |
|---|---|---|---|
| Reaches a stranger behind NAT with no shared relay | no | yes (Fast) | no (Fast); yes (Tor) |
| Your address hidden from the peer | Private, or when relayed | Private, or when relayed | Private |
| Hidden from your relay | no | no | yes (Tor) |
| Against a network observer | no | no | partly (Tor's limits) |
| Sybil exposure | none | public relays in Fast | none |
| External code | none | none | Tor |
| Code and test size | smallest | largest | medium |

## 10. A project-run relay under package 1 (owner's question, 2026-12-16)

Technically yes: a relay is a client with relaying turned on, so the
project can run one on a reachable host, publish its entry
(`host:port#key`) and let users who want it add it as a configured relay.
It is never discovered from the DHT and never on by default (the
"Project: explicit opt-in only" row of USABLE-MVP.md section 3).

What changes against a contact-run relay:

- **Authorization:** a contact's relay serves only its verified contacts
  (identities pinned in the Noise handshake).  A project relay serves
  anyone who configured it, so its limits must hold against strangers:
  per-client-key and per-address quotas, a global cap, short limited
  reservations, and possibly a proof-of-work on reservation.
- **Metadata concentrates at the project:** for every user who opts in,
  the project sees both addresses, timing, volume and who talks to whom
  through it.  That makes it a target for legal demands and attacks, and
  needs a published logging and retention policy (none kept, ideally).
- **Operations:** the D05-B/T06 obligations of a project-operated service
  apply (operator guide, incident response, abuse handling, capacity, key
  rotation, patching).  S2 (2026-12-15) moved the project-operated opt-in
  service after the MVP; whether a project relay falls under that is the
  owner's to decide.
- **Single point of failure for those users:** its outage leaves them
  where package 1 leaves anyone without a relay (shown in the UI, no
  silent fallback).

The same mechanism lets any community or organisation run one for its
members, which spreads the metadata instead of concentrating it.

## 11. A public relay mode in the MVP (owner's question, 2026-12-16)

Feasible within package 1: a node can be set to **relay for anyone** who
configured its entry, rather than only for its verified contacts.  Users
reach it by its published entry (a project, community or individual
shares `host:port#key`); it is not advertised in the DHT (that would be
package 2).  The relay core is needed for contact relays anyway; public
mode adds an access policy and stranger-grade limits.

Required for public mode:

- **A separate relay-only process**, headless, with no identity store, no
  contacts and no chat: an Internet-facing service for strangers must not
  share a process with a person's identity and conversations.  Its only
  secret is the relay key, kept in its own file (0600), the same
  key-file shape as a bootstrap node.
- **Limits against strangers:**
  - per-client-key and per-address quotas on reservations, bytes and
    lifetime;
  - a global connection cap;
  - a small proof-of-work on reservation, if floods appear;
  - it never dials, stores nothing and logs no addresses by default.
- **Off by default**, enabled only explicitly; it also announces nothing
  anywhere.
- **Clients:** using a public relay is the user's explicit configuration,
  shown as "relayed via <relay>"; Private mode may use one only if the user
  configured it.
- **Tests (test network):**
  - two NATed clients connect through a public relay on the WAN;
  - a third client without the token cannot join or probe a reservation;
  - a flood stays within quotas;
  - the relay never opens an outbound connection;
  - an unconfigured client never contacts it.

Costs and risks: the operator carries the bandwidth, the abuse handling
and a concentration of metadata (addresses, timing, who talks to whom) for
everyone using that relay; a project-run instance has the D05-B/T06
operating duties (section 10).  MVP size: the relay core plus the policy,
limits and headless mode: more than contact relays alone, less than any
DHT-advertised relay pool.

## 12. Downsides of listing public relays in the DHT (owner's question, 2026-12-16)

1. **Sybil relays.**  Anyone can list relays, so an attacker lists many of
   its own and is picked for a matching share of sessions: it sees both
   addresses, timing and (from shared tokens) who talks to whom.  Address
   diversity, uptime/age and per-key caps raise the cost but cloud
   addresses are cheap; it cannot be prevented, only diluted.
2. **Censorship by enumeration.**  A public list is a ready blocklist: a
   censor crawls the DHT and blocks every relay address; an observer marks
   everyone who connects to a listed address as an UmbraVOX user.  Tor's
   public relay list was blocked this way, which is why Tor added unlisted
   bridges.  Configured entries shared privately do not have this problem.
3. **The listing key can be eclipsed.**  Listings live under a well-known
   key; node IDs are hashes of keys an attacker can generate at will, so it
   can place nodes nearest that key and answer with only its own relays, or
   none.  Mitigations: shard the listing over many keys, look it up over
   several paths and compare.
4. **The lookup marks the looker.**  Fetching the list tells the nodes on
   the path (and the storers) "this address is an UmbraVOX user, probably
   behind NAT".  Dandelion++ does not cover lookups.
5. **False and victim entries.**  A listing can name an address that is
   not a relay; clients then send connection attempts to a victim.  The
   Noise handshake fails, so nothing is compromised, but traffic is aimed
   at the victim; bounded by client backoff and by listing only after a
   proof of reachability signed with the relay's key.
6. **Operators exposed.**  Every relay operator's address is public:
   targeted DoS, abuse complaints, legal pressure.
7. **Concentration.**  Selection by speed or uptime funnels most traffic
   (and metadata) to a few relays.
8. **Store load.**  Listings use DHT storage and need their own quotas.

**A middle way: signed relay lists.**  A curator the user chooses (the
project, a community) signs a list of relays; the list is stored in the
DHT under the curator's key, and a client uses only lists from curators it
opted in to.  This removes the Sybil problem (1) and the false entries (5),
and makes eclipsing (3) only able to withhold, not forge.  It keeps 2, 4
and 6 if the list is public.  A curator can also hand out lists privately
(by invitation, a link or e-mail), as Tor does with bridges, which avoids 2
and 4 at the cost of the distribution work.

Assessment: an open DHT relay list is the weakest form; a signed list
from a chosen curator is reasonable after the MVP; for the MVP, configured
entries (section 11) give the reach without the exposure.

## 13. "Can't we just put it into relay mode?" (owner, 2026-12-16)

Yes: relaying is a mode of the same program, not a separate product.  Two
forms, with one security boundary between them:

- **Relaying for my contacts:** a setting in the normal client.  It
  serves only verified contacts, whose identities the Noise handshake
  pins, so strangers never reach the relay code; the user's identity
  and chats stay in the same process at little added risk.  Useful only
  while the client runs and is reachable.
- **Public relay mode:** the same program started in relay mode
  (headless, for a server), which does **not** unlock the identity store,
  load contacts or start chat; its only secret is its relay key.  The
  reason for the boundary: a public relay takes connections from anyone,
  so a flaw in the relay code would otherwise expose a person's identity
  keys and conversations; a desktop client is also rarely reachable or
  always on, and its owner's address would become a public relay address.

Not recommended: switching a running personal chat client into public
relaying.
