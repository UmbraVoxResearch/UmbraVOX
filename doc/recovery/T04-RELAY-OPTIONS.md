# T04 — live relay: options for the owner's decision (OPEN)

Status (2026-12-16): **open, awaiting the owner.** The owner kept "NAT
traversal with the live relay fallback" in the MVP (S1/S2, 2026-12-15,
`OWNER-DECISIONS.md`), but no relay code exists: `MVPLiveRelay` is only a
name in the profile allowlist (`src/UmbraVox/BuildProfile.hs`), and
`Network/Relay.hs` is the excluded offline mailbox.  This page is the
comparison asked for before the decision; it decides nothing.

## Common to every option

A **peer-run TCP relay**: a reachable node that opts in accepts outbound
TCP connections from two clients and joins their framed streams.

- The end-to-end handshake (pinned to the contact's identity) and the
  ratchet run through it unchanged: the relay sees ciphertext only and
  cannot impersonate either side.
- It joins only two clients that both dialled in with the same token; it
  never dials anyone itself (not an open proxy), stores nothing, and has
  quotas (connections, bytes, lifetime per token).
- A NATed client keeps one outbound connection to its relay and puts
  "reachable via relay R, token T" in its presence record, which only its
  contacts can read (invitation-scoped capability).  A contact that cannot
  connect directly connects to R and presents T.
- What any relay learns: both clients' IP addresses, that they talk, when,
  and how much.  The peer learns only the relay's address (better than a
  direct connection, where the peer sees your address).

The options differ in **how a NATed client finds a relay**.

## Option A — configured relay first, DHT relay offers as fallback

- Pros: works without configuration (fallback) and lets a careful user pin
  their own or a friend's relay; offers can be refused (a consent control,
  USABLE-MVP.md section 3).
- Cons: the most work (both mechanisms, a selection policy, the UI showing
  which relay and scope is in use); two exposure models to explain.

## Option B — DHT relay offers only

Nodes that opt in publish a signed, expiring offer (address, key, limits)
under one well-known DHT key; clients pick one, preferring relays run by
verified contacts.

- Pros: no configuration; fully peer-operated.
- Cons:
  - the offer lookup tells the DHT nodes on the lookup path "this address
    is a (probably NATed) UmbraVOX user looking for a relay";
  - Sybil: an attacker who publishes many offers is picked for a matching
    share of relayed sessions and collects their metadata (never content);
  - someone must run relays before anyone can use one; offers for
    unreachable addresses, and offer floods (bounded by the store caps), have
    to be handled;
  - the offer list is public by construction (relay operators' addresses
    only, not users: the "no searchable directory of users" rule holds).

## Option C — configured relay only (DHT offers after the MVP)

The user sets `UMBRAVOX_RELAY=host:port#key` (their own, a friend's, a
community's); an invitation can carry it.

- Pros: the least work and the easiest to review; no new DHT record type;
  no lookup leak; trust is explicit, as for invitations.
- Cons: someone reachable has to run a relay and users have to configure
  it, so two NATed users without one cannot reach each other; one relay
  observes all of a user's relayed sessions, linkable over time.

## Privacy effect on Dandelion++

- Today: none.  `Network/Dandelion.hs` is reached by no client path (only
  its tests and the generated wrapper use it); the 2026-12-15 scope
  decision put it after the MVP (R4b).
- Dandelion++ hides who first published a broadcast (stem, then fluff).  It
  does not route one-to-one chat streams, and a relay is not a Dandelion
  hop.  Later, Dandelion could carry DHT publications (presence records,
  relay offers) so the nodes storing them do not learn the publisher's
  address.
- A relay sees both endpoints of a live session at the moment it runs, so
  for relayed sessions it learns exactly what Dandelion would hide at
  publication: which address belongs to which user, and who talks to whom
  (it sees both ends use the same token).  Dandelion cannot protect a live
  session from its relay.
- Option B adds an exposure Dandelion does not cover: the relay-offer
  lookup reveals the looking client's address to DHT nodes on the path
  (Dandelion is for broadcasts, not lookups).  An attacker running both
  Sybil relays and Dandelion stem nodes can correlate the two.
- Options A and C with a trusted relay keep that exposure with one known
  party; contacts' relays limit it to people who already know you, but show
  a contact-run relay whom else you talk with through it.
