# Node exchange and Dandelion++ (MVP, owner decision 2026-12-17)

> **Owner amendment 2026-12-18 — MVP-S01–S12 and MVP-BUILD-01:** The first production MVP is Linux x86-64 terminal, live one-to-one text, locally generated identity, accepted/pinned contacts with separate optional independent verification, unified signed card/QR/link and explicit requests, reciprocal discovery, opt-in LAN/DHT, automatic permitted direct/relay, simple settings, replaceable signed bootstrap and no central registry. Normal product builds must generate validated distributables for every supported target in repository-root `dist/`, without automatically publishing. The later decisions supersede conflicting earlier first-MVP UX/authorization instructions; D06-C, prior technical/assurance rules, deferred scope and all original charter goals remain.  [Binding execution plan](FINISH-PRODUCTION-MVP.md). Existing technical/historical content below is retained; it is not evidence of new implementation.

Status: decided, design below; the details of section 5 were decided by the
owner on 2026-12-17. Section 2 (removing the chat-peer PEX) is done
(2026-12-18), and so is section 3 (node exchange, 2026-12-18: "Built" at
its end), and so is section 4 (Dandelion++ publication, 2026-12-19:
"Built" at its end); section 5 (N1-N3) is not implemented yet.

## 1. The decision

Owner, 2026-12-17: "I want node exchange in MVP with Dandelion++."

- PEX is redefined as **node exchange**: nodes share DHT nodes they know.
  They never share contacts or chat peers.
- **Dandelion++** hides who publishes a presence record.
- Both move from MVP2 into the MVP. The rest of MVP2 is unchanged: router
  port mapping and UDP hole punching.

## 2. What is wrong with the PEX in the tree

`Network/PeerExchange.hs` was built to send a client's known **chat peers**
(IP, port, a key token) to each peer it opens a chat session with. That
design hands contacts' addresses to other contacts, which reveals who talks
to whom. Today it sends an empty list (`exchangePeers at []`) after a chat
handshake and only logs what it receives, so nothing has leaked. It is
removed:

- the module and its use in `Listener.hs` and `TUI/RuntimeNetwork.hs`
  (`tryPEXExchange`);
- the PEX toggle and the `[Exchange Peers]` action (`CmdTogglePEX`,
  `CmdExchangePeers`), `cfgPEXEnabled`, the discovery source `DiscPEX`, the
  contact status `PEX`, and the `peer-exchange` suite.

## 3. Node exchange

- **Where:** only inside DHT sessions (Noise IK, on the DHT port), never in
  a chat session. The DHT key of a client is separate from its chat
  identity, so a node list does not name any person.
- **What:** a new DHT request, `SampleNodes`, answered with up to 16 nodes
  picked at random from the responder's routing table (not the nodes
  closest to anything). A random sample spreads knowledge of the network,
  which a lookup for close nodes does not.
- **Taking a received node:** each entry must carry a 32-byte key whose
  SHA-256 is its node ID (the existing rule). It goes into the routing
  table only after it answers a ping, through the normal Kademlia path. A
  full bucket keeps its old live nodes, which limits how far one liar can
  fill the table (eclipse).
- **Limits:** one request per peer per interval, a bounded reply, and the
  existing DHT serving limits.
- **When:** after bootstrap and at each maintenance round, with a few random
  peers.
- **Who runs it:** a client that said yes to the DHT question, in Selective
  and Chaste. Private uses no DHT, so it runs no node exchange.

**Built (2026-12-18), `Network/DHT/NodeExchange.hs`, suite `node-exchange`:**
`SampleNodes` (type byte 0x08) and `SampleNodesReply` (0x09, at most 16
nodes; a longer list is refused before it is read). The responder samples
its routing table at random (CSPRNG, `Dandelion.uniformIndex`), only
dialable nodes (an address and a key whose SHA-256 is the ID), never the
requester, once per requester per 60 s (1024 requesters remembered; past
that, refused until entries age out). Each maintenance round, the first
right after start, asks 3 random dialable peers; a candidate is pinged only
if it is new, dialable and not ours, and a loopback one only when the peer
is at loopback too; it enters the table only when it answers as itself.

Two gaps found on the way, fixed in the same change:

- No node learned in a lookup ever entered the routing table: only bootstrap
  nodes and inbound senders did, and an inbound sender has no address we can
  dial (its source port is not its listen port). Now every dialable node that
  answers one of our requests is recorded with its address
  (`recordAnswering`, the ordinary Kademlia rule), and FindNode/FindValue
  replies carry only nodes with an address.
- A full bucket kept addressless inbound entries, so about 20 inbound
  connections with fresh keys could fill the farthest bucket (half the ID
  space) with nodes nobody can dial. A node with an address now takes the
  place of the oldest one without.

**Open (owner decision, asked 2026-12-18):** a node that is not in someone's
bootstrap list still never becomes dialable to others, because nothing
tells a responder its listen port. Node exchange therefore spreads only
nodes that are in bootstrap lists or found through them. Making client
nodes findable needs a self-announcement (and a dial-back check), which
puts the client's address into other nodes's tables.

**Observed address (WF-08, built 2026-12-19; `ObservedAddr`, type byte
0x0A, and `ObservedAddrReply`, 0x0B).** The observe step of a
self-announcement exists for one use, a card owner's learned address
(CONTACT-CARD.md section 3): a node asks a peer what address it sees the
request come from, and the responder answers with the source address of
the request's TCP connection (`observedAddrOf`: IPv4 or IPv6 as raw bytes
under a family byte, no port; a transport that knows none answers with
the usual acknowledgement). The claimed sender is bound to the handshake
key as for every request; the reply carries a length byte and nothing
else decodes. A peer learns nothing from the request that it did not see
(the source of the connection). The DHT listen address self-announcement
is D22-06 (built, below).

**Client self-announcement (D22-06; built, `Network/DHT/SelfAnnounce.hs`,
suite `self-announce`).** `AnnounceSelf` (type byte 0x11: NodeId(32),
port(2)) asks a node to check the sender's DHT port; `AnnounceSelfReply`
(0x12: NodeId(32), status(1): 1 listed, 2 unreachable, 3 refused). The node
dials the source address of the asking connection only, at a port 1024-65535,
on a connection of its own, and lists the sender only when a Noise IK
handshake there proves the same key and a ping is answered. A failure is
answered at a 3 s deadline. A node with a dialable node of a public network in
its table refuses a private, loopback or link-local source, so a LAN address is
not passed on to the Internet; a purely private table lists it. The setting is
switched on only in the dialog and kept in the identity store (L22-08); off
works offline. Bounds: 6 checks per source /24 or /48 per 600 s,
1 per node per 60 s, 30 per 60 s in all, 4 at once, 2 announced nodes per
network in a table (checks under way counted). The client, when the setting is on and in effect, asks 3
random connected nodes every 900 s once listed, every 150 s while not.
Switching off restarts the DHT node with a new key (a bootstrap node keeps its
stored key). All values are T01/T03 values for later review.

## 4. Dandelion++ for publication

The node that stores a presence record sees the IP address of the node that
sent it. Today that is the publisher. With Dandelion++ it is a random node
a few hops away.

- **Stem:** the publisher sends its record in a new DHT request, `StemStore`,
  to one stem successor. Each node that receives a `StemStore` forwards it
  to its own stem successor, or with probability 0.1 "fluffs" it: it stores
  the record at the closest nodes with the normal store.
- **Stem graph (Dandelion++):** every epoch (10 minutes) each node picks two
  stem successors at random from its routing table. Each incoming stem
  neighbour is mapped to one of the two, so a path does not change inside an
  epoch. The node's own records always go to one fixed successor of the
  epoch.
- **Fail-safe:** every node on the path starts a random timer. If the record
  cannot be found in the DHT when the timer ends, that node stores it
  itself. A stem node that drops records therefore cannot hide a user.
- **Timing:** each stem hop waits a random 50–500 ms before forwarding (the
  existing jitter).
- **What a stem node learns:** only that some node published an encrypted
  record under a rotating, opaque key (presence v2). It does not learn whose
  record it is.
- **Code to reuse:** `Network/Dandelion.hs` has the stem/fluff choice, epoch
  rotation and jitter. It has one stem peer, not two with a per-neighbour
  mapping, and no fail-safe timer; both are added.
  `DHT.routingPolicy` already marks which requests to stem.

**Built (2026-12-19, lane A; queue A5 part 4).** As designed, with these
details. `Network/DHT/Stem.hs` (new) holds the stem graph, the fail-safes
and the relay limit; `Network/DHT.hs` what a node does with a record.

- `StemStore` (type byte 0x0C): NodeId(32), len(4)+key, len(4)+value,
  hops(1); at most 10 hops. A relayed request is acknowledged at once and
  the forwarding runs on in the background, after the 50-500 ms jitter
  (`Network/Dandelion.hs` `stemJitter`, waited in `forwardStep`; fifth
  review, B1, 2026-12-19: a relay drew it and discarded it until then).
  A node fluffs (keeps the record
  and stores it at the closest nodes) with probability 0.1, at 10 hops,
  with no dialable node, when its fail-safe list is full (256 records), or
  when the successor it picked did not acknowledge.
- **The gate (N2; owner decision D22-08; 2026-12-22, A5 part 7).** The
  publisher sends its own record only as a `StemStore`, and only while its
  dialable nodes are of at least 3 distinct networks (IPv4 /24, IPv6 /48 of
  the address in the node's `host:port`, `Netgroup.hs`; a node known by a
  host name is of no network). The epoch's two successors are of two
  different networks: two networks are drawn, then a node in each, so many
  identities in one network weigh as one. A successor is asked, then the
  other when that one does not acknowledge. With too few networks, with
  the fail-safe list full, or when neither acknowledges, the record is held
  back: nothing is stored from the node's own address, nothing is kept, and
  the status line and the Privacy panel say why (for example "not
  published: need 3 other networks"). The next maintenance round tries again
  once 3 networks are known. A record sent and not found
  ("not confirmed") gets one such early round per announce period (900 s) at
  most, then waits for the period. `presence.announce` counts `stemmed_total` and
  `deferred_total`. Until the relay publish path (part 3) exists there is no
  other way out. The fail-safe is registered when a successor acknowledges,
  with the time of the acknowledgement (`Stem.hs` `stemNow`), never at the
  send (third review, B2, 2026-12-19). The fail-safe of the node's own
  record looks it up and stores nothing: a record not found is reported
  "publication not confirmed". **Changed on review B2 (2026-12-19):** the
  successor is chosen per record (Dandelion++ chooses per transaction),
  not fixed; the owner confirms it or asks for the fixed successor back.
- A node relays a record only from a transport-authenticated sender (Noise
  IK), only a presence v2 record under its own slot key (a relay
  announcement, which `Store` also keeps, is refused: since 2026-12-22,
  section 5), well signed and
  fresh (the checks of `Store`; the replay window is not written at a
  relay that forwards, one that fluffs keeps the record and writes it),
  and within its budget (`admitRelay`): 120 records per sender per
  60 s, at every hop. A record under a key of the node's own slot
  (`dhSelfKeys`) is refused outright, nothing consumed (fourth review,
  B1, 2026-12-19: a stem path can come back to the publisher, which would
  otherwise fluff its own record from its own address, counted stemmed;
  the transport acknowledges the refusal, so the previous hop keeps its
  fail-safe; the residual below). One budget: the hop count of a `StemStore` is the
  sender's claim and selects nothing (third review, B1, 2026-12-19: the
  second build keyed the budget on it, so a sender that wrote 0 got 120
  where an honest relay at hop 1 got 10; the second build's one budget of
  10 had refused the eleventh record of every round at hop 0, review B2).
  The sender of the first hop is seen by its successor. The `Store` the
  nodes that keep the record receive comes from the node that fluffed,
  not from the publisher. A sender over the budget has the surplus refused
  and is answered like one that took it; a relay keeps a fail-safe for
  what it forwarded, a publisher only reports its own record as not
  confirmed. A relay whose successor does not acknowledge fluffs once and
  registers nothing.
- Fail-safe: every node that stems or forwards a record keeps it, once
  its successor acknowledged it, with a timer of 8-14 s from that
  acknowledgement; when the timer ends and this very record is not under
  its key (locally or through a lookup), a node that relayed it stores it
  itself and at the closest nodes (`Service.hs` `stemLoop`, every second);
  the publisher stores nothing (above). A later record found under the key
  counts only if it is of the same namespace and owner, validly signed and
  fresh: a storer can forge the rest. The
  fail-safes of one record owner settle oldest record first (review B1,
  2026-12-19: the replay window refuses a record older than the last one
  kept of its owner, so a newer one settling first made every node refuse
  the older one, and `runDueFailSafes` reported it stored; a refused record
  is not counted now, and its `Store`s are not sent either; each due
  record is settled on its own, one that throws is counted as not kept).
  **The lookup shows the storers the stem.** A node that does not hold the
  record sends `FindValue` for its key from its own address, and the
  iterative lookup converges on the closest nodes, which are the ones the
  fluff stored at. So 8-14 s after every publication the publisher, and
  8-14 s after each relay every relay node, is seen by the storers by
  address, and the lookups can be timed against the store. The stem hides
  the publisher from the storers for the `Store` only.
- A `StemStore` counts against the per-connection store cap of
  `DHT/Transport.hs`; a raw value is never kept.
- T01/T03 open before the wire freeze: the type byte, the layout and the
  parameters (epoch 600 s, 2 successors, fluff 0.1, 10 hops, fail-safe
  8-14 s from the acknowledgement, 256 fail-safes, one budget of 120
  records per sender per 60 s at every hop, 1024 senders remembered). The
  budget and its consequence: a sender that brings more than 120 records
  per 60 s through one node, at any hop, has the surplus refused and
  acknowledged as taken; 8-14 s later a relaying sender's fail-safe stores
  it from its own address, a publisher's reports it not confirmed; the wire
  hop count selects nothing (third review, B1).
  Whether 120 is the right budget is the owner's.
- Residual (threat model A69): a successor that acknowledges but refuses
  or drops the record leaves it unpublished, unless a later relay's
  fail-safe stores it; the publisher says "not confirmed". A relayed record
  still goes out from the relay's address at its fail-safe, with no
  dialable node or with a full fail-safe list. An authenticated peer can
  fill the 256 fail-safes and so hold a node's publication back. The
  publisher's fail-safe lookup shows the storers its address (above; the
  Dandelion arrival check, D22-07, is not built). All 1024 remembered
  senders taken (each needs one authenticated connection and one record a
  minute): a new sender is then refused like one over the budget (evicting
  the sender whose window is oldest would bound each sender by the budget
  but lift the bound on the whole; the owner's). Lookups still go direct
  (N3). An attacker with nodes in 3 networks passes the gate.
  **A stem path can come back to the publisher** (fourth review, B1,
  2026-12-19): the successor of a sender is never that sender, but with
  two successors and few dialable nodes the path is a walk over the same
  nodes (three nodes that all know each other: back at hop 2, every
  time). The publisher refuses its own record; the fail-safes of the
  relays on the path then store it, each from its own address, so in a
  network that small the stem hides nothing of the relays for the `Store`.
- **Open (owner decision, asked 2026-12-19, review of A5 part 4):** how
  the fail-safe checks, before the wire freeze. (1) As built: the storers
  see the lookup of every node of the stem, the publisher first, and can
  time it against the store; accepted only if the owner says so. (2) The
  check goes through the node's stem successor, which asks the closest
  nodes: the storers see the successor, which carried the record already;
  needs a new request (a relayed lookup: a T01/T03 value). (3) A longer,
  randomised check window: the lookup is further from the store in time,
  but still from the node's own address. (4) No lookup at the publisher,
  a direct store on timeout: every publication would then be stored from
  the publisher's address 8-14 s later, and the stem would hide nothing.
  Not built: any of (2)-(4).
- **Open (owner decision, asked 2026-12-19, review of A5 part 4, B1 and
  B2):** (1) Own records go to either successor of the epoch, chosen per
  record, where the design above says one fixed successor; confirm, or
  ask for the fixed successor back (then the publisher's budget alone
  keeps a round whole through one node). (2) The one budget: 120 records
  per sender per 60 s at every hop (a round is one record per contact, a
  second apart; the transport's per-connection caps bound a sender as
  well), with the consequence above (a sender's surplus is kept by its own
  fail-safe, from its own address). A T01/T03 value. (3) The full sender
  table (1024): refuse new senders, as built, or evict the one whose
  window is oldest (the residual above).
- **Open (owner decision, asked 2026-12-19, fourth review of A5 part 4):**
  the loop above. As built: the publisher refuses its own record and the
  fail-safes of the path store it from their addresses. The record
  carries no path state, so a relay cannot tell a loop from a forward
  except by its own keys; confirm, or name another handling.
- Suite `dandelion` (20 tests, 14 new; an MVP suite of the `network` shard
  now; `testOwnRecordReturning`: three nodes that all know each other,
  P's own record back at hop 2 is refused, nothing kept or fanned out,
  the last relay's fail-safe stores it with its own sender;
  `testDirectPublicationRefusals`: a full replay window still sends the
  record to the peers, a replay is reported not announced;
  `testForwardStepWaitsJitter`: the `StemStore` reaches the successor no
  sooner than 50 ms after the forward began, measured by the monotonic
  clock, and with the draw discarded the suite fails) and
  `dht-transport` `testServerPolicy`.
- **The arrival check (D22-07; 2026-12-22, A5 part 8).** The publisher no
  longer looks up or stores its own record. 20-45 s after its successor
  acknowledged (drawn per record) it asks through the other successor of the
  epoch, of another network. `StemCheck` (0x0F): NodeId(32), token(16),
  len(4)+key, hops(1), at most 6. `StemCheckReply` (0x10): NodeId(32),
  token(16), status(1: 0 pending, 1 found, 2 missing), len(4)+record (empty
  unless found, at most 2048). Every request is answered at once and the
  asker polls by sending it again each second (a poll never extends the 45 s
  an entry lives; entries are keyed by sender and token; every hop draws a
  fresh token). A hop forwards, or with probability 0.25, at the hop limit,
  or with no successor that answers, looks the key up itself and returns only
  a presence record that passes the `Store` checks. The publisher accepts its
  exact bytes or a later record signed by its owner. Otherwise the record is
  sent once more through the successor asked and checked through another;
  then "publication not confirmed". Limits: 256 entries, 32 unanswered per
  sender, 120 new checks per sender per 60 s; own checks have their own 128
  places (D22-26). A node asked about a key of its own behaves like a relay
  (same jitter, pending answer) but never looks it up.
- **Hop counts (both frames).** The publisher starts from 0 raised to 1 with
  probability 0.1, and every node raises a count with the same probability, so
  no value is the publisher's alone (before, only a publisher sent a
  `StemStore` with 0). The counts only cut loops: the fluff coin (0.1) and
  the lookup coin (0.25) end a path, so paths are longer than before (a mean
  of 10 for a record). A 0 is still likelier from a publisher than any count.
- **What is left (A69).** The relays' own fail-safes still look up directly,
  so storers see the relay addresses, the first successor's included (owner:
  accepted for the MVP). An observer at the asked successor sees one check
  per record of a round, spread over about 25 s plus the round, so it learns
  about how many records its neighbour published. A node of the store path
  that drops a record and is also on the check path can answer with its copy
  and the publisher believes it arrived. An older node on the check path
  makes a relay look up itself; asked directly, the publisher reports not
  confirmed. The path is bounded by probability and the 45 s, not strictly
  by 6 hops.
- **Host names (D22-28; 2026-12-22).** A node whose address is a name counts
  for the network of the address the transport connected to, learned from an
  exchange it answered after its Noise handshake, kept beside its routing
  table entry, replaced at each, dropped with it. Numeric addresses count as
  written. So many names of one machine count once.
- **Own network (L22-01; 2026-12-22).** One filter wherever the stem graph is
  built (the gate, the successors of own and relayed records, the retry and
  the arrival check's first hop): a node counts only after it answered an
  exchange following its Noise handshake (so no unanswered seed or hearsay
  entry), and never when it is in this node's own network: the /24 or /48 of
  the source address of its latest connections (16 remembered), of its
  advertised endpoints and of its verified learned address. A peer's report
  can only exclude. Once any public node is known, private, link-local, ULA
  and CGNAT nodes do not count either; with only private ones known they count
  by their own prefixes. Fewer than 3 other networks: held back. A successor
  that falls into an own network is replaced at once. While too few count,
  maintenance asks up to 8 silent nodes each round. **Not excluded:** the own
  public address behind a NAT that is neither advertised nor learned; a local
  network wider than a /24 (or /48); addresses reached through some VPNs or
  several uplinks; names are not looked up. The arrival check's later hops are
  chosen by those nodes under their own filter.
- **After a stop (2026-12-22, review F1, F2).** A closed DHT transport
  dials nothing again, so checks and forwards still waiting in their threads
  send nothing from this node after the user goes offline, turns discovery
  off, switches to relay-only or locks; waiting checks end at their next
  step, and a restarted service is a new transport. What is kept of a node's
  connection stays within the routing table.
- **Consequences of L22-01.** One public node becoming known makes a purely
  private group stop publishing (fails closed), so a hostile public node can
  cause that. A network used earlier stays excluded until 16 newer source
  networks or a restart.
- Not built: section 5 (N1, N2, N3); the test-network `dht` scenario with
  a dropping stem node (MVP-09).

**Publishing through the relay (D22-08; A5 part 9, 2026-12-22).** This replaces what this section says
about having no other way out. When a record of the node's own (presence or card reach) is held back (too few
networks, too many records in passing, silent first nodes), or the arrival check has failed for the last time,
the publisher gives it to a relay the user configured (never one a contact or a card names), in order, with a
fresh key per request. Never offline, locked, since a lock, in relay-only (nothing is published then), with the
direct-only path, or after the DHT service stopped. No relay, or all refuse: held back as before, with the same
status text. Accepted: "sent through your relay; arrival not confirmed" (no arrival check is made for it, and
no early retry; the next announce period publishes afresh).

- The relay (public relay mode with `relay_publish = on`, or `relay_announce = on`, which includes it) takes only a
  presence v2 record that is well signed, fresh and within 2048 bytes; then needs its DHT node; then its limits (64
  per source address and 100 in all per 60 s); then the same 3-network gate. It sends one `StemStore` to a
  successor. It never `Store`s the record itself, keeps no fail-safe or arrival check for it, and refuses the
  same bytes when a stem path brings them back (hashes kept 300 s at most, at most 1024, with no client).
- Frames (T01/T03, open before the freeze): LIVE-RELAY.md.
- **What is learned:** the storers see an address that is not the publisher's (the stem's, after the relay);
  the relay sees the publisher's address together with the record and its key, and can link the records of one
  address. It cannot read them. Every configured relay that is asked may see this, also one that refuses.

## 5. Details (owner, 2026-12-17)

- **N1:** node exchange shares DHT nodes only. A public relay (headless
  relay mode) may announce itself in the DHT, through a setting that is off
  by default and shown with a warning. Clients list announced relays and
  use one only after the user adds it, because an attacker could announce
  many relays to watch who connects when (relays see addresses and timing,
  not content). In the MVP.
- **N2:** "enough nodes" counts distinct networks (address prefixes), so
  several nodes of one attacker on one subnet do not count as many. With
  too few, the record goes through the user's relay if there is one;
  otherwise it is not published until there are enough, and the status
  says "not published: need 3 other networks". Connecting out, open sessions,
  invitation addresses and queued messages are unaffected.
- **N3:** MVP: publications hidden; fewer lookups (cached, and made when a
  reconnect fails) and decoy lookups for random keys. MVP2: lookups through
  the user's relay. Research: onion-routed lookups.

**N1 built (2026-12-19, lane A; queue A5 part 5).** As decided, with these
values (all T01/T03 open for review before the wire freeze):

- **The setting.** `relay_announce = on` (switch `--relay-announce`), off
  by default; `umbravox relay` prints the warning at the start, which
  also names what else the operator consents to: the process then serves
  DHT requests for other nodes and stores their sealed records and relay
  announcements. It needs
  `relay_host` (the default `<host>` is refused: fail closed) and
  `dht_bootstrap` nodes, and takes `relay_dht_port` (default 7854). The
  relay then runs a DHT node of its own with a fresh key per boot (never
  its relay key across two protocols) and publishes its entry every 900 s
  from the service's announce round, which says what it did: kept here
  or not (a full replay window), and how many nodes were asked (a node
  asked is not a node that kept it).
- **The record.** A `SignedRecord` in the new namespace
  `uv-relay-announce-v1` (the second namespace a node keeps; presence v2
  is the other) under the key of its own owner,
  `SHA-256("UmbraVOX-DHT-RelayAnnounce-v1" || owner)`, so only the
  announcer can write its slot. The owner key is Ed25519 of a seed derived
  from the relay's X25519 secret, `HKDF-SHA256(salt
  "UmbraVOX_RelayAnnounceKey_v1", IKM secret, info "ed25519", 32)`: a
  relay needs no second key file. Payload: `version(1) || port(2) ||
  hostLen(1) || host || relayKey(32)`; TTL 3600 s. The host is strictly
  bounded (ASCII letters, digits, `.`, `-`, `:`, 1..253 bytes, a letter or
  digit first and last, no `..`), so a listing can carry no terminal
  markup. Nothing provably binds the owner key to the relay key (the
  reader learns the owner key from the record itself): a signature shows
  that the announcer holds the owner secret. The relay is authenticated
  where it matters, by the Noise IK handshake against the key of the entry
  the user added, so a record naming a wrong address or key for a real
  relay fails there and is never used.
- **Storage.** A plain `Store` at the closest nodes (`fluffKeeping`, kept
  here too), not through a Dandelion++ stem: a public relay announces its
  own address. A `Store` passes one check (`checkedRecord`): by namespace,
  a relay announcement under its own slot (`checkAnnouncement`: fresh,
  well signed, payload decodes) or a presence v2 record under its slot;
  the replay window is written for both. A `StemStore` passes the same
  check and then refuses a relay announcement (since 2026-12-22; until
  then it was admitted), so an announcement only ever arrives directly.
- **One network's share (owner decision 2026-12-22; A5 part 6).** A node
  indexes an announcement only when a `Store` brought it from an address
  the node's transport observed, and counts it against that address's
  network: IPv4 /24, IPv6 /48, an IPv4-mapped or 6to4 address as the /24
  inside it (`Network/DHT/Netgroup.hs`; private and loopback addresses
  alike, no exception). Never anything the record claims: the announced
  host is not looked at. At most 2 entries per network (the oldest of
  that network goes); with 32 held, the oldest entry of the most
  represented network goes; a slot's next record replaces its entry and
  counts where it came from now; the node's own announcement is not
  counted and not displaced. A listing serves the newest of every network
  first, then the second. No observed address: the value is kept but not
  listed. All decided in one atomic update. T01/T03: the prefix lengths
  and the quota.
- **The listing.** New DHT messages `ListRelays` (0x0D: NodeId) and
  `ListRelaysReply` (0x0E: NodeId + count(1) + [len(2) + raw record]; at
  most 8 records of at most 2048 bytes, 3000 bytes together; a count over
  8, a record over 2048 bytes and trailing bytes do not decode). A node
  keeps an index of the announcements it stored (at most 32, newest first,
  one per slot, two per network as above; a record that is no longer fresh leaves it at the next
  listing, and only that record: an announcement kept during those checks
  stays) and answers at most once per requester per 60 s (as
  `SampleNodes`; a refused request gets an empty list, which the client's
  wording says). A client asks 3 random dialable nodes, keeps only a reply
  that names the node asked, checks every record itself (its slot, fresh,
  signed, payload decodes) and shows at most 8 distinct entries
  (`listAnnouncedRelays`, `Network/DHT.hs`).
- **The client.** Settings > Discovery > 6 opens the Announced relays
  dialog (command `CmdOpenAnnouncedRelays`): the listing with the warning
  that anyone may announce one and none is used until added; `a`/Enter
  puts the selected entry into the existing relays prompt (confirmed list
  = `CmdSetRelays` = `applyRelaySetting`, the only way a relay is
  configured), `r` or the dialog's List again button lists again (the same
  action: the last listing is forgotten first, then the command asks
  anew; an IPv6 literal is shown bracketed with its port). A listing is made only with Internet
  discovery on; offline, relay-only and discovery-off say so instead.
  Nothing of the listing is stored; `relays.announced` logs `found`.
- **Residual.** A record under a key that is not its own slot is kept
  nowhere (`checkedRecord`), but anyone may announce under a slot of its
  own, and Sybil announcements are expected: the user's approval is the
  mitigation for use, not for finding. One network fills at most 2 places
  of an index, but an attacker with many networks (many /24s or /48s; a
  single IPv6 /32 holds 65536 /48s) can still crowd honest relays out of
  discovery. The quota is on where the `Store` came from, not on where the
  announced relay is. A third party that stores a copy of a relay's record
  at a node before the relay does places it in its own network's share
  (the relay's own `Store` of it is then a replay) and can evict it with
  two of its own, until the relay's next publication (900 s). Relays behind
  one NAT or in one /24 share 2 places. A record that is not listed (no
  room, no observed address) is still kept in the value store, whose 2048
  places have no per-network share. A record may name a real relay's key at
  a wrong host (fails at the handshake, confusion only); the listing is the
  view of three nodes, their answers taken in turn (the first record of
  each, then the second), so one bad peer among those asked cannot fill the
  8 shown and hide the others'; a listing within the 60 s interval of the
  same nodes may come back empty, and the status says so.

## 6. Acceptance

- The relay announcement: off by default; a client never uses an announced
  relay the user has not added; malformed and oversize announcements.
- The distinct-network count; publication waits (or goes through the relay)
  below it; decoy lookups are indistinguishable on the wire from real ones.
- Unit tests: `SampleNodes` and `StemStore` encoding with malformed,
  oversize and truncated input; a received node with a bad key never enters
  the table; the stem graph and the per-neighbour mapping are stable within
  an epoch; the fail-safe stores a record that a stem node dropped; fluff
  probability, rate limits.
- A multi-node test (in-process): the node that stores the record does not
  see the publisher's address.
- The test network (MVP-09): the `dht` scenario with five or more nodes,
  including a dropping stem node.
- The strict build includes node exchange and Dandelion++. `mvp-gate` and
  `mvpExcludedFeatures` change with them, and the `dandelion` suite becomes
  an MVP suite.

Status 2026-12-19 (section 4 built; section 5: N1 built, N2 and N3 not):

- Relay announcement (N1): built 2026-12-19 ("N1 built" above; suite
  `relay-announce`: the entry and its bounds, the keys, the record (fresh,
  expired, another key, a tampered payload and a tampered signature, forged,
  another namespace), the codec
  (bounds, malformed), the index (32 kept, newest first, replaced, expired
  gone, the limiter), a leg over a real service node (published and kept
  under its slot, listed by another client, nothing under another key, a
  raw `ListRelays`), and the client (`testClientNeverUses`: offline,
  relay-only and discovery off say so, an IPv6 literal is shown bracketed;
  over a real node the dialog lists
  the relay, nothing is configured, Enter opens the relays prompt with the
  entry, confirming it adds it, and `r` and the List again button each list
  again; on an 80x24 terminal the scrolled dialog's entries and buttons take
  the clicks and Up/Down keep the selected entry drawn; a refused listing is
  made anew when the dialog is opened again; one peer answering eight does
  not hide another's one). Acceptance, the first line: off by default
  (`options` `testRelayAnnounceOffByDefault`, `relay-runtime`), never used
  before the user adds it, malformed and oversize announcements do not
  decode and are kept nowhere.
- The distinct-network count and the decoy lookups (N2, N3): not built.
- N3 cache and route order (2026-12-22, D22-10, D22-37): known addresses
  (cached, then stored or the card's), a lookup only when none connected,
  then relays. The cache is memory only, per contact (card: token and
  owner key), positive entries at most the record's life and 3600 s, one
  lookup per key per 60 s, 512 entries; dropped on a failed dial, removal,
  block, discovery off, relay-only, offline and lock
  (`Network/LookupCache.hs`, suite `lookup-cache`).
- N3 decoys (2026-12-22, D22-09): 2 per real lookup and a background bundle
  of 3 at random times, mean 900 s; values and residuals: threat model A89
  (`Network/DHT/Decoy.hs`, suite `lookup-decoys`). Every real lookup asks
  all three epochs; the dial starts at the first record that opens. T01/T03:
  the counts, times and bounds.
- Unit tests, built: `SampleNodes` (`node-exchange`); `StemStore` encoding
  with malformed, oversize and truncated input (`dandelion` `testStemCodec`);
  a received node with a bad key never enters the table (`node-exchange`);
  the stem graph and the per-neighbour mapping stable within an epoch
  (`testStemGraph`); the fail-safe stores a record that a stem node
  dropped (`testFailSafe`); fluff probability at the hop limit and the
  rate limits (`testRelayHopLimit`, `testRelayRefusals`: one budget of 120
  per sender per 60 s at every hop, the window, a claim of hop 0 refused
  no later than one of hop 3; the 0.1 coin itself is injected in the
  tests, its draw is `coinFlip` of `Network/Dandelion.hs`); the fail-safe
  stores a record only when a successor acknowledged it (`testForwardStep`,
  `testPublisherPaths`, `testRelaySlowSuccessor`, third review B2); the
  fail-safes of one owner settle oldest first (`testFailSafeOrder`,
  review B1); a round of eleven records through one successor is relayed
  whole, every record admitted at the next hop, and one of forty is spread
  over two (`testPublisherRound`, reviews B2 and B1); the per-neighbour
  mapping is drawn once under concurrency (`testStemGraph`).
- A multi-node test (in-process), scoped to what it shows
  (`testFluffNodeStoresNotPublisher`; it was `testStorerDoesNotSeePublisher`
  before the review of 2026-12-19): the `Store` the storer receives is the
  fluffing node's, not the publisher's (P sends to R, R to F, F stores at
  S; S holds the value of P's `StemStore`; before the fail-safe S got one
  message, F's `Store`, none from P). The acceptance line above, "the node
  that stores the record does not see the publisher's address", does not
  hold for the fail-safe lookup: P's lookup for the key reaches the
  storers from P's address 8-14 s later, and the test asserts it (section
  4, "Open (owner decision)"). Not met as written until the owner decides.
- The test network (MVP-09), the `dht` scenario with a dropping stem
  node: not run (lane B; the image is being built).
- The `dandelion` suite is an MVP suite (the `network` shard,
  `secureMVPSuites`). `mvpExcludedFeatures` names nothing of Dandelion++,
  so it did not change.
