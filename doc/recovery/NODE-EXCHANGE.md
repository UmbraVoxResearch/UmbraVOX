# Node exchange and Dandelion++ (MVP, owner decision 2026-12-17)

> **Owner amendment 2026-12-18 — MVP-S01–S12 and MVP-BUILD-01:** The first production MVP is Linux x86-64 terminal, live one-to-one text, locally generated identity, accepted/pinned contacts with separate optional independent verification, unified signed card/QR/link and explicit requests, reciprocal discovery, opt-in LAN/DHT, automatic permitted direct/relay, simple settings, replaceable signed bootstrap and no central registry. Normal product builds must generate validated distributables for every supported target in repository-root `dist/`, without automatically publishing. The later decisions supersede conflicting earlier first-MVP UX/authorization instructions; D06-C, prior technical/assurance rules, deferred scope and all original charter goals remain.  [Binding execution plan](FINISH-PRODUCTION-MVP.md). Existing technical/historical content below is retained; it is not evidence of new implementation.

Status: decided, design below; the details of section 5 were decided by the
owner on 2026-12-17. Section 2 (removing the chat-peer PEX) is done
(2026-12-18), and so is section 3 (node exchange, 2026-12-18: "Built" at
its end); sections 4 and 5 are not implemented yet.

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
itself, with a dial-back check on the DHT port that makes an ordinary
client node dialable, is still the owner's decision: it is not built.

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
  says "not published: network too small". Connecting out, open sessions,
  invitation addresses and queued messages are unaffected.
- **N3:** MVP: publications hidden; fewer lookups (cached, and made when a
  reconnect fails) and decoy lookups for random keys. MVP2: lookups through
  the user's relay. Research: onion-routed lookups.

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
