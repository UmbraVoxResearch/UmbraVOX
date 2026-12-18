# Node exchange and Dandelion++ (MVP, owner decision 2026-12-17)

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

**Decided 2026-12-18 (OWNER-DECISIONS.md, "DHT announcement, leaf
listener, bootstrap bundle"):** a node that is not in someone's bootstrap
list never became dialable to others, because nothing told a responder its
listen port. The owner chose C after a privacy and a security review (AI
reviewer agents, not the independent review):

- Standing nodes (`dht_bootstrap_node = on`) announce their address; the
  responder dials back the observed source address over Noise IK to the
  same key, on a separate connection, with one pending dial-back per /24
  (IPv4) or /48 (IPv6) and a global budget. Not built.
- Ordinary clients are leaves and open no DHT listener. A switch lets a
  client serve: off by default with a warning, never in Penumbra, a hard
  warning in Daylight and Glare, off on every reach-mode change. A serving
  client uses a new key at every start and at every IP change (owner
  confirmation pending). Not built.
- Bootstrapping is about the same under every option: a client's key is
  new at every start, so a client entry never serves as a bootstrap entry.
  A new node joins through a signed seed list or a bootstrap bundle
  (`umbravox://bootstrap#...` and a QR code) from publishers the user chose
  and pinned. Not built.

What the reviews found in the code built above (TODO "DHT review
defects"; threat model A58, A64), all confirmed by reading the code and
fixed the same day (each fix has its Finding/Vulnerability/Fix/Verified
record at its test in the node-exchange or dht-record suite):

1. The sample limiter is keyed by the requester's node ID, which is free:
   1,024 fresh keys a minute fill it and every honest requester is refused,
   and fresh keys crawl the whole table.
2. Inbound DHT connections have no handshake or idle timeout: 128 silent
   connections shut the listener. The comment that the listener caps
   connections per IP was wrong; there was no such cap.
3. The pool lock is held while connecting and a failed exchange is retried
   once: a sample of 16 addresses that never answer blocks every outbound
   RPC for up to 16 x 2 x 8 s per peer, every round.
4. The loopback check reads the text of the address: a DNS name, 0.0.0.0
   and ::ffff:127.0.0.1 pass, LAN ranges are not filtered, and lookups
   follow FindNode replies to any address.
5. The buckets have no cap per IP prefix, so one machine on many ports
   fills them (Sybil).
6. Presence is published to routing entries that have no address.

The fixes:

1. The limit counts per network (IPv4 /24, IPv6 /48); only a loopback
   requester, which has no network, counts per node ID.
2. 10 s for the inbound handshake, 120 s between requests, at most 8
   inbound connections from one network (128 in all). Found while fixing:
   the first connection over the cap ended the accept loop, so the
   listener never accepted again; and closing a refused connection
   gracefully waited up to 5 s for the peer, stalling the loop. Both fixed:
   a refused connection is closed at once and the loop goes on.
3. No pool lock while connecting; the outbound handshake is bounded by
   the round-trip timeout (found while fixing: it had none, so a peer that
   accepted and stayed silent held a request for ever); no retry when the
   session was just opened; at most 8 pings per exchange round; an
   address that did not answer is skipped for an hour, under any node ID.
4. One address rule, `Network/DHT/Address.hs`: an address learned from
   the network must be a numeric IP (an IPv4-mapped IPv6 address read as
   IPv4) and no more local than the node that sent it (public from
   public, LAN or public from LAN, any from loopback); unspecified,
   multicast, reserved and IPv4-compatible addresses never. Node exchange
   and both lookups apply it. Configured entries may still be DNS names.
5. One network holds at most 2 places in a bucket and 10 in the table,
   active and replacement entries counted; loopback is exempt.
6. `publishPresence` uses the closest nodes with an address.

Residual risks the reviews named, accepted or open: A59 to A64 in the
threat model (a crawl of serving nodes, the first stem hop of a leaf knows
it published, colluding standing nodes link contact pairs, seed operators
see every join, a kept key links locations, Sybil).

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
- **What the first hop learns (security review 2026-12-18):** a leaf never
  forwards stems, so the first hop that receives a `StemStore` from a leaf
  knows that leaf published it. Dandelion++ hides the publisher from the
  storer, not from the first hop. The owner kept plain Dandelion++ (a random
  first hop every epoch, no guard), 2026-12-18; threat model A60.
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
