# MVP implementation status — candidate work register

> **Owner amendment 2026-12-18 — MVP-S01–S12 and MVP-BUILD-01:** Documentation-only update; no new runtime implementation or verified result. WF-01..10 are new static source findings. UVS-00..11, UVS-BUILD-01, UAT-01..33 all OPEN/BLOCKED pending exact implementation and test evidence. Existing candidate records below remain historical. [Binding execution plan](../../../doc/recovery/FINISH-PRODUCTION-MVP.md). Existing technical/historical content below is retained; it is not evidence of new implementation.

Status: **working register**, updated as work lands. Claims here are limited
to what exists in the tree and has been exercised through `./uv` in a VM.
No entry is assurance by itself; the release gate is
`doc/recovery/MVP-00-THREAT-MODEL.md` §4 and remains BLOCKED.

## Implemented in this candidate

### A5 (part 8) — The arrival check goes through the stem (D22-07) (2026-12-22)
- The publisher asks through the other first hop instead of looking its
  record up; one more sending the other way, then "not confirmed". The first
  hop count no longer marks the publisher. Unit and in-process tests only
  (`stem-check`, `dandelion`); not exercised on the test network or an
  installed package. Residuals: threat model A69.

### A5 (part 7) — Publication only through three networks (N2, D22-08) (2026-12-22)
- A node publishes its own presence and card reach records only as a
  `StemStore`, only while its dialable nodes are of at least 3 networks
  (IPv4 /24, IPv6 /48), to successors of two different networks. Otherwise,
  with silent successors or a full fail-safe list, the record is held back
  and the user told; the node never stores it from its own address, its
  fail-safe included. UAT-18's cases are unit tests in `dandelion`
  (`DandelionGate`); not exercised on an installed package.
- Not built: the relay publish path (until then a small network publishes
  nothing), the Dandelion arrival check. Testnet `dht` and `journeys` need a
  new layout and were not run.
- Runs: the dev build and 23 affected suites passed; `./uv check complexity` 436 files, max 8, passed; the
  full gates were not run.

### A5 (part 6) — One network's share of the relay announcements (owner decision 2026-12-22) (2026-12-22)
- A node indexes a relay announcement only from a `Store` whose source
  address it observed, at most 2 per network (IPv4 /24, IPv6 /48); a full
  index drops the oldest of the most represented network and never the
  node's own; a listing serves one per network first. A `StemStore` of an
  announcement is refused. No new wire value. Suite `relay-announce`
  extended. Open: many networks can still crowd the list (threat model
  A70); T01/T03 prefix lengths and quota; independent review.

### A5 (part 5) — Relay announcements in the DHT (N1; owner decision 2026-12-17) (2026-12-19)
- `relay_announce = on` (off by default, warned at the start; needs
  `relay_host` and `dht_bootstrap`; `relay_dht_port`) makes `umbravox
  relay` run a DHT node of its own (a fresh key per boot) and publish its
  entry every 900 s as a signed record in the namespace
  `uv-relay-announce-v1` under its owner's slot
  (`SHA-256("UmbraVOX-DHT-RelayAnnounce-v1" || owner)`; the owner key is
  Ed25519 of a seed derived from the relay's X25519 secret; TTL 3600 s;
  the host strictly bounded). T01/T03 open: the namespace, the labels, the
  payload layout, the type bytes 0x0D/0x0E.
- A node keeps such a record only under its own slot, fresh, signed and
  decodable, at most 32 (newest first, one per slot), and answers
  `ListRelays` once per requester per 60 s with at most 8 records (3000
  bytes together); oversize, over-count and trailing input does not
  decode.
- The client (Settings > Discovery > 6, Announced relays) lists what three
  of its nodes keep, checks every record itself, and never uses a listed
  relay: `a`/Enter goes through the relays prompt, whose confirmed list is
  the relays setting. Only with Internet discovery on; offline, relay-only
  and discovery off say so. Nothing of a listing is stored.
- Suite `relay-announce` (new; network shard, MVP and core lists);
  `relay-runtime` and `options` extended. Threat model A70.
  Checks: see the HANDOFF entry "A5 Relay announcements in the DHT, part 5
  (N1)" (devbuild, suites, complexity on the final tree, 2026-12-22; not `./uv build`, `./uv test`,
  `secure-mvp-strict`, `./uv check` as a whole).

### Live relay — a connection is closed only by its own thread (TODO list E) (2026-12-19)
- Finding: live-relay "20 immediate joins, each acknowledged in order"
  failed in the strict gate of the batch (18 of 20 rounds). The relay
  closed a connection from a thread other than its reader; a reader the
  IO manager had already woken, or a sender in progress, then used a
  descriptor number the close had freed and the next connection had
  reused, and read or wrote the new connection's bytes (the hazard D5
  found for UDP).
- Fix (`Network/LiveRelay/Server.hs`, `Protocol.hs`, `Client.hs`,
  `TransportClass.hs`, `Transport.hs`, `Transport/Socks5.hs`,
  `Transport/Intercept.hs`): the session thread alone reads and closes a
  relay connection; the other threads end it with the new
  `shutdownChannel` (`shutdown(SHUT_RDWR)`); `closeChannel` holds the
  channel's send lock; `TransportHandle.thShutdown` (default `thClose`,
  no behaviour change elsewhere; shutdown for TCP and SOCKS5, delegated
  by the intercept transport, `shutdownChannel` for a relay circuit).
- Exercised: `testShutdownWakesReader` (live-relay) on a real TCP pair;
  in the dev VM, devbuild 0 errors 0 warnings, 16 affected suites 622
  PASS 0 FAIL, 40 live-relay runs passed, the complexity gate (428
  files), the strict-profile test binary built with 0 warnings and 10
  runs of its relay suites passed (168 PASS each). Not run by the fix
  task: `./uv build`, `./uv test`, `secure-mvp-strict` as a whole,
  `./uv check` as a whole. No wire or stored value changed.

### A5 (part 4) — Dandelion++ publication of presence records (owner decision 2026-12-17) (2026-12-19)
- The node that stores a presence record no longer receives the `Store`
  from the publisher: it comes from the node that fluffed. The publisher
  sends its record in the new DHT request `StemStore` (0x0C:
  NodeId(32), len(4)+key, len(4)+value, hops(1); T01/T03 open) to one of
  two stem successors drawn per 10-minute epoch from its dialable nodes,
  either chosen per record; each node forwards it to the successor mapped
  from its sender or fluffs
  it (probability 0.1, at 10 hops, no dialable node, fail-safe list full):
  keeps it and stores it at the closest nodes with a normal `Store`.
  Each relay holds a relayed record for its 50-500 ms jitter draw before
  it forwards it (fifth review B1, 2026-12-19: the draw was discarded and
  every relayed record left at once).
  Every node that stems or forwards keeps the record, once its successor
  acknowledged it, with a timer of 8-14 s from that acknowledgement and
  stores it itself when this very record is not under its key at the end
  (third review B2, 2026-12-19: the timer used to start at the send, and
  ended while a gone successor still held it); the fail-safes of one
  record owner settle oldest record first. A relay takes only a checked
  presence v2 record (under its own slot key, well signed, fresh; the
  replay window is not written at a relay that forwards) from a
  transport-authenticated sender, within its budget: 120 records per
  sender per 60 s at every hop (third review B1: the hop count is the
  sender's claim and selects nothing); a record under a key of the node's
  own slot is refused outright (fourth review B1: a stem path can come
  back to the publisher). A direct publication reports `Left
  RecordReplay` when its own replay window refuses the record as a replay,
  and a full window still sends the record to the peers (fourth review
  N1: neither kept nor sent was reported announced).
- `Network/DHT/Stem.hs` (new): `newStemState`, `rotateIfDue`,
  `stemSuccessors`, `successorFor`, `ownOrder`, `shouldFluff`,
  `addFailSafe`, `dueFailSafes`, `admitRelay`, `stemNow`, `stemCounts`. `Network/DHT.hs`: `publishOwn` (`publishPresence` goes
  through it), `relayStem`, `routeRecord`, `forwardStep`, `fluffRecord`,
  `fluffHere`, `runDueFailSafes`; `DHT/Service.hs`: `ownSender`,
  `stemLoop`; `DHT/Transport.hs`: `isStoreMessage` counts a `StemStore`.
  With no dialable successor the record is stored directly (that path
  shows the storers this node's address); `presence.announce` logs
  `stemmed_total` and `direct_total`.
- Residual (threat model A69): the epoch's successor sees the publisher's
  address (one hop); **the fail-safe lookup shows the storers the stem**
  (review of A5 part 4, 2026-12-19): 8-14 s after a record passes, every
  node of the stem that does not hold it, the publisher first, looks its
  key up from its own address, the iterative lookup converges on the
  closest nodes (the storers), and they can time those lookups against the
  store; the stem hides the publisher from the storers for the `Store`
  only (owner decision open, NODE-EXCHANGE.md section 4); one dialable
  node is first hop and storer; no dialable node, two silent successors or
  a fail-safe store from the node's own address; lookups still go direct
  (N3 open). Review B2 (2026-12-19): with no dialable node, when the
  fail-safe list is full, when a successor acknowledges but refuses or
  drops the record (then 8-14 s later through the fail-safe), when both
  successors are silent or at a fail-safe, the record is stored from the
  node's own address; `stemmed_total` counts the records handed to a stem
  successor, refused and dropped ones included, `direct_total` those
  stored without one. A stem path can come back to the publisher in a
  small network (fourth review B1, 2026-12-19: three nodes that all know
  each other send it back at hop 2 every time): the publisher refuses its
  own record and the fail-safes of the path then store it, each from its
  own address, so there the stem hides nothing for the `Store` either
  (open, NODE-EXCHANGE.md section 4).
- Review of A5 part 4, B1 of the fifth review fixed 2026-12-19 (same
  working tree): the hop jitter was drawn and never waited. `stemJitter`
  returns the delay and does not sleep; `forwardStep` read `_ <-
  stemJitter`, so every relayed `StemStore` left at once while every
  document said each hop waits 50-500 ms, and `testForwardStep` (called
  synchronously, its log read after the return) held either way. Now
  `forwardStep` waits the draw before the send (`stemJitter >>=
  threadDelay`). Tests: `testForwardStepWaitsJitter` (new: a sender
  stamping each message with the monotonic clock; the `StemStore` reaches
  the successor no sooner than 50 ms after the call began and the call
  returns no sooner, within a second of the longest draw);
  `testRelayHopLimit` reads "no `StemStore` leaves" past the longest
  jitter; `testRelayRefusals` compares its two forwarded records by hop
  count (each forward draws its own jitter, so the order is drawn). The
  suite has 20 tests (14 new). Mutation check (in the same VM job, on the
  VM's copy of the source: the draw discarded again): 19/20, failing
  exactly the two new assertions. Checks of the fix: see the HANDOFF
  entry "Review of A5 part 4, B1 of the fifth review — fixed" (devbuild,
  16 suites, complexity; logs `fix-a5p4-r5-*` and `r5-logs/` in
  `build/test-tmp/goose/`). The review's non-blocking N1-N6 are items in
  TODO.txt.
- Review of A5 part 4, B1 of the fourth review fixed 2026-12-19 (same
  working tree): the publisher accepted its own record when a stem path
  came back to it (a valid record of its own slot, the sender
  authenticated, the budget admitting), and with the coin set to fluff it
  kept the record and fanned `Store`s out to the closest nodes from the
  publisher's address, counted stemmed; `relayStem` now refuses a
  `StemStore` under a key of `dhSelfKeys` (registered before the record
  is published), nothing consumed, and the transport's acknowledgement
  keeps the previous hop's fail-safe. Also the review's non-blocking N1
  (a direct publication whose own replay window refused the record kept
  nothing, sent nothing and was reported `Right 0`, counted announced:
  `fluffKeeping` returns the window's error, a full window still sends
  to the peers, a replay is `Left RecordReplay`, neither counted as
  stored), N2 (three assertions that did not test what they said:
  `testForwardStep`'s silent successor logged nothing; `testRelayRefusals`
  read the log before a wrong forward would have left after the jitter;
  `testFailSafe` counted a lookup answered "not found" as "left alone")
  and N3 (stale text). Tests: `testOwnRecordReturning` (new),
  `testDirectPublicationRefusals` (new); the suite has 19 tests. The
  mutation check (the refusal removed; the fan-out for a kept record
  only) fails the suite. Checks of the fix: see the HANDOFF entry
  "Review of A5 part 4, B1 of the fourth review — fixed" (devbuild, 16
  suites, complexity; logs `fix-a5p4-r4-*` and `mut-r4-*` in
  `build/test-tmp/goose/`).
- Review of A5 part 4, B1 and B2 of the third review fixed 2026-12-19
  (same working tree): B1, the admission budget was keyed on the wire hop
  count, the sender's claim (120 at hop 0, 10 at hops 1-10): one budget
  (`publishBudget`, 120 per sender per 60 s) at every hop, `relayBudget`
  removed, the parameter lists swept. B2, the fail-safe timer started at
  the send and ended while a gone successor still held it (the record was
  stored from the publisher's own address and counted stemmed): the
  fail-safe is registered at the acknowledgement, with its time (`stemNow`;
  `trySuccessors` returns it at the publisher, `forwardStep` registers
  after the ack at a relay); no acknowledgement: one fluff, nothing
  registered. Also the stem rotation and the mapping draw under one lock,
  `fluffRecord` the fan-out only (a replay-refused record is not sent on),
  each due fail-safe settled on its own, stale text, the Privacy panel's
  DHT line, and the full sender table named as a residual and an owner
  item. Tests: `testPublisherRound` (F admits all eleven from R, S holds
  all eleven), `testRelayRefusals` (one budget through the relay: hop 0
  refused no later than hop 3), `testPublisherPaths` (a first successor
  gone past the window: no `Store`, no `FindValue`, counted stemmed, the
  timer from the acknowledgement; no fail-safe without an ack),
  `testRelaySlowSuccessor` (new), `testForwardStep`, `testFailSafe`
  (a refused record not sent on), `testStemGraph` (concurrent draw). A
  mutation check (the two defects put back) fails the suite (12/17).
  Checks of the fix: see the HANDOFF entry "Review of A5 part 4, B1 and
  B2 of the third review — fixed" (devbuild, 16 suites, complexity; logs
  `fix-a5p4-r3-*` and `mut-r3-*` in `build/test-tmp/goose/`).
- Tests: suite `dandelion` (an MVP suite of the `network` shard now; 20
  tests, 14 new, in-process networks with a recording sender: the codec,
  the stem graph, the relay refusals and the one budget, the hop limit, the
  forward step and its waited jitter, a gone successor at a relay, the
  publisher's paths and
  their replay-window refusals, the fail-safe, the fail-safe order of one
  owner, a round through one and over two successors, a path back to the
  publisher, and
  `testFluffNodeStoresNotPublisher`: the storer's `Store` is F's, none of
  its messages before the fail-safe is P's, and the storer sees P's
  fail-safe lookup; renamed from `testStorerDoesNotSeePublisher` on review
  2026-12-19); `dht-transport` `testServerPolicy`.
- Review of A5 part 4, B1 fixed 2026-12-19 (same working tree): the docs
  (A69, HANDOFF, CHANGELOG, this entry, NODE-EXCHANGE section 4 and its
  status list) said the storers do not see the publisher, which the
  fail-safe lookup makes untrue; they say what happens now, and how the
  check is made is an owner item. Checks of the fix:
  `devbuild.sh` rc=0 with an empty `devbuild-errors.txt`
  (`fix-a5p4-b1-devbuild.log`); suite `dandelion` rc=0, 14/14, "All tests
  passed." (`fix-a5p4-b1-suite-dandelion.log`); `cabal run check-complexity`
  rc=0, "Checked 428 Haskell files (max complexity 8)"
  (`fix-a5p4-b1-complexity.log`); the three in one VM job
  (`fix-a5p4-b1-run.log`); logs in `build/test-tmp/goose/`.
- Review of A5 part 4, B1 and B2 fixed 2026-12-19 (same working tree; its
  second budget, keyed on the wire hop count, was removed by the third
  review, previous entry):
  B1, the fail-safes of one owner settled out of order (the newer record
  first, then the older one refused by the replay window everywhere and
  reported stored): `dueFailSafes` keeps a due record while its owner has
  an older one waiting and settles oldest first, `settle` returns whether
  the record was kept, and a record held locally skips the lookup; test
  `testFailSafeOrder`. In presence v2 the record owner is the slot's
  signing key, so two records of one owner are two records of one slot
  (the newer supersedes the older under the same key); the records of one
  round have different owners. B2, the relay budget (10 per sender per
  60 s) refused the eleventh and later records of every round at hop 0,
  acknowledged as taken and counted stemmed: the first hop has its own
  budget (`publishBudget`, 120 per 60 s), the relay-forwarding budget (10)
  is a recorded T01/T03 parameter with its consequence, and own records
  go to either successor per record (`ownOrder`; the design's fixed own
  successor is an open owner item); tests `testPublisherRound`,
  `testRelayRefusals`, `testStemGraph`. The residual lists and the
  counts' meaning are corrected in CHANGELOG, A69, NODE-EXCHANGE section
  4, HANDOFF and here. Checks of the fix: see the HANDOFF entry "Review
  of A5 part 4, B1 and B2 — fixed" (devbuild, suites `dandelion`, `dht`,
  `dht-transport`, `dht-service`, `presence-sync`, complexity; logs
  `fix-a5p4-b1b2-*` in `build/test-tmp/goose/`).
- Checks: `devbuild.sh` rc=0 with an empty `devbuild-errors.txt` (`a5p4-devbuild10.log`); suites rc=0 (`a5p4-suites4.log`, `a5p4-suites5.log`): `dandelion` 14/14, `dht`, `dht-record`, `dht-transport`, `dht-service`, `node-exchange`, `dht-adversarial`, `presence-sync`, `card-reach`, `dos-mitigation`, `hardening-tcp`, `tui-sim-dialogs`, `reach-mode`, `lock-workflow`, `relay-runtime`, `tui-sim-settings-edge`, `mvp-scope`, `build-profile`, `privacy-switches`, `dht-dns-bootstrap`, `tui-sim-contacts`, `network-protocol`, `presence`, `mdns`, `tui-handshake`, `chat-contacts`, `identity-startup`; the suites' build log has 0 warnings (`a5p4-suites-build.log`); `cabal run check-complexity`: "Checked 428 Haskell files (max complexity 8)" (`a5p4-complexity-run2.log`). Not run: `./uv build`, `./uv test`, `secure-mvp-strict`, `./uv check` as a whole, UAT on an installed package.
- Not in this part (A5 remainder): N1 relay announcement, N2 distinct
  networks, N3 cached and decoy lookups; UAT-13/15/16/18/19 on the
  installed package; the test-network `dht` scenario with a dropping stem
  node.

### A5 (part 3) — A learned address for the card reach record (review R03, WF-08) (2026-12-19)
- `Network/AddressLearn.hs` (new): `learnAddress` (ask up to three
  dialable DHT peers at random what address they see us at; a publishable
  answer is verified by the caller's probe, the first that passes wins;
  `Left` says why nothing was), `askObservedAddress` (the reply must come
  from the peer itself with a well-formed address), `publicObservedHost`
  (global unicast only: loopback unless allow_loopback, private, CGNAT,
  link-local, documentation, multicast and reserved IPv4; `::`, `::1`,
  v4-mapped, fc00::/7, fe80::/10, 2001:db8::/32, ff00::/8 IPv6).
- `Network/DHT`: the request `ObservedAddr` (0x0A) and `ObservedAddrReply`
  (0x0B: NodeId + len + family || raw; T01/T03 open), answered with the
  source address of the request's TCP connection (`Transport.hs`:
  `serveDHTConnectionObserved`, `observedAddrOf`, `observedAddrHost`;
  `DHT.hs`: `handleMessageObserved`; `Service.hs` passes the accepted
  transport's peer address; `NodeExchange.randomSample` exported).
- `Protocol/Handshake.hs`: `handshakeProbe` — the handshake of the given
  identity with a knock target through the responder's key confirmation,
  no session kept (`firstMessage`, `openReply` factored out of
  `initiatorV3Keys`, which is unchanged in behaviour). `Network/Listener.hs`:
  `inboundDecision` returns `CompleteAndClose` for the user's own X25519
  key (nothing registered; event `listener.own_probe`); `RuntimeRelay.hs`
  the same on a relay circuit.
- `TUI/RuntimeNetwork.hs`: `learnCardReachAddress` (first in the announce
  hook, every 15 minutes; consents of part 1 plus nothing advertised;
  round 45 s, probe 20 s; events `address.learned`, `address.learn.failed`),
  `probeOwnListener` (dials IP:listenPort through the provider and the
  direct-dial checks with the card's knock, pinned to the user's own
  fingerprint), `forgetLearnedAddress` (listener restart, DHT stop).
  `App/Config.hs`: `cfgLearnedEndpoint`. `cardReachInputs` names the
  learned address when none is advertised ("no address to publish and no
  relay").
- Tests: `card-reach` `testObservedCodec`, `testLearnPolicy`, `testDHTLeg`
  b2, `testInputs` (learned address); `hardening-tcp`
  `testLearnedAddressPublished` (real probe, nothing registered, closed
  port, no card knock, the pin, the record and a request through it).
- Residual: threat model A68 (the probe comes from the user's own host:
  a firewall or NAT may admit what the Internet cannot reach; NAT without
  port forward learns nothing). Open: the DHT self-announcement with
  dial-back (owner), the learned address for pairwise presence.

### A5 (part 2) — Card requests through a relay: the card's slot, relay-only first contact (review R03; T04) (2026-12-19)
- `TUI/RuntimeRelay.hs`: `ParkSlot` (a contact's slot or the card's),
  `cardParkInputs` (requests card and a card made), the card's slot parked
  at each configured relay by the same worker (`reconcile`, counted in
  the F9 padding; a decoy takes its place at a contact's relay);
  `acceptCardRelayed` (the handshake under the current card's knock alone,
  then `Network.Listener.inboundDecision`, `registerRequestInbound` /
  `registerInboundPeer` through `tuiCallbacks`, now here and re-exported
  by RuntimeNetwork); `joinCardViaRelays` and `joinSlot` (shared with
  `joinViaRelays`).
- `Network/Listener.hs`: `inboundDecision` read from the request setting
  (relay-only with requests card takes a card request through a relay; the
  direct listener still takes none there), exported with the registration
  functions. `TUI/Requests.hs`: `requestTakenBy` takes the request
  setting; `RuntimeReach` follows. `Network/CardReach.hs`: the record
  carries hints (addresses and relays). `TUI/RuntimeNetwork.hs`:
  `dialCard` → `cardDirect` then `cardViaRelays`; `cardReachInputs` names
  the configured relays (none in direct only; an address or a relay is
  enough). `TUI/ContactCard.hs`: a new card replans the parking; the
  prompt says so.
- Tests: `relay-runtime` `testCardSlot` (new); `card-reach` (relays in
  the record, relays alone, an empty record refused, the consents).
- T04 open: the rid derivation reused with the card capability. Residual:
  threat model A66 (a card holder can park the slot: denial of service
  only), A67 (no limit escaped).

### A5 (part 1) — Card-scoped first contact: the card reach record (review R03, WF-06) (2026-12-19)
- `UmbraVox/Network/CardReach.hs` (new): the owner's advertised addresses
  stored under a slot every holder of the card can compute, as a presence
  v2 record (`Network/DHT/Presence.hs`: encrypted, epoch-rotating opaque
  slot key, the owner's Ed25519 signature inside). Capability
  `HKDF-SHA256(salt = X_owner, IKM = token, info = "UmbraVOX-card-reach-v1")`;
  the label is a T01/T03 value open for review; the record format is the
  existing one. `publishCardReach`, `resolveCardReach` (pinned to the
  card's Ed25519 key; fails closed).
- `TUI/RuntimeNetwork.hs`: `cardReachInputs` (online, unlocked, relay-only
  off, requests card, a card made, an address advertised — or, since part
  3, learned from the DHT; direct addresses only), `publishCardReachRound` (called by `presenceAnnounceHook`;
  events `presence.card.announce`, `presence.card.not_stored`,
  `presence.card.failed`), `cardReachHints` (lookup on the user's DHT
  node, bounded at 10 s; `connect.card.reach`), `dialCard` dials the
  record's addresses then the card's own, pinned to the card's keys;
  relay-only refuses a card request with its own status; a pending card
  contact with no address is requested through the record.
- Tests: suite `card-reach` (`Test/Network/CardReach.hs`, network shard):
  capability properties; publish/resolve over a real DHT service node;
  wrong pin, another token, a forged record in the slot and a pairwise
  record give nothing; each consent refused by name; a publication round
  stores only with the consents. `hardening-tcp`
  `testCardRequestViaReachRecord`: a card with no address reaches its
  owner once the record is published (a request on the owner's side, a
  pending session on the dialer's); nothing published, nothing sent;
  Internet discovery off, the status says so.
- Not in this part (A5 remainder; the relay path, the learned address
  (WF-08) and Dandelion++ publication are built, parts 2 to 4 above):
  N1–N3; UAT-13/15/16/19 on the installed package.

### A4 — Passphrase policy (REV-D2, review R05) (2026-12-19)
- Review of v0.7.0 R05 ("x" accepted) and owner decision REV-D2.
  `UmbraVox/Identity/Passphrase.hs` (new): `assessPassphrase` refuses a
  new store's passphrase below an estimated 60 bits (`minPassphraseBits`),
  below 12 characters, a common password (a small list, case-insensitive,
  trailing digits ignored) or a whole string of one repeated byte or one
  sequence. The estimate is the cheaper of a random-character model
  (class sizes rounded down, runs and sequences at one bit) and a phrase
  model (a run of three or more letter bytes is one word of 11 bits — an
  ASCII letter or any byte ≥ 0x80, so a word in every script is one word
  whatever its encoding; review B1 of 2026-12-19 fixed the ASCII-only
  rule, by which an accented four-word phrase passed at 66 bits and a
  twelve-byte non-ASCII word at 84); a
  heuristic floor, not a measure. `generateStorePassphrase` is eight
  words of the BIP39 list from the project's CSPRNG (88 bits).
- `App/Startup.hs`: the prompt is `PassphrasePrompt` (`TypedPassphrase`,
  `GeneratePassphrase` for an empty entry, nothing). `chooseNewPassphrase`
  refuses a weak entry with the reason and the remedy and asks again,
  shows a generated passphrase once and has it typed back
  (`confirmGenerated`), reads a typed passphrase twice (`confirmTyped`);
  three refusals or mismatches give nothing. `createStore` applies the
  policy to the passphrase-file route before anything is written.
  `unlockInteractive` asks again after a wrong or empty entry (three in
  all); `wrongPassphraseFatal` is the message of every refused start:
  nothing was changed, there is no reset, do not delete the store file.
  `TUI/RuntimeLock.hs` `unlockRefused` says the same on the locked screen.
  `Runtime/Headless.hs` and `app/umbravox/Main.hs` take the new prompt
  type (an empty line asks for a generated passphrase).
- Tests (suite `identity-startup`): `testPassphrasePolicy`,
  `testGeneratedPassphrase`, `testChooseNewPassphrase`,
  `testWeakPassphraseFileRefused`, `testWrongPassphraseRetry`; fixtures
  of `identity-startup` and `startup` changed to passphrases that pass
  the floor. Fixed on the way (strict build dir only): `lock-workflow`
  `testLockReachable` finds the Lock entry by command (the strict menu
  has no export/import since A2), `app-startup`
  `testProcessRestartStoreIdentity` expects no restored history in
  strict. Threat model: A02b (policy and T15 residual), A33, A63.
- Per-package checks (dev VM, one job each; after the B1 fix):
  devbuild 0 errors 0 warnings; identity-startup 31, app-startup 73,
  lock-workflow 12 PASS, 0 FAIL; strict build dir: 131 PASS, 0 FAIL over
  identity-startup, app-startup, lock-workflow, mvp-gate, build-profile;
  complexity 424 files, max 8.
  See HANDOFF section 2 "A4 Passphrase policy" and
  build/test-tmp/goose/pkg-report.md.
- Residual: T15 unchanged (one HKDF-SHA256 per guess; a passphrase that
  passes is guessable offline at hash speed); the estimate is a heuristic
  (a sentence from a book passes); the generated passphrase is shown on
  the terminal once (scrollback); no throttle on wrong passphrases at the
  start or at unlock; `packaging/linux-x86_64/INSTALL.txt` (lane B's
  packaging) still says only "choose a long random passphrase".

### A3 — Lock, unlock and quit (WF-09, UAT-23) (2026-12-19)
- Review of v0.7.0 R06 and the UX contract "Lock / Reset / Exit" (section
  3). Lock is its own state beside Go offline: `App/Config.hs`
  `cfgLocked`, `cfgLockGeneration`. `App/Shutdown.hs` (new) holds the one
  teardown and the secret release: `shutdownNetworking` (listener, DHT
  node, presence, mDNS, relay runtime and parking, direct dials, sessions,
  requests) and `releaseSecrets` (identity private keys and the store with
  its passphrase zeroed where the type allows — `IdentityStore.identityStoreRelease`
  is new —, every session's ratchet keys, knock cache, contacts, relay
  offers and decoys, responder queues, groups), plus the lock generation
  (`networkEpoch`, `epochCurrent`, `refuseStale` throwing `StaleWork`,
  `isStaleWork`); the helpers the TUI had (`takeSessions`, `closeTaken`,
  `closeRequestsWhere`, `abortDirectDials`, `stopRelayRuntime`,
  `stopMDNSRuntime`, `stopPresenceRuntime`) moved there and are
  re-exported. Every dial, listener callback, relay join and parked
  handshake reads the generation at its start and is refused where it
  registers; a dial thread of an older generation shows nothing
  (`emitStatusIfCurrent`), `RuntimeEvent` drops statuses while locked.
- `TUI/RuntimeLock.hs` (new): `lockApp`, `tryUnlock` (the store's own
  unlock path, never a creation; wrong passphrase keeps the lock; the
  right one re-reads the stored settings through `applyStartupPrivacy` and
  restarts only what they allow via `RuntimeReach.resumeNetworking`, which
  Go online shares; offline is kept), `askResetPassphrase` /
  `resetIdentityKey` (R06: the passphrase is checked on a separate store
  handle, the new identity replaces the old one in the store through the
  new `identityStoreReplaceIdentity`, sessions end, listener and relays
  move to it). `RuntimeCommand`: `CmdLock`; every command but Quit and
  Lock is refused while locked; `unlessOffline` refuses when locked.
  `Actions.quitApp` and `Runtime/Headless.hs` run the same teardown.
  `TUI/Input.hs`: Ctrl+L (`KeyCtrlL`, no collision), the Privacy panel's
  x, F3 > Identity > Lock (menu item 4); the locked screen's keys
  (q/Ctrl+Q/Ctrl+D quit, Enter/u the passphrase prompt `DlgPassphrase`
  with zero echo); `TUI/Render.hs`: `renderLockedScreen` (own box without
  [X], `lockScreenLines`), the status bar says `IDENTITY STORED ON THIS
  DEVICE` / `IDENTITY NOT STORED` and `MESSAGES SAVED` / `MESSAGES NOT
  SAVED` instead of EPHEMERAL/PERSISTENT (`statusBarConnTag`).
  `RuntimeNetwork.getOrCreateIdentity` refuses to generate while locked.
  A development build without an identity store refuses to lock.
- Tests: suite `lock-workflow` (shard client; also in secureMVPSuites),
  9 tests: `testLockClosesEverything` (real TCP: port refuses after the
  lock, the peer's session ends, request, dial, relay worker and DHT flag
  gone, identity, store, contacts, knock cache released, draft cleared,
  one generation for two locks), `testLateCallbackRefused` (the old
  listener's callbacks throw `StaleWork`, register nothing and show
  nothing, before and after the unlock), `testWrongThenRightPassphrase`,
  `testOfflineStaysOffline`, `testQuitRunsTeardown`,
  `testRuntimeLogHasNoSecrets`, `testCommandsRefusedWhileLocked`,
  `testLockReachable`, `testLockWithoutUsableStore` (strict-aware).
  Changed: `tui-sim-invitation` (the Identity menu has nine entries since
  Lock is item 4; Create Invitation is item 8), `tui-render` (the status
  bar tests assert the two storage words; EPHEMERAL/PERSISTENT no longer
  exist).
- Per-package checks: see HANDOFF section 2 "A3 Lock" and
  build/test-tmp/goose/pkg-report.md.
- Residual: memory clearing is best effort (heap copies, swap, core dumps,
  scrollback; doc/QUICKSTART.md "Lock, unlock and quit"); no throttle on
  wrong passphrases at unlock (T15 residual, the same as at start); the
  exit warning "live messages are not saved" of the UX contract is not
  built (Quit is immediate as before).

### A2 — strict surface allowlist (2026-12-19)
- Review of v0.7.0 R02, R04, R07, R13 (REV-02, REV-03). One capability
  table, `App/Capabilities.hs` (`Capability`, `capabilityAllowed`,
  `requireCapability`), compile-time per profile, names the refused
  surface: identity export/import, chat export/import, the Signal bridge,
  storage settings, plugin settings, DNS SRV discovery, groups, the
  rendezvous service, `--ephemeral`. `TUI/Types.hs` holds one list of
  label and command per menu tab (`menuTabEntries`, `commandCapability`);
  `TUI/RuntimeCommand.hs` dispatches from it and refuses again before a
  command runs; `TUI/Dialog.hs` (new `SettingsTab`, `settingsTabs`,
  `settingsTabAt`: Simple, Discovery, Security, Advanced in strict) renders
  Help, About, the tabs, the Discovery rows and the keys dialog's action
  row from the same predicates; `TUI/Input.hs` handles each tab by its
  kind (a settings key on another tab cannot reach a refused command);
  `TUI/Menu.hs` gives Ctrl+G in a menu the group refusal.
  `App/Cli.hs` (new, library): `--ephemeral` and `--enable-plugin` refused
  at parse in strict, usage lists only offered keys; `App/Options.hs`:
  option keys carry `okCapability`, the rendezvous keys are refused from
  the file and as switches (`requireOptionKey`), `availableOptionKeys`.
  `Runtime/Headless.hs`: `headlessHelpRequested`, `headlessUsage`;
  `umbravox-headless --help` exits 0. `BuildProfile.releaseProfileName`:
  `profile` (release) and `build` (flavour) wording; `--version` format
  unchanged. New `TUI/IdentityPayload.hs` (the export/import codec, apart
  from the dialogs). The private identity codecs moved there unchanged.
- Tests: suite `mvp-scope` (both profiles), 74 checks, listed in HANDOFF
  section 2 "A2 strict surface allowlist"; strict build dir
  `suites:mvp-scope,build-profile,mvp-gate,options` all pass.
- Per-package checks run: devbuild (0 errors, 0 warnings, development and
  strict build dir), 16 affected suites rc=0, `./uv check complexity`
  passed. Full gates: the driver's, per batch.

### MVP-S08 — simple settings: requests and relay-only (2026-12-18)
- Owner decision MVP-S08 (FINISH-PRODUCTION-MVP.md section 8; UVS-04/08,
  WF-10, UAT-02/16/24). `App/Switches.hs` stores `requests` (none, the
  default, or card) and `relay_only` (off, the default, or on) as one byte
  each and migrates a stored `reach` value once (penumbra → relay-only on;
  twilight → card; dusk, daylight, glare → none; unknown → the default;
  daylight, glare and an unknown value give a notice; no switch is turned
  on). `App/Config.hs` derives the internal reach mode (`reachModeOf`).
  `App/Options.hs` and `Main.hs` refuse `reach` and `--reach`;
  `--requests` and `--relay-only` apply for one run (`TUI/StartupPrivacy.hs`).
  `TUI/Dialog.hs`, `TUI/Input.hs`, `TUI/RuntimeCommand.hs`,
  `TUI/RuntimeReach.hs`: the Privacy panel's entries 1 and 2, the status
  bar line, and the side effects of a narrower setting (requests closed,
  sessions not with contacts closed, relay-only closes direct sessions).
- `Network/Listener.hs`, `App/KnockKeys.hs`: a contact's knock is required
  in every setting; with `requests` = card our card's knock makes the
  connection a request; a typed address that is not a contact is refused
  in every setting, so Glare and Daylight (TOFU) are unreachable.
- Tests: `test/Test/Network/ReachMode.hs`, `App/MVPScope.hs`,
  `App/MVPGate.hs`, `App/Options.hs`, `App/Switches.hs` (migration,
  unreadable values, run-only options), `Hardening/TCP.hs`
  (testCardRequestAccepted, testCardRequestInTwilight,
  testTrustOnFirstUse, testKeyChangeRefused: refused without a contact's
  knock), `TUI/Render.hs`, `TUI/Sim/Dialogs.hs` (testSettingsPrivacyPanel,
  testSettingsConnectionModeDisconnectsRemoteSessions).
- Per-package checks run by lane A on the uncommitted tree: devbuild 198
  modules, 0 errors, 0 warnings; suites rc=0 for reach-mode,
  hardening-tcp, privacy-switches, tui-sim-dialogs,
  tui-sim-settings-edge, tui-render, tui-input, app-startup, mvp-gate,
  mvp-scope, options, identity-startup, relay-runtime, live-relay, knock,
  contact-card, identity-pin, identity-store; `./uv check complexity`
  passed (417 files, max 8). Full gates (`./uv build`,
  `./uv test`, `./uv test secure-mvp-strict`, `./uv check`) are the
  driver's for the batch. Open: T01/T03 review of the two store keys and
  the `settings.privacy` log event; independent review.

### UVS-02/04 (partial) and UVS-BUILD-01 (started) — relationship state, dist/ (2026-12-18)
- `src/UmbraVox/Identity/Relationship.hs`, `Identity/Store.hs`: store payload
  v8 (flags: verified, accepted; per-contact card token); v1–7 migrate
  verified → accepted+verified, others → pending, stored capabilities dropped.
  Only accepted contacts reach `App/KnockKeys`, `Network/Listener`
  (inbound), presence publication/lookup, relay parking and relay notices;
  verification needs an accepted row; blocking removes the row.
- `Protocol/ControlPayload.hs`: acceptance notice `0xFF "UVRA" 0x01 cap(32)`
  (new wire value, open for T01/T03 review before wire freeze);
  `TUI/Actions/Session.hs` applies it only from a pinned session peer, never
  on a request session.
- Findings WF-01..04 fixed with regression tests in `hardening-tcp`
  (testCardRequestInTwilight, testCardRequestAccepted,
  testTrustOnFirstUse, testPendingRowNotAContact, testPendingRowPublishesNothing,
  testAcceptNoticeOnRequestIgnored), `identity-store` (v8, migration) and
  `identity-pin` (testAcceptNotice).
- `./uv build` → strict build → `scripts/dist-package-linux.sh` (guest) →
  `tools/pkg/dist` (host validation) → atomic `dist/` with
  `BUILD-MANIFEST.json`/`SHA256SUMS`; `./uv check dist`. Status
  `UNSIGNED-DEVELOPMENT-NOT-PRODUCTION`. Open: reproducibility (two builds),
  release consuming `dist/`, installed-package UAT runs, builder
  qualification (T08).
- Evidence: gate results of the commit that lands this are recorded in
  `doc/recovery/HANDOFF.md` §2 for that commit.

### MVP-03 — strict profile and runtime gate
- `src/UmbraVox/BuildProfile.hs`: `mvpStrictProfile` (cabal flag
  `mvp-profile` → `-DMVP_PROFILE`), `MVPFeature`, allowlist/exclusion list,
  fail-closed `requireMVPFeature`, profile description. Excluded plugins
  (persistent message storage, PEX, chat export/import) are disabled at
  compile time under the strict profile; identity persistence and discovery
  remain available (discovery stays opt-in and off by default).
- `src/UmbraVox/App/MVPGate.hs` (new): runtime configuration gate. Rejects
  PEX, message-history DB/autosave/persistence preference, Swing and
  Promiscuous trust modes, excluded discovery sources and compile-time
  plugin leaks. Called from `initCoreRuntime`/`initCoreRuntimeNoConfig`
  before any listener or storage backend starts; exits fail-closed.
- `src/UmbraVox/App/Startup.hs`: discovery defaults off in the strict
  profile.
- Scope reduction S1/S2 (owner, 2026-12-15; TODO M45.0): groups and the
  private/project rendezvous service are deferred features
  (`mvpDeferredFeatures`), outside the allowlist and in the exclusion list
  with the reason "follows the first MVP in release R3.1". The typed gate
  `mvpFeatureGate` hides the group items of the Prefs menu and the group
  choice of the New Conversation dialog, refuses Ctrl+G, and guards every
  group command in `runRuntimeCommand`; `MVPGate` rejects a configured
  rendezvous target (the `rendezvous` option) and any group state at startup.
  Test: `Test.App.MVPScope` (suite `mvp-scope`, in the secure-mvp,
  recovery and network groups), profile-aware in both directions.
- `./uv test secure-mvp-strict` (new): builds with `+mvp-profile` in its own
  build directory (`dist-newstyle/mvp-profile`) and runs the secure-mvp
  group, so the strict branch of every profile-aware test is exercised.
  Before it, no `./uv` command compiled the strict profile at all; the
  profile tests had only ever run their development branch. Its first runs
  (2026-12-15, commit 0160ba40): green (status 0) once
  `Test.BuildProfile` stopped asserting the pre-S1/S2 allowlist.  The
  "0 warnings" first recorded here counted an incremental build; a full
  strict build prints about 350 pre-existing warnings (TODO M40.71b).
- **Finding (AT-10, 2026-12-15): the strict client dispatched development
  tooling.**  `app/umbravox/Main.hs` passed 25 subcommands (`build`,
  `test`, `verify`, `vm-image-build`, `vm-image-clean`, `release-*`,
  `lane-*`, `vm-forensics`, ... and `release-bridge <cmd>`) to
  `UmbraVox.Tools.ReleaseBridge.runBridgeCommand`, which runs make, QEMU
  and release tooling, in the strict profile too.  None is a client
  feature; MVP-03 requires unsupported options to be rejected explicitly.
  **Vulnerability:** an installed strict client could start build, VM and
  release processes (for example delete VM images) from its own CLI.
  **Fix:** `runBridgeCommand` refuses every command under
  `mvpStrictProfile` before any process starts (exit 64, a message on
  stderr), whichever path reaches it; `bridgeCommandNames` lists them; the
  strict unknown-command help names none of them.  **Verified (dev VM,
  2026-12-15):** suites `mvp-scope` (new `testToolingCommands`),
  `build-profile`, `mvp-gate`, `tui-sim-runtime` pass on the development
  build; `./uv test secure-mvp-strict` "All tests passed" (status 0), with
  the strict branch refusing all 25; a probe of the linked strict
  `umbravox` executable (`dist-newstyle/mvp-profile/.../umbravox`) refused
  the 25 commands, `release-bridge build` and an unknown command, 27 of 27
  with exit 64 and the strict message.  The installed-package check of
  AT-10 stays open: release packaging is blocked by design until its gates
  are met.
- **Finding (M40.71b, 2026-12-15): a full build printed about 350
  warnings.**  The cold dev build (12:00) and the strict build each showed
  them: 306 deprecations from uses of the WARNING-tagged references, 45
  ordinary lint warnings.  Every "0 warnings" before counted an incremental
  build.  **Fix:** at each source, the generated wrappers through CryptoGen
  (`hsWarnedReferenceWrappers`, `ffiWarnedReferenceWrappers`; the VRF
  parameter `pi` renamed); the reference modules that are oracles or
  excluded silence the expected warnings module-wide with the reason, as
  `Relay` does.  **Verified (dev VM):** `codegen --check` no drift; a full
  build in a fresh build directory: 0 warnings, 0 errors; of 22 suites run
  on it, 20 passed and two failed, `tools-pcap-verify` and
  `plugin-registry` (the last two findings below, fixed and re-run with no
  warning in the rebuilt modules); the 20 include `aes`, `curve25519`, `vrf`, `gcm`, `noise`, `dht`,
  `differential`, `codegen`, `tui-render`, `tui-input`, `tui-paths`.
  **Regression gate:** `./uv build` now fails when its build log holds a
  GHC warning (`cabalBuildStep`); Go tests run the step against a fake
  cabal (clean, warning, error); a real `./uv build` passed with it.  The
  builds of `./uv test`, `check` and `verify` are not covered (TODO).
- **Finding (AT-10, 2026-12-15): `umbravox-headless` ignored unsupported
  options.**  Its parser skipped unknown options, crashed on a malformed
  number (`read`), ran `listen` for any unknown scenario and accepted
  `--peers`, which `runHeadlessNode` only printed as "connecting to peer".
  **Vulnerability:** an operator could believe a node dialed peers or ran a
  scenario it did not; MVP-03 requires explicit rejection.  **Fix:**
  `Runtime.Headless.parseHeadlessArgs` (library, testable) refuses unknown
  or incomplete options, malformed or negative numbers, a port outside
  1..65535, unknown scenarios and `--peers` (exit 64 with a usage line);
  `runHeadlessNode` refuses seed peers and an unknown scenario instead of
  substituting `listen`; the `hcTimeout` comment now states what the code
  does (0 = no wait).  **Verified (dev VM):** `mvp-scope`
  (`testHeadlessArgs`: supported options, defaults, seven refusals) and
  `app-startup` pass; `./uv build` green with its warning check.
- **Owner decisions (2026-12-15, `OWNER-DECISIONS.md`):** M36E.2a, vendor
  genuine fiat-crypto in place of `csrc/fiat`; `PR_SET_DUMPABLE` through a
  reviewed C shim for the MVP; the next full `./uv test`/`./uv check` run
  alone, proof work after it.  Carried out the same day: see the next three
  entries.
- **M36E.2a done (2026-12-15, 3afac92d).**  `csrc/fiat/curve25519_64.c` is
  fiat-crypto tag v0.1.6 byte for byte, pinned by `csrc/fiat/SHA256SUMS`,
  checked by `./uv check provenance` (fault control: one appended byte, rc 1);
  the old `fiat_25519_64.c/.h` removed after comparison (no shared text).
  **Verified (dev VM, alone):** `./uv build` clean; every `./uv check` gate
  passes; `oracle-x25519` 44/44 with the ladder over the genuine field code.
- **Strict client non-dumpable (2026-12-15, 6fc9e2d7).**  `PR_SET_DUMPABLE`
  0 through `csrc/process_dumpable.c`, fail-closed in `App.CoreDump`.
  **Verified (dev VM):** `./uv test secure-mvp-strict` passes
  (`PR_GET_DUMPABLE` = 0); out of process the strict node run as `nobody` has
  `/proc/<pid>/mem` owned by root and its environ unreadable to another
  `nobody` process, the development control readable.  Review open (owner).
- **Full `./uv test`: no result (2026-12-15, alone).**  Run 1 was ended by
  the 45 min deadline of `./uv test` at suite 106 of 160 with no stall (the
  one failure, stale expectations of `tools-fstar-verify`, fixed in
  139b45ad); run 2, the same command with a 150 min host deadline, ended
  after 9009 s with eleven suites over the 600 s bound and two aborted by
  "Connection refused": D5, reproduced with no second VM (TODO "Full ./uv
  test is not green").  `./uv build` and `./uv check` (every gate) passed.
- **F\* gate scope (owner decision 2026-12-15).**  Post-MVP modules
  (`Spec.VRF`, T14) stay in the gate and are reported, but do not count for
  MVP acceptance; implementation open (TODO "F* gate scope").
- **Spec.SHA256 passes the F* gate (2026-12-15).**  It had failed (Error
  19, round constant 12: `assert_norm` on `Seq.index` decided by chance)
  and then hit the 3600 s bound in the message-schedule lemmas, so the
  four `Impl.SHA256.*` passes rested on an unverified module.  **Fix:**
  proofs repaired with every statement unchanged (per-index round
  constants and zero lemmas; schedule lemmas rebuilt from one-step
  extension lemmas under fuel 0 instead of `--z3rlimit 80000 --fuel 60`;
  `compress_is_foldback_of_rounds` through `compress_foldback_index` on
  abstract states).  **Verified (dev VM, second worktree, alone):**
  `fstar-verify Spec.SHA256` PASS in 179 s; against it
  `Impl.SHA256.{Core,SpecAux,Low,Api}` PASS (1207 s); `fstar-extract.sh`
  and `--check` rc 0; `./uv check extracted-drift` passed with the new
  MANIFEST (only the source hash of `Spec.SHA256` changed; the C is
  byte-identical).  Not yet: `Spec.SHA256KAT`, `Spec.HMAC`, `Spec.HKDF`
  in the gate.
- **Finding (AT-10, 2026-12-15): core dumps of the strict client reached
  disk.**  The disk-write audit found the core-file limit unlimited and
  `core_pattern` piping to systemd-coredump; only the `SecureBytes` buffers
  are `MADV_DONTDUMP`, not the GHC-heap copies of keys.  **Vulnerability:**
  a crash would store key copies on disk.  **Fix:** `UmbraVox.App.CoreDump`
  sets the soft and hard core-file limits to 0 in the strict profile, at the
  start of both runtime init paths (`umbravox`, `umbravox-headless`).
  **Verified (dev VM):** the running strict node's `/proc/<pid>/limits`
  reads 0 and 0; SIGABRT of the strict node left no core (0 before, 0
  after), of the development node (control) one (0 before, 1 after);
  `mvp-scope` `testCoreDumpPolicy` in both profiles (`./uv test
  secure-mvp-strict`: "All tests passed", status 0).  The same audit
  measured the node's disk writes: only `DATA/identity.store` (data directory then `UMBRAVOX_DATA`, now `--data`)
  (0600), at creation and unlock (MVP-09 register, "AT-10 measurements").
- **MVP-07 / M36E.10: confirm-twice passphrase on creation (2026-12-15).**
  A new store's passphrase was read once, so a typo created a store no one
  could open again.  `Startup.confirmNewPassphrase` reads it twice when the
  store does not exist yet (interactive prompt only; a passphrase file is
  read once), re-asks on a mismatch, and after three mismatches returns no
  passphrase, which the strict profile refuses (fail closed).  The
  comparison is `constantEq`.  **Verified (dev VM):** `identity-startup`
  (equal, one mismatch, three mismatches, unreadable confirmation),
  `app-startup`, `mvp-gate`, `identity-store` pass; no warnings.
- **Finding (M40.71b): the reachability gate did not guard the AES, GCM and
  Poly1305 references.**  The shipped executables reach none of them (import
  closure computed), but nothing enforced it, although AGENTS.md forbids the
  pure-Haskell GCM as a production fallback.  **Fix:** the three are in
  `mvpUnreachableModules` (12 modules).  **Verified (host):**
  `check mvp-reachability` passes; with `import UmbraVox.Crypto.GCM ()`
  added to the client it fails naming GCM and AES (restored after); Go
  tests pass.
- **Finding (M40.71b): the traffic verifier passed checks it could not
  run.**  `Tools.PcapVerify` (`umbravox verify-traffic`, `vm-forensics`)
  printed SKIP and returned success for a missing evidence directory, no
  capture files, a tcpdump failure, a capture without payload or nonce
  candidates; with tcpdump absent it aborted with an exception.
  **Vulnerability:** a PASS could mean nothing was verified (fail-closed
  rule, UVX-SEC-001).  No current gate calls it.  **Fix:** each of those is
  a failure with a FAIL line; tcpdump that cannot start is a failed run.
  **Verified (dev VM):** new suite `tools-pcap-verify` (unreadable capture:
  plaintext, entropy and nonce checks each fail).  Its entropy measure and
  packet slicing need review before its PASS is evidence (TODO M40.71b).
- **Finding (M40.71b): the plugin resolver repeated dependencies and had no
  cycle check.**  `resolveEnable "key-persistence"` listed `file-io` three
  times; a cyclic registry would recurse forever.  The test claimed "exactly
  the plugin + its transitive deps" but computed the expected set without
  comparing it (an unused-binding warning).  **Fix:** each id once, in
  first-visit order; a cycle is a Left with its path.  **Verified (dev
  VM):** `plugin-registry` (exact set, diamond, cycle, missing dependency),
  `app-startup`, `tui-sim-settings-edge`, `tui-sim-dialogs`, `tui-actions`,
  `tui-sim-runtime`, `mvp-gate`, `transport-edge` (now asserting the two
  receives it ignored) pass.

### MVP-ID-01/02 — identity, pins, contacts, encrypted store
- `src/UmbraVox/Identity/Pin.hs` (new): full fingerprint
  `SHA-256("UmbraVox-Identity-v1" ‖ Ed25519 ‖ X25519)`, display formatting,
  strict parsing, constant-time equality, signed invitations with bounded
  endpoints and printable-ASCII names, `umbravox://invite#…` URIs.
- `src/UmbraVox/Chat/Contacts.hs` (replaced placeholder): fingerprint-keyed
  contact repository, pending-by-default, explicit verification, duplicate
  pin rejection, 256-entry bound.
- `src/UmbraVox/Identity/Store.hs` (new): `UVSTORE1` envelope, random
  per-install salt, HKDF-SHA256 wrapping key, AES-256-GCM payload with
  AAD, atomic `0600` write with `fsync`+`rename`, `0700` directory only on
  creation, strict payload/size/contact bounds, identity binding check.
- `src/UmbraVox/App/Startup.hs`: `initializePersistentIdentity` unlock/
  create path (`identity_store` option + `0600` passphrase file; environment variables until S2),
  `addPersistentContact`, `removePersistentContact`,
  `markPersistentContactVerified` (memory-first, disk write, rollback on
  failure). `Runtime.Headless` now uses the persistent path.
- `AppConfig` gained `cfgContacts` and `cfgIdentityStore`.

### MVP-NET-01 — standards-conformant LAN discovery
- `src/UmbraVox/Network/MDNS.hs` (rewritten): RFC 1035 framing, RFC 6762/6763
  PTR/SRV/TXT records, ephemeral HKDF-SHA-512 TXT id, no display name,
  strict bounded parser (1500-byte packet, count limits, backwards-only
  compression pointers with 128-jump budget, label/port/instance checks,
  one `id=` key), bounded peer cache with active pruning.

### MVP-NET-DHT — authenticated DHT records
- `src/UmbraVox/Network/DHT/Record.hs` (new): signed canonical record
  (namespace, owner, timestamp, expiry, payload, nonce), signature and
  freshness/TTL/future-skew verification, opaque
  `SHA-256(domain ‖ ns ‖ capability)` lookup keys, bounded replay window
  with strictly monotonic timestamps and nonce tracking.
- `src/UmbraVox/Network/DHT.hs`: `Store` RPC now accepts only signed, fresh,
  non-replayed records and rejects raw values; value store bounded to
  2048 bytes; `DHTState` carries the replay window.
- Node identity binding (DHT-NET §1.7): `DHTNode` carries the 32-byte static
  Noise key (`dhtPublicKey`, zero-encoded when unknown on the wire);
  `handleMessageWith` drops any message whose sender NodeId is not
  `SHA-256(handshake key)`; `updateSender` preserves learned keys/addresses.
- Presence announcements, presence v2 since 2026-12-16
  (`doc/recovery/PRESENCE-V2.md`). Records in `uv-presence-v2` are encrypted
  and signed by a per-epoch slot key, under a DHT key that rotates hourly;
  the inner identity signature is checked against the pinned contact. A
  storer keeps only a presence record under its own slot key. This replaces
  v1, whose records carried the identity key and the endpoints in the clear
  under a fixed key.

### MVP-NET-DHT — Noise IK transport and running node (M24.4.4 / M24.4.1 / M24.4.7)
- `src/UmbraVox/Network/DHT/Transport.hs` (new): `AppDHT` payload codec,
  length-prefixed Noise frames bounded by `maxFrameSize`, `DHTNodeIdentity`
  (NodeId = SHA-256(static key)), fail-closed `verifiedPeerKey`, outbound
  session pool with lockstep request/response, timeout and one stale-session
  retry, inbound `serveDHTConnection` with sender binding, frame and store
  caps, connection termination on undecryptable/non-DHT frames.
- `src/UmbraVox/Network/DHT/Service.hs` (new): bootstrap spec
  `host:port#keyhex` (bare addresses rejected), TCP connector, dedicated
  listener port (`defaultDHTPort = 7854`, `cfgDHTPort`), inbound connection
  cap, maintenance loop (FIND_NODE self-refresh, expiry, announce hook).
- `Discovery.startDHT/stopDHT` now run the service; the `DiscDHT` discovery
  toggle in the TUI starts/stops it and keeps `cfgDHTEnabled` in sync.
- Decisions and reviewer notes: `doc/recovery/MVP-09-ACCEPTANCE-REGISTER.md`.

### MVP-NET-DHT — bootstrap nodes from DNS TXT (owner decisions 2026-12-16)
- `src/UmbraVox/Network/DHT/DNSBootstrap.hs` (new): our own TXT-only DNS
  client over UDP (nameservers of `/etc/resolv.conf`, at most three, 2 s
  each; random ID and port per query; EDNS0 1232; the answer must match ID,
  flags and question; compression pointers only backwards; a truncated
  answer is an error, no TCP fallback).
- Record `_umbravox-dht.<domain>`, one `umbravox-dht=host:port#keyhex`
  entry per TXT record, at most 16; one malformed entry refuses the answer.
  Plain, not signed (owner's choice; eclipse risk of a spoofed answer
  accepted in `OWNER-DECISIONS.md`).
- Configured only: the `dht_bootstrap_dns` option (`cfgDHTBootstrapDNS`;
  an environment variable until S2, 2026-12-18);
  merged with `dht_bootstrap` in `startDHTParticipation`; a
  configured lookup that fails stops the DHT start.
- Suite `dht-dns-bootstrap` (11 checks; parser refusals and loopback
  servers): 11/11 in the dev VM, 2026-12-16.

### MVP-NET-03 — private rendezvous service protocol and client
- `src/UmbraVox/Network/Rendezvous.hs` (new): bounded `UVREN1` frame codec,
  REGISTER/LOOKUP/RESPONSE/OK/ERROR messages, namespace-bound signed
  records, shared replay window, opaque capability lookup keys, bounded
  keys/records, per-source fixed-window rate limit, TTL pruning. Suitable
  for self-hosting and for an opt-in project instance; never a required
  dependency.
- `src/UmbraVox/Network/Rendezvous/Client.hs` (new): untrusted-service
  client boundary.  Bounded frame reader (`parseFrameHeader`, `recvFrame`),
  endpoint payload codec (`UVEP1`), `publishRecord`, `lookupRecords`, and
  `lookupVerifiedRecords`, which re-verifies every returned record's
  signature, namespace and freshness before an endpoint hint can be used.
  A poisoned record is dropped rather than failing the whole lookup.

### MVP-NET-DHT / MVP-NET-03 — application presence wiring (M40.49/M40.50)
- **Finding (M40.49, zero-warning build):** the library carried ten
  pre-existing warnings and the executables/test suites ~115 more.  Fixed:
  `X3DH` deriving strategy; `KeyStore._ksPassphrase` (retained, unused);
  `Handshake.genPQPreKey` and `PQXDH` now call the generated FFI seam
  (`FFI.MLKEM768`) instead of the reference module directly; the Signal
  provisioning CBC decrypt goes through `FFI.AES256` in IO; `Relay` entry
  points that reach the reference Ed25519 point arithmetic carry explicit
  `WARNING` pragmas (module excluded from the MVP); `TUI.Input` unused
  matches/imports/shadowing, the insert-link dialog now reuses
  `wrapSelectionMarkersLink` (previously dead code) and honours the current
  selection; test-suite warnings (unused imports, `head`/`tail`, incomplete
  patterns, type defaults) fixed file by file; test-only oracle use of
  WARNING-annotated reference primitives is marked with
  `OPTIONS_GHC -Wno-deprecations` plus a comment, never by switching
  vectors to the FFI.  **Caveat recorded under MVP-CR-03:** the generated
  `FFI.MLKEM768`, `FFI.AES256` and `FFI.Ed25519Extended` bridges still
  delegate to the Haskell reference (link-probe-only C); routing calls
  through them fixes the call graph, not the timing side channel — the
  D06-B extraction is what replaces them.
- **Finding (M40.50, presence slots were not wireable):** the DHT/rendezvous
  design requires invitation-scoped capabilities ("the capability comes only
  from an invitation"), but the `UVINV1` invitation carried none, the store
  persisted none, and `Discovery.startDHT` always passed `Nothing` as the
  announce hook.  **Fix:** invitation v2 (`signInvitationWith`,
  `deriveInvitationCapability`: HKDF-SHA-256 over the inviter's identity
  seed and the invitee's full fingerprint, so the inviter can always
  recompute the slot and nothing else needs persisting on its side); the
  capability sits inside the signed body, v1 still decodes with an empty
  capability; `StoredContact.scCapability` persisted in payload v2 (v1
  stores decode); `UmbraVox.Network.PresenceSync` publishes under every
  contact capability (DHT `Store` + optional rendezvous REGISTER, one
  second apart, unverified/short capabilities skipped) and resolves with
  the pinned owner on either leg; `Discovery.startDHTWith` installs the
  hook; `TUI.RuntimeNetwork` provides `presenceAnnounceHook`,
  `startDHTParticipation`/`stopDHTParticipation`, the rendezvous-only
  presence timer (`startPresenceSync`/`stopPresenceSync`, 900 s, only while
  the DHT node is not running) and `connectToContact`: typing a contact's
  full fingerprint into the connect prompt resolves its presence and
  connects.  Opt-in inputs are configuration data, not a trust root
  (environment variables until S2, 2026-12-18; now the configuration file
  or switches): `dht = on`, `dht_bootstrap = host:port#key,…`,
  `advertised_endpoint = host:port,…` (nothing is advertised unless
  set), `rendezvous = host:port`, `rendezvous_namespace`.
  TUI journey: Identity ▸ "Create Invitation" prompts for the invitee's
  full fingerprint (the capability is bound to it), derives the slot and
  shows the signed v2 URI in a read-only overlay (`DlgInvitation`);
  "Add Contact" on the invitee's side stores the capability.  Presence is
  published under every stored (received) capability and resolved under the
  capability granted to that contact (`deriveInvitationCapability` of our
  seed and their fingerprint), so no granted-slot state is kept.  A prompt
  callback that opens another dialog now keeps it open (`submitPrompt`).
- **Finding (M40.50, initiator never pinned the responder):** the PQXDH
  initiator verified the prekey bundle for internal consistency only; a
  substituted endpoint (presence record, invitation hint, DNS) could
  present any self-consistent identity and the user would connect to it
  believing it was the contact.  The responder side already had
  `trustCheck`; the initiator had no equivalent.  **Fix:**
  `handshakeInitiatorPinned` compares the bundle's identity fingerprint with
  the expected contact pin before anything is sent (fail-closed abort);
  `connectToContact` uses it, and requires a verified contact.  Manual
  address connections remain unpinned by design (there is no pin) and the
  TUI shows the connected endpoint, not a contact name.
- **Verified (dev VM, 2026-12-04, build M40.63 zero warnings/errors):**
  `identity-pin` green (v1/v2 invitations, tampered/truncated capability
  rejected); `presence-sync` green over a real Noise IK DHT service and a
  TCP rendezvous server (DHT publish/resolve, owner pin rejects a
  substituted record, unknown slot unresolved, rendezvous leg, no-legs);
  `tui-handshake-edge` green including the new pinned cases (wrong pin
  aborts before any key exchange with the pinned-contact error, correct pin
  completes both sides); `tui-sim-invitation` store-free cases green
  (menu entry, malformed fingerprint rejected, locked store refuses); its
  round trip is **blocked on this build host** because the encrypted
  identity store needs AES-256-GCM (T09 cascade) — the suite reports the
  blocker instead of passing silently.  `identity-store` is in the same
  cascade, so its capability-persistence case still awaits an
  AVX/MOVBE-capable machine.

### M40.51–M40.60 — completing the invitation journey and the verification pass
- **Finding (M40.51, tree did not compile):** the M40.50 UI patch had
  stopped half-way: `DlgInvitation`/`asInvitationURI` existed but nothing
  rendered or produced an invitation; `RuntimeNetwork` did not export the
  participation functions, imported `handshakeInitiatorPinned` from an
  explicit import list that lacked it, and `Identity.Store.lookupContact`
  was not exported.  **Fix:** `Render` draws the invitation overlay;
  `RuntimeCommand` gains `CmdCreateInvitation` (Identity ▸ "Create
  Invitation"), `commandForMenuItem MenuIdentity 7`, and
  `createInvitationFor` (derives the slot, signs invitation v2, shows the
  URI); `Input.submitPrompt` keeps a dialog the callback opened; exports
  completed.  Resolution now derives the capability *granted* to the
  contact (`deriveInvitationCapability` of our seed and their fingerprint)
  instead of the stored one — the stored capability is the slot we publish
  under.
- **Finding (M40.52, `DHT.Service.parseHostPort` rejected every bracketed
  IPv6 address):** the bare-IPv6 guard tested the raw host, so
  `"[::1]:9000"` and any `[v6]:port#key` bootstrap node was rejected
  (`dht-service` 1/4).  **Fix:** the guard applies to the bracket-stripped
  host unless the raw host was bracketed.  Verified: `dht-service`
  `testHostPort`/`testBootstrapSpec` green.
- **Finding (M40.53, `Transport.listenOn` accepted an out-of-range port):**
  `getAddrInfo` took the port as a string and `"99999"` bound the wrapped
  port, so a misconfigured listen port never failed closed.  **Fix:**
  ports outside 1..65535 raise before binding.  Verified: `dht-service`
  lifecycle case.
- **Finding (M40.54, `regression-net` mDNS cases assumed the legacy wire
  format):** two M10.4.13 tests built announcements with a 4-byte identity
  and a free-form name; the strict parser (32-byte identity, no name)
  correctly rejects them.  **Fix:** tests use a full identity and state the
  format.  Verified: `regression-net` 15/15.
- **Finding (M40.55, test bug, not production):** the new `presence-sync`
  suite defined its capability as `BS.pack [7, 7 .. 70]` — an arithmetic
  sequence with step 0, i.e. an infinite list — which exhausted the VM's
  memory (OOM-killed the guest) instead of failing.  **Fix:** 32-byte
  capability; the suite now runs each leg under a 60 s bound and exits on
  the first overrun, with line-buffered phase output so a hang is named
  before the harness bound fires.
- **Zero-warning completion:** remaining test warnings (`EndToEnd`,
  `CryptoIntegrity`, delegate-edited files) fixed; `cabal build all`
  reports no compiler warning or error (library, 8 executables, 175-module
  test suite).
- **Classification on this host (T09 cascade, not regressions):**
  `identity-store`, `tui-sim-invitation` round trip, `tui-sim-runtime`
  (ratchet send), `tui-actions`, `tui-paths`, `hardening-recovery`,
  `app-startup`, `identity-startup`, `m11-*`, `regression-m7` fail with
  `AES-256-GCM: AES-NI not available on this CPU` or a swallowed exception
  on the same path.  Green in the focused run: `differential`, `mdns`,
  `regression-net`, `fuzz-inputs`, `protocol-group`, `chat-api`,
  `chat-contacts`, `tui-render`, `tui-input`, `tui-types`,
  `tui-handshake`, `tui-handshake-edge`, `tui-sim-dialogs`,
  `tui-sim-workflows`, `bridge-signal-registration`, `dos-mitigation`,
  `rendezvous`, `rendezvous-client`, `presence`, `presence-sync`,
  `identity-pin`, `dht-service`; `check-isa-baseline.sh` OK.
- **Finding (M40.61, `Bridge.Signal.WebSocket` upgrade read dropped the
  server's first frame; no wait was bounded):** `connectSignalWSPath` read
  the 101 response with a single `recv` and checked only the first 32
  bytes for `"101"`.  When the server sent the upgrade response and its
  first WebSocket frame close together (Signal-Server assigns the
  provisioning UUID immediately after the handshake), both arrived in that
  one read and the frame bytes were discarded; the provisioning session
  then waited forever for a message that had already been delivered.
  Observed as an intermittent `bridge-signal-registration` hang: green in
  one focused run, EXIT=124 (300 s bound) in the next.
- **Vulnerability:** liveness and correctness of the Signal bridge — a
  prompt server or a coalescing path made the client lose its first
  message, and because connect, upgrade and every receive were unbounded,
  a stalled or malicious server pinned registration open indefinitely.
  `runProvisioning` also promised `Either` but let a refused connection
  escape as an exception, and a declared 64-bit frame length was converted
  to `Int` unchecked (negative lengths threw; huge ones looped).
  Threat-model row A46.
- **Fix:** `connectSignalWSPath` reads up to the end of the HTTP header
  block (16 KiB cap), parses the status line's code instead of searching
  for `"101"`, and keeps the excess in a new `wscPending` buffer that the
  frame reader (`recvExactB`) drains first; `boundedRead` runs socket
  reads in a forked thread and shuts the socket down on expiry (a
  blocking `safe` FFI receive is not interruptible by `timeout` alone);
  `recvWSMessageWithin` bounds a receive and marks the connection
  disconnected on expiry (`WSTimeout`); short reads of fixed-width fields
  and of the payload are reported as closed instead of throwing; lengths
  above `maxWSFrameBytes` (16 MiB) are parse errors; resolver, connect and
  upgrade failures are `Left` and the socket is closed on every path.
  `runProvisioning` catches `IOException` and always disconnects
  (`finally`); the UUID receive is bounded by
  `provisioningUuidTimeoutUs` (30 s), the provisioning message by
  `provisioningMessageTimeoutUs` (600 s, a user-time budget for the QR
  scan).  Test: the loopback server now delivers the 101 response and its
  first frame separately, coalesced in one send, and split across the
  header boundary (regressions for the dropped-frame race); both server
  sockets are closed and the completion `MVar` filled on every path, and
  the exchange runs under a 60 s bound so a regression fails instead of
  stalling the suite.
- **Verified (dev VM, 2026-12-04):** `./uv build` with no compiler warning
  or error; `bridge-signal-registration` 6/6 — the loopback flow completes
  for separate, coalesced and split first-frame delivery, none approaching
  the 60 s bound; `signal-session` and `bridge-umbraclaw` green.
  `signal-compat` and `signal-wire-compat` still fail silently after their
  KDF / bridge-session phases: they are in the T09 cascade (unchanged by
  this fix; they do not touch the WebSocket client).
- **Finding (M40.62, committed crypto artifacts were not what the VM
  built):** `codegen --check` reported every one of the 19
  `csrc/generated/*.c` files and `Generated/FFI/HKDF.hs` stale: CryptoGen
  had changed (production header replacing the "differential oracle only"
  disclaimer; regenerated chacha20, ed25519extended, mlkem768, x25519, vrf)
  but the artifacts on disk were never regenerated, while `./uv build`
  regenerates them inside the VM before every compile.  The binaries under
  test therefore came from artifacts that differed from the committed tree
  (candidate/evidence integrity).  **Fix:** regenerated in the dev VM and
  copied back (57 files written; 20 tracked files changed).  **Verified
  (dev VM, 2026-12-04):** the generator is idempotent (two runs
  byte-identical) and `codegen --check` is clean; `./uv build` has no
  compiler warning or error; `differential`, `hkdf`, `random`,
  `fuzz-inputs`, `bridge-signal-registration`, `signal-session` pass;
  `check-isa-baseline.sh` OK over 425 objects.
- **Finding (M40.63, the complexity gate could not pass and never
  measured anything):** `./uv check complexity` ran `cabal run
  check-complexity` with no arguments, which printed the usage line and
  exited 1.  **Fix:** the no-argument form scans `src`, `app`, `test` and
  `scripts` against the ceiling of 8 and exits non-zero on any violation.
  **Measured:** 19 functions in 16 files exceed the ceiling (dev VM):
  `RuntimeCommand.runRuntimeCommand` 32, `Render.renderInputRow` 22,
  `DoubleRatchet.ratchetDecrypt` 14, `Identity.Pin.decodeInvitation` 14,
  `Signal.Compat.signalRatchetDecrypt` 12, `Render.render` 10,
  `DHT.Lookup.lookupLoop` 9, `Input.parseMouseCSI` 9,
  `Input.handlePaneClick` 9, `Render.renderContactCell` 9,
  `CryptoGen.cConstants` 9, `umbravox Main.runUi` 14,
  `primality-certificate main` 13, and six test functions at 9
  (`SenderKeysEdge.testDuplicateSenderId`,
  `SignalWireCompat.testMultiMessageRatchet`, `Fuzz.fuzzDoubleRatchet`,
  `M11High.testPL008SkippedKeyEviction`,
  `M11HighSC2.testSC016DoubleRatchetChainKeyDerivation`,
  `M11HighSMFSIA.testSM005DRMissingRatchetStep`).  `recvWSMessageWithin`
  (new in M40.61, 16) was split into `readFrame`, `readFrameLength`,
  `readPayload` and `handleOpcode`.  The other 19 are open work (below):
  the ratchet decryptors are crypto-critical and their suites are red on
  this host (T09), so they cannot be refactored safely here.
- **Zero-warning re-baseline:** the wide recompilation triggered by the
  regenerated `FFI/HKDF.hs` exposed 533 latent warnings in 41 test modules
  that no earlier build had recompiled; the earlier zero-warning claim
  covered only recompiled modules.  Fixed statically (file-level
  `-Wno-deprecations` for test-only oracle use, unused imports/binds,
  partial patterns made explicit, overflowed literals written with their
  wrapped `Word32` values, type-defaults annotated, two redundant
  patterns).  **Verified:** `./uv build` reports no compiler warning or
  error with all 176 test modules recompiled.
- **`./uv check` state on this tree:** lint, format, license,
  generated-headers and ISA baseline PASS; generated-drift is clean after
  M40.62; complexity is now a real measurement and is RED with the 19
  functions above; the assurance matrix is reported stale against the
  latest crypto change and `build/sbom.cdx.json` has not been generated
  (`./uv sbom`) — both open.
- **M40.64 — complexity debt reduced (owner direction 2026-12-04:
  application code now, crypto-critical after T09):** refactored under the
  ceiling: `RuntimeCommand.runRuntimeCommand` (32 → dispatcher plus 28
  top-level handlers), `Render.renderInputRow` (22), `Render.render` (10),
  `Render.renderContactCell` (9), `Input.parseMouseCSI` (9),
  `Input.handlePaneClick` (9), `DHT.Lookup.lookupLoop` (9), `umbravox
  Main.runUi` (14), `primality-certificate main` (13) and six test
  functions (9 each).  **Verified (dev VM, 2026-12-04):** `./uv build` with
  no compiler warning or error; `check-complexity` reports exactly the four
  deferred functions (`ratchetDecrypt` 14, `signalRatchetDecrypt` 12,
  `decodeInvitation` 14, `CryptoGen.cConstants` 9 — the last is generator
  code and is handled with the next generator change plus a drift check);
  `tui-render`, `tui-input`, `tui-types`, `tui-sim-dialogs`,
  `tui-sim-workflows`, `tui-sim-focus`, `tui-sim-settings-edge`, `dht`,
  `dht-record`, `dht-transport`, `dht-adversarial`, `dht-service`,
  `chat-api`, `regression-net`, `build-profile`, `mvp-gate` pass.
  `tui-sim-invitation` fails with the T09 GCM message as before;
  `tui-sim-message-flow` and `sender-keys-edge` fail silently — the former
  sends through `ratchetEncrypt` and is classified T09 from that call path
  (not observed directly), the latter was already in the cascade.
- **Tool caveats found while refactoring:** the metric counts `if`/`case`
  words inside comments, and an independent line replica flags
  `Input.handleChat` (43) and `placeInputCursorIfNeeded` (10), which the
  tool does not report — the function-boundary heuristic in
  `Tools.Complexity` needs review before the gate is treated as complete.
- **T09 evidence added:** the build host's vCPU (Xeon E5620) exposes `aes`,
  `pclmulqdq` and `sse4_2` but no `avx`/`avx2`/`movbe`.  An AES-NI-only
  GCM tier would therefore run the full suite here; the Vale tier still
  needs an AVX + MOVBE machine.
- **`UmbraVOX-approved-MVP-full-repo.tar.gz` removed:** the snapshot is
  byte-identical to the tree of commit `3a95edf3` (16,665 files identical
  to the worktree, 179 differ only through later edits and match that commit
  exactly, nothing in the snapshot is missing from the tree and nothing
  tracked in that commit is missing from the snapshot), so it is redundant
  with history.
- `UMBRAVOX_BUILDER_UNRESTRICTED` stays as a documented, logged,
  bootstrap-only override (owner decision 2026-12-04; AGENTS.md).

### M40.65–M40.69 — T09 decided: own portable verified AES-256-GCM; F* specification layer
- **Decision (owner, 2026-12-04; recorded in `OWNER-DECISIONS.md` as T09):**
  option (c) — a fully portable, formally verified AES-256-GCM of our own
  as the M36B.10 deliverable: one constant-time code path in F* Low*,
  proved against the pure specification (FIPS 197 / SP 800-38D), extracted
  with KaRaMeL; no cpuid-dispatched tiers, no AES-NI/AVX/MOVBE requirement.
  Existing verified implementations are development oracles only.
- **Oracle survey (delegated research; not independently re-verified by a
  human):** no formally verified *portable* AES-256-GCM was found.  Oracles
  adopted: NIST CAVP `gcmtestvectors.zip`, Wycheproof `aes_gcm_test.json`,
  FIPS 197 C.3, SP 800-38D / McGrew–Viega TC13–18; the Vale specs serve
  only as an independent formal relation.  Only vectors and specifications
  are used as oracles.  The T09 deliverable must not extract, link or
  ship third-party code — today's runtime still does (see Option C below).
- **Verified in the dev VM (F* 2026.03.24, normal verification without
  `--warn_error`, valid entries in the persistent cache):**
  `Spec.UIntFacts.fst` (1,123 lines; 82 s) and `Spec.AES256.fst` (54 s).
- **Finding (M40.66, machine-integer terms are width-indexed):**
  `FStar.UInt` operations are encoded per width — `U.logor #32 p q` is a
  different solver function from `U.logor #8 p q` (likewise `shift_right`)
  — so a byte-wise identity proved for `uint8` operands does not transfer
  to their `uint32` containers even when the values are equal; Z3 could
  not close `byte_k_logor`/`logxor`/`logand`.  **Fix:** width-bridge lemmas
  in `Spec.UIntFacts` (`nth_widen8_32`, `logor_widen8_32`,
  `logand_widen8_32`, `logxor_widen8_32` and their `uint_t 8` forms),
  proved bit by bit through `U.logor_definition #n` /
  `logand_definition` / `logxor_definition` and `FStar.Seq.Base` lemmas
  (`lemma_zero_extends`, `inverse_aux`, `lemma_index_app1/app2`,
  `lemma_index_create`), closed with `nth_ext` and `UInt8.v_inj`.
  Verified on the first run after the rewrite.
- **Finding (M40.67, what the kernel normalizer reduces):** it does not
  reduce `Seq.length (Seq.seq_of_list l)` at fuel 0, so shape facts must be
  stated on the byte lists (`assert_norm (List.Tot.length bytes = n)`).
  `Spec.AES256` verifies after the guarded-table and hoisted-round fixes.
  New `Spec.AES256KAT.fst`: the **encrypt** known-answer tests pass by
  `assert_norm` alone (FIPS 197 C.3; SP 800-38A F.1.5 block 1, provenance
  confirmed against the published PDF, URL and SHA-256 in the header).
- **Finding (M40.68, process control — `--warn_error` poisons the cache):**
  a module "verified" with `--warn_error +19` **is written to the F*
  cache**, and its admitted lemmas then look verified to every later run
  that loads the cache.  Observed directly in the VM.  **Control applied in
  every probe script since:** cache entries for `Scratch.*`, `Impl.*`,
  `Spec.GaloisField.*` and `Spec.AES256KAT.*` are deleted before and after
  a run unless the module verified normally in that run.  **Open:** this
  must be enforced in `Tools.FStarVerify` (no kept cache for a non-clean
  run) before any T09 module joins the verification gate.
- **Open defect (M40.69, `assert_norm` ordering hang):** in one module, a
  decrypt `assert_norm` after an encrypt `assert_norm` hangs (> 15 min;
  1500 s, 600 s and 240 s bounds all hit).  Each check alone verifies in
  about 2 s.  Nineteen probes of the decrypt path's intermediate values
  (round by round, pinned to independently computed literals) verified in
  1–7 s and an independent scratch implementation reproduces the FIPS
  vector, so the decrypt *specification* is right; the combined module is
  not verified.  Not the rlimit (same at 400) and not `--query_stats`
  (same without).  Not yet root-caused (pending variants: decrypt first,
  two encrypt checks, encrypt admitted).  **`Spec.AES256KAT` is therefore
  not green and no decrypt known-answer test is claimed.**
  **Superseded by M40.75:** the hang was the normalizer stuck on the
  abstract `FStar.Seq`; with the implementation exposed the module
  verifies in about 50 s and the decrypt known-answer test is proved.
- **Gate consequence (M40.69, fixed in the runner):** `Tools.FStarVerify`
  auto-discovers every `Spec.*.fst` file, so the new KAT module joins
  `./uv verify` — and the runner had no per-module bound: the hang would
  have stalled the gate until the outer VM timeout and left every later
  module unverified.  **Fix:** each module now runs under a wall-clock
  bound (`moduleTimeouts`, default one hour; `Spec.AES256KAT` 600 s); an
  overrun is reported as `[TIMEOUT]`, counted as a failure, and the run
  continues with the next module; both output streams are kept in
  `_output/fstar-verify-<module>.log`; a command that cannot start is a
  failure, not an exception.  `tools-fstar-verify` asserted the exact
  33-module list; updated to 35 with five new cases (timeout counted as
  failed, label, bound stops a `sleep 30`, exit code preserved, missing
  command → 127).  The KAT header no longer contains the word "assumed"
  (the hole scan counts substrings).  **Verified (dev VM, 2026-12-05
  05:16):** compiles with zero warnings; `tools-fstar-verify` 34/34
  including the five new cases.  `./uv verify` itself is expected RED on
  this tree (`Spec.AES256KAT` timeout, `Spec.GaloisField` one failing
  precondition), which is the honest state, not a pass; the run is
  recorded under M40.71 once executed.
- **Work in progress — unverified, not extracted, not linked, not shipped:**
  `Impl.AES256GCM.{AES,CT,GF128,Sbox,SpecAux}.fst` (992 lines), first
  drafts against F* 2026.03.  `Sbox`: three `Lemma` annotations corrected
  and the index-lemma guard changed to `i + start < len`; not re-verified
  since.  `Spec.GaloisField`: one precondition still failing
  (`mod_add_zero` at `pow2 48`), diagnostic asserts in place.
  `Impl.AES256GCM.AES` needs a rewrite to the MSB-first byte convention.
- **Runtime unchanged:** nothing above touches the application.  The build
  still links the third-party EverCrypt/Vale AES-256-GCM path
  (AES-NI/AVX/MOVBE-gated), which is not an approved production
  primitive.  No production claim is made from this work.
- **Option C (owner, 2026-12-05: "commit, push and continue with C"):** a
  24-hour **developer preview** of the existing application — explicitly
  *not production* and *not the MVP* — while T09/D06-B continue in
  parallel.  The matrix evidence is under M40.71; the runnable hand-over
  is `doc/recovery/DEVELOPER-PREVIEW.md`.  The preview is not relabelled
  as the MVP and the EverCrypt/Vale path is not called production without
  an explicit written owner decision.
- **Finding (M40.72, the restricted-network builder path cannot work with
  the published seed):** tried for the first time on this host
  (2026-12-05 05:25, runtime image, no override): the builder failed
  deterministically after 250 s — nix could not fetch the pinned nixpkgs
  tarball nor `cache.nixos.org/nix-cache-info` ("Could not resolve host"),
  i.e. the fetches did not go through the allowlist proxy
  (`HTTPS_PROXY=http://10.0.2.100:3128`, `nix.settings.proxy`) that
  `nix/vm-builder.nix` defines for the builder service.  **Root cause:**
  the published seed `v0.5.0` does not contain that configuration at all —
  a raw search of the 3.6 GiB image finds no occurrence of the proxy
  address (its `[BUILDER]` script otherwise matches the repo's); the seed
  pin and the proxy lines landed in the same commit (`fc1a0d10`), but the
  image was evidently produced before the proxy routing.  So the seed
  resolves nothing on a restricted network, and every image build so far
  has needed the documented override.  **Not fixed:** re-publishing the
  seed from the current module (a hosted seed-factory action, quarantined
  research exception) and re-verifying the restricted path stays open.
  The image build started at 05:30 with the documented, logged
  `UMBRAVOX_BUILDER_UNRESTRICTED=1` (bootstrap use; not a release or
  candidate image) was **aborted by host ENOSPC at 06:06** and, as M40.73
  found, was not building the runtime image at all.  No runtime image
  exists; `doc/recovery/DEVELOPER-PREVIEW.md` says so.
- **Finding (M40.73, disk usage: the host ran full during an image build,
  and that build was the wrong image):** owner question 2026-12-05 06:32
  ("I'm getting low disk space, is it us not cleaning up correctly?"),
  then "only concentrate on how this project can better use space."
  **What happened:** the 05:30 image build passed the preflight (35GB
  free); `build/vm/nix-cache.qcow2` grew by ~35GB until the host hit
  ENOSPC at 06:06 (232GB at 100%, 189MB free); the guest hit I/O errors
  and QEMU spun at 99.8% CPU for 30 minutes with no console output; chain
  `C1b` was aborted by the operator.  **Root causes, all in our
  tooling:** (1) the scratch qcow2 is a persistent cache that nothing
  garbage-collects or compacts — the seed mounts it without discard and
  never trims, and its store has no persistent nix database, so nix GC
  has nothing to work from; (2) the preflight figure (35GB) was below
  any cold build's real need; (3) nothing watched the host while the
  guest filled it; (4) `zstd -d` and the gzip decompressor wrote images
  densely, although the 27GB dev image is 64% zeros (17GB) and the 3.6GB
  seed 53% (1.9GB); (5) a hard kill left ~1GB of source disks, overlays
  and a proxy socket in `build/vm/tmp` indefinitely; (6)
  `build-runtime-image` was not building the runtime image: the v0.5.0
  seed runs `nix build .#vm-image` unconditionally and never read the
  `build-command` file the host wrote (the aborted run's console shows
  `[BUILDER] Running nix build .#vm-image` and
  `nixos-system-umbravox-vm-26.05pre-git`), so ~40GB of scratch and ~35
  minutes went towards a second dev image; (7) its extraction wrote into
  `build/vm/image/` and renamed that directory to
  `runtime-qemu-image/`, which would have destroyed the dev image.
  The rest of the full disk (~146GB) was other projects and caches;
  measured, untouched, out of scope by owner instruction.
  **Incident response (06:32–06:58):** stopped the chain and the hung
  QEMU, deleted the stale `build/vm/tmp` files and the 41GB scratch
  (regenerable); host 100% → 82%, UmbraVOX 74GB → 32GB.
  **Fixes, host-side, effective with the v0.5.0 seed:**
  `tools/pkg/disk/{sparse,space,tmpdir}.go`: a zero-skipping writer
  (`CopySparse`) now takes every decompression (zstd through a pipe, the
  gzip seed); `Sparsify` (`FALLOC_FL_PUNCH_HOLE`) is exposed as
  `./uv vm sparsify`; every size the tooling reports is on-disk
  (`st_blocks`).  An itemised preflight (`disk.Required`: scratch 60GB
  cold / 15GB warm, image, archive, margin — 82GB cold dev, 74GB cold
  runtime) refuses to start otherwise.  A `SpaceWatch` cancels the boot
  context below 4GB host free or above 80GB scratch.  **The scratch disk
  is not a cache with the v0.5.0 seed:** its nix database lives on the
  per-boot overlay, so nix re-fetches and re-builds everything on top of
  the old files (measured: 286 derivations and 790 paths again with a
  17GB scratch present); it is therefore removed before and after every
  image build (`--keep-scratch` keeps it).  A seed that can reuse its
  store gets a 30GB budget instead.  `PrepareTmpDir` sweeps
  `build/vm/tmp` at the start of exec, dev, run and both image builds
  (safe under the per-checkout flock).  `./uv vm clean-image
  --image|--runtime|--builder|--scratch|--output`; `./uv vm info` shows
  the on-disk breakdown and the next build's need.
  `build-runtime-image` fails fast on v0.5.0
  (`builderSupportsBuildTarget`) instead of rebuilding the dev image
  (`UMBRAVOX_BUILDER_VERSION=<tag>` or
  `UMBRAVOX_BUILDER_SUPPORTS_BUILD_TARGET=1` for a newer or locally
  provisioned seed); each image is extracted into its own directory.
  vmctl `DiskSpec` gained `Discard`/`DetectZeroes`; the builder's scratch
  is attached with `discard=unmap` only for a seed that trims.
  **Seed-side (`nix/vm-builder.nix`; inert until the seed is
  re-published, which is now needed for three things: proxy, build
  target, trimming):** the scratch is mounted with `-o discard`; the
  builder reads `/output/build-target` (`vm-image` by default,
  `qemu-runtime-image`, anything else fails closed) and removes its
  spent build result and failed build directories and runs `fstrim`
  before poweroff, keeping store paths as the warm cache.  Owner
  decision pending: publish a new seed.
  **Verified (host, 2026-12-05):** `go vet` clean for the tool and both
  modules; `tools/pkg/disk` tests (sparse write, real hole punching on
  this ext4, budgets, watchdog abort and clean stop, tmp sweep) and the
  vmctl tests pass; `./uv vm sparsify` freed 19GB in 39s with content
  unchanged (dev image 27.0 → 9.6GB on disk, seed 3.6 → 1.7GB);
  `./uv vm info` reports 12GB for `build/`; `build-runtime-image`
  refuses in under a second without starting a VM; the embedded builder
  script passes `bash -n` and `nix-instantiate --parse nix/vm-builder.nix`
  passes in the dev VM.  **Cold dev-image build through the new path
  (2026-12-05 08:17–09:18, override logged):** preflight "72GB free, 42GB
  needed" (a 17GB scratch was present); the sweep removed the 3 stale
  files of the killed run; build and compression 59 min; watchdog never
  fired; "Scratch cache: 52GB on disk (+35GB during this build)";
  removed by the budget; archive 2.35GB; extraction "27.0GB apparent,
  9.6GB on disk" in 90 s; the new image boots (`cabal 3.16.1.0`, `ghc
  9.14.1`).  **A first attempt the same hour stalled** after 266 of 286
  derivations with the scratch attached `discard=unmap` (no builder output
  for 25 minutes, abort by operator); a rerun without the flag passed
  that point and finished, so the attach is now limited to a trimming
  seed.  One observation each way; the mechanism is not established.
  **Not yet verified:** the in-guest discard/fstrim behaviour (needs the
  new seed).  Verified since, see M40.74.
- **Finding and fix (M40.74, the restricted builder path had never worked,
  and three defects surfaced the moment a seed was built for it):** owner
  instruction 2026-12-05 ("commit, push and continue, and publish builder
  seed and any other needed fixes").
  **Seed factory (self-hosted).** `./uv vm build-seed` boots the published
  seed on a copy of the tree whose `nix/vm-image.nix` is replaced by a
  shim making `.#vm-image` the builder image (`nix/vm-builder.nix`), so
  the seed builds its own successor inside the builder VM and never on
  the host; `./uv vm seed-pack` and `./uv vm seed-publish <tag>` pack
  (`gzip -6 -n`, SHA-256 sidecar) and publish it as a seed-only
  prerelease. The quarantined hosted seed factory is retired. The scratch
  policy now also runs when a build fails (a failed build on the
  non-reusing `v0.5.0` seed used to leave its 6GB scratch behind).
  **Defect 1 — a nix setting that the pinned nix rejects.** The first
  self-hosted build failed at 453 s in `nix.conf.drv`: "unknown setting
  'proxy'". `nix.settings.proxy` had landed with the seed pin in
  `fc1a0d10` and was never built: the published seed predates it (M40.72).
  Measured in the dev VM with the pinned `nix (Nix) 2.34.7`: neither
  `proxy` nor `network-proxy` is a setting any more, and the daemon
  follows the standard proxy variables — started with `https_proxy` it
  reports "Failed to connect to cache.nixos.org port 443 via
  127.0.0.1", started clean "Could not resolve host". **Fix:** no proxy
  setting. Substituter downloads are made by `nix-daemon`, so the host
  writes one word, `builder-network` (`proxy` behind the allowlist,
  `direct` under `UMBRAVOX_BUILDER_UNRESTRICTED`, where no proxy endpoint
  exists), into the output share; the seed script derives
  `/run/umbravox/nix-daemon.env` from it before it restarts the daemon on
  the scratch store (the unit's `EnvironmentFile`) and exports the same
  for its own `nix` call. The 9p mount moved ahead of the daemon restart,
  and a warm scratch now receives only the store paths it lacks instead
  of a 3.6GB copy on every boot (nix build starts 53 s after boot instead
  of 198 s).
  **Defect 2 — the allowlist proxy corrupted every CONNECT tunnel.** With
  that seed the first restricted runtime-image build (17:03) failed at
  TLS: "SSL connect error (35) … tlsv1 alert decode error". Root cause in
  `tools/pkg/netproxy`: `handleConn` wrapped the first read in a replay
  reader before the CONNECT branch, `handleConnect` parsed the request
  without consuming it from that reader, and the relay sent the whole
  `CONNECT` request to the TLS server ahead of the ClientHello; the
  server answered with a `decode_error` alert. The proxy had no CONNECT
  test. **Fix:** the CONNECT branch keeps the raw connection and the
  tunnel starts at the first byte after the header block. **Verified:**
  regression tests for a one-piece and a fragmented request (the server
  receives exactly the tunnelled bytes; the client the server's reply)
  and for a refused unlisted destination (403, no dial); with the old
  code the first test fails with the verbatim request string.
  **Defect 3 — a truncated archive was accepted as a complete image**
  (found by the pre-existing red `TestAtomicGzip`, a regression of the
  M40.73 sparse writer): `io.ReadFull` reports `io.ErrUnexpectedEOF` for
  the short final block of a complete stream and for a cut stream alike,
  and `disk.CopySparse` took it as a clean end. **Fix:** plain `Read`
  semantics as `io.Copy` applies them, only `io.EOF` completes, the
  partial file is removed on error. **Verified:** `TestCopySparse_
  RejectsTruncatedStream` (cut inside the first block and after whole
  blocks; a short final block of a complete stream still accepted);
  `TestAtomicGzip` green (it was red at HEAD); the zstd path already
  checked the decompressor's exit status.
  **Seed built (2026-12-05 16:30–16:58, override logged — the `v0.5.0`
  base seed itself has no proxy routing):** 29 min end to end inside the
  `v0.5.0` builder VM; 3.81GB apparent, 1.7GB on disk; replaces
  `build/vm/builder-image/nixos.img` only after full extraction.
  **Restricted path verified, no override (`UMBRAVOX_BUILDER_VERSION=
  seed-2026.12.05 ./uv vm build-runtime-image`, 17:07–17:28):** console
  `[BUILDER] Network: proxy`, database seeded on first use; 71 derivations
  built, 294 paths fetched through the allowlist proxy (262 MiB);
  `runtime image built inside builder VM`; **`build/vm/runtime-qemu-image/
  nixos.img` exists: 1.6GB apparent, 836MB on disk**; the dev image is
  untouched (same bytes and mtime). This closes the M40.72 finding. The
  in-guest `fstrim` ran (`/nix-scratch: 91.8 GiB trimmed`) and with
  `discard=unmap` the scratch shrank from 6.3GB at its peak to 4.6GB on
  disk; no stall with the attach on this seed (three runs). Preflight for
  a warm build: "91GB free, 29GB needed". The seed is packed for
  publication: `build/release/umbravox-builder.img.gz`, 553,775,117
  bytes, SHA-256 `bdb114e89a280458663798d46e0dfd9fc6d3940e832fdcc163758
  e8d66fc2b2a` (raw image `120221ec…c21b58`); `gzip -t` and the sidecar
  check pass. A seed built locally is recorded as such
  (`build/vm/builder-image/version`), so later builds in that checkout
  need no `UMBRAVOX_BUILDER_VERSION`; a cached seed downloaded under an
  older release tag is replaced by the configured one.
  **Run path (C1b/C2).** `./uv build`: exit 0, zero compiler warnings,
  bundle in `build/runtime` (15MB). `./uv run` had never worked on the
  serial console: the runtime image forced `console=tty0` and wired the
  application to the VGA `tty1`. Now both consoles carry the kernel
  messages, the host writes `run-mode` (`vga` or `serial`) into the
  output share, the service runs the application in its own session on
  the chosen terminal and exports its exit status; `./uv run` reports
  it. **Defect 4 — the bundle's dynamic loader was 0600** (the guest's
  `chmod +x` only ever worked on a read-write mount; the app disk is
  read-only): the first run failed with exit 126 ("setsid: failed to
  execute /app/bin/umbravox"). **Fix:** `publishRuntime` publishes both
  executables 0755 (test: a 0600 fixture must come out 755). **Smoke
  (18:26):** the application starts on `ttyS0`, prints its banner and
  first prompt ("Enable persistent storage?") and waits for input; run
  ended by a timeout after 150 s. Not exercised: answering the prompt
  (needs the GCM primitive this CPU lacks), `./uv run gui` (no display).
  Cosmetic: systemd's boot-status lines interleave with the application
  on the serial console for the first seconds.
  **Warm rebuild (17:30–):** the persistent database is reused (no
  "Seeding" or "Formatting" line) and nix reports "this derivation will
  be built" — exactly one, the deleted image result — against 71 and a
  262 MiB download on the first run; the image step's 473 paths are
  fetched from the local store with "0.0 KiB download". Done at 17:48
  (exit 0, 18.5 min wall clock against 21 min for the first run; the
  nested disk-image step dominates this target), in-VM build 1006 s
  against 1150 s; "Scratch cache: 4.6GB on disk (+4MB during this
  build)", `fstrim` 91.2 GiB trimmed: the cache neither grew nor was
  rebuilt. Host free after both runs: 105GB.
  **Not verified / open:** the seed transition on a warm scratch when the
  nixpkgs pin changes (copied system paths are not in the scratch
  database; nix substitutes over an existing unregistered path, the
  replacement after a successful download was not observed); a warm
  *dev* image build (the 286-derivation, 10.4 GiB case, where the cache
  should pay most); nix's auto-GC (`min-free` 40GB, `max-free` 60GB in
  the builder tier) would delete a warm cache, which is unrooted by
  design, if the scratch ever had less than 40GB free — never observed,
  the scratch stays near 5GB; publication of the seed as the prerelease
  `seed-2026.12.05` needs the owner's `GH_TOKEN` (no `gh` or credential on
  this host), and `builderVersionDefault` stays `v0.5.0` until the asset
  exists.
- **Finding and fix (M40.75, the AES-256 known-answer test hung in F*'s
  normalizer because `FStar.Seq` is abstract to its clients; the F* gate
  now verifies the KAT and the first implementation module):** owner
  instruction of 2026-12-05 ("commit, push and continue, and publish
  builder seed and any other needed fixes"); paused 2026-12-06 by
  owner instruction "pause, document, commit, and push all changes").
  All F* runs below were made in the dev VM (F* 2026.03.24, z3 4.13.3).
  **Restricted path, dev image (verified).** With the self-hosted seed
  of M40.74, `./uv vm build-image` completed on the restricted
  network 18:32:17-19:37:14 (63 min, exit 0): preflight "107GB free,
  37GB needed", 48 derivations built, 141 paths fetched (1.1 GiB
  download, 8.0 GiB unpacked), the disk-image step fetching 740 paths
  (9.2 GiB unpacked), 60.8 GiB trimmed on the scratch, "Scratch cache:
  13GB on disk (+8.4GB during this build)", "Image: 27.0GB apparent,
  9.5GB on disk". `./uv build` at 17:52 and 18:22 exit 0 with zero
  warnings; `./uv run smoke` at 18:26 passed (banner and first prompt
  on `ttyS0`).
  This closes the warm dev-image item of M40.74; publication of the seed
  remains open (below).
  **First complete `./uv verify` attempt (19:58-20:23, stopped by hand
  during `Spec.GCM`).** 35 modules discovered: `[PASS]` `Spec.AES256`,
  `Spec.Dandelion`, `Spec.DoubleRatchet`; `[FAIL]` `Spec.ChaCha20`,
  `Spec.ChaChaPoly`, `Spec.Ed25519`, `Spec.Ed25519Extended`;
  `[TIMEOUT]` `Spec.AES256KAT` (600 s); `Spec.GCM` [RUN 9/35] unfinished
  after 25 minutes; 26 modules not reached. The runner discovered
  `Spec.*.fst` only: no `Impl.*` module had ever been verified by a gate
  (`Impl.AES256GCM.CT`, `GF128` and `SpecAux` were committed unverified
  in `8ec95e18`). A complete run is still not green; this entry records
  per-module truth, not a pass.
  **Finding (the hang).** 30 of 30 real runs of `Spec.AES256KAT` ended
  with exit 124 at the bound; resident memory grew 30-50 MB/s past
  1.5 GB; `OCAMLRUNPARAM` had no effect. Bisecting with a cold module
  cache: `sub_byte`, `sub_word`, `word_of_bytes`, `xtime`, `gmul`,
  `List.length sbox_list = 256` and `expand_word key 8 == itself`
  normalize; `rcon 1` takes Z3 3189 ms; `be_bytes_to_uint32 key 0`,
  `expand_step key 0` and `Seq.index (aes_expand_prefix key 8) 7` end in
  "unknown because (incomplete quantifiers)"; `Seq.index
  (aes_expand_prefix key 9) 8` and everything above it hangs.
  **Root cause.** `FStar.Seq` is an interface (`FStar.Seq.Base.fsti`:
  `val index`, `val init`, `val seq_of_list`, ...). Its implementation
  (`FStar.Seq.Base.fst`: `seq a = MkSeq of list a`, `index s i =
  List.index (MkSeq?.l s) i`) exists for extraction and is not loaded
  for clients, so the normalizer never reduces `Seq.index`, `Seq.init`,
  `Seq.snoc` or `Seq.length`. Every `assert_norm` was handed a stuck
  term, and inside the `Seq.snoc` loop of the key schedule the stuck
  `Seq.index acc k` terms double at each step: the exponential growth in
  time and memory. F* names the remedy itself when the implementation is
  passed on the command line: "* Error 117: ... invoking fstar with
  <ulib>/FStar.Seq.Base.fst on the command line breaks the abstraction
  imposed by its interface ... If you really want this behavior add the
  option --expose_interfaces". With `--expose_interfaces` and
  `--already_cached Prims,FStar` F* stops at "* Error 317: Expected
  .../FStar.BitVector.fsti to already be checked" (the distributed
  `ulib.checked` files that depend on `FStar.Seq` are stale, Warning
  241). The working configuration is `--already_cached Prims` plus
  `--expose_interfaces <ulib>/FStar.Seq.Base.fst`: F* re-verifies
  `FStar.Seq.Base` against its interface in the same run ("Verified
  module: FStar.Seq.Base") and rechecks the stale modules. Warning 247:
  nothing is written to the cache while a dependency is stale, so these
  modules and their dependencies are verified again on every run.
  **Evidence rule (finding).** The fast KAT results recorded before
  (1-3 s, without a "Verified module" line) were cache hits: F* also
  finds a checked file through `--odir`, so deleting the `_cache` entry
  alone did not make a run cold (one run "verified" `Sbox` in 1.2 s with
  zero queries). Retracted: the M40.69 theory of an ordering hang
  between the encrypt and the decrypt check, and every mention of
  non-determinism. A result is recorded as verified only when (a) the
  module's checked file is absent from `_cache` and `_output` before the
  run, (b) "Verified module: <name>" is printed and (c) `Query-stats`
  lines exist for its goals. The rule caught its own helper the same
  night: a `rm` pattern with a doubled dot removed nothing, and two 1 s
  "verifications" of `Spec.GaloisField` with zero queries were discarded
  and re-run cold.
  **Fix.** The runner (`UmbraVox.Tools.FStarVerify`) verifies the
  modules of `seqExposingModules` (the KAT only) with
  `--already_cached Prims` and `--expose_interfaces
  <ulib>/FStar.Seq.Base.fst` (`exposedSeqFlags`; the ulib is
  `$FSTAR_ULIB` or derived from `fstar.exe`), discovers the
  implementation modules listed in `verifiedImplModules` (the S-box
  module) after the specifications, and keeps the 600 s bound on the KAT
  as a guard. The ulib is [lib/fstar/ulib] of the installation holding
  [fstar.exe] (`ulibOfExe`, two directories up from the binary; a first
  draft took three, a path that does not exist, and only a new test
  case caught it).  `tools-fstar-verify` asserts the 36-module list, the
  order (implementation modules last), the flag construction and the two
  helpers (five new cases).  In the VM on 2026-12-06: `cabal build all
  --enable-tests` exit 0 with zero warnings; `tools-fstar-verify` 39/39
  passed.  The enclosing `core-tools` group is red for a known reason
  unrelated to this change: its `fuzz` suite aborts on this host with
  "AES-256-GCM: AES-NI not available on this CPU" (148 PASS lines, 1
  FAIL).
  No assumption is added: the implementation is proved against its
  interface in every such run and the re-verified ulib modules are the
  distributed sources.
  **Verified (2026-12-05 UTC, module cache cold, evidence rule met).**
  `Spec.AES256KAT` (list-lookup S-box specification, FIPS 197 C.3 and
  SP 800-38A F.1.5, encryption and decryption) in three consecutive runs
  22:53-22:55: 52 s, 51 s and 50 s wall clock, peak resident memory
  about 0.6 GB; the final header text again at 23:13 (54 s).
  `Spec.AES256` 70 s exposed (50.7 s default). `Impl.AES256GCM.Sbox`
  142 s default (23 queries), 245 s exposed; it is now part of the gate.
  **The real gate with the corrected runner (2026-12-06, bounded
  observation).** `cabal run fstar-verify` discovered 36 modules:
  `[PASS]` `Spec.AES256`, `Spec.AES256KAT` (its log ends "Verified
  module: FStar.Seq.Base", "Verified module: Spec.AES256KAT", the
  signature of the exposed configuration), `Spec.Dandelion`,
  `Spec.DoubleRatchet`; `[FAIL]` `Spec.ChaCha20`, `Spec.ChaChaPoly`,
  `Spec.Ed25519`, `Spec.Ed25519Extended`; `Spec.GCM` [9/36] was cut by a
  480 s bound. A complete green run is still not claimed.
  **`Impl.AES256GCM.AES` (portable constant-time AES-256 block cipher;
  not verified, not in the gate).** The transforms are related to the
  specification byte by byte (`byte_of`, `to_seq_bytewise`, the
  `*_index` and `*_byte_at` lemmas). In the runner configuration (cache
  cold) the module verified through SubBytes and ShiftRows (30 queries,
  about 4 minutes) and failed at `gmul_2` (line 362), the first lemma
  of the MixColumns section: "Error 19 ... unknown because (incomplete
  quantifiers)" for `S.gmul 2uy a == S.xtime a` with a symbolic [a] at
  fuel 1, after 20 s with 15 of 400 rlimit units used, i.e. Z3 could
  not prove it rather than run out of time. In the default
  configuration it fails earlier, at line 306: the sixteen literal-index
  `assert_norm` facts of `shift_rows_index` need `Seq.index` to reduce,
  so the module needs the exposed configuration exactly as the KAT does.
  One query of the same run (`shift_rows_ct_byte`, a sixteen-case
  enumeration) needed 90 s and 71 rlimit units, high for its shape.

  Six further variants, all in the default configuration on a copy of
  the module cut before the lemma that needs exposure, failed at
  `gmul_2` as well: fuel 2 (54 s), ifuel 1 (84 s), `#restart-solver`
  (7 s), rlimit 2000 (7 s), and the normalizer-based
  `normalize_term_spec (S.gmul 2uy a)` at fuel 0 (3.8 s), alone and in
  front of the `mix_columns` lemmas.
  The lemma also fails with `Spec.AES256` as its only dependency, so the
  context of the implementation module is not the cause: neither the
  fuel equation nor the normalizer makes `S.gmul 2uy a` reducible to
  `S.xtime a` for a symbolic [a] in this shape, and the mechanism is not
  yet understood. Next step when work resumes: establish the two
  equations next to the definition in `Spec.AES256` (or restate `gmul`
  so that the normalizer reduces it) and only then continue the
  MixColumns proofs.
  **Superseded by M40.76:** the cause was the recursion argument of
  `gmul`; the product now recurses on its multiplier and
  `Impl.AES256GCM.AES` verifies cold (417 s).
  **The operator [*] (finding; fixed in the working copy).** Before
  that, the module failed at the literal [4] of
  `Seq.index (g (to_seq st)) (r + 4 * c)` with "* Error 189: Expected
  expression of type Type got expression 4 of type Prims.int", in both
  configurations. A bisect with renamed copies of the module narrowed
  it down: a `val` without a
  definition is Error 240, so every probe carried a body; each shape
  passed with `open FStar.Mul` and the exact shape failed without it;
  with `Prims.op_Multiply 4 c` in place of [4 * c] the byte-wise lemmas
  verified and the next [4 * c] failed instead; an irreducible `byte_of`
  and an inlined state type changed nothing. In F* 2026.03 [*] is the
  tuple operator `Prims.op_Star` unless `FStar.Mul` is opened, which
  rebinds it to `Prims.op_Multiply` ("If we're not doing anything with
  tuples, open this module to let * be multiplication"). `Spec.AES256`
  and `Impl.AES256GCM.Sbox` already opened it; `Impl.AES256GCM.AES` did
  not, and the overloading fallback to multiplication was not selected
  there. The module now opens `FStar.Mul`; the earlier note blaming the
  binder position is withdrawn.
  **Other findings of the night (none fixed, none verified).**
  **`Spec.GCM` (edit unverified, not committed).** Cold, the module
  stalls at `append_mod_lemma` (line 74: `Seq.lemma_len_append a b`
  proving `(x + y) % n = 0` from `x % n = 0` and `y % n = 0` for a
  symbolic [n]): query 2 "failed {reason-unknown=unknown because
  canceled} in 862463 milliseconds ... used rlimit 300" after 862 s, F*
  "splitting query because retrying failed query", exit 124 at the 900 s
  bound (8 queries, peak resident memory 217 MB); with
  `--split_queries always` the same query was still running after 9
  minutes. An explicit division/modulo lemma is needed; not done. The
  edit of `constant_eq_correct` at line 955 (`if constant_eq a b then
  Seq.lemma_eq_intro a b else ()`) is unverified and is not on `main`.
  **On `main` since M40.78:** both edits are committed there, still
  unverified.
  **`Spec.GaloisField`.** Cold, it fails at line 473 (Error 19, "unknown
  because (incomplete quantifiers)", rlimit 400): 57 s default (28
  queries), 86 s with `--split_queries always` (251 queries). The
  earlier claim that it verifies with `--split_queries always` (69 s)
  was a cache hit and is retracted.
  **Cause found in M40.76:** the goal was false (a helper took the
  modulus where the callers passed an exponent); fixed, verified cold.
  **`Impl.AES256GCM.CT`** (committed unverified in `8ec95e18`) fails at
  its own signature, line 81: `v_mask64` compares `UInt64.v` (an `int`)
  with `uL` literals (Error 54: `FStar.UInt.uint_t FStar.UInt64.n is not
  equal to the expected type FStar.UInt64.t`). `GF128` depends on it;
  `Impl.AES256GCM.SpecAux` fails through `Spec.GCM`. None of the three
  was changed on `main`.
  **Fixed and verified in M40.76:** `CT` (30 s cold).
  **Where the unverified work is.** `main` carries verified modules
  only. The working copies of `Impl.AES256GCM.AES` (with the `FStar.Mul`
  fix), the `Spec.GCM` line-955 edit and the `SpecAux` draft are
  preserved on the branch `wip/t09-unverified` (three files, not
  merged); nothing there is verified, extracted or linked, and none of
  it is in the gate.
  **Superseded in M40.78.** `Impl.AES256GCM.AES` was verified and
  committed in M40.76; the `Spec.GCM` and `SpecAux` drafts are merged
  into `main` as unverified drafts and the branch is deleted.
  **README.** The F* README no longer claims a green complete run: it
  states that `./uv verify` is not green, that a `[FAIL]` or `[TIMEOUT]`
  is open work, how the gate discovers modules (every `Spec.*.fst` plus
  `verifiedImplModules`), why the KAT needs `--expose_interfaces`, what
  `Impl.AES256GCM.Sbox` proves, which T09 modules are drafts outside the
  gate, and that the AES-256 known-answer tests are proved by
  `assert_norm`, not assumed.
  **Not verified / open:** publication of `seed-2026.12.05` (packed at
  `build/release/umbravox-builder.img.gz`, 553,775,117 bytes, SHA-256
  `bdb114e89a280458663798d46e0dfd9fc6d3940e832fdcc163758e8d66fc2b2a`;
  needs the owner's `GH_TOKEN`, no credential on this host), then
  `builderVersionDefault`; and a complete green `./uv verify`
  (`Spec.ChaCha20`, `Spec.ChaChaPoly`, `Spec.Ed25519`,
  `Spec.Ed25519Extended` fail; `Spec.GCM` and `Spec.GaloisField` as
  above); `Impl.AES256GCM.AES` (`gmul_2`), `CT`, `GF128`, `SpecAux`; the
  rest of T09 (`Impl.AES256GCM.Low`, KaRaMeL extraction into
  `csrc/extracted/`, the FFI switch away from Vale/EverCrypt,
  CAVP/Wycheproof KATs, differential and negative tests, the
  ISA-baseline and constant-time gates to the extracted C,
  cache-poisoning control in `Tools.FStarVerify`); MVP-11 review, which
  an AI cannot perform.
- **Finding and fix (M40.76, the AES-256 block cipher implementation did
  not verify because the specification's field product recursed on its
  second argument; the gate now verifies the whole constant-time cipher
  and the mask helpers, and the Galois-field specification):** owner
  instruction of 2026-12-11 ("continue").  All F* runs below were made
  in the dev VM (F* 2026.03.24, z3 4.13.3), module cache cold, the
  evidence rule of M40.75 applied (checked file absent from `_cache`
  and `_output` before the run, "Verified module" printed, Query-stats
  lines present).
  **Finding (root cause of `gmul_2`).** F* encodes a `let rec` function
  as a plain SMT symbol plus a fuel-instrumented copy with axioms that
  unfold it at a given fuel (FStarC.SMTEncoding.Encode,
  `encode_rec_lbdefs`; sources read from the v2026.03.24 tag).  Such an
  unfolding reduces a call whose decreasing argument is a literal.
  `Spec.AES256.gmul (a b)` recursed on its SECOND argument `b`, with
  the base cases keyed on `b`; the implementation's first MixColumns
  lemma needs `gmul 2uy a` with the literal in the FIRST position, so
  the call entered the general shift-and-xor loop on a symbolic
  argument.  The equation is true by commutativity of the field
  product, which is not definitional: every fuel ended in "unknown
  because (incomplete quantifiers)".  The M40.75 statement that the
  mechanism was not understood is thereby resolved; the six variants
  recorded there are explained by it.
  **Fix (in the specification).** `gmul` now recurses on its first
  argument, the multiplier: the previous definition with its two
  arguments swapped everywhere, values unchanged by commutativity.
  Every product of `mix_column` and `inv_mix_column` writes the
  constant first, as FIPS 197 Section 5.1.3 does, so the two MixColumns
  multipliers are base cases; `gmul_2` and `gmul_3` state them as
  lemmas with `[SMTPat]` next to the definition (proved by one
  unfolding at fuel 1: 2.5 s and 4.2 s cold).  Rejected: base cases for
  both argument positions (keeps the decryption products on the loop),
  swapping the arguments at the call sites (the lemma would read
  "s0 times 2"), and a proof of commutativity for symbolic arguments
  (not tractable for the solver).
  **The re-orientation preserves the values (finding, then evidence).**
  (1) The four NIST known-answer tests were proved again with the new
  definition: FIPS 197 C.3 and SP 800-38A F.1.5, encryption and
  decryption; decryption reaches the general loop through the
  multipliers 09, 0b, 0d and 0e, encryption the base cases.  (2) FIPS
  197 Section 4.2's worked example, {57} times {01, 02, 04, ..., 80}
  and {57} times {13} = {fe}, is checked; the values were read from
  the published PDF text (NIST.FIPS.197-upd1.pdf at nvlpubs.nist.gov,
  SHA-256
  `62c86eb567f13edb8f71826e985da870b04ef6381634f303cdb16e84d47becd1`).
  (3) New in the gate, `kat_gmul_multipliers`: `gmul` against an
  independent product written in integer arithmetic (carry-less
  multiplication over the bits, then reduction by 0x11b) for the six
  multipliers 02, 03, 09, 0b, 0d, 0e, each against all 256 bytes, in
  both argument positions: 3072 products evaluated by the kernel, about
  45 s of the module's 100 s.  (4) One-off, not in the gate (about 11
  minutes per orientation): all 65536 pairs agree in both orientations
  (`Scratch.GfAllA` 683 s, `Scratch.GfAllB` 647 s, each "Verified
  module", cold, default configuration).
  **`Spec.AES256`, `Spec.AES256KAT`, `Impl.AES256GCM.Sbox` with the new
  specification.** `Spec.AES256` 67 s cold in the default
  configuration; `Spec.AES256KAT` 100 s cold in the exposed
  configuration (50 s before the field-product section); the S-box
  module 271 s cold in the exposed configuration.
  **`Impl.AES256GCM.AES` (the block cipher: key schedule, cipher
  rounds, and their constant-time counterparts).  Verified, in the
  gate.** Four changes: the local fuel-1 copies of the multiplier
  lemmas are gone, the proofs call `S.gmul_2` and `S.gmul_3`;
  `to_seq_add_round_key` passes the per-byte lemma partially applied
  (`(add_round_key_ct_byte_at ks round)`, whose leading arguments do
  not match the helper's expected shape);
  `byte_k_be` needs one more fact for the low half of the word
  (`F.byte_k_logor (UInt32.shift_left b2 8ul) b3 r`); and the
  round-loop proof `cipher_rounds_ct_to_seq` names its two step
  equations with `assert` before recursing.  Cold, exposed
  configuration, 2026-12-11 05:32-05:39: exit 0 in 417 s, "Verified
  module: Impl.AES256GCM.AES", 79 queries, none failed.  Top-level
  results: `aes256_encrypt_block_ct key pt == S.aes_encrypt key pt`
  for every key and plaintext, the key schedule, and the byte-sequence
  form.
  **Proof-engineering finding.** As one query the round-loop lemma
  needs 724.6 s and 209 of 400 rlimit units (762.8 s on the day
  before): a recursion unfolded eight times at fuel 2 in one query.
  With the two step equations as cut points the same lemma takes 26.0 s
  (17.3 units); the induction hypothesis and the round lemma then close
  the goal by congruence.  Slowest remaining queries of the module:
  `shift_rows_ct_byte` 100.2 s (71.0 of 400 units, a sixteen-case
  enumeration), `mix_columns_index` 71.9 s (50.6), `byte_at_of_seq`
  40.6 s (40.2).
  **`Impl.AES256GCM.CT`.  Verified, in the gate.** Its signature
  compared `UInt64.v` (an integer) with `uL` literals (Error 54 at line
  81); the values are now compared with integers and the lemma calls
  `U.pow2_values 64`.  Cold, default configuration: 30 s, "Verified
  module: Impl.AES256GCM.CT".

  **Gate wiring.** `UmbraVox.Tools.FStarVerify` lists the three
  implementation modules in `verifiedImplModules` (38 modules are
  discovered) and the block cipher in `seqExposingModules` beside the
  KAT, and passes `--query_stats`, so that every module log carries one
  Query-stats line per goal (queries proved, rlimit used).  In the VM
  on 2026-12-11: `cabal build all --enable-tests` exit 0 in 74 s with
  zero compiler warnings (warm build cache; the library module, the
  test module and the runner were recompiled); `tools-fstar-verify`
  40/40, with two new assertions (of the verified implementation
  modules only the block cipher is exposed; the exposing flags are
  built for every listed module).  The enclosing `core-tools` group is
  red for the known reason unrelated to this change: its `fuzz` suite
  aborts on this host with "AES-256-GCM: AES-NI not available on this
  CPU" (149 PASS lines, 1 FAIL).
  **The real gate on the five modules (2026-12-11 05:58-06:10, bounded
  observation).** `cabal run fstar-verify -- Spec.AES256
  Spec.AES256KAT Impl.AES256GCM.Sbox Impl.AES256GCM.AES
  Impl.AES256GCM.CT` after deleting the five checked files from
  `_cache` and `_output` (the listing made before the run shows all
  ten absent): `[PASS]` for all five, exit 0, 712 s in total, about
  73 s for `Spec.AES256`, 90 s for the KAT, 142 s for the S-box, 377 s
  for the block cipher and 30 s for `CT` (from the file time stamps).
  Each module log ends "Verified module: <name>" (the two exposed ones
  first "Verified module: FStar.Seq.Base"); 62, 24, 23, 79 and 7
  queries, none failed.  After the run the default configuration has
  written `Spec.AES256`, `Impl.AES256GCM.Sbox` and
  `Impl.AES256GCM.CT` to `_cache`, and nothing exists for the two
  exposed modules, as M40.75 describes.  This is not a complete run:
  the other 33 discovered modules were not run in it, and a complete
  green `./uv verify` is not claimed.
  **`Spec.GaloisField` (finding and fix; verified, not yet in a
  commit).** Its cold failure (M40.75: line 473, "incomplete
  quantifiers") was a false goal, not a hard one.  The private helper
  `mod_add_zero` of the proof of `v_be_bytes_to_uint64` took the
  modulus as its third argument while every caller passed an exponent
  (48, 16, 32): the callers asked for multiples of 48, 16 and 32, which
  the byte parts are not.  The argument is now the exponent, as in
  `mod_mul_pow2` beside it.  Cold with the gate flags in a separate
  cache directory, 2026-12-11 05:55: 44 s, "Verified module:
  Spec.GaloisField", 30 queries; `v_be_bytes_to_uint64` 1.0 s.  The
  fix is committed with `Impl.AES256GCM.GF128`, which depends on it.
  **Done in M40.77:** both committed, and both verified again cold in
  the real gate run of that milestone.
  **Where the unverified work is.**
  `Impl.AES256GCM.SpecAux` and the `Spec.GCM` edit of line 955 remain
  unverified drafts (branch `wip/t09-unverified`; their working copies
  are not committed).  `Impl.AES256GCM.GF128` (committed unverified in
  `8ec95e18`) is unchanged.  **Verified in M40.77.**
  **Integrated in M40.78.** Both drafts are merged into `main`, still
  unverified, and the branch is deleted.
  **Not verified / open:**
  `Impl.AES256GCM.GF128` (its first cold run, on the newly verified
  dependencies, is not finished at the time of this entry;
  **verified in M40.77**);
  `Spec.GCM` (`append_mod_lemma`: Z3 does not close the sum of two
  multiples of a symbolic [n] from the two hypotheses alone, and
  everything after that lemma has never been verified;
  **the whole file was diagnosed in M40.77**);
  `SpecAux`; a complete `./uv verify` run with 38 modules
  (`Spec.ChaCha20`, `Spec.ChaChaPoly`, `Spec.Ed25519`,
  `Spec.Ed25519Extended` fail; `Spec.GCM` stalls); the rest of T09
  (`Impl.AES256GCM.Low`, KaRaMeL extraction into `csrc/extracted/`,
  the FFI switch away from Vale/EverCrypt, CAVP/Wycheproof KATs,
  differential and negative tests, the ISA-baseline and
  constant-time gates on the extracted C, cache-poisoning control in
  `Tools.FStarVerify`: the runner trusts F*'s exit code and does not
  itself look for "Verified module"); publication of `seed-2026.12.05`
  (owner's `GH_TOKEN`); MVP-11 review, which an AI cannot perform.
  Nothing verified here is extracted or linked: the runtime AES-GCM
  path is unchanged.

- **Finding and fix (M40.77, the constant-time GF(2^128) multiplier did
  not verify because one proof query carried the bit arithmetic and the
  induction together; the gate now verifies the multiplier, and the
  Galois-field specification is committed):** owner instruction of
  2026-12-11 ("continue"), following M40.76.  All F* runs were made in
  the dev VM (F* 2026.03.24, z3 4.13.3), the evidence rule of M40.75
  applied (checked file absent from `_cache` and `_output` before the
  run, "Verified module" printed, Query-stats lines present).
  **Finding.** `Impl.AES256GCM.GF128` relates its masked loop to
  `Spec.GaloisField.gf_mul_loop` by induction on the index.  Its first
  cold run, on the newly verified dependencies and with its own
  options (`--z3rlimit 2000 --fuel 8 --ifuel 8`), proved three of its
  seven goals (the slowest, `xbit_mask_test`, in 17.0 s) and then
  spent the rest of the 2400 s bound on the induction lemma: exit 124,
  no result (M40.76, 05:55-06:35).  A copy of the induction step as one
  query, at fuel 2 and a limit of 100 units, was canceled three times
  (130 s, 152 s, 170 s; F* split the query after each failure) and
  ended in failed assertions.  Copies with `--warn_error +19` separated
  the parts.  At fuel 1 the mask lemma `xbit_mask_test` fails; at fuel
  2 it takes 8 s.  The masked XOR step and the induction are cheap when
  stated alone (41 ms and 0.3-0.7 s).  The masked shift step stalled
  for a reason of its own: the proof offered `and_mask64` of
  `Impl.AES256GCM.CT`, whose mask is the second argument of the
  conjunction, while `gf_shift_right_ct` writes both of its selections
  with the mask first ("canceled" after 63.9 s at 60 units).  With
  `and_mask64'` (mask first) for both selections and two explicit case
  splits the lemma closes in 45 ms.
  **Fix.** The step of the induction is three lemmas, each stated in
  the shape the loop uses: `xbit_mask_test` (the mask is set exactly
  when the specification tests the bit; unchanged), `zstep_eq` (the
  masked XOR is the specification's conditional XOR) and `shift_ct_eq`
  (the masked shift is the specification's shift with its reduction).
  `gf_mul_ct_loop_eq` calls the three, names the two resulting
  equations with `assert`, and applies the induction hypothesis.  The
  module imports `Spec.UIntFacts`; its options are `--z3rlimit 60
  --fuel 2 --ifuel 1`.  The code (`xbit_mask`, `gf_shift_right_ct`,
  `gf_mul_ct_loop`, `gf_mul_ct`) is unchanged.
  **Verified, in the gate.** A renamed diagnostic copy verified first
  with no warning (06:50: 19.6 s including the dependencies, which the
  isolated cache directory re-verified; 7 queries, none failed).  The
  real file under its own name, with the gate's default flags, cold in
  the same isolated cache (06:54: checked file absent from `_cache`
  and `_output` before the run): exit 0 in 19 s, "Verified module:
  Impl.AES256GCM.GF128", 7 queries, none failed; slowest
  `xbit_mask_test` 8.1 s (9.0 of 60 rlimit units), then
  `gf_mul_ct_loop_eq` 0.5 s (0.6).  Top-level result, for every pair
  of elements: `gf_mul_ct x y == Spec.GaloisField.gf_mul x y`.
  **`Spec.GaloisField` (committed).** The fix of M40.76 (the exponent
  argument of a private helper lemma) is committed with the module
  that depends on it.  Cold in the real gate run below: 18.9 s,
  "Verified module: Spec.GaloisField", 30 queries, none failed;
  slowest `gf_test_bit_xor` 11.4 s (12.9 of 400 units).
  **Gate wiring.** `UmbraVox.Tools.FStarVerify` lists four
  implementation modules in `verifiedImplModules`; 39 modules are
  discovered.  The multiplier needs neither the `FStar.Seq`-exposing
  flags nor a timeout or rlimit override.  In the VM on 2026-12-11
  (06:56-06:59), with the three changed files copied in (SHA-256 of
  the copies equal to the working-tree files): `cabal build all
  --enable-tests` exit 0 in 40 s, zero compiler warnings;
  `tools-fstar-verify` 40/40 (the expected module list has 39
  entries); the enclosing `core-tools` group red for the known reason
  unrelated to this change (its `fuzz` suite aborts: "AES-256-GCM:
  AES-NI not available on this CPU"; 149 PASS lines, 1 FAIL).
  `./uv check` after the VM job (07:21-07:25): lint, format, license,
  ISA baseline, generated headers and generated drift pass; the
  aggregate exits 1 for the known reasons only.  The complexity gate
  reports the four deferred functions of M40.64 (`ratchetDecrypt` 14,
  `signalRatchetDecrypt` 12, `decodeInvitation` 14,
  `CryptoGen.cConstants` 9); the assurance matrix is stale and no SBOM
  exists.
  **The real gate on the three modules (2026-12-11 07:17-07:18).**
  `cabal run fstar-verify -- Spec.GaloisField Impl.AES256GCM.CT
  Impl.AES256GCM.GF128` on the committed files (SHA-256 of the copies
  in the VM equal to the working-tree files), after deleting the
  checked files from `_cache` and `_output` (the listing made before
  the run shows all six absent): `[PASS]` for all three, exit 0, 58 s
  in total; 18.9 s, 28.0 s and 10.1 s in the module logs; 30, 7 and 7
  queries, none failed.  After the run the checked files of all three
  exist in `_cache`.  An earlier run of the same three modules
  (06:58-06:59), before a comment in `Spec.GaloisField` was
  reworded, gave the same result.  This is not a complete run: the
  other 36 discovered modules were not run in it, and a complete
  green `./uv verify` is not claimed.
  **What this does not show.** (1) No known-answer test has run
  through the multiplier in F*: the field product of
  `Spec.GaloisField` has no test vectors of its own, and the GCM
  known-answer tests of `Spec.GCM.fst` that exercise it are
  unverified.  The theorem refines one function by another.  (2) The
  constant-time property is by construction (masks; no branch and no
  memory access that depends on secret data) and is not a theorem of
  the file.  (3) Nothing verified here is extracted or linked: the
  runtime AES-GCM path is unchanged.
  **`Spec.GCM` (diagnosis only; the edit stays unverified and
  uncommitted).** Three repairs were made in the working copy: the
  explicit modulo lemma of M40.75 (`append_mod_lemma`); the type of
  the fold function in `split_blocks_total_length` (the inferred
  result type of the lambda is `int`, not `nat`); and the termination
  of the lemma that recurses on a slice bound by a `let` (a call of
  `Seq.lemma_len_slice` before the recursive call; in this release
  `Seq.slice_length` is a different lemma, `slice s 0 (length s) ==
  s`).  A renamed copy of the file, cut before its known-answer tests,
  with every rlimit lowered to 20 and `--warn_error +19`, was then
  processed in one run of 440 s (188 queries), which lists every
  failing goal up to line 1290: `gctr_process_lengths`,
  `split_blocks_length_det`, `split_blocks_structure`,
  `split_blocks_concat_roundtrip`, `gctr_process_preserves_structure`,
  `gctr_involutive`, `logor_zero_iff` and `logxor_zero_iff` (their
  comments rely on an SMT bit-vector theory that this toolchain does
  not have for machine integers), the length argument of
  `gcm_decrypt` in `gcm_roundtrip` and `gcm_tag_integrity` (the bound
  `Seq.length ct * 8 < pow2 64` is not carried), and `bs_to_gf_xor`.
  `append_mod_lemma` and `ghash_loop_linear` closed only after F*
  split their queries at that limit; lowering the limit changes what
  Z3 proves (at rlimit 300 `append_mod_lemma` closes unsplit in 15
  ms, at rlimit 20 it is canceled after 8 s).  The known-answer tests
  (lines 1292-1419) were not reached.  Nothing of `Spec.GCM` is
  verified.  **Repaired and verified in M40.79.**
  **Where the unverified work is.** `Spec.GCM` and
  `Impl.AES256GCM.SpecAux` remain unverified drafts; their working
  copies are not committed, and the branch `wip/t09-unverified` holds
  older copies of both.
  **Integrated in M40.78.** Both drafts are committed on `main` by the
  merge `75564501`, still unverified: `./uv verify` runs `Spec.GCM`
  and it fails; `SpecAux` is not run by the gate.  The branch is
  deleted.
  **Not verified / open:**
  `Spec.GCM` (the list above, then its known-answer tests; repaired
  and verified in M40.79);
  `SpecAux`; known-answer tests of the field product and of GHASH in
  F*; a complete `./uv verify` run with 39 modules (`Spec.ChaCha20`,
  `Spec.ChaChaPoly`, `Spec.Ed25519`, `Spec.Ed25519Extended` fail;
  `Spec.GCM` is unverified); the rest of T09 (`Impl.AES256GCM.Low`,
  KaRaMeL extraction into `csrc/extracted/`, the FFI switch away from
  Vale/EverCrypt, CAVP/Wycheproof KATs, differential and negative
  tests, the ISA-baseline and constant-time gates on the extracted C,
  cache-poisoning control in `Tools.FStarVerify`: the runner trusts
  F*'s exit code and does not itself look for "Verified module");
  publication of `seed-2026.12.05` (owner's `GH_TOKEN`); MVP-11 review,
  which an AI cannot perform.

- **Finding and fix (M40.78, the unverified T09 drafts lived on a side
  branch and superseded scratch trees had accumulated; the drafts are
  now on `main`, labelled unverified, the obsolete trees are deleted,
  and the builder seed is still not published):** owner instruction of
  2026-12-11 ("integrate all WIP and delete old trees and files if no
  longer needed. Commit, push and continue"; "run the seed command").
  **Seed: not published.** `./uv vm seed-publish seed-2026.12.05` was
  run (13:57 UTC) and refused before any network action: exit 2,
  "GH_TOKEN is not set (a token with contents:write on the
  repository)".  No `GH_TOKEN` or `GITHUB_TOKEN` is set in the agent's
  shell or in a login shell, and this machine has no `gh`
  configuration and no git credential store.  Nothing was uploaded.
  `builderVersionDefault` stays `v0.5.0`, so a fresh checkout still
  downloads the old seed.  The packed seed is unchanged
  (`build/release/umbravox-builder.img.gz`, 553,775,117 bytes, sidecar
  SHA-256 `bdb114e8…2b2a`).  **Needs the owner:** in a terminal on
  this machine run `GH_TOKEN=<token with contents:write> ./uv vm
  seed-publish seed-2026.12.05` (the token is not to be pasted into a
  chat); `builderVersionDefault` is then set to `seed-2026.12.05` and
  verified through `./uv`.
  **Integration.** `main` was `bf30c4ba` (M40.77) and the branch
  `wip/t09-unverified` was `216cde19` (two commits, `4a0402cb` and
  `216cde19`, over an older `main`).  Merge commit `75564501` (parents
  `bf30c4ba` and `216cde19`) changes exactly two files against M40.77:
  `Spec.GCM.fst` (+23/-8 lines: the `constant_eq_correct` proof, the
  typed fold function of `split_blocks_total_length`, six
  `Seq.lemma_len_slice` calls in four lemmas; SHA-256 `606fa1cd…19a8`)
  and `Impl.AES256GCM.SpecAux.fst` (one line: `Ghost let rec
  gctr_from` became `let rec gctr_from`).  The branch's older copies
  of `Impl.AES256GCM.AES`, `CT`, `GF128`, `Spec.AES256`,
  `Spec.AES256KAT`, `Spec.GaloisField` and the F* README were not
  taken; these files are byte-identical to M40.77.  The commit subject
  says NOT VERIFIED.  The branch is deleted locally and on `origin`;
  its two commits stay reachable through the merge commit.
  **What the merge does and does not verify.** Nothing new is
  verified.  `Spec.GCM` is a discovered module, so `./uv verify` runs
  it and it does not verify (the failing goals are those listed in
  M40.77); it was already red before the merge (verified since
  M40.79).  `SpecAux` is not in
  `verifiedImplModules` and is not run.  Nothing here is extracted or
  linked, and the runtime AES-GCM path is unchanged.  From here on a
  change to `Spec.GCM` is committed only when it verifies cold under
  the evidence rule of M40.75.
  **`./uv check` at `75564501`** (exit 1, 13:54 UTC; tracked files
  equal to HEAD): lint, format, license, ISA baseline, generated
  headers and generated drift pass; red for the known reasons only —
  the complexity gate reports the four deferred functions of M40.64
  (`ratchetDecrypt` 14, `signalRatchetDecrypt` 12, `decodeInvitation`
  14, `CryptoGen.cConstants` 9), the assurance matrix is stale and no
  SBOM exists.
  **Deleted** (ignored paths only; no tracked file, VM image, cache or
  `build/release/` entry was touched).  `build/tmp` went from 353 MB
  to 17 MB.  (1) `build/tmp/mvp-snapshot`, 248 MB in 16,812 files: a
  working-tree copy of 2026-12-04 04:03.  Before deletion every file
  was hashed and compared with git: 16,612 are byte-identical to
  commit `3a95edf3`; of the other 200, 194 equal commit `396778f6`
  and 6 are earlier committed versions of T09 F* files, and the blob
  object of each of the 200 is reachable from a ref.  The snapshot
  lacked the 29 symlinks of that commit and its tarball;
  `build/tmp/mvp-snapshot.tgz` is byte-identical to the tarball blob at
  `3a95edf3`.  (2) In `build/tmp`, 28 directories and 280 loose files:
  the job outputs `run8`–`run21` and their `-out` directories of
  2026-12-05 and 2026-12-06 (three early diagnostic files in
  `run18-out` are of 2026-12-11), `pm2`, `pmA`, `uf`, `nixpkgs`, job
  logs, one-off editing scripts, F* source listings, upstream probes,
  and eleven one-off editing scripts of 2026-12-11.  (3) Sixteen logs
  of the 2026-12-04 bring-up at the top of `build/` (`uv-*.log`,
  `vm-image-build*.log`, `img2.log`, `img3.log`), among them the logs
  of the host OOM that M40.73 records.  (4) 161 obsolete files in
  `.t09-scratch/` (F* probe files and job scripts of 2026-12-04 to
  2026-12-06, the fix scripts 1–3, the sources of the entries
  M40.75–M40.77).
  **Kept.** `build/tmp/j19-out` to `j23-out` (outputs of the VM jobs
  of 2026-12-11: the evidence of M40.76 and M40.77 and the ulib
  listings), `build/tmp/fstar-src` (F* sources used for normalizer and
  encoding diagnosis), the FIPS 197 and SP 800-38A reference texts,
  the logs of 2026-12-11 and the pre-repair copies of the two draft
  files; in `.t09-scratch/` the F* driver, the probe generator and
  the blocks of the next `Spec.GCM` repair, none of which has been
  run.
  **One slip.** A sorted file list of the snapshot was written to
  `/tmp` by mistake at 13:59 UTC and removed at once; nothing else was
  written outside the project directory.
  **Not verified / open:** as in M40.77 — `Spec.GCM` (the next repair,
  fix batch 4, is written in part and untested), `SpecAux`, the rest
  of T09; publication of `seed-2026.12.05` (owner's `GH_TOKEN`);
  MVP-11 review, which an AI cannot perform.
  **M40.79:** `Spec.GCM` is repaired and verified.
- **Crypto (M40.87, T09 is in the binary: the runtime AES-256-GCM is
  UmbraVOX's own, the Low* implementation extracted with KaRaMeL and
  linked; the third-party EverCrypt/Vale AES-NI path is removed):** same
  owner instruction as M40.86.  **The change.**  (1) Extraction:
  `scripts/fstar-extract.sh` extracts the bundle `Impl.AES256GCM.Api`
  with KaRaMeL in the dev VM into `csrc/extracted/`
  (`Impl_AES256GCM_Api.c` and `.h`, internal headers, `MANIFEST.txt`
  with the SHA-256 of every source and of the options) and copies the
  22 krmllib files into `csrc/krml/` (Apache-2.0 / MIT, both license
  texts vendored).  Options: `-bundle`, `-ftail-calls` (the thirteen
  `while` loops of the Low* code are loops in C).  The script verifies
  nothing (F* `--lax`); `./uv check extracted-drift` is a new gate
  (`tools/cmd/umbravox-vm/cmd_check.go`) that runs `--check` in the dev
  VM and fails on any difference.  (2) Runtime path:
  `UmbraVox.cabal` compiles the extracted C, the hand-written adapter
  `csrc/extracted/aesgcm.c` (the ABI of
  `UmbraVox.Crypto.Generated.FFI.GCM` unchanged; scratch wiped) and four
  krmllib runtime sources.  Removed: `csrc/hacl/EverCrypt_AEAD.c` and
  `.h`, `Vale.c`, `aesgcm-x86_64-linux.S`,
  `aesgcm-x86_64-darwin.S`, `bridge_aesgcm.c`,
  `internal/EverCrypt_AEAD.h` and `csrc/hacl/krml/`; the `-maes` and
  `-mpclmul` cc-options are gone.  EverCrypt's AutoConfig2, the cpuid
  object and `internal/Vale.h` stay for the ChaCha20-Poly1305 dispatch.
  (3) Tests: `Test.Crypto.Extracted.GCM` (suite `extracted-gcm`, in
  `core` and `core-crypto`); `Test.Crypto.Differential` and
  `Test.Crypto.Wycheproof` fail closed where they skipped.  (4) Gates:
  `scripts/check-isa-baseline.sh` rewritten for T09.  (5) Documents:
  `AGENTS.md`, `csrc/extracted/README.md`, `csrc/krml/README.md`,
  `csrc/hacl/README.md` and `VENDORING.md`,
  `contrib/oracles/THIRD_PARTY_LICENSES.md`, `doc/LICENSING.md`,
  `doc/VERIFIED-C.md`, `doc/BUILD-PATHS.md`, `doc/CRYPTO-EXTRACTION.md`,
  the F* `README.md`, the assurance matrix, the threat model and the
  developer preview.  `test/vectors/SHA256SUMS`: the entry of
  `wycheproof/x25519_test.json` was stale since commit `59ff82b8`
  (the file changed, the hash not), which kept `vector-integrity` red;
  fixed here.
  **Gate evidence (the real runner, in the dev VM).**  A cold run of
  the nine implementation modules, 2026-12-13 02:06-03:27 UTC, the VM
  otherwise idle (load average 0.52 at the start), after emptying the
  workspace's `_cache` and `_output`: `cabal run fstar-verify --
  Impl.AES256GCM.Sbox Impl.AES256GCM.AES Impl.AES256GCM.CT
  Impl.AES256GCM.GF128 Impl.AES256GCM.SpecAux Impl.AES256GCM.Buf
  Impl.AES256GCM.Low Impl.AES256GCM.GCM Impl.AES256GCM.Api`.  Result:
  Total 9, Passed 8, Failed 1, exit 1, 4836 s.
  `Impl.AES256GCM.GCM`: 510 queries, 510 succeeded, 0 failed, 8
  split, 3723 s, largest rlimit used 279.2 (200 for the module, 600 for
  its top-level section), "All verification conditions discharged
  successfully"; SHA-256 `85f77d68…cab23`, 1648 lines, equal to the
  host's.  The seven modules below it: Sbox 23 queries, 173 s; AES 79
  queries, 423 s; CT 7, 40 s; GF128 7, 18 s; SpecAux 71, 49 s; Buf 22,
  70 s; Low 59, 239 s; none failed.  The slowest GCM queries: 969 s at
  rlimit 279.2, 457 s at 176.1, 417 s at 132.9, 358 s at 141.8, 350 s
  at 126.7.
  `Impl.AES256GCM.Api` failed in that run.  **Finding:** with the
  types of its two wrappers inferred, the solver did not prove the
  callee's preconditions at the call site (`Error 19` at
  `Impl.AES256GCM.Api.fst(19,21-19,39)`, "unknown because (incomplete
  quantifiers)", the first of them `live h key`; 6.7 s at rlimit 8.7 of
  2000; every fuel setting tried).  **Fix:** the two wrappers carry
  the signatures of their callees verbatim; a later change to a callee
  that is not copied there fails there.  Rerun of that module by the
  same runner at 03:34-03:35 UTC, the dependencies loaded from the
  checked files of the cold run (F* checks their hashes): 2 queries, 2
  succeeded, 0 failed (6.1 s at rlimit 6.7, 5.1 s at 5.7; the limit is
  2000), 65 s, exit 0; SHA-256 `d76701b9…08d27`, 229 lines, equal to
  the host's.  A single cold run of all nine modules with this file as
  it is has not been made.  Unit suite `tools-fstar-verify`: 42/42 (the
  new assertion is the bound of `Impl.AES256GCM.GCM`).
  **A first cold run of the day failed, and why.**  00:39-01:59 UTC,
  the same nine modules, 4825 s: seven passed; `Impl.AES256GCM.GCM`
  ended at the runner's one-hour default bound with 509 of 510 queries
  succeeded and none failed (`[TIMEOUT]`, not verified), and the
  module after it failed for the reason above.  The cause of the
  overrun was the agent's own doing: other jobs ran in the two-vCPU VM
  during that gate run (the heaviest query took 995 s against 858 s at
  M40.86).  **Finding:** M40.86's cold time, 3476 s, was 3.5% under the
  default bound.  **Fix:** `moduleTimeouts` carries
  `Impl.AES256GCM.GCM` at 7200 s; an overrun is still `[TIMEOUT]` and
  still counted as a failure.  Nothing else runs in the VM during a
  cold gate run.
  **Extraction evidence.**  Three extractions of the same sources in
  the dev VM were byte-identical (2026-12-13); after the signatures of
  `Impl.AES256GCM.Api.fst` were stated only `MANIFEST.txt` changed, by
  that file's hash.  A tamper test (a changed byte of the generated C,
  a changed manifest, an extra file among the extracted C, a changed
  krmllib header) was reported as four faults, exit 1.  `--check` in a
  clean tree: exit 0 in 57-73 s, also after the sync of the final tree
  (03:39 UTC).  SHA-256: `Impl_AES256GCM_Api.c` `9af40928…16d2`,
  `Impl_AES256GCM_Api.h` `0a00dff4…2770`, `MANIFEST.txt`
  `7738963b…85e9`; KaRaMeL binary `655a9655…faad`, F* binary
  `84928fe4…bd94`.
  **Tests on this host (dev VM, each suite its own run).**
  `extracted-gcm` PASS: NIST SP 800-38D 9/9 (two vectors and one
  negative vector); NIST CAVP encrypt 376/376 (375 records) and decrypt
  377/377 (375 records, the 191 with an invalid tag rejected); negative
  tests 151/151 (every flipped byte of tag, ciphertext, AAD, key and
  nonce, a truncated and an extended message, a 15- and a 17-byte tag);
  three-way differential 351/351 over 117 length classes (extracted C,
  Haskell implementation, round trips); 256 KiB message 4/4;
  throughput printed, not asserted: 0.09 MB/s to encrypt, 0.10 MB/s to
  decrypt.  `double-ratchet`, `ratchet-persist`, `security`,
  `differential`, `wycheproof`, `core-crypto`: PASS (one pre-existing
  SKIP in `core-crypto`: the NIST ML-KEM known-answer file is missing).
  **The group-run failures outside the AES-GCM path, each suite alone
  in an idle VM (04:32-04:36 UTC; first the same test binary, then the
  final files of this entry).**  `dht-transport`: PASS twice (43 PASS
  lines, 7 s and 6 s) and 6/6 in the wrapper's group run (below).  It
  failed in the group run of the long-lived session VM only (3/6); the
  cause is not known and no bisect was run.  This entry changes
  no source and no test under `Network/` or `TUI/` (`git diff --stat
  d4147103..HEAD` on those four directories is empty).  `tui-actions`
  alone: 13 PASS, 1 FAIL, the same line every time:
  `export/import utf8 status` expects the path as typed, and since
  M40.2 the import status names the canonical path
  (`resolveContainedPath`): `Imported 2 msgs from
  /work/umbravox/build/test-export-utf8.enc`.  Export, import and the
  restored history pass.  That assertion had never run up to its
  comparison on this host (the export needs AES-GCM and aborted on the
  AES-NI check), so a stale expectation was hidden behind the cascade.
  Fixed in the test, which now expects `canonicalizePath` of the path,
  the call the code makes; `tui-actions` then passes (14 PASS, 10 s).
  `tui-paths` was not run alone under this entry: M40.86 already
  recorded its failures as not from its change and open.
  **The default `required` group in one process** (dev VM session,
  03:53-04:31 UTC; the command of `./uv test` on the tree of this
  entry with the test module before its two warning fixes; stopped by a
  2300 s limit): 133 of the 149 suites ran; 3367 PASS lines, 19 FAIL
  lines, 2 SKIP lines; no `AES-NI not available` line and no aborted
  suite (M40.86: 40 such FAIL lines among 137 suites).  Sixteen suites
  from `app-startup` on did not run.  Every suite that ran and was red
  only by the AES-GCM cascade is green, among them `double-ratchet`,
  `ratchet-persist`, `security`, `fuzz`, `integration`, `export`,
  `chat-session`, `pq-wrapper`, `sender-keys`, `sender-keys-edge`,
  `signal-compat`, `signal-wire-compat`, `identity-startup`,
  `identity-store`, `group-session`, `regression`, `regression-m7`,
  `regression-m8`, `regression-net`, `audit-boundary`,
  `audit-adversarial-proto`, `audit-ct`, `audit-key-lifecycle`.  The
  19 FAIL lines: nine in `dht-transport` (3/6), eight in `tui-paths`
  (the seven toolbar tests and `menu down clamps at 3`, both recorded
  under M40.86; `message send with no DB safe` passes now), one in
  `tui-actions`, and `unicode` at the 600 s bound.  The two SKIPs are
  the known ones (`microsocks` is not installed; the NIST ML-KEM
  known-answer file is missing).
  **The wrappers on the final tree (host `./uv`, 2026-12-13).**
  `./uv build` (04:37-04:41 UTC): exit 0.  It was an up-to-date build:
  the persistent build cache already held every object of this tree
  from the session above, so no compiler line was printed; the compile
  of this tree is the `cabal build all` of the session (exit 0).
  `./uv check` (04:43-04:50 UTC, exit 1): lint, format, license, ISA
  baseline, generated headers (19 files), generated-artifact drift and
  the new extracted drift pass.  Red: complexity (376 files; exactly
  the four deferred functions of M40.64, and the new test module adds
  none), the assurance matrix (stale by commit date only: its revision
  was not yet committed when the check ran) and the SBOM (not
  generated, as before).  `./uv test` (04:52-05:19 UTC, exit 1): the
  default `required` group ran to its end inside the wrapper's
  45-minute limit (the M40.86 run was cut in its 137th suite): 149
  suites, 3801 PASS
  lines, 10 FAIL lines, 2 SKIP lines, no `AES-NI not available` line.
  Eight FAIL lines are the known ones in `tui-paths`; `unicode` ends
  at the 600 s bound; the tenth is new to the record: `app-startup`,
  `process boot restart preserves fingerprint`.  `dht-transport` passes
  here (6/6) and `tui-actions` passes (14 PASS) with its expectation
  corrected.
  **The `app-startup` failure: not from this entry, open.**  The suite
  alone in a fresh VM fails the same line (69 PASS, 1 FAIL).  It is
  the first suite of the `recovery` group: no per-suite matrix ran it,
  and both earlier group runs were cut just before it (M40.86, and the
  session above).  This entry changes nothing under `App/`, `Storage/`
  or `test/Test/App`.  The cause by reading: the child process takes
  its identity from `initializeLocalIdentity`, which since M17
  (2026-05-14, ephemeral by default) reads and writes the storage
  handle's in-memory reference, so every new process gets a new random
  identity; the test dates from 2026-05-05, when the default identity
  was a KeyStore file.  At `main` on this host the same child would
  also have failed the restore assertions (AES-NI).  Open: decide
  whether the development profile must keep the default identity across
  process restarts (a product defect; the strict MVP profile uses the
  encrypted identity store) or the test is stale, then fix one of them.
  Not re-run at `main`: the attribution rests on the reading and the
  empty diff.
  **Findings in the new tests, fixed before any result was taken.**
  (a) The tally of the new suite printed a failure and did not count
  it: the first run printed `FAIL: aes256gcm-nist.json holds at least 2
  vectors` under `5/5 passed` and returned true.  The printed failure
  was real: the JSON reader stopped after the first object of the
  array.  Both are fixed (every failure counts; a comma between two
  objects is skipped); the suite then reads both vectors.  (b) Two
  overloaded string literals were ambiguous under the package's
  `OverloadedStrings` (compile error).  (c) Found by review before the
  first compile: a missing `writeIORef` import, the bare `FAIL` line of
  the CAVP decrypt file, the last record of a file without a trailing
  blank line, four lines over 120 characters, the module missing from
  the cabal test suite.
  **Findings in the ISA gate, fixed on the first run against the new
  build.**  (a) A persistent build directory keeps the objects of
  removed sources: the four objects of the removed AES-NI
  implementation, dated 2026-12-04, were still under `build/csrc/hacl`
  and the gate took them for the build.  They are in no binary
  (`nm` of the executables: no symbol of the removed implementation)
  and GHC links only the objects of the c-sources listed in the cabal
  file.  The gate now reports such objects as leftovers, leaves them
  out of every scan, and checks the linked executables instead: no
  executable may hold a symbol of the removed implementation, and each
  that holds AES-256-GCM must define each of its five symbols exactly
  once.  `vm-init` does not remove leftovers; `./uv clean` does
  (follow-up: remove them when the cabal stanzas change).  (b) The
  gate named the link probe `umbravox_aes256gcm_link_probe`; the
  adapter defines `umbravox_aesgcm_link_probe`.  (c) A `sed`
  expression broke on the `./` of its own replacement text.
  **Finding on the extracted code.**  The functions that KaRaMeL
  bundled under the API are not all C `static`: the leaf helpers are,
  and the fourteen loop functions made from tail calls have external
  linkage under the prefix `Impl_AES256GCM_Api_` (global symbols of
  the binary).  The header declares the two wrappers only and the
  adapter calls nothing else.  The text that called the bundled code
  "private (static)" is corrected in the F* README and in
  `csrc/extracted/README.md`; the comment of `Impl.AES256GCM.Api.fst`
  still says so and is corrected with its next change (a comment
  change now would cost a 62-minute cold run for nothing else).
  **Stated plainly: what the proofs do not cover.**  Constant time of
  the C is by construction of the Low* code (every branch is on a
  public value, the S-box is computed by inversion with branch-free
  squaring and masked selection, the tag comparison is `ct_eq_buf`), a
  reviewed property and not a theorem; no C-level constant-time gate
  exists.  The 25 listed "not Low*" declarations use `Prims.int`
  indices, so krmllib's `int32` runtime is in the trusted computing
  base.  The extraction, the C compiler and the adapter are not
  verified.  The code was built and tested on Linux x86-64 only (on
  macOS there is no cpuid object and ChaCha20-Poly1305 takes its scalar
  path; not compiled there).  Throughput is about 0.10 MB/s in the
  build VM.
  **Not done in M40.87:** the other eleven primitives; the performance
  work order (single code path); the Low* index cleanup that empties
  the "not Low*" list; a single cold gate run of all nine modules with
  the final `Impl.AES256GCM.Api.fst`; a C-level constant-time gate; the
  cache-poisoning control in `Tools.FstarVerify`; `./uv verify` over
  all 45 modules (the four red specifications are unchanged); removal
  of leftover C objects by `vm-init`; the independent review (MVP-11).
- **Proof (M40.86, the buffer-level GCM of the portable AES-256-GCM,
  `Impl.AES256GCM.GCM`, is complete: the hash subkey, the tag, the
  constant-time tag comparison and the top-level authenticated
  encryption and decryption are added, each stated in terms of
  `Spec.GCM`, and the whole module is verified by the real gate runner
  cold on the second cold run):** same owner instruction as M40.82.
  **The module.** Grown from 836 to 1642 lines, SHA-256
  `08eccdb5…feada`.  Added: `gcm_hash_subkey_buf` (H = E_K(0^128),
  equal to `Spec.GCM.gcm_hash_subkey`), `gcm_s_buf` (GHASH over the
  associated data and the ciphertext with the zero padding and the
  length block), `gcm_finish_buf` (the tag from that value and the
  mask E_K(J0)), `gcm_tag_buf` (the three together, equal to
  `Spec.GCM.gcm_tag`), `ct_eq_buf` (the specification's comparison
  accumulator `Spec.GCM.constant_eq_go` over two blocks; it reads and
  writes nothing), `aes256_gcm_encrypt` (equal to
  `Spec.GCM.gcm_encrypt`) and `aes256_gcm_decrypt` (equal to
  `Spec.GCM.gcm_decrypt`: the counter-mode step is always carried out
  and the plaintext is zeroed when the tag is not the right one, and
  the postcondition says so).  The caller's buffers are pairwise
  disjoint; the key schedule, the hash subkey and four scratch blocks
  are written by the functions themselves.  Machine integers and
  buffers only in the code.
  **Findings.**  (1) `as_seq h b` has no length in its type, and Z3
  does not derive the length of a slice bounded by a machine-integer
  length when the bound involves `pow2`; the lemma `slice_len_bits`
  carries an SMT pattern, so the fact is rewritten wherever the length
  appears (proved with `FStar.UInt.pow2_values` and
  `Seq.lemma_len_slice`).  (2) A lemma about writes (`L.put_all`) must
  be instantiated with the sequence of the state *before* the write;
  with the sequence after it the postcondition of `gcm_finish_buf` was
  unprovable.  (3) A buffer that a call does not touch is carried
  across the call with `modifies_buffer_elim`, which needs that buffer
  disjoint from the modifies set; three of those pairs were missing
  from the preconditions of `gcm_tag_buf` (`cb` against the round
  keys, the associated data and the ciphertext).  (4) Carrying a
  buffer across two calls names the union of both modifies sets: the
  round keys change between the key schedule and the tag, so the key,
  the nonce, the associated data and the message are carried across
  both with the round keys included.  (5) The equational step (GHASH
  of the three parts, XORed with the mask, is `Spec.GCM.gcm_tag`) is
  the pure lemma `tag_from_parts` over sequences, named with two
  `assert`s; before it the last goal of `gcm_tag_buf` was canceled at
  rlimit 200 after 602 s.  (6) Z3 does not settle the verification
  conditions of `gcm_tag_buf` and of the two top-level functions as
  one query, although each conjunct is cheap (the signature of
  `gcm_tag_buf`: canceled at rlimit 200 after 440 s, thirteen
  conjuncts of 0.3 s each); `--split_queries always` is pushed around
  `gcm_tag_buf` and around the top-level section.  (7) The comparison
  is not symmetric to the solver: the accumulator has to be taken in
  the order of `Spec.GCM.gcm_decrypt` (the tag received first, the
  recomputed tag second); the other order left the last goal of the
  decryption unproved (467 s at rlimit 200).  (8) With every body in
  place the last goal of the decryption, as one query, is over the
  limit: the first cold run of the complete module (16:01-17:06 UTC,
  1630 lines, SHA-256 `ba87a849…96552`, the limit 200 throughout)
  failed there, canceled at rlimit 200 after 577 s (Total 8, Passed 7,
  Failed 1, 3929 s), although the same goal had passed at rlimit 159.8
  in a probe with fewer definitions in context and passed in the
  retry of that run at 135.4.  Four `assert`s now name the steps of that goal (the recomputed tag
  in the specification's terms, the comparison, the specification's
  case on it, the plaintext slice); the solver keeps them in the same
  query as the goal (the function's query count is unchanged, 102), so
  what carries the goal is the limit: the top-level section is under
  `--z3rlimit 600`, and the goal passes at rlimit 279.2 (858 s).  The
  share of the asserts in that is not measured.
  **Gate evidence (the real runner, cold; the module under
  `--z3rlimit 200`, its top-level section under 600).** 17:23-18:36 UTC, in the
  dev VM: `cabal run fstar-verify -- Impl.AES256GCM.Sbox
  Impl.AES256GCM.AES Impl.AES256GCM.CT Impl.AES256GCM.GF128
  Impl.AES256GCM.SpecAux Impl.AES256GCM.Buf Impl.AES256GCM.Low
  Impl.AES256GCM.GCM`, after emptying the workspace's `_cache` and
  `_output` (no `.fst.checked` existed).  The SHA-256 of the module in
  the guest equalled the host's.  Result of the runner: Total 8,
  Passed 8, Failed 0, exit 0, 4363 s.  `Impl.AES256GCM.GCM`:
  510 queries, 510 succeeded, 0 failed, 8
  split, 3476.3 s, largest rlimit used 279.2 (the top-level
  section allows 600), "All verification conditions discharged
  successfully".  The seven earlier modules in the same run: Sbox 23 queries, 145 s; AES 79 queries, 381 s; CT 6 queries, 33 s; GF128 7 queries, 18 s; SpecAux 71 queries, 42 s; Buf 22 queries, 60 s; Low 59 queries, 205 s; none failed.
  **Stated plainly.** the heaviest queries pass near the module's
  limit: `aes256_gcm_decrypt` 858 s at rlimit 279.2, `gcm_s_buf` 463 s at rlimit 176.1, `aes256_gcm_encrypt` 330 s at rlimit 141.8, `aes256_gcm_decrypt` 337 s at rlimit 132.9 (`--z3rlimit 200`; the top-level section allows 600).  The last goal of the decryption is green because
  its section allows 600, not because it is cheap.  They are inside
  the gate's settings, but a slower solver or a different Z3 version
  can turn them red; they are the first thing to re-examine when the
  gate fails on this module.
  **Probe evidence before the gate** (a scratch module outside the
  workspace, the additions opened over the committed first part):
  the tag section verified alone; the top-level section verified with
  the bodies of the tag admitted (963 s; the last query of the
  decryption 341 s at rlimit 159.8 of 200); types-only passes of the
  complete module, one before each cold run, with every query admitted
  (65 s and 76 s).  The gate run is
  the only evidence for the complete module.
  **Unit suite.** `tools-fstar-verify`: 41/41 in the dev VM, `Test suite umbravox-test: PASS`.
  **Build and check on this tree.** `./uv build` at 18:37-18:39 UTC: wrapper and in-VM exit status 0, no compiler warning and no error line in the in-VM log. `./uv check` at 18:39-18:43 UTC, exit 1: lint, format, license, ISA baseline, generated headers, generated drift (no drift) and assurance passed; the Haskell complexity check failed for the same four functions as before (`signalRatchetDecrypt`, `ratchetDecrypt`, `decodeInvitation`, `CryptoGen.cConstants`), none of them in a file of this change; the missing SBOM is a warning.  Both ran again at 18:43-18:50 UTC on the same tree, with the same results.  Both trees had the module in place and not yet the documentation edits of this entry.
  **Not done in M40.86:** nothing of T09 is extracted or linked; the dev VM has no KaRaMeL, so the extraction has never run and no binary contains this code; the runtime AES-GCM path is unchanged; `./uv verify` and `./uv test` were not repeated (open as recorded under "Known open work"); MVP-11 review, which an AI cannot perform.
- **Infra (M40.85, the hash of the default builder seed is pinned in
  source, so a download is checked against this repository and not only
  against the sidecar the same release carries):** owner instruction of
  2026-12-12 ("isn't it more important that the binaries we distribute
  are reproducible"); the first step of that work, taken while the F*
  proofs of T09 continue in the VM.
  **The change.** `tools/cmd/umbravox-vm/cmd_image.go`: new constant
  `builderSHA256Default`, the SHA-256 of the `umbravox-builder.img.gz`
  asset of `builderVersionDefault` (`seed-2026.12.05`).  The download
  path (`ensureBuilderImage`) refuses the default seed when the
  sidecar names another hash, before the image is requested
  (`checkSeedPin`).  A locally built seed is never downloaded; a seed
  chosen with `UMBRAVOX_BUILDER_VERSION` is checked against its own
  sidecar only, as before.  `AGENTS.md` names the constant where a new
  seed is published.
  **The hash.** `bdb114e8…2b2a`, 553775117 bytes.  Checked three ways
  on the host at 11:26-11:27 UTC: recomputed over the file packed on
  2026-12-05 (`build/release/umbravox-builder.img.gz`), equal to its
  sidecar; equal to the sidecar of the published release; recomputed
  over the published asset itself, streamed through `curl` and
  `sha256sum` (no file written).
  **Tests (host, Go, the bootstrap tooling).**  New
  `TestDefaultSeedIsPinned` and `TestDefaultSeedRefusesForeignSidecar`
  (the second against a local HTTP server: the image is never
  requested).  `go test -count=1` on the package: both PASS;
  `go vet` and `gofmt` clean on the two files.
  **Build and check on this tree.**  `./uv build` at 14:28-14:30 UTC
  (the bootstrap build of `umbravox-vm` on the host compiled the changed
  tool, and the VM ran with it): wrapper and in-VM exit status 0, no
  compiler warning and no error line in the in-VM log.  `./uv check` at
  14:31-14:34 UTC, exit 1: lint, format, license, ISA baseline,
  generated headers, generated drift (no drift) and assurance passed;
  complexity failed for the same four functions as before (375 Haskell
  files checked), none of them in a file of this change; the missing
  SBOM is a warning.
  **Not exercised:** no fresh download ran through `./uv` with the pin
  in place, because the builder image is cached here; the first
  bootstrap of a fresh checkout will be that run.  **Not done:** the
  download still has a five-minute timeout and no resume; binary
  reproducibility is not begun (the next step is to build the shipped
  binary twice, in two independently built images, and compare hashes;
  M40.81 measures the image).  **One slip.**  The first run of the Go
  tests let `t.TempDir()` of an existing test use the system temporary
  directory (removed when the test ended); the second run set
  `TMPDIR` to `build/test-tmp`.
- **Proof (M40.84, the buffer-level GCM of the portable AES-256-GCM,
  `Impl.AES256GCM.GCM`, is verified by the real gate runner cold and is
  in the gate: the counter increment, GHASH and counter mode over
  buffers, each stated in terms of `Spec.GCM`):** same owner
  instruction as M40.82.
  **The module.** New (836 lines, SHA-256 `6dda20e4…c894b`), above
  `Impl.AES256GCM.Low`.  Entry points: `incr32_buf` (an in-place
  increment equal to `Spec.GCM.incr32`), `ghash_buf` and `ghash_pad`
  (GHASH over a buffer with an explicit machine-integer length, the
  second with the zero padding of a final partial block), `make_j0_buf`
  and `gctr_buf` (counter mode over full and final partial blocks,
  from the round keys `Impl.AES256GCM.Low` writes); helper functions
  load and store 64-bit words big-endian (`load64_be`, `store64_be`,
  `store128_be`).  Every postcondition is the image of the writes on
  the buffer's sequence.
  **Findings.**  (1) `P.lemma_seq_of_list_index` on a list literal
  needs the literal's length, which Z3 does not compute at
  `--fuel 1 --ifuel 1` (a four-element literal failed at index 2); a
  window of `--fuel 9 --ifuel 3` around the small lemma `j0_tail_eq`,
  with an `assert_norm` of the length, discharges it.  (2) The same
  window around a lemma that splits eight cases on a list index does
  not finish (more than 130 queries of up to 50 s after 722 s,
  killed); in the uncommitted probes of the tag the per-case closed
  equations are proved by `assert_norm` instead.  (3) A bounded
  multiply (`UInt64.mul`) in place of a shift removes a precondition
  on `pow2` that Z3 could not discharge (same probes).
  **Gate evidence (the real runner, cold).**  10:21-10:43 UTC, in the
  dev VM, with the modified runner: `cabal run fstar-verify --
  Impl.AES256GCM.Sbox Impl.AES256GCM.AES Impl.AES256GCM.CT
  Impl.AES256GCM.GF128 Impl.AES256GCM.SpecAux Impl.AES256GCM.Buf
  Impl.AES256GCM.Low Impl.AES256GCM.GCM`, after emptying the
  workspace's `_cache` and `_output` and deleting every `.fst.checked`
  of the workspace (none existed).  The SHA-256 of the module in the
  guest equalled the host's.  Result of the runner: Total 8, Passed 8,
  Failed 0, exit 0, 1306 s.  `Impl.AES256GCM.GCM`: 59 queries, 59
  succeeded, none failed, none split, 428 s, largest rlimit used 46.3
  of 200 (`ghash_buf` 76 s, `gctr_buf` 66 s, `incr32_buf` 33 s), "All
  verification conditions discharged successfully".  The seven earlier
  modules in the same run: Sbox 23 queries, 142 s; AES 79 queries,
  358 s; CT 7 queries, 32 s; GF128 7 queries, 18 s; SpecAux 71 queries,
  41 s; Buf 22 queries, 59 s; Low 59 queries, 206 s; none failed.
  Three runs of an unwritten probe module, placed outside the
  workspace, shared the VM's two vCPUs with the gate: two stopped at
  once on a syntax error (10:32 and 10:36 UTC) and the third ran from
  10:41:46 UTC, sharing the last 91 s of the gate run; no file of the
  workspace was changed during it.
  **Unit suite.** `tools-fstar-verify`: 41/41 in the dev VM at 10:43 UTC
  with the modified runner and test file; discovery finds 44 modules,
  the eight implementation modules last.
  **Build and check on this tree.**  `./uv build` at 11:16-11:19 UTC:
  wrapper and in-VM exit status 0, no warning and no error line in the
  in-VM log; `fstar-verify` was recompiled for the changed gate list.
  `./uv check` at 11:20-11:23 UTC, exit 1: lint, format, license, ISA
  baseline, generated headers, generated drift (no drift) and assurance
  passed; complexity failed for the same four functions as before (375
  Haskell files checked: `signalRatchetDecrypt` 12, `ratchetDecrypt` 14,
  `decodeInvitation` 14, `CryptoGen.cConstants` 9; ceiling 8), none of
  them in a file of this change; the missing SBOM is a warning.
  **Not done in M40.84:** the tag (hash subkey, length block, the mask
  E_K(J0)), the constant-time tag comparison and the top-level
  authenticated encryption and decryption are written in uncommitted
  probes under `build/` and are not verified end to end; nothing of T09
  is extracted or linked; the runtime AES-GCM path is unchanged;
  `./uv verify` and `./uv test` were not repeated (open as recorded
  under "Known open work"); MVP-11 review, which an AI cannot perform.
- **Proof (M40.83, the buffer-level AES-256 `Impl.AES256GCM.Low` is
  verified by the real gate runner cold and is in the gate: the key
  schedule is written into a 60-word buffer and the block cipher reads
  its round keys from that buffer, both stated in terms of
  `Spec.AES256`):** same owner instruction as M40.82.
  **The module.** New (557 lines, SHA-256 `bb3d52d0…6002e`): the layer
  KaRaMeL extracts, so its code uses machine integers and buffers only.
  Entry points: `expand_key_buf` writes `Spec.AES256.aes_expand_key`,
  `encrypt_block_buf` writes `Spec.AES256.cipher`, and
  `aes256_encrypt_block` is the two in sequence.  Three
  machine-integer selectors (`word_sel`, `byte_at_u32`, `rcon32`) are
  each related to `Impl.AES256GCM.AES` by one small lemma; every loop's
  postcondition is the image of its writes on the buffer's sequence,
  built with `put` (`Impl.AES256GCM.Buf`) or `putw` (words, defined
  here), and the key schedule loop, which reads what earlier iterations
  wrote, carries the continuation invariant `expand_from`.
  **One finding.** With `encrypt_block_buf` stated on the four-word
  state, its query exhausted rlimit 100 in 243 s and was discharged
  only by F*'s query splitting, in 15 sub-queries of at most 0.3 s each;
  `aes256_encrypt_block` did the same in 184 s (one sub-query 50 s).
  Lowering the fuel did not help (175 s, still split): the cost is the
  congruence through the unfolded cipher applied to heap terms, not the
  unfolding depth.  Stating `load_state` and `cipher_buf` on byte
  sequences makes `encrypt_block_buf` a chain of three equations, proved
  in 0.2 s with no split; `aes256_encrypt_block` takes 15 s at
  `--fuel 0 --ifuel 0`.  The whole module went from 660 s to 199 s with
  the same content.
  **Gate evidence (the real runner, cold).**  08:54-09:09 UTC, in the
  dev VM, with the modified runner: `cabal run fstar-verify --
  Impl.AES256GCM.Sbox Impl.AES256GCM.AES Impl.AES256GCM.CT
  Impl.AES256GCM.GF128 Impl.AES256GCM.SpecAux Impl.AES256GCM.Buf
  Impl.AES256GCM.Low`, after emptying the workspace's `_cache` and
  `_output` and deleting every `.fst.checked` of the workspace, so that
  no checked file of any module existed.  The SHA-256 of the module in
  the guest equalled the host's.  Result of the runner: Total 7, Passed
  7, Failed 0, exit 0, 893 s.  `Impl.AES256GCM.Low`: 59 queries, 59
  succeeded, none failed, 205 s, largest rlimit used 18.3 of 100, "All
  verification conditions discharged successfully", no query split.
  The six earlier modules in the same run: Sbox 23 queries, 144 s; AES
  79 queries, 371 s; CT 7 queries, 33 s; GF128 7 queries, 18 s;
  SpecAux 71 queries, 42 s; Buf 22 queries, 59 s; none failed.
  **Unit suite.** `tools-fstar-verify`: 41/41 in the dev VM at 09:10 UTC
  with the committed runner and test file; discovery finds 43 modules,
  the seven implementation modules last.
  **Build and check on this tree.**  `./uv build` at 09:21-09:23 UTC:
  wrapper and in-VM exit status 0, no warning and no error line in the
  in-VM log; `fstar-verify` was recompiled for the changed gate list.
  `./uv check` at 09:25-09:28 UTC, exit 1: lint, format, license, ISA
  baseline, generated headers, generated drift (no drift) and
  assurance passed; complexity failed for the same four functions as
  before (375 Haskell files checked: `signalRatchetDecrypt` 12,
  `ratchetDecrypt` 14, `decodeInvitation` 14, `CryptoGen.cConstants`
  9; ceiling 8), none of them in a file of this change; the missing
  SBOM is a warning.
  **Not done in M40.83:** nothing of T09 is extracted or linked; the
  runtime AES-GCM path is unchanged; `./uv verify` and `./uv test` were
  not repeated (open as recorded under "Known open work"); MVP-11
  review, which an AI cannot perform.
- **Proof (M40.82, the GCM lemmas of `Impl.AES256GCM.SpecAux` and the
  buffer loops of `Impl.AES256GCM.Buf` are verified by the real gate
  runner cold and are in the gate; the counter increment of the
  specification is hidden from the solver, which is what the GCTR proofs
  needed):** owner instruction of 2026-12-12 ("commit, push.  Finish MVP
  development, then work on reproducible").
  **`Impl.AES256GCM.Buf`.** New module (333 lines, SHA-256
  `3239df9f…613f81`): the generic Low* buffer loops `copy_loop` and
  `xor_loop`, with postconditions stated in the functions of
  `Spec.GCM`.  Verified by the real runner cold at 05:13-05:14 UTC
  (`[PASS] Impl.AES256GCM.Buf`, 22 queries, none failed, 56 s).
  **`Impl.AES256GCM.SpecAux`.** The draft of M40.78 (204 lines) is
  replaced by a proved module (542 lines, SHA-256 `67d80b8e…65163`):
  GHASH over a concatenation; a loop-shaped GCTR, `gctr_from`, proved
  equal to `Spec.GCM.gctr` by induction; the two forms of `pad_to_16`;
  and the tag, encryption and decryption stated with a GHASH over the
  padded ciphertext, one multiplication for the length block and the
  loop-shaped GCTR.  Three findings on the way; all diagnostics ran in
  the dev VM with the driver and cache of M40.76, not the gate runner.
  **Finding 1, how F* splits a query.**  For each verification
  condition F* sends the goal with only the fuel assumptions; if Z3
  does not decide it, a retry with every hypothesis and a goal that is
  the conjunction of every check in the source range; if the retry is
  not decided either, one query per conjunct, each again WITHOUT the
  lemma facts.  A conjunct that needs a lemma fact is then lost and is
  reported as `Error 19`.  Instance (version J of the old step lemma,
  rlimit 8): the retry goal was 779 KB and was canceled after 8.8 s; of
  76 conjuncts 74 were unsat and the two that needed lemma facts were
  canceled.  Consequence for the file: no verification condition holds
  more than a few lemma calls; one fact per small lemma; composition
  lemmas whose hypotheses are those facts.
  **Finding 2, an inductive proof was logically incomplete.**  The
  proofs of `ghash_loop_slice` in versions J and K2 used one induction
  hypothesis where the statement needs two instances: the loop over the
  input from `off + 16` equals the loop over the tail, and the loop
  over the tail from 16 equals the loop over its own tail.  With one
  call one side of the final equation was unbridged, so the goal was
  unprovable at every resource limit (version K2: 1126 s for the
  module, the two retries canceled after 204 s and 186 s).  Two
  recursive calls and a composition lemma whose hypotheses are the two
  facts fixed it: `ghash_loop_slice` verifies in 13.3 s (rlimit 40,
  10.8 used).
  **Finding 3, the counter increment.**  With the GHASH half verified,
  `gctr_concat_one` (the last block of GCTR) still failed at rlimit 40
  (retry canceled after 52 s), and a variant with no `let` and an
  explicit case split also failed, after 51 s.  The pure one-step unfolding
  of `gctr_from`, with no lemma call at all, failed too (four variants
  at rlimit 15, each canceled after 15 to 17 s), so the cause was not
  the proof.  The final conjunct of `gctr_concat_one` was then replayed
  from the query log with plain Z3 in the dev VM: unknown after 84.10 s
  with `nlsat-stages` 83,355, `nlsat-propagations` 271,666 and
  `nlsat-conflicts` 1,823, that is the nonlinear arithmetic solver.
  With the single equation of `Spec.GCM.incr32` removed from the same
  context, the same query is unsat in 0.06 s.  The definition of
  `incr32` carries UInt32 shifts by `pow2 n` terms; Z3 instantiates it
  as soon as a goal unfolds a counter-mode loop, and its nonlinear
  solver takes over.
  **The change to `Spec.GCM`.**  `incr32` is now `[@@ "opaque_to_smt"]`
  with a comment giving the reason: 11 lines added, one comment line
  replaced, the definition and every other line unchanged (1681 lines,
  SHA-256 `57f70b42…3ea4c`).  The meaning is unchanged; callers have
  the length of the result from the type, and the known-answer tests
  evaluate the function with the normalizer, which is not affected.
  A later proof that needs the definition (the bridge from a Low*
  counter increment) must evaluate it with the normalizer or restate
  it; this is recorded for `Impl.AES256GCM.Low`.  With it hidden,
  `gctr_concat_one` verifies in 93 ms, the GCTR induction in 0.2 s, and
  the whole module with the development driver (a run before the header
  comment was completed): 71 queries, 71 succeeded, 38 s, no query
  split.
  **Gate evidence (the real runner, cold).**  07:31-07:35 UTC, in the
  dev VM: `cabal run fstar-verify -- Spec.GCM Spec.GCMKAT
  Impl.AES256GCM.Buf Impl.AES256GCM.SpecAux` after emptying the
  workspace's `_cache` and `_output`, so that no checked file of any
  module existed, and deleting the four modules' files from the cache
  disk.  The SHA-256 of the four files in the guest equalled the
  host's.  Result of the runner: Total 4, Passed 4, Failed 0, exit 0,
  254 s.
  `Spec.GCM`: "Verified module: Spec.GCM", 129 queries, 129 succeeded,
  26.6 s, largest rlimit used 1.933 of 300.
  `Spec.GCMKAT`: "Verified module: FStar.Seq.Base" and "Verified
  module: Spec.GCMKAT", 21 queries, 21 succeeded, 121.7 s, largest
  rlimit used 1.904 of 2000.
  `Impl.AES256GCM.Buf`: 22 queries, 22 succeeded, 58.2 s, largest
  rlimit used 21.4 of 100 (`xor_loop`).
  `Impl.AES256GCM.SpecAux`: "Verified module: Impl.AES256GCM.SpecAux",
  71 queries, 71 succeeded, 41.2 s, largest rlimit used 10.8 of 40
  (`ghash_loop_slice`).
  Warnings: 241 and 247 in each log (checked files of dependencies),
  271 in the KAT log (an SMT pattern in ulib, as in M40.79).  No Error,
  no 349, 252 or 361, no split message.  Copies: `build/tmp/m4082/
  evidence/gate/four/` (not tracked).
  **What that does not show.**  Nothing is extracted or linked and the
  runtime AES-GCM path is unchanged: no Low* implementation calls these
  lemmas yet.  A complete `./uv verify` run was not repeated (four
  specifications are red, see "Known open work").  The opacity of
  `incr32` is justified by these four modules only.
  **Gate lists and build.**  `verifiedImplModules` is `[Sbox, AES, CT,
  GF128, SpecAux, Buf]` and the unit test expects the same six; the
  gate discovers 42 modules.  Suite `tools-fstar-verify` in the dev VM:
  41/41 at 06:23 UTC (with `Buf`) and 41/41 at 07:37 UTC (with both).
  `./uv build` on this tree (07:42-07:44 UTC, wrapper and in-VM status
  0): clean - the library and every executable relinked, `fstar-verify`
  recompiled for the changed gate list, no warning and no error line in
  the VM log.
  **`./uv check`** (07:45-07:48 UTC, exit 1): lint, format, license, ISA
  baseline, generated headers and generated drift pass; red for the
  known reasons only - the complexity gate reports the four deferred
  functions of M40.64 (`ratchetDecrypt` 14, `signalRatchetDecrypt` 12,
  `decodeInvitation` 14, `CryptoGen.cConstants` 9) and the assurance
  matrix is stale until this commit lands; one warning, no SBOM
  (missing is not a failure here).  The aggregate gate of this
  checkout runs those nine checks; `./uv check pre-release` is
  blocked by design ("candidate-bound assurance and isolated
  signing not implemented") and is not release evidence.
- **Measurement (M40.81, the seed image is not reproducible: two builds
  of the same source by the same builder differ in 6.41 percent of
  their blocks, and the bulk of it is checksums computed under a
  filesystem identity that is random at creation):** owner
  instruction of 2026-12-11 ("publish current seed and continue"); the
  measurement proposed after M40.80. This is a measurement, not a fix.
  **Method.** `./uv vm build-seed` twice from the unchanged tree
  (`nix/` identical to `396778f6`): B at 22:00 UTC, built by the
  published seed A; C at 22:33 UTC, built by B. Restricted path each
  time (network mode `proxy`), 20 and 27 minutes, no error line in
  either VM log. The raw images were compared block by block with a
  read-only script on the host (no build, no write outside the
  project).
  **Result.** Same size for all three; SHA-256 `120221ec…1c21b58`
  (A), `322811fb…934be` (B), `13b03701…6bf6` (C). B against C, the
  clean comparison (same builder bytes, same source): 59,587 of
  930,304 blocks differ (6.41 percent), 70,940,575 bytes, 39,468
  ranges. A against B gives the same picture (59,602 blocks). By
  region (B against C): file data and journal 58,349 blocks, inode
  tables 1,211, superblock and group descriptors 21, bitmaps 5, MBR 1.
  Three observations locate the causes: 44,582 blocks differ only in
  their last four bytes (the directory block checksum); 134,368 inodes
  differ only in their two checksum fields (1,119 also in atime); the
  superblock differs only in the mount time (22:00:44 against
  22:33:57 UTC) and its checksum; the MBR differs in the four-byte
  disk signature at offset 440 (three different values). `s_uuid` and
  `s_checksum_seed` are identical in all three.
  **Reading.** The content that the checksums cover is byte-identical
  and so are the per-inode inputs (number, generation), so the
  checksums were computed under a different seed. The filesystem is
  created with a random UUID and given its fixed one afterwards
  (`tune2fs -U`), and checksums written before that keep the random
  identity. That is an inference from the evidence, not a demonstrated
  fix. The other differences are clock and state readings of the
  nested VM that makes the image: mount time, atime of the files it
  reads, the journal, and the files the bootloader step writes.
  **What a fix would take.** In `nix/make-disk-image.nix`: create the
  filesystem with the fixed UUID from the start and set a fixed disk
  signature; then a post-build normalisation of mount time, inode
  times and journal; then a build-and-compare loop until two builds
  match. Not started: it changes the image recipe and therefore the
  next seed, and it needs the owner's go-ahead. The cheaper check
  proposed on 2026-12-11 (compare the list of files and their hashes
  instead of the raw bytes) does not depend on checksums or clock
  readings and remains the faster route.
  **State afterwards.** The checkout's builder image is the published
  seed again (restored from `build/release/umbravox-builder.img.gz`,
  SHA-256 `120221ec…1c21b58` verified, marker `seed-2026.12.05`). B
  and C were discarded after the comparison; their hashes and the
  counts are in `build/tmp/seed-measure/RESULT.txt`. No VM is running.
- **Infra (M40.80, the self-hosted builder seed is published and is the
  default; a tokenless publisher attaches an already built seed to a
  seed-only pre-release):** owner instruction of 2026-12-11 ("publish
  current seed and continue"). This supersedes every earlier statement
  in this register and in `DEVELOPER-PREVIEW.md` that publication waits
  for the owner's `GH_TOKEN` (M40.72 to M40.79).
  **What is published.** Release `seed-2026.12.05`, a pre-release, not a
  draft and not the latest release (`v0.5.0` remains latest), holding
  only `umbravox-builder.img.gz` (553,775,117 bytes; GitHub digest
  `sha256:bdb114e89a280458663798d46e0dfd9fc6d3940e832fdcc163758e8d66fc2b2a`,
  equal to the file packed on 2026-12-05) and its sidecar (90 bytes,
  downloaded anonymously and compared with the local file). The tag
  names `396778f6`, the commit of the tree the seed was built from. The
  bytes are those verified in M40.74, so that verification carries over.
  The chain is intact: `v0.5.0` built this seed inside a VM, and this
  seed builds its successor.
  **How, without a token.** This machine has no `GH_TOKEN` and no `gh`,
  and the owner does not want a token, so the REST publisher was not
  used. The packed seed was pushed with the repository's SSH key in
  seven parts under 100 MiB on a temporary branch
  `seed-upload-seed-2026.12.05`; the new
  `.github/workflows/publish-seed.yml` reassembled it, checked the
  SHA-256, created the pre-release with Actions' own token and deleted
  the branch. Nothing is built on GitHub, so the self-hosted rule is
  unchanged. The first run failed within a second: `gh` could not infer
  the repository because the checkout sits in a subdirectory (no
  `GH_REPO`). The failed run stays visible in the Actions history; the
  fix is one environment line and the second run published
  (21:03:05-21:03:54 UTC). The workflow never replaces a release or an
  asset: an existing release only receives assets it is missing.
  **Residue.** GitHub keeps the seven pushed parts in its object store
  until its own cleanup. They are in no branch (deletion confirmed,
  HTTP 404) and so in no clone. The repository was 51 MB before.
  **Default.** `builderVersionDefault` is `seed-2026.12.05`, so a fresh
  checkout downloads this release and needs neither
  `UMBRAVOX_BUILDER_VERSION` nor the unrestricted-network override.
  **Checked in a fresh checkout** (local clone of `1a27e18e` under
  `build/tmp`, no image of any kind present at the start): the tool
  downloaded the seed from the release and extracted it to a raw image
  with SHA-256 `120221ec…1c21b58`, identical to the locally built one;
  `./uv vm build-runtime-image` then built the runtime image on the
  restricted path (network mode file `proxy`, three allowed
  destinations), 21:26:30-21:44:14 UTC, 1.6GB apparent and 826MB on
  disk. The nix scratch disk was copied in warm (14GB); the cold network
  path of these same bytes is the M40.74 result. One obstacle, not
  caused by the seed: the first attempt stopped at "Host preflight
  failed: required host tool genext2fs not found". `genext2fs` is a
  documented host prerequisite that this machine has only project-local
  (`build/tools/bin` of the main checkout); `./uv` puts that directory
  on `PATH` but does not bootstrap it, and the remedy in
  `doc/VM-DEVELOPMENT.md` (`nix-shell shell-minimal.nix`) is disabled by
  policy. The binary was copied into the fresh checkout to continue.
  **Gates.** `./uv build`: clean (no error line in the VM log). Hosted
  Go tests of `tools/`: pass. `./uv check`: red only as before
  (complexity: the same four deferred functions; assurance matrix
  stale; SBOM missing). `./uv test` was not repeated; M40.79's result
  stands. **Not done.** The image is not reproducible (measured in
  M40.81: two builds of the same source differ in 6.41 percent of their
  blocks), the seed hash is not pinned in source, the download does
  not resume, and the release is not immutable.
- **Finding and fix (M40.79, the GCM specification did not verify: it is
  repaired, verified cold by the real runner and committed; its
  known-answer tests are a verified module of their own, traced to the
  document they come from; the builder seed is still not
  published):** owner instruction of 2026-12-11 ("commit, push and
  continue").
  **Seed: not published, unchanged.** The command was run again at
  19:09 UTC and refused (exit 2): no `GH_TOKEN` is set, and this
  machine has no `gh`.  It still needs the owner (M40.78).
  **What was wrong.** `Spec.GCM.fst` on `main` (1432 lines, SHA-256
  `606fa1cd…19a8`) was the unverified draft of M40.78.  The repair
  found these causes: (1) `logor_zero_iff` and `logxor_zero_iff` were
  bare `assert`s that count on Z3's bit-vector procedures, which this
  toolchain (F* 2026.03.24, z3 4.13.3) does not have for machine
  integers; (2) `gcm_encrypt` returned a plain pair, so the bound
  `Seq.length ct * 8 < pow2 64` was lost and `gcm_roundtrip` and
  `gcm_tag_integrity` could not meet the precondition of
  `gcm_decrypt`; (3) F* checks the statement of a `val` on its own,
  the statement of `gctr_cons` needs a fact about `split_blocks`
  that the proof body below it cannot supply, and
  `gctr_process_lengths` had no one-step lemma to recurse with; (4)
  the structure lemmas of `split_blocks`,
  `gctr_process_preserves_structure`, `gctr_involutive` and
  `bs_to_gf_xor` lacked usable step lemmas; (5) two lemmas closed
  only when F* split their queries; (6) the known-answer tests stood
  at the end of the file as `assert_norm`s over sequences, in a
  configuration in which the normalizer cannot reduce them.
  **The repair (fix batch 4).** `Spec.GCM.fst` is 1671 lines now
  (SHA-256 `4263a9d1…34ed`; +859/-620 against M40.78; no `assume`,
  no `admit`).  (1) The two lemmas are proved from the integer facts
  of `FStar.UInt` and `Spec.UIntFacts` (`U.logor_ge`,
  `U.logxor_neq_nonzero`, `F.v_logxor`, `UInt8.v_inj`).  (2)
  `gcm_encrypt` returns a record `gcm_result` whose fields carry the
  ciphertext length and the bound.  (3) A lemma
  `split_blocks_bounded` with an `[SMTPat (split_blocks bs)]` pattern
  supplies the statement of `gctr_cons`, and `cons_index_lengths` is
  the one-step lemma of `gctr_process_lengths`.  (4) The structure
  proofs are written over named one-step facts (list facts,
  `bounded_head`, `bounded_tail`, the `block_structure_*` family,
  `bs_sum_nil`, `bs_sum_cons`, `bs_sum_xor`,
  `be_bytes_to_uint64_bs_sum`, `be_bytes_to_uint64_xor`).  (5) No
  query is split now: the gate log has no split message.  (6) The
  tests are `Spec.GCMKAT.fst`.  The file sets its own options
  (`--z3rlimit 300 --fuel 4 --ifuel 2`; 600 and fuel 0 in its last
  section), so the runner's 20000 for this module is not what runs.
  `Spec.GaloisField.fst` changes by +4/-3 lines (SHA-256
  `0a22b790…cc49`): `v_be_bytes_to_uint64` is no longer private,
  because `be_bytes_to_uint64_xor` uses it; statement and proof are
  unchanged.
  **Known-answer tests.** `Spec.GCMKAT.fst` is new (203 lines,
  SHA-256 `6fe3f97d…9ddd`), written like `Spec.AES256KAT`: byte
  lists, `assert_norm`, and the implementation of `FStar.Seq`
  exposed by the runner.  Test Case 13 (all-zero key, empty
  plaintext) gives the tag; Test Case 15 (64 bytes of plaintext)
  gives the ciphertext and the tag; a third check gives Test Case
  15 a corrupted tag byte to `gcm_decrypt` and gets `None`.  The
  expected bytes are literals of the file, so the tests show that
  the specification computes the published answers.
  **Provenance finding.** The draft called its two vectors "NIST
  SP 800-38D Test Cases 14 and 16".  Both were re-read on
  2026-12-11 from the document that prints them: D. McGrew and
  J. Viega, "The Galois/Counter Mode of Operation (GCM)", Appendix
  B, AES Test Vectors (18 tables).  The values were right; the
  numbers are 13 and 15.  A read-only script compared every list of
  the module with its field of the document's table (key, IV,
  plaintext, ciphertext, tag; no associated data in either; the
  empty case has no plaintext and no ciphertext row): all equal.
  Source read: the Internet Archive's copy of the NIST CSRC file
  `gcm-spec.pdf` (snapshot `20151222102841`; SHA-256 of the PDF
  `8cec9d63…df95`), fetched on the host into `build/tmp/web`, inside
  the project directory.  A DuckDuckGo search request before that
  was answered with a bot-detection page and not pursued.  The
  module comment names the document and the snapshot.
  **Gate evidence (the real runner, cold).** 17:00-17:04 UTC, in the
  dev VM: `cabal run fstar-verify -- Spec.GaloisField Spec.GCM
  Spec.GCMKAT` after deleting every checked file of the three
  modules.  The workspace had no `_cache` and no `_output` at all,
  so no checked file of any dependency existed either, and the
  SHA-256 of the five changed files in the guest equalled the
  host's.  Result of the runner: Total 3, Passed 3, Failed 0, exit
  0, 246 s.  Per module, from `_output/fstar-verify-<module>.log`
  (copies in `build/tmp/j25-out/gate/logs/`).
  `Spec.GaloisField`: "Verified module: Spec.GaloisField", 30
  queries, 30 succeeded, 17.0 s of solver time, F* total 34.5 s,
  largest rlimit used 12.875 of 400 (`gf_test_bit_xor`, 12.1 s).
  `Spec.GCM`: "Verified module: Spec.GCM", 129 queries, 129
  succeeded, 9.8 s of solver time, F* total 32.9 s, largest rlimit
  used 1.742 of 300 (`logor_zero_iff`, 1.8 s).
  `Spec.GCMKAT`: "Verified module: FStar.Seq.Base" and "Verified
  module: Spec.GCMKAT", 21 queries, 21 succeeded, 11.8 s of solver
  time, F* total 137.9 s (the rest is the normalizer), largest
  rlimit used 2.025 of 2000.
  Warnings in the three logs: 241 (a dependency's checked file
  cannot be loaded: none exists), 247 (no checked file written, for
  the same reason) and, in the KAT log, 271 (an SMT pattern in
  ulib).  No Warning or Error 19, no 349, 252 or 361.
  **What that run does not show.** The three modules were verified
  as command-line modules; their dependencies were only rechecked in
  it.  A complete `./uv verify` run was not repeated after the
  repair (the last complete one is that of M40.75).
  **Diagnostics before the gate run** (isolated caches, the
  harness of M40.76; not gate evidence): a copy of the whole file
  renamed `Scratch.GCMP7` with every rlimit lowered to 20 passes
  (129 queries, 29 s); the same file under its own name at real
  limits verifies in 37.0 s; the KAT module, then 189 lines before
  the relabelling (SHA-256 `5d85b5b1…a14e`, statements unchanged),
  verifies in 136.9 s.
  **`Impl.AES256GCM.SpecAux` (diagnostic only; still an unverified
  draft, not in the gate).** The real runner was given the module
  alone (17:07-17:22 UTC, the same cold workspace, bounded to 900 s).
  It proves its first seven goals (`slice_full`, `ghash_loop_step`,
  `ghash_loop_block`, `ghash_loop_slice`; the slowest in 15.0 s) and
  does not finish the next one within the bound (exit 124).  The
  module sets `--z3rlimit 2000 --fuel 8 --ifuel 8`.
  A copy renamed `Scratch.SpecAuxP20` with every rlimit lowered to
  20 (17:51-17:53 UTC, isolated cache) gets through 39 queries and
  stops with two defects.  The main goal of `ghash_loop_slice`
  (lines 68-79) is canceled twice at that limit and closes only after
  F* splits the query (Warnings 19 and 349): the goal the runner
  waited on.  Line 94 calls `Seq.Properties.lemma_slice_append` with
  four arguments where this release takes two (Error 173), so the
  rest of the file was not reached.  Next step of T09: repair
  `SpecAux` the way `Spec.GCM` was repaired.
  **Gate wiring.** `UmbraVox.Tools.FStarVerify`: `Spec.GCMKAT` joins
  `seqExposingModules` and `moduleTimeouts` (600 s).
  `test/Test/Tools/FStarVerify.hs`: `expectedModules` gains
  `Spec.GCMKAT` (40 modules) and a new `testModuleTimeoutsGCMKAT`.
  The F* README: inventory row, `Spec.GCM` section, a new
  `Spec.GCMKAT` section, three Seq-exposed modules, the remaining
  draft.
  **Build.**  The last `./uv build` before the gates (17:53:51 to
  17:56:47 UTC, 176 s, exit 0, in-VM status 0) compiled
  `UmbraVox.Tools.FStarVerify`, `Test.Tools.FStarVerify` and the two
  test executables with no compiler warning; its in-VM log has no
  `error:`, `Failed to build`, `Not in scope` or `Couldn't match`
  (`build/tmp/79-build-vm-exec.log`).  The build after the first edit
  of the two Haskell files (16:50-16:53 UTC) showed the same two
  modules and no warning.  The wrapper's exit code was not read as
  the result.
  **Test (`./uv test`, the required fast gate): red on this host; no
  pass is claimed.**  Final run 17:56:47-18:41:55 UTC on the code
  committed here (only this register was edited afterwards).  The
  wrapper's 45-minute limit ended it (2708 s,
  exit 1) in the 137th of the 148 required suites (`app-startup`),
  before a total was printed, so eleven suites did not run at all:
  `mvp-gate`, `identity-startup`, `keystore`, `anthony`,
  `storage-encryption`, `plugin-registry`, `ephemeral-integration`,
  `hardening-recovery`, `chat-wire-edge`, `crypto-integrity`,
  `vector-integrity`.  In the 137 that ran: 2656 PASS lines and 53
  FAIL lines.  Forty of the FAIL lines are suites aborted by
  `AES-256-GCM: AES-NI not available on this CPU` (the cascade of
  M40.71, unchanged).  Four belong to two suites that ran into the
  600 s bound: `unicode`, and `tui-handshake-edge` (`simultaneous
  handshakes timed out`, then `thread blocked indefinitely in an MVar
  operation`).  Nine are determinate failures in `tui-paths`, below.
  `Test.Tools.FStarVerify`: 41/41, among them the two assertions this
  entry adds.
  **A mistake of this entry, caught by the first run.**  The first
  `./uv test` (17:25-17:49 UTC, stopped by hand during `unicode`)
  failed `seqExposingModules are all discovered modules`: this entry
  had listed `Spec.GCMKAT` after `Impl.AES256GCM.AES`, and the test
  wants discovery order.  It was moved in front of it, the tree was
  rebuilt, and the whole chain was repeated.  The stopped run's log
  is kept as `build/tmp/79-test-killed-vm-exec.log`.
  **The nine `tui-paths` failures: not from this entry, and open.**
  Seven are in the chat toolbar tests (`bold`, `italic` and `color`
  toolbar button opens prompt; `link` toolbar button opens insert
  link dialog; `emoji` toolbar button opens emoji picker; `bold` and
  `italic` prompt inserts wrapped text; `expected: True, got:
  False`), one is `menu down clamps at 3` (`expected: 3, got: 6`)
  and one is `message send with no DB safe`.  They are not caused by
  this entry: `git diff a0776f6d..HEAD -- src/UmbraVox/TUI
  test/Test/TUI` is empty, and the only Haskell sources changed
  since M40.71 are the verification runner and its test.  This register
  has no record of them either way: `tui-paths` is red in every
  matrix since M40.47 and was classified by its last line, the AES-NI
  abort of `MessageFlow`, which comes after these tests, and
  `tui-sim-chat` and `tui-sim-menu` are not in the `core` group the
  matrices ran.  A focused run shows that they are not an effect of
  the full run: `./uv test tui-sim` (18:47-19:09 UTC, stopped by
  hand after two suites ran into the 600 s bound) fails the same
  seven in `tui-sim-chat` (45 PASS) and the menu test in
  `tui-sim-menu`; `tui-sim-contacts` (14 PASS) and `tui-sim-focus`
  (51 PASS) pass; `tui-sim-invitation` (9 PASS) reports the AES-NI
  identity store; `tui-sim-dialogs` (27 PASS) ran into the 600 s
  bound and `tui-sim-menu` was still running after nine minutes; five
  suites were not reached.  The two
  timeouts of the full run are not attributed either: another VM was
  running on this host during both runs (load average 4.4 on 5
  cores).  No fix was attempted.  Open: find when these tests turned
  red, then repair the code or the test; and get the required gate to
  finish inside its 45-minute limit on this host.
  **Checked afterwards (19:14-19:16 UTC, one VM run, diagnostic).**
  The failures are not stale objects in the build cache: after every
  TUI source and test file was touched, `cabal build all
  --enable-tests` compiled nothing (cabal compares content, not
  times), and `tui-sim-chat` (45 PASS, 7 FAIL), `tui-sim-menu` (35
  PASS, 1 FAIL) and `tui-paths` (245 PASS, 10 FAIL) show the same
  failures.  The cache's object of `Input.hs` is dated 2026-12-04
  21:43, after the last edit of its source (21:26).  One cause is
  read from the source: `menu down clamps at 3` presses Down six
  times in the Identity menu, which has had eight items since the
  invitation journey (M40.50-M40.60), so the index reaches 6.  The
  expectation is stale; the menu is not wrong.  The seven toolbar
  tests share one cause by their output: the click does not open the
  prompt (the submit test then finds no dialog and an empty buffer).
  The click path reads correctly from `handleNormal` to
  `openFormatPrompt`, so that cause is not found by reading and
  needs a diagnostic in the VM.  `message send with no DB safe` is
  not classified: the test catches the exception without printing
  it.  Logs: `build/tmp/j30-out`.
  **`./uv check` (18:41:55-18:47:36 UTC, exit 1).**  Passed: lint,
  format, license, ISA baseline (425 objects), generated headers (19
  files) and generated-artifact drift (none).  Red, as recorded
  before this entry: complexity (375 files checked; exactly the four
  deferred functions of M40.64: `signalRatchetDecrypt` 12,
  `ratchetDecrypt` 14, `decodeInvitation` 14, `CryptoGen.cConstants`
  9), the assurance matrix (stale) and the SBOM (not generated).
  Nothing is red that was not red before.
  **F* facts learned** (F* 2026.03.24): a dependency without a
  valid checked file is rechecked, not verified, and only
  command-line modules are verified, so each module needs its own
  run for evidence; checked files are also found through the
  include path; `{| … |}` is type-class syntax, a record literal is
  `{ f = v }`; `==` on machine integers is logical, so `if` takes
  `=` on the value and `&&`; a `let rec` whose earlier argument
  grows needs `: Tot t (decreases n)`; a module that ends with
  `#pop-options` reports Warning 361, so its last section uses
  `#set-options`; a file-level `#set-options "--z3rlimit"` governs
  over the command line.
  **Housekeeping** (ignored and untracked paths; no tracked file, VM
  image, cache or `build/release/` entry touched).  `build/tmp` went
  from 25 MB to 17 MB and `.t09-scratch` from 332 KB to 32 KB.
  **Deleted in `.t09-scratch`:** the blocks and the assembler of this
  repair (`fix4/`, `gcm-fix4.py`, `ship4.sh`, `apply4.sh`), the probe
  generators and the four `Scratch.GCM*` probes, the sources of the
  entries M40.78 and M40.79 and their assemblers (their text is in
  the register), the one-off scripts of the finished VM jobs.
  **Kept there:** the F* drivers (`fstar-lib.sh`, `c2-lib.sh`), the
  two-server job script, the cold gate script (`gate-j25.sh`) and the
  SpecAux probe script, for the next T09 step.
  **Deleted in `build/tmp`:** the pre-repair copies of the two draft
  files, of the F* README and of the register (identical to git), the
  candidate copies of the repaired files (identical to the committed
  ones or kept in `j24-out`), the job outputs `j19-out` to `j21-out`
  (development runs of the AES implementation, superseded by the
  gate logs in `j22-out`), the console logs of the VM jobs of
  2026-12-11, the outputs of the `./uv check` runs of M40.77 and
  M40.78 and the commit message files (all recorded in the
  register).
  **Kept:** `j22-out` to `j28-out` (gate logs of M40.76 and M40.77
  and the outputs of the VM jobs of this entry), the reference texts
  with the PDFs they came from, `fstar-src`, and in `build/tmp/web`
  the GCM specification (PDF and extracted text) with the comparison
  script, the logs of the final gate chain (`build/tmp/79-*`) and of
  the check of the TUI failures (`build/tmp/j30-out`).
  Nothing was written outside the project directory.
  **Not verified / open:** a green `./uv test` on this host (the
  AES-NI cascade, the nine TUI failures above, two suite timeouts
  and the 45-minute limit); a complete `./uv verify` run (40
  modules); known-answer tests of the field product and of GHASH
  alone; the Low* buffer implementation, KaRaMeL extraction into
  `csrc/extracted/`, the FFI switch away from Vale/EverCrypt,
  CAVP/Wycheproof KATs, differential and negative tests, the
  ISA-baseline and constant-time gates on the extracted C,
  cache-poisoning control in `Tools.FStarVerify` (the runner trusts
  F*'s exit code; the "Verified module" lines above were read by
  hand); publication of `seed-2026.12.05` (owner's `GH_TOKEN`);
  `Impl.AES256GCM.SpecAux` (an unverified draft, see above); MVP-11
  review, which an AI cannot perform.
- **Finding (M40.70, `./uv check lint` is red at HEAD):** since `f318a082`
  (2026-12-04 21:08, "regenerate crypto artifacts") the regenerated
  `src/UmbraVox/Crypto/Generated/FFI/HKDF.hs` carries four lines over 120
  characters — the HKDF length-guard error messages, emitted verbatim from
  four string templates in `app/codegen/CryptoGen.hs` that have been long
  since June.  The previously committed file was hand-wrapped, which is
  why the "lint PASS" statement under M40.64 predates this regression.
  **Fix (in the generator, not the generated file):** the four templates
  emit the message as two concatenated lines (longest generated line 84
  characters).  **Verified (dev VM, 2026-12-05 05:07):** `cabal run
  codegen` changed exactly one generated file; rebuild exit 0; suites
  `hkdf`, `differential`, `x3dh`, `pqxdh` pass with the regenerated
  module; `codegen --check` reports no drift; host `./uv check lint`,
  `format`, `license` pass.
- **Finding (M40.71, "zero warnings" had been measured on partial
  builds):** only the modules an incremental build recompiles are ever
  checked, and `./uv build` runs `cabal run codegen` *before* the logged
  `cabal build all`, so the generator's warnings were never in a build
  log.  Recompiling it showed 12: an unused import, two dead top-level
  definitions (`parseOp`, `cStep`), three partial `head` calls behind
  manual null guards, a type default and an incomplete `case` in the FFI
  type map.  The same rebuild showed two deprecation warnings in
  `test/Test/Security/M11HighSymHash.hs` (oracle use of the reference
  `poly1305`, without the pragma 24 sibling test files carry).
  **Fix:** generator cleaned (null guards replaced by total helpers; the
  unhandled `TFloat64` now fails at generation time with a message
  instead of a pattern-match failure); the pragma added.
  **Verified:** dev VM build 2026-12-05 05:16, exit 0 with **zero
  compiler warnings** for every module recompiled (generator, runner,
  test harness, test module); `codegen --check`: no drift, i.e. the
  generated artifacts are byte-identical to the previous output.
- **Finding (M40.71, the test harness discarded exceptions):**
  `runBounded` turned an exception escaping a suite into `False` without
  printing it, so a suite killed by an unavailable primitive left no
  trace beyond "SOME TESTS FAILED." — 36 of the 37 red suites looked
  like that.  **Fix:** the exception is printed
  (`FAIL: suite '<name>' aborted by exception: …`).  **Verified:** both
  matrix runs below, identical results.
- **Core matrix, two runs (dev VM, 2026-12-05 05:02 and 05:17): 130
  suites, 93 green, 37 red.**  All 37 red suites are *directly*
  attributable to the AES-256-GCM primitive being unavailable on this
  host: 36 are named by the harness
  (`aborted by exception: AES-256-GCM: AES-NI not available on this
  CPU`) and `identity-startup` reports the same exception in its own
  FAIL line.  Against the previous matrix: no new red; ten formerly red
  suites are green — `bridge-signal-registration`, `chat-contacts`,
  `dht-service`, `differential`, `fuzz-inputs`, `mdns`, `protocol-group`,
  `regression-net`, `rendezvous-client`, `tui-types` — which confirms
  the M40.48 and M40.52–M40.61 fixes; `presence-sync` is new and green.
  **Green without evidence (not a pass):** three green suites execute
  zero tests here and only print a skip — `socks5-live` (microsocks not
  installed), `vectors-mlkem-kat` (`test/vectors/nist/mlkem768-kat.json`
  missing), `wycheproof` (EverCrypt AES-NI unavailable); `differential`
  skips its AES-256-GCM leg (20 other checks pass).  Open: fetch the
  ML-KEM KAT vectors; make an all-skipped suite report as skipped rather
  than passed.

### MVP-GRP-01/02 — group state machine and SenderKeys binding
- `src/UmbraVox/Protocol/Group.hs` (new): random 32-byte `GroupId`, strictly
  monotonic `Word64` epoch, fingerprint-keyed roster, Owner/Admin/Member
  rules, ≥1 owner invariant, signed `RosterUpdate` bound to
  `(groupId, epoch, prevRosterHash, signer, roster)`, fork/replay/cross-
  group/unknown-signer/bad-signature rejection, key-substitution rejection,
  roster identity/key consistency check.
- `src/UmbraVox/Crypto/Signal/GroupSession.hs` (new): context-bound
  SenderKeys (`UVGS1 ‖ groupId ‖ epoch ‖ rosterHash ‖ memberId`), strict
  message codec (`UVGM1`, bounded), plaintext context verification before
  returning plaintext, epoch/roster/authorization checks on encrypt and
  decrypt.
- `src/UmbraVox/Chat/Groups.hs` (new): application-facing group journeys.
  Groups are created from verified contacts only; the contact's public keys
  must hash to its pinned fingerprint.  Invite, remove and rekey are signed
  `RosterUpdate` transitions applied through the fail-closed state machine
  and stored only on success.  A rekey advances the epoch (and therefore
  the roster hash) without changing membership.  Group state is memory-only
  in the MVP profile.  `AppConfig` gained `cfgGroups`.
- `src/UmbraVox/TUI/RuntimeCommand.hs` + `src/UmbraVox/TUI/Types.hs`
  (MVP-07): Identity menu items Add/Verify/Remove Contact (invitation
  parsing, signature verification, pending-by-default pins, explicit
  fingerprint re-entry to verify) and Prefs menu items Create/Invite/
  Remove/Rekey Group.  Contact records now carry their public keys so a
  verified contact can become a group `Member`.

### MVP-07 — TUI journeys (interactive unlock and contacts)
- `src/UmbraVox/App/Startup.hs`: `initializePersistentIdentityWith` accepts
  an optional interactive passphrase prompt.  The strict profile defaults
  the store path to `DATA/identity.store` (or
  `~/.umbravox/identity.store`) and fails closed when no passphrase is
  available; headless callers keep the passphrase-file path.
- `src/UmbraVox/Runtime/Headless.hs`: `initCoreRuntimeWith` /
  `initCoreRuntimeNoConfigWith` thread the prompt through the shared init
  path; the existing functions are wrappers that pass `Nothing`.
- `app/umbravox/Main.hs`: `promptPassphrase` prompts with no echo and
  restores echo even on failure; it never writes the passphrase to a file
  or the environment.

### MVP-00 — threat model and evidence register
- `doc/recovery/MVP-00-THREAT-MODEL.md` (new): assets, 30-row attack ledger
  with evidence mapping, candidate-bound evidence register, honest gaps,
  T01–T08 evidence queue.

### Build system repairs (host bootstrap)
- Builder release tag fixed (`builder-v0.5.0` 404 → `v0.5.0`), preflight
  failures logged, project-local `genext2fs` provisioning, netproxy HTTP
  CONNECT support plus GitHub/nixpkgs allowlist, builder proxy environment,
  explicit logged `UMBRAVOX_BUILDER_UNRESTRICTED` bootstrap escape hatch.

### M36E.8 — NIST ACVP ML-KEM vectors on the runtime path (2026-12-15)
- The internal projections of the ACVP-Server ML-KEM vector sets
  (usnistgov/ACVP-Server c719d09b, release v1.1.0.44) are vendored in
  `contrib/oracles/vectors/acvp/` with `SHA256SUMS`, `PROVENANCE.md` and the
  NIST license notice.
- New suite `vectors-mlkem-acvp` runs the ML-KEM-768 vectors on the runtime
  binding (mlkem-native) and on the Haskell reference:
  - keyGen 25/25 and encapsulation 25/25;
  - decapsulation 10/10, five of them with a modified ciphertext (the
    implicit-rejection value);
  - the FIPS 203 7.2 encapsulation-key check and 7.3 decapsulation-key
    check: 10/10 each, refusing exactly the five keys ACVP marks as failing.
  The 160 ML-KEM-512/1024 vectors are counted, not run.
- **Verified (dev VM):** build without warnings; `vectors-mlkem-acvp` passes.

### M36E.4 — upstream Wycheproof for Ed25519, X25519, AES-GCM, HMAC, HKDF and ChaCha20-Poly1305 (2026-12-15)
- `ed25519_test.json`, `x25519_test.json` and `aes_gcm_test.json` from the
  pinned C2SP/wycheproof revision 032b56ab (the revision of the ML-KEM/ML-DSA
  corpus) are vendored in `contrib/oracles/vectors/wycheproof-classical/`
  with `SHA256SUMS` and `PROVENANCE.md`. The oracle-assurance corpus is
  unchanged.
- New suite `wycheproof-upstream` runs them on the runtime bindings and
  checks each file's SHA-256 and the pinned counts. Results:
  - **Ed25519 (HACL* with our small-order refusal):** 150 of 150 verdicts
    equal upstream's. No valid vector uses a small-order point; 11 invalid
    ones do.
  - **X25519 (HACL*):** 518 of 518. 264 valid and 223 acceptable vectors
    (twist, non-canonical) give the expected secret, and the 31 low-order
    inputs with an all-zero secret are refused.
  - **AES-256-GCM (our extracted C):** 66 vectors with a 96-bit IV run (39
    valid, 27 invalid), and 39 with another IV length are refused by the
    binding. The 211 AES-128/192 vectors are another primitive, counted and
    not run.
- The strict JSON reader of the ML-KEM KAT suite moved unchanged to
  `Test.Crypto.Vectors.JSON`, shared by both suites.
- The same day, five more files from the same revision:
  - `hmac_sha256` and `hmac_sha512`: 174/174 each. The tag is truncated to
    `tagSize`; a valid tag must be equal and an invalid one must differ.
  - `hkdf_sha256` and `hkdf_sha512`: 86/86 and 83/83. The three
    `SizeTooLarge` vectors of each are refused.
  - `chacha20_poly1305`: 325/325. The 9 vectors with a non-96-bit nonce are
    refused in both directions.
- Wycheproof has no vectors for the plain hashes or SHA-3/SHAKE.
- **Verified (dev VM):** `wycheproof-upstream` (all eight files),
  `vectors-mlkem-kat`, `wycheproof` and `vector-integrity` pass.

### M36E.4 — a non-HACL* oracle for every HACL* runtime primitive (2026-12-15)
- New suite `oracle-symmetric` (`test/Test/Crypto/Oracle/Symmetric.hs`)
  compares each runtime binding with third-party C that shares no code with
  HACL*, and with the Haskell reference:
  - SHA-512 with Monocypher `crypto_sha512` and PQClean `sha512`;
  - HMAC- and HKDF-SHA-512 with Monocypher;
  - HMAC- and HKDF-SHA-256 with RFC 2104/5869 composed in the test over
    PQClean's `sha256`;
  - ChaCha20 and Poly1305 with Monocypher;
  - ChaCha20-Poly1305 with Monocypher's AEAD: equal ciphertext and tag, each
    side opens the other's output, both refuse a flipped tag;
  - SHA3-256/512 and SHAKE128/256 with PQClean `fips202.c`.
- Inputs: lengths around every block size (64, 128, 136, 72, 168), empty
  inputs, HMAC keys longer than the block, HKDF outputs up to 1000 bytes and
  100 random cases.
- PQClean `common/sha2.c` (202a8f96) joins the test stanza (registry role
  `test-oracle`).
- The ISA gate's oracle regex covers the new symbols: Monocypher
  `crypto_sha512`, `crypto_chacha20_`, `crypto_poly1305` and `crypto_aead_`;
  PQClean's `*_inc_` SHA-2 and FIPS 202 entry points.
- `./uv check provenance` now rejects HACL* or mlkem-native runtime C of a
  primitive whose suite compiles no third-party oracle (D06-C condition C3).
  All nine HACL* primitives and ML-KEM-768 name one.
- Open: upstream Wycheproof for the classical primitives (sub-item of
  M36E.4); the CryptoGen C middle leg (M36D.PROV).
- **Verified (dev VM, 2026-12-15):** build without warnings;
  `oracle-symmetric` 8/8, `oracle-x25519`, `oracle-ed25519`,
  `oracle-mlkem-pqclean` pass. Host: provenance passes, and fails with one
  HACL* row's suite blanked (fault control); lint and format pass.
  `./uv check isa-baseline` OK (458 objects, 10 executables; no executable
  but `umbravox-test` holds an oracle symbol).

### Editor toolbar clicks did nothing (fix, 2026-12-15)
- **Finding:** the `tui-paths` toolbar tests had failed since at least
  2026-12-14 and were listed as pre-existing failures of the full run.
- **Defect:** since the complexity refactor 525dc61e (2026-12-04)
  `handlePaneClick` (`src/UmbraVox/TUI/Input.hs`) took the toolbar row from
  the second element of `inputToolbarBounds`, which is the column: a click
  on Bold, Italic, Color, Link or Emoji did nothing, and a click on chat row
  31 (at a 120-column layout) was taken as a toolbar click.
- **Fix:** the row is the first element again. The test "menu down clamps at
  3" was stale (the Identity menu has 8 items, and six presses never reached
  the clamp); it now presses past the end and expects the last index,
  computed from `menuTabItems`.
- **Verified (dev VM):** `tui-paths` (2 s) and all 17 `tui-*` suites pass;
  `unicode` passes alone in 95 s (its 600 s timeout in the full run was
  load).

### M36D.PROV — no shipped code calls a Haskell reference primitive except the AES-256 block function (2026-12-15)
- The Noise handshake hash (`Network/Noise/Handshake.hs`) called the Haskell
  SHA-256 and the safety numbers (`Protocol/QRCode.hs`) the Haskell
  HMAC/HKDF-SHA-256, on public data. Both now call the generated bindings
  (our extracted SHA-256; HACL*'s HMAC/HKDF) behind their unchanged pure
  interfaces (`unsafePerformIO` over deterministic C, the precedent of
  `UmbraVox.Crypto.ChaChaPoly`, M38.4.1).
- The ML-KEM key and ciphertext newtypes moved from the reference
  `UmbraVox.Crypto.MLKEM` to the types-only `UmbraVox.Crypto.MLKEM.Types`
  (re-exported by the reference), so the runtime binding `FFI.MLKEM768`, the
  handshake and PQXDH no longer pull the reference and its Keccak into the
  executables (CryptoGen and its committed output changed together).
- `./uv check mvp-reachability` excludes the SHA-256, HMAC, HKDF and ML-KEM
  references beside Ed25519 and X25519 (9 excluded modules; the shipped
  executables reach 186 in-tree modules, 193 before). Keccak and SHA-512 were
  reached only through them. The AES-256 block function (`FFI.AES256`) still
  computes in Haskell (M36B.12).
- Recompiling `QRCode.hs` exposed two warnings that were already there (an
  unused `foldl'` import, a redundant case alternative) and two unused imports
  in its test: fixed.
- **Verified (dev VM, 2026-12-15):** `./uv build` status 0 (library and
  executables without warnings); suites `noise` (new: mixHash = reference
  SHA-256 on 200 random inputs), `safety-number` (new: runtime = reference
  derivation on 100 random key pairs), `qrcode`, `m11-final`,
  `m11-high-auth`, `m11-noise-dh`, `m11-protocol`, `tui-handshake`,
  `tui-handshake-edge`, `dht-transport`, `pqxdh`, `pqxdh-edge`, `x3dh`,
  `m11-high-pq`, `mlkem`, `oracle-mlkem-pqclean`, `vectors-mlkem`,
  `vectors-mlkem-kat` pass; `./uv check generated-drift` passes. Host:
  provenance, assurance, lint, license, format, workflows, mvp-reachability,
  go vet/test pass.

### M36E.1 — Ed25519 on HACL* Hacl_Ed25519 with our small-order refusal (D06-C, 2026-12-15)
- Compatibility check (pass): HACL*'s verify is RFC 8032 5.1.7 cofactorless
  and refuses y >= p, x = 0 with the sign bit (RFC 8032 5.1.3 step 4, the
  M36E.0 encodings) and S >= L. The one UmbraVOX rule it lacks is the M23.4.1
  refusal of small-order A and R (without it an identity public key verifies
  R = [s]B, S = s for every message; raw `Hacl_Ed25519_verify` accepts that
  forgery, and the suite checks that it does, so the refusal is shown to be
  the adapter's).
- `csrc/hacl/bridge_ed25519.c` (own) defines `umbravox_ed25519_public_key`,
  `_sign` and `_verify` over `Hacl_Ed25519_secret_to_public`, `_sign` and
  `_verify`, refusing the eight small-order encodings first (the list of
  `UmbraVox.Crypto.Ed25519.smallOrderPoints`, compared byte for byte). The
  generated `FFI.Ed25519Extended` (CryptoGen and its committed output) calls
  it: wrong-length keys or signatures give False, a secret key that is not 32
  bytes raises an IOError (every caller passes 32). Ledger entry T10.9.
- The variable-time Haskell reference is an oracle: `./uv check
  mvp-reachability` fails if `umbravox` or `umbravox-headless` imports
  `UmbraVox.Crypto.Ed25519` (or `UmbraVox.Crypto.Curve25519`); the VRF,
  stealth addresses and Relay, which do point arithmetic on it, stay out.
- `csrc/fiat` leaves the library: `bridge_ed25519.c` (a cswap group law
  nothing called) and `ffi_bridge.h` (included by nothing) are removed;
  `fiat_25519_64.c` is compiled into the test binary only, as the ladder
  oracle's field code (role `test-oracle`; no SBOM component any more).
- **Finding (regression test):** "CVE-1" (variable-time Ed25519 scalar
  multiplication) was tested by reading `csrc/fiat/bridge_ed25519.c` for a
  cswap. **Vulnerability:** nothing called that file; the runtime binding
  computed with the Haskell reference, so the test passed while every runtime
  signature was variable time. **Fix:** this change (runtime is HACL*); the
  test now checks the binding's foreign imports, that it does not import the
  reference, and that the adapter calls `Hacl_Ed25519_*`. **Verified:**
  `audit-regression` passes; the ISA gate checks the symbol binding.
- **Finding (vector file):** `test/vectors/rfc/ed25519-rfc8032.json` held a
  TEST 2 signature of 129 hex digits whose second half is not RFC 8032's;
  `hexDecode` drops an odd trailing digit, so it decoded to 64 wrong bytes.
  Its user is the fuzz seed script. **Fix:** the RFC value, with
  `test/vectors/SHA256SUMS` updated. **Verified:** runtime, Monocypher and
  reference all produce the RFC value (`oracle-ed25519`); `vector-integrity`
  passes.
- **Not upstream Wycheproof:** `test/vectors/wycheproof/*.json` are local
  Wycheproof-format files of three or four cases (documented in
  `nix/oracles/wycheproof-pin.json`); the suite `wycheproof` now also runs the
  EdDSA file on the runtime binding. Vendoring the upstream ed25519, x25519
  and aes_gcm files is a TODO M36E.4 item.
- **Verified (dev VM, 2026-12-15):** `./uv build` status 0, no library
  warning; suites `oracle-ed25519` (81 checks), `wycheproof`, `ed25519`,
  `vectors-ed25519`, `differential-fiat-vs-cryptogen`, `oracle-x25519`,
  `audit-regression`, `regression`, `x3dh`, `pqxdh`, `pqxdh-edge`, `noise`,
  `m11-noise-dh`, `double-ratchet`, `sender-keys`, `sender-keys-edge`,
  `group-session`, `protocol-group`, `dht-record`, `dht`, `presence`,
  `identity-pin`, `identity-store`, `identity-startup`,
  `bridge-signal-registration`, `tui-handshake`, `signal-compat`,
  `signal-wire-compat`, `m11-high-pq`, `vector-integrity` pass. Host:
  provenance, assurance, lint, license, format, workflows, mvp-reachability
  (5 excluded modules absent), sbom (47 components), go vet/test pass.

### M36E.2 — X25519 on HACL* Hacl_Curve25519_51; the csrc/fiat provenance finding (D06-C, 2026-12-15)
- `csrc/hacl/bridge_x25519.c` (own) defines `umbravox_x25519` and
  `umbravox_x25519_base` (the ABI of the generated binding
  `UmbraVox.Crypto.Generated.FFI.X25519`, unchanged) over the portable
  `Hacl_Curve25519_51_scalarmult` / `_secret_to_public`; `Hacl_Curve25519_51.c`
  moved from the test stanza into the library. Ledger entry T10.8.
- The former runtime ladder `csrc/fiat/bridge_x25519.c` is the test oracle
  `csrc/oracle/ladder_x25519.c` (symbols `ladder_oracle_*`, no zero-output stub
  mode); `BridgeX25519.hs` (its unused probe module) is removed. Monocypher's
  `crypto_x25519` (077a010, compiled from `contrib/oracles/src/monocypher`) is the
  third-party non-HACL* oracle (D06-C C3). Suite `oracle-x25519` compares the
  runtime, Monocypher, the ladder and the Haskell reference.
- **Finding (provenance):** `csrc/fiat/fiat_25519_64.c` is labelled fiat-crypto
  v0.0.9 output and was documented as Coq-verified, but its functions are
  `fiat_25519_mul`/`square` (upstream: `carry_mul`/`carry_square`), it has a
  hand-written `mul64` helper, its carry propagation was fixed by hand
  (29a6af86), its header calls itself a stub, and no checksum or upstream copy
  was ever recorded. **Vulnerability:** the runtime X25519 ran on field code of
  unverified origin under a verified label; the SBOM named it
  `pkg:github/mit-plv/fiat-crypto@v0.0.9`. **Fix:** the runtime X25519 is HACL*
  (above); the registry gives the file origin `unverified` (role `link-probe`);
  the SBOM lists `unverified` files by their own hash and never under the
  claimed package; docs corrected (VERIFIED-C, charter, CRYPTO-SAFETY, LICENSING,
  SBOM, the READMEs). Settling it is TODO M36E.2a. **Verified:** provenance and
  SBOM gates pass; the regenerated SBOM holds `unverified-fiat_25519_64` and no
  fiat-crypto component.
- **Verified (dev VM, 2026-12-15):** `./uv build` status 0, no warning in the
  library (the generator's unused `Word32` import in `FFI/X25519.hs`, exposed when
  the module recompiled, is removed in CryptoGen and in the committed output);
  `./uv check generated-drift` passes; `./uv check isa-baseline` OK (451
  objects, 10 executables; new rules: the X25519 FFI entry points are defined
  once by the adapter, which references `Hacl_Curve25519_51_*` and no field
  code or oracle; Monocypher and the ladder only in `umbravox-test`); suites
  `oracle-x25519` (44 checks: RFC 7748 5.2 and 6.1 vectors and the 1- and
  1000-iteration values on all four legs, low-order points, 96 edge cases, 300
  random pairs, 100 base points, length checks), `vectors-x25519`,
  `differential-fiat-vs-cryptogen`, `ed25519`, `x3dh`, `noise`,
  `double-ratchet`, `m11-high-pq`, `wycheproof` pass. Its first run failed on
  vector 2 on all four legs alike: a mistyped constant (one hex digit dropped,
  which `hexDecode` accepts); the suite now checks the length of every vector
  constant. A clean full `./uv test` is open (TODO: "Full ./uv test is not green").

### M36E.3 — ChaCha20-Poly1305 off EverCrypt; no AVX and no cpuid anywhere (D06-C C2, 2026-12-15)
- `csrc/hacl/bridge_chacha20poly1305.c` calls the portable
  `Hacl_AEAD_Chacha20Poly1305_encrypt/decrypt` directly (same ABI, same
  M38.4.1 constant-time decryption inside HACL*). Removed from the tree and
  the cabal file: the EverCrypt dispatch (`EverCrypt_AutoConfig2`,
  `EverCrypt_Chacha20Poly1305`, `EverCrypt_Cipher`, `EverCrypt_Error.h`), the
  six SIMD128/AVX2 units with their headers, `libintvector.h`,
  `internal/Vale.h`, `Hacl_Spec.h`, `evercrypt_targetconfig.h`,
  `umbravox_avx2_{begin,end}.h` and `cpuid-x86_64-linux.S` (the library has
  no asm-sources left). `config.h` defines nothing now. The provenance
  vendor check no longer accepts the AVX2 include pair as an insertion.
- `scripts/check-isa-baseline.sh`: no AVX/VEX in any object (the three-unit
  allowlist is gone), no cpuid/xgetbv in any C object, the removed files
  must stay removed, no source may include or call EverCrypt, no executable
  may hold an EverCrypt or SIMD-unit symbol, and the portable AEAD and its
  bridge are each built once.
- **Verified (dev VM, 2026-12-15):** `./uv build` status 0, no compiler
  warning; `./uv check isa-baseline` OK (445 objects, 10 executables; the 15
  objects of removed sources and the delisted `generated/mlkem768.o` reported
  as leftovers); suites `chacha20`, `poly1305`, `noise`, `double-ratchet`,
  `ratchet-persist`, `audit-ct`, `audit-regression`, `m11-high-crypto3`,
  `m11-protocol`, `m11-final`, `m11-high-remaining`, `mcdc`, `wycheproof`,
  `differential` (12/12) and `differential-hacl-vs-cryptogen` (11/11) pass;
  group `differential-oracle`: the ChaCha20-Poly1305 RFC 8439 2.8.2 vectors,
  negative, metamorphic and fuzz suites pass, the group fails only on
  `differential-kyber`, whose trace file was never generated (TODO M34.2,
  unchanged by this work). Host gates: provenance (with a fault control:
  an AVX2 include inserted into `Hacl_Chacha20.c` fails it), assurance,
  lint, license, format, workflows, mvp-reachability, go vet/test. A clean
  full `./uv test` is still open (TODO: "Full ./uv test is not green").

### M40.46/M40.47 — SIGILL on every HMAC-SHA-512 FFI call (resolved)
- **Finding:** `umbravox-test hkdf` (and `x3dh`, `random`) died with exit
  132 on the build host. Kernel log: `trap invalid opcode ip:ba5671 … in
  umbravox-test`; the instruction was `c5 f9 ef c0 vpxor %xmm0,%xmm0,%xmm0`,
  the second instruction of `Hacl_HMAC_compute_sha2_512`. The executable
  contained 9,237 VEX-encoded instructions across scalar C (HMAC, SHA-2,
  SHA-3, fiat X25519/Ed25519 bridges): GCC auto-vectorization under the
  package-wide `-mavx -mavx2` cc-options. The host vCPU (nested QEMU on a
  Westmere-class Xeon E5620) has no AVX.
- **Vulnerability:** availability — any x86-64 CPU without AVX crashed at
  the first HACL call (identity unlock, X3DH, CSPRNG reseed). Secondary
  assurance defect (A41): M40.46 removed the flags from `UmbraVox.cabal`
  but GHC's recompilation check for C sources is mtime-only, so the
  persistent `/cache/dist-newstyle` kept the AVX objects and the "fixed"
  build still crashed. An earlier object scan grepped for `ymm` and missed
  VEX-encoded `xmm` instructions.
- **Fix:** (1) `vm-init.syncCSourceFlags` hashes the flag-bearing cabal
  stanzas and touches `csrc/` when they change (unit test
  `tools/cmd/vm-init/main_test.go`); (2) the three AVX2 translation units
  (`Hacl_Chacha20_Vec256.c`, `Hacl_AEAD_Chacha20Poly1305_Simd256.c`,
  `Hacl_MAC_Poly1305_Simd256.c`) enable the ISA per file through the
  project-owned `csrc/hacl/umbravox_avx2_{begin,end}.h` (`#pragma GCC
  push_options` + `target("avx2,avx,bmi,bmi2")`), compiled successfully
  with the baseline cc-options; (3) `bridge_chacha20poly1305.c` arms
  `EverCrypt_AutoConfig2_init()` before dispatch (previously the SIMD
  paths were only reachable if an AES-GCM call had run first); (4) new
  `./uv check isa-baseline` gate (`scripts/check-isa-baseline.sh`) scans
  every built object and fails if VEX appears outside the four runtime-
  gated objects, plus source rules (no global `-mavx*`/`-march=`, pragma
  only in the project header, dispatch gates present).
- **Verified (dev VM, 2026-12-04):** `./uv build` clean (only the
  GHC-42258 unused-packages notices); objects containing VEX: exactly
  `aesgcm-x86_64-linux.o` (Vale) + the three AVX2 TUs; zero in every
  other C object and every Haskell object; `Hacl_HMAC_compute_sha2_512`
  prologue is plain `push`/`mov`; suites `hkdf`, `random`, `x3dh`,
  `chacha20`, `poly1305`, `keccak` pass (exit 0); no kernel trap lines.
- **Consequence surfaced (T09, threat-model gap 8):** with the SIGILL gone
  the core run reaches the ratchet suites, which fail on this host because
  the interim C AES-256-GCM (Vale) requires AVX + MOVBE + AES-NI +
  PCLMULQDQ and the host vCPU lacks AVX/MOVBE. Decision needed; see T09.

### UVX-SEC-001 (M40.88) — cryptographic oracle test assurance failure (issue #1)
- **Accepted (owner directive, 2026-12-13; full record and the directive
  verbatim in `doc/UVX-SEC-001-ORACLE-ASSURANCE.md`):** GitHub issue #1,
  "Negative Wycheproof harnesses count native crashes as expected rejections"
  (reported by `jiliheng0123` on 2026-12-02), is a confirmed P1 assurance
  defect of the vendored liboqs Wycheproof harness
  (`contrib/oracles/src/liboqs/tests/`), inherited from upstream liboqs.
  Production release stays blocked until it is remediated and independently
  reviewed; the application remains a developer preview.
- **Baseline (WP-01, 2026-12-13).**  UmbraVOX at `9be47d34`; the three
  affected files are byte-identical to the reported revision `a6964884`.
  The vendored liboqs tree is upstream `f986aea60a9f` unmodified: all
  6,662 files carry the path and blob id of that revision.  The Wycheproof
  corpus is pinned to `032b56abd136` but is fetched over the network at test
  time and never hashed.  `contrib/oracles/vm-primitive-oracle-suite.nix`
  builds liboqs with `OQS_BUILD_ONLY_LIB=ON`, so `tests/vectors_kem` and
  `tests/vectors_sig` are built by nothing; no `./uv` command, gate, suite,
  script or workflow runs the Python harness; the dev VM has no Python or
  cmake.  `nix/oracles/liboqs-pin.json` records the branch name `main`.
- **Findings .01-.11 confirmed at `9be47d34` by source examination**
  (line references in the record): `assert result.returncode != 0` for
  invalid ML-KEM vectors; verification and signing branches that pass on
  nonzero exit without the specific diagnostics, or on zero exit without a
  completion record (the native tool prints the *expected* `testPassed`);
  `"k: " in stdout` as the whole criterion for decapsulation without a known
  answer; one `EXIT_FAILURE` for structural, cryptographic and internal
  failures alike, and exit 0 for an unknown operation name; private-key
  expansion that ignores the exit status; no subprocess timeouts; 60 vectors
  silently omitted by `else: continue`; zero-string substitution for missing
  fields; disabled algorithms skipped.  .11 (invalid hex characters become
  zero nibbles) is in the source but not reachable from the pinned corpus.
- **Not demonstrated:** no production compromise, and no native crash on a
  real vector — nothing here could build or run the native programs.
- **Historical evidence (directive section 14):** none depends on the
  harness; the F* and Coq gates, the Haskell `wycheproof`, `vectors-*` and
  `differential-*` suites and the extraction gates are unaffected.  The
  subprocess and expected-failure logic of UmbraVOX's own oracle tooling is
  the separate audit WP-11 (finding .10).
- **Upstream (2026-12-13):** liboqs `main` at `b1cbbb105ca2` still contains
  the logic; it entered with `94662d924ecd` (PR #2373) and `e0de251b6b43`
  (PR #2378); no upstream report or fix was found.  Filing it is the owner's
  action.
- **Remediation (WP-02 to WP-14, 2026-12-13/14; record sections 6, 9 and
  10):** native outcome contract (seven outcomes, exit statuses 0 to 6,
  completion and comparison flags) in `oqsvec_result.h`;
  `wycheproof_outcome.py` supervises every native process and classifies on
  the contract, never on an exit status, without `assert` statements;
  regression matrix RT-01 to RT-40 (60 self-tests with subprocess doubles,
  controlled native integration and fault-injection controls); the pinned
  Wycheproof corpus vendored (21 files, 2,517 vectors) and executed in debug,
  release, ASan+UBSan+LeakSanitizer and UBSan builds; mandatory gate `./uv
  check oracle-assurance`, part of `./uv check` and of the nightly workflow.
- **Verified in the dev VM (component results, not the gate):** `cabal build
  all` clean; oracle gate run of record 2026-12-13, 18:40 to 18:51 UTC:
  manifest 6,665 of 6,665, self-test 60 of 60 for 8 algorithms, per native
  build 3,163 cases executed, 3,151 passed, 0 failed, 12 deviations (D1), 0
  skipped; exit 1 from D1 alone. `./uv build` passed through the wrapper
  (20:18 to 20:20 UTC). `./uv test` and `./uv check` have not yet run through
  the wrapper on the committed tree.
- **Cross-oracle audit (WP-11):** 4 HIGH, 18 MEDIUM, 13 LOW. Corrected: H1-H4,
  M4, M9-M12, M14-M17; M1 and M2 on 2026-12-14 (which exposed D7-D10, all
  corrected the same day: a forged ratchet message zeroed the receiver's
  keys, ML-KEM decapsulation raised on a short ciphertext, the trusted-key
  loader read non-hex keys as zeros, a mis-encoded X25519 test vector).
  M5, M6, M7, M8 and M18 corrected 2026-12-14 (`microsocks` in the dev
  image; `differential-oracle` red until the Kyber trace generator, M13,
  is corrected and run). Open: M3 (closes with the extractions); M13
  deferred.
- **Defects found on the way:** D2 corrected (the pure-Haskell ML-KEM-768 was
  not FIPS 203: 0 of 386 known answers matched, 386 of 386 now; new suite
  `vectors-mlkem-kat`). Open: D1 (liboqs signs with out-of-range ML-DSA secret
  keys), D3 (`mlkemEncaps` has no range check), D4 (= item 11), D5
  (intermittent stall of a `required` suite, item 13).
- **Wrapper gates on the committed tree `011f9ca1` (2026-12-14):** `./uv
  build` passed. `./uv test` failed with known failures only (149 suites,
  28.5 minutes, 3,781 passed; FAIL: eight `tui-paths`, `unicode` at the 600 s
  bound (D5), `app-startup` (D4); SKIP: `socks5-live`). `./uv check` failed
  with known failures only (complexity: the four pre-existing entries;
  assurance matrix: `doc/assurance-roadmap.md` missing; SBOM not generated;
  `oracle-assurance`: 3,163 cases per build, 3,151 passed, 0 failed, 12
  deviations, all D1, clean source revision); lint, format, license, ISA
  baseline, generated headers, generated drift and extracted drift passed.
  Details: the directive record, section 9 items 12 and 19.
- **Owner decisions of 2026-12-14** (`doc/recovery/OWNER-DECISIONS.md`): D1
  allowlisted deviation with a warning; D3 check now in Haskell and in the
  extraction; D4 ephemeral development profile, tests of both paths; D5
  timeboxed before the charter work; T02 direction scrypt; the open audit
  findings fixed before the production MVP; the owner files the upstream
  report (`doc/upstream/liboqs-D1-issue.md`). None is implemented yet.
- **D1 implemented (2026-12-14):** the allowlist by vector, operation and
  outcome with the mandatory warning; `./uv check oracle-assurance` in the
  dev VM: 61/61 harness tests per build and mode, corpus 3,163 executed,
  0 failed, 12 accepted deviations per build, `PASS WITH ACCEPTED
  DEVIATIONS`, wrapper exit 0 (source `e2b08f17+dirty`, the change itself).
  D6 points 1–4 corrected the same day (Coq 25/25 checked in the dev VM).
- **D3 implemented in Haskell (2026-12-14):** `mlkemEncaps` rejects a key
  that fails FIPS 203 section 7.2 (`Nothing`); PQXDH and `pqEncrypt`
  propagate it; the KAT suite requires the rejection of the 100
  non-reduced corpus keys. `./uv test`: the known failures only.
- **State of this entry:** remediation in the tree; production release stays
  blocked. Open: (a) implementing D4, D5 and T02, the D3 check in the
  extracted ML-KEM-768, and the audit fixes;
  (b) the hosted run of the gate; (c) the upstream report (owner) and WP-15,
  which must accept the D1 allowlist.
  See "Known open work" item 12. Handoff notes:
  `doc/recovery/HANDOFF-2026-12-14.md`.

## Tests added (must pass through `./uv` before any claim)

| Suite | Coverage |
|---|---|
| `vectors-mlkem-kat` | pure-Haskell ML-KEM-768 against 386 known answers of the pinned Wycheproof corpus (100 key generations, 133 encapsulations, 153 decapsulations, 22 implicit rejections); a missing input file is a FAIL |
| `./uv check oracle-assurance` (gate, not a suite) | vendored liboqs x Wycheproof: native outcome contract, subprocess doubles, fault-injection controls, sanitizer builds, offline pinned corpus; non-zero on any failure, skip, timeout or documented deviation |
| `build-profile` | allowlist/exclusion invariants, profile-aware gate |
| `mvp-gate` | default config valid; PEX, Swing/Promiscuous, PEX discovery rejected in strict builds |
| `identity-startup` | first launch creates store, restart preserves identity and contacts, wrong passphrase fails closed |
| `identity-pin` | fingerprint shape/parse/equality, invitation sign/verify/tamper/URI/bounds |
| `identity-store` | create/unlock/restart, wrong passphrase, contact persistence, tamper/truncate/oversize, 0600, no plaintext secret |
| `protocol-group` | initial state, roster codec/tamper, update/replay/fork/bad-signature/cross-group, role rules, owner invariant, key substitution, duplicates |
| `group-session` | context codec, roundtrip, tampered wire, wrong epoch, removed member, cross-context distribution, decode rejects |
| `dht-record` | record sign/verify/freshness/replay, opaque keys, authenticated DHT store/find, raw/expired/replay rejection |
| `rendezvous` | register/lookup, bad signature, namespace, expiry, replay, quota, rate limit, malformed, unknown key, pruning |
| `rendezvous-client` | endpoint payload codec, strict frame header parsing (magic/version/size), lookup frame decode, untrusted-record re-verification (namespace/signature/freshness/tamper) |
| `chat-groups` | create from verified contacts, unverified rejected, invite/remove epoch advance, rekey hash change, duplicate invite, unknown group |
| `mdns` | DNS-SD wire format, no display name, compression bounds, TXT/SRV codecs, ambiguous/bad TXT rejection, discovery flow, peer cap/prune, ephemeral id |
| `chat-contacts` | repository add/lookup/duplicate/remove/verify/bound |
| `dht` | updated to require signed records for `Store`/`FindValue`; raw-store rejection; pubkey codec round-trip |
| `dht-record` | … plus presence announce/publish/resolve (owner pinning, unknown capability) and NodeId↔key binding (match recorded, mismatch dropped, unauthenticated preserves learned key) |
| `dht-transport` | payload/frame codecs and rejections, identity binding, pooled session reuse, undialable nodes, stale-session retry, spoofed sender drop, store cap, non-DHT termination, misconfigured identity refusal |
| `dht-service` | address/bootstrap-spec parsing and rejections, fail-closed start, identity/state binding, idempotent stop, port reuse, real TCP loopback Ping/Pong through Noise IK |
| `bridge-signal-registration` | envelope/protobuf registration crypto (happy path, bad MAC, bad ciphertext length); loopback provisioning WebSocket with the server's first frame delivered separately, coalesced with the 101 response, and split across the header boundary; every exchange under a 60 s bound (M40.61) |
| `dht-adversarial` | AT-13: 48-identity Sybil flood (forged claims dropped, only bound records retained), 5,000-node routing flood within structural bound, store cap saturation (full store retains nothing), 8-node ring lookup, eclipse by a lying sole neighbour asserted and honest path restored |
| `tui-sim-settings-edge` | … plus DiscDHT toggle on the Discovery tab starts/stops the DHT node (enabled flag, source set, service registered/stopped) |

Registered as `./uv test secure-mvp` (fail-closed: every listed suite must
pass; a missing capability is a red gate, not a skip).

## Known open work

0. **MVP scope reduced by S1/S2 (owner, 2026-12-15).** Live groups and the
   private/project rendezvous service move to release R3.1 and are excluded
   from the MVP profile until then (TODO M45.0 before the MVP, M45.1/M45.2
   after it). Nothing is dropped; the items below that concern groups or
   rendezvous apply to R3.1.

1. D06-C extraction (BLOCKED; release gate; owner decision 2026-12-15, which
   supersedes D06-B for the MVP). Before the MVP: ML-KEM-768 on portable
   mlkem-native (T13, TODO M36E.8); the check that VRF is unreachable (T14,
   M36E.9); the identity store's known weakness stated (T15, M36E.10); the Ed25519 compatibility check and the switch to
   `Hacl_Ed25519` (or its own extraction) (done 2026-12-15, M36E.1); (done 2026-12-15, M36E.2: X25519 from
   the csrc/fiat ladder to `Hacl_Curve25519_51`); (done 2026-12-15, M36E.3: ChaCha20-Poly1305 off
   EverCrypt to the portable `Hacl_AEAD_Chacha20Poly1305`); a non-HACL* oracle suite for each HACL*
   primitive and the provenance role that requires it (C3); the T10 ledger
   entry; stage 5 of every own chain. **Backfill after the MVP (C5):** our own
   extraction of SHA-512, ChaCha20, Poly1305, ChaCha20-Poly1305, Keccak/SHA-3,
   HMAC, HKDF, X25519, Ed25519 and ML-KEM-768 (replacing mlkem-native), each
   replacing the third-party code at parity (C4), and
   the re-verification of HACL* from source until then (T10 a), ending in
   the closing gate M36E.BF.16: no third-party cryptographic code in any
   shipped executable (end state, `OWNER-DECISIONS.md` D06-C).
2. DHT transport wiring (`DHT.Transport`, `DHT.Service`, Discovery/TUI
   start-stop) **compiles** in the Dev VM since the M40.47 rebuild (first
   clean full build of library, 8 executables and the 173-module test suite).
   Since M40.50 the application presence hook (owner secret, stored
   contact capabilities, advertised endpoints, optional rendezvous leg),
   the rendezvous-only timer and fingerprint-based `connectToContact`
   are wired (see MVP-NET-DHT above).  Remaining: a settings dialog for
   bootstrap nodes / advertised endpoints / rendezvous target (today
   environment data only, M24.5.1), eclipse/Sybil stress with ≥ 8
   simulated nodes, and publication of the corrected builder seed: the
   restricted-network builder path is verified with it (M40.74), but a
   fresh checkout still downloads `v0.5.0`, which predates the proxy
   routing, until `./uv vm seed-publish seed-2026.12.05` has run with
   the owner's token and `builderVersionDefault` has moved.
8. **First per-suite run of the core matrix (137 runs over 129 suites, dev
   VM, 2026-12-04, after the M40.47 SIGILL fix; superseded by the two
   130-suite runs of 2026-12-05 under M40.71):** 90 green, 47 red. The red set splits into
   (a) the AES-256-GCM availability cascade (threat-model gap 8 / T09):
   `double-ratchet`, `ratchet-persist`, `security`, `fuzz`, `integration`,
   `export`, `chat-session`, `pq-wrapper`, `sender-keys(-edge)`,
   `signal-compat`, `signal-wire-compat`, `identity-store`, `group-session`,
   `tui-paths`/`tui-actions`, `regression*`, `m11-*`, `audit-*` — every one
   of these reaches `GCMFFI` through DoubleRatchet / SenderKeys / PQWrapper /
   Identity.Store / Storage.Encryption / Export; (b) genuine defects that
   the SIGILL had hidden, fixed under M40.48: HKDF differential compared
   SHA-256 (reference) with SHA-512 (FFI `hkdf`) and "diverged" on every
   vector; `parseHostPort` rejected every bracketed IPv6 bootstrap spec;
   the rendezvous/DHT-presence endpoint payload decoder assumed a six-byte
   magic while `"UVEP1"` is five bytes (nothing could ever be decoded);
   mDNS `parseIdTXT` returned the 64-character hex text where 32 key bytes
   were required, so every announcement — including our own — was rejected
   (`mdns`, `regression-net`, `fuzz-inputs`); same-epoch group forks were
   reported as `EpochNotMonotonic` instead of `ForkDetected` (state now
   records the parent roster hash); the contact-bound test reused an
   existing one-byte fingerprint; the provider-catalog count was stale after
   the UmbraClaw manifest (13 → 14).  **Verified by the matrix runs of
   2026-12-05 (M40.71):** all ten suites are green; the 37 suites still
   red are each named as the AES-256-GCM availability cascade.
   **Since M40.87 (2026-12-13) that cascade is gone on this host:**
   every one of those 37 suites that ran in the group run of the
   M40.87 entry is green, except `tui-actions` (one stale expectation,
   fixed there) and `tui-paths` (eight open failures, item 10).
3. AT-01–16 adversarial integration on installed artifacts (MVP-09).
4. Independent review (MVP-11) — cannot be performed by an AI.
5. TUI group journeys are command-driven (menu + prompt); a dedicated
   group roster overlay and invitation QR flow are follow-up UI work.
6. The 187-line pre-existing `check lint` debt is cleared (all >120-char
   lines in `src/` and `test/` wrapped; `check lint` passes on the host
   binary). Compile verification is complete: the M40.47 rebuild compiled the
   whole tree with zero code warnings except ten pre-existing ones in files
   not yet touched (X3DH, PQXDH, KeyStore, Relay, Handshake,
   Bridge/Signal/Registration) — cleaned under M40.51–M40.60: `./uv build`
   reports no compiler warning — **for the modules it recompiled**; the
   generator and one test module still carried warnings until M40.71, and
   only a from-scratch build can show the whole tree (not yet done).
   The builder VM OOM-killed the host on 2026-12-04 (75% of
   MemTotal, no override); `UMBRAVOX_VM_MEM_MB`/`UMBRAVOX_VM_CORES` were
   added to `vmctl.ResolveResources` and the build restarted at 12 GiB.
7. `doc/recovery/MVP-09-ACCEPTANCE-REGISTER.md` maps AT-01–16 to current
   suites and lists the gaps; it is a DRAFT until regenerated from a real
   run with the candidate hash.
9. T09 portable verified AES-256-GCM (M36B.10; release gate, threat-model
   gap 8): F* layer in progress (M40.65–M40.79).  Verified and in the
   gate: `Spec.UIntFacts`, `Spec.AES256`, `Spec.AES256KAT` (encryption
   and decryption known-answer tests, M40.75; field-product checks,
   M40.76), `Spec.GaloisField` (M40.77) and `Spec.GCM` (M40.79); the
   implementation modules `Impl.AES256GCM.Sbox`, `Impl.AES256GCM.AES`
   (the block cipher), `Impl.AES256GCM.CT` (M40.76) and
   `Impl.AES256GCM.GF128` (the GF(2^128) multiplier, M40.77),
   `Impl.AES256GCM.SpecAux` (the GCM lemmas, M40.82),
   `Impl.AES256GCM.Buf` (the generic Low* buffer loops, M40.82) and
   `Impl.AES256GCM.Low` (the buffer-level key schedule and block
   cipher, M40.83) and `Impl.AES256GCM.GCM` (the buffer-level GCM:
   counter increment, GHASH and counter mode, M40.84; hash subkey,
   tag, constant-time tag comparison and the top-level authenticated
   encryption and decryption, M40.86; the module is complete); the
   gate discovers 44 modules.
   Known-answer tests of the GCM specification (two published vectors
   and a corrupted tag): `Spec.GCMKAT`, verified (M40.79).
   to end (M40.86); its heaviest queries pass near the module's
   solver limit.  **Since M40.87 (2026-12-13) it is extracted with
   KaRaMeL, linked as the runtime AES-256-GCM and tested** (the
   M40.87 entry): the first of the twelve charter primitives with the
   complete D06-B chain.  Open after it: a single cold gate run of all
   nine `Impl.AES256GCM.*` modules with the final `Api` file (the
   evidence is a cold 8 of 9, and `Api` against the checked modules of
   that run); the eleven other primitives are not extracted from our
   own specifications; the throughput of the extracted C (about
   0.10 MB/s on the build host; the work order asks for at least
   1 MB/s on one code path); the Low* index cleanup (twenty-five
   definitions are not Low* and bring the krmllib int32 runtime into
   the TCB); a constant-time gate at the C level (the extracted C is
   constant time by construction and review, not by a theorem or a
   scanner); a complete `./uv verify` is still not green
   (`Spec.ChaCha20`, `Spec.ChaChaPoly`, `Spec.Ed25519`,
   `Spec.Ed25519Extended` fail; not repeated after M40.79);
   cache-poisoning control in `Tools.FstarVerify`; independent review.
10. The default `required` test group on this host ran to its end in
   the wrapper on 2026-12-13 (149 suites, 27 minutes; the M40.86 run
   was cut in its 137th suite).  Still red in it, none
   from M40.87: `tui-paths` (eight failures, recorded under M40.86);
   `unicode` when its suite stalls in a group run (item 13); `app-startup`, `process boot restart
   preserves fingerprint` (item 11); `dht-transport` failed in one
   group run (the session VM, 3/6) and passed in another and alone
   (cause not known, not bisected; M40.87 changes nothing under
   `Network/`).
   On the M40.88 tree (2026-12-13) the group ran in 2,267 s with 3,781 tests
   passed and 11 FAIL lines: the eight, item 11, and two suites at the bound
   (item 13).
11. `app-startup`: a child process that boots with the default
   configuration gets a new random identity every time, because
   `initializeLocalIdentity` keeps the identity in the storage
   handle's memory only (since M17).  **Decided 2026-12-14 (D4):** the
   development profile stays ephemeral by default (as M41 decided); the
   test that expects the pre-M17 plaintext `identity.key` is replaced by
   tests of both paths: without a store a new identity on each boot and no
   key on disk, with the encrypted store the identity survives restarts.
   Implemented 2026-12-14: the startup child boots through
   `initializePersistentIdentity`; `testProcessRestartEphemeralIdentity`
   and `testProcessRestartStoreIdentity` replace the stale test (the second
   also checks that a wrong passphrase fails closed); `app-startup` passed
   in the dev VM.  Related (T02, decided the same day): the store's
   passphrase derivation moves from HKDF-SHA256, which has no work factor,
   to scrypt.
12. **UVX-SEC-001 (M40.88; `doc/UVX-SEC-001-ORACLE-ASSURANCE.md`):** the
    vendored liboqs Wycheproof harness counts abnormal and unrelated native
    failures as expected rejections (GitHub issue #1).  Accepted 2026-12-13
    as P1; production release is blocked until the remediation of directive
    UVX-SEC-001 is complete and independently reviewed.      Remediated in the tree on 2026-12-13/14 (WP-02 to WP-14; see the entry
    above); the gate `./uv check oracle-assurance` is part of `./uv check` and
    exits non-zero until the D1 allowlist (decided 2026-12-14) is implemented.
    The wrapper gates ran on the committed tree on 2026-12-14 and are red
    with the known failures only (M40.88 entry). Open: implementing the
    decisions of 2026-12-14; the hosted run of the gate; the open audit findings (M3, M13; M1, M2, M5,
    M6, M7, M8 and M18 corrected 2026-12-14); the upstream report; WP-15. Handoff notes:
    `doc/recovery/HANDOFF-2026-12-14.md`.
13. **Intermittent stall of a `required` suite (finding D5 of
    `doc/UVX-SEC-001-ORACLE-ASSURANCE.md`, section 10.3; not from M40.88).**
    In some group runs the thread of one suite stops making progress until the
    harness abandons it at the 600 s bound (a named FAIL); the suite differs
    from run to run (`tui-paths`, `unicode`, `m11-high-sc2`,
    `vectors-mlkem-kat`, `identity-startup`, `chat-groups`) and passes alone.
    Not garbage collection (the `-S` run: 2.84 million collections, 87 s in
    total), not the number of capabilities (`-N1`), not the log on the 9p
    share. A run of the M40.88 tree with the test log on guest-local tmpfs
    (2026-12-14) stalled again, in `unicode`. The cause is not established.
    Next step: a run with `+RTS -l` and the eventlog read at a stall. Not
    fail-open, but the gate is non-deterministic until it is corrected.
    Owner decision 2026-12-14: timeboxed investigation before the charter
    work; carried as a documented defect if the timebox runs out. In the
    wrapper run of 2026-12-14 it stalled in `unicode`. Timebox result
    (2026-12-14): `unicode` alone passes in 115 s, in the group it exceeds
    600 s, so earlier suites leave state that slows it; no eventlog reader
    in the VM. Carried as a documented defect; next steps (bisection, or an
    eventlog reader in the dev image) in the directive record, D5.
14. **Proof-evidence gates fail open (finding D6 of
    `doc/UVX-SEC-001-ORACLE-ASSURANCE.md`, section 10.3; found 2026-12-14).**
    The Coq Makefile turns every `coqc` failure into a `SKIP` line and
    succeeds, so the `cmd_check` Coq gate, `check-external-evidence.sh` and
    `./uv exec make -C test/evidence/formal-proofs/coq` pass without a
    proof being checked; `./uv evidence --fast` runs that script (and
    `coqc`) on the host; the script exits after its first PASS line
    (`((PASS++))` under `set -e`); unavailable checks are `SKIP`. No gate
    run could tell a checked Coq file from a failed one. **Corrected
    2026-12-14 (points 1–4):** no SKIP, the external evidence runs in the
    dev VM only, every unavailable check fails, the F* admit scan ignores
    comments only. Dev-VM run: Coq 25/25 files checked by `coqc`, primality
    certificate 2/2, F* admits 0, vectors 8 files. **Point 5 corrected
    2026-12-14:** the fast gate runs the comment-aware ledger and hygiene
    scripts instead of greps; the ledger records all 46 `assume val` (34
    active, 12 discharged stubs), the nine `Spec.MLKEM768` declarations,
    two in-body assumptions (MK-B2, `mlkem_correctness`, is false as stated
    and must be restated) and nine Coq axioms/parameters. `./uv evidence
    --fast` passes.
15. **D06-B SHA-256, the second charter extraction (2026-12-14/15).**
    `Impl.SHA256.{Core,SpecAux,Low,Api}` (Low*, `Api.sha256` proved equal to
    `Spec.SHA256.sha256`) verified with the F* gate's flags by the draft
    runner, each module on the command line (run 9, 2026-12-15: 15, 43, 194
    and 141 queries, none failed), and listed in `verifiedImplModules`
    (commit 55b38c4e).  **Runtime switch (2026-12-15):** KaRaMeL bundle
    `Impl.SHA256.Api` in `scripts/fstar-extract.sh` (no new "not Low*"
    declarations; `internal/FStar.h`/`Prims.h` are optional per bundle, the
    SHA-256 bundle uses no krmllib integer helpers); `pad_last`,
    `pad_blocks`, `bit_len` and `sha256_kb` made `private` so the public
    header exports only `Impl_SHA256_Api_sha256`; adapter
    `csrc/extracted/sha256.c` (same `sha256_hash` ABI, scratch zeroed)
    replaces `csrc/hacl/bridge_sha256.c` (removed); HACL*'s
    `Hacl_Hash_SHA2_hash_256` stays linked (SHA-512/HMAC/HKDF) and is a
    test oracle; ISA-baseline rules for the two objects.  Dev-VM results:
    extraction and `--check` rc=0 (krmllib unchanged); codegen and
    `--check` rc=0; build 0 warnings, 0 errors; `extracted-sha256` passed
    (known answers 7/7, differential against the Haskell implementation
    and HACL* over lengths 0..300 and 200 random lengths, buffers 8/8,
    length guard 2/2, about 74 MB/s); `sha256`, `hmac`, `hkdf`,
    `ffi-length`, `differential`, `differential-hacl-vs-cryptogen`,
    `extracted-gcm` rc=0; `./uv check`: isa-baseline, extracted-drift,
    generated-drift, headers, format, license, complexity passed; lint
    and assurance-matrix failed (a 131-character comment line and the
    matrix not updated after e39b15cb; both corrected in the same commit,
    to be re-run); oracle assurance non-zero as required while D1 is
    open.  Not yet: the gate's own run (`fstar-verify`) on
    `Impl.SHA256.*` (and again on `.Api` after the `private` change), the
    full `./uv test`.  Found on the way:
    `Spec.SHA256` hung cold at its known-answer tests (76 queries proved,
    still running after 3000 s and 7000 s); the tests moved unchanged to
    `Spec.SHA256KAT`, run with `FStar.Seq` exposed (commit 82efc197; gate
    run pending).  `Spec.HMAC` and `Spec.HKDF` hold `assert_norm`
    known-answer tests over SHA-256 too and may hang the same way (to be
    run).  Z3 4.13.3 crashed once (internal assertion,
    `lar_solver.cpp:1066`) on a large query; F* reports that as an error,
    never a pass.  Note for anyone reading F* logs: F* prints "Verified
    module: X" even when it also reports errors; only the exit status
    counts.
16. **FFI lengths wrapped modulo 2^32 (found and corrected 2026-12-15,
    commit e39b15cb).**  Every FFI wrapper of the C cryptography passed
    `ByteString` lengths to `uint32_t` parameters with `fromIntegral`; an
    input of 2^32 + k bytes was processed as its first k bytes.  `len32`
    (`UmbraVox.Crypto.FFILength`) now refuses such lengths before the C
    call; CryptoGen emits it and the FFI modules are regenerated; suite
    `ffi-length` 7/7.
17. **Hosted CI runs only for release tags (owner decision 2026-12-15,
    commit 49f50221).**  `ci-linux`, `ci-macos` and `ci-windows` ran on
    every push to `main` and every pull request; they now run for a pushed
    `vX.Y.Z` tag or by hand.  Day-to-day checking is `./uv check` and
    `./uv test` in the dev VM.  **Not complete with 49f50221 (found
    2026-12-15 from the GitHub run list):** `ci-nightly.yml` had been
    invalid YAML since 011f9ca1 (a step name with an unquoted ": "), and
    GitHub records a failed run of an unreadable workflow on every push, so
    every push to `main` still produced a failed run.  Quoted; all eight
    workflow files parse; new gate `./uv check workflows` (part of
    `./uv check`) refuses that failure class and any trigger other than
    release tags, the seed-upload branches and manual dispatch (fault
    controls: the original file, pull_request, schedule and a branch push
    each fail it).
18. **`./uv test` green, as shards (owner decision 2026-12-16).**  The
    required group runs as the 13 shards of `test/shards.txt` (11 mvp, 2
    post-mvp), each its own test process under its own deadline; every
    shard passed on 2026-12-16 02:25 UTC (about 12 min, 16 GB / 4 cores,
    alone, 0 warnings).  The runs before it found and fixed three hangs of
    finding D5: the UDP transport closed a socket under its own receive loop
    (0a4fa8b1), `m11-high-proto` PL-018 waited on a loopback pair that was
    never closed (loopback `thClose` was a no-op), and `dht-transport` read
    a 200 ms timeout as "no response".  D5 closed the same day: three
    clean runs of the one-process lane (`./uv test required`, 13, 12 and
    13 min, no timeout, no uncaught exception).
19. **PcapVerify entropy and nonce checks fixed (2026-12-16).**  The
    entropy measure counted the 16-bit groups of `tcpdump -xx`, headers
    included, against a bits-per-byte threshold, so plaintext passed; the
    nonce check skipped each packet's first 16 bytes.  Both now parse the
    capture (classic pcap; Ethernet/VLAN, Linux cooked, BSD loopback, raw
    IP; IPv4 and IPv6) and use TCP/UDP payload only; entropy is measured in
    bits per byte over at least 4096 bytes.  `tools-pcap-verify`: random
    capture 7.98 passes, English text 4.24 fails.
20. **`Spec.Ed25519` passes the F* gate (2026-12-16, M36E.0).**  Run
    alone through the gate's own runner (`cabal run fstar-verify --
    Spec.Ed25519` in the dev VM, 16 GB, 4 cores): `[PASS]`, 416 queries,
    none failed, 280 s, the slowest query 103 s; the build before it had
    no warning and `tools-fstar-verify` passed 44/44.  The module had never
    passed: its first declaration failed (Error 19 on the `normalize_term`
    prime), and the gate run of the same morning timed out at 3600 s in
    `point_double_is_add`.  Repairs, found with a survey (the module with a
    120 s soft Z3 bound per query, so each slow assertion fails in
    minutes): literal constants with proved values; field relations proved
    apart through lift lemmas (a field operation of reduced arguments is
    the integer one mod p) and integer identities with no prime in context;
    `fermat_alt` where `fermat` (the wrong lemma) was called;
    `assert_norm`, `trefl` and `append_slices` where Z3 could not unfold
    or relate definitions; the byte facts of clamping checked for all 256
    bytes by normalisation.  Two theorems had no real proof and now have
    one: `on_curve_ext_implies_on_curve_affine` and
    `encode_decode_round_trip` (v <> 0 by 1 + d <> 0; the root choice by
    Euclid's lemma and parity; the decoder's third branch unreachable;
    `sqrt_ratio_correct` stays its one assumption).  `decode_point` refuses
    x = 0 with the sign bit set (RFC 8032; the runtime fix was 2ecb1729).
    No lemma statement changed and no assumption was added.  The six
    RFC 8032 known-answer lemmas moved unchanged to `Spec.Ed25519KAT`
    (Seq exposed, as `Spec.SHA256KAT`), which has not passed: its first
    check was still in the normaliser after 10 minutes (it evaluates
    SHA-512; the `Spec.SHA256KAT` item).  `Spec.StealthAddress`, on the
    MVP path and depending on it, passes alone too (29 queries, none
    failed, 53 s) after one repair: the lengths of its two HKDF info
    strings are now part of their types (the bodies proved them; values
    unchanged).
