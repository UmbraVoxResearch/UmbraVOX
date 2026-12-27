# Implementation review of TWO-RELAYS.md (concurrency, capacity, failure)

2026-12-27, on commit 13df76ef. Read only: nothing was built, run or measured. **[C]** = confirmed in code (file:line);
**[R]** = reasoning. `LR/` = `src/UmbraVox/Network/LiveRelay/`.

**Verdict.** EXTEND/TRANSIT fits the present code well: the inner session needs no new thread at R_B and no new framing. Do
section 6 in the same protocol change, before EXTEND. Not ready to code until B1, B2 and M1 to M6 are settled in the draft.

## 1. Findings

### Blockers

**B1. `INCOMING token` does not say which slot was joined.** [C] Today the connection itself carries the slot: `parkWorker` passes
its `slot` to `acceptRelayed` (RuntimeRelay.hs `held`), which picks the one contact whose knock is accepted. With a list on one
connection Bob cannot choose the handshake policy.
*Fix:* `INCOMING rid(32) token(16)`. Not an index: a new list may be on its way when INCOMING is sent, and the index would then
name another contact.

**B2. "Public addresses only" makes the tests and the lab impossible as they are.** [C] The tests use 127.0.0.1
(test/Test/Network/LiveRelay.hs `withRelay`). Lab LANs, "public" ones too, are `10.77.<n>.0/24` (tools/pkg/testnet/topology.go:47),
and the nat scenario's relay r1 is on one.
*Fix:* (a) the check is an argument of `newRelayServer` (`ByteString -> Bool`), production always passes the public-only
function, no option or switch reaches it, and one test asserts that the production start passes it. (b) The lab gets a LAN kind with public-class addresses, for
example `198.18.<n>.0/24`; `HostClass.class4` classes that range and the WAN's 203.0.113 as public today, so do not add those two to a refused list.

### Major

**M1. A stalled peer can hold two relay threads and two places for ever; the same wait can hang the client's lock.** Exists today;
chaining adds more places where it can happen.
[C] `sendMsg` holds the send lock during the network write (LR/Protocol.hs:226-234); `closeChannel` waits for that lock (:261).
[R] Joiner stops reading, its window fills, the parked side's thread blocks in `sendMsg ch`. The joiner then half-closes:
`pump` ends, the watchdog is killed (LR/Server.hs:454-455), only `other` is shut down (:456), and `owning` blocks in
`closeChannel ch` (:274). Nobody is left to shut `ch` down; a peer that keeps answering window probes keeps it so past every
limit. In the client, `closeTaken` (App/Shutdown.hs) calls `anyClose` on a circuit, so the lock or Quit waits the same way.
*Fix, one place:* `closeChannel` tries the lock; if it is taken, call `shutdownChannel` first (the blocked write then fails),
then take the lock and close. It works nested, because shutdown goes down to the socket without taking any lock.

**M2. Timeouts are in the wrong order and there is no total.** [C] The client waits 10 s for any answer (LR/Client.hs:55, 113).
R_A would need resolve + 10 s connect *per address* (Transport.hs:189-205) + 10 s handshake + 10 s answer.
[R] A slow or dead R_B always shows as "protocol error" at Alice while R_A keeps dialling. Alice's own sum for one attempt is
10+10+10+10+10+30 = 80 s, times up to 3 epochs, times each pair of relays.
*Fix:* R_A's whole extension is bounded at 8 s, one address, then `REFUSED unavailable` (as `publishBoundUs`, Server.hs:106).
The wait for ACCEPT is bounded at 8 s too. Alice: 20 s from the first connect to CONNECTED per path, then the 30 s chat handshake;
45 s for the whole dial.

**M3. Host names in EXTEND.** [R] `getAddrInfo` is a blocking foreign call: `timeout` cannot interrupt it, so names on a slow name
server hold OS threads of R_A for tens of seconds, outside every limit. It also makes R_A a DNS client for strangers.
*Fix:* EXTEND carries a raw address, no name: `0x04 addrLen(4|16) addr BE16 port key(32)`. Bob puts the address he is really
connected to into link, notice and presence; `anyPeerAddress` already gives it (TransportClass.hs:71). Removes resolving,
rebinding and the "by name too" tests.

**M4. "A target that failed three times is refused, whoever asks" lets anybody block a relay.** [R] Three EXTENDs with R_B's
address and a wrong key, and nobody reaches R_B through R_A.
*Fix:* drop this memory. Limit instead: one extension being dialled per source address, 16 in all, and N per source and minute.

**M5. Nothing notices a dead connection.** [C] No keepalive and no ping in `src/`; a parked client waits in `awaitCircuit` until the
epoch ends (RuntimeRelay.hs `held`), up to 1 hour; circuits are cut after 2 h without DATA and after 24 h
(LR/Server.hs:98-99), so a quiet chat ends by itself. [R] A home router forgets a quiet connection, often within minutes to
an hour, and a relay that loses power sends nothing: Bob looks parked and is unreachable.
*Fix:* `PING`/`PONG` on the control connection only (client every 60 to 90 s; dead after 3 min of silence on either side), and
one end-to-end keepalive control payload in quiet chats every 60 to 90 s. The latter covers R_A, R_B and the peer at once and
keeps the 2 h limit from cutting a live chat. With S9 on, cover packets replace it.

**M6. No automatic reconnect, and duplicates are not handled.** [C] On loss the receive loop marks the session offline and writes a line
(Actions/Session.hs `markDisconnected`); every caller of `connectToContact`/`redialContact` is a user action or a settings
change. `addSessionSince` always makes a new row and never looks for a live session with the same fingerprint. The plan's "the
chat continues" has no code. [R] If both sides redial, two sessions appear; "newest wins" can make each side close the other's.
*Fix:* section 4.

**M7. Turning helping off does not end anything already open.** [C] `stopRelayService` closes the listener and kills the accept thread
only (Server.hs:514-518); connection threads are not recorded. [R] After "Off", lock, going offline or setting a proxy the app
still relays strangers' traffic from this address.
*Fix:* one table of open connections (id, shutdown action, deadline) in `RelayServer`. `stop` shuts all down; the owners close.
One sweeper thread over the same table replaces the expiry thread per reservation (:393) and the one-second watchdog per circuit
(:469), and drops silent control connections. One mechanism for four jobs.

**M8. The capacity figure is wrong: 64 users, not 96, and at 64 nobody can join.** Section 2.

**M9. Every wrong epoch costs a full chain.** [C] `joinOne` calls `relayJoin` again for each of 3 epochs, each a new TCP connection and
handshake (RuntimeRelay.hs `tryEpochs`); the relay closes after REFUSED. [R] A contact who is not parked costs three
chains per relay.
*Fix:* `CONNECT` carries 1 to 3 ids (exact length 32, 64 or 96); the relay takes the first one parked. R_B learns that the ids
belong together, which a control connection living across epochs shows anyway.

**M10. Outgoing connections are not counted against descriptors.** [C] `fitDescriptors` counts places + 256 (Server.hs:174).
[R] Each EXTEND holds two descriptors. At a hard limit of 1024 (768 places) some 250 extensions use up the rest.
*Fix:* a limit on extensions (`rlExtends`), included in `want` and in `fitPlaces`.

**M11. "Contacts only" contradicts step 1.** The draft lets Alice use a fresh key at R_A, but contacts-only checks the handshake key
(Server.hs:308-310 for parking). [R] She would always be refused.
*Fix:* at a contact's relay EXTEND uses the identity key, as parking does (`viaOffer`). Say so in the draft.

**M12. PUBLISH inside TRANSIT would share one "unknown" quota.** [C] `publish` takes its source from `anyInfo t` (Server.hs:268); a circuit's
label is `relay:host:port` (Client.hs:193), which `parseSource` turns into `SourceUnknown` (Places.hs:121-128).
*Fix:* pass the outer connection's text into the nested session. All of R_A's clients then share 64 records a minute. Build it last.

### Minor

- **m1.** Listen backlog is 16 (Transport.hs:318) and today all clients park again at the hour. One message per user (section 2)
  removes the storm; raise the backlog for the relay to 128 anyway.
- **m2.** Any `timeout` around `recvMsg` on a connection that stays in use can cut a frame in half, after which nothing decrypts.
  The control reader must block; a second thread sends PING.
- **m3.** The label of a nested circuit must start with `relay:`; relay-only depends on it (Actions/Session.hs:299,
  RuntimeReach.hs:247 and 387, Connectivity.hs:102). Otherwise relay-only refuses the session.
- **m4.** `addSessionSince` drains older queues matched by *peer name*, and for relay joins that name is the relay's entry
  (`joinSlot`), the same for every contact behind it. Harmless today: nothing in the app fills these queues. S4 must match by
  fingerprint and not reuse this.
- **m5.** The relay notice names every usable relay (`relayNoticeNow`); it must name only the primary and standby.
- **m6.** The own relay must be excluded as R_A: otherwise R_B sees Alice's address.
- **m7.** An R_A without IPv6 cannot reach an IPv6-only R_B. That is an ordinary failure: go on to the next path.

## 2. Does it fit? The code

**Functions that change**

| File | Change |
|---|---|
| LR/Protocol.hs | `RelayMsg`, `encodeRelayMsg`, `decodeRelayMsg`, `closeChannel` (M1) |
| LR/Client.hs | `RelayCircuit`/`circuitOf` move to new `LR/Circuit.hs` (the server needs them); `openRelay` split into "connect" and "handshake over an `AnyTransport`"; `relayJoin`, `relayPublish` take a path (direct, or via R_A); `relayReserve`/`awaitCircuit` replaced by park and accept |
| LR/Server.hs | `session` split into `firstMessage` (handshake + one message, 10 s) and two dispatchers, outer and nested; `join`, `circuit`, `pump`, `watch`; `reserve`, `takeSlot`, `parkedWait`, `pumpFrom`, `ParkState` go |
| LR/Places.hs | nothing but the descriptor sum; TRANSIT uses a second `Places` value with its own `PlaceLimits` |
| RuntimeRelay.hs | `joinSlot`, `parkWorker`, `reconcile` (section 5) |

**Nested session at R_B.** After `TRANSIT`: move the connection from the base pool to the transit pool, send `TRANSIT_OK`, make
`circuitOf outer label`, run `firstMessage` over it, then the *nested* dispatcher, which knows CONNECT and PUBLISH only (anything
else: REFUSED protocol). The same thread reads both layers, so no thread is added. `identified` was used at TRANSIT; the
nested call gets `pure ()`.

**R_A.** The session thread dials and handshakes as initiator (nobody else knows the new connection yet), sends EXTENDED, *then* forks the
back pump, which from that moment is the only reader and the closer of the R_B connection. The session thread pumps
Alice to R_B, and at its end shuts R_B's connection down and waits for the back pump to finish before the place is
released. Between dial and fork the session thread must close on any exception.

**Hazards you asked about**

| Hazard | Result |
|---|---|
| Closed only by its reader | Holds. `thRecv` at end of stream closes the outer channel (Client.hs:241) in the reading thread. Closing twice from that thread already happens today (Server.hs:239 after :274). |
| Shutdown over two circuits | Holds. `shutdownChannel` passes inner, circuit, outer, socket without a lock. Each relay passes the end on by shutting its other side down. |
| Lock order | Always inner send lock, then outer, for send and close: no cycle. The real danger is M1. |
| Ordering | EXTENDED before the back pump starts; joiner's CONNECTED before the acceptor's (finding of 2026-12-17). The inner send lock is held over the split into two outer frames, so frames cannot interleave. |
| Exact reads | Hold: the inner frame reader uses `thRecv`, which returns exactly n bytes. |
| 16384 against the frame limit | Safe. Full inner frame: 4+1+16384+16 = 16405 bytes, sent as two outer DATA (16384 and 21). The largest outer frame is 16401 bytes, limit 65535 (DHT/Transport.hs:148). Do not raise `maxDataChunk`; the cost is one small extra frame per full chunk. |
| Back pressure | Each direction has its own thread; a full direction blocks only itself. Both can stop only if both ends stop reading, which for text needs hundreds of KB in flight; then the idle limit ends it. |
| Limits per circuit | R_A counts the inner layer's overhead (21 bytes per frame), so R_A's budget ends slightly earlier. Harmless. |

## 3. Section 6: one idle connection

**Arithmetic.** [C] A user alone at an address holds 16 *base* places; `identifyPlace` moves a connection to the surplus only when the
address already holds 24 (Places.hs:84), and the test "16 parked connections take no surplus" says the same. So 1024/16 = **64**
users, the 512 surplus unused, and at 64 `takePlace` refuses every newcomer, so nobody can join. With 17 to 32
contacts: 24 base + 8 surplus each, 42 users. The draft's 96 needs users who share addresses.
With one connection: about 1000 idle users in the same pool, less two places per open chat.

**Worth it now: yes.** It is a protocol change and no release holds the protocol; a second (standby) relay would otherwise double 16 to 32; it removes the
hourly storm; one ping per user is affordable, 16 are not; and it deletes `ParkState` with its Pending rule. Do it *before* EXTEND.

**Messages:** `PARK n(1) rid*n` (n a multiple of 16, at most 240; the app must say so when contacts and cards exceed it), `PARKED`, `INCOMING rid(32) token(16)`, `ACCEPT token(16)`,
`PING`, `PONG`. RESERVE and RESERVED go. PARK again on the same connection replaces the list, for a new epoch or contact.

**State at the relay (STM):** `ids :: rid -> control`, `waiting :: token -> TMVar acceptor`. No state per reservation.

1. Control thread: PARK: in one transaction remove this control's ids, insert the new list (an id held by another control moves
   here), then PARKED. PING: PONG. End of stream: remove only ids that still name *this* control.
2. Joiner: CONNECT: find the first parked id; make a random token, insert it, send INCOMING; wait in one transaction for "acceptor
   arrived" or "8 s over". On time-out the same transaction deletes the token; then REFUSED unavailable.
3. Acceptor: ACCEPT: take the token out (absent: REFUSED unavailable). This thread sends CONNECTED to the joiner, then CONNECTED
   to itself, fills the TMVar, and pumps acceptor to joiner. The joiner's thread wakes and pumps the other way. Each closes its own.

| Race | Outcome |
|---|---|
| Time-out against ACCEPT | One transaction decides; never both. Use `registerDelay` in the transaction, not `timeout` around it. |
| INCOMING before PARKED | Allowed: the client's control reader handles messages in any order. |
| INCOMING for an id just replaced | Bob keeps the last two lists' id-to-slot map; an unknown id is ignored and the joiner times out. |
| Control lost, circuits open | Unaffected: they are other connections. Only the ids go; a waiting join may still be accepted. |
| Newer PARK takes ids over | The older control keeps what is left; if nothing is left it is shut down. After a restart (new decoys) it lingers until 3 min of silence. |
| INCOMING to a stalled control | The write could block the joiner's thread: after 2 s shut that control down. |
| Flood of joins (a card holder knows the id) | At most 4 waiting tokens per control, further ones REFUSED quota; the client runs at most 4 accepts at once. |

The per-key count (`rsPerKey`) can go: strangers use fresh keys, and n is bounded per connection.
Cost: roughly 3 to 4 more round trips between Bob and R_B per join. Estimate for a whole two-relay connection at 50 ms per leg: about 1.1 s; at
150 ms: 3 to 4 s. Show "Connecting...".

## 4. What the user sees on failure

**Today** [C]: clean end: "[Peer disconnected]", row offline, nothing more. Power cut of a relay: nothing for a long time, except the
composer's note after 30 s without an answer to a text (Composer.hs:65, Delivery.hs `unheardAfterNs`).

**Smallest rules**
- **Loss:** no answer to a keepalive or text for 45 s, or end of stream: shut down, show "Reconnecting...", same conversation.
- **Who dials:** the side with the smaller fingerprint at once; the other only if nothing arrived after 20 s. Waits 2 s doubling to 60 s
  with spread (`parkRetryDelayUs` exists).
- **Duplicates:** when a session registers and a live one with the same fingerprint exists, keep the one *started by the smaller
  fingerprint*; if both have the same starter, keep the newer. Both sides then choose alike. `Draft.successor` already moves
  the view to the new row.
- **Primary and standby: park at both, always.** Costs one more idle connection, and removes the switch-over state, the return to the
  primary, and the time when the link names a relay where Bob is not. Privacy price: two relays always see Bob's address. If the
  privacy review refuses that, park at the standby after 2 failed tries at the primary, and leave it 5 min after the primary is back.
- **Dial order for Alice:** (primary, Bob's primary), (primary, Bob's standby), (standby, Bob's primary), then stop at 45 s. Skip a
  pair with equal keys. One relay for both only when no pair with two exists.
- **Lost messages:** a new session has new keys, so S4 must send again from the text and number messages so that a lost
  acknowledgement does not show a text twice. Until S4: the present "may not have arrived" line.

## 5. Where the code should live

| Module | Contents |
|---|---|
| `Network/LiveRelay/Circuit.hs` (new) | `RelayCircuit`, `circuitOf` |
| `Network/LiveRelay/Meeting.hs` (new) | the STM tables of section 3, no sockets |
| `Network/LiveRelay/Extend.hs` (new) | address check (raw bytes to `HostClass.literalClass`), port rule, dial within 8 s |
| `App/RelayPick.hs` (new, pure) | primary and standby, pairs in order |
| `App/RelayJoin.hs` (new) | `joinSlot` and its deadline; already takes only `AppConfig` |
| `App/RelayPark.hs` (new) | `reconcile`, control worker, padding, decoys, accepting; reports through `ListenerCallbacks`, which `acceptCardRelayed` already uses |
| `App/KeepSession.hs` (new) | keepalive, who redials, duplicate rule (pure decisions plus one thread) |
| `TUI/RuntimeRelay.hs` (stays) | settings text, `tuiCallbacks`, thin wrappers |

`App/Shutdown.stopRelayRuntime` keeps working if `cfgRelayParked` becomes one thread per relay. Each worker must close its connection in `finally`.
No passphrase is touched. The identity key at a contact's relay is a plain `ByteString` today (`toByteString`, `parkWorker`): convert
it only around the handshake.

## 6. Capacity of a helper at home (estimate, nothing measured)

Assumptions: 64-bit Linux, 4 cores, 8 GB, 10 Mbit/s up; user = 2 idle connections (primary and standby), 0.2 open chats; 20 to 40 KB
per idle connection in the Haskell heap including the collector's copy, about 5 KB in the kernel; a simple router holds a few thousand connections.

| | Per idle user | Per chat at R_A | Per chat at R_B |
|---|---|---|---|
| connections | 1 | 2 (one outgoing) | 2 |
| places | 1 | 1 | 2 (one in the transit pool) |
| threads (with the sweeper of M7) | 1 | 2 | 2 |

**Proposed first default for homes:** 256 base, 128 surplus, 128 transit (32 per relay address), 64 extensions. That is about 200 idle
connections (100 users parked twice), 40 chats as R_B and 40 as R_A: about 360 connections, 360 light threads, 15 to 40 MB
beyond the app itself. **The router's table and memory at rest are likely to limit first, not the processor or the line.** So about 1 user in 100 must be
reachable, with spare 1 in 30. Under today's 16 connections the same pool serves 16 users. An always-on server can keep 1024/512.

Traffic: text alone is negligible. With S9 (512 bytes every 5 s, both ways) one circuit sends about 21 MB a day from each relay it passes; 80
circuits 1.7 GB a day, 160 kbit/s. The limit per day must be set with this in mind.

**Measure in the lab:** heap and resident memory at 0, 100, 500, 1000 idle connections; processor time at rest (GHC runs a full
collection after 0.3 s idle, so pings may keep a laptop busy; try `-I` settings); wake-ups per second; time to join at 50 and 150 ms per leg;
200 clients reconnecting at once; a stalled reader's kernel buffers; behaviour behind a router with a small table.

## 7. Build steps

One VM job at a time, so "parallel" means written in parallel. RESERVE stays until step 9, so the tree works after every step. Ports 19544 to
19580 are unused under `test/`. Always also: `./uv check` with the complexity gate. New test modules run inside suite `live-relay` or `relay-runtime` unless named.

| # | Step | Failing test first | Files | Suites |
|---|---|---|---|---|
| 0 | Move `RelayCircuit` out; add all new modules and test modules, empty, to the cabal file and the runners | none (no change of behaviour) | Circuit.hs, Client.hs, UmbraVox.cabal, test runners | live-relay, relay-runtime |
| 1 | M1 in `closeChannel` | writer blocked by a stalled reader; `closeChannel` returns within 6 s | Protocol.hs, Test RelayClose | live-relay, relay-runtime |
| 2 | All new messages | codec: exact lengths, n not a multiple of 16, bad address length, CONNECT of 32/64/96 only | Protocol.hs, Test RelayCodec | live-relay |
| 3 | Table of open connections, sweeper, stop ends all; M10 | stop with a parked and a joined client: both see the end; idle limit of 1 s; no thread left | Server.hs, Places.hs, Test RelayStop | live-relay |
| 4a | Meeting tables | every race of section 3 on the STM functions | Meeting.hs, Test Meeting | live-relay |
| 4b | PARK, INCOMING, ACCEPT, PING, server and client | two clients meet; fast join 20 times; control lost with a circuit open; take-over; time-out | Server.hs, Client.hs, Test RelayMeet | live-relay |
| 5a | Address and port check | table of addresses, mapped and 6to4 forms, ports | Extend.hs, Test ExtendAddress | live-relay |
| 5b | TRANSIT and nested session | nested CONNECT joins; nested EXTEND, TRANSIT, PARK refused; transit pool separate | Server.hs, Test RelayTransit | live-relay |
| 6 | EXTEND and client path via R_A | real chat handshake over two relays; wrong key; silent target refused within 9 s; own key; each side cut | Server.hs, Extend.hs, Client.hs, Test RelayExtend | live-relay |
| 7 | Choice of relays | pure: order of pairs, equal keys, same network, one relay only, own relay left out | App/RelayPick.hs, Test RelayPick | relay-runtime |
| 8 | Joining moved out of TUI, over the path, with deadline | dead first pair, second reached; total under 45 s | App/RelayJoin.hs, TUI/RuntimeRelay.hs | relay-runtime, reach-mode, card-reach, card-live, card-once |
| 9 | Parking moved out, one connection per relay; delete RESERVE | one place per relay for 1 and for 17 contacts; new epoch without a new connection; lock closes all | App/RelayPark.hs, App/Config.hs, App/Shutdown.hs, App/Startup.hs, RuntimeRelay.hs, Server.hs, Client.hs, Protocol.hs, old tests | relay-runtime, reach-mode, lock-workflow, identity-warning, card-reach, live-relay |
| 10 | Keepalive, reconnect, duplicates | relay stopped in a chat: one session again on both sides; both dial at once: one stays | App/KeepSession.hs, Protocol/ControlPayload.hs, TUI/Actions/Session.hs | relay-runtime, tui-actions, tui-delivery, end-to-end |
| 11a | Lab: LAN with public-class addresses | Go test of the generated addresses | tools/pkg/testnet/topology.go and its test | Go tests |
| 11b | Lab scenario `two-relays`, with a relay powered off | the scenario | tools/cmd/umbravox-vm/cmd_testnet*.go | lab |
| 12 | PUBLISH over TRANSIT (M12) | the relay counts it under R_A's address | Server.hs, Client.hs, Test RelayPublish | live-relay, relay-announce |
| 13 | Documents | | LIVE-RELAY.md ("It never dials where a client says" becomes false), QUICKSTART, HANDOFF, threat model | checks |

**In parallel after step 0:** {1 then 2}, {4a}, {5a}, {7}, {11a}: no common file. **In a row, all in Server.hs:** 3, 4b, 5b, 6, 9, 12. Step 8 needs 6 and 7;
9 needs 4b and 8 (both edit RuntimeRelay.hs); 10 needs 9; 11b needs 9, 10 and 11a.

**Tell the coding agent literally:** never close a connection from a thread that does not read it, use `shutdownChannel`; never put `timeout` around
`recvMsg` unless the connection is closed afterwards; decide time-out or success in one STM transaction; labels of circuits start with `relay:`.
