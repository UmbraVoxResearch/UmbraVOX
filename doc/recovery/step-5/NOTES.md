Step 5 draft, third round: faults a modified app can use. Nothing built, run or gated.
Start: core2/five merged onto the working tree (Render.hs: one conflict, resolved by hand to keep the unread star
and use shownTag; USER-GUIDE.md merged clean). base.txt: sha256 of the tree files ("new" = no such file).
Written in a local folder; the design is DESIGN.md beside this file. "core2" is the round before.

## P1: who calls anySend / trWrite
- Outbound.writeWire (anySend) and Outbound.writeItem (trWrite): the chat's writer thread only.
- Handshake.hs, Noise/Handshake.hs: the thread of the dial or accept, before the chat exists.
- DHT/Transport.hs, LiveRelay/Server.hs (Metered), Intercept, RelayRoute (Routed pass-through): own threads or
  wrappers that run in whichever thread calls them, which for a chat is the writer.
- Interface thread: sendEntry -> sendOrQueueAs -> queueFrame only queues. It takes the start queue's MVar and the
  outbox IORef; neither is held over I/O. siSessionLock is held over encryption only, never over a write.
- Closing on the interface thread (Shutdown.closeTaken, Contacts/View) is not a frame write and is bounded as
  before: TCP gracefulClose 5 s, relay circuit 1 s for the send lock, then cut.
Limit: peWriteLimit, 30 s for ONE frame (not "no progress": that needs a hook in every transport). The largest
frame, 64 KiB, therefore needs 2.2 KB/s. On expiry: abandon (wipe, drop, shutdown), then the usual redial.

## P6: confirmed
receiveRelayNotice stored any literal -> knownContactRelays (RuntimeNetwork) -> relay dial: numbered gives
PlanTwo with no first relay when we have no helper -> viaFirsts fails empty -> lastResort -> `alone` -> opOne
dials the literal itself (127.x, 192.168.x). Behind a proxy the proxy dials it. With an own helper the helper
refuses a non-public target (LiveRelay/Extend publicAddress).
LAN before: any literal was dialled. Now: a local literal is kept only over a direct, unproxied session whose peer
is local of the same class and /24 (IPv6: same address). Loopback and link-local follow the same rule, so only a
peer that is itself there. Lab literals are 203.0.113.x (public class): unaffected.
NOT covered, same hole, proposed next: relays from a presence record (RuntimeLookup ~168) and from a contact card
(App/CardImport contactRelaysOf). Behind a proxy a NAME is resolved by the proxy: unchecked.

## P3 on disk (proposal, nothing changed)
The only write of a contact's text: TUI/Actions/Session persistMessageIfEnabled (Anthony.saveMessage; off in the
MVP profile). Propose: at e.g. 20000 received rows or 16 MiB per conversation stop saving further RECEIVED lines
and say so once. Nothing is deleted. Do not use pruneMessages for this: it deletes own messages too.

## Tests (suite modified-app unless said): break this, the test fails
- P1 testStalledWrite: remove `timeout` in Outbound.writeItem (ends never); write inside queueFrame (Enter waits).
- P2 testAnswers: make sendAnswer use Pace.push. testAnswerOrder: Pace.offer always appending, or Pace.step
  taking scLow before scQueue.
- P3 testHistory: limitHistory = id. testAckIds: newest = id.
- P4 testGate: Held branch keeping the first. Identity.Store "write nothing": drop either unchanged guard.
- P6 testHosts: relayHostAllowed = True. Hardening.TCP relay notice: drop keptRelays in takeRelays.
- S1 testMeter: drop the gap check, `all snd`, or `covered`.
- S2 testJoin: drop any guard of joinPermit.
- S6 testFiller: heardFrame = heard.
No test: that recvLoopTUI calls heardFrame/noteIncoming (pacing testLive covers noteIncoming), that receivedLine
uses addBounded, the capability gate's call site, and the hold after PaceEnd (needs a test with peSleep).

## Choices for review
- History: 2000 lines / 1 MiB of text; trimmed to three quarters so rewrapping is rare; one note. The reaction is
  HistoryLimit.dropOldest. A scrolled-up view may move when it trims.
- Notice window 600 s per contact and kind (across redials). Memory takes a relay notice at once; only the store
  write waits. New log line relay.notice.saved; relay.notice.received stays at receipt.
- Holds: 15 min + 0..5 min; a repeat inside a hold continues it; per contact across redials, lost on restart.
- "Never join": setting key pace_never_join, no screen. PaceState/paceWords exist, no screen calls them.
- Own switch on: a request is always granted and not counted.

## Not done
S2 refusal when our helper allowance would not carry it; S3 socket options (small send buffer, no delay); P5.

## Split without "More privacy" (estimate, not written)
P1 needs the writer thread, which HEAD lacks: Outbound, Outbox, Pace without steady, Delivery.closeOutbox, Types,
Session changes: about 400 lines. P2 40, P3 110, P4 140, P6 60, tests 200. Together about 950 lines.
