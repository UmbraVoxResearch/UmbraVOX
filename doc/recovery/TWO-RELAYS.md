# Two relays in a row (plan part S5)

**Status: built 2026-12-29** (`Network/LiveRelay/{Extend,TwoRelay}.hs`, `App/RelayRoute.hs`). Section 0 wins over every later
section; the message table and limits as built are in [LIVE-RELAY.md](LIVE-RELAY.md).

**As built, where it differs from or adds to the design**
- Both sides share the same relays and one of them is down: another known relay stands first for this dial (proved, never
  named by a contact, another network); only if there is none, the shared one is used alone and the chat says so.
- A refusal by an own relay, other than "full" or no answer, never leads to one relay alone.
- No own relay is known and the contact names two: refused, with the reason shown.
- The contact's relay may be the second one also in relay-only mode.
- Behind a proxy no name is looked up: a number known for the same key, or one relay, said on the Connection page.
- The accepting side cannot know how many relays the other used; the page says that the other side chose.
- When a relay is why a contact cannot be reached, the status line says which reason, always.
- Not built: a target that failed three times refused for a time; PUBLISH through two relays.
- Residual: our own first relay, or somebody who blocks the way to it, can bring about one relay alone when no third one is
  known. Success of an EXTEND to a real relay is visible to the asker.
 Plan: [SIMPLE-START.md](SIMPLE-START.md) section 3;
present relay: [LIVE-RELAY.md](LIVE-RELAY.md).

## 0. Settled after the reviews

| Topic | Rule |
|---|---|
| Own relay | drawn from helpers learned from other helpers, never one named in a contact's link or hint, unless the user picks it; if only that one is known it serves until another is found, and the state line says so. The present automatic use of relays that contacts offer ends |
| Named by a relay | a helper stands no higher than the relay that named it, so that a link's relay cannot choose the own relay through its answers |
| Being one's own relay | never by itself; only "Invite directly", shown to both sides |
| How many | two known, from different networks and operators as far as can be told; **parked at one**, so that one helper knows the address; the other takes over when the sign of life fails. The link and the contacts' hints name both; joiners try both. Kept 60 to 120 days at random; replaced after 7 days away; at most one new draw in 24 h, three in 30 days |
| EXTEND | numeric address, port and key only, fixed size; no names. Allowed: public unicast, not the relay's own address or prefix |
| Failures | one answer for every reason behind the first relay; counted per asker, never "refused whoever asks" |
| Time | first relay's extension 8 s, the client's whole dial 45 s |
| Limits, to be measured | first relay: 256 circuits, 24 per source, 8 per source and target, 30 EXTEND a minute and source. Second: its own pool of 256, 64 per relay (IPv4 or IPv6 /48). Outgoing connections count against the open-file limit |
| Keys | fresh in every session; the identity key only toward a contact's relay the user picked. Relays get a Noise prologue of their own and a version byte |
| One connection per user | one connection parks the whole padded list of ids; on a join `INCOMING rid token`, the client opens a second connection with `ACCEPT token`. Built first, in step 1 |
| Epochs | one CONNECT may carry one to three ids, so that a wrong clock costs no further circuit |
| Sign of life | ping on parked and chat connections; a dead one is noticed within about a minute. Reconnect by itself: the side with the smaller fingerprint dials first, and its session wins |
| Closing | a stalled peer must not hold `closeChannel` (present fault: it waits for the send lock); one table of open connections and one sweeper instead of a thread per expiry; turning helping off ends its circuits |
| PUBLISH through two relays | not in this part |
| Process | helping runs as a process without the identity store |
| Never fewer steps | an error never leads to one relay instead of two or to a direct connection without the user being told |

What the user must know: two relays do not help against two that work together, or somebody who watches both ends; the first relay
sees when a chat starts and roughly how much is sent; in a small network the relay's name nearly names its user.

## 1. Aim

    Alice -> R_A (Alice's relay) -> R_B (Bob's relay) -> Bob, who is parked there

No single relay learns both addresses. Alice's address is hidden from Bob and from the relay Bob chose; Bob's address from Alice
and from the relay Alice chose. Not an aim: two relays that work together, somebody who watches both ends, traffic analysis by
volume. No new cryptographic primitive or handshake: Noise IK to relays, the pinned chat handshake end to end, as now.

## 2. Only joining changes

Bob parks at his own relay as now (`RESERVE`). The rendezvous id stays bound to R_B, the slot and the epoch.

1. Alice connects to R_A (Noise IK, fresh key) and sends `EXTEND entry(R_B)`: host, port, relay key.
2. R_A checks its limits, resolves the host, refuses any address that is not public, and dials exactly the address it checked.
3. R_A runs its own Noise IK as initiator against the key in the entry, with a fresh key, and sends `TRANSIT`. Only a holder of
   that relay key can answer. R_B answers `TRANSIT_OK` or `REFUSED`.
4. R_A tells Alice `EXTENDED`. From then on it forwards `DATA` both ways between the two channels.
5. Through that circuit (already a `TransportHandle`) Alice runs Noise IK against R_B's key, with another fresh key, and sends
   `CONNECT rid`. R_A sees neither the id nor the answer.
6. R_B joins as now; the chat handshake runs inside.

Before step 4 R_A sends the target nothing chosen by Alice but the public key in the Noise message. A server that is no relay
receives one short message with random content, and the connection ends.

`relayPublish` (a presence record given to a relay) can use the same way, so that the asked relay does not see the publisher.

## 3. Messages (new, strict decoding as before)

| Message | Bytes | Meaning |
|---|---|---|
| EXTEND | `0x04` hostLen(1) host BE16 port key(32) | first message only: connect me to this relay |
| EXTENDED | `0x85` | the circuit to that relay is open |
| TRANSIT | `0x05` | first message only, from a relay: I forward one client |
| TRANSIT_OK | `0x86` | accepted; then DATA holds the client's own Noise session |

No release holds the old protocol, so no version negotiation is planned.

## 4. Rules

- **One step only.** Inside a TRANSIT circuit R_B accepts CONNECT (and PUBLISH), never EXTEND, TRANSIT or RESERVE. So a chain
  cannot be longer than two and cannot loop. R_A refuses EXTEND to its own key.
- **Never a general proxy.** Public unicast addresses only (checked after resolving, mapped IPv4 too; no private, loopback,
  link-local, CGNAT, multicast); ports 443 or 1024 and above.
- **Limits at R_A:** extends per source address and minute; circuits; bytes per circuit and per day; a target that failed three
  times is refused for a time, whoever asks.
- **Limits at R_B:** the many clients of one relay come from one address, so TRANSIT needs a pool of its own, per relay address,
  or R_A's address uses up its 32 places. The inner session has the 10 s first-message bound too.
- **Policy "Contacts only"** (dropped by D25-95; a helper cannot tell contacts from others): EXTEND only for the keys of contacts who are allowed to park; TRANSIT accepted from anyone, since
  the id decides, as for CONNECT today.
- Nothing about an EXTEND is logged or kept beyond counters.

## 5. Which relays

- The client keeps a **primary and a standby** relay, in different networks (`DHT.Netgroup`), drawn at random from those known
  and kept in the encrypted store. Replaced only when away for long, on the user's wish, or at the end of a long random life.
- Bob parks at the primary, and at the standby while the primary is away. The link and his presence name both.
- Alice's R_A is her primary. If that is also Bob's relay, she uses her standby; if she has none, one relay serves both and the
  screen says "One helper can see who is talking".
- "My choice" and "Never use this relay" as in the plan. Never a silent change from chosen relays to found ones.
- Sources of candidates: the link, relays named over chats, announcements in the DHT. To be judged: how to keep somebody with many
  announced relays from being drawn, for example at most one candidate per network and a mix of sources.

## 6. Load: to be judged with this change

Today a client parks 16 ids (real and decoys) with 16 connections, so 1536 places serve about 96 users. All 16 come from one
address, so the relay can tie them together anyway. Proposal: one connection parks a list of ids (always 16 or 32);
on a join the relay sends `INCOMING token` there and the client opens a second connection with `ACCEPT token`. One idle connection
per user instead of 16. Cost: one more round trip and a new state (join waits for the accept, bounded).

## 7. Tests

Codec; circuit through two relays with the real chat handshake; R_A's memory and messages hold no id; R_B sees R_A's address
only; EXTEND to a private address, by name too, to the relay itself, to a server that is no relay, with a wrong key; nested EXTEND
refused; limits; a relay that goes away in each state; primary equals Bob's relay; one relay only. Lab: two clients behind
routers, two relays, capture shows no direct packet between any wrong pair.

## 8. Questions for the reviewers

1. Does R_A or R_B learn more than section 1 says, by keys, ids, timing of the steps, errors or sizes?
2. Can EXTEND be misused to scan, to flood a third party, or to make one relay exhaust another?
3. Is it right that R_B treats all clients of R_A alike, and how should its limits be cut?
4. Section 5: life of the primary, one or two parked relays, drawing against many false relays.
5. Section 6: worth it now, or later?
