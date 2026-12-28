# Step 1: a simple start with one relay. Work order

**Binding for the coding agents, 2026-12-27.** Plan: [SIMPLE-START.md](SIMPLE-START.md). Reasons for the relay part: section 0 of
[TWO-RELAYS.md](TWO-RELAYS.md). No release holds the old relay protocol or card format, so nothing old is kept.

## 1. Relay protocol 2

**Handshake.** Noise IK as now with the prologue `UmbraVox_relay_v2`; DHT nodes keep theirs. The client's first message after it is
`version(1) = 2 || message`; another version is answered `REFUSED version`, and the app says "Update needed".

| Message | Bytes | Direction, meaning |
|---|---|---|
| CONNECT | `0x02` 1 to 3 ids of 32 | first message; the first id that is parked is joined |
| PUBLISH / PUBLISHED | as now | |
| PARK | `0x06` n(1) n ids | first message or later on the same connection; n = 16, 32 ... 240; replaces this connection's list |
| PARKED | `0x87` | the list holds |
| INCOMING | `0x83` id(32) token(16) | somebody joined this id |
| ACCEPT | `0x07` token(16) | first message of a second connection |
| CONNECTED | `0x82` | to both sides of a circuit |
| PING / PONG | `0x08` / `0x88` | on the parked connection |
| HELPERS | `0x09` | on the parked connection, at most once a minute |
| HELPERS_ARE | `0x89` n(1) n entries, n <= 16 | entry = addrLen(1: 4 or 16) address port(2) relayKey(32) announceKey(32, zeros if unknown) |
| REFUSED | `0x8F` reason | plus the new reason version |
| DATA | as now | |

RESERVE and RESERVED go. Type bytes 0x04, 0x05, 0x85, 0x86 stay free for step 2.

**Relay.** Tables in STM, without sockets: id -> parked connection, token -> waiting joiner. Races as in the table of
TWO-RELAYS-REVIEW.md section 3. A join waits at most 8 s for ACCEPT, decided in one transaction (`registerDelay`), at most 2
waiting per id and 16 per parked connection, so that whoever holds one invitation cannot shut out the contacts; the app keeps the
same limits for what it accepts. One table of open connections (shutdown action, deadline) and one sweeper replace the thread per
reservation and the watchdog per circuit; stopping the relay ends them all. A parked connection silent for 3 minutes ends.
HELPERS answers with up to 16 random ones of the relays its operator listed (option `relay_helpers`).

**Closing.** `closeChannel` must not wait behind a blocked send: if the send lock is taken, shut down first, then close. A
connection is closed only by the thread that reads it. No `timeout` around `recvMsg` on a connection that stays in use.

**Client.** One parked connection per relay with the padded list of ids (contacts, invitations, decoys); PING every 75 s with
spread; a new list at each epoch and whenever contacts or invitations change; the id-to-slot map of the last two lists is kept.
Lost: again after 2 s doubling to 60 s, spread. 20 s from the first connect to CONNECTED, 45 s for a whole dial.

## 2. Own relay

`App/RelayPick.hs`, pure. Every known relay has a source: entered by the user, entry code, HELPERS, DHT, contact or link. The own
relay is drawn among the first four, at most one candidate per network (IPv4 /16, IPv6 /32), kept in the store with date
and source. A relay of a link or contact serves as **provisional** own relay only while no other is known, and is replaced at the first
other one. Drawn again once when two further sources are first known; else kept 60 to 120 days (random), replaced after 7
days away, at most one draw in 24 h and three in 30 days. A drawn relay that has not answered once since its draw gives way after 15
minutes to the next relay of an entry code (key order, so that all four of a code are tried), at most three times in a row and
without counting as a draw (L22-32). The app never uses itself. Relays a contact offers are no longer used for
parking. A helper stands no higher than the relay that named it (the weaker of HELPERS and that relay's best source; an unknown
teller counts as a contact), so the relay of a link cannot choose the own relay (D25-78).

## 3. Entry code

The signed list of `Identity/Bootstrap.hs`, relays only, 1 to 4 entries, `umbravox://entry#...`; host a name or an address; announce
key per entry; expiry and sequence kept; no trust question; the sentence of D25-83. The relay program prints one for itself
(`--entry-code`). One paste field takes invitation and entry code; the reader tells them apart.

## 4. Invitation, card version 3

As version 2, with 1 or 2 relays (host, port, relay key, announce key) and "kind" (one person, several); addresses only with
"Invite directly". 7 days. Own cards keep the "Ask me first" tick. One person and not ticked: the first valid knock is accepted at once,
through the same store write as Accept (10c). A knock with a used card is still not answered, but is recognised and noted: "Somebody
else tried this invitation after it was used". The knock scan stays at 8 comparisons whatever the number.
A link whose keys belong to a contact updates where to reach that contact; verification stays, no second contact.
The invited app keeps trying: "Waiting for Anna to be online"; after a while also "the invitation may have been used already".

## 5. A chat that stays

`App/KeepSession.hs`. A keepalive control payload in quiet chats every 75 s with spread. No answer for 45 s, or the end of the
stream: shut down, "Reconnecting...", same conversation. The side with the smaller fingerprint dials at once, the other after 20 s
without a call; 2 s doubling to 60 s. Two live sessions with one contact: the one started by the smaller fingerprint stays; same
starter: the newer. Not while locked in full, offline, or after the user ended the chat.

## 6. Screens

One-screen start; empty main screen with **Invite someone** and **I have an invitation or entry code**; the Invite dialog and its way
out without a helper; "Not verified yet: compare the safety number"; the small mark and the Connection page; clock wrong: "Check the
date and time of this computer".

## 7. Parts, order, who

| Part | Contents | Needs |
|---|---|---|
| A1 | circuit module, `closeChannel`, codec, meeting tables | - |
| A2 | server: table and sweeper, PARK, CONNECT, ACCEPT, PING, HELPERS | A1 |
| A3 | client: joining and parking moved to `App/`, one connection; RESERVE removed | A2 |
| B1 | `RelayPick`, entry code, sources in the store | - |
| B2 | drawing, provisional relay, HELPERS asked by the client | A3, B1 |
| C1 | card version 3, tick, kind, codec, store | - |
| C2 | accept at once, "somebody else tried", trying until online, link of a known contact | C1, A3 |
| D | keep session | A3 |
| E | screens | B2, C2 |
| F | helper on a server: guide and entry code, tried in the lab; lab scenarios: relay restarted, client's address changed, idle for long, one-helper network | A3, B1 |

**Exit:** the owner's trial over the real internet.

## 8. Rules for every part

The failing test first. New logic under `App/`, `Network/`, `Identity/`; nothing there imports `UmbraVox.TUI.*` or takes `AppState`.
Complexity at most 8, lines at most 120 characters, also in tests. Passphrases only as `SecureBytes`. Tests wait for the event with a
generous limit, never a fixed time. Never edit generated or extracted C or the F* sources. Read the verdict line of every
check, not the exit status. Only one VM job at a time.
