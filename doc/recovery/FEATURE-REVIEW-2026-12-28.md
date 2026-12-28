# Feature review: what belongs in the MVP, what after it, and does the plan hold up

**Record of an expert review by an AI agent. The owner answered afterwards: D25-86 to D25-92 in [OWNER-DECISIONS.md](OWNER-DECISIONS.md) are
binding where this text recommends otherwise. The steering fault of section 5 is corrected with the own-relay part.**

Date: 2026-12-28. Read at commit a03da704 plus the uncommitted "own relay" files. Nothing in the repository was
changed, built or run; every statement about the code comes from reading it. Facts about other apps carry a source
and date; what could not be confirmed is listed in section 8.

## 1. Verdict

1. **The plan is sound in direction and too large for a first version.** The simple start (invite link, automatic
   helper, reconnecting) is the right answer to "start and communicate at once". But the MVP now also contains two
   relays in a row, volunteer helping with router port opening, and steady cover traffic. None of those three is
   needed for two people to talk, and two of them bring nothing while one helper serves everybody.
2. **The largest gap against the 15 apps is not privacy. It is that both people must be online at once, on Linux, in
   a terminal.** Of the 15, only Tox and Jami's old one-to-one mode share the first limit; Briar closed it with its
   Mailbox in 2023. No amount of relay work changes this. It is correctly outside the MVP (it needs a key design and
   a threat review), and it must be first after it. The lead's order (offline delivery, phone app, groups) holds,
   with two small insertions (section 4).
3. **One privacy hole in the uncommitted code is real** (section 5): a helper known only from an invitation can name
   further helpers, and the app then draws its permanent helper among those. A dishonest inviter chooses who sees
   the invited person's address for 60 to 120 days, and the screen shows a normal connection. The fix is about ten
   lines and belongs in part B2 before it is committed.
4. **Post-quantum protection covers the first key exchange of every session, not the ongoing ratchet** (section 6).
   Recorded chats are already safe from a later quantum computer. What is missing is renewal inside a running
   chat. **The owner has decided (2026-12-28) that continuous post-quantum renewal is part of the MVP.** It can be
   done with the primitives already allowed and without any new visible traffic pattern; the design proposal is
   in [PQ-RATCHET.md](PQ-RATCHET.md) beside this report. It changes the message format and delays the candidate by one work
   package of its own plus its review, which strengthens the case for postponing two relays and cover traffic.
5. **One approved decision works against the owner's own yardstick:** no built-in way in (D25-79). The person who
   invites is by definition the one without an invitation, so every first user of a pair must fetch an entry code
   from a web page before "Invite" does anything. All 15 apps start without such a step. This is put to the owner
   in section 7, not planned around.

## 2. Feature table

Effort: small = fits inside an existing part; medium = a work order of its own with a review; large = a new design,
threat review and outside review. "Delays" names what waits if the item is taken now.

| Feature | What the comparable apps do | Value to the user | Privacy effect | Effort and reason | Recommendation | What it delays |
|---|---|---|---|---|---|---|
| Invite link, automatic helper, reconnect (step 1) | all 15 connect without the user naming a server | decisive: this is "start and communicate" | one helper sees both addresses until two relays exist; said on screen | in progress (B2, C2, E, F drafted) | **MVP** | - |
| Fix: helpers named by an invitation's helper stay provisional | - | none visible | closes the steering hole (section 5) | small: one rule, one test | **MVP, inside B2** | B2 by a small amount |
| A shipped, replaceable entry code offered at first start | all 15 ship starting servers or nodes | removes the one step no other app has | the project's helper sees the address of whoever says yes; same sentence as D25-83 | small: the entry code reader exists (B1) | **MVP, if the owner reopens D25-79** | E by a small amount |
| Sign that a message arrived (terminal bell or title, switchable) | all 15 notify | high: a terminal in the background is silent today; no bell or notice exists in the code | none on the network; the cover screen must stay silent unless its "new messages" look is chosen | small | **MVP** (a usability choice: the owner's, D25-13) | E by a small amount |
| SOCKS5 proxy (D25-76) | Briar, Session, SimpleX hide the address by design; Signal offers a proxy | for people at risk, the only way to hide the address from the helper in the one-helper period | strong when the user runs Tor; shown as "through your proxy", never "anonymous" | small to medium: `Network/Transport/Socks5.hs` exists and is tested but unused | **MVP, moved before two relays** | nothing; it replaces part of the wait for step 2 |
| Messages wait in the sender's app (D25-66) | Tox clients do the same ("pseudo-offline") | modest: still needs both online later | none | small to medium; `Chat/OutboundQueue.hs` exists | **MVP** as planned (step 4) | - |
| Helping: every reachable app is a helper (step 3) | Tox and Jami: every node; Session: paid nodes; SimpleX: chosen servers | this is the "self-hosting" promise | a helper's address is public | medium without router port opening, large with it (parsers for router protocols, a separate process, a reachability probe) | **MVP: the helper process, HELPERS, announcing, the "all servers gone" lab test. Router port opening only if the step 0 measurement shows too few reachable computers without it** | the candidate, by the size of the port-opening part |
| Two relays in a row (step 2) | SimpleX: two hops, default since v6.0 (Aug 2024); Session: three; Briar: Tor | none visible | real only when at least two independent operators exist; with one helper both hops are one machine (the plan says so itself) | large: relays open onward connections on request (misuse risk), own design note, two reviews | **first after the MVP, or at least after step 3** (reopens D25-82) | today it delays everything behind it: helping, screens, candidate |
| Fixed message size, small delay, changing meeting points, decoys (D25-72) | Signal pads; SimpleX pads to fixed blocks | none visible | cheap and worthwhile | small; mostly present | **MVP** | - |
| Continuous post-quantum renewal of a running chat | Signal (SPQR, Oct 2025) and iMessage (PQ3, Feb 2024) have it; SimpleX in every ratchet step; none of the other 12 | none visible | a stolen session state stops being useful after at most about 32 frames each way (about 40 minutes in a silent chat), even against a quantum computer; frames grow by 160 bytes, no new pattern for relays | medium to large: a new module beside the Double Ratchet, changed frame and handshake outputs, a second implementation for vectors, model, review ([PQ-RATCHET.md](PQ-RATCHET.md)) | **MVP (owner decision 2026-12-28)** | the candidate, by its work package and review; must be in before the wire review and before relay limits and cover traffic are measured |
| Steady cover traffic ("More privacy", D25-73) | none of the 15 has it on by default; SimpleX and Session have none | none visible; costs battery and data | limited against a wide observer without mixing; loads volunteer helpers (about 9 MB a day per connection by the plan's own figure) before their capacity is measured | medium, plus measurement | **first after the MVP** (reopens D25-73); keep "online status hidden" in the MVP, it is small | step 5 and the candidate |
| Offline delivery | 13 of 15 deliver to people who are away; Briar via the user's own Mailbox; Tox not; Jami one-to-one not | the largest single gain | depends on where it is held (section 3) | large: needs keys that outlive a session, storage limits on helpers, threat review | **first after the MVP** | if pulled into the MVP: the MVP itself, by a full design and review round |
| Encrypted message history on the own disk, opt-in | all 15 keep history (Briar and Session locally only) | high once offline delivery exists: a message read after a restart is otherwise gone | local only; raises what a seized, unlocked computer gives up | medium: `Storage/` (SQLite, encryption) exists but is outside the MVP profile | **first after, together with offline delivery** | - |
| Moving an identity to another computer | Signal, Session, SimpleX, Delta Chat: yes; Briar: no | high: a lost disk loses everything | none | already possible by copying `identity.store` (USER-GUIDE section 13); an export with its own passphrase is small | **MVP: say it at first start in one line. Export file: first after** | - |
| Several devices at once | WhatsApp, Signal, iMessage, Telegram, Wire, Element, Delta Chat: yes; Briar: no, "a hard problem" (FAQ); SimpleX: no shared profile | medium now, required for a phone app beside a desktop | more keys, more places to seize | large: per-device keys, sync, conflict rules | **later**, designed with the phone app | - |
| Phone app | 14 of 15 are phone apps first | decisive for reach: the friend must be able to install it | a phone needs offline delivery and a wake-up without Google or Apple push, or it leaks to them | large; D25-23 first asks for a trial of the Haskell core on Android | **trial right after the MVP (D25-23); the app second after offline delivery** | - |
| Graphical desktop app, Windows, macOS | all 15 | high: "terminal only" turns most friends away | none | large; depends on the core and interface split (D25-21) | **later, after or beside the phone app** | - |
| Groups | 14 of 15 (Tox in newer cores) | high, but live-only groups need all members online | member lists exist on members' computers only | large: roster protocol T05, review; `SenderKeys.hs` is a start only | **third after the MVP**, after offline delivery (as the lead proposed) | - |
| Files and images | all 15 | medium in a terminal (no pictures shown); high in a graphical app | through helpers: load on volunteers, size reveals the kind of content | medium for small files in a live chat with strict limits; large for big ones (needs direct connections, which D25-71 removed) | **fourth; small files earlier if the owner wants** | - |
| Introduction by a mutual contact | Briar has exactly this; Threema, Signal share contacts | medium: the decentralised answer to "how do I find people" | the introducer learns that the two know each other (they caused it) | small to medium: both cards travel over existing chats; acceptance flow exists | **early after the MVP**, cheap and fits the model | - |
| Usernames, global search, phone-number matching | WhatsApp (usernames since June 2026), Signal (2024), Telegram, Session (paid names) | convenience | needs a directory somebody runs and can be forced to answer | - | **never** (already decided: MVP-S11) | - |
| Editing, deleting for everyone, disappearing messages | most of the mainstream apps; Briar and SimpleX have disappearing messages | low while nothing is stored: everything disappears at quit already | "delete for everyone" is a request, never a guarantee | small each, once history exists | **later, with history** | - |
| "Seen" receipts, typing notices | most | low | each is a timing leak | small | **never** by default (D25-11 already decides "Seen") | - |
| Voice and video calls | 12 of 15; not Briar, not Delta Chat natively | high in a phone app, none in a terminal | needs direct or low-delay paths; shows addresses or loads helpers heavily | large | **later, only with a graphical or phone app; never through volunteer helpers** | - |
| Messages stored in the DHT | Session stores in node groups it pays; Jami removed DHT message relaying | - | anybody can run nodes, read sizes and times, or fill the store | large and fragile | **never** for messages | - |
| History or backup on a server | WhatsApp, iMessage, Telegram, Signal (2025) | convenience | a copy outside the user's hands | - | **never** | - |

## 3. Offline delivery: options, cost, smallest safe version

Today a session is made fresh at each connection and nothing about it is stored (D03-B, D04-A). Any offline
delivery therefore needs one new thing before the question "where is it held" matters: **a key the sender can
encrypt to while the receiver is away.** The smallest form that fits this project: during a live chat each side
hands the other a few one-use "next time" keys (X25519 and ML-KEM, signed), kept in the encrypted store. A message
to somebody who is away is sealed to one of them with the same hybrid exchange as today, and the key is deleted
when used. No public key server is needed, because contacts are pairwise. This changes D03-B and D04-A and needs
the outside protocol review; that is why it cannot be slipped into the MVP.

| Where it is held | Who learns what | Abuse and cost | Fits "no complications" |
|---|---|---|---|
| **A. The receiver's own helper** (the relay the receiver waits at keeps small sealed messages per meeting point) | the helper already sees the receiver's address and each join; it additionally learns that something waits and how much. It never sees the sender's address once two relays exist | storage on volunteers' computers: needs hard limits (for example a few dozen fixed-size messages per meeting point, some days, only for meeting points one of its own users registered). A laptop helper that is switched off loses or withholds them, so the sender keeps its copy until the receiver confirms | yes: nothing to set up |
| **B. The receiver's own always-on computer** (the Briar Mailbox model; Briar released it 2023-06-15) | nobody outside | none for others; only contacts can leave something | no: needs a second machine that is always on. Good as the preferred place when the user has one |
| **C. A friend's helper** | the friend learns when and how much mail the user gets, and roughly from how many people | small, bounded by friendship | partly: needs a friend who helps and consent on both sides |
| **D. DHT storage** | every storing node sees sizes, times and the lookup label; anybody can run such nodes | open to filling and to withholding; replication multiplies the load | looks simple, is the least reliable. Jami withdrew message relaying over its DHT; Session makes it work only with staked, paid nodes |

**Smallest safe version: A with strict limits, text only, with B used instead when the user runs an always-on
helper of their own.** C can follow as "Contacts only" helpers already exist in the plan. D never for messages.
Before any of it: the step 0 and step 3 measurements, because A is only as good as the share of helpers that stay
on.

**MVP or after: after.** Reasons: it reopens two base decisions, needs keys on disk that the MVP promised not to
have, puts stored data on volunteers' machines (a new duty and a new legal position for them), and needs the
protocol review. What the MVP should do now, at no real cost: keep message type numbers free for it in relay
protocol 2 (0x04, 0x05, 0x85, 0x86 are reserved for step 2; reserve two more), and keep D25-66 (waiting in the
sender's app) so the user's habit is already right.

**Is "offline delivery, then phone app, then groups" the right order? Yes.**

- A phone app without offline delivery cannot work: phones stop background programs, and D25-22 says the app ends
  when its window closes. Offline delivery is a precondition, not a rival.
- Groups without offline delivery need every member online at once; with it they become useful. Groups also need
  the largest review (T05). Third is right.
- Two insertions: the **Android and Windows trial of the Haskell core (D25-23) runs first and in parallel**,
  because a failure reopens the language question and that would change everything after it; and **opt-in history
  comes with offline delivery**, because a message fetched after a restart and lost at the next quit will be
  reported as a fault by every user.

## 4. Recommended order after the MVP

0. In parallel from the first day: the Android and Windows trial (D25-23, already decided); the outside reviews.
1. Two relays in a row and cover traffic, if the owner moves them out of the MVP (section 7, decision 2). They are
   designed and reviewed on paper already.
2. Offline delivery (option A with B), opt-in encrypted history, identity export file. The post-quantum ratchet
   of the MVP is extended here for loss and long-lived sessions ([PQ-RATCHET.md](PQ-RATCHET.md) section 9).
3. Introduction by a mutual contact (small, can be slotted in wherever a coding agent is free).
4. Phone app with the graphical desktop bridge (D25-21, D25-22); several devices designed here.
5. Groups (R3.1 as planned, on top of offline delivery).
6. Small files, then editing, deleting and disappearing messages.
7. Calls only when a graphical or phone app exists and a path that does not burden volunteer helpers.

The post-MVP document (POST-MVP.md) currently puts groups and the rendezvous service first (R3.1), then router port
mapping and UDP hole punching (MVP2, which D25-71 has since removed), then history and offline delivery (R4a).
That order predates the simple start and should be rewritten to the list above.

## 5. Hiding who talks to whom

### What each party learns (checked against SIMPLE-START section 5 and HOW-IT-COMMUNICATES section 8)

The tables there are honest and I found no overclaim. In short: a helper sees the address of whoever waits at it
and when; with one helper in the world it sees both ends of every chat; contacts never see the address unless
"Invite directly" is used; nobody but the two ends sees text.

### Against Briar, SimpleX, Session

| | Address hidden from the server or relay | Address hidden from the contact | Who runs the middle | Offline delivery |
|---|---|---|---|---|
| Briar | yes: Tor onion services per contact (Briar FAQ) | yes | Tor volunteers | own Mailbox |
| SimpleX | from the receiving server: two-hop routing, default since v6.0, Aug 2024; the first server still sees it | yes | preset or self-chosen servers | on the server, 21 days on preset servers |
| Session | yes: three-hop onion requests through its nodes | yes | staked node operators | node groups, 14 days by default |
| This project, step 1 | no: one helper sees both | yes | the owner's helper | none |
| This project, step 2 with independent helpers | from the far helper only; the own helper sees it | yes | volunteers, unvetted | none |

Consequences:

- Even with two relays the project sits between SimpleX and Tox, not beside Briar or Session. The documents say
  so; the public text must never use "anonymous".
- Volunteer helpers that anybody can start are weaker than Tor's or Session's against one party running many of
  them: there is no cost to join. The plan's answers (one candidate per /16, the drawn helper kept for months,
  several sources) are the right ones and are in the code (`RelayPick.hs:137-150`, `:366-370`).
- **The proxy is the strongest privacy tool in the plan for the price.** With a Tor the user runs, the helper sees
  a Tor exit, which is more than two unvetted relays give. It is scheduled last (step 5). Move it up.
- Fixed sizes and a delay of up to 2 seconds are cheap and stay. Steady cover traffic does little against the
  observer it is meant for unless traffic is also mixed and delayed much longer, and it is paid for by volunteers.

### The suspected hole: steering the choice of the own relay. It is real.

The rule it breaks is D25-78: "a relay named in a link never becomes the own relay by itself", reason given in
SIMPLE-START section 3: "else the inviter could learn the address".

The path, in the uncommitted working tree:

1. A link's relays are noted as `FromContact` (`OwnRelay.hs:88-93`, `OwnRelayRules.hs:69-70`). With nothing else
   known, one is drawn as provisional (`RelayPick.hs:447-449`).
2. The app waits at it and, on PARKED, asks it for helpers (`RelayPark.hs:385-390`, `:397-403`).
3. Every answer is recorded as `FromRelay`, **whoever the teller was**: `OwnRelayRules.hs:48` sets the source
   without looking at the teller's own source; `OwnRelay.hs:175-179` passes the teller only for the local-address
   check. The comment at `OwnRelay.hs:174` calls this "the least trusted source but contacts", yet
   `RelayPick.hs:70-76` ranks `FromRelay` above `FromDHT`.
4. `FromRelay` entries are full candidates (`RelayPick.hs:187`, `:373`). At the next round (at most 60 s later,
   `RelayPark.hs:121`, `:144`) the reason `ProvisionalGivesWay` fires (`RelayPick.hs:413`), is exempt from the draw
   limits (`:405-406`), and the own relay is drawn **only among relays the invitation's relay named**
   (`:442-449`). It is a counted, normal draw kept 60 to 120 days (`:462-474`); the screen no longer says
   provisional.
5. It stays: the drawn relay's own HELPERS answers are again `FromRelay`; the per-source limit of 8 is already
   filled by the first teller, so later honest ones are dropped (`RelayPick.hs:262`); a redraw for "more sources"
   needs two further kinds of source (`:423-438`), so entering one entry code afterwards changes nothing.

The test suite knows of it and steps around it: `test/Test/App/OwnRelay.hs:322` gives the card's relay no helpers,
with the comment "one the card's relay names would count as told by a relay".

The written rules have the same gap: STEP-1 section 2 says a provisional relay "is replaced at the first other
one", and TWO-RELAYS section 0 says the own relay is "drawn from helpers learned from other helpers", without
asking who named them.

What the attacker gains: a dishonest inviter (or a dishonest helper an honest inviter uses) who runs or names a
few relays in different /16 networks becomes the invited person's permanent helper. They learn that person's
address tied to their identity, when the app runs, when chats start and how much flows, and from step 2 which
relay each other chat goes to. Not message text. Severity: medium; it defeats an approved rule silently.

**Smallest fix:** a helper inherits the weaker standing of the relay that named it. In `helperHints`
(`OwnRelayRules.hs:45-50`), take the teller's best source from the stored state and record its helpers as
`max FromRelay tellerBest`; `noteHelpers` (`OwnRelay.hs:175-179`) looks the teller up in `rsKnown` and treats an
unknown teller as `FromContact`. Helpers named by a provisional relay are then provisional themselves, never
trigger `ProvisionalGivesWay`, and whatever is drawn among them is still shown as provisional; the rule carries
down a chain by itself. Add the test that line 322 avoids. Also correct the two rule sentences in STEP-1 and
TWO-RELAYS, and either the comment at `OwnRelay.hs:174` or the order in `RelayPick.hs:70-76` (as it stands a relay
can also move the stored address of a relay known from the DHT, `RelayPick.hs:243`; the key still protects against
impersonation, so that is a nuisance only).

Consequence to accept: somebody who entered with a friend's link alone stays "provisional, your friend's helper may
see your address" until an entry code, the DHT or their own entry gives an independent source. That is what D25-78
intends. It makes the shipped entry code of decision 1 more valuable: it is the independent source.

Residual, not fixable by this: anybody can announce relays in the DHT, so a patient attacker can still raise their
odds there. The existing bounds (8 per source, one candidate per /16, long keeping) limit it; it is a known limit
of open volunteer networks and is disclosed.

## 6. Post-quantum protection: the first exchange only

From the code:

- The session secret mixes the ML-KEM-768 secret with the X25519 results: `Crypto/Signal/PQXDH.hs:127-137`
  (`derivePQSecret`), encapsulation at `:215`, decapsulation at `:263`.
- Each handshake makes a fresh signed prekey and a fresh ML-KEM key pair: `Protocol/Handshake.hs:516-517`.
- The ratchet uses X25519 alone. `Crypto/Signal/DoubleRatchet.hs` imports no ML-KEM module (line 40 is the only
  key-agreement import); the root key step is `kdfRK rootKey dhOut` (`:288-296`) and `dhRatchet` feeds it two
  X25519 results (`:665-702`).
- `Crypto/PQWrapper.hs` (an outer ML-KEM layer per message) is kept out of every shipped program (its header,
  lines 9-12).
- SECURE-MVP.md states it correctly: "initial PQ establishment is not continuous PQ PCS". README says
  "post-quantum key exchange", which is accurate.

What it means:

- **Recorded traffic is protected against a future quantum computer.** Every later key descends from a root that
  contains the ML-KEM secret, so breaking X25519 alone opens nothing. This is the protection people mean by
  "harvest now, decrypt later", and it is there.
- **What is missing is post-quantum healing inside one session:** an attacker who once reads the session's keys
  from memory and can also break X25519 can follow that session to its end; with a post-quantum ratchet they would
  be shut out again after the next renewal.
- **Against Signal:** equal to Signal from PQXDH (2023) until SPQR. Signal announced SPQR, the "Triple Ratchet"
  with ML-KEM-768 in the ongoing ratchet, on 2025-10-02 (signal.org/blog/spqr). Signal is now one step ahead.
- **Against iMessage:** Apple's PQ3 (security.apple.com/blog/imessage-pq3, February 2024) renews a post-quantum
  key periodically during a conversation; Apple calls the first-exchange-only level "Level 2" and its own
  "Level 3". This project is at Apple's Level 2.
- **Why the gap is narrower here:** nothing about a session is stored, and every reconnect, restart and unlock runs
  the full hybrid exchange again with fresh keys. A Signal or iMessage session lives for months on disk; a session
  here lives until the connection drops or the app locks. The attacker described above must already be reading
  the memory of the running app, at which point they read the messages anyway.
- The identity signatures (Ed25519) are not post-quantum, as in Signal and iMessage; the documents say so.

**Owner decision, 2026-12-28: continuous post-quantum renewal of a running chat is part of the MVP.** How: a
sparse ML-KEM-768 ratchet beside the Double Ratchet, one 148-byte piece of a key or ciphertext inside the
encrypted text of every frame, the two keys combined per message as in Signal's published Triple Ratchet, with
mlkem-native's ordinary interface and no new primitive. A fresh secret enters every 8 + 8 frames (about every 20
minutes in a silent chat, driven by the keepalive). Full proposal, key schedule, evidence and work steps:
[PQ-RATCHET.md](PQ-RATCHET.md).

What still stays classical after it, and what a recorder with a later quantum computer learns from each: the
handshake's wrapping of the identity keys (who talked to whom, as keys), knocks (which belong to one pair), the
relay connection (meeting-point ids and lists), presence records (old addresses), and all signatures (nothing
about the past). Metadata only, never text. The identity wrapping is the one worth a threat row and a look in the
handshake review. Post-quantum signatures: later; Signal and iMessage have none either.

Until the ratchet is built, never claim more than "post-quantum key exchange".

## 7. The current plan

### Add

| Item | Why | Size |
|---|---|---|
| The steering fix of section 5, in B2 before it is committed | breaks D25-78 otherwise | small |
| A sign for a new message (bell or window title), switchable | no notice of any kind exists; a background terminal is silent | small |
| One line at first start: "Your identity lives only in this file; copy it to keep it" | copying `identity.store` already works (USER-GUIDE 13) and nobody will find that out | very small |
| A record that the step 0 trials ran, and their numbers | HANDOFF has none; HOW-IT-COMMUNICATES says "Nothing has run on the real internet yet"; the limits, the helping design and the choice about port opening all wait for it | - |
| Two reserved message types in relay protocol 2 for a later mailbox | avoids a second protocol change | very small |
| Continuous post-quantum renewal (owner decision 2026-12-28), steps Q0 to Q8 of [PQ-RATCHET.md](PQ-RATCHET.md) | decided | medium to large; after the first trial version, before the wire review and before relay limits are measured; Q0 and Q1 can start now |
| A threat row: the handshake hides the identity keys with X25519 only | a recorder with a later quantum computer learns who talked to whom, as keys | very small (the row); the cure belongs to the handshake review |
| What the app says when a relay still speaks the old protocol | HANDOFF notes that it says nothing | small |

### Remove or postpone

| Item | Why | Needs the owner |
|---|---|---|
| Two relays in a row (step 2) out of the MVP | no benefit with one operator; the riskiest new code in the plan (relays that connect onward on request); the proxy covers people at risk meanwhile | yes: D25-82, D25-71 in part |
| Steady cover traffic (half of D25-73) out of the MVP | weak against its target, paid by volunteers, needs measurements that do not exist | yes: D25-73 |
| Router port opening out of the MVP unless step 0 shows it is needed | parsers for router protocols are new attack surface; IPv6 and always-on helpers may suffice | no: SIMPLE-START already makes limits depend on measurement; it is a question of evidence |
| POST-MVP items MVP2 (UDP hole punching) | D25-71 removed direct connections; the document still schedules them | no: correct the document |

### Reorder

1. **Owner's real-internet trial as soon as B2 and C2 work, before the screens of E are polished.** It is the exit
   of step 1 and the first time anything meets a real network; findings there will change the screens.
2. **Proxy before two relays** (it is small, the module exists, and it gives at-risk users protection in the
   one-helper period).
3. **Helping (step 3) before two relays (step 2)** if two relays stay in the MVP at all: two relays are only
   meaningful once several operators exist, and "all servers gone" is the owner's first principle.
4. **Part R security fixes before the owner's trial**, at least the two that can lose an identity or a warning
   (a second running copy writing old data back; Ctrl+L discarding the "identity changed" warning).

### Risks to "start and communicate at once"

- **The inviter has no way in.** See decision 1.
- **The friend needs Linux x86-64 and a terminal.** No plan item changes that before the MVP; say it plainly in the
  README and make the post-MVP order attack it.
- **Both online at once.** D25-66 softens it; the screen text "Waiting for Anna to be online" is right.
- **One helper is a server in all but name** until others join (the plan says so). If it is down, nothing starts.
  D25-82 asks that others join before the release: make "at least three helpers under different operators and
  networks answer" a release condition, next to the existing "three starting nodes" item for the owner.
- **A generated passphrase must be typed back in full (D25-30)** before the first message. Briar also asks for a
  password; Session and SimpleX ask for nothing. Acceptable, but it is the longest step of the first minute; the
  usability sessions should time it.
- **The post-quantum ratchet is now in the MVP** and is new cryptographic protocol work: it adds to the outside
  review and to the gates. It does not touch the first minute of use.
- **Weight of the gates.** HANDOFF shows repeated full runs lost to load on a shared machine and to test races.
  Every item kept in the MVP is paid for several times in gate runs; this is the practical argument for the
  postponements above.

## 7a. Decisions for the owner

**Decision 1. How does the very first user get a way in? (reopens D25-79)**
New evidence: the inviter never has an invitation, so the entry-code step falls on every first user; none of the
15 apps has such a step; after the fix of section 5 an entry code is also what lets a link-only newcomer leave
the friend's helper.

| Option | Pros | Cons |
|---|---|---|
| A. As decided: no list, code from the project page | nothing in the program names a server | an extra errand before the first Invite; people give up there |
| B. A signed, expiring entry code as a replaceable file in the package; the first Invite offers it with the sentence of D25-83 and one button | start and communicate at once; still replaceable, still expires, the network does not depend on it (D25-69 holds); other distributors can ship their own | the project's helpers see the address of everybody who presses the button; a stale package has a stale code |
| C. Compiled in | simplest | cannot be replaced without a new build; contradicts D25-79 and D25-80 most |

Recommendation: **B.**

**Decision 2. Are two relays in a row and cover traffic part of the first version? (reopens D25-82 and D25-73)**

| Option | Pros | Cons |
|---|---|---|
| A. As decided: both in the MVP | the first version already has its final privacy shape; no protocol step later | the largest and riskiest remaining parts stand before the release; neither helps while one operator serves everybody |
| B. MVP = simple start, helping, proxy, the cheap always-on measures; two relays and cover traffic first after the MVP | much earlier first version; the two-relay design gets real traffic numbers first; at-risk users have the proxy | for the first version one helper can see who talks to whom, and the app says so (D25-84 already provides the mark) |
| C. Keep both, only reorder: proxy, helping, then two relays, cover traffic last | no decision reopened but the order | saves little time |

Recommendation: **B**; if not, C.

**Decision 3. Where may messages wait for somebody who is away? (after the MVP; changes D04-A)**

| Option | Pros | Cons |
|---|---|---|
| A. On the receiver's helper, small and limited, plus the user's own always-on helper when there is one | works for everybody without setup | stored data on volunteers' machines; a helper learns that mail waits |
| B. Only on a computer of the receiver's own | nobody else holds anything | most people have no such computer; the feature would exist for few |
| C. Never: keep "both online" | simplest, strongest promise | the gap against 13 of 15 apps stays; no phone app is possible |

Recommendation: **A**, designed and reviewed as the first work after the MVP.

**Decision 4. A sign when a message arrives (usability, D25-13).** Options: off; terminal bell; window title
change; both, each switchable. Pros: a background terminal stops being silent. Cons: a sound or title can give
away to a bystander that the program runs. Recommendation: title change on, bell off, both in Preferences; nothing
while the cover screen is up unless its "new messages" look is chosen.

## 8. What I could not confirm

- **Whether the step 0 trials have run.** No record in HANDOFF or TESTNET.md.
- **Briar's FAQ** (code.briarproject.org) refused the request (HTTP 403). That Briar has no voice calls, sends
  images, has no iOS app and offers introductions by a mutual contact is from my own knowledge, not re-read today.
  The Mailbox date (2023-06-15) and "one account on several devices is not possible" come from search results of
  the project's pages.
- **WhatsApp, Messenger, iMessage, Telegram, Viber, Threema, Wire, Element:** their offline delivery, groups,
  history, several devices and calls are stated from general knowledge and were not re-checked today; none of
  them decides a recommendation. Confirmed today only: WhatsApp usernames began 2026-06-29 (press reports).
- **Session Protocol V2:** announced December 2025 with forward secrecy and ML-KEM; whether it is live for
  ordinary users today is not confirmed. Session's 14-day storage and three-hop requests are from its documents
  as quoted in search results.
- **SimpleX:** two-hop routing default since v6.0 (August 2024) and the post-quantum double ratchet (v5.6, March
  2024, Streamlined NTRU Prime) come from search summaries of its blog; 21 days of storage from its privacy text.
  Its group and several-device details were not confirmed.
- **iMessage PQ3:** that renewal is periodic is Apple's own text; the figure "every 50 steps" is from a third
  party only and is not used above.
- **Jami:** that one-to-one messages need both online and that DHT message relaying was withdrawn comes from its
  FAQ and forum as quoted in search results, which may be dated.
- **Delta Chat:** multi-relay onboarding is from a news item of November 2026, not from its own documentation.
- **Tox:** "no attempt to cloak your IP address when communicating with friends" and pseudo-offline messaging are
  from its FAQ and wiki as quoted in search results.
- **The cover-traffic judgement** (little gain without mixing) is an expert judgement from the literature on
  traffic analysis, not a measurement of this design.
- **Nothing was run.** The steering path was traced by reading; the existing test comment supports it, but a
  failing test written first (as STEP-1 section 8 requires) is the proof.

## Sources (all read 2026-12-28)

- Signal, "Signal Protocol and Post-Quantum Ratchets", 2025-10-02: https://signal.org/blog/spqr/
- Apple, "iMessage with PQ3", February 2024: https://security.apple.com/blog/imessage-pq3/ ; analysis: https://eprint.iacr.org/2024/357
- Session Protocol V2: https://getsession.org/session-protocol-v2 ; Privacy Guides, 2025-12-03: https://www.privacyguides.org/news/2025/12/03/session-messenger-adds-pfs-pqe-and-other-improvements/
- Session routing and storage: https://docs.getsession.org/session-network/session-protocol/onion-requests-and-message-routing ; https://getsession.org/faq
- SimpleX v5.6 post-quantum ratchet (2024-03-14): https://github.com/simplex-chat/simplex-chat/blob/stable/blog/20240314-simplex-chat-v5-6-quantum-resistance-signal-double-ratchet-algorithm.md
- Briar Mailbox released, 2023-06-15: https://briarproject.org/news/2023-briar-mailbox-released/ ; FAQ (not reachable today): https://code.briarproject.org/briar/briar/-/wikis/FAQ
- Tox: https://tox.chat/faq.html ; https://wiki.tox.chat/users/offline_messaging
- Jami: https://docs.jami.net/developer/jami-concepts/swarm.html ; https://forum.jami.net/t/restore-the-option-of-relaying-short-messages-between-contacts-through-dht/2891
- Delta Chat: https://fosdem.org/2026/schedule/event/deltachat-chatmail-relays-multi-transport ; https://alternativeto.net/news/2026/11/delta-chat-drops-unencrypted-email-adds-decentralized-onboarding-across-community-relays/
- WhatsApp usernames: https://www.macrumors.com/2026/07/17/whatsapp-rolling-out-new-username-feature/
