# What a contact with a modified UmbraVOX can do to an honest user, and what to do about it

Date: 2026-12-29. Reviewer: the expert reviewer the owner asked for, at high effort.
Read: the tree at HEAD 03cd0d37 with its uncommitted step 6 work, and the step 5
draft (an earlier state of [step-5/](step-5/README.md)).
Read-only. Nothing was built or run: every fault below is found by reading and
has no failing test yet. The relay code was read for what a contact can steer,
not reviewed again as a whole (that is `doc/recovery/TWO-RELAYS-REVIEW.md`).

## The short answer

A contact is the other end of the conversation. Whatever their program is,
they hold the keys and the text of that conversation, and nothing can change
that. What the program can and must guarantee is narrower and is the rule to
design by:

> **What protects a user is done by that user's own app and depends on nothing
> the other app says.** The other app may ask ours to do more; it can never
> make ours do less, spend without a limit, or say something it has not
> measured.

The present code keeps this rule for the keys, the frame sizes, the versions
and the relays. It breaks it in four places of availability (a contact can
freeze or fill the honest app) and the step 5 draft breaks it in four places of
"More privacy" (the screen believes the other app; the other app switches our
pace; the other app, or its network stack, can cut holes in our pace; "online
status unknown" is a promise that only the other app can keep).

---

## 1. What a modified contact app can and cannot do (present code)

### 1.1 Cannot do: the program refuses it

| Attempt | Why it fails | Where |
|---|---|---|
| Downgrade to an older handshake, or one without ML-KEM | One version byte, compared for equality on both sides; no negotiation; the bundle's ML-KEM key is not optional | `Protocol/Handshake.hs` 134, 163, 452 |
| Send unpadded frames, or frames of a size that tells more or less than the class | The receiver recomputes the size from the length inside and checks the zero bytes; anything else ends the session | `Chat/Wire.hs` 124-130; `TUI/Actions/Session.hs` 779-783 |
| Repeat, reorder, skip or garble a piece of the post-quantum exchange | Each field must be exactly the one expected (kind, epoch, index, zero spare bytes); anything else ends the session and wipes it | `Crypto/Signal/PQRatchet.hs` 254-266 |
| Send an ML-KEM key that is not valid | `BadEncapKey`, session ends | `PQRatchet.hs` 284-290 |
| Make us keep old epoch keys for ever by never moving to the new epoch | More than 3 epoch keys held: `TooManyKeys`, session ends | `PQRatchet.hs` 327-332 |
| Make us store message keys without limit | 1000 per step, a total limit, 48 hours | `DoubleRatchet.hs` 230-260 |
| Make us redial without pause by taking each call and dropping it | The delay goes on doubling to 60 s when a chat is lost again soon | `App/KeepSession.hs` 457-470 |
| Mark a message "delivered" that we did not send in this session | Only an id of a frame registered in this session's table counts; unknown ids change nothing | `App/Delivery.hs` 71-75 |
| Take another contact's name, change a name the user gave, or put control characters on the screen | Printable ASCII, at most 64; taken only when the contact has no name; a clash is refused; the status line says "(not checked)" | `Session.hs` 877-903; `Identity/Pin.hs` `sanitizeDisplayName` |
| Choose our first relay | Our own relay is never one that only a contact, a card, or a relay named by such a relay has named, as long as another is known; the contact's relay is only the second | `App/RelayPick.hs` 272-280, 633-635, 686-693; `App/RelayRoute.hs` 74-80, 96-103 |
| Turn two relays into one by making a relay fail | A refusal of our own relay other than "full" or silence never leads to one relay; a failure of the contact's relay never does | `RelayRoute.hs` 158-173, 183-195 |
| Make us connect to a machine in our own network through a relay name | Looked-up names must be public addresses; EXTEND refuses others at the first relay (an address literal with one relay alone: see P6) | `App/Relays.hs` 192-215; TWO-RELAYS.md section 4 |
| Disguise where a link goes | The link dialog shows the real address and says the site will see our address | `TUI/Editing.hs` 672-686 |
| Reach us after Block, or as a request without limit | A blocked identity gets no session; a request holds a bounded number of messages and is never acknowledged before Accept | `Session.hs` 92-99, 233-238 |

### 1.2 Can do, and it is in the nature of things

- **Read, keep, copy, photograph and pass on** every message, for ever, and the
  keys with them. "Delivered" from such an app is only its word (the help text
  already says "their app added it to the conversation. It does not mean they
  read it").
- **Know our address in the normal mode.** The default path is "direct first,
  relays as backup" (`Startup.hs` 253). The user guide says so (section 17).
  Only relay-only hides the address from a contact.
- **Know when we are online**: an open chat is an online user.
- **Estimate how far away we are** by timing answers. The 0 to 2 s wait of the
  draft does not stop this: the contact sends many keepalives and takes the
  smallest answer time. Relays blur it; nothing in the app can remove it.
- **Mark our line for somebody who watches the network.** The contact decides
  when frames arrive at our computer and how many. No app on our side can
  hide what arrives. This is true with and without "More privacy".
- **End the session when it likes**, by sending a frame we refuse or by
  hanging up. Our app dials again, with a delay that we choose.
- **Use weak, repeated or published keys on its own side**, and keep every old
  key. Forward secrecy and healing protect against a thief of keys, never
  against the other end. Our side still draws its own secrets fresh, and no
  choice of theirs can make two of our sessions share a key (the chain goes
  through the session secret and the transcript).
- **Name its own computer as "its relay".** That is legitimate: it is where it
  waits. It sees our first relay's address, not ours. With **no relay of our
  own** and exactly one named by the contact, the contact's relay serves alone
  and sees our address; the chat says so (`RelayRoute.hs` 99-100, 163). With no
  relay of our own and two named, the dial is refused. A new user whose only
  source of relays is one person's card is in that person's hands until
  another source is known; the guide says so (section 5.3).

### 1.3 Can do today, and should not be able to: faults in the present code

Found by reading; none has a test.

**P1. A contact whose app does not read can freeze the whole program.**
`TUI/Input.hs` 1161 calls `sendCurrentMessage` on the interface thread. It
reaches `sendToSessionWith` (`TUI/Actions/Session.hs` 394), which takes the
write lock (403) and writes to the socket (434, 443). `Network/Transport.hs`
321 is `sendAll` with no time limit.
*Failing case:* the contact's app sends keepalive pings quickly and reads
nothing. Each ping is answered (P2); the answers fill the socket buffer; one
answering thread then blocks in the write and holds the write lock. The user
presses Enter in that chat: the interface thread waits for the lock and the
program no longer reacts, in every chat, until the other side closes. The
keepalive does not end the session, because pings keep arriving
(`KeepSession.hs` 122-127). The code knows the risk for its own ping
("a dead connection can block the write", `KeepSession.hs` 326) but not here.

**P2. One thread for every keepalive ping.** `Session.hs` 860-864 forks a
thread per ping. Once the write is blocked (P1), every further ping of 495
bytes leaves one more thread waiting: memory grows as fast as the contact
sends.

**P3. No limit on what an accepted contact can make us hold.** A received text
is put at the head of a list that is never cut (`Session.hs` 938,
`App/Types.hs` 185); a frame may be 64 KiB (`Defaults.hs` 104); the list of ids
to acknowledge grows the same way (`Delivery.hs` 88-92). *Failing case:* 16,000
texts of 64 KiB are 1 GiB of memory, and of disk when "save messages" is on. A
request is bounded (`holdRequestMessage`); an accepted contact is not.

**P4. Repeated notices repeat the work.** Every relay notice rewrites the
encrypted store, also an unchanged one (`Session.hs` 507, `Identity/Store.hs`
1833). Every acceptance notice with another capability rewrites it too and
wakes the relay runtime, which publishes and parks under the new value
(`Session.hs` 602-603, 619-621). *Failing case:* the contact alternates two
capabilities: our app writes its store and talks to its relays in the
contact's rhythm, which is also visible on our line.

**P5. The post-quantum renewal can be stalled for ever, silently** (known:
threat model A141, "a peer can stall the renewal"). `PQRatchet.hs` 254-258
accepts empty fields without end from an answerer that never starts its
ciphertext. Our app keeps its decapsulation key in memory for the life of the
session, no epoch ever finishes, and nothing is counted or said. A malicious
contact gains nothing by it (it has the text). A contact with a broken or cut
down app silently removes the healing for both. This is a weakness of the
rules, not a programming fault.

**P6 (not confirmed, to be checked by a developer). A relay notice may name a
private address.** `Identity/Pin.hs` 214 (`relayHostOk`) accepts any address
literal, and `receiveRelayNotice` stores it. A name is looked up as a public
address only (`RelayRoute.hs` 108-116), but for a literal I found no check
before the dial of one relay alone (`RelayRoute.numbered` 115,
`App/RelayJoin.hs` 173). With two relays our own relay refuses the EXTEND.
*Possible case:* a user with no relay of their own; the contact names
`192.168.1.1` as its relay; the app connects to that machine in the user's own
network. The threat model names a residual of this kind for stored host names
(A79). If confirmed: refuse a relay notice that names an address which is not
public, at receipt.

---

## 2. "More privacy" (the step 5 draft)

### 2.1 What the draft gets right

- **Their words cannot stop our pace.** With our switch on, `PaceEnd` and
  `PaceNo` only change what we believe of them; `Outbound.follow` (109-112)
  keeps the schedule while `obOwn` holds. Checked.
- **Nothing that arrives changes when or how large our frames are.**
  `Pace.step` and `onTick` use the clock and the queue only; every frame in
  steady mode is of class 256, also our answers (they are cut into parts). A
  missed tick is not made up for by the app.
- **The pace has no parameter.** A contact can ask for it or end it, nothing
  else: not the tick, not the size. Keep it so.
- **Parts are bounded** (96 parts, 20,160 bytes, one message at a time, strict
  order), and a request that is still waiting makes us send nothing.

### 2.2 Faults of the draft, each with the case

**S1. "Steady" is what the other app says, not what happens.**
`MorePrivacy.hs` 72 sets `obPeer = True` when they ask, 75 when they answer
yes, and `paceState` (82-88) says `Steady` from that flag alone. Nothing counts
what arrives. *Case:* a modified app answers `PaceYes` and sends as it likes;
the screen says steady. The design says "the state shown is true"; this is not.

**S2. A contact can switch our pace on and off as often as it likes**, when
our own switch is off (`MorePrivacy.hs` 68-74; `pePermit` is always True,
`Outbox.hs` 156). Each start and stop is visible on our line, so the contact
can write a pattern into our traffic; and it spends our data and our helper's
allowance (34 MB a day counted at each helper for one chat at 5 s; three such
chats use up the 100 MiB of a home helper for one address, and our other chats
then fail there).

**S3. The other side, or its network stack, can cut holes and bursts into our
pace.** The writer blocks in the socket write. With a direct connection the
receiver controls the TCP window: while it is closed our frames wait in the
kernel's buffer (tens to thousands of frames at default sizes) and leave
together when it opens. The app's rule "no burst after a stall" holds in the
app, not on the wire. Nothing measures whether our own frames left on time, so
our own direction is called steady too without knowing. Through our own relay
this is much weaker (our relay reads at once), which is one more reason that
the pace belongs with relay-only.

**S4. "Online status: unknown" is kept by the other app, not by ours.**
`App/Presence.hs` hides the mark on the screen of the app that *received* our
request. Publishing, listening and the open chat are unchanged. A modified
app, or an older one, shows the truth. The design's sentence "the contact sees
unknown" must not be promised to the user.

**S5. Answers fill the one queue.** Every `PaceAsk` is answered with a frame
(`MorePrivacy.hs` 73), every ping with a pong. In steady mode the queue of 256
empties at one frame per tick. *Case:* 256 requests, and the user's next text
waits 21 minutes or is refused with "Too many messages waiting". It harms only
the chat with that contact, but it should not be possible.

**S6. A filler counts as an answer.** `heard` is called for every frame, so a
paced contact always clears "Not confirmed yet" although its app has taken
nothing (the draft's own doubt). Fillers should count for "the connection
lives" only.

### 2.3 The owner's questions

- **Says it joins and does not:** possible, and not preventable. It lowers
  nothing below what our own switch gives: our direction stays paced. What
  shows is when *they* send to us. The app must not call that steady (S1).
- **Asks for the pace to cost data or battery:** possible today without a
  limit (S2). With a fixed pace and a budget the cost is bounded and stated.
- **Switches it on and off to mark or time the user:** possible today (S2).
  A hold time and a limit on starts make it too coarse to be a useful mark.
  A contact can mark our line anyway by what it sends us (1.2).
- **Bursts or stalls as a signal:** in its own direction always, and nothing
  can stop that. In ours through S3, and by ending the session.
- **Lowers the user's own protection:** not through the pace messages
  (checked, 2.1). Through S3 on a direct connection, yes, until that is closed.
- **Can one side's protection be lowered by the other?** With S2, S3 and S5
  closed: no. One thing stays, by nature: whoever is at the other end can end
  the connection, and a start and an end are visible.
- **Does the honest app notice, and what may it say?** It can notice, and the
  draft does not. It can count, over the last minute, the frames that arrived
  and their size class, and whether its own frames were written on time. It
  may then say, each from its own measurement:
  - "From you: steady" only while every frame of the last minute left on time;
  - "From NAME: steady" only while one frame of the small class arrived at
    about every tick; else "From NAME: not steady. Somebody watching the
    network can see when NAME writes."
  It may never say that their app *is* keeping the pace honestly: even pacing
  can hide a signal, and what we see arrive is not what leaves their computer.
  And "not steady" may be the network and not the contact; the line must not
  accuse.

---

## 3. What no program can prevent, and why a "genuine app" check is no answer

**Cannot be prevented.** The contact can save, copy and pass on everything
they can read; keep every key; run any program that speaks the protocol; and
tell anybody when and with whom they talked. Messages that vanish, a ban on
screenshots, "read once": each is a request to the other program, never a
guarantee.

**Remote attestation or a "genuine app" check.** I agree with the premise of
the question: it is not a solution here.

1. **It needs a judge.** Attestation is a signature by a hardware maker
   (TPM, SGX, a phone's key store) over what was started. Somebody must decide
   which builds are "genuine" and hold the list. In an open, decentralised
   program that somebody would be a central authority over who may talk: it
   shuts out people who build from source, forks, other systems and free
   hardware, and it is a single place to press or to bribe.
2. **It proves the wrong thing.** At best it says which program was started.
   It says nothing about the terminal that draws the text, the system below,
   a second program reading the screen, a camera, or the person. UmbraVOX is
   a terminal program on general desktop systems: there is no measured chain
   up to it at all.
3. **It breaks.** Keys of such hardware have been extracted again and again;
   a determined contact presents a "genuine" proof and runs what they like.
   The honest majority pays the price and the attacker does not.
4. **It costs privacy.** The proof names a device. A program whose aim is that
   nobody can tell who talks to whom must not make every user show a
   certificate chain of their hardware.
5. **It teaches the wrong trust.** A badge "genuine app" invites users to
   believe the other end more than they should.

What is worth having is the other direction: that a user can check **their
own** copy (signed releases, reproducible builds; `./uv dist reproducible`
exists). That protects against being handed a modified program, which is the
other way a "modified program" hurts, and the worse one.

The answer of this design is instead: strict checks of what arrives (section
1.1), every protection done locally, limits on what the other app may ask,
and screens that say only what was measured.

---

## 4. Measures

### 4.1 Faults in the present code

| # | Measure | Stops | Cost | File | Test | MVP |
|---|---|---|---|---|---|---|
| P1 | No socket write on the interface thread: the step 5 writer queue (`App/Outbound`, enqueue never blocks). Add a time limit for one write (30 s, then end the session) | A contact freezing the program | In the draft already; the limit is some 10 lines | `App/Outbound.hs` (draft), `Network/Transport.hs` 321 | A transport whose send never returns: Enter returns within 100 ms with "Too many messages waiting" or "not connected"; the session ends after the limit | Yes. If step 5 slips, do this part alone |
| P2 | At most one pong owed per session (a flag, not a thread per ping) | Memory growth by pings | Small | `TUI/Actions/Session.hs` 860 | 10,000 pings into a stalled transport: thread count and queue stay bounded | Yes |
| P3 | A limit per chat: lines and bytes held in memory (oldest dropped, with one note); at most 4096 ids waiting to be acknowledged; a rate over which the session ends with a plain line | Memory and disk filled by a contact | Small; one usability choice (decision 2) | `App/Types.hs` 185, `Session.hs` 938, `App/Delivery.hs` 91 | Flood of maximal texts: memory stays under the limit; the note is shown | Yes |
| P4 | An unchanged relay notice or capability changes nothing; one change of capability per session; a few relay notices per hour | Store rewrites and relay traffic in a contact's rhythm | Small | `Session.hs` 498-515, 602-603 | Alternating notices: one store write, one nudge | Yes |
| P5 | A count: no epoch finished within 256 frames received after our last key piece (or one hour of traffic): end the session and dial again, which renews everything; after three times in a row say so on the Connection page | A silent end of post-quantum healing | A rule of the protocol: `Spec.PQRatchet` and the vectors change, owner approval of the specification | `Crypto/Signal/PQRatchet.hs` 254-258, `doc/recovery/PQ-RATCHET.md` | An answerer that sends empty fields only: session ends at the bound; an honest slow answerer does not trip it | After the MVP (decision 3); it is stated honestly today |
| P6 | If confirmed: a relay notice that names an address which is not public is refused at receipt | A contact making our app connect into our own network | Small | `Session.hs` 498-515, `Identity/Pin.hs` 214 | A notice naming 192.168.1.1 or 127.0.0.1: refused, nothing stored, nothing dialled | Yes, if confirmed |

### 4.2 Step 5, before it is built

| # | Measure | Stops | Cost | File | Test | MVP |
|---|---|---|---|---|---|---|
| S1 | Measure both directions: a pure meter beside `Pace` (frames and classes arrived in the last 12 ticks; own writes finished within one tick). `paceState` from the meter, never from `PaceYes` | A false "steady" | About 60 lines, pure | `App/Pace.hs`, `App/MorePrivacy.hs` 82-88 | A peer that says yes and sends nothing, or bursts, or large frames: "not steady" within a minute; an honest peer with 1 s of network jitter stays steady | Yes, with the switch |
| S2 | If the app joins on request: fixed pace (as now); once started it holds for at least 15 minutes plus a random time, also after `PaceEnd`; at most one start an hour for each contact; at most two chats paced by request, more only while our own switch is on; refuse (`PaceNo`) when the own helper's allowance would not carry it; a setting "never join" | Marking by on and off; unbounded cost | `pePermit` must be written; some 80 lines | `App/MorePrivacy.hs` 66-76, `App/Outbox.hs` 156 | Toggling a hundred times: one start; a third asking contact gets no | Yes, with the switch |
| S3 | On a paced connection: small send buffer, no delay option, a write that is not done within one tick counts as a stall, and after a few the state is "not steady"; say in the guide that the pace is meant for relay-only | Holes and bursts made by the receiver | Small; socket options are new here and need a look at each transport | `Network/Transport.hs`, `App/Outbound.hs` 167-172 | A receiver that stops reading for 30 s: no burst larger than two frames on the wire (lab capture), state changes | Yes, with the switch; the lab capture may follow |
| S4 | Word it as it is: "their app is asked not to show whether you are online". Promise nothing | A false promise | Words | `DESIGN.md` section 2, user guide | Text test | Yes |
| S5 | One answer of each kind may wait (pace answer, pong); a repeat replaces it | The user's texts delayed by a contact's requests | Small | `App/Outbound.hs`, `App/MorePrivacy.hs` 73 | 300 requests: one answer queued, the next text leaves at the next tick | Yes, with the switch |
| S6 | A filler counts for "the connection lives", not for "their app answered" | A false end of "Not confirmed yet" | A few lines | `Session.hs` (draft) 713-720, `App/Delivery.hs` `heard` | Fillers only, no acknowledgement: "Not confirmed yet" appears after 30 s | Yes, with the switch |

### 4.3 Improvements, later

- A constant extra delay for each contact (drawn once, kept) in place of a new
  random one for each answer, so that timing answers gives the distance plus
  an unknown, not the distance. File `App/Outbox.hs`. After the MVP.
- After Block: offer a new draw of the own relay (the blocked contact knows
  it), within the existing limits on draws. File `App/RelayPick.hs`. After the
  MVP; until then say it (4.4).
- A relay that delivers to its user at a steady pace whatever arrives. That
  alone would hide what a contact sends us. A different project.

### 4.4 To be said honestly to the user (words only)

1. "The person you talk to can keep and pass on everything you send. UmbraVOX
   cannot check which program they use." (Guide section 17 has the first half.)
2. "Delivered means their app said it has it."
3. More privacy: "Your app sends at a steady pace. Whether theirs does is
   measured here and shown; it cannot be forced."
4. More privacy: "Their app is asked not to show whether you are online. An
   open chat shows it anyway."
5. Block: "They can no longer reach you. They still know the helper you used
   and any address they saw."
6. In PQ-RATCHET.md and the assurance matrix (there already): a peer can stall
   the renewal.

---

## 5. Recommendation for the open choice

**Join in and say so, within limits that our app sets** (S2), with one setting
to refuse.

- *Ask first* puts a question on the screen that a modified app can send again
  and again, and the moment of the answer tells the contact that the user sits
  at the keyboard. It protects against a cost that a budget bounds better.
- *Only their side* is the safest and simplest (no request message at all),
  but leaves the protection of both half done unless the friend finds and sets
  a switch. It is the right fallback: it is what happens anyway when our app
  answers no.
- *Join in* never lowers the joiner's protection: more cover is added, and the
  joiner's own switch and schedule are untouched. What it costs is data, and a
  coarse mark by on and off; S2 bounds both. The screen says: "NAME asked for
  a steady pace. Your app keeps it in this chat (about 9 MB a day)."

If S1 to S3 cannot be done with the switch, choose *only their side* for the
MVP: it needs none of them but the measuring.

**The limit on what a contact's app may ask of ours, as a rule for every
future request message:** no parameter chosen by them; a fixed, stated cost
under a budget of ours; it may add protection and never remove or pause one;
not more often than a rate of ours, with a hold time; and our screen reports
what we measure, never what they say.

---

## 6. For the owner, in plain words

- The person you write to can always keep and pass on what you send, whatever
  program they use. No program can change that or check what they run.
- A changed program on their side cannot read other chats of yours, weaken
  your keys, make you use an older version, or pick the helper that sees your
  address.
- Today it can do four things it should not: make your program stop reacting,
  fill your memory, make your program rewrite its files again and again, and
  quietly stop the extra key renewal. The fixes for the first three are small.
- "More privacy" as drafted believes what the other program says. It must
  measure instead, and say "steady from you" and "steady from NAME" each only
  when it has seen it.
- As drafted, a contact could also switch your steady sending on and off at
  will. With a fixed pace, a hold time and a budget this costs you little and
  tells nobody anything useful.
- "Hide that I am online" cannot be promised: only the other program could
  keep that promise.
- A "genuine app" check would need a central judge, can be faked by the
  people it is meant to stop, and would name your device. What helps is that
  you can check your own copy.

## 7. Decisions that are the owner's

| # | Decision | Choices | For | Against |
|---|---|---|---|---|
| 1 | When a contact's app asks ours for the steady pace | **Join in and say so, within limits (recommended)** | Protection of both without a step by the friend; cost bounded | A contact can make your app send about 9 MB a day in that chat |
|   |   | Ask first | Nothing is spent without a yes | A question a modified app can repeat; the answer shows you are there |
|   |   | Only their side | Nothing can be asked of your app; simplest | Half the protection unless the friend sets the switch too |
| 2 | When a contact sends far more than a person can | **Keep the newest lines, drop the oldest with one note (recommended)** | The chat goes on; memory is bounded | Old lines of that chat leave the screen |
|   |   | End the chat with a plain line | Clear; stops the load | An honest fast paste could trip it if the bound is low |
| 3 | A contact's app that never finishes the key renewal | **After the MVP: end and restart the chat at a bound (recommended)** | No change to a specification approved today | Until then the renewal can stop without a word |
|   |   | In the MVP | Closes it now | Changes the approved rules, vectors and F\* text; one more review |
|   |   | Never; say it in the documents only | No work | A broken app of a friend removes the healing silently |
