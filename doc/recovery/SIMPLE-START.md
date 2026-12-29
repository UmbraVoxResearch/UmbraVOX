# Simple start: from the first start to the first message

**Status: APPROVED and authorized to build by the owner, 2026-12-27, order of D25-82 as changed by D25-87. State of the work: [HANDOFF.md](HANDOFF.md).**
Decisions: D25-64 to D25-85 ([owner decisions](OWNER-DECISIONS.md)). What is not in that list is a proposal.

## 1. Goal

Start, choose a name and a passphrase, press **Invite**, send one link; the friend pastes it; both chat. No address, port, relay
or list to find.

**Principle (D25-69): the network hosts and supports itself.** Lab test "all servers gone": a network grows from a few first
nodes; these are switched off for good; all clients restart; everybody finds their contacts again, and a new user joins with
nothing but a friend's link. The program too can be passed on by a friend and checked by its signature.

**The model in one sentence (D25-71):** everything over the internet goes through relays that the users themselves provide; if
you like, you can also find people nearby.

## 2. What the user sees

First start, one screen (D25-64): name (filled in), passphrase (typed twice or "Make one for me"), "No outside experts have
checked its security yet". Start / Quit. Nothing about helping: nothing is opened or announced on the first day.

Empty main screen: **Invite someone**, **I have an invitation**.

    +-- Invite someone --------------------------------------------------+
    |  For      [ Anna                 ]  only you see this              |
    |  (o) One person    ( ) Several people                              |
    |  [ ] Ask me first                                                  |
    |  Valid for 7 days                                                  |
    |        [ Copy link ]  [ Show QR ]  [ Save ]  [ Close ]             |
    +--------------------------------------------------------------------+

The friend pastes it: "Connect with "Quiet Heron"?", then the chat, with "Not verified yet: compare the safety number."
One person: the first user is connected at once and the link is used. Several people: each is accepted by hand. "Ask me first"
changes either (D25-67).

Menus: **Invite**, **Chats**, **Settings**, **Help**; the rest under Settings, Advanced. One word, *invitation*, replaces card,
request code and share. The list "Invitations" replaces the planned "My Cards".

State of the own connection, never a network size (it cannot be known and can be faked):

| State | Shown |
|---|---|
| no helper answers | "Waiting for a helper"; for a code just entered "None of the helpers in this code can be reached" or "This code has expired" |
| one relay on the path of this chat | Connected, with a small mark; the sentence "One helper can see who is talking" on the Connection page (D25-84) |
| two relays | Connected |
| the friend is not there yet | "Waiting for Anna to be online"; the app keeps trying by itself |

A message to somebody offline waits in the sender's app until both are online (D25-66), shown as waiting, can be taken back, and
is lost at quit or a full lock, which the quit question says.

## 3. How a message travels

    your app -> your relay -> your friend's relay -> your friend's app

- Inner layer: the present end-to-end session. Outer layers: app to own relay; and app to the friend's relay, inside the first,
  so that the own relay does not learn which meeting point is joined.
- Each side chooses only its own relay. The link carries the inviter's two relays and keys and a one-time secret, not the
  inviter's address.
- **A relay named in a link is used to reach that person and to ask for other helpers, never kept as the own relay** (else the
  inviter could learn the address). If it is the only one known, it serves until another is found, and the state line says so.
- **Nobody is their own relay by itself.** If no helper can be reached, "Invite directly" appears; both sides are told that the
  address is shown.
- A lost connection is taken up again by itself, with a small regular sign of life. Today there is neither.
- The first relay is drawn once and kept; it is replaced only when it stays away. Reason: changing often makes meeting a spy
  more likely (the lesson of Tor's guards).
- A contact serves as the user's relay only if the user chose that, since a relay sees the address.
- No direct connections over the internet and no hole punching: hole punching needs a reachable third computer, which can pass
  on text itself. Replaces D25-65.
- **Find people nearby**, off at first: the present local discovery, also without internet.

**Relay choice (D25-74, D25-75).** Automatic at first. Under Advanced: My choice, with paste, QR, or a pick from the relays
found, and "Never use this relay". If none of the chosen ones can be reached, the app asks, once per outage, whether to use
automatic ones until they are back; until answered it waits. Automatic changes a present rule: today an announced relay is used
only after the user added it.

## 4. How the network carries itself

**Way in (D25-79, D25-80).** The program ships no list. A newcomer enters with a friend's link, or with an **entry code** (text or
QR) from the project page or anybody else. A code names one to four helpers, by
address or by name. It is the present signed list, relays only, without the question whether the signer is trusted; its expiry
and order stay. When it is entered the app says: "The helpers in this code will see your internet address. Only use a code from
a source you trust." (D25-83). Anybody who runs a helper can make one, publish it
or pass it on privately, also for countries where the public ones are blocked; a helper can stay unannounced for that. A
code is a way in only: soon after, the app knows other helpers and the code is no longer needed. The start screen offers "I have
an invitation or entry code". If somebody presses Invite
and no helper is known, one dialog offers: enter an entry code, invite directly (only if the app has seen that it can be reached),
find people nearby; else it says "Ask somebody who uses UmbraVOX for an invitation or an entry code."

**Everybody helps who can (D25-81).** Nothing is opened or announced on the first day. When the app finds that the computer can
be reached or can open its router, one message says so, with "Help everyone" set and "Off" beside it (helping only people one gives a code to is under Advanced);
people who cannot help are never asked. Limits per address, connection and day; own chats first, then contacts, then everybody
alike: people who cannot help are not served worse, since many of them sit behind routers they do not control, and a claim to
help cannot be checked. No token, no ledger. Helping runs as a process of its own without access to the identity store. The same
program runs without a screen on an always-on computer. Room in the protocol for a computing puzzle under load, built when needed.
Local counter: "You helped 12 connections today".

**Changing addresses.** A helper is known by its key, not its address: it announces a new address at once, and clients that lost
it look it up by key. A computer behind carrier NAT cannot help and is told nothing about it.

**How it grows.** First one helper run by the owner, then others. Every user who can be reached becomes one; clients learn
of them from their relay (a new request, HELPERS) and from the DHT; helpers a contact names are kept with that contact and
used only to reach them; clients, keep about 20 (encrypted, helpers keep their key), and draw their own
relay among them, one candidate per network. It does not grow by itself if nobody can be reached: this is measured first.

**Until others join, the first helper is a single point:** if it is off, nobody can start or go on. The network is then not yet
self-hosting, and the documents say so. Its entry carries a name, not a number, so that its address can change.

**Small networks:** contacts exchange new relays over the open chat; with few helpers known the app says "If you cannot reach each other any more, send a new invitation."

## 5. Privacy

| Who | Learns | Does not learn |
|---|---|---|
| The friend | name, messages, when online, the relay | the address |
| Own relay | the address, when active, the other relay | messages, the friend's address |
| The friend's relay | the same of the friend | messages, the own address |
| Nodes | addresses of apps that ask them | names, messages, contacts |
| Internet provider | that helpers are contacted, probably that it is UmbraVOX | messages, to whom |

Always on, in the MVP (D25-72): one size for short messages; a random delay up to about 2 seconds; relays of the two sides in
different networks where possible; a separate, changing meeting point for each contact and decoys, as now.

One switch **"More privacy"**, off at first, also in the MVP (D25-73):

- **Cover traffic:** packets at a steady pace, real or empty; about 9 MB a day and connection at one 512-byte packet every 5
  seconds. Pace and load on relays are measured before they are set.
- It does not hide that you are online: only the contact's app could keep that (D25-107). A contact's app that asks for the
  steady pace gets it within limits (D25-105).

**Proxy (D25-76)**, under Advanced: a SOCKS5 address, for example a Tor the user runs. With it set, every internet connection goes
through it, names are looked up by it, and if it is not running the app waits and never goes around it. No router port is opened,
the app does not help others, and nearby discovery is off, since each would show the address. Shown as "Connected through your
proxy", never as anonymous. The friend needs no proxy. Tor's exits may refuse unusual ports, so relays must be able to offer a
common one. Tested in the lab with a local proxy, never the public Tor network. `Network.Transport.Socks5` exists and is tested,
but nothing uses it yet.

The switch says in one sentence what it costs, and that nothing hides a user from somebody who watches large parts of the
internet for long.

Not protected, and said so: two relays that work together; somebody who watches both ends; very small networks; that UmbraVOX is
used at all; an infected computer.

## 6. Risks

| Risk | Answer |
|---|---|
| Too few reachable users | port opening, IPv6, always-on helpers; measured in the test network before the limits are set |
| A relay asked to connect onward is misused to reach other computers | it connects only to public addresses that prove a relay key in the handshake, and passes nothing on before; limits per user |
| Many fake relays or nodes | several sources, different networks, the first relay kept, "Never use this relay", contacts pinned to keys |
| Someone intercepts a one-time link and is first | marked unverified; the friend is told the link was used; short validity; Ask me first |
| A strange relay goes offline | a second one is held ready; the chat continues or says that it waits |
| Router port opening | bounded, fuzzed parsers; short lease, removed at quit |

The onward connection of relays gets its own design note, an expert review before it is built and an adversarial review after.

## 7. Order and size

Each part: failing test first, affected suites, fast checks; full test and strict profile per group.

| Step | Contents |
|---|---|
| 0 | two short trials: the present program over the real internet with one relay on a rented server and a client behind carrier NAT whose address changes; opening ports on real routers |
| 1 | a simple start with one relay: entry code, link, automatic use of a relay, sign of life and reconnecting, one-screen start; one connection per user instead of 16. **The owner tries it.** |
| 2 | helping: own process, router port if the measurements ask for it, the one message; lab test "all servers gone" with helpers that come, go and change address |
| 3 | proxy (SOCKS5); continuous post-quantum renewal ([PQ-RATCHET.md](PQ-RATCHET.md)), before any limit or traffic is measured, since frames grow |
| 4 | the relay protocol changed once: version numbers, limits, two relays in a row ([TWO-RELAYS.md](TWO-RELAYS.md)) |
| 5 | always-on privacy measures, "More privacy" with dummy traffic |
| 6 | remaining screens, waiting messages, sign of a new message in the window title, one vocabulary, help; nearby on Wi-Fi and hotspot without the Internet; what the new model replaces is removed |
| Then | reviews of the new parts, real terminals, candidate with all checks |

The security fixes of part R go between the steps. Estimate of the second review: 150 to 220 hours of uninterrupted work.
Until step 4, one relay sees both addresses, and the screen says so.

## 8. Left out

Direct internet connections and hole punching (worth a new look for files or voice), relays that store messages, three or more
own relays, long delays, disguised traffic, the BitTorrent network as meeting point, groups.

## Older rules this plan replaces

| Older rule | Now |
|---|---|
| SECURE-MVP.md: discovery off, relays entered by hand | an entry code or an invitation is enough; own relay drawn by the app; what is published stays as strict as before |
| D25-39, wording "relay" on every screen | "helper" on the simple screens, "relay" under Advanced |
| D25-65 hole punching; D25-68 no building; D25-70 first timing | D25-71, D25-85, D25-81 |
| Automatic parking at relays that contacts offer | only the own relay; a contact's relay is used to reach that contact |
| Settings Path, Relay-only, Findable; direct dialing over the internet | removed when their replacement is built and tested; "Invite directly" and "nearby" stay |
| Lab scenarios `nat` and `uat` that dial directly | replaced by scenarios through helpers |

Work orders: [STEP-1.md](STEP-1.md), [STEP-2.md](STEP-2.md) (which leaves the DHT out of step 2). How it all communicates, in plain words: [HOW-IT-COMMUNICATES.md](HOW-IT-COMMUNICATES.md).
