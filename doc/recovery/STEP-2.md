# Step 2: everybody helps who can. Work order

Plan: [SIMPLE-START.md](SIMPLE-START.md) sections 4 to 7. Written after an expert review of a first draft (2026-12-29).
Goal, shown in the lab: the first helper is switched off for good, and people go on talking and new ones still get in.

**Settled by the lead (technical):**

- **Two own relays, own and standby**, come first: without them the app keeps a dead relay for 7 days.
- **No DHT in this step.** The app's DHT is off by default and an announcing node needs starting nodes, so an announcement would
  reach nobody. Helpers become known through HELPERS alone.
- The dial-back check is made on a connection of its own, never on the parked one, with the helper key as its Noise key.
- A helper is listed only at relays that are not the user's own pair, else friends could match address and person. While no other
  relay is known the pair is used, or a network that begins with one server would never grow (L22-36).
- After 3 hours of failure the standby takes the own relay's place and a new standby is chosen (L22-37).
- The helper child goes on while the app is locked; Quit, Offline, Off, a proxy and "Delete everything" end it.
- Router opening is the last part, runs in the child, and waits for the trial on real routers.

**Decided by the owner (D25-93, D25-95, D25-96):** the text of the one message; two choices in it, "Help everyone" (set) and "Off";
under Advanced "Help only people I give a code": unlisted, "Copy entry code", and the text "Anyone who has the code can use this
computer and sees its internet address; they will know it is yours, and their invitations pass it on. The code stops working when
your address changes."

## Parts, in order

| Part | Contents |
|---|---|
| A | Two relays and a better list |
| B | REACH and the limits of a home helper, in the relay |
| C | The helper as a child process |
| D | When, whether, the one message, Connection page |
| E | Helpers know helpers |
| F | Lab scenario "all servers gone" |
| G | Router opening (PCP, NAT-PMP; UPnP only if the trial asks for it) |

A and B are independent. C needs the limits of B, D needs C, E needs B and D, F needs A to E.

### A. Two relays, better list

1. Own relay and standby are drawn from two networks (IPv4 /16, IPv6 /32); the standby never from a contact's or a link's relay.
   With one relay known there is no standby, and the state line does not pretend one.
2. The app parks at one (at both while the first one fails, to see it answer again). Three minutes of failure while a network is there: park at the standby. Back when the first has
   answered for 10 minutes. Both away for 1 hour: one new draw within the present limit (one in 24 h, three in 30 days).
3. Cards and relay notices name both. When the pair changes, every open chat gets a notice, and invitations not yet used are
   refreshed where the screen shows them.
4. Dialling a contact tries their relays in the order given, within the present 45 s of a whole dial.
5. The list: each entry keeps who told it. At most 3 of one teller, at most 2 new ones per answer; a full class drops the entry
   not heard of for longest; an entry that only other relays named goes when nobody named it for 7 days. Drawing prefers relays first heard of at least 3 days ago,
   where there is a choice. HELPERS is asked of the standby too.
6. A claimed new address of a relay is tried beside the old one and replaces it only after the key was proved there.
7. The own helper's key is never drawn: one function for the own keys, added in `roundFor` (today it overwrites `envOwnKeys`).

### B. REACH and limits

- `REACH 0x04 flags(1: bit 0 = list me) port(2)`, first message of its own connection; answer `0x85 result(1) addrLen(1) address`.
  The relay dials the source address of the connection only, with a fresh key, and expects the asker's static key there. Private,
  loopback and special addresses and ports below 1024 are refused. Every failure has one answer at the same deadline (5 s).
  Limits and rules are shared with `Network/DHT/SelfAnnounce.hs`, not written twice.
- An entry lives 75 minutes; the helper asks again every 30. Shares of the table: 16 of the operator, 24 from REACH, 24 from
  other relays; when full, a random one of the same share goes; an answer mixes the shares.
- Home helper, starting values to be measured: 128 connections, 12 per address, 64 parked, 32 circuits, 32 MiB and 24 h a
  circuit, 16 KiB/s a circuit, 128 KiB/s in all, 1 GB a day (100 MB one address), no PUBLISH, 256 MB heap, one core.
- `Server.hs` says that it never dials; change that text and the descriptor count with it.

### C. The child

`umbravox relay --child`: branches before the configuration is read; refuses a terminal as input. Relay key, port, limits and the
relays it may check come as one framed message on its input; nothing in arguments, environment or files. It ends at once at
the end of its input or at a bad frame. Frames up to 4 KiB, version first. Error output goes to nowhere; own session; `close_fds`
wherever the app starts a program; core dumps off, file size 0. The app treats all it says as hostile and shows no text of it.
Four ends in a row: off until the next start.

### D. When and whether

After use on 3 days, with a chat connected at least once, an hour of running and nobody typing: a check for at most 60 s, unlisted,
with a throwaway key. If the computer can be reached, the one message; nothing else runs before the answer, and closing it is no
answer. Consent and key belong to the network where the check succeeded; elsewhere a new check and a new key, no new question.
The child starts 10 to 60 minutes after the app. "More privacy" switches helping off and says so. Port random from 20000 to 60000, kept
in the store. The own helper is never in a card or notice.

### E. Helpers know helpers

The child is given only relays heard of from other relays, never the own pair or a contact's relay, and names one only after it
has proved its key itself.

### F. Lab

One server, h1; r1 and r2 reachable, in different /16; b1 and c1 behind NATs. (1) All meet through h1 until b1 and c1 hold two relays each. (2) h1
off for good: the chat is back within 5 minutes. (3) All restart and find each other. (4) A new user comes in with b1's link
alone. (5) r1 changes its address. (6) r2 quits. (7) Counters: no dial to any address but named helpers; no packet with r1's address
to a contact. Shipped times, except the days of use.

## What stays, and is said to users

- A contact can compare when a person is online with when a helper is up, and may work out the address. The message says so.
- Whoever runs a helper that a friend's app has drawn sees that friend's address.
- If both sides lose both relays while apart, a new invitation is needed.
- A relay cannot tell contacts from others, so helping contacts first is not possible.
