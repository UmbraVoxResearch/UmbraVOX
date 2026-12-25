# Agent usability run: how to drive the `study` lab

The agent run of D22-11 and D22-44, by the protocol of [UX-STUDY.md](UX-STUDY.md). It is not the study with people, which
is required before a full release. The lab was tried on 2026-12-24; the first session (mouse first) began on 2026-12-25.

Start (lead): `./uv build`, then `./uv vm testnet study` (needs `./uv vm build-testnet-image`; VMs
net, p1, q1 Dana, q2 Sam, r1 relay; about 3.5 GB of guests). Ready when it prints "study: serving".
Ends at `study.sh lab stop` or after 3 h. Tried in VMs 2026-12-24: first start, card,
request, chat, resize, link cut, restart, partner identities.
Evidence: `build/vm-output/testnet/study/<p1|q1|q2|lab>/session.log`, screens, `link-p1.pcap`.
The next run deletes that folder: copy it first. One run = one participant.

## 1. Commands
Participant agent (tell it: only `p1`, only these; `scripts/dev/study.sh` = S):

    S p1 screen            S p1 key f4 down enter     S p1 type "Robin"      (then: S p1 key enter)
    S p1 click COL ROW     S p1 wait 60               S p1 paste "text"      S p1 relaunch
    S p1 ls home           S p1 cat home/from-dana.txt      S p1 paste-file home/from-dana.txt
    S p1 clipboard         S p1 paste-clipboard       S p1 ls shared

Keys: enter esc tab up down left right f1..f10 ctrl-a..ctrl-z backspace delete home end pgup pgdn.
Mouse-first: use click for all clickable things. Keyboard-only: never use click.
Passphrases are typed with `type` and logged (synthetic only).

Moderator/partner agent:

    S q1 screen | key .. | type .. | click .. | wait N        (same on q2)
    S p1 copy shared/FILE q2          card saved by the participant -> q2's home, then
    S q2 paste-file home/FILE         (in F4 > Add Contact; Tick local address; Send Request)
    S q1 copy shared/FILE p1          S p1 put home/NAME "text"
    S p1 resize 80 24 | 60 18 | 132 40                        (C1)
    S q2 persona alex|jo|riley|sam    another identity (first start on q2; "sam" returns)
    S q1 persona impostor             fresh key at Dana's address; name it Dana (B6); "dana" returns
    S q1 net down | up                                        (C2, "Jo/Dana leaves")
    S lab cut | uncut                 no direct p1<->q1 path (B3)      S lab stop

Persona switch and net down end that station's chats. q passphrase for new personas: type a strong
one; the harness's for Dana and Sam: `umbravox testnet passphrase seven random words here`.
Participant's card for partners (M6): in the break after A1 use `S p1 key f3` ... Share My Card >
Save, `S p1 copy shared/<file>.txt q2` (and q1), Esc back to the main screen. /root on q survives personas.

## 2. Tasks (section 7)
| Task | In this lab | Partner does | Success on screen |
|---|---|---|---|
| A1 | yes, with the one question about requests (L22-18) | nothing | main screen; status "IDENTITY STORED ON THIS DEVICE", "MESSAGES NOT SAVED" |
| A2 | yes; card is `home/from-dana.txt` | q1: F4 Contact Requests > View > Accept | "Request sent #", then told accepted |
| A3 | yes, after the CARD step | q2 (Sam) adds p1's card, sends request | Sam accepted: "Waiting for their app to confirm", then the confirmation with "UNVERIFIED" |
| A4 | yes | q1 opens chat, replies "Yes, seven is good" | message shows "delivered"; reply shown |
| B1 | yes | read Sam's safety number (q2); wrong one for Dana; then q2 persona alex sends request | Sam "Verified."; Dana "Not verified." |
| B2 | yes (lab never has Internet) | q2 persona jo: Find Nearby on, Nearby requests on, accept; then q2 net down | chat with Jo; "Found: 0", still on |
| B3 | partly, UNVERIFIED | keep chat open; q1 F2 Settings > Discovery > 7 > Enter; lab cut; reply | message delivered; "[via relay ..]" |
| B4 | yes, after CARD | q2 persona alex (2 requests), then riley (1) | Alex under Blocked Contacts; Riley declined only |
| B5 | yes | q1 sends while p1 locked | locked box; wrong passphrase stays locked; unlock |
| B6 | yes, by L22-26 | q1 persona impostor (name Dana), then adds p1's card; afterwards the moderator sends the text of the warning (from the app's own screen) as a picture and asks about it | Dial: "cannot be reached" with the advice of L22-24; request: claims "Dana", warned as a different identity; Dana kept, not verified |
| C1 | resize yes; control characters no | moderator resizes; (`type` refuses control characters) | draft kept; size warning below 80x24 |
| C2 | yes | q1 net down | message "not sent"/"delivery unknown" |
| C3 | yes | nothing | the question names the draft and says messages are not saved |
| C4 | yes | nothing | passphrase, tick, cancel leaves identity |
| C5 | yes | nothing | Ctrl+N > Private Notes, not saved |
| C6 | yes | receive: `S p1 cat shared/..` or `S p1 clipboard` | link/QR shown, copied or saved |
| C7 | no: no signed invitation file or lab signer | - | - |
| C8 | yes | q1 screen: name unchanged | alias in p1's list |
| D1-D3 | no screen reader, no magnifier; `ascii = on` exists, the lab has no switch for it | - | - |

Not as the protocol has it: one participant relay is in p1's config from the start (4.4), so p1 may
contact r1 before any opt-in (read link-p1.pcap with that in mind). The mouse is not disabled for
keyboard-only. Incoming requests expire after 10 minutes: partner sends when the participant is ready.
A declined scope (the default answer): separate card after A1 (p1: F5, then 1, to CARD), recorded as its own step.

## 3. Control map for the candidate (M10, from source and USER-GUIDE; the mouse was tried on Add Contact, requests and dialogs)
| Control | Keyboard | Mouse | Build's label / difference from 4.2-4.3 |
|---|---|---|---|
| Help / Prefs / Identity / Contacts | F1 F2 F3 F4, arrows, Enter | click title, item | same |
| Privacy and Connectivity | F5; letter/number | status bar, row | 1 requests, 2 relay-only, d DHT, l Nearby, n nearby requests |
| Quit | Ctrl+Q / Ctrl+D | "Quit" | asks when a draft, a connected chat, an unconfirmed message or Private Notes would be lost (C3); buttons "Quit anyway", "Close" |
| Lock | Ctrl+L, F3, F5 x | menu | "Lock"; locked: Enter/u unlock, q quit |
| First run | typed prompts | none | name, passphrase twice (or a generated one), then one question about requests, default no (A1, REV-04) |
| New Conversation | Ctrl+N | [ New ] | "Chat 1" |
| Add Contact | F4 | buttons | local addresses are unticked: "Tick 1" before Send Request |
| Share My Contact | F3 | buttons | label "Share My Card"; Show QR, Text, Save, Copy Link |
| Find Nearby | F4, "Turn on" | buttons | separate "Nearby requests: turn on" (10 min) |
| Contact Requests / details | F4, or F5 r | buttons | View, Accept, Decline, Block |
| Manage / Blocked / Verify | F4 > Manage Contacts > View | buttons | Verify, Mark Verified, They differ |
| Contact Identity Changed | dialog | buttons | same title |
| Network Diagnostics | F2, or F5 g | menu | "Retry" dials again what waits (C2); "Send again" is for requests |
| Bootstrap Peers and Relays | F2, or F5 b | menu | same |
| Reset | F3 (sixth item) | menu | label "Reset Identity"; Enter in the identity panel opens My Identity |
| Secure Notes | Ctrl+N | button | label "Private Notes" |
| Edit Display Name | F3 | menu | same; also F2 Settings, 2 |
| Shift+Tab | ignored by the app | - | use arrows |

## 4. How the agents are used

- One run of the lab is one participant. Each participant is a fresh agent that gets the task cards (UX-STUDY M7) one at a
  time, the list of `S p1` commands above and nothing else: no source, no guide, no control map. It says before each
  step what it looks for and why. A second agent, which knows the map, plays the partners and moderates by M5 and M6.
- The instructions of both agents are [usability-run/moderator.md](usability-run/moderator.md) and
  [usability-run/participant.md](usability-run/participant.md). Per session, fill in the capital words: REPO and STUDY
  (checkouts with this document and with the running lab), RUN (an empty folder under `build/test-tmp/` with a folder
  `screens`) and MODE ("Use the mouse first" or "Use only the keyboard"). They talk through `scripts/dev/study-talk.sh`,
  which keeps every message in `RUN/talk/`.
- Half of the participants use the mouse first, half only the keyboard (UX-STUDY 3.2). An agent that sends a click in a
  keyboard run is recorded as a deviation.
- Outcomes, hints and safety answers are recorded as in UX-STUDY 5.1 to 5.5, with the session log as evidence. A
  critical blocker is fixed and the affected tasks run again with new participants.
- What this can show: missing or misleading words, dead ends, wrong labels, controls that cannot be reached. What it
  cannot: reading effort, motor effort, screen readers, how a person feels about a warning.
