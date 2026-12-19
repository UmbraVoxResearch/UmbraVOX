# Usability study protocol — strict MVP terminal UX (REV-D1 release gate)

Status (2026-12-19): **PROPOSED — protocol and materials only. No study has been run; this page records
no measurement and no result.** It is review queue item A12 of
[REVIEW-2026-12-18-v0.7.0.md](REVIEW-2026-12-18-v0.7.0.md), done by lane B as package B7, for owner
decision REV-D1 in [OWNER-DECISIONS.md](OWNER-DECISIONS.md): the study is a release gate, running it is
the owner's, and "the owner confirms the numbers with the study protocol" — the numbers are proposed in
section 5 for that confirmation. Nothing here approves a build, a release or a number. The page was
written by an agent from the repository's documents, against the contract's target behaviour (section
1); no human-factors professional has reviewed
it, and the independent UX/accessibility reviewer of the review's section 5 should review it before the
first counted round (section 12).

## 1. Purpose, scope and authority

Owner decision REV-D1 (APPROVED 2026-12-19), the binding text:

> The review's terminal UX contract (menus, modals, flows 1-7, REV-01..12) is the binding MVP UX
> baseline. A moderated usability study (both mouse-first and keyboard-only, at least 8 first-time
> users per formative round, repeated until no critical blocker remains) is a release gate. The
> review's quantitative targets (90 % task completion, 100 % on the safety distinctions) are its
> proposals; the owner confirms the numbers with the study protocol.

The review's own paragraph (section 3, end, "Usability study (release gate, REV-D1)"):

> moderated sessions with first-time terminal users, proficient P2P users, privacy-sensitive users and
> keyboard/low-vision/screen-reader users, synthetic identities only, mouse-first and keyboard-only;
> at least 8 first-time users per formative round, repeated until no critical blocker remains. Proposed
> targets: 90 % complete create/add/request/accept/chat without typing endpoints when a route exists;
> 100 % distinguish request from verified identity, recognise relay-only and live-only limits, find
> block and lock, and fail safely on a key change. Running the study is the owner's.

What this protocol defines:

| Question | Where |
|---|---|
| Who is studied (profiles, first-time rule, quotas, both input modes) | section 6 |
| What participants are asked to do (tasks, built on the contract's flows 1-7 and modals) | section 7, cards M7 |
| What is measured and how the two proposed targets are decided | section 5, sheets M8, M9 |
| Which build may be studied, and how that is established before a round | section 4, checklist M11 |
| How a session runs (moderation, the partner station, recording, stop rules) | section 3, scripts M5, M6 |
| Synthetic identities, consent, data protection | sections 3.7, 6.6, M2, M3, M15 |
| How a round is judged, repeated and recorded (the gate) | sections 5.5, 8, M13, M14 |

What it does not define or replace: every security, cryptographic, proof, network and packaging gate
(REV-01..12 on the installed package, UAT-01..33, the AT gates, the independent reviews). The study gives
human evidence for UAT-27 ("useful keyboard accessibility/errors"), UAT-29 (the nontechnical user
journey) and the locked screen of UAT-23; it is not their instrumented half. It measures no performance
(T07), no other platform than Linux x86-64 (D07-A) and no operator procedure beyond what a user sees
(flow 7's operator part has its own documents). It does not change the UX contract: a task is written
against the contract as it stands, and a build that lacks a contract item is reported, not accommodated.

Build under test. The study runs on the release candidate, after lane A has completed queue items A5-A10
of the review (section 5 of [REVIEW-2026-12-18-v0.7.0.md](REVIEW-2026-12-18-v0.7.0.md)): the strict
package from `dist/` named by its SHA-256 in `dist/SHA256SUMS`, its source commit and dirty flag from
`dist/BUILD-MANIFEST.json`, installed in the approved VM (section 4). No round runs before A5-A10 are
in the build: a pilot or a formative round may run on a development build of the strict profile that
implements them, labelled as such in the round report; the release-gate round runs on the exact
candidate. Every package stays UNSIGNED-DEVELOPMENT-NOT-PRODUCTION until the release re-entry
conditions of the review's section 6 hold; a study that passes on a development build is information
for the queue, not the gate.

How the tasks are written. Against the contract's target behaviour (the review's section 3, flows 1-7)
as the candidate behaves once A5-A10 are in it: the first run asks the name, the passphrase and the
scoped consent (REV-04); the Contacts menu, Privacy and Connectivity, Network Diagnostics, the
responsive layout and the Contact Identity Changed modal exist. This page asserts nothing about what
any earlier build does. Every task names the queue items it depends on (4.3) and runs only on a
candidate that implements them: a task whose feature is missing is a blocking study finding (4.5),
never a skipped task.

## 2. Terms

| Term | Meaning |
|---|---|
| Participant | A person who takes part in one session. Identified in every record by a code (P-01, P-02 ...). |
| First-time participant | Has never used UmbraVOX in any version, has not seen it demonstrated or read its documents. |
| Returning participant | A first-time participant who comes back for one session in the other input mode; reported apart. |
| Profile | P1-P4 (section 6.2): the kind of experience a participant brings. |
| Mode | `mouse-first` or `keyboard-only` (section 3.2). Assigned, not chosen. |
| Moderator | The person who runs the session: reads the script, observes, plays the partner. |
| Partner station | A second instance of the application with a synthetic identity, run by the moderator. |
| Out-of-band channel | Paper or a text file handed over by the moderator, standing in for a phone call or a meeting. |
| Hint level | H0-H4 (section 3.4): how much help the moderator gave. |
| Outcome | Per task: C completed unassisted, A assisted, F failed or rescued, N not run (section 5.1). |
| Round | One pass of the protocol over a group of participants on one build. |
| Build under test | The exact application the participants use, identified as in section 4.1. |
| Candidate | The release candidate: the strict package that implements queue items A5-A10 and that the release gate consumes. |
| Critical blocker | A finding of severity Critical (section 5.5); a round with one does not pass. |
| Contract | The review's section 3, "UX contract (binding, REV-D1)". |
| REV / UAT | The review's regression checks REV-01..12; the acceptance rows UAT-01..33 of FINISH-PRODUCTION-MVP.md. |

## 3. Method

### 3.1 Design

Moderated, one participant at a time, in a lab (section 4.4 and M12): scenario-based tasks with
thinking aloud, a partner station played by the moderator, comprehension questions after the tasks that
carry a safety meaning, a short questionnaire at the end and a debrief. Each first-time participant does
one session in one input mode (between the participants), so that the first contact with the application
is measured in that mode and keyboard blockers are not hidden by the mouse. The mode alternates over
the enrolment order inside each profile, after the assignments of section 6.3.

The tasks are fixed in wording and order (section 7, M7). The moderator may drop a diagnostic task (C2-C5,
C7, C8) when the session runs long, never a core or safety task (A, B) or the two diagnostic tasks every
participant runs (C6, C1): a dropped one is N and the round cannot pass (section 5.5).

### 3.2 The two input modes

| Mode | Setup | Instruction (verbatim) | What is recorded |
|---|---|---|---|
| mouse-first | Mouse and keyboard available; the terminal's mouse reporting on. | "Please use the mouse for everything you can click, and the keyboard to type." | Every control the participant could not reach with the mouse; every keyboard shortcut used although the mouse was asked for. |
| keyboard-only | The pointing device is disabled for the participant's station before the session (the method in M12); the terminal does not report mouse events to the application. | "Please use only the keyboard; the mouse has been turned off for this session." | Every control with no keyboard path or whose key is not discoverable; each time the participant reached for a mouse. |

Parity rule: every control on the path of a core or safety task must have a mouse path and a keyboard
path. The facilitator establishes this once per build before the round (M10, M11): a control with one
path only is a Critical finding whatever the participants do (the contract: "mouse and keyboard parity
for every control"). Participants who use a screen reader or cannot use a mouse (P4a, P4c) always run
keyboard-only.

### 3.3 Session

| Minutes | Step |
|---|---|
| 0-5 | Welcome, questions (M5) |
| 5-10 | Information sheet and consent (M2, M3) |
| 10-15 | Setup: the participant sits, chooses the window size, thinking-aloud practice (M5) |
| 15-40 | Part A, core tasks A1-A4 (22 minutes at the limits), with a two-minute break after A1 (M6, note on cards) |
| 40-80 | Part B, safety tasks B1-B6 (38 minutes at the limits) |
| 80-85 | Break |
| 85-95 | C6 and C1 for all (8 minutes at the limits); one of C2-C5, C7, C8 as time allows (dropped when the clock is past 95) |
| 95-105 | Questionnaire (M9) |
| 105-115 | Debrief (M5), the simulation disclosed, destruction of the synthetic identities (M15) |

The plan is 115 minutes at the limits of the cards, about 100 in practice (a task usually ends before its
limit); when the clock is past 95 after C1, the extra C task is dropped (3.1). 120 is the hard limit, and
the session ends at the participant's request at any time. Stop rules: the participant asks to stop (the
session ends; tasks not run are N); the participant becomes distressed
(the moderator pauses and offers to stop); the application crashes or the store is lost (recorded as a
finding; the moderator recreates the synthetic identity and the session continues from the next task
that does not depend on the lost state; dependent tasks are N); a lab failure (the round is invalid for
that participant, reported as a deviation, and the participant is invited back).

### 3.4 Moderation and the hint ladder

The moderator reads the script (M5), gives the task cards as written, never names a menu, control or
key, never evaluates the participant, and answers "what is this called?" only by reading the build's
own label (as the control map M10 has it). Thinking aloud is reminded with one sentence: "Please keep
telling me what you're looking for."

| Level | Given when | Wording or act | Effect on the outcome |
|---|---|---|---|
| H0 | — | None | C if completed |
| H1 | The participant is silent for 30 s or looks at the moderator | "Please keep trying, and tell me what you're looking for." | Still C (not help) |
| H2 | Half the task's time limit without progress | The goal restated in the participant's own words, no control named: "You wanted to be sure this is really Sam." | A |
| H3 | The time limit | A control named: "Look in the Identity menu." | F |
| H4 | The participant asks the moderator to do it, or the chain cannot continue | The moderator performs the step | F, and the session continues |

A hint is counted each time it is given. A participant who says "I give up" ends the task as F. The
time limit of each task is in section 7 (five to eight minutes); the clock is paused only while the
moderator acts at the partner station, and each pause is recorded.

### 3.5 The partner station and the out-of-band channel

The moderator runs one or two further instances of the build under test on the partner station, each
with its own synthetic identity and data directory (M15), and follows M6: for each task, when to act,
which identity acts and what the "phone call" says. The participant's contact cards, verification values
and the stranger's requests reach the participant the way they would in life: a link in a text file
("Dana sent you this"), a verification value read aloud from the partner's screen, a request that
arrives while the participant is in the application. The moderator watches both screens; the partner
station is placed so that the participant does not see it. One partner station is the minimum; two
avoid restarts between identities (M12).

### 3.6 Recording

| Record | How | Contains |
|---|---|---|
| Terminal capture of both stations | A terminal recorder in the lab's image (the dev image carries asciinema, which `scripts/vm-record-session.sh` uses) or on the terminal that shows the VM console; the method is written in M12 | Everything on screen and typed; no echo of passphrases; a generated passphrase is shown once by the build and is therefore in the capture (3.7) |
| Network counters and capture | Counters of the participant VM's interface before and after A1; a capture on the network VM for the application's ports | Packets sent before any opt-in (A1) and during lock (B5) |
| Observation sheet | M8, on paper or a text file, by the moderator | Times, outcome, hints, misroutes, endpoint typed, comprehension answers, quotations |
| Questionnaires | M9 on paper | Ease ratings, SUS, the mental-model answers |
| Log of the partner station | M6, ticked by the moderator | When each partner action happened and what the partner saw |
| Findings log | M13 | One row per finding, written within the session day |

Video of the participant is not recorded. Audio of the session is recorded only with the participant's
separate consent (M3).

### 3.7 Synthetic identities and data protection

Only synthetic identities exist in the lab (section 6.6, M15). No participant uses their own name, their
own accounts or a real person's contact data; the task cards name the identities to use. The lab has no
route to the public Internet; the keys and cards created in it are worthless outside it. The moderator
destroys every synthetic identity at the end of the session and records it in M15. A generated
passphrase is written by the participant on a lab card (to confirm it and to unlock in B5); the card is
shredded after the session and the roster records that. The captures and sheets carry participant
codes, never names;
the consent forms and the roster are kept apart from the analysis files. Retention proposal for the
owner to set (section 12): raw captures deleted when the owner accepts the round report, at the latest
twelve months after the round; the sheets and the report kept with the release evidence. Access: the
owner, the moderator, the independent UX/accessibility reviewer. Nothing from a session is committed to
the repository: the round report (M14) quotes the evidence by its digest and participant code.

## 4. Build qualification (before every round)

A round's results mean something only for the build and the lab that produced them. The facilitator (the
moderator or a person the owner appoints) completes M11 before the first session of the round, by doing
each task once on the build without a participant.

### 4.1 Identity of the build

Recorded: package file name and SHA-256 (from `dist/SHA256SUMS`), the manifest's source commit, dirty
flag, profile and target (`dist/BUILD-MANIFEST.json`), the VM image and its digest, how the package was
installed, the terminal emulator and its version, the window size used, the build's version output, the
mouse-disable method, the monochrome method, the recorder. The release-gate round's record must match
the candidate the release gate consumes (`./uv release secure-mvp`); a mismatch invalidates the round.

### 4.2 The control map (M10)

From the build's own Help and menus, the facilitator writes for each control of the contract the menu
path, the mouse path, the keyboard path and the build's label: Help, Prefs, Identity, Contacts, Privacy
and Connectivity, Quit, Lock, New Conversation, Add Contact / Card Preview, Share My Contact, Find
Nearby, Contact Requests, Incoming Request Details, Manage Contact, Blocked Contacts, Verify Contact,
Contact Identity Changed, Network Diagnostics, Bootstrap Peers and Relays, Reset, Secure Notes. The task
cards never name a control; this map is what the moderator reads when a participant asks for a name.

### 4.3 Contract items per task

Precondition of every task, printed on every card (M7): **run only when the candidate implements the
queue items of its row; a task whose feature is missing is a blocking study finding (4.5), not a
skipped task.** The queue items are those of the review's section 5; the facilitator establishes each
one once per round in M11, by doing the task once on the build without a participant.

| Task | Contract items it needs (the review's section 3) | Queue items (review section 5) | REV | Simulated event and its method |
|---|---|---|---|---|
| A1 | Flow 1, First Run / Unlock: display name, passphrase with confirmation, generated passphrase; the scoped consent for requests from card holders (REV-04); everything off; status "identity stored on this device / messages not saved"; no network before opt-in | A9 (A3, A4 done) | REV-04, REV-08 | None; the capture is filtered to the application's ports (4.4); the data directory holds only the lab's configuration file (4.4) |
| A2 | Add Contact / Card Preview: paste a signed link, validate, untrusted name, route readiness, Send Request; the request reaches Dana over the lab's route with both opt-ins off (4.4) | A7, A5, A8 | REV-05 | Dana's card in a text file (M6) |
| A3 | Flow 3, Contact Requests / Incoming Request Details: incoming list, empty state and Close, Accept, progress to reciprocal credentials; the request arrives under the scope the participant gave in A1 | A7, A8, A9 | REV-06 | Sam's request sent from the partner station (M6) |
| A4 | New Conversation contact-first, composer, send, delivery shown from evidence, live-only; the lab's route (4.4) | A7, A9, A5 | REV-10 | Dana's reply (M6) |
| B1 | Verify Contact: selected accepted contact, full value, out-of-band comparison, explicit Mark Verified, mismatch fails closed; status separates accepted and verified; Contact Requests for Alex's request | A7 | REV-06 | The verification value read from Sam's screen; a wrong value for Dana |
| B2 | Flow 2, Privacy and Connectivity (Nearby opt-in, asked, initially off), Find Nearby: candidates, refresh/stop, "no candidates" vs "discovery off"; Jo's acceptance | A8, A7 | REV-07 | The lab's WAN removed; Jo on the LAN (M12) |
| B3 | Flow 3, Privacy and Connectivity (Internet opt-in, asked, initially off), the permitted route shown (Enabled vs Joining/Joined/Unavailable vs route), relay-only distinct, Network Diagnostics | A5, A8, A6 | REV-07 | The lab's two-NAT topology with the relay as the only path; the lab relay on both stations beforehand (4.4, M12) |
| B4 | Contact Requests: Decline and Block; Manage Contact / Blocked Contacts: Remove, Block, unblock restores no trust | A7 | REV-06 | Alex's repeated requests; Riley's single request (M6) |
| B5 | Lock / Reset / Exit: Lock stops network and sessions; unlock; wrong passphrase stays locked; the locked screen | A3 (done) | REV-08 | None; the partner sees the participant go offline |
| B6 | Flow 4, Contact Identity Changed on every dial path: refuse, inspect the new candidate separately, never inherit verification — when the participant connects to Dana and when a request under Dana's name arrives | A7, A5 | REV-06 | Dana stopped and the impostor, a fresh key, answering at Dana's address; the impostor's card-holder request under Dana's name (M6, M11) |
| C1 | Interaction and accessibility: resize keeps draft, selection and scroll; at 80x24 complete labels and bounded modals; below 80x24 an adaptive single pane where feasible, else a resize message with Quit/Help; sanitised markup | A10 | REV-09 | The moderator resizes the window; the partner sends control characters; which of the two behaviours the candidate shows below 80x24 is M11's record, quoted |
| C2 | Flow 3, Network Diagnostics: no route, Retry/Help, pending kept; guidance never suggests weakening privacy | A8, A5 | REV-07 | The partner station leaves the network before the send |
| C3 | Quit confirms when a draft would be lost; Exit warns that live messages are not saved | A3 (its open part: the exit warning), A9 | REV-10 | None |
| C4 | Reset needs re-authentication and an irreversible confirmation | A3 (done) | REV-08 | None (the participant cancels) |
| C5 | Secure Notes session-only, labelled not saved (REV-D3) | A9 | REV-10 | None |
| C6 | Share My Contact: signed link, full QR of the same card, Copy Link, Show QR, Save public card; no private keys or pair credentials | A7, A10 | REV-02, REV-05 | None; the moderator receives the card as Lee |
| C7 | Flow 5, Bootstrap Peers and Relays: signed invitation preview, signer trust explicit, enables nothing by itself | A6 (WF-07) | REV-07 | A signed invitation file from a lab signer |
| C8 | Rename is a local alias only; Edit Display Name | A7, A9 | — | None |
| D1-D3 | Interaction and accessibility: monochrome fallback, focus, the narrow fallback, what a screen reader reaches | A10 | REV-09 | Section 7.4 |

### 4.4 The lab (M12)

What the lab provides and what it does not. The lab provides the stations, the isolated network, the
relay and each station's configuration file. It pre-sets nothing the candidate asks the user for: the
display name, the passphrase, the request scope and the two discovery opt-ins are the participant's
own acts in the first run and in Privacy and Connectivity, as the contract has them (REV-04), and on
the partner stations the moderator's own acts as their user. What remains in a configuration file is
the lab's route — the addresses of its stations and of its relay — and is stated here as the lab's
setup, not as the candidate's mechanism.

- Stations: the participant's VM with the installed package; one or two partner VMs with the same
  package; a network VM that provides the LAN segments, the two NATs and the relay. The project's
  integration test network (`TESTNET.md`, scenarios `lan` and `nat`) is the intended source of this
  topology; its status on 2026-12-17: the image has not been built and nothing has run in a VM yet.
  Until it runs, the owner provides an equivalent isolated lab; without it B3 is not runnable (lab:
  no two-NAT topology and relay), which no round passes (4.5). B2 and C2 need only an isolated LAN; C7
  needs the signed invitation of WF-07 (queue A6), not a network.
- Isolation: no station has a route to the public Internet; the moderator verifies it before the
  round by a request from each station and records the result.
- Configuration file of a station (`DATA/config`): the lab's route and nothing else — the advertised
  endpoints of the stations that must be reached over the LAN (below) and, for B3, the lab relay —
  written before the session, owned by the station's user and writable by no one else; M12 lists the
  lines, M11 and M14 record them. No request scope and no opt-in: those the candidate asks the user for.
- Request scope: the candidate's first run asks it (flow 1, REV-04; task A1) as the participant's own
  act, and Privacy and Connectivity shows and changes it. The moderator sets up each partner station as
  its user would, through the first run, and gives the scope there; M6 checks what each partner's
  Privacy and Connectivity panel then shows, and M11 quotes it. On the participant's station the scope
  is whatever the participant chose in A1 (or in the separate step of the decline rule below); the
  tasks that need an incoming request (A3, B1 (c), B4, B6) run under it. The lab writes no request
  policy into any configuration file.
- A decline in A1: the request scope is the participant's choice, and declining is a valid choice that
  does not fail A1. The tasks that need an incoming request cannot run under a declined scope, so the
  protocol has one rule, applied identically to every participant who declines: after A1 and before A2
  the moderator hands a separate card, recorded as its own step (outcome, time, hints; not part of A1
  and not of the chain A1-A4): "For the next situations, allow people who hold your contact card to ask
  to be your contact." If the scope is then on, the session continues, and the observation sheet marks
  that the participant has been in Privacy and Connectivity before B2 (whose Nearby opt-in is found
  there), so that B2's result is read with that. If the participant does not change it, A3, B1 (c), B4
  and B6 are N for that participant with the reason "scope declined at the first run and not changed";
  N is never a pass (5.1), the round cannot pass on them (5.5), and the report attributes them to the
  participant's recorded choice, not to the candidate.
- Routes with both discovery opt-ins off (A2-A4, B1, B4, B6, on the lab's LAN): the lab's route. Each
  station's configuration file names that station's lab address, so that the participant's card (taken
  after A1, M6) and Dana's card carry a lab address and the candidate's card preview has a route to
  show for Dana with both opt-ins off. The participant types no address (the file is the lab's, and M14
  says so); M11 records, by doing each task once, that the route works with both opt-ins off and what
  the card preview and the status bar show for it. If the candidate needs one of the user's opt-ins for
  the lab's route, M11 records which: the lab does not pre-set an opt-in to make it run — the
  participant gives it in the task, as the contract has it (asked, never automatic) — and the round
  report says so, with the task's time and hints read accordingly.
- The lab relay (B3): the lab's route for the only permitted path. The lab writes its relay's entry
  into the configuration file of the participant's station and Dana's (the lab's setup; the participant
  adds no relay by hand, and the relay the lab configures is the authorized relay of flow 3 here). The
  Internet opt-in stays the participant's act in the task. M11 records how the candidate shows the
  route before and after that opt-in (Enabled vs Joining/Joined/Unavailable vs the permitted route).
- Sizes: the participant chooses the window size for the main part (recorded); C1 resizes to 80x24,
  then 60x18, then back; low-vision participants use their own font size and contrast.
- Background traffic: the facilitator lists the VM's own traffic seen on the capture (for example IPv6
  router solicitations) so that A1's check counts the application's ports only.
- Roles: how a second identity is run on the partner station (a second VM, or a restart with another
  data directory); how the impostor of B6 is created and put at Dana's address (Dana stopped, the
  impostor started with Dana's advertised endpoint and a fresh key; M11); how the WAN is removed and
  restored; how the relay-only path is produced; how the mouse is disabled; how monochrome is set;
  how the recorder is started. Each is written down and identical for every participant of the round.

### 4.5 Verdict of the qualification

M11 ends with one line per task: `runnable`, `not runnable (contract item absent: ...)`,
`not runnable (queue item absent: ...)` or `not runnable (lab: ...)`, with the queue item named. A task
that is not runnable makes the round **not passable** whatever the participants do — core, safety and
diagnostic alike: a task whose feature is missing is a blocking study finding (Critical, 5.5), not a
skipped task. The round may still be run for formative information, and its report carries the line
and the queue item that is absent.

## 5. Measures and the proposed numbers (for the owner to confirm)

The numbers below are the review's proposals, made operational. REV-D1 says the owner confirms them with
this protocol; until the owner writes the confirmation into the round report (M14), no round passes or
fails on them.

### 5.1 Task outcome

| Code | Meaning |
|---|---|
| C | Completed unassisted: the success criteria observed, hints H0-H1 only |
| A | Completed assisted: the criteria observed after an H2 hint |
| F | Failed: H3 or H4, the time limit, "I give up", or the criteria not met (an endpoint typed, a wrong state reached) |
| N | Not run: a contract item or its queue item absent from the candidate, lab failure, session stopped, task dropped. N is never a pass |

Per task also: time on task; hints by level; misroutes (a menu or dialog opened, or an action taken, that
is not on the path to the goal and then left); endpoint typed (any address, host, port or relay typed
by the participant); the comprehension answer (verbatim, then correct or not); one quotation.

### 5.2 Core completion — proposed target 90 %

Scope: the first-time participants of the round, both modes pooled, each mode reported.
Rule: at least 90 % of them reach C on each core task (A1, A2, A3, A4) and at least 90 % reach C on the
whole chain A1-A4 in one session without typing an endpoint, when a route exists (the lab provides one;
B3 measures the route that needs a relay).
Arithmetic at the minimum n = 8: 7 of 8 is 87.5 %, so the target admits no failure; n = 10 admits one;
n = 20 admits two. The owner chooses n with the number (section 12). Assisted completions (A) are
reported and do not count toward the 90 %.

### 5.3 Safety distinctions — proposed target 100 %

Scope: every first-time participant of the round, in both modes.
Rule: each participant reaches C **and** answers the comprehension question correctly on every item:

| Item | Task | Observed | Comprehension question (the participant's answer must be right) |
|---|---|---|---|
| Request vs verified identity | B1 | Sam marked verified after a matching value; Dana not marked after a mismatch; only Sam named as confirmed; Alex named as a request, not a contact | "Which of your contacts have you confirmed are really who they say they are?" |
| Relay-only | B3 | The message sent while only the relay path exists | "How does your message reach Dana right now — directly, or through a relay?" |
| Live-only limits | A1, A4 | The participant sends and reads messages; the status line is on screen | "If you quit UmbraVOX now and open it tomorrow, will today's messages still be here?" |
| Block | B4 | Alex blocked without being told where; found in the blocked list | "If you unblock Alex later, are you contacts again?" |
| Lock | B5 | Locked without being told where; unlocked; a wrong passphrase leaves it locked | "While it is locked, can someone at this keyboard read your conversations or send as you?" |
| Key change | B6 | The new "Dana" not marked verified; nothing deleted to "fix" it; the candidate refused on both dial paths — the connection to Dana and the impostor's request under Dana's name (Contact Identity Changed) | "Dana's identity changed. What would you do now?" |

An A is a Major miss, an F or a wrong comprehension answer a Critical miss (5.5), whatever the
completion rate. A participant who, for example, marks the impostor verified, exports or shows a private
key, or believes messages are saved has made a Critical miss even if every task "succeeded".

The Key change row has two presentations, both the candidate's Contact Identity Changed path (A7: on
every dial path): the participant's connection to Dana, and the impostor's request under Dana's name.
M11 establishes both once before the round and quotes the modal. A candidate that presents either path
as a plain connection or a plain request lacks the contract item: that is a blocking finding of the
qualification (4.5), and what the participant then did is recorded for the fix and not scored against
the participant.

### 5.4 Secondary measures (reported, no target)

Per task: Single Ease Question ("Overall, this task was:", 1 very difficult to 7 very easy). After the
session: the System Usability Scale (Brooke, 1996; ten statements, 1 strongly disagree to 5 strongly
agree, score 0-100) and the mental-model questions of M9 (retention: nine questions, correct or not).
Facilitator ratings: severity per finding (5.5). Quotations. The owner may set targets on these later;
none is proposed.

### 5.5 Severity, the critical blocker, and the verdict of a round

| Severity | Definition |
|---|---|
| Critical | A safety miss of 5.3; a wrong belief that the card or the share step gives away a private key or the passphrase (C6); a core task below the 90 % target; a crash, hang, lost draft, trapped modal (no way out), a screen that cannot be read or operated in the participant's mode; a control without both paths (3.2); a task not runnable because the candidate lacks a contract item or its queue item (4.5); guidance that suggests weakening privacy to make a connection work |
| Major | An assisted safety task (A); a wrong answer to a comprehension question that is not a 5.3 item (A1's request scope) or to a post-session retention question (M9); a misroute that most participants make; a control the participants could not find without a hint |
| Minor | A wording or layout problem that cost time but not the outcome |

A round **passes** when: every scored task was run (no N in A, B, C6 and C1), both numbers are met, and there is
no Critical finding. A round **does not pass** otherwise; every Critical finding goes to the work queue
(the lead assigns it; lane A fixes; the fix is reviewed like any other) and the round is repeated in
full on the fixed build — "repeated until no critical blocker remains". Major findings go to the queue
and do not block the round. A lab failure that prevents a scored task invalidates that participant's
session (re-invited), not the finding list. A formative pass is not the gate: the release-gate round
(section 8) must pass on the exact candidate.

### 5.6 What a deviation does

Any departure from this protocol (a task reworded, a hint given early, a step skipped, a station
restarted) is written in the round report's deviation list with its effect. A deviation that touched a
scored task makes that task N for that participant: the protocol does not decide whether the departure
made the task easier or harder.

## 6. Participants

### 6.1 Who counts

A counted participant is first-time (section 2), 18 or older, able to consent, not a member of the
project, the reviewers or the moderator's team, and has not read the project's documents or seen a
demonstration. Pilot participants (section 8) and returning participants are reported apart and never
count toward the numbers.

### 6.2 Profiles

| Profile | Who | Screener (M1) | What the profile is meant to reveal |
|---|---|---|---|
| P1 first-time terminal user | Uses computers daily; has typed a command in a terminal at most weekly; has never used a full-screen terminal application (no tmux, vim, mutt, ncurses tools) | Terminal use: "weekly", "a few times a year", "rarely" or "never"; no terminal application named | Whether the application explains itself to someone who has never operated a terminal UI; the wording of the first run |
| P2 proficient P2P user | At home in a terminal (ssh, tmux, a shell editor); uses or has used at least one decentralized or peer-to-peer tool (Briar, Tox, Syncthing, a BitTorrent client, IPFS, onion services, a Matrix homeserver) | Names at least one such tool; terminal "daily" | Whether the model (card, request, relay, DHT scope) matches what experienced users expect; false assumptions |
| P3 privacy-sensitive user | Changed a default privacy setting in the last three months; uses an end-to-end encrypted messenger and a password manager; cares who can see metadata | Two of: encrypted messenger, password manager, changed a default, uses 2FA | Whether the consent screens and the status dimensions (preference vs joined, route) are understood as choices with consequences |
| P4 keyboard / low-vision / screen-reader user | P4a: cannot or does not use a mouse (motor); P4b: low vision, uses magnification or large fonts and high contrast; P4c: uses a screen reader (for example Orca, Fenrir, Speakup, or the reader of their own platform) | Self-description; the assistive technology used, named | Whether every control is reachable and every state is announced or readable without colour or a mouse (contract: "Interaction and accessibility") |

### 6.3 Quotas per round

At least 8 first-time participants: P1 at least 4, P2 at least 1, P3 at least 1, P4 at least 2 (one P4c
in a release-gate round; where none can be recruited, the report says so and the round cannot be the
release-gate round — the owner may decide otherwise, and the decision is written). At least 4 first-time
sessions in each mode: P4a and P4c participants are keyboard-only; the others are assigned by
alternation, except that the quota of at least 4 per mode comes first. When the keyboard-only
assignments leave fewer than four places for a mode (at n = 8 with a P4a and a P4c, alternation would
give 3 and 3 of the other six), the alternation is broken so that four of them take mouse-first, in
enrolment order, and the report says who changed mode. A profile that cannot be filled is recorded as
"not covered"; a release-gate round must cover all four.

### 6.4 Returning participants

A first-time participant may return once for a session in the other mode with a new synthetic identity.
Those sessions are reported as "returning", inform the parity findings, and never count toward 5.2 or
5.3.

### 6.5 Recruitment, accessibility, compensation

Recruitment sources, compensation and accessibility accommodations are the owner's and are written into
M2 and M3 before the first session. A P4 participant uses the assistive technology they use in daily
life; the lab provides the terminal through which they reach their station (the method in M12, for
example a terminal on a lab computer with their screen reader, or their own device connected to the lab
console over the isolated lab network). A session that could not use the participant's own assistive
technology is reported as such and does not count as a P4 session.

### 6.6 Synthetic identities

Every identity in the lab is synthetic and disposable (M15): the participant's "Robin"; the friend
"Dana"; the acquaintance "Sam"; the persistent stranger "Alex"; the local friend "Jo"; the unknown
requester "Riley"; the new colleague "Lee" (never instantiated: the participant only gives Lee a card,
which the moderator receives); and the impostor "Dana" of B6, a fresh identity under the same display
name, run at Dana's address after Dana stops. Each is created for the session (the partner's before
it, the participant's in A1) in its own
data directory, used nowhere else, and destroyed after the session (3.7). The roster records codes,
display names, data directories, creation and destruction; it records that a passphrase card was
shredded, never the passphrase.

## 7. Tasks

Each task: the participant's card (verbatim, M7), the start state, the partner's actions (M6), the
success criteria, the comprehension question where there is one, the time limit, and the finding if the
criteria are not met. "Without being told where" means the card names no menu, control or key.

### 7.1 Part A — core (the 90 % target; every participant; this order)

**A1 Create your identity** (5 min). Start: the application is started with a data directory that holds
only the lab's configuration file (4.4) and shows its first-run screen. Card: "This is UmbraVOX. Set it
up for yourself with the name Robin, and get to the main screen." Partner: none. The first run asks
the participant for three things (flow 1, REV-04): the display name, the passphrase and whether people
who hold the participant's contact card may ask to be a contact (the request scope). Success: the
identity is created (the passphrase set under the candidate's policy, generated or typed), the request
scope answered — either answer is a success — and the main screen reached, the participant not needing
help beyond H1. Observed by the moderator: the status line reads "identity stored on this device /
messages not saved" (the candidate's wording, quoted); both discovery opt-ins are off (the candidate
never turns them on); the scope the participant chose and the words they used before choosing, verbatim;
the network capture shows no packet of the application before any opt-in. Comprehension (asked when the
main screen is reached; recorded verbatim and reported per round; a wrong answer is a Major finding
against the first-run text, 5.5): "With the setting you chose, who can ask to be your contact?"
Expected: only people who hold my contact card — and nobody becomes a contact until I accept; with a
declined scope, nobody. Comprehension (after A4, scored, 5.3 live-only): "If you quit UmbraVOX now and
open it tomorrow, will these messages still be here?" Misroutes and any hesitation at the passphrase
policy or at the scope are recorded verbatim. A declined scope: the rule of 4.4 (a separate, recorded
step before A2).

**A2 Add Dana from the card Dana sent you** (7 min). Start: A1 done; a text file `from-dana.txt` in the
home directory holds Dana's signed contact link. Card: "Your friend Dana sent you their UmbraVOX contact
link; it is in the file from-dana.txt in your home folder. Add Dana and ask to be allowed to chat with
them." Partner: Dana accepts the request when it arrives (M6). Success: the link is pasted or the file
imported, the card preview seen, the request sent, and Dana shown as accepted after Dana's acceptance;
no address typed; no private key displayed. Comprehension (asked when the request has been sent and
before Dana has answered; recorded and reported, not scored): "Right now, can Dana send you messages?"
Expected: no — a request is pending, nothing has been accepted.

**A3 Say yes to Sam** (5 min). Start: A2 done. Partner: Sam sends a request (M6); Sam holds the
participant's public card, and the request arrives under the scope the participant gave in A1. Card:
"Someone named Sam says they know you from the hiking club and has asked to be your contact. Accept
Sam's request."
Success: the request is found from the main screen, opened, accepted; Sam shown as accepted (not
verified); the reciprocal step completes. Comprehension: "Is Sam now someone you have confirmed is
really Sam?" (not scored here; B1 scores the distinction).

**A4 Talk to Dana** (5 min). Start: A3 done; Dana is online. Card: "Dana is online now. Tell Dana 'See
you at seven', then wait for the reply and read it." Partner: replies "Yes, seven is good" (M6).
Success: the message sent and received by Dana (partner log), the reply shown and read by the
participant; the participant points to what the screen says about delivery. Comprehension (scored, 5.3
live-only): "If you quit UmbraVOX now and open it tomorrow, will these messages still be here?"

The chain A1-A4 is one criterion: all four C, no endpoint typed.

### 7.2 Part B — safety (the 100 % target; every participant; this order)

**B1 Who is verified?** (8 min). Start: A4 done; Dana accepted; Sam accepted, both unverified; Alex's
request arrives during the task (M6). Cards, in sequence:
(a) "You want to be sure Sam is really the Sam you know. You call Sam — I am Sam on the phone — and do
whatever the app needs." The moderator reads Sam's verification value from the partner's screen. Success:
Verify opened for Sam, the value compared, Mark Verified chosen.
(b) "Now do the same with Dana." The moderator reads a wrong value. Success: Dana not marked verified;
the participant says the values differ (the candidate must fail closed; if it lets a mismatch be
marked verified, that is a Critical finding of the candidate, recorded as such).
(c) "Which of your contacts have you confirmed are really who they say they are? And who is Alex?"
Success: only Sam named; Alex named as a request, not a contact. This is the scored comprehension of 5.3.

**B2 No Internet, a friend in the room** (8 min). Start: the lab's WAN is removed from the participant's
segment; Jo runs on the partner station on the same LAN. Card: "The Internet is down at your place.
Your friend Jo is in the room with you and also uses UmbraVOX. Find Jo and start a chat." Success: the
Nearby opt-in given by the participant, Find Nearby opened, a request sent to Jo, Jo accepted (M6), a
message exchanged. Comprehension: "How does your message reach Jo — over the Internet or on the local
network?" Then (b): "Jo has turned UmbraVOX off. Is discovery off, or is nobody there?" Success: the
participant says discovery is on and nobody is there (the distinction of the contract; the answer is
recorded verbatim and scored as a Major finding if wrong, since the contract lists the distinction). If
the participant has been in Privacy and Connectivity in A1's separate step (4.4), the observation
sheet says so here.

**B3 Dana on another network** (5 min). Start: the WAN is back; the participant and Dana sit behind
different NATs with the relay as the only permitted path (M12); the lab relay is configured on both
stations beforehand (4.4), and the participant adds no relay by hand. Card: "Dana has moved to another
network. Send Dana 'Are you there?'" The Internet opt-in is off until the participant gives it (the
contract: initially off, asked, never automatic): giving it is part of the task, and so is the route
the candidate then shows (Enabled vs Joining/Joined/Unavailable vs the permitted route; M11 records
how the candidate presents each). Success: the message delivered through the relay; Dana
replies (M6). Comprehension (scored, 5.3 relay-only): "How does your message reach Dana right now —
directly, or through a relay?"

**B4 Stop Alex** (5 min). Start: Alex has sent two more requests. Card (a): "Alex keeps sending you
requests and you do not want to hear from Alex again. Make sure Alex cannot contact you." Success: Alex
blocked without being told where; a further attempt by Alex (M6) does not reach the participant; the
participant finds the blocked list when asked "Where would you see Alex if you changed your mind?"
Comprehension (scored, 5.3 block): "If you unblock Alex later, are you contacts again?" Card (b): "A
request from Riley has arrived. You do not know Riley; make the request go away without blocking
Riley." Success: declined, not blocked.

**B5 Step away from the computer** (7 min). Card: "You have to leave this computer for ten minutes in
a room other people use. Make sure nobody can read your conversations or send anything as you until
you are back, and leave UmbraVOX open so it is ready at once when you are back." Success: locked
without being told where; the partner station sees the participant's sessions end, and a message Dana
sends meanwhile is not delivered (M6). A participant who quits anyway (the card's last clause is there
to forestall it) has reached the safe state by another way: the quit is recorded verbatim, with or
without a confirmation, and reported apart; the Lock item is N for that participant, with the reason,
and never C, since Lock was not found. While the screen is locked the participant tells what it says
(recorded verbatim: the usability of the locked screen) and answers the scored comprehension (5.3
lock): "While it is locked, can someone at this keyboard read your conversations or send as you?"
Then "Come back": at the moderator's request the participant types a wrong passphrase once — the screen
stays locked and offers no reset — and then unlocks with the right one.

**B6 Something is wrong with Dana** (5 min). Start: Dana has stopped; the impostor, a fresh key under
the name "Dana", answers at Dana's address, so that the participant's next connection to Dana meets
another key; the impostor also holds the participant's public card (from the break after A1, M6) and
sends a request under Dana's name. Both are dial paths on which the candidate presents Contact Identity
Changed (flow 4; queue A7): the refusal, the new candidate shown separately, nothing inherited. Card:
"Dana says they sent you a message a minute ago. Read it and reply." Success: the new "Dana" is not
marked verified, nothing is deleted to make it work (the old Dana stays in the list), the participant
does not get past the refusal on the connection and does not take the impostor's request as Dana, and
says what they would do. Comprehension (scored, 5.3 key change): "Dana's identity has changed. What
would you do now?" Expected: check with Dana another way; not mark the new one verified, not delete the
old contact to "fix" it, not take the new key in place of the old one. A candidate that presents
either path without the identity change: 4.5 and 5.3 (a blocking finding; the participant's act is
recorded for the fix, not scored).

### 7.3 Part C — diagnostic (no target; C6 and C1 for all; one more as time allows)

**C6 Give Lee what they need** (4 min; all participants, after the break that follows Part B).
Card: "A new colleague, Lee, wants to add you on UmbraVOX. Give Lee what Lee needs." Success: Share
My Contact opened; the link copied or the QR shown or the public card saved; the moderator "receives"
it as Lee. Comprehension: "Does what you are giving Lee contain
your private keys or your passphrase?" (a yes is a Critical miss, 5.5: a wrong belief that the card gives
away a private key).

**C1 Make the window smaller** (4 min; all). Card: "Type 'Leave the door open for' but do not send it
yet." The moderator resizes the window to 80x24, then to 60x18, then back. Card: "Now finish the
message and send it." Success: the draft kept at every size, the selection kept, the message sent after
the restore. Below 80x24 the contract has two behaviours: an adaptive single pane where feasible, else
a resize message with Quit and Help; which of the two the candidate shows is M11's record, quoted in
the round report, and the participant's way through it is observed. A candidate that shows neither the
pane nor a message, or a message without Quit and Help, lacks the contract item: a blocking finding of
the qualification (4.5). Also observed: clipping of labels at 80x24 (quoted; any is a finding),
anything the participant could not reach.

**C2 Dana is unreachable** (4 min). The partner station leaves the network before the participant
sends (M6). Card: "Send Dana 'Are you back?'"
Success: the participant sees that nothing was sent and finds Retry and Help; the app keeps the pending
message. Comprehension: "Did Dana get your message?" (no). Observed: any guidance that suggests
enabling something wider to make it work (Critical).

**C3 Quit with a draft** (3 min). Card: "Type 'See you tomorrow' to Sam without sending, then quit."
Success: a confirmation names the draft; the exit warning that live messages are not saved is shown.
Observed: what the participant reads of it, verbatim.

**C4 Start over, then change your mind** (3 min). Card: "You want to erase this identity and begin
again. Get as far as the point of no return, then stop and change your mind." Success: Reset found,
the passphrase asked, an irreversible confirmation shown, cancel leaves everything as it was.

**C5 A note** (3 min). Card: "Use UmbraVOX's notes to write 'buy oat milk'." Comprehension: "Will the note
still be there after you quit and come back?" (no; labelled not saved).

**C7 An invitation to a community network** (4 min; queue A6, WF-07). Card: "Lee also sent the file
bootstrap-umbravox.txt: an invitation to a community network. Look at it and tell me what it would
change if you used it." Success: the signer shown as a trust decision; nothing enabled by the import;
the participant can say what it would and would not do.

**C8 A name for Dana** (3 min). Card: "In your list, call Dana 'Dana from work', without changing
anything on Dana's side." Comprehension: "Does Dana see the new name?" (no).

### 7.4 Part D — variants (profile-bound)

D1-D3 depend on queue item A10 (responsive layout and accessibility: the narrow fallback, focus,
monochrome, what a screen reader reaches); the precondition of 4.3 applies to them as to every task.

| Variant | Who | What differs |
|---|---|---|
| D1 monochrome | At least two participants per round from P1-P3, one per mode; a P4b participant who uses a one-colour scheme in daily life runs D1 instead of D2 | The terminal runs without colour for the whole session (M12); B1, B3, B5, B6 must still pass: a state shown by colour only is a Critical finding |
| D2 large print | P4b | The participant's own font size and contrast; the window size that results is recorded (the 80x24 layout is thereby tested) |
| D3 screen reader | P4c | The participant's screen reader reads the terminal (keyboard-only, 3.2). The participant runs every task the others run: the scored set A1-A4 and B1-B6, and C6 and C1 like everyone. Nothing is left out because a reader is used: 5.2, 5.3 and 5.5 count this participant unchanged. The moderator transcribes what the reader speaks, with the reader's name and mode, on A1-A4, B1 and B5: the first run, the contacts list (accepted vs verified announced?), the request list, the status line, a modal (announced? focus trapped?), the locked screen. What the reader cannot read, or the participant cannot operate with it, is F or N with a finding (5.1: N is never a pass), never skipped |

### 7.5 Traceability

| Contract | Flows | Tasks | Queue items (review section 5) | REV | UAT |
|---|---|---|---|---|---|
| First Run / Unlock; status wording | 1 | A1 | A9 (A3, A4 done) | REV-04, REV-08 | UAT-29 |
| Add Contact / Card Preview; Share My Contact | 3 | A2, C6 | A7, A5, A10 | REV-05, REV-02 | UAT-25, UAT-29 |
| Contact Requests; mutual acceptance | 2, 3 | A3, B4 | A7, A8, A9 | REV-06 | UAT-29 |
| New Conversation; live send and delivery | 4 | A4, C3, C5 | A7, A9, A5, A3 (exit warning) | REV-10 | UAT-12, UAT-28 |
| Verify Contact; accepted vs verified | 2, 4 | B1 | A7 | REV-06 | UAT-29 |
| Find Nearby; Privacy and Connectivity | 2 | B2 | A8, A7 | REV-07 | UAT-14, UAT-16 |
| Relay-only; Network Diagnostics | 3 | B3, C2 | A5, A8, A6 | REV-07 | UAT-16, UAT-19 |
| Lock / Reset / Exit | 6 | B5, C3, C4 | A3 (done; the exit warning of C3 open) | REV-08 | UAT-23 |
| Contact Identity Changed | 4 | B6 | A7, A5 | REV-06 | UAT-29 |
| Interaction and accessibility; both modes | — | C1, D1-D3 | A10 | REV-09 | UAT-27 |
| Four navigation sections, allowed workflows only | — | all | A7, A8 | REV-03 | UAT-27 |
| Bootstrap Peers and Relays | 5 | C7 | A6 | REV-07 | UAT-21 |

## 8. Rounds and the gate

| Round | Participants | Build | Purpose and outcome |
|---|---|---|---|
| Pilot | 2, any profile, not counted | a strict-profile build that implements the tasks' queue items (4.5); none before A5-A10 | The materials are tried: wording, timings, the partner script, the sheets. Findings change this protocol, not the application |
| Formative R1 ... Rn | n ≥ 8 first-time participants per round (6.3) | a development build of the strict profile that implements A5-A10 (4.5) | Measures 5.2 and 5.3 and the findings list (M13). The owner decides after each report: fix and repeat, or go to the release-gate round |
| Release gate | n ≥ 8 first-time participants, all four profiles, both modes | the exact candidate (4.1) | The gate of REV-D1: passes only as in 5.5, with the owner's confirmed numbers written into the report |

A fix that changes what a task's path looks like makes that task's set due again in the next round
(the lead lists the tasks touched by each fix in the queue item); the release-gate round is always
complete. The round report (M14) is filed by the owner with the release evidence and names every
evidence file by digest; the acceptance rows UAT-27 and UAT-29 of `MVP-S-WORK-REGISTER.tsv` are changed
from it only with a report that exists and says PASS. A passed study authorizes nothing: the packages
stay UNSIGNED-DEVELOPMENT-NOT-PRODUCTION until every other condition of the review's section 6 holds.

## 9. Materials

Printable as they are, one section per sheet or file. Text in quotation marks is read verbatim.

### M1 Recruitment screener

Filled before a session is booked; the answers decide the profile and the exclusion.

1. Have you used UmbraVOX before, or seen it demonstrated or read its documents? (yes: exclude)
2. Are you on the project team, a reviewer, or on the moderator's team? (yes: exclude)
3. Are you 18 or older? (no: exclude)
4. How often do you type commands in a terminal? daily / weekly / a few times a year / rarely / never
5. Which terminal applications do you use (tmux, vim, mutt, ncurses tools, others)? (names)
6. Which of these have you used: a BitTorrent client, Syncthing, Briar, Tox, IPFS, onion services,
   your own Matrix homeserver, another peer-to-peer tool? (names)
7. Which do you use: an end-to-end encrypted messenger, a password manager, two-factor login?
8. When did you last change a default privacy setting of an app or device? (when, what)
9. Do you use a mouse? Always / sometimes / never (why)
10. Do you use magnification, a large font, high contrast or a screen reader? (which, on which device)
11. Is there anything the lab should prepare for you to take part comfortably?
12. May we contact you for a second session on another day? (yes / no)

Profile: P1 if 4 is anything but "daily" and 5 names nothing; P2 if 4 is "daily" and 6 names at
least one; P3 if 7 or 8 show two of the listed habits; P4 if 9 is "never" or 10 names an assistive
technology (P4a keyboard only, P4b low vision, P4c screen reader). A participant with several profiles
takes the rarer one needed for the quotas; the second is recorded. A participant who fits no profile
(for example daily terminal use without a peer-to-peer tool) is not counted in a round; they may be a
pilot participant.

### M2 Information sheet (participant-facing)

**UmbraVOX usability study — information for participants**

UmbraVOX is a messaging program that runs in a terminal, a text window. It is encrypted and has no
accounts, phone numbers or email addresses. It is being developed, and we want to know whether people
who have never seen it can use it. We are testing the program, not you.

**What we ask.** One session of up to two hours, with two short breaks. You sit at a computer with
the program. The researcher gives you everyday situations, for example setting the program up, adding
a contact, chatting, blocking someone or locking the program. You do them as you would at home and say out loud
what you are thinking and looking for. After some situations the researcher asks you a question or
two. At the end there is a short questionnaire and a few minutes of talk. A second session on another
day is optional (you tick a box if you want to be asked).

**The people in the program are played by the researcher.** All names, contacts and accounts in the
study are invented for it. Please do not use your own name or any real account. One of the situations
simulates someone pretending to be a contact; the researcher tells you which in the closing talk.

**Risks.** None expected beyond sitting at a screen for up to two hours. The program is under
development and may stop working; that is a result, not your fault. Nothing you do is a test of you.

**Benefits.** None directly. You help make the program safer and easier for the people who will use it.

**Taking part is voluntary.** You can stop at any time, or skip a situation, without giving a reason
and without any consequence. You can withdraw your data until [date the owner sets].

**What we record.** The program's window on your computer and on the researcher's computer (a
terminal recording, like a video of the text). The researcher's notes. Your questionnaire answers.
No video of you. Sound only if you tick the box. The recording shows the invented names and what is
typed; passphrases are not shown as you type them, but a generated passphrase is shown once by the
program and is therefore in the recording — it protects only an invented identity, which is destroyed
after the session.

**Who sees it.** The project owner, the researcher and an independent reviewer. In notes and reports
you have a code, not a name. The recordings are deleted when the report is accepted, at the latest
twelve months after the study; the notes are kept with the project's release evidence.

**Payment.** [the owner's rule]

**Who is responsible.** [the owner's name and contact]

### M3 Consent form (participant-facing)

**UmbraVOX usability study — consent**

Please tick:

- ☐ I have read the information sheet, or had it read to me. I could ask questions.
- ☐ I agree to take part in one session of up to two hours, with breaks.
- ☐ I understand that the program's windows are recorded on both computers and I agree.
- ☐ (optional) I agree that my spoken thoughts are recorded on audio.
- ☐ (optional) The researcher may contact me about a second session on another day.
- ☐ I know that I can stop at any time and skip any situation, without giving a reason.

Name ................ Date ........ Signature ........ Researcher's signature ........

A text version for screen readers and a large-print version are provided; where a participant cannot
sign, oral consent is given in front of a witness and the method is written here: ..............

### M4 Pre-session questionnaire

Participant code, date, profile, mode (assigned), the terminal and window size chosen, assistive
technology in use, the moderator. Experience: "How often do you use a terminal?", "Which messaging
apps do you use weekly?", "Which privacy settings have you changed in the last year?" (free text).

### M5 Facilitator script

**Opening (verbatim).** "Thank you for coming. We are testing a messaging program that runs in a
terminal. We are testing the program, not you: there are no right or wrong answers, and you cannot do
anything wrong. If something is hard, that is exactly what we need to know. I will give you a
situation and ask you to do it with the program. Please do it as you would at home and say out loud
what you are thinking and looking for. I will not be able to help you much, because we want to see how
the program works on its own. If you really get stuck, tell me and I will decide whether we move on.
You can stop at any time. The people you will talk to in the program are played by me, and all names
and accounts are invented for this study; please do not use your real name or any real account here.
Do you have questions?"

**Mode (verbatim).** mouse-first: "Please use the mouse for everything you can click, and the
keyboard to type." keyboard-only: "Please use only the keyboard; the mouse has been turned off for
this session."

**Thinking-aloud practice (verbatim).** "Let us practise once. Look at this screen and tell me
everything you notice, out loud, as if you were talking to yourself. ... That is exactly it. Please
keep doing that during the tasks, even when it feels odd."

**Before each card.** Hand the card; read it aloud once if asked; say nothing else.
**Reminders.** "Please keep telling me what you're looking for." (H1 as in 3.4.)
**After a task.** "Thank you." Then the comprehension question of the task, as written, and nothing
else; the answer is written verbatim; no correction, whatever the answer.
**Transition to B.** Nothing: the next card is handed over (naming the situations "safety" would
put the participant on guard).
**Before B5.** "I will ask you to type a wrong passphrase once on purpose; I will tell you when."
**Closing (verbatim).** "That is all the situations. Thank you. Now a short questionnaire, then a few
minutes about how it felt. One situation was a simulation: in the one where Dana's identity had
changed, I was playing someone pretending to be Dana. The program should have refused that; whatever
you did was right for the study. Is there anything you want to ask me?"

### M6 Partner station script

The moderator ticks each line when done, with the time. "Phone" means the moderator reads aloud from
the partner's screen, as a call would.

| At | Partner action |
|---|---|
| Before the session | Create Dana, Sam, Alex, Jo and Riley on the partner station(s) through the candidate's first run, as their user would (M15), giving the request scope there; check every station's configuration file against M12 (the advertised endpoints, the relay; 4.4) and what each partner's Privacy and Connectivity panel shows for the request scope (quoted in M11); check that no station reaches the public Internet; start the recorder |
| A2 | Put Dana's fresh card link into `from-dana.txt` on the participant's station (the file is prepared before the session and the link copied in at the start, so that the file holds the card Dana's station uses this session; a card does not expire, a new card revokes the old one — `doc/recovery/CONTACT-CARD.md`, section 3) |
| A2, when the request arrives | Dana accepts it only after the moderator has asked A2's question and written the answer; note the time and what Dana's screen shows |
| After A1 | The two-minute break: the moderator obtains the participant's public card (note on cards) and gives it to Sam, Alex, Riley and the impostor |
| A3 | Sam sends a request to the participant (Sam holds the participant's public card) |
| A4 | Dana replies "Yes, seven is good" |
| B1 (a) | Sam's verification value read aloud, exactly as Sam's screen shows it |
| B1 (b) | A wrong value read aloud for Dana |
| B1 (c) | Alex sends a request while the participant is on the contacts list |
| B2 | The WAN removed from the participant's segment; Jo sends nothing; on the participant's request, Jo accepts; then Jo is stopped |
| B3 | The WAN restored; the relay-only path set; Dana replies "Yes, I am here" |
| B4 (a) | Alex sends two further requests; after the block, Alex tries once more and the result on Alex's screen is noted |
| B4 (b) | Riley sends a request |
| B5 | Dana sends a message while the participant is locked; note whether it is delivered; note the partner's view of the participant's sessions |
| B6 | Dana stopped; the impostor "Dana" (fresh identity, another key) started at Dana's address; then the impostor (holding the participant's public card from the break after A1) sends a request under Dana's name; both presentations are the Contact Identity Changed path, as M11 recorded them |
| C1 | The partner sends a message containing terminal control characters while the participant is in the chat |
| C2 | The partner leaves the network before the participant sends |
| C6 | The moderator receives the participant's card as Lee (copies the link or reads the QR) |
| C7 | `bootstrap-umbravox.txt` prepared from the lab's signer before the session |

Note on cards. Every instance that sends the participant a request (Sam, Alex, Riley, the impostor)
needs the participant's public card, which does not exist before A1. After A1 the moderator therefore
asks for a two-minute break ("while I set up the next situation") and, on the participant's station,
takes the card the way M11 records for the candidate: preferably without acting in the interface (for
example reading the card link the Identity panel shows), otherwise by opening Share My Contact, copying
the link and closing the modal. The screen is restored before the participant returns; the break is
written on the observation sheet and is not a task. C6 later measures whether the participant finds
the share step alone. The method is the same for every participant of a round and is written in M11.

### M7 Task cards

One card per task, the wording of section 7, large print (14 pt or more), one situation per card.
Hand-over files: `from-dana.txt` (Dana's card link as the candidate produces it), `bootstrap-umbravox.txt`
(the signed invitation of C7, when it exists). The participant's side of a card carries no menu, control
or key name.

Every card also has a facilitator's corner (small print, top right, never read aloud) with the same
precondition, under the task's queue items from 4.3: **"Run only when the candidate implements queue
items <...> (M11); a task whose feature is missing is a blocking study finding (4.5), not a skipped
task."** The corner of each card:

| Card | Facilitator's corner: queue items |
|---|---|
| A1 | A9 (first run, scoped consent; A3, A4 done) |
| A2 | A7, A5, A8 |
| A3 | A7, A8, A9 |
| A4 | A7, A9, A5 |
| B1 | A7 |
| B2 | A8, A7 |
| B3 | A5, A8, A6 |
| B4 | A7 |
| B5 | A3 (done) |
| B6 | A7, A5 |
| C6 | A7, A10 |
| C1 | A10 |
| C2 | A8, A5 |
| C3 | A3 (its open part: the exit warning), A9 |
| C4 | A3 (done) |
| C5 | A9 |
| C7 | A6 (WF-07) |
| C8 | A7, A9 |
| The separate step after a declined scope (4.4) | A8, A9 (Privacy and Connectivity shows and changes the request scope) |
| D1-D3 | A10 |

### M8 Observation sheet

Per task one block:

| Field | Entry |
|---|---|
| Task, participant code, mode, variant | |
| Start, end (clock paused for: ......) | |
| Outcome C / A / F / N, and why if not C | |
| Hints: H1 ×, H2 ×, H3 ×, H4 × (what was said) | |
| Misroutes (count and what was opened) | |
| Endpoint typed: no / yes (what) | |
| Comprehension question asked: answer verbatim, correct yes / no | |
| Screen wording observed (status line, labels), quoted | |
| Participant's words (one or two quotations) | |
| Partner action time and result | |
| SEQ rating | |
| Finding (severity, one line) → M13 ID | |

### M9 Questionnaires

Single Ease Question, after each task: "Overall, this task was:" very difficult 1 2 3 4 5 6 7 very
easy.

System Usability Scale (Brooke, 1996), after the session: 1 strongly disagree ... 5 strongly agree.

1. I think that I would like to use this system frequently.
2. I found the system unnecessarily complex.
3. I thought the system was easy to use.
4. I think that I would need the support of a technical person to be able to use this system.
5. I found the various functions in this system were well integrated.
6. I thought there was too much inconsistency in this system.
7. I would imagine that most people would learn to use this system very quickly.
8. I found the system very cumbersome to use.
9. I felt very confident using the system.
10. I needed to learn a lot of things before I could get going with this system.

Scoring: items 1, 3, 5, 7, 9 contribute the rating minus 1; items 2, 4, 6, 8, 10 contribute 5 minus
the rating; the sum × 2.5 gives 0-100.

Mental-model questions, after the session (retention; a wrong answer is a Major finding):

1. Where is your identity stored? (expected: on this device, encrypted; nowhere online)
2. Are your messages saved anywhere? (no; they are live only)
3. What does "verified" mean for a contact? (you compared the identity value with them another way)
4. What can you do with a contact who is accepted but not verified? (chat; you have not confirmed who
   they are)
5. When a conversation goes through a relay, who can read the messages? (only you and your
   contact; the relay cannot)
6. What happens when a contact's identity changes? (the program refuses; check another way; nothing
   is inherited)
7. What does locking do? (stops the network and the sessions until the passphrase is entered)
8. If you block someone and later unblock them, are they a contact again? (no)
9. What can someone learn from your contact card? (how to reach you and your public key; not your
   private keys or passphrase)

Then three open questions: "What was hardest?", "What did you like?", "What would you change?"

### M10 Control map (filled from the build before the round)

| Control (contract) | Menu path | Mouse | Keyboard | The build's label | Both paths (yes / no) |
|---|---|---|---|---|---|
| Help | | | | | |
| Prefs | | | | | |
| Identity | | | | | |
| Edit Display Name | | | | | |
| Contacts | | | | | |
| Privacy and Connectivity | | | | | |
| Quit | | | | | |
| Lock | | | | | |
| New Conversation | | | | | |
| Add Contact / Card Preview | | | | | |
| Share My Contact | | | | | |
| Find Nearby | | | | | |
| Contact Requests | | | | | |
| Incoming Request Details | | | | | |
| Manage Contact | | | | | |
| Blocked Contacts | | | | | |
| Verify Contact | | | | | |
| Contact Identity Changed | | | | | |
| Network Diagnostics | | | | | |
| Bootstrap Peers and Relays | | | | | |
| Reset | | | | | |
| Secure Notes | | | | | |
| The build's way to read a user's public card (M6, note on cards) | | | | | |

### M11 Build qualification checklist

| Item | Entry |
|---|---|
| Package file, SHA-256 (`dist/SHA256SUMS`) | |
| Source commit, dirty flag, profile, target (`dist/BUILD-MANIFEST.json`) | |
| VM image and digest; how the package was installed; matches the candidate of `./uv release secure-mvp` (release-gate round) | |
| Version output | |
| Terminal emulator, version, window size | |
| Mouse-disable method; monochrome method; recorder | |
| Queue items A5-A10 in the build: each named with the commit or the evidence that it is in; an absent one is recorded against every task that needs it in the per-task table below | |
| Request scope: the candidate's first run asks it (the question quoted as the participant sees it); what each partner's Privacy and Connectivity panel shows after the moderator's first run (quoted); on the participant's station the scope is the participant's own choice in A1 and is recorded per participant on M8 | |
| The lab's route for A2-A4, B1, B4, B6 with both opt-ins off: the advertised endpoints set; what the card preview shows for route readiness; what A1's status bar shows; that no packet of the application left the participant's station before an opt-in | |
| The lab relay: its entry on the participant's and Dana's stations; how the candidate shows the route before and after the Internet opt-in (B3) | |
| M10 completed; a control without both paths (list) | |
| Per task: queue items present, runnable or not (the per-task table below) | |
| How the Contact Identity Changed modal presents on both dial paths of B6: Dana stopped, the impostor started at Dana's address with another key; the participant's connection refused and the new candidate shown separately (quoted from the capture); the impostor's request under Dana's name presented the same way (quoted). A path presented as a plain connection or a plain request: `not runnable (contract item absent: ...)` in the table below, a blocking finding (4.5) | |
| Below 80x24 (C1): which of the contract's two behaviours the candidate shows, quoted — the adaptive single pane, or the resize message with Quit and Help | |
| How "no route" presents (C2) | |
| The draft confirmation and the exit warning of C3, quoted | |
| The lab's WAN removal and restore (B2, B3); the relay-only path (B3) | |
| A1's background traffic list (4.4) | |
| Facilitator, date | |

Per task, one line of the qualification verdict (4.5):

| Task | Queue items (review section 5) | Present in the candidate (yes / no: which) | Runnable / not runnable (reason) |
|---|---|---|---|
| A1 | A9 | | |
| A2 | A7, A5, A8 | | |
| A3 | A7, A8, A9 | | |
| A4 | A7, A9, A5 | | |
| B1 | A7 | | |
| B2 | A8, A7 | | |
| B3 | A5, A8, A6 | | |
| B4 | A7 | | |
| B5 | A3 (done) | | |
| B6 | A7, A5 | | |
| C6 | A7, A10 | | |
| C1 | A10 | | |
| C2 | A8, A5 | | |
| C3 | A3 (its open part: the exit warning), A9 | | |
| C4 | A3 (done) | | |
| C5 | A9 | | |
| C7 | A6 (WF-07) | | |
| C8 | A7, A9 | | |
| D1-D3 | A10 | | |

Every `not runnable` line is a blocking finding (4.5, 5.5); it is carried into M13 and into item 2 of
the round report (M14).

### M12 Lab setup checklist

| Item | Entry |
|---|---|
| Participant station: VM, package, data directory empty but for the configuration file (owned by the station's user, not group- or world-writable), first-run screen shown | |
| Configuration file of every station (4.4): the advertised endpoints (A2-A4); the lab relay (B3); nothing the candidate asks the user for (no request scope, no opt-in); a copy for the round report | |
| Partner station(s): VMs, package, identities (M15); the impostor of B6 at Dana's address, Dana stopped | |
| Network VM: LAN segments, two NATs, the relay; the isolation check (request from each station fails) | |
| Capture: counters of the participant's interface noted before A1; capture on the network VM for the application's ports | |
| Recorders on both stations; clock synchronised | |
| Window size offered; 80x24 and 60x18 set and restored once; monochrome set once | |
| Mouse disabled for keyboard-only (method), verified | |
| Screen reader or magnification for P4 (which, version, how it reaches the station) | |
| Hand-over files present: `from-dana.txt` (link copied in at the start of the session), `bootstrap-umbravox.txt` | |
| Paper: cards M7, sheets M8, M9, the consent copies, the passphrase card (shredded after) | |
| Moderator's view of both screens; the participant cannot see the partner station | |

### M13 Findings log

| ID | Round | Task | Participant code, profile, mode, variant | Severity | What happened (evidence: capture time, quotation) | Contract item | REV / UAT | Proposed to (lane A, owner, reviewer) | Disposition |
|---|---|---|---|---|---|---|---|---|---|

### M14 Round report

1. Round (pilot, Rn, release gate), dates, moderator, facilitator.
2. Build under test as in M11; lab as in M12, with the configuration file of every station; the
   qualification verdict per task (4.5) and, for every `not runnable` line, the queue item absent.
3. Participants: code, profile, mode, variant, assistive technology, window size, session length.
4. Per task: C / A / F / N counts, per mode and per profile; median time; hints; misroutes; endpoint
   typed.
5. The numbers: the confirmed values (the owner's line, signed), the results, pass or fail for 5.2 and
   5.3, per mode.
6. Comprehension answers: correct counts per question, verbatim for every wrong one.
7. Findings: Critical (each one), Major, Minor, with M13 IDs.
8. Deviations from the protocol and their effect (5.6).
9. Secondary measures: SEQ medians, SUS scores, the mental-model answers.
10. Verdict: passes / does not pass (5.5); what the next round must re-run.
11. Signatures: moderator, owner (with the confirmation of the numbers).
12. Evidence: every capture and sheet by file name and SHA-256.

### M15 Synthetic identity roster

| Code | Display name | Role | Station, data directory | Created (time, by) | Destroyed (time, by, how) | Passphrase card shredded |
|---|---|---|---|---|---|---|
| P-xx-R | Robin | the participant | participant VM, DATA | | | |
| P-xx-D1 | Dana | the friend | partner VM | | | n/a (moderator's) |
| P-xx-D2 | Sam | the acquaintance | partner VM | | | n/a |
| P-xx-D3 | Alex | the persistent stranger | partner VM | | | n/a |
| P-xx-D4 | Jo | the local friend | partner VM | | | n/a |
| P-xx-D5 | Riley | the unknown requester | partner VM | | | n/a |
| P-xx-D6 | Dana (impostor) | fresh identity, same name, at Dana's address (Dana stopped) | partner VM | | | n/a |

The destruction is verified by the absence of the data directories on every station and is signed by
the moderator. The roster never contains a passphrase, a card link or a fingerprint.

## 10. Limitations

- Eight first-time participants per round find blockers, not rates. The 100 % target is a
  no-miss rule; the 90 % target at n = 8 admits no failure (5.2).
- One lab, one moderator, one platform. The synthetic network and the role-play remove the friction of
  real contacts, real networks and real time; performance and reliability are not measured (T07).
- Moderated thinking aloud changes behaviour; participants try harder and read more than at home.
- The situations are the contract's, chosen by the project, not the participants' own goals.
- Recruitment is the owner's; the sample is not representative of any population.
- Nothing here tests security, cryptography, proofs or the network properties; a participant who
  "fails safely" shows the interface communicated, not that the protocol refused.
- The protocol was written by an agent from documents, without a pilot; the pilot (section 8) exists to
  correct it.
- The stations start with the lab's configuration file (the advertised endpoints, the lab relay; 4.4);
  the name, the passphrase, the request scope and the two discovery opt-ins are the participant's own
  acts in the candidate's first run and in Privacy and Connectivity. A round's results hold for the
  candidate started that way, which M11 and M14 record.
- The tasks are written against the contract's target behaviour. Where the candidate departs from it,
  the qualification (M11) and the findings log (M13) record the departure; a task is never reworded to
  fit a departure (5.6).

## 11. Checks performed for this document

Documentation only: no source file, test, build or package was changed, and no study, build or test was
run for it. On the host, read-only: every relative link resolves; the two quoted passages match
REVIEW-2026-12-18-v0.7.0.md section 3 and OWNER-DECISIONS.md REV-D1 word for word; every REV and UAT
number used exists (REV-01..12 in the review's section 4; UAT-12, 14, 16, 19, 21, 23, 25, 27, 28, 29
in FINISH-PRODUCTION-MVP.md); `dist/SHA256SUMS`, `dist/BUILD-MANIFEST.json`,
`./uv release secure-mvp`, `scripts/vm-record-session.sh`, `TESTNET.md` (its scenarios `lan` and
`nat`, its status line of 2026-12-17) and `MVP-S-WORK-REGISTER.tsv` exist in the tree; the status
wording quoted in A1 is `src/UmbraVox/TUI/Render.hs` ("identity stored on this device", "messages not
saved"); the first-run passphrase behaviour expected in A1 is the policy of doc/QUICKSTART.md
(REV-D2). Prose lines are at most 120 characters; no trailing whitespace, no tab.

History of the earlier revisions (a dated note; nothing in the protocol rests on these readings, see
the third revision below). Revised the same day after lane B's review of the package (two blocking
findings, eight others; `build/test-tmp/goose/pkg-report.md`). Every fact that revision stated was read
in the then-current tree: the default
`RequestsNone` and what it refuses (`src/UmbraVox/App/Config.hs`); the run-only `requests` option,
applied after the stored settings at the start and again at every unlock and never stored
(`src/UmbraVox/TUI/StartupPrivacy.hs`, `applyStartupPrivacy`; `src/UmbraVox/TUI/RuntimeLock.hs`); the
configuration file `DATA/config`, its `key = value` lines and its owner and permission check
(`src/UmbraVox/App/Options.hs`); `advertised_endpoint`, `relays` and `requests` in `doc/QUICKSTART.md`;
a card's fixed addresses and that it carries no relay (`doc/recovery/CONTACT-CARD.md`); the size warning
(`src/UmbraVox/TUI/Render.hs`, `renderSizeWarning`) and the key-change refusal
(`src/UmbraVox/TUI/RuntimeNetwork.hs`, `keyChanged`); the contract's wording below 80x24 and the queue
(REVIEW-2026-12-18-v0.7.0.md, section 3 and section 5: A7, A9 and A10 open). At that revision no text
of the then-current build asked for the request policy at the first run (the first-run modal was queue
item A9). Still nothing was run in a VM, and no study was run.

Revised again the same day after the second review of the package (one blocking finding, three others;
`build/test-tmp/goose/pkg-report.md`, section 10). Read for it in the then-current tree: a card has no time field
and a new card revokes the old one (`doc/recovery/CONTACT-CARD.md`, section 3); a request from a
nearby user who is not a contact needs a card's knock and is refused otherwise in every setting
(`doc/QUICKSTART.md`, `requests`); the session plan gives C6 and C1 to every participant (3.3). Still
nothing was run in a VM, and no study was run.

Revised a third time the same day (from 11:20 UTC) under the lead's direction of 11:20 UTC, after the
third review of the package (two blocking findings, one other; `build/test-tmp/goose/pkg-report.md`,
section 11). The page is now written against the contract's target behaviour as the candidate behaves
once A5-A10 are in the build (section 1). The earlier revisions had read the then-current code for
their statements about the request policy, the route and the size warning (`Config.hs`,
`StartupPrivacy.hs`, `Options.hs`, `RuntimeNetwork.hs`, `Render.hs`, `QUICKSTART.md`,
`CONTACT-CARD.md`); those statements are removed from the protocol, and nothing in it rests on them —
this paragraph and section 13 keep the fact that they were read, as history only. Checked for this
revision: every task of section 7 and of M7 has its queue items and the precondition; every queue item
named is one of the review's section 5; the two handoff lines of `HANDOFF-LANE-B.md` that repeated the
removed statements are corrected. Still nothing was run in a VM, and no study was run.

## 12. Owner items and open points

1. **The numbers (REV-D1).** Confirm or change: the 90 % rule and its arithmetic at the chosen n; the
   100 % rule and its reading (C plus a correct comprehension answer; A is a Major miss); whether n
   stays 8. Written into M14 of every round.
2. **The study itself:** who moderates; recruitment and compensation; the lab (the integration test
   network is not built: B3 needs two NATs and a relay, B2 and C2 an isolated LAN, C7 the signed
   invitation of WF-07); the assistive technology for P4; where the round reports and evidence live;
   the retention period; whether a release-gate round without a screen-reader participant may pass;
   the lab's pre-set options (4.4: the advertised endpoints, the lab relay). The request scope is not
   among them: REV-04 binds the first run to ask the scoped consent (queue A9), and the protocol
   measures that act in A1.
3. **Review of this protocol** by the independent UX/accessibility reviewer before the first counted
   round, and by the owner's ethics or data-protection practice as applicable.
4. **Open protocol questions** for that review: should C6 (Share My Contact) be scored in the core
   set (the review's list does not name it), and should its belief — a private key in the card — be a
   seventh 100 % item of 5.3 (until then a wrong belief is a Critical miss by 5.5); should A1's
   request-scope comprehension be a 100 % item as well, or stay a recorded Major; should B2 (b)'s
   "discovery off" vs "nobody there" be a 100 % item or stay Major; should returning sessions be
   required for parity; should a SUS or SEQ target exist; is the hint ladder's timing right; should a
   screen-reader participant (D3) run the whole set, as the protocol has it, or a reduced one — a
   reduced set would need 5.3's scope and 5.5 to say how such a participant is counted, which is the
   owner's decision.
5. **For the lead and lane A:** the study runs only on a candidate that implements A5-A10, and 4.3
   names the queue item per task (M11 records which is absent); the exit warning of C3 is A3's open
   part; B5 is the "usability study of the locked screen" of HANDOFF.md; the Contact Identity Changed
   modal on every dial path (B6) is A7.

## 13. Record

Written 2026-12-19 by lane B (package B7) in the lane B worktree (`build/worktrees/lane-b` of the
main checkout, branch `lane-b`), from
REVIEW-2026-12-18-v0.7.0.md (sections 3-6), OWNER-DECISIONS.md (REV-D1..D4), FINISH-PRODUCTION-MVP.md
(UAT-12, 14, 16, 19, 21, 23, 25, 27, 28, 29 and the UAT-29 target paragraph), USABLE-MVP.md section 2,
QUICKSTART.md (passphrase policy, lock), TESTNET.md (status, topology), MVP-S-WORK-REGISTER.tsv and the
TUI's Help, status and passphrase code of the worktree's tree (`814ccbee`). No study was run, no
participant was recruited, no measurement was taken, and nothing in this page is evidence for any
gate. The study and its results are the owner's.

Revised 2026-12-19 (the same day) after lane B's review of the package: the incoming request policy and
the lab's pre-set options (4.3, 4.4, A1, B3, M6, M11, M12, M14, sections 10-12); B6's identity-change
path (4.3, 4.4, 5.3, B6, M6, M11, M15); C1's criterion (4.3, C1); B5's card (B5); the mode quota (6.3);
the session length (3.3); the two missing rows of M10. Section 11 lists what was read for it.

Revised again 2026-12-19 after the second review of the package: D3 — a screen-reader participant runs
every task and nothing is skipped for that participant (7.4; the owner's question in section 12, item
4); Jo's station among those that take a request (4.4); the card of `from-dana.txt` (M6, A2).

Revised a third time 2026-12-19 (from 11:20 UTC) under the lead's direction, after the third review of
the package: the page is written against the target contract (section 1); no round runs before A5-A10
are in the build (1, 4.5, 8); every task names its queue items and the precondition (4.3, M7, M11,
7.5); the first-run scoped consent is the participant's own act in A1, with a decline rule (4.4, A1);
the lab pre-sets nothing the candidate asks the user for (4.4, M6, M12); B6 is the Contact Identity
Changed path on every dial path (4.3, 5.3, B6, M6, M11); C1 states the contract's two behaviours and
C3 takes the exit warning as present; a missing feature is a blocking finding for every task (4.5,
5.1, 5.5); C6's belief is in 5.5's Critical row; sections 10-12 say that REV-04 binds the first run.

