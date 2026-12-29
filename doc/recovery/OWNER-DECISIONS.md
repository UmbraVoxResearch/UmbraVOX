# Owner decision register — approved production MVP

Recorded 2026-12-03, owner selections in the recovery conversation. D01-C was explicitly extended to include private rendezvous alongside decentralized DHT; the owner also explicitly instructed continued development after MVP. This register records product approval, not approval of specific cryptographic code, new primitives, deployment, safety claims or a release digest. No unselected product decisions remain among D01–D10. Technical design decisions below remain open until reviewed. Research features remain gated until evidence exists.

| ID | Status | Binding direction |
|---|---|---|
| D01-C+ | APPROVED; MVP part amended 2026-12-15 (S2: private rendezvous after the MVP) | Fully decentralized peer-operated DHT discovery AND independently usable optional private rendezvous, plus LAN and manual discovery. No mandatory central server. |
| D02-B | APPROVED | Discovery initially OFF; remember explicit consent separately by scope, network/interface and participation mode. |
| D03-B | APPROVED | Encrypted persistent identity and verified contacts. Fresh session each reconnect. No portable export in MVP. |
| D04-A | APPROVED | Live text only, memory-only conversations including group messages; no offline mailbox/history/session persistence. |
| D05-B | APPROVED; moved after the MVP 2026-12-15 (S2) | Self-hostable private rendezvous and optional project-operated opt-in service; no public searchable directory. Service deployment requires separate ops acceptance. |
| D06-B | SUPERSEDED 2026-12-15 by D06-C for the production MVP; its goal (all twelve our own) continues after MVP under D06-C and D11 | All twelve charter primitives complete five-stage proof-to-runtime chain and expert review BEFORE production MVP. No interim third-party production crypto exception. |
| D06-C | APPROVED 2026-12-15 | HACL*-first to the production MVP, our own extraction of all twelve after it. Before MVP: HACL*'s portable verified C runs the primitives it covers; our own five-stage chain for AES-256-GCM and SHA-256 (in place); ML-KEM-768 runs portable mlkem-native C (T13, same day); VRF and scrypt after the MVP, VRF unreachable in it (T14) and the identity store unchanged until scrypt (T15). After MVP: our own extraction of every primitive, each replacing the third-party code only at parity. Conditions C1–C6, T10–T15 and record: section "D06-C" below. |
| D07-A | APPROVED | Linux x86-64 terminal application first. Other original targets retained for future milestones. |
| D08-A | APPROVED | Retain independently reviewed hybrid establishment and Double Ratchet. Corrections versioned; no implicit change in security properties. |
| D09-A | APPROVED | Lean complementary system assurance, parallel development; not a new MVP release dependency by itself. Existing charter proofs required. |
| D10-B | APPROVED; groups moved after the MVP 2026-12-15 (S1) | One-to-one AND live group text messaging in production MVP. No voice/video or offline delivery. |
| D11 | APPROVED | Continue full charter and all existing product goals after production-ready MVP; maintain active/deferred ledger and do not stop at MVP. |

## v0.7.0 strict review: UX contract, passphrase, notes, hardening (DECIDED 2026-12-19)

The owner answered four questions on the 2026-12-18 critical review of the v0.7.0 strict
distributable (findings, assessment and work queue: [REVIEW-2026-12-18-v0.7.0.md](REVIEW-2026-12-18-v0.7.0.md)).
No crypto, protocol, wire or release approval is implied; D03-B, D04-A, D06-C and T15 are unchanged.

| ID | Status | Owner-approved direction |
|---|---|---|
| REV-D1 | APPROVED; amended 2026-12-22 (D22-11) | The review's terminal UX contract (menus, modals, flows 1-7, REV-01..12) is the binding MVP UX baseline. A moderated usability study (both mouse-first and keyboard-only, at least 8 first-time users per formative round, repeated until no critical blocker remains) is a release gate. The review's quantitative targets (90 % task completion, 100 % on the safety distinctions) are its proposals; the owner confirms the numbers with the study protocol. |
| REV-D2 | APPROVED | Passphrase policy (R05): reject weak passphrases by a minimum-strength rule and offer a locally generated passphrase. T15 is unchanged (scrypt after the MVP); the offline-guessing residual risk of the fast derivation is recorded in the threat model. |
| REV-D3 | APPROVED | Secure Notes (R19) stay in the strict MVP as a session-only feature: labelled as not saved, no persistence implication, the duplicate rows fixed. |
| REV-D4 | APPROVED; amended 2026-12-22 (D22-04) | Package hardening (R09-R11) for the MVP: the launcher resolves symlinks and clears the dynamic loader's environment variables; the binaries are PIE with full RELRO (BIND_NOW) if the pinned GHC toolchain supports it, otherwise a documented exception reviewed with the release. |

## Production MVP questions (DECIDED 2026-12-22)

The owner answered these when asked by the lead agent, and wants to be asked every decision. They amend
earlier text where they differ. No crypto, wire, release or digest approval is implied: new wire values
stay open for T01/T03.

| ID | Status | Owner-approved direction |
|---|---|---|
| D22-01 | DECIDED | Wrong key at one of a contact's addresses: that address never gets a session; the app tries the contact's other routes, each pinned to the saved identity. A notice when one works, the full key-change warning when none does. |
| D22-02 | DECIDED | QR codes get a full-terminal view with a menu option to show it. Below 80x24 the app warns that the terminal must be at least 80x24. At 80x24 it offers the text version. Saving a QR code that holds no private key is always offered, whatever the terminal size. |
| D22-03 | DECIDED | Contact cards are imported as text in the MVP (no QR image import). UmbraVOX links get one written URI format and standard, encoded in base64url; hex cards stop working. |
| D22-04 | DECIDED | PIE (amends REV-D4): the MVP ships with the documented exception; right after the MVP the pinned compiler is rebuilt with position-independent static libraries. |
| D22-05 | DECIDED | Relay announcements are limited per network (address range) at each node. |
| D22-06 | DECIDED | Ordinary clients may announce themselves as findable DHT nodes through a separate opt-in setting in the MVP: off by default, with a warning that explains the tracking risk, never in relay-only. |
| D22-07 | DECIDED | The arrival check of a published record goes through Dandelion in the MVP: the lookup travels through several nodes and the answer returns the same way (closes the open question of NODE-EXCHANGE.md section 4). |
| D22-08 | DECIDED | N2: a stem needs nodes in at least 3 distinct networks. |
| D22-09 | DECIDED | N3: 2 decoy lookups per real lookup, plus background decoy lookups at random times while online. |
| D22-10 | DECIDED | Route order for contacts and cards: known addresses, then a DHT lookup, then relays. |
| D22-11 | DECIDED | Usability study (amends REV-D1): agents run the study's tasks only after the owner approves the start, which is enough for a first limited release. The study with people is required before full release. |
| D22-12 | DECIDED | Development by Claude Sonnet agents under an Opus lead (z.ai usage exhausted), three lanes, at most two VMs at once; faster gates with the same coverage (AGENT-PIPELINE.md). |
| D22-13 | DECIDED | Go build tools: every function over the complexity limit of 8 (191 on 2026-12-22, 40 of them in tests) is brought under it before the MVP, and `./uv check complexity` is fixed so that its Go part can fail (it never could: gocyclo exits 1 when it finds something and the code only reported on exit 0). |
| D22-14 | DECIDED | Contact cards expire: 14 days by default, adjustable when sharing. An expired card can no longer be used for a first request; existing contacts are not affected. |
| D22-15 | DECIDED | The Go rewrite of D22-13 is done by a fourth agent (lane D, `build/worktrees/lane-d`) beside the three coding lanes; still at most two VMs at once. |
| D22-16 | DECIDED | Relay places for users behind one address: both fixes. In the MVP an extra pool (512 places, at most 224 per address) for connections that have identified themselves; the base pool (1024, 32 per address) stays. Right after the MVP one connection per user that carries all its reservations: a relay protocol change with its own design and review, including the cost that a relay then sees for certain which places belong to one user. |
| D22-17 | DECIDED | The default bootstrap list ships empty; the mechanism is built so that it can be filled later. When Internet discovery is on and the list is empty, the user can add an entry by hand right there. |
| D22-18 | SUPERSEDED the same day by D22-21 | Expired bootstrap lists: the app remembers working nodes it met on the network, encrypted on the device, so that an expired list rarely matters (owner told: the stored nodes are a small trace of past network use). |
| D22-19 | DECIDED | Private-range addresses in a bootstrap invitation are allowed, clearly marked and unticked in the preview; none is contacted unless the user ticks it. |
| D22-20 | DECIDED | Pasted UmbraVOX links: line breaks and spaces are removed from the pasted text, then the link is checked strictly; the link itself keeps exactly one valid written form. |
| D22-21 | DECIDED | Expired bootstrap lists (replaces D22-18): a warning 14 days before a list expires, then its nodes are no longer used; nodes the user typed in stay; a newer list from the same signer is imported by hand. Automatic renewal was considered the same day and is rejected: it is not planned, for the MVP or later. Remembering working nodes is dropped too: ordinary nodes use a fresh key per start, so few saved ones would still work. |
| D22-22 | DECIDED | The full gates stay as they are (41 min per batch, split over two VMs): no parallel test shards, and the complexity check keeps its own build. |
| D22-23 | DECIDED | Find Nearby (local network, sends a contact request) is in the MVP, built together with the requests from nearby users (A8). |
| D22-24 | DECIDED | Contact cards replace invitations. A contact saved only from an invitation and not accepted yet is added again with its card; no typed address in the release build's New Conversation. |
| D22-25 | DECIDED | Private Notes stay in New Conversation in the release build. |
| D22-26 | DECIDED | A node reserves places in its delivery-check list for its own records, so that a hostile peer cannot hold publication back. |
| D22-27 | DECIDED | The old invitation code (creating, reading, the `invite` link) is removed before the release; contact cards are the only link for adding people. |
| D22-28 | DECIDED | A DHT node listed by host name counts toward the 3 networks (D22-08) by the address really connected to, after connecting; never by its name. |
| D22-29 | DECIDED | Sharing the contact card again gives it a fresh date and a full new period with the same request code; earlier copies stay valid until their own date; "New card" ends all of them. Accepted weak point: a modified app can use an old copy while the owner keeps renewing. |
| D22-30 | DECIDED | Card lifetime: 1, 7, 14, 30 or 90 days, default 14 (completes D22-14). |
| D22-31 | DECIDED | A local network address in a contact card is marked and off until ticked by the person adding it (as D22-19 for bootstrap lists). |
| D22-32 | DECIDED | QR codes are checked by our own test decoder and by one phone scan by the owner before the release; no outside QR tool in the test machine. |
| D22-33 | DECIDED | A card carries one byte for its network; only the normal network is accepted now. |
| D22-34 | DECIDED | QR pictures and links are saved in one app folder, full path shown, asked before replacing a file. |
| D22-35 | DECIDED | Copy Link copies when the button is pressed, with a one-line note that other programs may see the link. |
| D22-36 | DECIDED | No "may be passed on" mark on cards; the Share screen says that whoever gets the card can send a request. |
| D22-37 | DECIDED | New questions until the MVP is complete: the lead decides after a review by several expert agents, records the decision as decided by the lead, and reports it; the owner can reverse it. |
| D22-38 | DECIDED | Bootstrap lists are stored in the encrypted identity store with a new payload version; an older app refuses a converted store. |
| D22-39 | DECIDED | Find Nearby shows only the random per-start ID, never a display name. |
| D22-40 | DECIDED | Contact requests from nearby users are a separate setting from Find Nearby; both off at first. |
| D22-41 | DECIDED | The display name is optional on first start; an empty one gets a name from the app's own random name generator. |
| D22-42 | DECIDED | Passphrase rules confirmed: at least 12 characters, at least 60 bits estimated, generated passphrase of 8 words offered. Changed by D25-25: a weaker one is accepted after a y/N question. |
| D22-43 | DECIDED | No public node list for the release from the owner; later, or by someone else. |
| D22-44 | DECIDED | The agent usability run is approved to start once the features are finished and the full gates pass (completes D22-11). |
| D22-45 | DECIDED | Study numbers confirmed as proposed: 90 % core completion, 100 % safety distinctions, at least 8 participants per round. |
| D22-46 | DECIDED | The lead's work ends with a release candidate: features built, all checks and installed-app tests passed, agent run done, packages for the reviewers ready, everything pushed. Signing and publishing stay with the owner. |
| D22-47 | DECIDED | Sharing one's own contact card is in the Identity menu (F3) only; the item leaves the Contacts menu (F4). |
| D22-48 | DECIDED | Releases may go out without the independent expert reviews (amends the review condition of FINISH-PRODUCTION-MVP.md section C and of T08). Until a review is done, the app, the documentation and the release notes always say that UmbraVOX has not been independently verified. The review packages are still prepared. |

### Decided by the lead after expert agent review (D22-37), for the owner's review

These are not the owner's own answers. Each was reviewed by several expert agents (not independent human
experts); the owner can reverse any of them.

| ID | Decision | Review |
|---|---|---|
| L22-01 | A DHT node in the user's own network does not count toward the 3 networks of D22-08 and is never picked as a stem successor, for own and relayed records alike. Own network: the /24 or /48 of the addresses this node uses, advertises or has learned; private-range nodes also count as own once a public node is known, so a purely private multi-network group still works. A wrong guess holds a record back and never widens anything. The status says that nodes in 3 networks other than the user's own are needed. | 2026-12-22, network privacy, application security, usability: 3 of 3 for this option. Cost: own network plus exactly 2 others no longer publishes. |
| L22-02 | The mark of D22-48: the sentence "UmbraVOX has not been independently verified." with "No outside experts have checked its security yet." on the first-start, unlock and lock screens, in Help, About, `--help`, headless and relay start, QUICKSTART, INSTALL, STATUS, README and release notes; as a second line of `--version`; and a permanent short mark "No outside review" in the menu bar (the short form avoids "verified", which is used for contacts). It comes from one value in the source, naming the reviewed version once there is one; no option or setting can hide it. No key press is asked for. | Same reviewers: 2 of 3 for the permanent mark, usability against it (it may go unread, the screen is full); the menu bar has the room, the status bar has not. |
| L22-03 | A relay may publish its users' held-back records without being listed publicly: setting `relay_publish`, off by default, included in `relay_announce = on`. It runs the relay's DHT node without announcing the relay. The start warning and QUICKSTART say that the relay's address is still visible to other DHT nodes, that it answers and stores for them, and that the 3-network rule applies to it. | 2026-12-22, network privacy, application security, relay operation: 2 of 3. Privacy would wait until after the MVP, since "not listed" could be read as "hidden"; hence the warning. |
| L22-04 | Fair use of a relay's publication: at most 64 records per source and 100 in all per 60 s. The source is a keyed hash (random secret per start, never stored) of the IPv4 address or the IPv6 /48; it replaces the client key, is removed after 60 s also when the relay is idle, and is the only thing kept after a client disconnects. Documented as a pseudonym, not anonymity. A published record's hash is remembered for at most 300 s, not until the record expires. | Same reviewers: 3 of 3 for the keyed hash; two for /24, one for the single address: the single IPv4 address was taken so that unrelated households do not share a limit, the /48 because one user can hold many IPv6 /64. All three found that the hash list would otherwise fill in normal use and block publication for up to 24 h. Remaining: two sources can still use up the total. |
| L22-05 | Requests from nearby users (D22-40) keep the present handshake, whose first reply shows the responder's identity to any device on the local network that saw its announced ID. They are therefore taken for 10 minutes at a time, never stored, and end at quit, lock, relay-only, offline and when Find Nearby is turned off; the screen says so before, and a status line is shown each time the identity was given to someone, also when no request follows. | 2026-12-23, network privacy, protocol security, usable consent: 2 of 3 for keeping and saying so, both with an automatic end; 1 for asking the user before the reply (against it: the user could judge only an address, and prompts wear people down). A handshake in which the requester shows its identity first is the better design after the MVP: new cryptography, needs outside review. |
| L22-06 | The local announcement keeps the listen port. A port that is not the default can link starts and networks; the screen says so and recommends the default. | 2026-12-23, the same three: 3 of 3. A second listener adds more exposure than it removes. |
| L22-07 | Changing who may send requests no longer switches discovery off. It changes requests only, and the status names what is still on. Relay-only still turns Internet and local discovery off and says so. | 2026-12-23, the same three: 3 of 3 (contract: one setting never changes another silently). Cost: someone who chooses "none" to go quiet stays discoverable to contacts until discovery is turned off. |
| L22-08 | The setting "findable node" (D22-06) can be switched on only in the app's dialog, which shows the warning. It has no command switch and no configuration key, because either would skip the warning that D22-06 asks for. | 2026-12-23, lead, following from D22-06; no separate expert review. |
| L22-09 | Delivery status as DELIVERY-STATUS.md: a message is "delivered" only after an encrypted acknowledgement of the recipient's app; other states waiting, sent, not sent, delivery unknown. Nothing is acknowledged before a request is accepted; no read receipts, no resend, no off switch in the MVP. | 2026-12-23, three reviews (protocol security, privacy, usability): all accept with changes, taken over. Security advised no delay, privacy a random one: the more private option was taken. |
| L22-10 | Live messages and control payloads are padded to size classes (256, 512, 1024, then steps of 1024 bytes) before the wire is frozen. T04 item 7 had this as optional later. | 2026-12-23, the security and privacy reviews found that the exact length of every message is visible to a relay or an observer; after a release the change would break older apps. |
| L22-11 | False F* assumptions are removed, not worked around. At least 13 of the 46 `assume val` are false as written (counterexamples), two more by counting, and two contradict each other. (1) A false assumption goes, with every lemma that rests on it, unless a missing precondition makes it true: then the precondition is added and proved at each use (Ed25519: points on the curve; SHA-256 boundary: length below 2^61). (2) "Infeasible to find" is never written as "never happens"; such a property is described in a comment, or is a premise about the concrete values. (3) `Lemma True` is not an assumption and is not listed as one. (4) A Coq result discharges an F* assumption only if it states the same thing for the same definitions; otherwise the ledger says what it does state. (5) A stub is never changed to make a proof pass. The proofs of the shipped C (`Impl.AES256GCM.*`, `Impl.SHA256.*`) reach no `assume`. | 2026-12-23, two independent audits |
| L22-12 | A known-answer statement in the proofs that is false against its standard is corrected to the standard's bytes; the lemma stays, with its name, and the number of lemmas stays. It is never removed or weakened to make the gate pass. Applied to three of the four in `Spec.X25519` and to the third entry of `test/vectors/rfc/x25519-rfc7748.json` (now the RFC 7748 section 5.2 vector). The bytes are copied by script from a file, not typed, and each statement is recomputed by separate code before the proof runs. | 2026-12-24, lead, recomputed twice by separate scripts |
| L22-13 | A write of the identity store counts as saved only after the directory is synced too, not just the file: a rename can otherwise be undone by a loss of power within seconds. A failed directory sync is a failed save and is reported as one. A file system that does not support it (EINVAL, ENOTSUP) is not an error | More private and safe option: never report as saved what may be lost; the cost is one more sync per save |
| L22-14 | The user's own fingerprint can be copied (UAT-01): the text view of Share My Card shows the full fingerprint on one line without a frame, and a key copies it the way D22-35 copies the link (only on a press, no claim that it worked). The saved link file stays a link only | Three reviewers (security, usability, acceptance): the panel splits it over framed rows, so selecting it picks up other text. No new menu entry; the plain line works where a terminal ignores the copy sequence |
| L22-15 | UmbraVOX has no action to forward another person's card and keeps no copy of a received card's link. A user can pass on the original link outside the app; whoever holds it can send its owner a request until the owner makes a new card. No project contact is offered: one named in a bootstrap list is never read, imported or trusted | Three reviewers agree to record it. By D22-36 a card carries no mark that it may be passed on, so the app has no permission to act on; keeping the signed link would need a new store format |
| L22-16 | "No hidden reference crypto" is decided on the strict executables that go into the package, before their symbols are stripped: packaging fails if one holds the code of a reference or test implementation, with a control that the same search finds it in the test program. The ISA gate also reads the strict build. Until then UAT-27 4- stays PARTLY | One reviewer called the present gates enough; the acceptance reviewer found that they read only the development build (`scripts/check-isa-baseline.sh`), which I confirmed |
| L22-17 | The consent for Find Nearby is kept per network, as D02-B says ("separately by scope, network/interface"). A network is recognised by its interface, subnet and gateway hardware address; only a salted hash is stored, in the encrypted store, for at most 16 networks. On a network without consent Find Nearby stays off and says so, at the start, after an unlock, after going online and when the network changes during a run; back on a known one it comes on again. A network without a recognisable gateway has consent for this run only. It sends, joins and listens on that one interface only, never on a point-to-point (VPN) one, takes announcements and nearby requests only from its subnet, takes a new random ID on every network, and names the interface and address on the switch. Internet discovery has the scope "Internet" whatever the local network is and keeps its one consent. Known limits: a gateway address can be copied by an attacker, a bridged VPN looks like a local network, and the chat port still listens on all interfaces | 2026-12-24, network privacy, network programming and acceptance: 3 of 3 that D02-B is binding and was not met, and 3 of 3 for consent bound to the network. Until then one switch for all networks announced the app again on any network after a start or unlock. Cost: the switch must be turned on once on each network |
| L22-18 | The first start asks one question, for a new store only: whether people who hold the contact card may send a request; no is the default, also for Enter and without a terminal. It then says that Find Nearby and Internet discovery are off and where to turn them on; it asks nothing about them. A yes starts nothing by itself. This amends "No decisions at startup" (2026-12-17) for requests only, because REV-04 (approved with REV-D1) asks for "a name and scoped consent" | 2026-12-24, security, usability, acceptance: 3 of 3 for asking; acceptance wanted three questions (the plan: "explicitly offer nearby/Internet separately"). Not taken: the owner removed the discovery question by name; the sentence is the offer |
| L22-19 | ASCII display: one option (`ascii = on`, `--ascii`), off by default, not chosen by locale. All drawn glyphs become ASCII of the same width and no colour is written; other non-ASCII characters, also in a contact's text, are shown as `?`; stored and sent text is unchanged; instead of the QR code the text and the saved file are offered | Same three: 3 of 3 for the option. Showing a contact's characters as `?` is the security reviewer's condition: on a terminal without UTF-8 such bytes can act as control codes |
| L22-20 | Two points of the UX contract are met in another form: First Run and Unlock are prompts on the console before the screen is drawn, not modals (no mouse there), and the status bar leads to Network Diagnostics through the Privacy panel, which the owner chose for that click on 2026-12-17 | Same three: 3 of 3. The console text must state the same facts as the contract's modal |
| L22-21 | A contact is finished only when both sides' acceptance has arrived. The side that accepts shows "Waiting for their app to confirm" and sends no message until the other app's notice is there; a session or a delivery answer is not enough. The state is read from what the store already holds; no format changes | Same three: 3 of 3, found while reviewing: today the accepting side looks finished and can write although the notice was lost, against "no normal chat until bilateral acceptance is authenticated". A label alone was judged not enough by all three |
| L22-22 | A request made with a contact card carries the requester's display name, inside the encrypted session, after the handshake that is pinned to the card's key. The receiver sees it before answering, quoted and marked as a claim; on Accept it becomes the contact's local name only if it is the name that was on the screen. A request from Find Nearby or to a typed address carries no name; the screen says so. In a session between two accepted contacts each side sends its name, which is stored only where the contact has none: it never replaces a card's name or a rename. A name equal to another contact's (or the user's own), ignoring case, is warned about and never stored. The send screen shows the name that goes out. The name is never logged | 2026-12-25, from the first agent usability session (a request from "Sam" showed only a code and an address; the contract asks for the claimed name in the request details). Three reviewers (privacy, protocol, usability): 3 of 3 for the name with card requests, no tick; 2 of 3 without it for Find Nearby before acceptance (D22-39), taken as the more private option. New payload UVDN, for the T01/T03 review |
| L22-23 | When a text has had no confirmation for 30 seconds and nothing has arrived from that person since it was sent, the line above the message box says "Not confirmed yet by their app. They may be offline." and the dot in the list is half filled (`?` in ASCII). It goes when the message is confirmed or anything arrives from them. It never blocks sending, never appears before acceptance, and there is no retry button, because the text could arrive twice | 2026-12-25, from the first agent usability session (a message to a person who had gone stayed "(sent)", the dot stayed filled). Two reviewers (usability, security): both for it with changes. The text does not say that the message failed: a peer or a relay can hold back the confirmation |
| L22-24 | An empty chat pane says how to go on; after Lock also that locking closed the chats and that messages were not saved. Nothing connects by itself. When a contact cannot be reached, the pane says who, the harmless reasons and that the identity may have changed, and what to do: try later; a new card of the same identity offers "Update addresses", and if it does not, check with the person by voice or in person. It never takes the place of an identity warning, a blocked or a relay-only refusal | 2026-12-25, same session (the participant gave up after "Endpoints and relays of c77c860f did not connect"). Both reviewers for it with changes. Weighed: a user sent to ask for a new card may accept an impostor's; the text therefore names the check and does not offer 8 characters as proof |
| L22-25 | The number called "X3DH safety number" and its QR code are removed from the panel on the left; the panel shows the user's own name and the full fingerprint. A self-only number elsewhere (the keys window) goes too | 2026-12-25, same session (the participant took it for a contact's safety number). Both reviewers for it: the number is made of the user's own keys only and no screen of a contact shows it. The real safety number stays under Verify |
| L22-26 | Usability task B6 (another identity at Dana's address) is run as the app really behaves: the impostor uses the normal app, so the connection looks unreachable and its request claims the name "Dana" with a warning; the warning "Contact Identity Changed" is shown as a picture of the app's own screen, with the same question. No modified client is built for the lab | 2026-12-25. An unmodified client hangs up on a caller whose knock it does not know (A54), so the lab could never cause the warning; this, not the routing of the lab, is why session 1 did not show it. Decided by the lead alone (method of a test, no change of the program). Limit: the warning is proved by the suite `identity-warning` with a stand-in that answers every caller, not in the installed program |
| L22-27 | After a connection the user started has failed, a dialog says that the contact cannot be reached and what to do, with "Try again", also when another chat or Private Notes is open. After a lock or a start the empty pane names the contacts that are kept. Both only show what the app knows already; no new network traffic | 2026-12-25. Usability session 2: the advice of L22-24 was hidden behind Private Notes and the task failed; after unlocking "it looks like my contacts are gone". Decided by the lead alone, reported to the owner |
| L22-28 | The interface round after the owner's own test follows the owner's answers D25-01 to D25-12 below. The lead's own additions: passphrases cannot be copied; what was copied is kept in memory for Ctrl+V and wiped by Lock, erase and Quit; the terminal's clipboard is never read; only `http` and `https` links open, without a shell | 2026-12-25 |
| L22-29 | Lock screen and personal cards, decided after a design and a security review. C C counts only as two presses within 2 s followed by 700 ms without input; wrong passphrases bring growing waits and never erase. Deleting removes named files only, never a whole folder, and a start finishes a deletion that was cut off. Cards: no change to the wire format, store payload version 10, at most 32 records; the knock scan always computes 8 card entries; one reachability record while only the general card is live, else always 8. A used one-use card stays reachable only for the accepted contact, until that contact is confirmed or the card expires | Design and security agents 2026-12-25; the lead settled where they differed |
| L22-30 | The timed erase of the cover: the clock that says more time has passed counts, so a wall clock set forward can erase early (never late); a right passphrase that comes after the time finds the full lock. Without a saved identity there is no timed erase and no settings row, because there is nowhere to keep the setting. |
| L22-31 | Delete everything: once the identity file is gone, the marker no longer lists it, so an identity file put back from a backup is never deleted by a later start; that start refuses and names the marker. The passphrase file, a configuration file outside the data folder, and a database or log path changed in the settings are left and named. Below 80x24 nothing towards deleting is taken, because the warning cannot be seen. |
| L22-32 | A helper drawn from an entry code that never answered gives way after 5 minutes to the next helper of an entry code, at most three times in a row; before, a new user could wait 7 days for a dead one. Only helpers of codes the user entered are taken this way, never ones named by other relays, the DHT or contacts, so somebody who blocks connections cannot push the app to a helper of their own unless it is in such a code. A helper that has answered keeps the 7 days. |
| L22-33 | A passphrase is its UTF-8 bytes. Before, each character kept only its low byte, so letters outside Latin-1 lost most of themselves. A store that opens only with the old form is written again at once with the full one; if that write fails it still opens and the next start tries again. No normalisation: the same accent typed as one or as two code points is a different passphrase, and the guide says so. The minimum length counts bytes; the strength estimate counts a run of such letters as one word, so a short word of another alphabet stays weak. |
| L22-34 | The lock against a second start (D25-61) is an operating system lock on a file in the data folder and one beside the identity file; the relay takes the one of its data folder, so a relay and the app need folders of their own. Printing an entry code takes no lock, since the relay it is for is running. A full lock still ends a waiting identity warning; the cover and the question at Quit do not. |
| L22-35 | Step 2 ([STEP-2.md](STEP-2.md)): every app keeps an own relay and a standby from another network, before anything else; helpers become known through HELPERS alone, not the DHT, which is off by default; the check whether a computer can be reached runs on a connection of its own; a helper is listed only at relays that are not its user's own pair. |
| L22-36 | A helper is listed at its user's own pair of relays only while no other relay is known; otherwise a network that begins with one server would never list a helper. As soon as another one is known, only that is used. |
| L22-37 | When the own relay has failed for 3 hours (counted from the first failure, also across restarts) and the standby serves, the standby takes its place and a new standby is chosen: at most once in 24 hours and twice in 30 days, so that one of the three changes is left for both being away. The first choice of a relay no longer counts toward these limits. |
| L22-38 | Healing keys and handshake ephemerals are drawn after a fresh reseed from the operating system; the handshake's confirmation MAC has its own HKDF key; the bundle version is 6, so that an older build is refused plainly and not as a possible attack |
| L22-39 | Two relays in a row: before one relay is used alone (D25-100) another known one stands first for this dial; no own relay and a contact who names two: refused; the contact's relay may be the second one in relay-only mode too; relay protocol version 3 with the old prologue |
| L22-40 | Conditions for D25-105 to D25-107, from the expert review: once joined, our app keeps the pace at least 15 minutes and ends it at a time it draws itself; one refusal text for every reason; "steady from you" is measured too, and "from NAME: no" does not accuse (it may be the network); the user's own switch overrides the limit of two chats. The bound of D25-106 counts received frames, not time alone; what happens to texts not yet confirmed is settled with it. The switch says that it does not hide that you are online. |

## Owner answers after the owner's own test (2026-12-25)

The owner tried the app (an old build, 544894a6) and answered prompted questions on its use.

| ID | Decision |
|---|---|
| D25-01 | Copy, cut and paste with Ctrl+C, Ctrl+X, Ctrl+V and a right-click menu (Cut, Copy, Paste, Select all). Selecting alone copies nothing. |
| D25-02 | A click on a link opens a dialog with the full real address, Open in browser and Copy. |
| D25-03 | Beside the general contact card there are cards for one person, one use or reusable with a name, chosen when made. A list shows current and used cards; a card can be cancelled and deleted there. |
| D25-04 | Remove Contact takes a choice from the list or a fingerprint, full or in part; when a part matches several contacts, all of them are shown to choose from. |
| D25-05 | Emoji picker: the letter shortcuts stay; searching by name is offered besides (`/` or a click on the search box). |
| D25-06 | What is chosen or active is shown by inverse text and a heavy border, or by colour: picked from what the terminal can do, with an override in Preferences (Automatic, Inverse, Colour). |
| D25-07 | Ctrl+L covers the screen: chats, notes and connections stay, the passphrase uncovers. C twice on the cover erases chats, notes and the keys in memory (the full lock); identity and contacts stay. |
| D25-08 | C twice and then D deletes the identity and the contacts from the disk too and exits. It asks for the passphrase, unless "emergency delete without passphrase" was switched on in Preferences (off by default). |
| D25-09 | The cover does not erase by itself unless that is switched on. The app stays connected while covered. |
| D25-10 | What the cover shows is chosen in Preferences; default is the moving screensaver, else a plain screen, or a plain screen that also says that there are new messages (no names, no number). |
| D25-11 | "Delivered" is always on. There is no "Seen" mark and no notice to contacts that the screen is locked. |
| D25-12 | After a full lock: "Reconnect" on each contact and one "Reconnect all". Nothing connects by itself. |
| D25-13 | The owner decides every usability question, prompted with a table (description, pros, cons). Other technical questions stay as in D22-37. |
| D25-14 | Emergency delete (D25-08) removes all UmbraVOX data: identity, contacts, saved messages, settings, saved card files, log. After C, C, D a warning asks y/N, also when no passphrase is asked. |
| D25-15 | At most 8 active cards, the general one included. A used, cancelled or expired card does not count. |
| D25-16 | A request that was waiting on a one-use card when somebody else was accepted with it is refused without a message; the card list shows that the card was tried again. |
| D25-17 | The cover shows the hint for C C only after a key was pressed. Enter opens the passphrase field; other typing is ignored apart from C; Q does nothing. The menu entry is "Lock screen". |
| D25-18 | Without a saved identity (no passphrase) the lock screen and its screensaver show too; the only way on is "Erase and quit", which is said before covering. |
| D25-19 | Times for erasing by itself: Off (default), 5, 10, 15, 30, 60 minutes or an own number. |
| D25-20 | The expiry of a personal card is fixed when it is made. |
| D25-21 | Architecture: a shared core that takes commands and reports events, with thin interfaces; new code follows it now, old code moves right after the MVP and before the outside review. A bridge for GUIs comes when GUI work starts. |
| D25-22 | Interfaces after the terminal: Windows, Linux, macOS and Android; iOS last. Closing the window ends the app; no background program. |
| D25-23 | The core stays in Haskell (encryption in C). A trial on Windows and Android right after the MVP; only if it fails is the language open again, with Rust first. |
| D25-24 | The wheel over the contact list only scrolls and never changes the conversation. With a dialog open it scrolls the dialog wherever the pointer is. The dialog for a typed address is called "Connect by address", its explanation is inside. |
| D25-25 | A weak passphrase is accepted after a warning: the prompt says why it is weak and asks "Use it anyway? y/N" (Enter means no). Any passphrase but an empty one may be accepted this way. Changes REV-D2 and D22-42: the 12 characters and 60 bits are now advice, no longer a refusal. |
| D25-26 | A weak passphrase from `passphrase_file` is accepted with a printed warning; the start goes on. |
| D25-27 | "Change passphrase" in Preferences comes in this round. It asks for the old passphrase first; a weak new one gets the same y/N question. |
| D25-28 | The first start runs as dialogs in the app, one step per dialog ("Step 2 of 5", Back and Next); the passphrase at later starts is a dialog too. Without a terminal the plain text stays. |
| D25-29 | A passphrase shows as dots while typed, with "Show" to reveal it until hidden again or the step is left. |
| D25-30 | A generated passphrase is confirmed by typing all its words, with Back to see them again. |
| D25-31 | Wrong passphrases at a later start: the dialog stays open with a Quit button, with growing waits after three misses, as on the lock screen. Nothing is erased. |
| D25-32 | Message box, mouse: a plain drag selects exact letters; a double click selects the word, and dragging on from there adds whole words. |
| D25-33 | Bold, italic, underline, colour and link with nothing selected apply to the word at the cursor; with no word there the prompt opens as before. |
| D25-34 | A triple click in the message box selects the line up to the user's own line break. |
| D25-35 | Copying from a conversation: inside one message only the selected text of it, never its time and name; across several messages each keeps its time and name. |
| D25-36 | "Link" on a text that is a link already opens the dialog with its address, to change it, with "Remove link". |
| D25-37 | All work is done in the one project directory on `main`: no separate worktrees or checkouts. A fresh clone must be enough to start the project. Replaces the second worktree of 2026-12-15. |
| D25-38 | After an unlock the box "Your Contacts" with Reconnect opens only when the lock closed at least one chat. |
| D25-39 | One word: "relay" everywhere in the program (not "forwarding server"); its first use in the help explains it. |
| D25-40 | The active choice in colour is white on blue; the inverse style with a heavy border stays available in Preferences. |
| D25-41 | Reconnect is on each contact's own page and in the Contacts menu, with "Reconnect all". |
| D25-42 | "Change passphrase" offers both, as at the first start: "Make one for me" (eight words, typed back to confirm) and "Type my own". |
| D25-43 | Every passphrase field has Show (Ctrl+R), the lock screen and "Change passphrase" too; it hides again when the field is left. |
| D25-44 | After a full lock only Ctrl+Q and the Quit button quit; Q alone does nothing, as on the cover. |
| D25-45 | The passphrase field on the cover has the buttons Show, Unlock and Back; they are there only while the field is open. |
| D25-46 | Without a saved identity Ctrl+L asks with "Cover" and "Close"; Enter alone chooses nothing. |
| D25-47 | For one second after a full lock all input is ignored, Ctrl+Q too. |
| D25-48 | The moving screensaver shows the name UmbraVOX by default; a moving sign that does not name the program is one more look in Preferences. |
| D25-49 | The lock screen settings are on the Security tab of Preferences. |
| D25-50 | A start that finds an unfinished "Delete everything" finishes it, says what was removed and what was left, and closes. The start after that is a new first start. |
| D25-51 | When the interface round is complete, a full adversarial review of it, and its findings are fixed, before the new candidate is checked. |
| D25-52 | At the same point a full review of the interface and its use (every screen, dialog and task), with fixes. Plain faults are fixed; choices go to the owner in a table (D25-13). |
| D25-53 | The interface is also tested in real terminals: in a VM with a virtual display (Xvfb) and xdotool, in GNOME Terminal and others, with real mouse, keyboard and clipboard; and on the bare Linux console without a desktop. |
| D25-54 | After Reset identity a used personal card still says who used it and when; unused ones read "cancelled". |
| D25-55 | Two personal cards may have the same label; the list also shows when each was made. |
| D25-56 | A card label is helped while typing: it stops at 32, spaces at the ends are removed, and a character that is not allowed is named at once. |
| D25-57 | Cancelling a card closes the requests waiting on it. The y/N question says how many; the senders are told nothing. |
| D25-58 | With contact requests switched off, nothing of a card stays reachable, not even a used card for the one accepted person. |
| D25-59 | Active cards go before a used one that still waits for its person's confirmation: the limit always matches the list. |
| D25-60 | A copied message is what the screen shows: line breaks become spaces, hidden control characters are removed. |
| D25-61 | A second start with the same identity does not run and says that UmbraVOX is already running. |
| D25-62 | After a full lock, a timed erase and Delete everything the clipboard is cleared if something was copied in UmbraVOX. |
| D25-63 | Delete everything goes on when the disk is too full for its marker, and says that a cut-off cannot be finished later. |
| D25-64 | Simple start: the first start is one screen, with the name filled in and the passphrase made or typed and confirmed there. |
| D25-65 | Direct connections through UDP hole punching are part of the MVP; a relay is the last resort. |
| D25-66 | A message to somebody offline waits in the sender's app and is sent when both are online. No server keeps it. |
| D25-67 | Invitation links for one person and for several both have "Ask me first": off at the start for one person, on for several; switching it off for several warns and needs a limit. |
| D25-68 | Simplicity comes first: the plan [SIMPLE-START.md](SIMPLE-START.md) is approved by the owner before any of it is built. |
| D25-69 | Principle: people must be able to connect when every central server is gone. The network hosts and supports itself; no server, list or operator is needed for it to go on. |
| D25-70 | Direction (details still under discussion): every reachable app helps by default, as a meeting point and as a relay of last resort for everyone, with firm limits, contacts' relays first, a sentence on the start screen, and one switch: Help everyone, Contacts only, Off. When approved with the plan it replaces the default of D22-06. |
| D25-71 | The model: everything over the internet goes through relays the users provide, one chosen by each side; no direct internet connections and no hole punching (replaces D25-65); finding people nearby is an option, off at first. |
| D25-72 | Privacy measures that are always on, in the MVP: one size for short messages, a small random delay, the two relays in different networks where possible, a separate changing meeting point for each contact, decoys. |
| D25-73 | One switch "More privacy", off at first, is part of the MVP too: steady cover traffic and hidden online status (the latter removed by D25-107). |
| D25-74 | Relays are found automatically and can also be chosen by the user. |
| D25-75 | If none of the chosen relays can be reached, the app always asks before it uses others; until then it waits. |
| D25-76 | Tor is not built in: a SOCKS5 proxy can be set instead (Advanced). With it everything goes through it or waits; no port opening, no helping, no nearby discovery. |
| D25-77 | The plan [SIMPLE-START.md](SIMPLE-START.md) is approved (its first order is replaced by D25-82). |
| D25-78 | After a review by several experts: a relay named in a link never becomes the own relay by itself; nobody is their own relay by itself; "Invite directly", with the address shown, only when no helper can be reached. |
| D25-79 | No built-in list. The project page or repository gives a code to scan or enter for the first entry, for people nobody else supplies one. |
| D25-80 | Anybody can set up entry points and give out codes for them, also for countries that block the main ones. |
| D25-81 | Everybody should help if they can. Built as: nothing on the first day; one message when the computer can help, set to "Help everyone". Replaces the timing in D25-70. |
| D25-82 | Order: two trials, a usable simple start with one relay, two relays, helping, remaining screens, more privacy. The owner runs the first helper alone at first; others join before the release. |
| D25-83 | Entering an entry code shows one sentence: its helpers will see the internet address; only use a code from a source you trust. No question. |
| D25-84 | While one helper carries a chat, a small mark is shown; the sentence that it can see who is talking is on the Connection page. |
| D25-85 | The owner authorizes building until complete, after two more reviews and an explanation of all flows ([HOW-IT-COMMUNICATES.md](HOW-IT-COMMUNICATES.md)). |
| D25-86 | Continuous post-quantum renewal of the keys of a running chat is part of the MVP (design: [PQ-RATCHET.md](PQ-RATCHET.md)). Post-quantum identity signatures: later. |
| D25-87 | Two relays in a row and steady dummy traffic stay in the MVP. Order after the first trial version: helping, proxy, two relays, dummy traffic (changes the order of D25-82). |
| D25-88 | A new message shows in the window title only, without name or text; nothing under the cover screen; it can be switched off. No bell. |
| D25-89 | Nearby without the Internet: the same Wi-Fi and a phone hotspot are tested and fixed in the MVP; Bluetooth comes with the phone app. |
| D25-90 | Any medium: prepared now by a clean connection layer that states speed, message size and sending limits; USB stick with offline delivery, long-range radio (LoRa) later as an experiment. |
| D25-91 | D25-79 confirmed: no entry code in the program, the package or the source, since the owner's helper may change. People choose helpers by codes from the project page, a friend or a local group. Hidden helpers are not a subject for now. |
| D25-92 | Whether helpers hand out the application or updates: deferred indefinitely; the owner decides after all work on the project is complete. |
| D25-93 | The message that asks for help (D25-81) says: "This computer can help others connect. Its internet address will then be public, and others can see when UmbraVOX runs here. A contact might work out that it is yours." |
| D25-94 | The chats that were open come back by themselves when the user goes online again after Offline. A full lock keeps D25-12. |
| D25-95 | The question whether to help offers "Help everyone" (set) and "Off". Replaces the three choices of D25-70 and D25-81. Under Advanced: "Help only people I give a code", unlisted, with "Copy entry code" and what it shows to whom. Contacts are never told of the helper by the app. Reason: a helper cannot tell contacts from others. |
| D25-96 | The message of D25-93 also says: "It does not show your name or your messages. You can change this in Settings. If you switch it off later, others may still remember the address." |
| D25-97 | A new F* specification describes the continuous post-quantum renewal; `Spec.DoubleRatchet` and `Spec.SessionState` change only where they no longer match. An expert reviews at high effort before any commit or push of these files. |
| D25-98 | The message box of an interrupted chat says "Reconnecting: you can send once it is back" while the app tries again, otherwise "Not connected: F4, Reconnect Contacts". |
| D25-99 | When a helper is why a contact cannot be reached, the status line always says why. |
| D25-100 | Both people use the same helpers and one is down: connect through the remaining one and say so in the chat. |
| D25-101 | A chat with a message not read yet shows `*` in its row of the list, the same sign as in the window title. No number, and the rows keep their place. |
| D25-102 | An invitation for several people without "Ask me first" starts with the limit 10 people and 7 days, whichever comes first; both can be changed for each invitation. |
| D25-103 | "End Chat" in the Contacts menu closes the connection to this person. It stays closed until one of the two opens the chat again; the contact is kept. |
| D25-104 | Network timing is not used as extra randomness. |
| D25-105 | More privacy, when a contact's app asks ours for the steady traffic: ours joins and the chat says so. Our app sets the limits: fixed pace, at most one start an hour for a contact, at most two such chats, a setting never to join. A refusal is told inside the chat. Each app shows only what it measured itself, each direction on its own. |
| D25-106 | A contact's app that never finishes the post-quantum renewal: the app restarts the chat by itself after a bound, **after the MVP**; until then the gap is documented openly. |
| D25-107 | "More privacy" does not hide the online status (changes D25-73): only the other app could keep it, so it is no protection. |
| (open) | A flood of messages from an accepted contact: slow down, then ask the sender's app to hold; or keep the newest lines. The owner left it open on 2026-12-29 ([HANDOFF.md](HANDOFF.md), section 4). |
| (open) | The pace of the steady traffic of "More privacy": measured first, then decided. Left open by the owner on 2026-12-29 (same place). |

## Owner amendment — simplified production MVP and every-build distributables (APPROVED 2026-12-18)

The owner explicitly approved all twelve decisions in one message, followed by the instruction that every build produces distributables in dist/ for supported platforms. The exact approved directions are recorded below. These amend inconsistent prior MVP product behavior only. Earlier wording is retained as history. See [FINISH-PRODUCTION-MVP.md](FINISH-PRODUCTION-MVP.md) for implementation and acceptance, including preserved earlier governance decisions and pending applicability questions. No new crypto/protocol/release approval is implied.

| ID | Status | Owner-approved direction |
|---|---|---|
| MVP-S01 | APPROVED | Locally generated identity; no central registry, phone number or email. |
| MVP-S02 | APPROVED | Opt-in LAN discovery and decentralized, contact-scoped DHT discovery. |
| MVP-S03 | APPROVED | One unified, signed contact card with QR and link support. |
| MVP-S04 | APPROVED | Unified request, acceptance, decline and block workflow. |
| MVP-S05 | APPROVED | Automatically exchange reciprocal private discovery credentials upon mutual acceptance. |
| MVP-S06 | APPROVED | Permit encrypted conversations with accepted, pinned contacts while independently marking verified identities. |
| MVP-S07 | APPROVED | Automatically select direct or decentralized relay connectivity. |
| MVP-S08 | APPROVED | Replace named user-facing privacy profiles with simple settings. |
| MVP-S09 | APPROVED | Ship replaceable defaults and support signed public bootstrap invitations. |
| MVP-S10 | APPROVED | Require independently operable, replaceable bootstrap peers and relays. |
| MVP-S11 | APPROVED | No global identity directory; public contact links are permitted. |
| MVP-S12 | APPROVED | Retain live-only, one-to-one encrypted text messaging initially. |
| MVP-BUILD-01 | APPROVED | Every UmbraVOX build should build distributables in dist/ for supported platforms. |

D03-B now means accepted/pinned contacts may chat, independently verified marked separately; S04/S08 remove Glare automatic stranger acceptance from the first production MVP. D01-C+, D02-B, N1–N3, P2/P7, S1/S2 and D06-C remain binding except express amendments. R3.1 restored groups and private/project rendezvous are unchanged. Build does not authorize release.

## Follow-on technical decisions (OPEN; do not confuse with approved product scope)

| ID | Decision / recommended starting point | Evidence needed before decision | Blocks |
|---|---|---|---|
| T01 | Canonical protocol suite/transcript and compatible identity encoding; retain D08-A | exact runtime call graph, standards mapping, independent protocol review, migration/version plan | protocol freeze |
| T02 | **Direction DECIDED 2026-12-14: scrypt** (see the section "UVX-SEC-001 findings and T02" below; parameters, store format/migration and primitive review still open). Was: identity protection/unlock/recovery: prefer strong password KDF if full proof/extraction feasible; compare OS-protected random-key alternative and its actual threat limits | additional primitive charter review, unlock UX, offline guessing/rollback model, parameters and resource bounds | persistent store |
| T03 | DHT identity, namespace, privacy, bootstrap and record format; prefer invitation-scoped opaque lookup and authenticated ownership; no public global directory | M24.4-DHT/M40 audit, stealth/VRF integration review, bootstrap diversity, privacy and Sybil/eclipse tests | DHT publication |
| T04 | Connectivity: evaluate existing TCP + bounded outbound live relay vs compatible ICE/STUN/TURN; peer-operated relay and manual reachable endpoints | real two-NAT feasibility, transport/security compatibility, direct/relay failover, no unverified crypto dependencies | Internet transport freeze |
| T05 | Group membership/epoch protocol; review existing SenderKeys against scoped membership, use pairwise fan-out only if owner approves changed protocol scope or as research milestone | normative roster authorization, concurrent membership/fork policy, removal/rekey tests and independent review | group freeze |
| T06 | Private/project rendezvous service auth, deployment, crypto dependencies, quotas and retention | exact service protocol, independently reviewed trust boundaries, operating responsibility, cost, abuse plan, domain/config, signed software and rollback | live service operation |
| T07 | Resource budgets, timeouts and interoperability; derive from measurements and hostile workload tests | latency/memory/CPU/bandwidth budgets for both client and service, DHT and groups, accessibility | RC acceptance |
| T08 | Exact release version/digest and assurance statements | candidate-bound evidence, independent reviewers, all applicable findings closed/retested, explicit owner release approval | production tag |

## T09 — AES-256-GCM runtime baseline (DECIDED 2026-12-04)

| ID | Status | Binding direction |
|---|---|---|
| T09 | DECIDED | Own fully portable, formally verified AES-256-GCM as the M36B.10 deliverable: one constant-time code path written in F* Low*, proved against the pure spec (FIPS 197 / SP 800-38D), extracted with KaRaMeL. No cpuid-dispatched tiers and no AES-NI/AVX/MOVBE runtime requirement. |

Decision record (owner, 2026-12-04, after the options (a) AVX-only
baseline, (b) AES-NI tier beside Vale, (c) portable verified core, (d)
ChaCha20-Poly1305 were compared):

- **Evidence:** the interim C AES-256-GCM is the Vale assembly and needs
  AVX + MOVBE + AES-NI + PCLMULQDQ; the build host's vCPU has AES-NI and
  PCLMULQDQ but no AVX/MOVBE, so `double-ratchet`, `ratchet-persist`,
  `security` and every dependent suite are red here (threat model gap 8).
  (d) does not remove AES from the charter: the Signal bridge decrypts the
  provisioning envelope with AES-CBC and sealed sender uses AES-GCM.
  (b) would make this host capable but is mostly throwaway once (c) lands
  and needs an AVX + MOVBE machine for the Vale tier.
- **Chosen:** (c) with our own implementation. One code path, no runtime
  dispatch, the release gate becomes runnable on this host, and the result
  is the D06-B.10 deliverable rather than interim work. Cost: new formal
  work (constant-time S-box, GF(2^128) multiplication, GCTR/GHASH loop
  refinements, buffer-level memory safety) and lower throughput than
  AES-NI.
- **Oracles:** if an existing verified portable AES-GCM implementation is
  found, it is used as an oracle for our development only (differential
  testing, review of algorithmic choices). It is not extracted, linked or
  shipped; D06-B forbids third-party production crypto.
- **Consequences:** the Vale/EverCrypt AES-256-GCM path leaves the
  production build when the extracted implementation lands (kept only as
  a test oracle where the CPU allows it); the ISA baseline rules lose the
  Vale object; performance is measured under T07 and reported, not
  assumed. Until the switch the interim path stays and the T09 cascade
  remains classified as open, not as a regression.
- **Implementation note (M40.87, 2026-12-13):** the extracted
  implementation is the runtime path and the Vale/EverCrypt AES-GCM
  files are removed from the tree, not kept as a test oracle: the build
  host cannot execute them, and the ISA gate now requires that no
  executable holds their code. The oracles are the published vectors
  (NIST SP 800-38D, CAVP) and the independent Haskell implementation.
  Evidence: the status register, entry M40.87.

## T04 connectivity: Fast mode and UPnP (PARTLY DECIDED 2026-12-16)

After the security analysis (`T04-RELAY-OPTIONS.md`, sections 5–7) the
owner said: *"Let's keep fast mode and also add upnp."*

- **Fast mode kept:** the connection manager tries the most direct path
  first (LAN, direct IPv6/IPv4, router port mapping, UDP hole punching),
  then a relay.
- **UPnP-IGD added** to router port mapping, beside NAT-PMP/PCP, against
  the analysis' advice to leave it out (HTTP/XML parsing, the security
  record of router implementations).  Conditions the analysis requires
  for it: opt-in; SSDP only on the LAN interface and only to the default
  gateway; bounded, fail-closed HTTP/XML parsing; short lease, renewed,
  removed on exit; fuzzed parser; shown in the UI.
- **Package 1 chosen** (owner, 2026-12-16: "Package 1"; analysis
  `T04-RELAY-OPTIONS.md` section 9): contacts-only relays (configured, or
  run by verified contacts and found in their encrypted presence records),
  no public DHT relay listings, no Tor.  Fast mode uses the DHT; Private
  mode publishes nothing to and looks nothing up in the DHT.  Mandatory
  with it: encrypted presence records with rotating lookup keys,
  authenticated relays with limited reservations, separate consents, no
  silent widening.
- **Relay modes agreed** (owner, 2026-12-16: "Agreed"; section 13):
  relaying for contacts is a setting of the normal client; public relaying
  is the same program started in a headless relay mode that does not
  unlock the identity store, load contacts or start chat.
- **MVP / MVP2 split** (owner, 2026-12-16: "After MVP, call it MVP2"):
  - **MVP (R3):** encrypted presence records with epoch-rotating lookup
    keys; the relay core; relaying for contacts; public relay mode
    (headless, reached by configured entries only); Fast and Private modes
    with the path shown.
  - **MVP2:** router port mapping (UPnP-IGD with its conditions,
    NAT-PMP/PCP), own Noise-over-UDP transport with hole punching, and
    Dandelion++ for DHT publication; each with its own acceptance on the
    test network.  (Changed 2026-12-17: Dandelion++ for DHT publication
    moved into the MVP with node exchange; see "Node exchange and
    Dandelion++" below.)
- **Private mode details** (owner, 2026-12-17, the four recommended
  answers):
  - Private cannot be turned on without a configured relay; the status
    says a relay is needed first.
  - Switching to Private closes open direct sessions and reconnects
    through a relay; a peer without a relay path stays disconnected, with
    the reason shown.
  - Private turns off LAN discovery (mDNS announcements) and peer
    exchange.
  - Contacts learn a Private user's relays both from new invitations (an
    invitation format change) and from an encrypted message over open
    sessions whenever the relays change.

## Unverified contacts and typed addresses, AT-06 (DECIDED 2026-12-17)

A typed `host:port` connect ran an unpinned handshake: whoever answered was
accepted and the session was tied to no contact. The owner wants anonymous,
unverified contacts allowed, asked how that is best handled long term, and
chose the whole proposed design for the MVP:

1. **Trust on first use (SSH):** a typed `host:port` connect pins the
   answering identity key as an *unverified contact*; a later connection
   presenting another key is refused until the user verifies again.
2. **Requests (Signal):** an unknown peer connecting in arrives as a
   request the user accepts (it becomes an unverified contact) or blocks;
   nothing is accepted automatically (SECURE-MVP: no automatic acceptance
   of unknown peers).
3. **Marked and restricted:** unverified contacts are marked UNVERIFIED on
   the session border and in the contact list, and by default get no relay
   slot, no presence capability, no groups and no files.
4. **Upgrade:** verifying the fingerprint makes an unverified contact
   verified, at any time.
5. **Self-authenticating address:** `fingerprint@host:port` connects pinned
   without an invitation.

After the MVP: personas or throwaway identities, so that an anonymous
contact cannot link the user to the main identity (anonymity for the user).

## Reach modes: one slider, Selective / Chaste / Private (DECIDED 2026-12-17)

After four rounds of AI reviews (attic/doc/recovery/UNVERIFIED-CONTACTS.md) the
owner found the options overly complicated and adopted a simple design as
the base:

| Mode | Who can reach me | How | Finding each other |
|---|---|---|---|
| Selective | contacts, plus requests the user accepts or blocks | direct, relay as backup | DHT, if the user said yes |
| Chaste (default) | contacts only | direct, relay as backup | DHT, if the user said yes |
| Private | contacts only | relays only | nothing |

- One setting, the slider. It replaces the four connection modes (Swing,
  Promiscuous, Selective, Chaste) and the separate Fast/Private setting.
  Private keeps the rules of "Private mode details" above: refused until
  a relay is configured, switching closes direct sessions and reconnects
  them by relay, and no mDNS or PEX.
- One question at first run: "Let your contacts find you when your
  address changes? (your IP is visible to DHT nodes)". The answer is
  remembered, always shown in the status bar, and can be changed in
  Settings. **Superseded the same day** ("Slider names, defaults and
  switches" below): no question at startup; DHT is off until switched on.
- Every release is the strict build, with no toggle. Promiscuous exists
  only in development builds.
- No custom mode in the MVP.
- After the MVP: the custom state (Ambivalent), a fourth stop, asking
  again at restart, a timed request window, request tokens, the quiet
  responder, and LAN announce and browse.
- PEX: decided 2026-12-17, see "Node exchange and Dandelion++" below.

## Slider names, defaults and switches (DECIDED 2026-12-17)

Owner answers of 2026-12-17, after comparison tables (naming conventions,
the relay's view, Penumbra as default, prompt behaviours, panel layouts):

- **Names (the "Shadow" convention):** Daylight (anyone; development
  builds only, was Promiscuous), Twilight (contacts plus requests, was
  Selective), Dusk (contacts only, direct; was Chaste), Penumbra (contacts
  through relays; your relay sees your IP, your contacts do not; was
  Private). Order, strictest first: Penumbra, Dusk, Twilight, Daylight.
- **Umbra is reserved and deferred** while the owner decides how to hide a
  user's address and pairing from the relay as well. Options compared
  2026-12-17 and still open: two relays in a chain, three hops with a
  middle relay plus constant-rate padding, a contact as first hop, Tor (a
  reversal of Package 1's "no Tor"), I2P, Nym, an own mixnet, a VPN
  (document only), relay rotation. Facts recorded: today the relay never
  reads content; the claim that it never learns identities was wrong (the
  responder's handshake bundle travels in the clear inside the circuit:
  finding F1 of 2026-12-17, fixed in the MVP, see "Slider review
  findings"); it sees both addresses, timing and volume, so the pairing by address;
  Dandelion++ hides who published a DHT record and does not help live
  sessions; the first stem hop still sees the sender's IP.
- **Dusk is the default.** Penumbra as default was compared and not taken:
  without a relay (most new users in the MVP, contacts-only relays) no
  first contact is possible. Revisit after the MVP with Umbra and N1.
- **No decisions at startup; everything is off by default.** The first-run
  DHT question is removed. DHT and LAN announcement (mDNS) are off until
  the user turns them on.
- **DHT and LAN are separate switches capped by the stop.** Penumbra
  refuses both. Moving the slider never turns either on and asks nothing
  (option C: no prompts). **Changing the stop turns both off** (owner,
  2026-12-17, replacing "leaving Penumbra restores them"). The stop, DHT
  and LAN are kept in the encrypted identity store (S1).
- **Paths (owner, 2026-12-17):** Dusk, Twilight and Daylight let the user
  choose direct, relay, both or none, and which is primary when both. The
  open details were settled 2026-12-18 in a reduced form ("Slider review
  findings" below, decision 4).
- **Where they are switched (1 + 2 + 3 with a key):** a Privacy panel with
  the slider and both switches under it, each switch saying what it
  reveals, opened by one key from the main screen and by clicking the
  status bar; the status bar always shows `STOP · DHT · LAN`; the
  Settings menu entries stay. Panel, menus and status bar change one
  record per setting (the old two-record mDNS finding is closed by this).
  Turning a switch on needs the panel or the menu, never a single key from
  chat; turning off may be immediate.

## Slider review findings: fix all in the MVP (DECIDED 2026-12-18)

Two expert reviews (privacy and security, 2026-12-17) of the slider plan
and its working tree; the owner: "Fix all issues in this MVP". Checked
against the code before recording: F1, F2, F3/F4, M4 confirmed; F5 not
confirmed (non-bootstrap nodes already use a fresh DHT key per start,
`RuntimeNetwork.hs` startDHTParticipationFast). Decisions 1-5 put to the
owner the same day are taken as recommended:

1. **F1, identity-hiding handshake (high):** the responder sends its
   identity keys in the clear before any check (`Handshake.hs`
   handshakeResponder), so anyone who connects, and every relay (Penumbra
   included), learns fingerprint plus IP. Fix in the step-4 wire change
   (with P2/P7): the initiator speaks first, the responder's static key is
   only ever sent encrypted, and in contacts-only stops a peer must first
   send a knock derived from the invitation capability; no reply without
   it. "The relay never learns identities" was wrong and is corrected.
2. **F2, Penumbra relays (high):** Penumbra joins only relays the user
   configured (two Penumbra users share a relay); a relay a contact names
   is not joined in Penumbra. The text "your contacts do not see your IP"
   holds only with this fix.
3. **F3/F4/L2, listener (high/medium):** no chat listener unless an inbound
   path exists (an advertised endpoint, LAN or DHT presence that publishes
   an address); none in Penumbra; the status bar shows the inbound state.
4. **Path setting, reduced:** direct first with relay as backup (default)
   or direct only; relay-only is Penumbra (Dusk relay-only is not
   offered); "none" is a separate Go offline action (no listener, no dial,
   no parking, no DHT or LAN); one setting for all stops; a stop change
   never widens it; never an automatic fallback from relay to direct.
5. **Stop selection:** the Privacy panel selects a stop directly (no
   cycling through wider stops); Twilight is hidden until contact
   requests exist (AT-06 W5).

Also fixed in the MVP: H1 (Penumbra enforced where a session registers
and before every dial, with a stop generation so in-flight work aborts),
M1 (atomic session removal on a stop change), M2/L4 (failed saves shown),
M3 (one lock for every store write; stop, DHT and LAN saved in one write),
M4 (UMBRAVOX_REACH for this run only), M5/F6 (relays kept in the store; a
stored Penumbra without a relay stays Penumbra with the listener off and a
clear status; the last relay cannot be removed in Penumbra), M6 (an
unreadable stored stop gives the strictest stop offered), L1 (mDNS worker
started safely), L3 (live contact check on a stricter stop), L6 (MVP gate
again after the start-up stop), F7 in part (one-byte setting values and a
padded payload; scrypt stays on T15, after the MVP, as D06-C and T15
decided), F8 (relay runtime nudged on a stop change), F9 (reservations
padded to a fixed count), F10/F11 (the UI says what an invitation carries
and that the DHT switch publishes from the user's IP until Dandelion++),
the test gaps both reviews listed (start-up order as a library function,
failed and concurrent saves, malformed settings blocks, mid-switch
dials), and the persistent-storage question at start in development
builds (no startup decisions: off by default, switched on in Settings).
L5 (an old store file copied back) has no fix without outside state: it
is recorded in the threat model. Umbra stays deferred.

## Node exchange and Dandelion++ (DECIDED 2026-12-17)

Owner, 2026-12-17: "I want node exchange in MVP with Dandelion++."

- PEX becomes node exchange: nodes share the DHT nodes they know, inside
  DHT sessions, never contacts or chat peers. The chat-peer PEX in the tree
  (it would have sent contacts' addresses to other contacts; today it sends
  an empty list) is removed.
- Dandelion++ hides the publisher of a presence record: the record goes
  through a stem of random DHT nodes before one of them stores it.
- Both are in the MVP, which moves Dandelion++ out of MVP2.
- They run when the user said yes to the DHT question (Selective and
  Chaste); Private uses no DHT.
- Design and acceptance: doc/recovery/NODE-EXCHANGE.md.
- Details decided the same day (below, "Discovery, handshake and settings
  details").

## Discovery, handshake and settings details (DECIDED 2026-12-17)

Asked in tables with pros and cons; the owner's answers:

- **N1, relays in the DHT:** node exchange shares DHT nodes only. A public
  relay may announce itself in the DHT through a relay setting, off by
  default and shown with a warning. Clients list announced relays, and use
  one only after the user adds it (no silent widening). In the MVP. This
  amends Package 1's "no public DHT relay listings" for opt-in public
  relays only; contacts' relays are unchanged.
- **N2, too few nodes for a stem:** counted as distinct networks, not raw
  nodes. With too few, a presence record is published through the user's
  relay if there is one, otherwise not at all until there are enough, with
  "not published: network too small" in the status. (Users still connect
  out and chat; only a contact starting a chat after the user's address
  changed fails until the user connects.)
- **N3, lookups:** a staged plan. MVP: publications hidden by Dandelion++,
  fewer lookups (cached; looked up when a reconnect fails) and decoy
  lookups. MVP2: lookups through the user's relay when there is one.
  Research after that: onion-routed lookups.
- **P2, the initiator's identity:** a binding certificate
  (Ed25519 signature over the Ed25519 and X25519 identity keys, with a
  domain label) inside the encrypted first handshake message. It replaces
  the identity-proof control payload of the AT-06 design (W2).
- **P7, labels in prekey signatures:** yes, in the same format change as P2.
- **L1, LAN discovery:** in the MVP as one Settings switch, off by default,
  in Selective and Chaste, never in Private; a peer found on the LAN is
  treated like a typed address (trust on first use). AT-05 stays. (The
  slider decision's "LAN announce and browse after the MVP" means separate
  announce and browse controls.)
- **S1, where settings live:** all settings in the one encrypted identity
  store; a small plain file holds only what is needed before unlock and
  cannot widen exposure.
- **S2, configuration:** configuration files, never environment variables,
  in every build (tests and the test network included). A generator,
  `umbravox config init --role bootstrap|relay`, writes a file with
  everything off; a file that is group- or world-writable or owned by
  another user is refused. The screen client keeps its settings in the
  identity store (S1).

## Knock key (DECIDED 2026-12-18)

The step-4 handshake (F1) requires a knock before a contacts-only
responder replies. Options put to the owner: A, a pair key from the two
X25519 identity keys; B, the invitation capability (the earlier wording);
C, both; D, a pair key set up in the first chat. After a security and
privacy analysis of A (findings A-1 to A-8, requirements R1 to R8), the
owner, 2026-12-18: "A, build now. R1-R8 and A1-A8".

- The knock key is the pair key (A), with the invitation capability mixed
  in as the HKDF salt where the pair has one (A-4).
- Directional knock (A-1, R1); minute timestamp, a window of 10 minutes
  and no knock older than the process start (A-2, R2); replay cache (R3);
  HKDF-only use of the DH (A-5, R4); constant-work scan, knock checked
  first, silent close (A-6, R5); no key for a low-order contact key (R6);
  cache follows the contact list and is never logged (A-7, R7); tests
  (R8). A-3 (retroactive linkability after a key compromise) and A-8 have
  no fix without changing knock keys: recorded in the threat model.
- Design: doc/recovery/HANDSHAKE-V3.md.
- Built 2026-12-18 (HANDSHAKE-V3.md section 8). A-2, A-3, A-4 and A-8 are
  threat model rows A48 to A51.

## Contact cards, Daylight and Glare (DECIDED 2026-12-18)

Conflict found 2026-12-18: AT-06 (2026-12-17: TOFU on a typed `host:port`,
requests from unknown peers, `fingerprint@host:port`) cannot work with the
knock of list F (a first message without a contact's knock gets zero bytes
unless the stop is Daylight; a stranger has no knock key and a fingerprint
is a hash). Options put to the owner: A, Twilight answers without a knock;
B, a contact card whose holder can knock; C, defer requests and TOFU.

Owner, 2026-12-18:
- "B. Also put Daylight into all builds not just development."
- Daylight in the strict build: "Daylight uses requests. Add another one
  that accepts strangers." Name chosen from suggestions (Zenith, Noon,
  Glare, Floodlight, Limelight): "Glare. Panel text carries the warning.
  also requires a separate y/N prompt after selecting with a warning."
- Glare is offered in "Every build"; SECURE-MVP is amended for it.

So: Twilight = contacts plus requests from holders of the user's current
contact card; Daylight = contacts plus requests from anyone (no knock
needed), every build; Glare = anyone, accepted at once, every build, only
after a y/N warning. Design and the choices made within it (card format,
card knock key, request limits, Glare not restored silently at start):
`CONTACT-CARD.md`. Threat model rows A53-A57.

## Configuration amendment (DECIDED 2026-12-18)

Owner, 2026-12-18: "there should be no environment value only config and
command switches." S2 is amended: configuration comes from configuration
files and command-line switches, never from environment variables, in
every build. Order (owner, 2026-12-18): S2 is built right after list F
(the version 3 handshake), before the W1-W9 requests.

Built 2026-12-18 (`App/Options.hs`; QUICKSTART "Configuration file and
switches"). Choices made in the build, within the decision (the owner may
revise any of them):

- One file, `DATA/config` (or `--config FILE`), `key = value` lines; every
  key is also a switch with dashes, and a switch wins over the file. The
  data directory is a switch only (`--data`, default `~/.umbravox`).
- Strict reading: an unknown key, a key twice, a malformed line or a bad
  value refuses the start (exit 2); so does a file owned by another user or
  writable by group or others. A missing default file means everything
  off; a missing file named by `--config` refuses the start.
- The old hash pin (`config_hash_pin`, `--skip-config-verify`) is removed:
  it was kept in the file it checked. Its key is refused by name.
- `umbravox config init --role bootstrap|relay` writes every option of the
  role present and off, and the others commented, mode 0600, never over an
  existing file. `umbravox relay` reads `relay_port`, `relay_key_file` and
  `relay_host` from the file.
- The `reach` and `relays` options apply to each start that sets them and
  are not written to the store (as the variables were "for this run").
- Only test-runner and build-tool variables remain (`UMBRAVOX_SUITE_TIMEOUT`,
  `UMBRAVOX_TEST_TMPDIR`, `UMBRAVOX_VM`, the `./uv` VM settings,
  `FSTAR_ULIB` of the F* tool); the application reads none (suite
  `options` checks `src` and `app/umbravox`).

## Handshake identity binding (DECIDED 2026-12-17)

Finding (expert review 2026-12-17, P1, checked in the code): the PQXDH
handshake binds only the two X25519 identity keys. `derivePQSecret`'s info
string holds only those keys, and the key-confirmation transcript is
`SHA-256(initMsg)`, so the responder's bundle is not covered. An active
attacker can therefore swap the bundle's Ed25519 key for their own and sign
the responder's prekeys again. The session completes with the real
responder, but the initiator sees a wrong fingerprint. No message becomes
readable, and a pinned connect refuses it. A first-use connect, however,
would pin the wrong identity.

The owner decided to fix it: both full identities are bound in the
handshake (the key derivation and the confirmation transcript). The wire
format changes; nothing has been released.

## Ratchet start: the WireGuard keepalive rule (DECIDED 2026-12-17)

Security finding of 2026-12-17: the responder's Double Ratchet sending chain
is a zero placeholder until the first received message, and `ratchetEncrypt`
(and the Signal-compatible `signalRatchetEncrypt`) encrypted with it, under a
message key and nonce derived from constants, so anyone could read what a
responder sent before receiving. The owner asked how WireGuard handles this
(the responder sends nothing until the initiator's first transport packet,
an empty keepalive if it has no data, and queues meanwhile) and chose all
three parts:

1. encryption without a receiving chain is refused (`NoSendingChain`);
2. right after the handshake the initiator sends an encrypted, never shown
   session-start control payload (`0xFF "UVSS" 0x01`), which gives the
   responder its sending chain;
3. what the responder writes before that is queued (at most 64 messages)
   and sent when it arrives.

## MVP scope reduction S1, S2 (DECIDED 2026-12-15)

Owner, 2026-12-15, asked how to reach the MVP in one or two weeks; offered
cuts (live groups, NAT traversal and relay, private rendezvous) with their
measured share of the remaining work, the owner chose two:

- **S1 — live group messaging after the MVP** (D10-B amended). The MVP is
  one-to-one live text. The group screens, SenderKeys group sessions,
  roster/epoch protocol (T05), MVP-GRP-01/02 and AT-14 move after the MVP.
  Existing group code stays in the tree and is excluded from the MVP
  profile: unreachable from the installed client's CLI, configuration, TUI
  and wire dispatch, enforced by the profile allowlist and negative tests
  (MVP-03, AT-10).
- **S2 — private rendezvous and the project-operated opt-in service after
  the MVP** (D05-B moved; D01-C+ amended for the MVP). MVP discovery is
  manual invitations and addresses, LAN, and the peer-operated DHT. The
  rendezvous client (`UMBRAVOX_RENDEZVOUS`) and service, T06 and the
  rendezvous half of MVP-NET-03 move after the MVP; they are excluded from
  the MVP profile and unreachable in it, enforced as for S1.
- **Kept in the MVP:** NAT traversal with the live relay fallback for
  ordinary cross-network use (MVP-NET-02, the relay half of MVP-NET-03,
  T04), the DHT, LAN and manual discovery, encrypted persistent identity
  and verified contacts, one-to-one live text.
- Both remain approved product goals (D11): they are tracked post-MVP work
  (TODO M45, `POST-MVP.md`), not dropped, and come back with their full
  acceptance tests.

## D06-C — HACL*-first MVP, own extraction backfilled (DECIDED 2026-12-15)

Owner, 2026-12-15, after the options were compared in the session (measured
pace: AES-256-GCM extraction 8 days, SHA-256 about 2 days; Ed25519, VRF and
ML-KEM-768 then ran the variable-time Haskell reference): *"I approve the
changes and attached conditions. I want us to use our independent fully
after MVP so we can backfill and meet all original goals."*

| Primitive | Runtime for the production MVP | After MVP |
|---|---|---|
| AES-256-GCM, SHA-256 | ours, extracted (in place; open items of each stay) | ours |
| SHA-512, ChaCha20, Poly1305, ChaCha20-Poly1305, Keccak/SHA-3, HMAC, HKDF | HACL* portable C (`Hacl_*`, hacl-star 504c298) | ours, at parity (C4) |
| X25519 | HACL* `Hacl_Curve25519_51` (replaces the fiat-crypto field code) | ours, at parity |
| Ed25519 | HACL* `Hacl_Ed25519`, **if** the compatibility check passes: RFC 8032 vectors, our strict verification rules (canonical encodings, small-order and malleability rejection as the protocol requires) and the extended-key use of VRF/stealth. If it fails, Ed25519 is our own extraction before MVP | ours, at parity |
| VRF | not in the MVP: no caller, unreachable, enforced by a check (T14) | ours (M36B.11) |
| ML-KEM-768 | mlkem-native portable C (`_ref`, upstream `d2cae2be`), T13: memory safety proved, functional correctness tested, recorded as a weaker assurance category | ours (M36B.12), at parity (C4) |
| scrypt (T02) | not in the MVP: the identity store keeps its HKDF-derived key (T15) | ours, with a store migration |

Conditions (binding):

- **C1.** VRF and ML-KEM-768 are our own extractions before MVP: no verified
  alternative is vendored, and their runtime today is the variable-time
  Haskell reference. D3 (the FIPS 203 key check) is carried by the ML-KEM
  extraction. *Amended for ML-KEM-768 by T13 (owner, the same day): its MVP
  runtime is mlkem-native, whose portable C has the D3 check; VRF stays our
  own before the MVP; our own ML-KEM-768 extraction, with D3, moves to the
  backfill.* *Amended for VRF by T14 (owner, the same day): VRF moves to
  the backfill as well; C1 then requires no own chain beyond AES-256-GCM and
  SHA-256 before the MVP.*
- **C2.** HACL* runs only through its portable `Hacl_*` code: no EverCrypt
  dispatch, no cpuid selection, no vectorised variants (`*_Simd128`,
  `*_Simd256`, `*_Vec128`, `*_Vec256`), consistent with T09.
  ChaCha20-Poly1305 moves off EverCrypt's AEAD to the portable
  `Hacl_AEAD_Chacha20Poly1305` (vendored); the three AVX2 translation units
  (`Hacl_AEAD_Chacha20Poly1305_Simd256.c`, `Hacl_Chacha20_Vec256.c`,
  `Hacl_MAC_Poly1305_Simd256.c`) and their `umbravox_avx2_begin.h`
  allowlist are removed once nothing reaches them.
- **C3.** Every primitive that HACL* runs has an independent oracle that is
  not HACL*, compared on the runtime path by a registered suite. The
  provenance registry gains a production role for HACL* that the gate
  accepts only with that oracle named.
- **C4.** An own extraction replaces HACL* only at parity: its constant-time
  property proved (M36D.CT), the three-way differential passing, and an
  outside review done. Until then HACL* stays the runtime and our code is a
  candidate; a swap that lowers assurance is not done.
- **C5.** Each backfill extraction has a TODO item and a line in the status
  register's known open work, so none of them can drop silently.
- **C6.** How far the MVP relies on HACL*'s own proofs is decided explicitly
  and recorded: T10 below.

**End state after the MVP (owner direction, binding; restated 2026-12-15:
"make sure it's fully documented we switch all crypto to our own after
MVP").** Every cryptographic implementation in every shipped executable is
UmbraVOX's own code extracted from our verified F* specifications: the
twelve charter primitives, scrypt, and any primitive or composition added
later. No third-party cryptographic code remains in a shipped executable:
HACL* (including the BLAKE2, MD5 and SHA-1 that its HMAC links today, and
all EverCrypt), mlkem-native and fiat-crypto become test oracles only, as
liboqs, PQClean and the rest already are. The only outside boundary that
remains is the operating system's entropy source, which is an OS
interface, not an implementation we ship. The MVP's third-party runtimes
are interim by decision, not by default: the end state is reached by the
backfill (TODO M36E.BF.1–16) and enforced by a gate (M36E.BF.16) that fails
if any third-party cryptographic code is linked into a shipped executable.
No later decision may leave a third-party primitive in production by
silence; keeping one would need a new, explicit owner decision recorded
here.

Unchanged: the Haskell references are never production code; no other
third-party production crypto (fiat-crypto, liboqs as a library, PQClean,
OpenSSL and the like stay oracles; mlkem-native runs only under T13);
stages 1–5 of the charter for our own extractions; D11.

**Decided under D06-C (owner, 2026-12-15, each chosen from the options
below with the agent's recommendation):**

- **T10 — trust in HACL*'s proofs (C6). DECIDED: (b) for the MVP, (a) as a
  backfill item.** (a) Re-verify the HACL* F*
  sources at 504c298 in the dev VM and check that their KaRaMeL output is
  the vendored C; or (b) record HACL*'s proofs as an upstream assumption in
  the ledger (`test/evidence/formal-proofs/ASSUMPTIONS.md`), with the vendor
  check (`./uv check provenance`: the vendored C equals upstream 504c298) as
  the evidence that the C is the one HACL* published.
- **T11 — VRF and scrypt over HACL* code. DECIDED: our VRF and scrypt Low*
  call HACL*'s functions** (Ed25519 group operations and SHA-512 for VRF,
  HMAC-SHA256 for scrypt's PBKDF2), so their proofs rest on HACL*'s F*
  specifications of those functions; the HACL* F* interface files they need
  are vendored with the same pin and vendor check. The alternative, our own
  Low* for those parts before MVP (most of the Ed25519, SHA-512 and HMAC
  extractions moved forward, roughly 3 to 6 weeks), was not chosen. When the
  backfill replaces those HACL* functions at parity (C4), VRF and scrypt move
  onto ours.
- **T11 interface (owner, 2026-12-15: "I want the interface between them so
  we can switch out to ours").** VRF and scrypt never use HACL*'s
  definitions directly. Each depends on an interface module of ours that
  states what it needs (Ed25519 group operations and SHA-512 for VRF,
  HMAC-SHA256 for scrypt) in terms of **our** specifications
  (`Spec.Ed25519`, `Spec.SHA512`, `Spec.HMAC`). For the MVP the interface is
  implemented by calling HACL*, with a bridging lemma for each function:
  HACL*'s result equals our specification's. In the backfill our own
  extraction implements the same interface, and the proofs and code of VRF
  and scrypt stay unchanged; the switch is a new implementation of the
  interface and a fresh extraction. A bridging lemma not proved before the
  MVP may be recorded in the assumption ledger, backed by differential
  tests, only with the owner's approval of that entry; each such entry is
  discharged in the backfill (TODO M36E.BF.10).
  What the interface guarantees, and what its check tests: the F* sources
  and proofs of VRF and scrypt depend only on our interface modules; only
  the interface implementation depends on HACL*. The extracted C of VRF and
  scrypt does call `Hacl_*` functions during the MVP, through that
  implementation. The check uses F*'s dependency analysis and file paths
  (no dependency of a VRF or scrypt module may be a file of the vendored
  HACL* tree), never module names, because HACL* has modules with our
  names. It holds before and after the backfill.
- **T12 — F* module namespace (owner, 2026-12-15).** HACL*'s F*
  specifications use three module names that ours use (`Spec.Ed25519`,
  `Spec.Poly1305`, `Spec.GaloisField`); the Ed25519 bridging lemma must load
  HACL*'s `Spec.Ed25519` and ours in one run, which F* cannot do. Chosen:
  **all our F* modules move into one namespace** (`UmbraVox.Spec.*`,
  `UmbraVox.Impl.*`; 37 specification and 13 implementation modules), so no
  vendored name can collide; the vendored HACL* stays byte-identical. Not
  chosen: renaming only our three colliding modules; renaming HACL*'s
  copies (a local modification of third-party proof sources). The change
  reaches the extraction: the C file and symbol names of `csrc/extracted/`
  derive from the module names (`Impl_SHA256_Api_sha256` becomes
  `UmbraVox_Impl_SHA256_Api_sha256`), so the extraction is regenerated in
  the dev VM and the adapters, `MANIFEST.txt`, the provenance registry, the
  ISA rules, the cabal file, the gate lists, the assumption ledger and the
  documents follow; the full F* gate and every gate after it are re-run. A
  gate fails on any future collision between our modules and a vendored
  tree.

### T13 — ML-KEM-768 for the MVP (DECIDED 2026-12-15)

Evaluation: `ML-KEM-PROVIDER-EVALUATION.md` (mlkem-native and libcrux,
with sources). The owner asked for it with the direction *"Evaluate, then
decide. But in the end I want to use our own after MVP"*, and chose
mlkem-native for the MVP after reading that neither candidate meets the
bar on which HACL* was admitted. Not chosen: our own extraction before the
MVP (agent recommendation; 15 to 30 working days); libcrux (correctness
proof against a specification shown wrong in 2026, ePrint 2026/192; C
behind an unverified Rust-to-C step).

Binding:

- **Code.** mlkem-native's portable C only (`mlkem-native_ml-kem-768_ref`,
  upstream commit `d2cae2be522a67bfae26100fdb520576f1b2ef90`; Apache-2.0
  OR ISC OR MIT), vendored into its own `csrc/` directory under a vendor
  check against upstream like HACL*'s, never compiled from inside the
  liboqs oracle tree. No assembly, no AVX, no dispatch (T09). The FIPS 203
  section 7.2 key check (`mlk_kem_check_pk`) satisfies D3 for the MVP.
- **Assurance category, stated wherever ML-KEM's assurance is stated:**
  memory safety, type safety and absence of undefined behaviour proved by
  upstream's CBMC proofs (64-bit); functional correctness **not proved**,
  established by tests: FIPS 203 vectors, Wycheproof, and the runtime
  compared byte for byte with PQClean ml-kem-768/clean and with our Haskell
  reference (C3; PQClean and mlkem-native share the pq-crystals lineage,
  so the Haskell reference, written from the standard, is the independent
  leg); constant time by design and upstream's valgrind tests, not proved.
  Recorded as assumptions in the ledger (CBMC proofs as upstream evidence,
  T10-style; correctness by testing) and in threat model A25 and the
  assurance matrix.
- **After the MVP:** our own ML-KEM-768 extraction (M36B.12, with D3)
  replaces it at parity (C4), as every other third-party primitive
  (owner direction; TODO M36E.BF.15).

### T14 — VRF after the MVP (DECIDED 2026-12-15)

Evidence: no runtime code calls VRF (only `UmbraVox.Crypto.VRF`, its
generated wrapper and FFI module reference it); presence keys are
HKDF-derived from a stealth scan key (`Network/Presence.hs`); the approved
DHT direction (T03) prefers invitation-scoped opaque lookup with
high-entropy capabilities; "VRF presence" is an R4b item (`POST-MVP.md`).
Owner choice, from the agent's recommendation:

- Our own VRF extraction (M36B.11, with the T11 interface over Ed25519 and
  SHA-512) moves to the backfill.
- The MVP ships no reachable VRF: no caller in any MVP code path, and a
  check that fails if one appears (TODO M36E.9). The Haskell reference stays
  a test oracle only.
- The T11 interface work for VRF, and the T12 namespace change that its
  Ed25519 bridging lemma requires, move with it; T12 still precedes the
  vendoring of any HACL* F* file.

### T15 — identity store protection for the MVP (DECIDED 2026-12-15)

The owner asked whether scrypt could move after the MVP with the identity
left unencrypted; the agent advised against plaintext (identity private
key and verified contacts readable by anyone with the file; contrary to
D03-B) and offered PBKDF2-HMAC-SHA256 or a generated 12-word passphrase.
Owner choice: *"leave at AES-256-GCM for now and scrypt after MVP"*.

- The MVP identity store stays as implemented: AES-256-GCM (our extracted
  C) under a wrapping key derived from the passphrase by one HKDF-SHA256
  Extract-then-Expand (`UmbraVox.Identity.Store.deriveStoreKey`). D03-B
  (encrypted persistent identity) is met.
- **Known weakness, accepted by the owner for the MVP and stated wherever
  the store's protection is described:** the key derivation has no work
  factor, so a copy of the store file can be attacked offline at the speed
  of HMAC-SHA256; a weak passphrase gives little protection against theft
  of the file. The T02 sentence "Until it lands, the HKDF derivation is a
  known weakness that blocks the production MVP" is superseded by this
  decision: it no longer blocks the MVP; it stays a known weakness until
  scrypt lands.
- After the MVP: scrypt (T02, our own chain, T11 interface over HMAC) with a
  versioned store format and migration of existing stores (TODO
  M36E.BF.17); then the weakness is closed.
- Not chosen: plaintext; PBKDF2-HMAC-SHA256 (agent recommendation);
  a generated 12-word passphrase; scrypt before the MVP.

## M36E.2a, process dumpability, VM scheduling (DECIDED 2026-12-15)

Asked by the agent after the AT-10 audit and the M36E.2a review; the
owner chose the recommended option of each.

- **M36E.2a — `csrc/fiat`: vendor genuine fiat-crypto.** The
  `fiat_25519_64.c` field code in `csrc/fiat` is of unverified origin (no
  record ties it to a fiat-crypto release); since M36E.1 it is compiled
  into the test binary only, as an oracle.  It is to be replaced by the
  genuine file of a tagged fiat-crypto release, fetched by the steps of
  `csrc/fiat/VENDORING.md` with pinned checksums, after comparing the
  current file with it; the result is recorded in `csrc/PROVENANCE.tsv`
  and the vendoring record.  Not chosen: relabel it as our own unverified
  code; remove it.
- **Process dumpability: a reviewed C shim for the MVP.**  The strict
  client already sets its core-file limits to 0 (AT-10).  It is also to
  call `prctl(PR_SET_DUMPABLE, 0)` at startup in the strict profile, which
  additionally refuses same-user ptrace and `process_vm_readv` of key
  memory.  `prctl` is variadic, so it is called through a small
  hand-written C shim in `csrc/`, registered in `csrc/PROVENANCE.tsv` as
  hand-written, with a test that the process is non-dumpable.  (Correction,
  the same day: the test first named here, `/proc/self/status` reading
  `Dumpable: 0`, does not exist, because that file has no such field.  The
  test is `prctl(PR_GET_DUMPABLE)` = 0 in the process, and from outside it,
  root ownership of `/proc/<pid>` entries.  The decision is unchanged.)
  The shim joins the owner's MVP review list (hand-written C is allowed
  only as a reviewed adapter).  Not chosen: defer it and record
  same-user memory reading as an accepted MVP risk.
- **VM scheduling: the full test first, alone.**  The F* jobs already
  running finish; then the full `./uv test` and `./uv check` run with no
  second VM on the host, so that load-sensitive suites are judged on
  their own; the proof work (Spec.Ed25519 for M36E.0, Spec.SHA256KAT,
  Spec.HMAC, Spec.HKDF) resumes after.  Not chosen: keep both running and
  re-run load-sensitive failures alone.

## F* gate scope for the MVP (DECIDED 2026-12-15)

Asked by the owner ("is Spec.VRF needed for the MVP?").  VRF is not in the
MVP (T14), but `Spec.VRF` calls `Spec.Ed25519.decode_point`, which the
M36E.0 fix changes, and the F* gate (`./uv verify`, evidence of AT-02)
verifies every module it discovers.  Of the two options the agent gave, the
owner chose the second:

- **The gate names the modules of post-MVP features and keeps verifying
  them.**  They run and are reported passed or failed like every other
  module, but their result does not count toward MVP acceptance; the
  acceptance register (AT-02) says which modules these are.  A failure of
  one stays a recorded failure (a TODO item), never a pass, and the module
  must pass before its feature ships.  First and only module so far:
  `Spec.VRF` (T14).  Any other module proposed for this list (for example
  one that only groups use, after S1) goes to the owner first.
- Not chosen: keep `Spec.VRF` counted for the MVP and re-prove it on the
  MVP path.
- `Spec.StealthAddress`, which also calls `decode_point` and which the MVP
  uses (presence keys), stays on the MVP path after `Spec.Ed25519`.
- Implementation (open, TODO "F* gate scope"): the list in
  `UmbraVox.Tools.FStarVerify`, the gate's report separating the two, the
  AT-02 row.

## Test shards, suite scope and DNS bootstrap (DECIDED 2026-12-16)

Asked by the owner ("does it make sense to make the testing more
modular?"), then decided item by item from the agent's questions.

- **Sharded `./uv test`.**  The required group runs as shards
  (`test/shards.txt`), each its own test process with its own deadline;
  `./uv test` reports every shard as passed, failed, timed out or not run,
  and anything but passed is a failure.  The test binary refuses the shard
  file unless it covers the required group exactly once.  The whole group
  in one process stays available as `./uv test required` (the lane of
  finding D5).  The D5 diagnosis comes first, so that isolation is not
  taken for its fix.
- **Post-MVP suites** (run and reported every time; a failure stays a
  failure, but does not count toward MVP acceptance), each the
  recommended option:
  - `vrf` (T14);
  - `sender-keys`, `sender-keys-edge`, `protocol-group`, `group-session`,
    `chat-groups` (live groups, S1);
  - `rendezvous`, `rendezvous-client` (S2);
  - `peer-exchange` (PEX is excluded from the MVP: it hands the addresses
    of known peers to contacts; the DHT bootstraps without it); changed
    2026-12-17: this chat-peer PEX is removed with its suite, and node
    exchange takes its place in the MVP ("Node exchange and Dandelion++");
  - `signal-wire-compat`, `signal-compat`, `bridge-signal-registration`,
    `bridge-umbraclaw` (external bridges are excluded);
  - `export` (D03, no portable export); `ratchet-persist` (D04, no session
    persistence);
  - `storage-encryption`, `anthony` (the persistent message store: linked
    into the MVP executable, but the strict profile switches it off and
    `mvp-gate` fails if it is compiled in; the identity store uses neither);
  - `dandelion` (no MVP client path reaches Dandelion++; R4b); changed
    2026-12-17: Dandelion++ for publication is in the MVP, so the suite
    becomes an MVP suite when the client uses it.
- **Stay MVP:** `chat-outbound-queue` (owner's choice, without a usage
  check), `presence-sync` (its DHT half is MVP evidence), `signal-session`
  (the core session state), and every security regression suite
  (`regression*`, `m11-*`, `mcdc`, `audit-*`), whatever feature it touches.
- **DHT bootstrap from a domain record, in the MVP, as a plain TXT record**
  (part of T03; the owner's choice over the recommended signed record).
  Today bootstrap nodes come only from `UMBRAVOX_DHT_BOOTSTRAP`; the DNS
  source in `Network/Discovery.hs` is a stub.  The record lists
  `host:port#key` entries.  Accepted with the choice: the Noise IK key in
  each entry stops impersonation of a listed node, but an answer that is
  spoofed or altered in transit can point a new node at attacker-run nodes
  (an eclipse of that node), and the lookup tells the resolver that the
  user runs UmbraVOX.  Not chosen: a record signed by a project key pinned
  in the client (recommended); DNS bootstrap after the MVP.  Work item:
  TODO "DHT bootstrap from DNS TXT".
- **DNS resolver: our own minimal client** (recommended option): a TXT-only
  query over UDP to the nameservers of `/etc/resolv.conf`, a random ID and
  port per query, the answer matched to the question, a strict bounded
  parser, fail closed.  No new dependency.  Not chosen: glibc `res_query`
  through a C adapter; the Haskell `dns` package (new dependency tree, image
  rebuild).
- **Domain: configured only** (recommended option):
  `UMBRAVOX_DHT_BOOTSTRAP_DNS=<domain>`; without it nothing is queried.  Not
  chosen: a project default domain.

## MVP-09 integration test network (DECIDED 2026-12-16)

Asked by the agent where the clients of the integration tests (AT-05 LAN,
AT-06 manual endpoint, AT-07 NAT/relay, AT-13 multi-node DHT, AT-16
journeys) should run.  Options offered: several built clients in network
namespaces inside one dev VM (recommended); one runtime VM per client over
host TAP bridges (`vm-netsetup`, needs sudo); wait for release packaging.

- **Owner's answer:** separate VMs, without sudo ("can't we do separate VMs
  without sudo?"), and **a DNS server image that only serves the VMs**, for
  testing the DNS features (the DHT bootstrap TXT record).
- **How (agent's design, `doc/recovery/TESTNET.md`):** every client is its
  own QEMU VM.  The VMs are joined by QEMU stream sockets (unix sockets under
  `build/vm/tmp/`), never by host TAP devices, bridges or the host network:
  no root on the host and no host network exposure.  The switching, the
  NAT routers and the DNS server run inside a network VM, built from the
  same test-network image as the clients.  The DNS server answers only the
  test zone, only on the test networks, and refuses every other name.
- Until release packaging exists the clients run the built bundle
  (`build/runtime/`, "built clients"); the same scenarios then run on the
  installed package for the installed-client rows of the register.

### DHT node key in the identity store (DECIDED 2026-12-16)

Finding (AT-13, 2026-12-16): a DHT node made a fresh Noise IK key at every
start (`Network/DHT/Service.hs`), and its bootstrap entry
(`host:port#key`, `serviceNodeSpec`) was shown nowhere.  No one could
publish a usable entry in the DNS TXT record decided above, and any entry
went stale at the node's next restart.  Options offered: the key in the
encrypted identity store (recommended); a separate unencrypted 0600 key
file; a per-boot key that is only displayed.

- **Owner's choice: in the identity store.**  The DHT node's X25519 secret
  is kept in `identity.store`, encrypted with the identity under the
  passphrase-derived key.  It is a separate random key: not derived from,
  and not linkable to, the chat identity.  Generated on the first DHT
  start (of a bootstrap node, below) and saved; the same key on every later
  start.
- Store payload version 3 adds it (optional, 32 bytes); version 1 and 2
  stores still open and are written as version 3 on their next save.
- A bootstrap node shows and logs its own bootstrap entry when the DHT
  starts (the public key only).
- **Scope (asked next, owner's choice, the recommended option): only
  bootstrap nodes.**  A stored key makes a node recognisable across
  restarts (the per-boot key kept it unlinkable, `genNodeIdentity`), and
  only bootstrap operators need a stable key.  So the key is stored and
  the entry shown only for a node started with
  `UMBRAVOX_DHT_BOOTSTRAP_NODE=1`, which then requires the unlocked
  identity store (fail closed).  Every other node keeps a fresh per-boot
  key.  Not chosen: a stored key for every participant.



| ID | Status | Binding direction |
|---|---|---|
| D1 | DECIDED | Allowlisted deviation. The six Wycheproof `InvalidPrivateKey` ML-DSA signing vectors that liboqs signs (ML-DSA-44 tc 52, 53; ML-DSA-65 tc 56, 57; ML-DSA-87 tc 47, 48) are accepted by exact identity and exact observed outcome only. Every gate run that meets them prints a warning that liboqs ML-DSA must not be used unless this is fixed. |
| D3 | DECIDED | Add the FIPS 203 encapsulation-key check now, in the Haskell ML-KEM-768 as well, and again in the extracted ML-KEM-768. |
| D4 | DECIDED | The development profile stays ephemeral by default. Tests cover both paths: without a store, each boot has a new identity and writes no key to disk; with the encrypted store configured, the identity survives restarts. The test that expects the pre-M17 plaintext `identity.key` is replaced. |
| D5 | DECIDED | Timeboxed investigation (eventlog recipe of the handoff) before the charter work; if the timebox runs out, D5 is carried as a documented defect of the gate. Stalled suites stay FAIL, never pass. |
| T02 | DECIDED (direction) | Passphrase protection of the identity store moves from HKDF-SHA256 to scrypt (RFC 7914), specified, proved and extracted like the charter primitives. |
| Audit | DECIDED | M1, M2, M5, M6, M7, M8 (remainder) and M18 are defects to fix before the production MVP. M3 closes with the extractions. M13 stays deferred. |
| Upstream | DECIDED | The owner files the liboqs report personally; the agent prepares the text (`doc/upstream/liboqs-D1-issue.md`). |

Decision record (owner, 2026-12-14, after the options were compared in the
session that ran the wrapper gates on `011f9ca1`):

- **D1, evidence.** UmbraVOX does not use ML-DSA: no source, test or plan
  in this repository signs or verifies with it, and no UmbraVOX primitive
  is checked against liboqs's ML-DSA. FIPS 204 warns that `skDecode` can
  return out-of-range values for malformed input and should only be run on
  secret keys from trusted sources; it does not require the signer to
  reject them. Wycheproof flags such keys as a "BASIC" bug and expects
  rejection. liboqs is therefore conformant to FIPS 204 and less strict
  than Wycheproof. (The FIPS 204 sentence was read as quoted by the Go
  standard library source and the NIST PQC forum thread "ML-DSA and
  decoding of malformed private keys", not in the NIST PDF itself.)
- **D1, options compared.** (a) allowlisted deviation; (b) patch the
  vendored liboqs to reject (local divergence from upstream, re-applied on
  every update, crypto code in the test path); (c) follow upstream (gate
  red until liboqs answers, blocking release and hiding new failures).
  Chosen: (a).
- **D1, binding requirements for the implementation.**
  1. The allowlist names each case by file, algorithm, `tcId` and signing
     operation, and the one outcome observed (`OPERATION_SUCCESS`, the
     signature completes): twelve cases, the six vectors each in both
     signing modes (`sigGen_ext`, `sigGen_int`), as the wrapper run of
     2026-12-14 reported them. Any other outcome for those cases, and any
     deviation not on the list, fails the gate.
  2. The allowlist is part of the vendored harness patch record
     (`contrib/oracles/liboqs-PATCHES.md`, `liboqs-MANIFEST.sha256`) and is
     re-reviewed whenever liboqs or the Wycheproof corpus pin changes.
  3. Each run that meets an allowlisted vector prints, in the gate output
     and in its published report:
     `WARNING (UVX-SEC-001 D1): liboqs ML-DSA signs with out-of-range secret
     keys. Do not use liboqs ML-DSA in UmbraVOX, in production or as an
     oracle for secret-key validation, unless this is fixed.`
  4. The deviation is reported in the run's statistics as an allowlisted
     deviation, never counted as a pass.
  5. The independent review (WP-15) must accept the allowlist.
  6. If UmbraVOX ever adopts ML-DSA, its own implementation must reject
     out-of-range secret keys (or keep keys as seeds only), and D1 is
     reopened.
- **D3.** The Haskell `mlkemEncaps` gains the FIPS 203 modulus check of the
  encapsulation key and a failure channel; its 13 call sites handle the
  failure. The extracted ML-KEM-768 carries the same check.
- **D4, evidence.** Since M17 (`4f14c5f6`) the identity without a store is
  held in memory only (`initializeLocalIdentity`); the strict MVP profile
  requires the encrypted store (D03-B) and fails closed without a
  passphrase. Restoring a plaintext key file for development was rejected:
  it would put an unencrypted private key on disk and add a second
  persistence path.
- **T02, evidence.** The store (`src/UmbraVox/Identity/Store.hs`) derives
  its AES-256-GCM wrapping key with HKDF-SHA256 from the passphrase and a
  32-byte salt. HKDF has no work factor: a copied store file can be
  brute-forced offline at SHA-256 speed (also `attic/doc/SECURITY-AUDIT-v0.6.md`,
  ME-005 of `attic/doc/SECURITY-REVIEW-v0.4.1.md`). Options compared: scrypt;
  Argon2id (needs BLAKE2b and Argon2id as two new extracted primitives);
  an OS-protected random wrapping key (no password to guess, but the
  protection ends at the OS account and differs per platform).
- **T02, chosen: scrypt.** It reuses SHA-256 and HMAC from the charter
  (PBKDF2-HMAC-SHA256) and adds the Salsa20/8 core and BlockMix/ROMix,
  close to the ChaCha20 work: the smallest new proof surface for a
  memory-hard KDF. Open under T02: the parameters (N, r, p) from
  measurements on the target hardware (T07), the store format version and
  migration of existing stores, and the review of scrypt as an additional
  primitive (MVP-CR-04). Until it lands, the HKDF derivation is a known
  weakness that blocks the production MVP. *Superseded 2026-12-15 by T15:
  scrypt moves after the MVP; the weakness stays recorded but no longer
  blocks it.*
- **Audit.** Order: the findings that can hide a real cryptographic
  failure first (M1, M2, M6), then M5, M7, M8 and M18, interleaved with
  the charter work.

Agents may work on reversible design, tests and isolated research without waiting for these choices. Present a compact decision record with options, recommendation, measured tradeoffs and affected work orders only when needed. Owner approval required for changes to approved scope/trust assumptions, additional cryptographic primitives/spec/proof edits subject to AGENTS.md, protocol security property reductions, service launch and exact release digest. Routine implementation choices within approved contracts are delegated, with documented rationale. No owner approval inferred from silence. No exception to D06-C.
