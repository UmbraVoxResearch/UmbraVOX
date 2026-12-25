# UAT register (UAT-01 to UAT-33, AT-01 to AT-16)

The named checks passed on the release candidate; section "Results on the candidate" has the commit, the digest and the
runs for all rows. The verdict and reviewer of each "Result" line are left for a person: no row is accepted yet.
Sources: FINISH-PRODUCTION-MVP.md sections 11 and 15, MVP-09-ACCEPTANCE-REGISTER.md, OWNER-DECISIONS.md.

**Status.** COVERED: a named check decides the claim (on the installed package or the strict build; Go tests for build
and packaging claims). PARTLY: the check decides part of it, or runs only on the development build. MISSING: nothing
decides it. NOT APPLICABLE: removed by the named decision. HUMAN: needs people, the owner or an outside reviewer.

**Runs on.** I: installed package in the test network (`./uv vm testnet <scenario>`). S: strict build
(`./uv test secure-mvp-strict`, `secureMVPSuites`). D: development build only (`./uv test`). G: host Go tests or `./uv`
gates. Suite names are the `Suite` identifiers of `test/Main.hs`; quoted text is a case label or a test function.

`uat` ran for the first time on 217944f0 (2026-12-23): 147 checks passed, then it failed. After lock, unlock and a saved
change the right passphrase was refused (A105). On 12414a4d, with the fix, `uat` passed all 154 steps and `manual` all 64
(2026-12-24, package sha256 `fde663fcb15ac04e740b3b4793aafec53187ddaf0ae63f548ad3c6cef4d22dd7`). `uat` has no step for an
identity reset or a paste. `uat-relay` ran for the first time on the same package and passed all 95 steps. With the
new relay capture it passed all 110 on 01561f9c (package `cda5cb8c...b2bb`); `uat` with its paste and reset steps passed all
270 on 992687ac (package `8e03a7b0...f3b4`; same product source). On 84d67edd (package `be8876db...d28e`) `uat`
with its delivery and capture steps passed all 327, and the new `uat-crash` all 89. `lan`, `nat`, `dht` and `journeys` last passed on 684d0884, before the later
fixes; `nat` passed all 90 steps with its server search, and the new `manifest` all 77, on 9cc0bceb (package
`34cb4540...e7cb` for `manifest`). These are earlier runs, not the candidate results.

The plan for the partly covered claims is in [UAT-CLOSEOUT.md](../../attic/doc/recovery/UAT-CLOSEOUT.md).

**Counts (149 claims):** COVERED 141, PARTLY 0, MISSING 0, NOT APPLICABLE 1, HUMAN 7.

**Counts (174 points of the UX contract, section REV-D1 below):** COVERED 168, PARTLY 0, MISSING 0, NOT APPLICABLE 3,
HUMAN 3.

`composer`, `identity-warning`, `contacts`, `contacts-manage`, `nearby`, `share-views`, `hardening-tcp`, `double-ratchet`,
`tui-screens`, `tui-actions`, `tui-delivery`, `tui-handshake-edge`, `privacy-dialog`, `runtime-log` and `unicode` now also run
in the strict build (`./uv test secure-mvp-strict`): where a row below gives them as D, read D,S.

## Results on the candidate (2026-12-25)

Commit `36d8bcdc61fcbcf3351a16f201e8991aec0bcbfc`. Package `umbravox-v0.7.0-linux-x86_64-strict.tar.gz`, SHA-256
`7fb803d8aa08144892de7c76214e4ff2fd9e5e7d4efdf823967e6188330fdbd3`; every run below used these exact bytes or this exact tree.

| Check | Result |
|---|---|
| Every test, strict build, `./uv check`, `./uv sbom` | passed (13:34 to 14:57, run 20261225-133423-1582226) |
| `./uv verify` | passed, 56 of 56 modules (15:40) |
| `./uv check oracle-assurance` | passed with accepted deviations, which are not passes |
| `./uv dist reproducible` | passed: 513 modules compiled again, same digest; the same from three checkouts of one machine |
| `./uv vm distro` | passed on Debian 13.8 |
| Installed package, `uat` | all 338 steps passed |
| Installed package, `journeys` | all 128 steps passed |
| Installed package, `nat` | all 190 steps passed |
| Installed package, `dht` | all 155 steps passed |
| Installed package, `nearby` | all 159 steps passed |
| Installed package, `manifest` | all 92 steps passed |
| Installed package, `uat-relay` | all 130 steps passed |
| Installed package, `uat-crash` | all 89 steps passed |
| Installed package, `uat-power` | all 99 steps passed |
| Installed package, `manual` | all 98 steps passed |
| Installed package, `lan` | all 49 steps passed |
| `./uv release secure-mvp` | BLOCKED, as intended: outside reviews, an independent build, the owner's approval. It ran before the last checks and does not read their results |

The logs are local, not in the repository: `build/worktrees/lead/build/test-tmp/keep/rc-36d8/`. Not done, because
they need people: the 7 HUMAN claims below, among them the phone scan, the outside review and the owner's signature. The
usability run was done by AI agents on earlier commits (0a754c51 last), which does not replace a study with people.

## UAT-01 First run and identity

| # | Claim | Decisions | Evidence | On | Status |
|---|---|---|---|---|---|
| 1+ | Fresh local identity on first run, no registration or provider account | MVP-S01, D22-41 | `uat`: `a1 launch (identity store passphrase)`, `a1 shows its full fingerprint`; `journeys` J1 (nothing sent) | I | COVERED |
| 2+ | Duplicate display names are allowed; identities stay distinct | D22-41 | `contacts-manage` testSameName (two identities, one name, kept apart) | S | COVERED |
| 3+ | Own fingerprint can be copied | L22-14 | Shown in full (`uat` fingerprint steps). `share-views` testOwnFingerprint: one unframed line in the text view of Share My Card, F sends exactly it to the terminal | I,S,D | COVERED |
| 4+ | Restart gives the same identity | - | `uat`: `a1 keeps the same identity after a restart`, `a1 keeps the same identity of the reset, after a restart`; `identity-startup` "restarted identity" cases | I,S | COVERED |
| 5- | No discovery, bootstrap or relay traffic before consent | MVP-S02, D22-17 | `journeys` J1 `a1's first launch sends nothing` (control: J2 mDNS counted); `lan` `a2 sends no mDNS before the LAN switch` | I | COVERED |
| 6- | Wrong passphrase is refused, no reset | D22-42 | `uat`: three wrong entries, `ended with a failure and its identity store is unchanged`; `identity-startup` | I,S | COVERED |
| 7- | RNG fault fails closed | - | `random`: a source that fails or returns a wrong length at the first seeding and at each reseed (count, time, PID, fork flag) gives an error and no bytes; a later good read gives fresh ones. That no caller turns the error into a value was read in the code (2026-12-24), not tested | S,D | COVERED |
| 8- | Weak passphrase refused | D22-42 | `identity-startup` "weak passphrases are refused"; `identity-startup` "a weak passphrase file creates no store" | S | COVERED |

Result: commit ______ ; package sha256 ______ ; runs/logs ______ ; verdict ______ ; reviewer ______

## UAT-02 LAN and Internet consent

| # | Claim | Decisions | Evidence | On | Status |
|---|---|---|---|---|---|
| 1+ | LAN and Internet are toggled separately and each consent is remembered | D02-B, MVP-S02, L22-07 | `journeys` J2, J3 (`opt-in is remembered`, `opt-out is remembered`); `privacy-switches`. Consent per network (D02-B, L22-17; a fault found and fixed 2026-12-24): scenario `nearby` a to f: on and remembered at A, silent at B until turned on there, off at A forgets A only; Internet discovery stays as it was | I,S | COVERED |
| 2+ | Changing one does not disable unrelated consent | L22-07 (request setting no longer switches discovery off) | `privacy-switches`, `reach-mode` "a request change leaves LAN and DHT as they are" | S | COVERED |
| 3+ | Advanced controls | D22-40, D22-06, L22-08 | `lan`: Find Nearby, nearby requests and findable are separate settings, each with its effect; `uat-relay`: relay-only refuses findable; `nearby`, `privacy-dialog`, `self-announce` | I,S | COVERED |
| 4- | First-run packet capture shows nothing | - | `journeys` J1 with per-port counters; control J2 | I | COVERED |
| 5- | Lock stops concurrent network workers | - | `uat`: `the locked a1 sends no mDNS` (control before and after), `starts no connection` (no own control: the SYN rule is shown to count by `uat-save`; no DHT or relay worker runs in this scenario); `lock-workflow` | I,S | COVERED |
| 6- | Unknown configuration or environment value does not enable networking | S2 (no environment variables) | `options` (refuses unknown keys, bad values; no UMBRAVOX_ variable read); `at-10` headless refusals | S,I | COVERED |
| 7- | An external import cannot start networking | D22-27 (no invitations) | `uat`: `a2 makes no connection to a1 after Save only` (control: request dials); `manifest`: `the import with Internet discovery off dials no node`, then discovery on joins (control) | I | COVERED |

Result: commit ______ ; package sha256 ______ ; runs/logs ______ ; verdict ______ ; reviewer ______

## UAT-03 Accepted, pinned parties may chat; verification separate

| # | Claim | Decisions | Evidence | On | Status |
|---|---|---|---|---|---|
| 1+ | Accepted but unverified parties can send | MVP-S06, D03-B | `manual`: accepted, both screens say "Not verified.", the chat says UNVERIFIED and text goes both ways; then both verify | I | COVERED |
| 2+ | Verified indicator only after a matching out-of-band check | - | `manual`/`uat` `show the same safety number`, `reports ... verified`; `contacts-manage` "Enter and letters verify nothing", "a mismatch removes the mark" | I,D | COVERED |
| 3- | Pending never chats (imported) | D22-24 | `uat`: `a2 cannot open a conversation with a pending contact` | I | COVERED |
| 4- | Candidate, declined, blocked never chat | MVP-S04 | `uat`: decline and block steps; `hardening-tcp` testPendingRowNotAContact | I,D | COVERED |
| 5- | Wrong full pin and key change are refused | D22-01 | `manual`: `a2's dial to the other identity fails`; `identity-warning` | I,D | COVERED |
| 6- | No bypass by an accept-all (Glare) mode | S1/S2, MVP-S04: Glare removed; D22-40 | `reach-mode` "the reach mode has no accept-all stop"; `mvp-scope` | S | COVERED |
| 7- | A stale callback changes nothing | - | `lock-workflow` "late callback"; `contacts` "a contact removed while the list was open is not opened" | S,D | COVERED |

Result: commit ______ ; package sha256 ______ ; runs/logs ______ ; verdict ______ ; reviewer ______

## UAT-04 Signed card by QR or paste

| # | Claim | Decisions | Evidence | On | Status |
|---|---|---|---|---|---|
| 1+ | The same signed canonical card in terminal (QR and text) | MVP-S03, D22-02, D22-03, D22-32 | `share-views` "the picture decodes to the same link", "the text file is the same link"; `manual`/`uat` paste path | S,I | COVERED |
| 2+ | QR scanned from a phone | D22-32 | Owner's phone scan | - | HUMAN |
| 3+ | Keys are authenticated independently; remote first request | - | preview fingerprint in `uat`/`manual`; `nat` pairing through relay | I | COVERED |
| 4- | Malformed, corrupt signature, unsupported version, expired card refused | D22-14, D22-30, D22-33 | `contact-card` cases; `uri-link` | S | COVERED |
| 5- | Injected endpoints, oversized, truncated, noncanonical URI, duplicate fields refused | D22-20, D22-31 | `contact-card`, `uri-link` "one text per byte string" | S | COVERED |
| 6- | A refused card on the installed client stores nothing | - | `uat`: `a2 refuses the changed card`, stores no contact and no request, dials nothing (control: the unchanged card) | I,S | COVERED |
| 7- | Import does not auto-dial | - | `uat`: `a2 makes no connection to a1 after Save only` | I | COVERED |

Result: commit ______ ; package sha256 ______ ; runs/logs ______ ; verdict ______ ; reviewer ______

## UAT-05 Explicit request, explicit accept

| # | Claim | Decisions | Evidence | On | Status |
|---|---|---|---|---|---|
| 1+ | Requester intent, then recipient accepts; bilateral consent before chat | MVP-S04, D22-40 | `uat`/`manual` sendRequest, acceptRequest | I | COVERED |
| 2- | Reject | - | `uat` decline steps: `a1 stored no contact`, `a2 is still pending` | I | COVERED |
| 3- | Timeout/expiry, session close or control loss | - | `journeys`: a request nobody answers is listed at 9 minutes and gone by 11, the requester's session has ended, no contact and no conversation; `contacts` testExpiredWhileOpen; `hardening-tcp` testRequesterLeaves, testSilentPeersReleased | I,S | COVERED |
| 4- | Duplicate and simultaneous requests | - | `hardening-tcp` testDuplicateRequests, testCrossedRequests; `contacts` testSimultaneousRequests (one identity at the same instant, 50 times: one admitted) | S | COVERED |
| 5- | Malicious pending chat payload is held unseen | - | `hardening-tcp` testCardRequestAccepted "holds at most 8 messages"; `contacts` testHeldNotShown | S | COVERED |
| 6- | Request spam is bounded | - | `contacts` testRequestBound (all requests); `nearby` testRate (per source and in all) | S | COVERED |
| 7- | No offline queue of requests or messages | D04-A | `hardening-tcp` testUnreachedRequestNotSentLater; `tui-delivery`; `uat` `no message text ... on disk` | S,I | COVERED |

Result: commit ______ ; package sha256 ______ ; runs/logs ______ ; verdict ______ ; reviewer ______

## UAT-06 Import card first, then open request

| # | Claim | Decisions | Evidence | On | Status |
|---|---|---|---|---|---|
| 1+ | A pending record uses the card route and token | D22-27 | `contacts` "Send Request connects"; `uat` `Save only` then `Send again` | I,D | COVERED |
| 2- | No ordinary pair path before acceptance (WF-01) | - | `hardening-tcp` testPendingRowNotAContact; `uat` `noConversation` | D,I | COVERED |
| 3- | Expired token refused | D22-14 | `contact-card`, `contacts-manage` "expired: no card knock is accepted" | S,D | COVERED |

Result: commit ______ ; package sha256 ______ ; runs/logs ______ ; verdict ______ ; reviewer ______

## UAT-07 Accept and capability refresh

| # | Claim | Decisions | Evidence | On | Status |
|---|---|---|---|---|---|
| 1+ | Card/request then accept, then same-key refresh keeps verified metadata (WF-02) | D22-24, D22-29 | `identity-store` "a second add keeps state, verification..."; `contacts` Update addresses | S,D | COVERED |
| 2- | Duplicate, name collision, different identity at endpoint, old generation | D22-01 | `identity-store`, `identity-warning`, `manual` other identity; old generation: `knock` testRevokedCardRefused, `contacts-manage` testCardLease, `hardening-tcp` testNewCardKeepsContacts. Known limit (D22-29): an older card that is still in date can set a contact's addresses, only by the user's own "Update addresses" | S,I | COVERED |
| 3- | Block race; replayed accept ignored | - | `hardening-tcp` testAcceptNoticeOnRequestIgnored, testAcceptanceReconciled; `identity-warning` "blocked during the first route" | S | COVERED |

Result: commit ______ ; package sha256 ______ ; runs/logs ______ ; verdict ______ ; reviewer ______

## UAT-08 Mutual acceptance, reciprocal credentials, power loss

| # | Claim | Decisions | Evidence | On | Status |
|---|---|---|---|---|---|
| 1+ | Both directions hold the other's capability | MVP-S05 | `hardening-tcp` testCardRequestAccepted "both sides accepted, each holding the other's capability"; `dht` churn | D,I | COVERED |
| 2+ | After power loss a fresh authenticated reconcile | - | `uat-crash`: both clients killed (SIGKILL) at two stages; stores open, no half contact can chat, then one accepted and verified contact on each side. `uat-power`: the same with a power cut of the virtual machine (its page cache is lost), 99 of 99 on 22df129a; with the save fix (L22-13) removed the accepted contact is gone (66 of 67). A disk's own cache is not simulated | I | COVERED |
| 3- | Interrupt at each stage, replay or mixed epoch, reflection, wrong peer | - | `hardening-tcp` testAcceptanceReconciled, testRequesterLeaves; `double-ratchet` testReflected; `presence-sync`, `dht-record` replay cases; `uat-crash` two interrupted stages | S,I | COVERED |
| 4- | Capability direction confusion | - | `card-reach` "the card still opens its own record, not the pairwise one" | S | COVERED |
| 5- | Disk full while saving an acceptance; no partial publish | - | `identity-store` testFailedWrite: a save cut off by a file size limit (stands for a full disk) is reported; file byte for byte unchanged, memory keeps the pending row; control without the limit | S | COVERED |
| 6- | Out-of-order controls | - | `hardening-tcp` testAcceptanceOutOfOrder; `double-ratchet` for messages | S | COVERED |

Result: commit ______ ; package sha256 ______ ; runs/logs ______ ; verdict ______ ; reviewer ______

## UAT-09 Only active accepted relationships publish and resolve

| # | Claim | Decisions | Evidence | On | Status |
|---|---|---|---|---|---|
| 1+ | Right slot and consent per direction | MVP-S05, D22-06 | `presence-sync`, `dht-record`, `card-reach` | S | COVERED |
| 2- | Pending, blocked, removed contacts publish nothing (WF-03) | - | `hardening-tcp` testPendingRowPublishesNothing, testBlockedPublishesNothing (block and remove) | S | COVERED |
| 3- | Disabled scope or locked publishes nothing | - | `lock-workflow`, `reach-mode`; `uat` locked: no connection | S,I | COVERED |
| 4- | Public card cannot resolve private slots; wrong peer cannot decrypt | - | `card-reach`, `dht-record` "another identity's pin rejected" | S | COVERED |

Result: commit ______ ; package sha256 ______ ; runs/logs ______ ; verdict ______ ; reviewer ______

## UAT-10 Request policy and strict consent

| # | Claim | Decisions | Evidence | On | Status |
|---|---|---|---|---|---|
| 1+ | Policy none / card / card+nearby; recipient consent | D22-40, L22-05, L22-07; legacy Glare, Daylight removed | `privacy-switches`, `nearby`; `uat` requests NONE then CARD | S,I | COVERED |
| 2- | Requests NONE delivers nothing | - | `uat`: `a1 has no request while its requests are NONE` (control: CARD receives) | I | COVERED |
| 3- | Any stored key, unsafe old config, forged card knock (WF-04) | - | `knock` suite, `privacy-switches` legacy values, `hardening-tcp` testUnknownPeerRefusedByDefault | S,D | COVERED |
| 4- | Unauthenticated LAN assertion gets nothing without the nearby setting | D22-39, D22-40 | `nearby` testRefusedWhenOff; `mdns` | S | COVERED |
| 5- | Key change bypass; low-order keys | - | `identity-warning`, `knock` "LowOrderRefused" | D,S | COVERED |

Result: commit ______ ; package sha256 ______ ; runs/logs ______ ; verdict ______ ; reviewer ______

## UAT-11 Accept, verify, pin, block, remove

| # | Claim | Decisions | Evidence | On | Status |
|---|---|---|---|---|---|
| 1+ | Accept and verify are separate; exact keys pinned | - | `uat`/`manual` accept then verify; `uat` `still shows it verified` after restart | I | COVERED |
| 2+ | Explicit block | - | `uat` block steps: `a2's dial fails`, `still lists a2 as blocked` | I | COVERED |
| 3+ | Explicit remove | - | `contacts-manage` testRemove "asks first, forgets, closes the session" | S | COVERED |
| 4- | Wrong safety code; signature valid but wrong peer | - | `contacts-manage` "a mismatch removes the mark"; `manual` other identity | D,I | COVERED |
| 5- | No automatic verification from DHT or QR | - | `contacts` "Save only stores a pending, unverified contact"; `identity-store` | D,S | COVERED |
| 6- | Blocked after cached knock or route; old card replay after block | - | `identity-warning` testBlockedNeverDialled; `contacts-manage` testBlock "no preview, no dial" | S | COVERED |
| 7- | In-flight send at block time | - | `contacts-manage` testBlockInFlight: a send held across Block never reaches the peer; control: the same held send arrives | S | COVERED |
| 8+ | Reset identity: says what goes, keeps contacts, removes conversations, ends sessions | - | `uat` reset steps: the dialog's three sentences, another fingerprint, the old conversation gone, `a2 is told the session ended`, `a2's text does not reach a1`, `a1 still lists a2 after the restart`; `tui-actions` "reset:". No Private Note existed in the installed run: their removal is shown there by the dialog's text only | I,S | COVERED |

Result: commit ______ ; package sha256 ______ ; runs/logs ______ ; verdict ______ ; reviewer ______

## UAT-12 Unicode text, delivery status, live only

| # | Claim | Decisions | Evidence | On | Status |
|---|---|---|---|---|---|
| 1+ | Unicode display and message | - | `uat`: `a1 shows the non-ASCII text`, and the wide (Chinese) and combining characters; column widths only in `unicode` (the harness's terminal gives each character one cell) | I,S | COVERED |
| 2+ | Status distinguishes sent from authenticated delivered or failed | L22-09 | `uat`: `a1 shows it delivered`; a text whose frames are dropped: `a1 shows the cut text as delivery unknown`, `a1 never shows the cut text delivered`; no session: the text stays in the box and the status line says so; `tui-delivery` | I,D | COVERED |
| 3+ | Live only: restart shows no history | D04-A | `uat` no message text on disk; locked and unlocked screen shows none | I | COVERED |
| 4- | Terminal escapes and malicious names are inert | - | `tui-screens` "a peer's escape sequences are not sent"; `display-name`; `contacts` name cases | S | COVERED |
| 5- | ACK drop, spoof, duplicate, wrong session, route change; no false receipt | L22-09 | `tui-delivery` testTable, testEnd, testAckCodec. A route change ends the session, so it is the session-end case | S | COVERED |
| 6- | No durable message, session or offline spool | D04-A | `uat`: `has no message text or passphrase on disk (control found)` | I | COVERED |
| 7- | Pasted text never acts as keys | - | `uat`: `a1 receives nothing from the pasted line breaks`, `a1's panel is still open and unchanged after the paste`, `a2's field holds the text without line breaks` (each with its control); `composer` | I,D | COVERED |

Result: commit ______ ; package sha256 ______ ; runs/logs ______ ; verdict ______ ; reviewer ______

## UAT-13 Remote discovery after endpoint churn, project site unreachable

| # | Claim | Decisions | Evidence | On | Status |
|---|---|---|---|---|---|
| 1+ | Two remote peers find a card owner after churn; direct where feasible | MVP-S02, D22-10, D22-17 | `dht` churn: `u2 cannot reach u1's old address`, then connects (the test network has no project site) | I | COVERED |
| 2- | Stale route, hostile node, bad signature, expiry, cross-scope endpoint | - | `lookup-cache`, `dht-adversarial`, `dht-record` | S | COVERED |
| 3- | No global fingerprint directory; no metadata beyond the threat model | MVP-S11 | `dht`: no fingerprint or name of the pair in clear on the captured links (control: a plain string is found); `dht-record` "identity key not in the record" | I,S | COVERED |

Result: commit ______ ; package sha256 ______ ; runs/logs ______ ; verdict ______ ; reviewer ______

## UAT-14 LAN with WAN unavailable

| # | Claim | Decisions | Evidence | On | Status |
|---|---|---|---|---|---|
| 1+ | Temporary instance, explicit request, then pinned chat by Find Nearby | D22-23, D22-39, L22-05 | `lan`, with the DNS server stopped: a request from Find Nearby is refused while nearby requests are off, then accepted, pinned and used for a chat | I | COVERED |
| 2- | Spoofed or malformed DNS-SD, flood, TTL | - | `mdns` | S | COVERED |
| 3- | No stable identity advertised | D22-39 | `nearby` "no identity key in the announcement"; `mdns` "instance label is not the display name" | D,S | COVERED |
| 4- | LAN off sends no packets | - | `lan` opt-out, `journeys` J2 (controls) | I | COVERED |
| 5- | No auto-trust; wrong interface | - | `nearby` testSources, testRefusedWhenOff, testForeignSource. `nearby` testRequestAndAccept: a request is no contact. Scenario `nearby` (L22-17): announced on the consented network's link only, nothing on the other one or into a tunnel that takes the default route, where turning it on is refused (g); a request and an announcement from outside the subnet arrive and are ignored, the same from inside work (h) | S,I | COVERED |

Result: commit ______ ; package sha256 ______ ; runs/logs ______ ; verdict ______ ; reviewer ______

## UAT-15 Card rotate and revoke

| # | Claim | Decisions | Evidence | On | Status |
|---|---|---|---|---|---|
| 1+ | Accepted contacts continue with independent capabilities after New card | D22-29 | `contacts-manage` "New card" cases; `hardening-tcp` testNewCardKeepsContacts | S | COVERED |
| 2- | Old card cannot open a request; old slot fails freshness | D22-29 (accepted weak point: old copy while owner renews) | `contacts-manage` testCardLease; `knock` testRevokedCardRefused; `hardening-tcp` testNewCardKeepsContacts; `dht-record` testSlotLifetime (served until one second before its expiry, not taken at it, an older copy does not replace a newer one) | S | COVERED |
| 3- | Cached endpoint is not permanent authorization; bearer card disclosed publicly | D22-36 | `knock` testRevokedCardRefused; `hardening-tcp` testNewCardKeepsContacts (cached address); `contacts-manage` testShare "the screen says what the card shows and who can use it" | S | COVERED |

Result: commit ______ ; package sha256 ______ ; runs/logs ______ ; verdict ______ ; reviewer ______

## UAT-16 Routes and settings independently authorized; relay-only suppresses all else

| # | Claim | Decisions | Evidence | On | Status |
|---|---|---|---|---|---|
| 1+ | Relay-only reaches the contact through the relay | MVP-S07, MVP-S08 | `nat` (penumbra step), `uat-relay`: `a1 is connected through the relay`; capture: `the capture holds the relayed session on all four legs` | I | COVERED |
| 2- | No direct SYN, multicast or DNS in relay-only | - | `uat-relay`: `relay-only a1 dials no contact directly`, `sends no mDNS`, `asks no name` (each with a control) | I | COVERED |
| 3- | No listener in relay-only | - | `uat-relay`: `relay-only a1 has no listener` (control before) | I | COVERED |
| 4- | No DHT exposure in relay-only | D22-06 | `uat-relay`: `relay-only a1 dials no DHT node, also when asked for Internet discovery` (control: it dials one in direct mode); `reach-mode` | I,S | COVERED |
| 5- | Misconfigured endpoint, no silent fallback, no implicit enable from import | - | `reach-mode`, `relay-runtime`; import: `uat` Save only | S,I | COVERED |

Result: commit ______ ; package sha256 ______ ; runs/logs ______ ; verdict ______ ; reviewer ______

## UAT-17 Independent multi-node DHT

| # | Claim | Decisions | Evidence | On | Status |
|---|---|---|---|---|---|
| 1+ | Reachable ordinary node, node exchange, churn and rejoin, independent route | D22-06, D22-17 | `dht` (s1, s2, u1, u2); `manifest`: s2 is an ordinary findable client, u1 joins without s1, and joins again after a start with every node down (92 of 92 on c30ff5dd; this step found a product fault on 45542030, fixed) | I,S | COVERED |
| 2- | Forged referral, invalid Noise identity, Sybil, partitions, bounded storage | L22-01 | `dht-adversarial`, `dht-transport`, `node-exchange` | S | COVERED |
| 3- | No chat-peer PEX | - | `node-exchange` (DHT nodes only); PEX removed | S | COVERED |

Result: commit ______ ; package sha256 ______ ; runs/logs ______ ; verdict ______ ; reviewer ______

## UAT-18 Dandelion++ and publication fail-safes

| # | Claim | Decisions | Evidence | On | Status |
|---|---|---|---|---|---|
| 1+ | Stem over distinct networks; relay fallback or defer; cache and decoys | D22-07, D22-08, D22-09, L22-01, L22-03 | `dandelion` (two networks lost: deferred; successors always of different networks), `stem-check`, `lookup-decoys` (one real, two decoys), `lookup-cache` (kept for the record's lifetime, at most 3600 s), `live-relay` with RelayPublish (given to the relay once, at the last step); `dht`: `holds its card record back`, then publishes | S,I | COVERED |
| 2- | All one network, no relay, forged stem or record, disabled DHT, deadline | - | `dandelion`, `stem-check` | S | COVERED |
| 3- | No direct publication contrary to policy; captures and residual disclosures | L22-01, L22-03 | `dht` on 9cc0bceb: no record leaves the publisher while held back; afterwards it sends only the stem-length frame, and the plain store, one byte shorter, comes from another node. Residual: the stem successor sees the publisher's address; lookups and maintenance show it to the nodes asked; relays' fail-safe lookups are direct; message type is inferred from length; only the card record is covered | I | COVERED |

Result: commit ______ ; package sha256 ______ ; runs/logs ______ ; verdict ______ ; reviewer ______

## UAT-19 Two NATed clients through a common relay

| # | Claim | Decisions | Evidence | On | Status |
|---|---|---|---|---|---|
| 1+ | First-card request via relay, accepted, bidirectional chat; direct fallback when permitted | MVP-S07, D22-17 | `nat` pairUp b1-c1 and `fast` relay chat | I | COVERED |
| 2- | Restrictive NAT, no shared relay, malicious relay or identity, open-proxy attempt | - | `nat`: no shared relay, a relay that came back with another identity (control: its first key works), `r1 opened no connection since it started serving`; `relay-runtime`, `live-relay`. The lab NAT is a plain masquerade | I,S | COVERED |
| 3- | First-time relay-only; disconnect and restart | - | `relay-runtime`; `uat-relay` restart | S,I | COVERED |
| 4- | No plaintext or end-to-end key at the relay; no unauthorized direct fallback | - | `live-relay` pinned handshake; `uat-relay` direct counter and capture of the relay's link: `the relay capture does not hold a1's message text`, `... a2's message text`, `... the run's text marker` (control: `the search finds the plain string in the capture`). Does not show what the relay holds in memory; a1's display name is never sent there, so its absence proves nothing | S,I | COVERED |

Result: commit ______ ; package sha256 ______ ; runs/logs ______ ; verdict ______ ; reviewer ______

## UAT-20 Relay load and bounds

| # | Claim | Decisions | Evidence | On | Status |
|---|---|---|---|---|---|
| 1+ | Multiple clients behind one NAT, bounded use, padding, failover | D22-16, L22-04 | `nat`: two clients behind one NAT each chat through the relay, failover to the second relay; `live-relay` (limits, padding), `relay-runtime` | I,S | COVERED |
| 2- | Quota and padding exhaustion, replay, abusive IP, capacity timeout, stale park, key swap | - | `live-relay` quotas, expiry, newest park wins, testReplayedReserve, testCircuitsStayApart; `relay-runtime` wrong key | S | COVERED |
| 3- | No public DHT relay approved without the user | D22-05 | `relay-announce`, `relay-runtime` (a listed relay is not applied) | S | COVERED |

Result: commit ______ ; package sha256 ______ ; runs/logs ______ ; verdict ______ ; reviewer ______

## UAT-21 Bootstrap manifests

| # | Claim | Decisions | Evidence | On | Status |
|---|---|---|---|---|---|
| 1+ | Replace defaults; import a signed manifest; manual join; DNS TXT | MVP-S09, D22-17 (list ships empty), D22-21, D22-38 | `manifest`: a signed list imported, used, and used again after a restart; a node typed in, kept after a restart. DNS TXT: `dht`, `journeys` | I | COVERED |
| 2+ | Import a list in the installed client | D22-19 | `manifest`: preview (new signer, local address unticked) stores and dials nothing; Trust and Import; changed and wrongly signed lists refused, the unchanged one previews (control). Another signer's valid list is previewed as a new signer, not refused, by design | I | COVERED |
| 3- | Bad signer, key mismatch, expiry, version, rollback, tampered hints | D22-21 | `bootstrap-manifest`, `bootstrap-runtime` | S | COVERED |
| 4- | DNS failure with static peers; attacker-only seed; no automatic relay or contact trust | D22-18 superseded | `bootstrap-runtime` DNS cases, `dht-dns-bootstrap`; eclipse bound `dht-adversarial` | S | COVERED |

Result: commit ______ ; package sha256 ______ ; runs/logs ______ ; verdict ______ ; reviewer ______

## UAT-22 Join with project infrastructure blocked

| # | Claim | Decisions | Evidence | On | Status |
|---|---|---|---|---|---|
| 1+ | New clients join and chat using independent bootstrap and relay | MVP-S10, D22-43 (no public list) | `dht`, `nat`: all nodes are the lab's own | I | COVERED |
| 2+ | Key rotation is manual trust | D22-21 | `bootstrap-runtime` "a new key is a new signer"; `tui-bootstrap` testPreview | S | COVERED |
| 3- | All endpoints down or unknown signer gives a truthful unavailable | - | `manifest`: with every node stopped u1 says no other node is reached; it joins again once one is back; `privacy-dialog` "Joining", also while a node that never answered is dialled | I,S | COVERED |

Result: commit ______ ; package sha256 ______ ; runs/logs ______ ; verdict ______ ; reviewer ______

## UAT-23 Lock and exit

| # | Claim | Decisions | Evidence | On | Status |
|---|---|---|---|---|---|
| 1+ | Lock and exit stop networking and release sessions | - | `uat` lock steps; `lock-workflow` quit cases | I,S | COVERED |
| 2+ | Unlock resumes remembered preferences under consent | - | `uat`: `a1 announces again after the unlock`, on the same network; scenario `nearby` d: locked and unlocked on a network without consent it stays silent and says why (L22-17) | I | COVERED |
| 3- | Late callback; outgoing and pending requests closed | - | `lock-workflow` | S | COVERED |
| 4- | No secrets in logs or files; unlocked store does not auto-publish | - | `uat` disk search before the lock and while locked (control found), silence while locked; `runtime-log`, `lock-workflow` log lines | I,S | COVERED |
| 5- | Wrong passphrase keeps it locked | - | `uat`: `a1 stays locked` | I | COVERED |
| 6- | Core-dump policy; RAM and swap limits documented | - | `at-10` core limits and dumpability; USER-GUIDE section 11 | I | COVERED |

Result: commit ______ ; package sha256 ______ ; runs/logs ______ ; verdict ______ ; reviewer ______

## UAT-24 Migration of older stores

| # | Claim | Decisions | Evidence | On | Status |
|---|---|---|---|---|---|
| 1+ | Atomic migration keeping pins, verification, blocked rows; legacy ambiguous to candidate | D22-38 | `identity-store` version cases; `privacy-switches` migration | S | COVERED |
| 2- | Downgrade write, corrupt or truncated data, bad capability role, no widened exposure | - | `identity-store`, `bootstrap-runtime` "version 10 refused" | S | COVERED |
| 3- | Concurrent lock, disk full, crash during migration | - | `identity-store` testFailedWrite (disk full), testSaveInterrupted; `lock-workflow` testLockDuringSaves, testInterruptedMigration (a cut-off save and a leftover partial file: version 7 still opens, no byte changed). A migration is written by the ordinary save, which `uat-power` cuts on the installed app; no process is killed during a migration itself | S,I | COVERED |
| 4- | No plaintext, no auto-reset | - | `identity-store` "no plaintext secret on disk"; `uat` refused start | S,I | COVERED |

Result: commit ______ ; package sha256 ______ ; runs/logs ______ ; verdict ______ ; reviewer ______

## UAT-25 Sharing and forwarding cards

| # | Claim | Decisions | Evidence | On | Status |
|---|---|---|---|---|---|
| 1+ | Share own card; forward a third-party card; project contact optional | D22-36, D22-47, D22-35, L22-15 | Share own: `manual`/`uat`. Forwarding and a project contact: recorded limit (L22-15), no action in the app and none added by itself | I | COVERED |
| 2- | No secret or capability leakage, tampered referral or name refused | - | `contacts-manage` "no private key is in the link"; `contact-card` signature | D,S | COVERED |
| 3- | Verification not inherited; no global index | MVP-S11 | `contacts` stores unverified; no index exists | S | COVERED |

Result: commit ______ ; package sha256 ______ ; runs/logs ______ ; verdict ______ ; reviewer ______

## UAT-26 Bootstrap and relay roles deployable

| # | Claim | Decisions | Evidence | On | Status |
|---|---|---|---|---|---|
| 1+ | Independent deployment with separate keys, rotation, health, limits | MVP-S10 | `dht`/`nat` run both roles; `nat`: the relay runs from a file written by `config init`, refuses a key file others can read, a new key gives a new entry; `relay-runtime` testRelayKeyRotation; `live-relay` limits; rotation, limits and how to see that it works are documented (USER-GUIDE section 15). The product has no health command | I,S | COVERED |
| 2- | Wrong permissions or role refused; no shared secrets | - | `relay-runtime` key file mode, `options` role file | S | COVERED |
| 3- | Server capture or logs hold no contact registry or payload | L22-04 | `nat` (relay) and `dht` (two nodes) on 9cc0bceb: disk, journal and console hold no message text, fingerprint or display name (with controls). The relay keeps its key file and configuration; nodes keep identity store, configuration and an event log with redacted values. Residual: a running relay sees client addresses and timing; the search covers the written forms, not other encodings | I | COVERED |
| 4- | Compromised service key revoked locally | D22-21 | `tui-bootstrap` testRemoveRelay; `bootstrap-runtime` removing a signer | S | COVERED |
| 5+ | Operator runbooks | - | Reviewer | - | HUMAN |

Result: commit ______ ; package sha256 ______ ; runs/logs ______ ; verdict ______ ; reviewer ______

## UAT-27 Strict profile surface

| # | Claim | Decisions | Evidence | On | Status |
|---|---|---|---|---|---|
| 1+ | Four navigation sections and allowed workflows only | D22-23, D22-25, D22-47 | `mvp-scope` menus; `tui-screens` | S | COVERED |
| 2+ | Keyboard accessibility and useful errors | D22-11, D22-44, D22-45 | Agent run, then study with people | - | HUMAN |
| 3- | Excluded surfaces unreachable by TUI, CLI, config, headless, wire | S1, S2, D04-A | `mvp-scope`, `mvp-gate`, `tui-actions` file refusal; `at-10` CLI and headless | S,I | COVERED |
| 4- | No hidden production reference crypto | D06-C, L22-16 | Every package build reads the two strict executables it packages, before their symbols are removed: none of 14 reference modules and 187 test-oracle symbols is in them. Controls: the same search finds them in the test program and the library archive; prepared executables with one of each, without symbols or empty are refused. The ISA gate reads the strict build too | S,G | COVERED |

Result: commit ______ ; package sha256 ______ ; runs/logs ______ ; verdict ______ ; reviewer ______

## UAT-28 Restart both ends

| # | Claim | Decisions | Evidence | On | Status |
|---|---|---|---|---|---|
| 1+ | Fresh hybrid session and ratchet; contacts kept; no transcript | - | `uat`: restart both, `a2 is connected to a1`, disk search | I | COVERED |
| 2- | Old session replay or ACK; failed key confirmation | - | `knock` replay cases; `hardening-tcp`; `double-ratchet` testOldSessionReplay; `tui-delivery`; `tui-handshake-edge` | S | COVERED |
| 3- | Ratchet wrap and skip bounds | - | `double-ratchet` testSkipBound, testCounterEnd | S | COVERED |
| 4- | No conversation writes to disk; inspect wire and candidate | - | `uat` disk search and capture of a1's link (direct path: no text, no passphrase; control string found); `uat-relay` capture (relayed path). A capture shows that nothing is readable, it does not prove the encryption | I | COVERED |

Result: commit ______ ; package sha256 ______ ; runs/logs ______ ; verdict ______ ; reviewer ______

## UAT-29 Independent non-technical user

| # | Claim | Decisions | Evidence | On | Status |
|---|---|---|---|---|---|
| 1+ | Completes onboarding, add, accept, verify, chat, block, privacy, reconnect | D22-11, D22-44, D22-45 | Agent run (first release), 8+ people per round (full release) | - | HUMAN |
| 2- | Unavailable network, refused card, relay fallback, cancel without extra setup | - | Journey observation | - | HUMAN |

Result: commit ______ ; package sha256 ______ ; runs/logs ______ ; verdict ______ ; reviewer ______

## UAT-30 Exact candidate, reproducible, signed

| # | Claim | Decisions | Evidence | On | Status |
|---|---|---|---|---|---|
| 1+ | Reproducible build and clean install | MVP-BUILD-01 | `./uv dist reproducible`; `net-smoke`/`at-10` install | G,I | COVERED |
| 2+ | Signed manifests; owner release signature | D22-46 | Owner signs; not the lead | - | HUMAN |
| 3- | Stale, forged or foreign evidence, wrong digest, dependency drift refused | - | Go tests of `tools/pkg/dist`, `recovery_test`, `cmd_candidate_test` | G | COVERED |
| 4- | Oracle crash counted as rejection | - | `./uv check oracle-assurance` controls | G | COVERED |
| 5- | Missing reviewer is NO-GO | D22-48 (release may go without reviews, with the notice) | `review-mark` | S | NOT APPLICABLE |
| 6+ | Independent review | D22-48 | Outside reviewer | - | HUMAN |

Result: commit ______ ; package sha256 ______ ; runs/logs ______ ; verdict ______ ; reviewer ______

## UAT-31 Every build writes dist/

| # | Claim | Decisions | Evidence | On | Status |
|---|---|---|---|---|---|
| 1+ | Manifest, sums, packages for the matrix; installed test uses those bytes | MVP-BUILD-01 | `./uv check dist`; testnet `installed the verified package` | G,I | COVERED |
| 2- | Missing target, partial, stale or wrong artifact refused | - | `tools/pkg/dist` TestValidateStage, TestFinalizeAndVerify, TestQuarantine, TestOpenVerifiedRefuses | G | COVERED |

Result: commit ______ ; package sha256 ______ ; runs/logs ______ ; verdict ______ ; reviewer ______

## UAT-32 Reproducible candidate with SBOM, install, update, uninstall

| # | Claim | Decisions | Evidence | On | Status |
|---|---|---|---|---|---|
| 1+ | Two clean builds identical; SBOM, NOTICE | MVP-BUILD-01 | `./uv dist reproducible`; `TestPackageSBOM`, `TestNotices` | G | COVERED |
| 2+ | Documented install, update, uninstall work | - | `manual`: install; the program folder deleted and unpacked again; the program started from a second folder with the same data, and the saved copy put back (USER-GUIDE sections 2 and 14). The same version each time: no second version exists | I | COVERED |
| 3- | Dirty or altered source, invalid manifest, unsigned: no publish | D22-46 | `TestCandidateCommandsRefuseADirtyTree`, `TestBlockedReleaseAndTests` | G | COVERED |

Result: commit ______ ; package sha256 ______ ; runs/logs ______ ; verdict ______ ; reviewer ______

## UAT-33 A new supported target becomes mandatory

| # | Claim | Decisions | Evidence | On | Status |
|---|---|---|---|---|---|
| 1+ | Registry fixture with a new target: build requires its package | MVP-BUILD-01 | `TestAddedTargetIsRequired`: a second required target without its package fails the build's final step; `TestRegistryRejects`, `TestValidateStage` | G | COVERED |
| 2- | No silent omission, demotion, research bundle counted, host bypass, concurrent collision | - | `TestStagesOfTwoRunsDoNotMix`, `TestConcurrentFinalize`, other `tools/pkg/dist` tests; the per-checkout lock of `./uv` | G | COVERED |

Result: commit ______ ; package sha256 ______ ; runs/logs ______ ; verdict ______ ; reviewer ______

## REV-D1 The terminal UX contract (REVIEW-2026-12-18-v0.7.0.md sections 3 and 4)

Added 2026-12-24: these points were binding and not among the claims above, so an app that missed about 20 of them read
as covered. Audited point by point on 861a4c1c by reading the code; the gaps were closed in parts 1 to 4 (suites
`ux-contract`, `two-sided-accept`, `ascii-first-start`). Evidence names a suite module under `test/Test/` and its case, a
test-network scenario, or a Go test. A plain source path means the point was checked by reading.

### Section 3: preserve, menus, modals

| Point | Claim | Evidence | Status |
|---|---|---|---|
| P1 | two-pane layout and proportions | TUI/Render testCalcLayoutHistoricalPaneProportion | COVERED |
| P2 | terminal-native borders/theme | TUI/Screens testMainScreen | COVERED |
| P3 | top-right clickable menus | TUI/Contacts testMenuMouse | COVERED |
| P4 | sidebar buttons New/Rename/Browse/Verify | TUI/UxContract testNewButton; `tui-sim-contacts` testContactToolbar* | COVERED |
| P5 | session selection | TUI/Sim/Contacts, TUI/Composer | COVERED |
| P6 | bordered modals with close controls | TUI/Screens testDialogs; Sim/Dialogs TopXCloses | COVERED |
| P7 | scrollable Help/About | TUI/Screens testDialogs; Sim/Dialogs scrollbar | COVERED |
| P8 | composer and formatting toolbar | TUI/Sim/Chat testRichToolbar* | COVERED |
| P9 | Toggle Key Info | `ux-contract` testMyIdentity (Toggle Key Info shows and hides) | COVERED |
| P10 | full keyboard operation | `ux-contract` testToolbarKeys | COVERED |
| P11 | full mouse operation: emoji picker | `ux-contract` testEmojiMouse | COVERED |
| P12 | full mouse operation: QR and text views | `ux-contract` testFullViewMouse | COVERED |
| P13 | no new GUI framework or navigation redesign | No new framework or navigation: review of the source tree (TUI/*) | COVERED |
| P14 | one authorization state machine for menu/button/shortcut/import/request | TUI/EntryPoints (19 actions from a dialog opened before a lock, removal or block); `contacts`, `nearby`, `lock-workflow` | COVERED |
| P15 | request, acceptance, verification, connectivity are separate | TUI/ContactsManage testPendingLimits, testVerify | COVERED |
| P16 | cards bind keys, not names | TUI/Contacts testClaimedName; Identity/Card | COVERED |
| H1 | F1 Help: Getting Started | `ux-contract` testHelpMenu | COVERED |
| H2 | Keyboard and Mouse Controls | `ux-contract` testHelpMenu | COVERED |
| H3 | Troubleshooting | `ux-contract` testHelpMenu | COVERED |
| H4 | About | App/MVPScope testHelpAndAboutClaims | COVERED |
| H5 | claims limited to strict | `mvp-scope` testHelpAndAboutClaims; `ux-contract` testNoWeakeningAdvice | COVERED |
| R1 | F2 General Settings | TUI/Sim/Menu testMenuPrefsSettings | COVERED |
| R2 | Privacy and Connectivity | TUI/Privacy | COVERED |
| R3 | Bootstrap Peers and Relays | TUI/Bootstrap | COVERED |
| R4 | Advanced Diagnostics | TUI/Privacy testDiagnostics | COVERED |
| R5 | no bridge, storage, plugin items | App/MVPScope testSettingsTabs, testBridgeRefused | COVERED |
| I1 | F3 My Identity | `ux-contract` testIdentityMenu, testMyIdentity | COVERED |
| I2 | Edit Display Name | `ux-contract` testIdentityMenu | COVERED |
| I3 | Share My Contact | TUI/ContactsManage testMenus | COVERED |
| I4 | Toggle Key Info | `ux-contract` testMyIdentity | COVERED |
| I5 | Lock | App/LockWorkflow | COVERED |
| I6 | Reset Identity, separate and destructive | VM cmd_testnet_uat_reset.go | COVERED |
| I7 | no private Import/Export | App/MVPScope testIdentityExportRefused | COVERED |
| I8 | signed card replaces Create Invitation | TUI/ContactsManage testMenus | COVERED |
| C1 | F4 new menu, collision check | TUI/Contacts testMenu | COVERED |
| C2 | Add Contact, Find Nearby, Manage, Blocked | TUI/Types menuRowLabels check | COVERED |
| C3 | Contact Requests with a count | TUI/Types menuRowLabels check | COVERED |
| M1 | F5 alias of Privacy | VM testnet OpenPrivacy (F5) | COVERED |
| M2 | Q Quit | Ctrl+Q and a click on Quit; the letter Q types text. `tui-types` testMenuQuitUnderline; `ux-contract` testQuitKeyEverywhere | COVERED |
| M3 | Quit confirms when draft or live conversation would be lost | `ux-contract` testDraftAsks, testOtherDraftAsks, testLiveAsks, testNotesAsk, testEnterStays | COVERED |
| S1 | New/Ctrl+N: accepted contacts + Add Contact | TUI/Contacts testPendingNotOffered | COVERED |
| S2 | no host/card/listen choice | App/MVPScope testNewConnDialog | COVERED |
| S3 | Browse opens Find Nearby with opt-in | TUI/Sim/Contacts BrowseClick; TUI/Nearby testScreen | COVERED |
| S4 | Rename is a local alias only | TUI/ContactsManage testRename | COVERED |
| S5 | Verify selected contact or explain | TUI/Contacts testVerifyNothing, testVerifyPending | COVERED |
| Mo1 | modals: existing component, focus, action row | TUI/Contacts testLettersDoNothing | COVERED |
| F0 | First Run / Unlock as modal | Accepted as console prompts (L22-20); `identity-startup` | COVERED |
| F1 | display name | App/DisplayName | COVERED |
| F2 | passphrase + confirmation (REV-D2, D22-42) | App/IdentityStartup testChooseNewPassphrase, testPassphrasePolicy | COVERED |
| F3 | says no account | `ux-contract` testDurableText | COVERED |
| F4 | durable identity/contacts vs live-only messages | `ux-contract` testDurableText | COVERED |
| F5 | irrecoverability | App/IdentityStartup testPassphraseGuidance | COVERED |
| F6 | never reset automatically | App/IdentityStartup testWrongPassphrase(Retry) | COVERED |
| N1 | pick accepted contact or Add Contact | TUI/Contacts testPendingNotOffered | COVERED |
| N2 | availability separate from verification | TUI/UxContract testConversationFacts | COVERED |
| N3 | no group, bridge, unauthenticated Listen | App/MVPScope | COVERED |
| A1 | paste signed link / public QR file | TUI/Contacts testImportStoresNothing | COVERED |
| A2 | validate format, signature, expiry, identity | testDatedCards, testBlockedRefused; Identity/Card | COVERED |
| A3 | untrusted name, full fingerprint, route readiness | testClaimedName, testLocalTicks | COVERED |
| A4 | Send Request; import never accepts | testNoConnectionBeforeSend | COVERED |
| Sh1 | signed link, full QR of same card | TUI/ShareViews testSameBytes | COVERED |
| Sh2 | Copy Link, Show QR, Save public card | TUI/ShareViews testLinks, testSave | COVERED |
| Sh3 | refresh | TUI/ShareViews testNewCard | COVERED |
| Sh4 | stop accepting new requests | TUI/UxContract testTakeRequests | COVERED |
| Sh5 | no private keys or pair credentials | TUI/ShareViews; Identity/Card | COVERED |
| FN1 | minimal candidates (D22-39) | TUI/Nearby testScreen | COVERED |
| FN2 | refresh, stop, Send Request | TUI/Nearby testScreen | COVERED |
| FN3 | off: explain LAN scope, ask opt-in | TUI/Nearby testScreen | COVERED |
| FN4 | "no candidates" differs from "off" | TUI/Nearby testScreen | COVERED |
| FN5 | no trust from service name or IP | TUI/Nearby testForeignSource | COVERED |
| CR1 | incoming and outgoing lists | TUI/Contacts testOutgoingCancel; VM contacts | COVERED |
| CR2 | empty state, Close, no stray field | testEmptyRequests | COVERED |
| CR3 | Accept/Decline/Block; cancel outgoing | testDetailsSurviveReorder, testOutgoingCancel | COVERED |
| CR4 | claimed name marked untrusted | Cards: testClaimedName. Incoming requests: `contacts` testClaimRows, `hardening-tcp` testCardRequestName (L22-22, after usability session 1) | COVERED |
| CR5 | progress until reciprocal credentials complete | `two-sided-accept` testAcceptWaits, testRepairedByNewSession (L22-21) | COVERED |
| CR6 | never a one-sided chat | `two-sided-accept` testAcceptWaits; `composer` testPending; `uat-relay` step pairThroughCut (to be run) | COVERED |
| MC1 | alias, accepted/verified/availability | TUI/ContactsManage | COVERED |
| MC2 | Open Chat, Rename, Verify, Remove, Block | testRename, testVerify, testRemove, testBlock | COVERED |
| MC3 | unblock restores nothing | testUnblock | COVERED |
| V1 | selected accepted pinned identity, fingerprint and value | testVerify | COVERED |
| V2 | out-of-band, explicit Mark Verified | testVerify, testVerifyStale | COVERED |
| V3 | mismatch fails closed; import never verifies | testVerify | COVERED |
| Pr1 | independent Nearby and Internet opt-ins, request scope, relay-only | TUI/Privacy testActions | COVERED |
| Pr2 | initially off | TUI/Privacy testStates | COVERED |
| Pr3 | Enabled vs Joining/Joined/Unavailable vs route | TUI/Privacy testStates, testDialog | COVERED |
| Pr4 | no legacy stops, no automatic acceptance | TUI/Privacy testDialog | COVERED |
| B1 | replaceable defaults | Ships empty (D22-17, D22-43); `tui-bootstrap` testEmpty | NOT APPLICABLE |
| B2 | manual peers, signed invitation preview | testByHand, testPreview | COVERED |
| B3 | readiness | TUI/UxContract testBootstrapState; "Joined": test network `manifest`, `uat` | COVERED |
| B4 | never auto-enables, authorizes a relay, trusts a contact | testPreview, testOfflineImport, testOffer | COVERED |
| D1 | readiness, authorized route | TUI/Privacy testDiagnostics | COVERED |
| D2 | sanitized errors | TUI/Privacy testStates | COVERED |
| D3 | Retry/Help | `ux-contract` testDiagnosticsRetry | COVERED |
| D4 | no keys, capabilities, topology in copied logs | TUI/Privacy testDiagnostics; App/RuntimeLog | COVERED |
| IC1 | refuse; inspect candidate separately; no inherited verification | TUI/IdentityWarning testWarningDialog, testOnlyBadRoute | COVERED |
| L1 | Lock stops network and session workers, clears state | App/LockWorkflow; VM uat lock | COVERED |
| Rs1 | Reset needs re-authentication | VM cmd_testnet_uat_reset.go | COVERED |
| Rs2 | irreversible confirmation | VM cmd_testnet_uat_reset.go | COVERED |
| X1 | Exit warns live messages are not saved | `ux-contract` testDraftAsks (says that live messages are not saved) | COVERED |

### Section 3: status to accessibility; section 4: REV-01 to REV-12

| Point | Claim | Evidence | Status |
|---|---|---|---|
| S1 | human-readable status bar | TUI/Screens testStatusBar | COVERED |
| S2 | click-through to diagnostics | Status bar, Privacy panel, Network Diagnostics: accepted (L22-20); `privacy-dialog` testDiagnostics | COVERED |
| S3 | EPHEMERAL replaced by stored / not saved | TUI/Render testStatusBarConnTag* | COVERED |
| S4 | separate dimensions (locked, relationship, preference vs joined, route, session) | LockWorkflow testLockReachable; privacy-dialog | COVERED |
| S5 | lock icon never means verified | `ux-contract` testLockGlyph | COVERED |
| S6 | delivery only from evidence | TUI/Delivery | COVERED |
| S7 | incoming requests never steal draft focus | Draft testInboundStays | COVERED |
| S8 | guidance never suggests weakening privacy | `ux-contract` testNoWeakeningAdvice | COVERED |
| S8b | "set CARD (F5) to use it" on Share | Take requests changes the setting on the same screen: TUI/UxContract testTakeRequests | COVERED |
| F1 | name, passphrase, everything off, offline valid, unlock failure locked | journeys J1; uat wrong passphrase; IdentityStartup | COVERED |
| F2 | nearby: opt in, find, request, accept/decline/block, credentials, verify | uat Find Nearby steps; TUI/Nearby testRequestAndAccept | COVERED |
| F3 | remote via card: auto direct/relay, pending kept, Retry, no widening | card-reach, relay-runtime, uat-relay | COVERED |
| F3b | Help when no route | `ux-contract` testHelpMenu (Troubleshooting) | COVERED |
| F4 | block, pin, scope, credentials, generation before connect; mismatch refuses | identity-warning (testBlockedNeverDialled, testBlockDuringDial) | COVERED |
| F5 | signed invitation separate, signer trust explicit, project-less | manifest scenario | COVERED |
| F6 | distinct remove/block/lock/exit, local only, no deletion promise | contacts-manage; uat | COVERED |
| F7a | operator docs, safe-off config | options | COVERED |
| F7b | atomic migration keeps pins/blocks; no downgrade writes | LockWorkflow testInterruptedMigration; BootstrapStore "version 10 refused" | COVERED |
| F7c | legacy privacy narrowed with re-consent | Switches testMigration | COVERED |
| A1 | two panes on wide | testCalcLayout* | COVERED |
| A2 | 80x24: collapse key info first, complete labels | `tui-screens` testMainScreen (whole, or a pointer to My Identity) | COVERED |
| A3 | bounded modals | contacts-manage testScreensFit; share-views testSizes | COVERED |
| A4a | below 80x24 adaptive single pane | Warning below 80x24 (D22-02) | NOT APPLICABLE |
| A4b | resize message with Quit/Help | `ux-contract` testSmallWarning, testSmallQuestion, testSmallHelp | COVERED |
| A5a | resize keeps draft/selection | `ux-contract` testResizeKeepsDraft | COVERED |
| A5b | resize keeps scroll | ChatWrap "after a resize the same entry" | COVERED |
| A6a | ASCII fallback | `ascii-first-start` testEveryScreen (L22-19) | COVERED |
| A6b | no colour-only state / monochrome | `ux-contract` testSelectionWithoutColour; `ascii-first-start` testEveryScreen | COVERED |
| A7a | mouse for every keyboard control | `ux-contract` testFullViewMouse, testEmojiMouse | COVERED |
| A7b | keyboard for every mouse control | `ux-contract` testToolbarKeys | COVERED |
| A8 | modals trap focus, restore selection/draft | testLettersDoNothing, testPromptsStayHome | COVERED |
| A9 | Tab/arrows, Enter, Esc, F1 | Input/Sim suites | COVERED |
| A10 | Ctrl+Q and Ctrl+L | `ux-contract` testQuitKeyEverywhere, testLockKeyEverywhere | COVERED |
| A11 | long values via copy/export of public data, never titles | contacts testTitles, testOwnFingerprint | COVERED |
| A12 | paste of full card across chunks | testPaste, testPasteFields; uat paste | COVERED |
| A13 | untrusted markup sanitized | testHostile, testControls | COVERED |
| A14 | no automatic clipboard writes | share-views "nothing is sent before the press" | COVERED |
| REV-01 | menu, CLI, config, headless, wire: no auto accept | reach-mode, mvp-scope, testMigration | COVERED |
| REV-02a | private export/import unreachable | testIdentityExportRefused, testKeysDialogActions | COVERED |
| REV-02b | public card/verification only, no secret in files/capture | share-views; uat disk search; testRuntimeLogHasNoSecrets | COVERED |
| REV-03a | bridge, persistence, plugins, groups, rendezvous unavailable | MVPScope testBridgeRefused etc | COVERED |
| REV-03b | Help accurate | `ux-contract` testHelpMenu; `mvp-scope` testHelpAndAboutClaims | COVERED |
| REV-04a | asks a name | testFirstStartAndRestart | COVERED |
| REV-04b | scoped consent at first run | `ascii-first-start` testQuestion, testAnswers (L22-18) | COVERED |
| REV-04c | no network before opt-in | journeys J1 | COVERED |
| REV-04d | actionable empty screens | testNoSession, testEmptyRequests | COVERED |
| REV-05a | full QR renders, round-trips | share-views picture decodes | COVERED |
| REV-05b | bounded long paste | testPaste | COVERED |
| REV-05c | imported pending card starts a request | uat "a2 sends the request" | COVERED |
| REV-05d | zero-fixed-address owner via DHT/relay | card-reach, relay-runtime | COVERED |
| REV-06 | accept/decline/block vs verify; mutual; reciprocal; no stale callback | uat; testCancelAfterAccept; lock-workflow late callback | COVERED |
| REV-07 | enabled/joined/route; no project infra; LAN w/o WAN; relay-only no direct | privacy-dialog testStates; lan; dht; uat-relay | COVERED |
| REV-08 | policy, wrong unlock, corruption, lock, no history writes, T15 recorded | IdentityStartup; Identity/Store testTamper; uat | COVERED |
| REV-09a | layout preserved, 80x24-wide | `tui-render` testCalcLayoutHistoricalPaneProportion; `tui-screens` | COVERED |
| REV-09b | small fallback | `ux-contract` testSmallWarning | COVERED |
| REV-09c | full QR and labels | `share-views` (size rule D22-02); `tui-screens` testMainScreen | COVERED |
| REV-09d | both input modes | `ux-contract` testToolbarKeys, testFullViewMouse, testEmojiMouse | COVERED |
| REV-09e | modal focus, no click-through | testMouseOnRequests, contacts testMouse | COVERED |
| REV-09f | draft on resize | `ux-contract` testResizeKeepsDraft | COVERED |
| REV-09g | monochrome | `ux-contract` testSelectionWithoutColour | COVERED |
| REV-09h | no escape injection | testHostile | COVERED |
| REV-10a | send/ACK/error/offline | TUI/Delivery; uat delivery | COVERED |
| REV-10b | quit | `ux-contract` testDraftAsks, testLiveAsks, testNotesAsk | COVERED |
| REV-10c | no history restore / mislabelling; notes session only | uat unlocked/reset shows no earlier message | COVERED |
| REV-11a | dist matrix, missing/stale fails | TestAddedTargetIsRequired, TestOpenVerifiedRefuses | COVERED |
| REV-11b | archive/hash/run provenance | TestManifestDigest, TestInspectPackage | COVERED |
| REV-11c | launcher paths/symlinks (REV-D4) | at-10 launcher-through-link step | COVERED |
| REV-11d | qualified distro/ISA | `./uv vm distro` on Debian 13, 6 of 6 steps on 0a853317; `./uv check isa-baseline` | COVERED |
| REV-12a | two clean reproducible builds | ./uv dist reproducible | COVERED |
| REV-12b | exact artifact/source/SBOM | TestPackageSBOM, TestCandidateCommandsRefuseADirtyTree | COVERED |
| REV-12c | signature | Owner: signing | HUMAN |
| REV-12d | no premature publication | TestBlockedReleaseAndTests | COVERED |
| REV-12e | independent reviewers | D22-48: released with the mark "not independently verified" | NOT APPLICABLE |
| REV-12f | owner decision | Owner | HUMAN |
| Usability study | Usability study | Agent run (D22-44) and, before a full release, people (D22-11) | HUMAN |

## AT-01 to AT-16

The coverage matrix of MVP-09-ACCEPTANCE-REGISTER.md still holds; this table says which claims decide each gate.

| Gate | Decided by |
|---|---|
| AT-01 | UAT-30, 31, 32; `mvp-gate`, VM verdict Go tests |
| AT-02 | `./uv test`, `verify`, `oracle-assurance` (not UAT); UAT-30 |
| AT-03 | UAT-03, 05, 11; `manual`, `uat` |
| AT-04 | UAT-12, 28; `double-ratchet`, `ratchet-start` (memory pressure: no case) |
| AT-05 | UAT-02, 14; `lan`, `journeys` J2 (eviction of a silent peer: see report) |
| AT-06 | UAT-03, 06; `manual` (typed address removed, D22-24) |
| AT-07 | NOT APPLICABLE for the private service (S2); relay half is UAT-19, 16: `nat`, `uat-relay` |
| AT-08 | UAT-01, 24; `uat` restart and refused start; concurrent process and symlink cases MISSING |
| AT-09 | UAT-12 |
| AT-10 | UAT-27; `at-10` |
| AT-11 | UAT-30, 32 |
| AT-12 | HUMAN; D22-48 allows release without it, with the notice |
| AT-13 | UAT-13, 17, 18, 21; `dht` |
| AT-14 | NOT APPLICABLE (S1: groups after the MVP) |
| AT-15 | UAT-27; `./uv check` provenance, SBOM; reviewer sign-off HUMAN |
| AT-16 | UAT-29; `journeys`, `uat` (private-only journeys NOT APPLICABLE, S2) |

Result: commit ______ ; package sha256 ______ ; verdict ______
