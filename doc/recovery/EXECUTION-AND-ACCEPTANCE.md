# Owner-approved work orders and release acceptance

> **Owner amendment 2026-12-18 — MVP-S01–S12 and MVP-BUILD-01:** The first production MVP is Linux x86-64 terminal, live one-to-one text, locally generated identity, accepted/pinned contacts with separate optional independent verification, unified signed card/QR/link and explicit requests, reciprocal discovery, opt-in LAN/DHT, automatic permitted direct/relay, simple settings, replaceable signed bootstrap and no central registry. Normal product builds must generate validated distributables for every supported target in repository-root `dist/`, without automatically publishing. The later decisions supersede conflicting earlier first-MVP UX/authorization instructions; D06-C, prior technical/assurance rules, deferred scope and all original charter goals remain.  [Binding execution plan](FINISH-PRODUCTION-MVP.md). Existing technical/historical content below is retained; it is not evidence of new implementation.

All work OPEN unless exact candidate evidence recorded. Read `../SECURE-MVP.md`, OWNER-DECISIONS.md, USABLE-MVP.md, NETWORK-AND-GROUP.md, CRYPTO-EXTRACTION.md, POST-MVP.md. Decisions D01–D11 approved; technical T01–T08 remain open. Owners below are roles, not staffing commitments. Design/research/test drafting parallel; implementation and acceptance follow dependency gates. No unapproved scope cuts.

| ID | Owner role | Dependencies (acceptance) | Deliverables / exit evidence |
|---|---|---|---|
| MVP-00 | product/security | D01–D11 | scope, threat model, exclusions, traceable attack/risk ledger, evidence register, technical decision records |
| MVP-01a | Go/infra | none | actual Go 1.26, pinned seed and clean guest; pass/fail/missing/stale/malformed/timeout/pipeline/lock/setup cases, logs, build timing |
| MVP-01b | Go/infra | 01a | run token, exact source/tool/image/cache binding, serial/file conflict blocks, tracked-only snapshot, isolated clean CI, reproducibility and fault injection |
| MVP-CR-01 | formal/infra | 01a | F*/Coq/KaRaMeL stable pinned full clean proof run; M36A, M37 and assumptions |
| MVP-02 | protocol/crypto | 00,01a; T01 | exact wire/identity/spec mapping and secret call graph, independent design review, no provider exception beyond D06-C |
| MVP-CR-02 | formal/crypto/C | CR-01; 02 interfaces | twelve five-stage extraction chains, early batches and specialist review; M36B.0–12 |
| MVP-CR-03 | crypto/QA | CR-02 per primitive | KAT/differential, CT/bounds/FFI review, oracle separation, fatal drift, provenance |
| MVP-CR-04 | storage/network/crypto | 02; T02/03/06 | additional in-scope primitive and composition inventory, review and proof-to-runtime chain |
| MVP-03 | Haskell/release | 00,01a | strict profile allowlist including DHT/group/private services only once safe; exclude PEX, offline mailbox, bridges, unsupported storage/plugins; no unauthorized disk writes |
| MVP-04 | protocol/Haskell | 02 | typed authenticated identity dispatch, full OOB pins, bounded parser, transcript/roles/version, key confirmation, no downgrade |
| MVP-05 | crypto/FFI | 02,CR-02/03/04 | D06-C: the own extraction chains (AES-256-GCM, SHA-256; VRF unreachable, T14; identity store per T15), the portable HACL* rows and the mlkem-native ML-KEM-768 row (T13) with independent oracles; all 12 own chains after MVP (backfill); actual safe native handles and CryptoGen wrappers; zero reachable reference/fallback; release evidence |
| MVP-06 | crypto/runtime | 04,05 | ratchet skip/replay/counter/atomic state, RNG fail-closed, memory lifecycle, concurrency, fresh session, no session persistence |
| MVP-ID-01 | Haskell/TUI | 00,04 interface | canonical identity/pin/contact UX, startup order, discovery isolation, change/delete/reset |
| MVP-ID-02 | storage/crypto | ID-01,05; T02 | authenticated durable identity/contact envelope, strong key source, bounded/atomic restrictive writes, unlock/restart/crash/reset evidence, no history/ratchet/export |
| MVP-NET-01 | networking | 00,01a,04 interface | RFC-compliant LAN discovery, scoped consent, bounded cache, independent interoperability/negative tests |
| MVP-NET-02 | network/security/ops | 00,01a; T04 | actual two-NAT feasibility; direct/live relay design, no central dependency, owner transport decision |
| MVP-NET-DHT | networking/crypto | 04,05,NET-02; T03 | DHT-NET:M24.4/M40 closure, peer-operated network, ownership, routing, bootstrap, privacy, adversarial tests and independent review |
| MVP-NET-03 | networking/ops | NET-02,04,05; T06 | MVP: live relay (T04). After the MVP (S2): private/self-hostable and project-opt-in compatible rendezvous service, no old offline mailbox, operator docs, project-independent operation |
| MVP-GRP-01 | protocol/formal | 02,04 interface; T05 | independent review of membership/epoch authorization and SenderKeys composition, normative state machine, tests and threat assumptions |
| MVP-GRP-02 (after the MVP, S1) | Haskell/crypto | GRP-01,05,06,ID-01 | authorized live groups, key distribution/rekey/removal, fail-closed roster, bounded state, no persistent messages/keys |
| MVP-07 | app/TUI/QA | 03,04,06,ID-01/02,NET-01/02/03 (relay)/DHT | complete installed-client user journeys, connection/discovery/privacy/delivery states (group journeys after the MVP, S1), safe errors, resource caps |
| MVP-08 | formal | 01a,04 interface | Lean supplementary auth/ratchet, then DHT/roster/storage models; clean pinned checks and conformance mapping if claimed; not a new mandatory MVP gate |
| MVP-09 | QA/security | 03–07,all ID/NET/GRP/CR | exact installed clients/services adversarial integration AT-01–16; no skips; evidence |
| MVP-10 | release/ops | 01b,09 | two independent clean builds, signed digest/SBOM/NOTICE, install/update/rollback/uninstall and server/operator docs, support and vulnerability process |
| MVP-11 | independent reviewers/owner | starts 02/GRP-01/NET-02/ID-02, final 09/10 | proof + protocol/implementation/service/operations/build audit, no applicable critical/high open; retest, T08 authorization |

Interfaces and oracle-only research integration can precede MVP-05, but not production activation. CR-01/02 hard primitive work starts early; 01b and QA design parallel. DHT and group design begin as soon as authenticated dispatch/identity contracts defined; no duplicate patch of unsafe reference crypto for production. Review individual proof batches and protocol designs early. No release until all required work converges. Lean D09-A stays complementary; all in-scope F*/Coq obligations and actual runtime evidence remain mandatory.

## Binding added production work orders
Use UVS-00–11 and UVS-BUILD-01 from FINISH-PRODUCTION-MVP.md §10/15 as required child orders of the existing work packages; no existing applicable work or gate waived. Acceptance AT-03 concerns accepted/pinned authenticated peers (independent verification tested separately). Candidate/pending/blocked must fail. AT-05/06/07/08/09/10/11/13/15/16 extend to the unified workflow and dist/ output. UAT-01–33 are mandatory additional minimums for R3; AT-14 and private/project rendezvous portions remain R3.1. UVS-BUILD-01 must pass before installed QA and release; exact artifacts from dist/ are the smoke/acceptance artifacts. All new work is OPEN, not evidence.

## Acceptance matrix — minimum, all required unless explicitly noted

| Gate | Positive | Negative / fault | Work |
|---|---|---|---|
| AT-01 | exact clean VM command passes | failure, missing/bad/oversize/duplicate/stale/foreign verdict, copy/mount failure, timeout, conflicting serial, lock, interrupted promotion | 01a/b |
| AT-02 | approved native trace, vectors and the D06-C proof chains (own chains; HACL* rows with oracle and T10 entry) | bad lengths/signature, low-order/all-zero DH, AEAD failure, RNG fault, link probe/reference reachability, FFI bounds, missing proof/reviewer | CR-01–04,02,05 |
| AT-03 | both intended verified peers communicate | wrong pin/unknown peer, substitution/MITM, replay, downgrade, malformed/coalesced frames, incorrect key confirmation | 04,06 |
| AT-04 | out-of-order ratchet/reconnect | duplicate/expired skip, replay across sessions, failed AEAD no commit, wrap, race/network cut, memory pressure | 06 |
| AT-05 | two real installed LAN clients discover/verify/chat | malformed/spoofed packets, duplicates, floods, invalid port/interface, disabled discovery, expiry, no unsolicited dial/trust | NET-01,04,07 |
| AT-06 | manual/direct endpoint with discovery/services absent | spoof/DNS/endpoint change/private address outside scope; pin unchanged | NET-02,04,07 |
| AT-07 | two independent NATed clients found by DHT or manual invitation, direct/relay fallback, reconnect (the private-service-only journey after the MVP, S2) | wrong/expired/revoked invite, impersonation, enumeration, tamper, quotas/open proxy, service outage, plaintext/bypass | NET-02/03,04,06 |
| AT-08 | process restart retains identity/contacts, fresh session | wrong unlock, truncated/tampered/oversized store, nonce reuse, disk full/crash, concurrent process, symlink/permissions, old snapshot, explicit reset | ID-01/02,06 |
| AT-09 | Unicode bidirectional live chat and truthful delivery | terminal injection, queue/frame caps, idle, ACK drop/duplicate, offline, no history/session persistence | 06,07 |
| AT-10 | strict installed profile | excluded CLI/config/wire/plugins/old mailbox/bridges/history/export, and for the MVP groups and rendezvous (S1, S2), not reachable; logs/swap/core risks documented; no unauthorized disk writes | 03,07 |
| AT-11 | two independent clean builds and signed manifest/SBOM/NOTICE, clean install/service deployment | wrong hash, missing gate/SBOM, invalid signature, unapproved release, missing operator guide, dirty source, signing key in guest | 01b,10 |
| AT-12 | independent reviewer closure and owner exact digest acceptance | any applicable critical/high open, missing review or scope reduction => BLOCKED | 11 |
| AT-13 | independent peer-operated multi-node DHT with project/private service disabled, churn/rejoin and real cross-network chat | forged NodeId/Store/referral, replay/expiry, poisoning, bootstrap/Sybil/eclipse/flood stress, bounded state, wrong scope, opt-out | NET-DHT,04,05,07 |
| AT-14 (after the MVP, S1) | >=3 installed verified group clients, invitation, delivery, roster change, rekey, removal/leave | unknown sender, forged roster, epoch fork/replay, cross-group substitution, removed/new member key access, partial delivery, offline/restart, no group persistence | GRP-01/02,06,07 |
| AT-15 | candidate-wide proof/FFI/extraction inventory, including storage/service and composed algorithms | extra unreviewed KDF/TLS/crypto, hidden assumptions, skipped proof, drift, oracle in release link/runtime, missing independent review | CR-01–04,05,10 |
| AT-16 | manual, LAN, DHT-only and services-down journeys (private-only, both and project opt-in after the MVP, S2); remembered opt-in | first-launch egress, scope mixing, private-to-public metadata, implicit project dependency, unauthorized relay, lock/exit registration leaks, no offline mailbox | NET-01/02/03/DHT,ID-02,07,10 |

Test exact installed artifacts, not just loopback mocks. Add concrete case IDs/commands/test counts, adversarial expected results, resource budgets and candidate hashes before gate implementation. AT-14 uses actual installed peers on direct and relayed networks. AT-13 includes independent peer-operated relay reachability with project service disabled. AT-16 may use isolated deployment of project endpoint before public launch; operational launch separately T06 authorized. Required gate unavailable = BLOCKED/FAIL, never PASS. Proposed secure-mvp test/release commands must be implemented fail-closed. Legacy blockers cannot be removed until replacement gate demonstrably works. Independent review cannot be simulated by AI.

## Documentation definition of done

Every work order PR includes normative protocol/data format/state diagrams, assumptions and threat model, source paths, test commands and results, failure handling, compatibility/migration, privacy/security limits, operator/user instructions where relevant, dependency/license/provenance and open risks. Update assurance matrix, generated provenance, TODO/CHANGELOG and decision/evidence register. Use exact source/tool/artifact/run IDs. Reviewer signs off on concrete artifacts and remediation retest, not number of proofs. Publish release notes, installation and verification, service deployment/rotation/incident/abuse handling, configuration defaults, vulnerability reporting/support/update policy and known limitations. After R3 continue POST-MVP work; no permanent backlog removal merely because an item was outside MVP.
