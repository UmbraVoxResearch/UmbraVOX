# Full charter continuation — mandatory after production MVP

Owner instruction D11 (2026-12-03): after the MVP is fully production-ready, continue development and preserve every original goal. MVP is not final charter or end of development. Original PROJECT-CHARTER.md, attic/doc/IMPLEMENTATION-PLAN.md, TODO.txt, TODO-DEFERRED.txt, attic/doc/MILESTONE-DOCS.md, CHANGELOG.txt, architecture, DHT and encrypted envelope designs, plugin and platform docs remain in tree. Retain all prior tasks and completed history; reconcile stale claims with evidence rather than deleting. No new owner approval needed to plan ongoing work; consequential design choices follow review/approval register.

## Release sequence (milestone IDs, not SemVer promises)

| Phase | Scope and dependencies | Exit |
|---|---|---|
| R0 | MVP-01a foundation, decision/trace baseline | trusted runner and source inventory |
| R1 | controlled engineering alpha, real discovery/group/identity journeys using isolated research lanes | functional lab tests, never sensitive use |
| R2 | cryptography of D06-C for the MVP (own AES-256-GCM and SHA-256, portable HACL*, mlkem-native, oracles), relevant extra primitives and protocol assurance; the full twelve-primitive own extraction continues after R3 as the backfill | proof-to-runtime and independent specialist evidence; R1/R2 overlap |
| R3 | approved usable production MVP, scope reduced by S1/S2 (2026-12-15): one-to-one live text, DHT/LAN/manual discovery, NAT traversal with relay; AT-01–16 except AT-14 and the rendezvous journeys of AT-07/AT-16; independent audit and exact release authorization | installable Linux x86-64 client plus the relay; documented limits |
| R3.1 | the deferred MVP scope: live verified groups (S1: MVP-GRP-01/02, T05, AT-14) and the private/project rendezvous service (S2: D05-B, T06, the rendezvous half of MVP-NET-03, the rendezvous journeys of AT-07/AT-16), each through its full acceptance and review | the original MVP scope of D01-C+, D05-B and D10-B delivered |
| MVP2 | connectivity after the MVP (owner, 2026-12-16; `T04-RELAY-OPTIONS.md`): router port mapping (UPnP-IGD with its conditions, NAT-PMP/PCP), own Noise-over-UDP transport with hole punching, Dandelion++ for DHT publication (brought into the MVP by the owner decision 2026-12-17, `NODE-EXCHANGE.md`; the stem of presence publication built 2026-12-19, N1-N3 open); taken out of R4b | each path tested on the test network (miniupnpd router, symmetric NAT, two NATs) with negative cases; no silent widening of the user's mode |
| R4a | security maintenance immediately; identity backup/export, optional encrypted history and offline/asynchronous delivery only after threat review; recover deferred storage and M41 tasks | independently reviewed lifecycle/migration, new privacy controls, tests |
| R4b | advanced network/privacy: DHT hardening/optimization, stealth addresses/VRF presence, Dandelion++/routing/PEX, relays, censorship/metadata research, NAT coverage and resilience | reviewed threat claims, real network tests; preserve decentralization and private scope |
| R4c | interoperability/extension: Signal bridge and other planned transports/plugins, isolation/capabilities, attachment/media possibilities if owner approves; do not assume interoperability from algorithm names | actual end-to-end compatibility and isolation review; only intended features |
| R4d | multi-platform/UX: Linux architectures, macOS/Windows and BSD/illumos/OmniOS/SmartOS/OpenIndiana targets, WASM and original exploratory OS targets per original platform docs, terminal accessibility, distribution/update/reproducibility and performance | per-target native evidence, support tier and threat-boundary review |
| R5 | complete charter outstanding protocol F*/Coq assumptions/refinement, system-level Lean where useful, independent proofs/code/supply-chain review, full operational and life-critical suitability/safety case | explicit separate authorization, no unsafe life-critical claim until evidence |
| R6 | ongoing security, vulnerability response, dependency/proof tool upgrades, protocol research, evolution of the PQ ratchet (its first form is in the MVP, D25-86), performance, usability, reproducible release cadence | continuous regression and assurance maintenance; no final stop |

R4a–d can parallelize and may start charter-neutral design before R3 if not delaying critical work. Ship incrementally after independently reviewed feature-specific gates; no requirement to wait for all R4 work to deliver a safe improvement. R3 already requires full primitive extraction; do not postpone this to R5. R5 covers remaining full-charter properties, supported platform and life-critical analysis beyond the bounded MVP, not relaxation of in-scope R3 obligations. Exact versioning T08 reconciles old v0.7/1.x/2.0 targets with actual compatibility; use milestone IDs until release review.

Right after the MVP (owner decisions of 2026-12-22, `OWNER-DECISIONS.md`): (1) D22-16, one relay
connection per user carrying all its reservations, a relay protocol change with its own review; (2)
D22-04, the pinned compiler rebuilt with position-independent static libraries, so that the shipped
program is PIE.  Not started.

Reproducible builds (owner instruction of 2026-12-12: after MVP
development; the binary is what is distributed, the VM image is only
the factory).  Order of work: (1) build the shipped binary twice from
the same source in two independently built images and compare the
hashes (the first measurement; M40.81 shows that the images
themselves differ in 6.41 percent of their blocks, for reasons that
are not the toolchain); (2) remove what varies in the binary (paths,
timestamps, packaging metadata) and gate it in `./uv release`; (3) a
resumable seed download; (4) image-level reproducibility only if (1)
shows that the binary cannot be made reproducible without it.  Done
so far: the hash of the default builder seed is pinned in source
(M40.85).  Until (2) is gated, the assurance matrix keeps build
reproducibility Unmeasured.  Not started: (1) to (4).

Order of features after the MVP (feature review of 2026-12-28, [record](FEATURE-REVIEW-2026-12-28.md); it replaces the feature
order in the table above, R3.1 and MVP2 before R4a; the owner has not yet decided where waiting messages are kept): (0) in parallel
from the first day, the trial of the Haskell core on Android and Windows (D25-23) and the outside reviews; (1) offline delivery with
opt-in encrypted history and an identity export file; (2) introduction by a mutual contact; (3) phone app, with Bluetooth and the
graphical desktop bridge; (4) groups; (5) small files, editing, deleting and disappearing messages; (6) calls, only with a graphical or
phone app. Direct Internet connections and hole punching (MVP2) were dropped with D25-71.

## Backlog preservation and dependency map

| Original goal/source | MVP disposition | Continuation |
|---|---|---|
| M31–39/M35/M36A–D/M37/M42–43, charter proof and extraction | D06-C: own chains for AES-256-GCM, SHA-256; VRF unreachable (T14); identity store on its HKDF key (T15); portable mlkem-native for ML-KEM-768 (T13); portable HACL* with independent oracles for the rest; active crypto/protocol assurance, drift and oracle isolation mandatory | **backfill (D06-C, owner requirement):** our own extraction of SHA-512, ChaCha20, Poly1305, ChaCha20-Poly1305, Keccak/SHA-3, HMAC, HKDF, X25519, Ed25519, ML-KEM-768, VRF and scrypt with the identity-store migration (T14, T15) (owner: "in the end I want to use our own after MVP"), each replacing the third-party code at parity, until no third-party cryptographic code is in any shipped executable (end state and closing gate: `OWNER-DECISIONS.md` D06-C, TODO M36E.BF.16) (CT proof, three-way differential, outside review); VRF and scrypt moved onto them; HACL* re-verified from source (T10 a) until replaced; then close remaining full-charter protocol/assumption/CT/refinement evidence, maintain toolchain and proof ledger R4–R6 |
| M40 security findings, audits, M44 runner | all applicable issues mandatory; excluded unreachable paths tracked, no blanket deferral | close residual excluded findings before activating affected features, complete infrastructure and independent review R4–R6 |
| DHT-NETWORK-PLAN M24, DHT/Presence/Stealth/VRF | safe decentralized DHT and privacy constraints mandatory; advanced routing as separately scoped | complete remaining network plan, PEX/Dandelion++/advanced privacy after review R4b |
| M17.x persistent identity and M41 export | restart persistence mandatory; portable export deferred | encrypted backup/export/import, recovery/migration and additional KDF proof if required R4a |
| TODO-DEFERRED M1.1/message persistence, RatchetPersist, encrypted envelope design | memory-only live messages, no session persistence | explicitly opt-in encrypted history/asynchronous delivery, rollback/replay/crash-safe recovery R4a |
| SenderKeys/group and messaging | first MVP one-to-one only (S1, 2026-12-15); live verified groups in the next release (MVP-GRP-01/02, AT-14, TODO M45.1) | improved group lifecycle/scale and advanced PQ/group protocols R4/R6 |
| M19/M26 Signal bridge, other transports/PLUGIN-AUTHORING | excluded from initial release | capability isolation, interop tests, service compatibility and approved plugins R4c |
| platform-compatibility, release lanes, original runtime goals | Linux x86-64 first | all original target review, native packaging and accessibility R4d |
| charter life-critical mission | not claimed by MVP | separate hazard/safety/availability/operational assurance case and qualified review R5 |
| all remaining TODO/TODO-DEFERRED and historical milestones | retained with unchanged status unless new evidence | inventory every item, assign phase/owner/dependencies and disposition; no lost goal R4–R6 |

## Backlog governance (applies now and after MVP)

At R0, ingest every existing active/deferred item into traceability register (can reference original file/line and qualified ID; do not rewrite/delete history). `attic/doc/recovery/BACKLOG-SNAPSHOT.tsv` captures source lines/check states for reconciliation; duplicate IDs qualified by file/section, e.g. DHT-NET:M24.4 vs CI:M24.4, M41 export vs M41 TinyCore, and M40.42 ratchet vs M40.42 Dandelion. It is a snapshot with provisional routing suggestions, not a reviewed classification or a change to status. Each item gets stable qualified ID, original text/status, requirement and work order, phase, dependencies, reason for any deferral, owner/skill, next review/trigger, acceptance evidence, and review. Any MVP-applicable item marked deferred in historic list (notably M17.x) is promoted for planning and cannot be hidden by old [!] mark. No silent permanent deferral: owner reviews changed/dropped goals explicitly. Preserve previous DONE marks as historical evidence until revalidated; if inconsistent reopen with explanation rather than claim current completion.

Before R3, publish post-MVP prioritized next-cycle backlog and support/vulnerability process; no product release before handoff exists. Immediately after R3: protect release with maintenance branch and signed patches, open next development milestone, pick highest-risk/most useful R4 tasks and revisit all deferred items, run baseline security regression. At every milestone review backlog and charter trace, update roadmap, measure actual build and runtime performance, update docs and evidence. For each new feature, repeat threat modeling, formal/provenance requirements, code review, adversarial integration, independent review as applicable and candidate-bound release. No unreviewed third-party crypto in later releases. Preserve open research and original life-critical goal without claiming certification from an audit alone.

## Handoff checklist

- [ ] Original charter and all active/deferred source items retained and qualified in trace ledger.
- [ ] Each deferred goal has phase, reactivation trigger and responsible role; any proposal to abandon goes to owner.
- [ ] R3 security/support branch and next development milestone established with reproducible evidence and release process.
- [ ] Independent review, vulnerability intake, patch/update/revocation, service operations and incident response maintained.
- [ ] Full charter assurance matrix and safety/operational research updated continuously; no hidden trust assumptions or misleading claims.
