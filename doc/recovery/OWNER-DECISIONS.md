# Owner decision register — approved production MVP

Recorded 2026-12-03, owner selections in the recovery conversation. D01-C was explicitly extended to include private rendezvous alongside decentralized DHT; the owner also explicitly instructed continued development after MVP. This register records product approval, not approval of specific cryptographic code, new primitives, deployment, safety claims or a release digest. No unselected product decisions remain among D01–D10. Technical design decisions below remain open until reviewed. Research features remain gated until evidence exists.

| ID | Status | Binding direction |
|---|---|---|
| D01-C+ | APPROVED | Fully decentralized peer-operated DHT discovery AND independently usable optional private rendezvous, plus LAN and manual discovery. No mandatory central server. |
| D02-B | APPROVED | Discovery initially OFF; remember explicit consent separately by scope, network/interface and participation mode. |
| D03-B | APPROVED | Encrypted persistent identity and verified contacts. Fresh session each reconnect. No portable export in MVP. |
| D04-A | APPROVED | Live text only, memory-only conversations including group messages; no offline mailbox/history/session persistence. |
| D05-B | APPROVED | Self-hostable private rendezvous and optional project-operated opt-in service; no public searchable directory. Service deployment requires separate ops acceptance. |
| D06-B | APPROVED | All twelve charter primitives complete five-stage proof-to-runtime chain and expert review BEFORE production MVP. No interim third-party production crypto exception. |
| D07-A | APPROVED | Linux x86-64 terminal application first. Other original targets retained for future milestones. |
| D08-A | APPROVED | Retain independently reviewed hybrid establishment and Double Ratchet. Corrections versioned; no implicit change in security properties. |
| D09-A | APPROVED | Lean complementary system assurance, parallel development; not a new MVP release dependency by itself. Existing charter proofs required. |
| D10-B | APPROVED | One-to-one AND live group text messaging in production MVP. No voice/video or offline delivery. |
| D11 | APPROVED | Continue full charter and all existing product goals after production-ready MVP; maintain active/deferred ledger and do not stop at MVP. |

## Follow-on technical decisions (OPEN; do not confuse with approved product scope)

| ID | Decision / recommended starting point | Evidence needed before decision | Blocks |
|---|---|---|---|
| T01 | Canonical protocol suite/transcript and compatible identity encoding; retain D08-A | exact runtime call graph, standards mapping, independent protocol review, migration/version plan | protocol freeze |
| T02 | Identity protection/unlock/recovery: prefer strong password KDF if full proof/extraction feasible; compare OS-protected random-key alternative and its actual threat limits | additional primitive charter review, unlock UX, offline guessing/rollback model, parameters and resource bounds | persistent store |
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

Agents may work on reversible design, tests and isolated research without waiting for these choices. Present a compact decision record with options, recommendation, measured tradeoffs and affected work orders only when needed. Owner approval required for changes to approved scope/trust assumptions, additional cryptographic primitives/spec/proof edits subject to AGENTS.md, protocol security property reductions, service launch and exact release digest. Routine implementation choices within approved contracts are delegated, with documented rationale. No owner approval inferred from silence. No exception to D06-B.
