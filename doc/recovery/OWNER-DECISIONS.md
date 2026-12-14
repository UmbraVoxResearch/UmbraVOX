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

## UVX-SEC-001 findings and T02 (DECIDED 2026-12-14)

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
  brute-forced offline at SHA-256 speed (also `SECURITY-AUDIT-v0.6.md`,
  ME-005 of `SECURITY-REVIEW-v0.4.1.md`). Options compared: scrypt;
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
  weakness that blocks the production MVP.
- **Audit.** Order: the findings that can hide a real cryptographic
  failure first (M1, M2, M6), then M5, M7, M8 and M18, interleaved with
  the charter work.

Agents may work on reversible design, tests and isolated research without waiting for these choices. Present a compact decision record with options, recommendation, measured tradeoffs and affected work orders only when needed. Owner approval required for changes to approved scope/trust assumptions, additional cryptographic primitives/spec/proof edits subject to AGENTS.md, protocol security property reductions, service launch and exact release digest. Routine implementation choices within approved contracts are delegated, with documented rationale. No owner approval inferred from silence. No exception to D06-B.
