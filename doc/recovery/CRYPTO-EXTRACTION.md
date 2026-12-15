# D06-B — full cryptographic extraction is on the MVP critical path

All twelve charter primitive entries are required before R3, even if a restricted client does not call one. No interim provider exception. Use existing F*/Coq evidence and Low*/KaRaMeL/CryptoGen; respect AGENTS.md approval rules for spec/proof/primitive edits, independent review, and no manual generated edits. Research builds may run existing oracles in isolated test targets only. No third-party production crypto in client/service. Extraction is not magic compiler correctness or full application verification: record proof assumptions, trusted toolchain, native compiler/OS/FFI boundaries, hardware/timing limits and exact reviewed artifacts.

## Authoritative mapping (M36B IDs from TODO.txt, charter table uses older numbering)

| Canonical work item | Primitive | Prerequisites / order |
|---|---|---|
| M36B.1 | SHA-256 | first end-to-end pattern, M36A and IntBridge |
| M36B.2 | SHA-512 | reusable hash pattern |
| M36B.3 | ChaCha20 | Low* arithmetic and CT pattern |
| M36B.4 | Poly1305 | field arithmetic, bounds |
| M36B.5 | Keccak / SHA-3 | permutation, SHAKE domain/encoding and sampling dependencies |
| M36B.6 | HMAC | reviewed hash APIs and composition |
| M36B.7 | HKDF | reviewed HMAC, bounds and domains |
| M36B.8 | X25519 | Coq field/curve evidence and Low* limb arithmetic; no fiat-crypto production shortcut |
| M36B.9 | Ed25519 | field/scalar and SHA-512, extended-key compatibility and strict verification |
| M36B.10 | AES-256-GCM | AES/GHASH, nonce/tag semantics; evaluate Vale only with equivalent reviewed provenance and owner approval if pipeline changes |
| M36B.11 | VRF | Ed25519/SHA-512, DLEQ and encoding proofs |
| M36B.12 | ML-KEM-768 | M37.6/7, complete actual NTT/sampling/PKE/KEM proofs, Keccak; start early |

Status 2026-12-15: two of twelve are extracted and linked. M36B.10 (AES-256-GCM, M40.87, taken first by owner decision T09): nine verified Low* modules. M36B.1 (SHA-256, 2026-12-15): four verified Low* modules (`Impl.SHA256.*`, F* gate passed). Both go through `scripts/fstar-extract.sh` into `csrc/extracted/` with the runtime FFI switched; evidence in `MVP-IMPLEMENTATION-STATUS.md`. Open for both: the expert review, the three-way differential with CryptoGen's oracle C, the complete MVP-CR-02 evidence entry, a constant-time proof (TODO M36D.PROV, M36D.CT). The other ten are not extracted.

Older charter numbering (HMAC/HKDF .6a/.6b; X25519 .7; Ed25519 .8; AES .9; VRF .10; ML-KEM .11) is historical, not a second set of tasks. Count HMAC and HKDF separately. Nine simpler + three hard = twelve. Audit composed AEAD, SHAKE, KDFs, Noise/PQXDH/ratchet/SenderKeys, DHT/stealth and storage/service operations; the twelve-entry list is a minimum, not permission for unproven extras.

## Work orders

**MVP-CR-01 — trusted proofs/toolchain (M36A, M37, M44):** pin F*, Z3, Coq/Rocq, KaRaMeL, native compiler/inputs and verify acquisition; clean reproducible full proof run in actual guest, no omitted files or cache-only green. Track all `assume val`, axioms, `admit`/`Admitted`, generated drift, oracle isolation; no hidden assumptions or cosmetic lowering. Resolve Coq-to-F* correspondence with explicit reviewed evidence, not automatic discharge. ML-KEM M37.6/7 check actual definitions/roundtrip and finish functional spec; do not claim skeleton is proof. Capture baseline and performance. No host Nix or untrusted CI.

**MVP-CR-02 — template and staged extraction (M36B.0/.1 then parallel batches):** IntBridge + SHA-256 proves reusable pipeline. For each primitive: spec and normative reference; checked Low* equivalence, memory/bounds and applicable secret-independence; deterministic extract and provenance manifest; generator binding; independent specialist review; switch actual runtime; remove reference production path. Pin versions and document trust in extraction/compiler, source/binary checks. Implement per-primitive evidence entry in assurance-matrix.md with spec/lemma, flags, tool hashes, extracted source hash, generator input and FFI/link/runtime trace, tests and reviewer/closure. Batch review 2–3 where feasible; don't wait for all 12 before first review. ML-KEM, AES and Ed25519/VRF hard work starts as prerequisites available, not serial after all simpler items.

**MVP-CR-03 — oracle and assurance closure (M35–M39/M42–M43):** independent KAT (RFC/NIST etc.), negative and 3-way differential (where independent oracle appropriate; document exact alternative and reviewer agreement), bounds, aliasing, error/cleanup, nonce/counter, CT source/compiled review and measured side-channel tests as relevant. Differential equivalence on tested inputs is not proof or timing assurance. Verify actual call graph and FFI invocation including ML-KEM/Ed25519 link probe stubs and direct reference calls in Handshake/PQXDH. No reference crypto reachable in production, generated drift fatal, no silent fallback. Review compiler flags, target CPU instructions, OS entropy/RNG initialization/failure/fork behavior, secret handles/GC copies, zeroization limitations. Retain independent oracle sources separate from production target. No fabricated expert signoff.

**MVP-CR-04 — extra primitive/composition inventory (T01/T02/T03/T06):** D03-B may require Argon2id or other reviewed memory-hard KDF with its own full spec/Low*/extraction/review; cannot import an upstream KDF into release under D06-B. Alternative OS-protected randomly generated wrapping key must have explicit threat boundary, key storage policy and owner approval, not a weak password derivation. Service handshake/auth/storage/relay and any TLS termination must not bypass D06-B; review actual crypto reachable and boundary, choose charter-compliant design. Track each extra primitive/operation to proof, composition and exact runtime. Block release on missing provenance. If change in pipeline/primitive required, ask owner with concrete evidence. Never use weak legacy KDF or reference fallback as shortcut.

## Primitive release evidence row template

`primitive | standard/version | checked pure spec + assumptions | checked Low* + refinement/CT | extraction hash + tools | CryptoGen input/output | independent expert reviewer + findings/closure | KAT/differential/negative evidence | actual link/runtime trace | PASS/BLOCKED/FAIL | candidate digest`

All 12 rows and every extra in-scope operation must have complete evidence before MVP-05 and AT-02/15 pass. No completion percentages used as security assurance. Review of proofs/code is separate from final protocol/system/operational audit. Existing full-charter assumptions and outstanding protocol proof goals continue after MVP as applicable; any in-scope proof obligation or unsound assumption blocks release. No life-critical certification claim for R3.
