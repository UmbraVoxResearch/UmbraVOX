# Formal Verification Reviewer Guide

This document helps an independent reviewer understand and reproduce the
formal verification evidence in UmbraVOX.  Rewritten 2026-12-15, counts
brought up to date 2026-12-24.  Not independently verified.  The rewrite of
2026-12-15 was against the
tree (it described 24 specifications, 25 `assume val` and 444 `Qed`, and
commands that do not exist).  `ASSUMPTIONS.md` and
`check-assumption-ledger.sh` (in this directory) are authoritative where this guide
summarises them.

**Baseline (2026-12-24, counted from the sources):**

- F\*: the gate (`./uv verify`, `src/UmbraVox/Tools/FStarVerify.hs`) checks
  every `Spec.*.fst` in `test/evidence/formal-proofs/fstar/` (45) and the 13
  Low\* implementation modules listed in `verifiedImplModules` (9 of
  AES-256-GCM, 4 of SHA-256): 58 modules.  0 `admit()`.  30 active
  `assume val` (the sources hold the same 30).
- Coq: 25 files built by `test/evidence/formal-proofs/coq/Makefile`, 671
  `Qed`, 0 `Admitted`, 9 `Axiom`/`Parameter` (comments excluded).  The
  draft `coq/draft/Ed25519GroupLaw.v` is not built and holds 8
  `Admitted`.
- Gate result: the complete `./uv verify` passed 2026-12-24 on commit
  45542030: 56 of 56 modules (55 MVP, 1 post-MVP), 0 failed.
  `Spec.PQRatchet`, `Spec.PQRatchetKAT` (added 2026-12-29) and the changed
  `Spec.DoubleRatchet` passed on their own on 2026-12-29, not yet in a complete run.  A result is
  evidence only for that run and tree: read its log before relying on a
  module.

---

## Reproducing the evidence

Everything runs inside the dev VM through `./uv` (AGENTS.md); nothing is
built on the host and no `nix-shell` is used.

```bash
./uv verify                                   # F* gate: all 58 modules, per-module bounds
./uv exec make -C test/evidence/formal-proofs/coq   # Coq proofs (a rejected file fails)
./uv evidence --fast                          # assumption ledger and hygiene gates
./uv check assurance                          # assurance-matrix consistency
```

A wrapper's exit status is not a result: read `build/vm-output/vm-exec.log`
and the per-module lines (`[PASS]`, `[FAIL]`, `[TIMEOUT]`).  A timeout or a
skipped module is a failure.

## Tools

The tool versions are those of the dev VM image, built from the nixpkgs
revision pinned in `flake.lock` (F\* 2026.03.24 in the 2026-12-15 gate log;
Z3, Coq/Rocq and KaRaMeL from the same pin).  Record the versions a run
used from its log; the pinning and the clean proof run are work order
MVP-CR-01.

---

## Why two proof systems

**F\*** (refinement types, SMT through Z3) holds the specifications, the
protocol models and the Low\* implementations whose C is extracted by
KaRaMeL.  Z3 handles linear arithmetic, bit vectors and uninterpreted
functions well and nonlinear arithmetic over large fields badly.

**Coq** (kernel-checked) holds the number-theoretic and curve facts Z3
cannot: primality evidence for 2^255 - 19, field arithmetic, Ed25519
group-law identities by polynomial certificates.  A Coq proof does not
remove the F\* `assume val` it backs: the correspondence between the two
statements is established by reading, not mechanised (ledger, struck-through
entries).

---

## The 30 active assume val

Counted from `ASSUMPTIONS.md` (category column) on 2026-12-24:

| Category | Count | Meaning |
|---|---|---|
| ALGEBRAIC_EXTERNAL | 7 | curve and group facts with external (Coq, CAS) evidence, some only partial |
| DERIVED_FROM_ALGEBRA | 7 | consequences of the group law and commutativity; Coq backs only part of each |
| CROSS_TOOLCHAIN_BOUNDARY | 5 | the gap between the F\* specification and the Haskell code (`Spec.SHA256.Refinement`) |
| UNSPECIFIED | 5 | `Spec.MLKEM768` functions declared but not specified |
| SPEC_DEPENDENCY | 4 | `Spec.MLKEM768` uses of SHAKE/SHA-3 not connected to `Spec.Keccak.SHA3` |
| FIELD_ARITHMETIC | 1 | `sqrt_ratio_correct` |
| REFINEMENT_BOUNDARY | 1 | `Spec.SHA256.Refinement` |

By module: `Spec.Ed25519` 12, `Spec.MLKEM768` 9 (MK-001..MK-009),
`Spec.SHA256.Refinement` 6, `Spec.X25519` 3.  No computational hardness claim
(unforgeability, collision resistance, uniqueness, unlinkability, IND-CCA2)
is an F\* assumption or a proved statement: decision L22-11 removed those that
were false or empty, and each place keeps a "NOT PROVED" comment.
`ASSUMPTION-GRAPH.md` groups the entries into clusters.

---

## What the Low\* modules prove

`Impl.AES256GCM.*` and `Impl.SHA256.*` are proved equal to `Spec.GCM` /
`Spec.SHA256` and memory safe; their C (`csrc/extracted/`) is what the
runtime calls for AES-256-GCM and SHA-256 (`doc/VERIFIED-C.md` section 1).
The proof covers the Low\* code, not KaRaMeL, the C compiler or the FFI
adapters (`csrc/extracted/aesgcm.c`, `sha256.c`, hand-written and reviewed).
They use plain machine integers, so **constant time is not proved**
(TODO M36D.CT).  The other ten charter primitives have specifications and no
Low\* implementation yet (`doc/recovery/CRYPTO-EXTRACTION.md`).

---

## Claims this repository does NOT make

- **No unconditional cryptographic hardness.** X25519, Ed25519 and
  ML-KEM-768 rest on conjectured hardness (ECDLP, MLWE).
- **No constant-time or side-channel proof** for any code of ours, extracted
  C included.  Operational security of the compiled binary is out of scope.
- **No proof of the Haskell runtime inside F\*.** The 5 cross-toolchain and
  1 refinement-boundary `assume val` are an explicit trust boundary.
- **No automatic discharge by Coq.** Each Coq-backed F\* declaration is
  reviewed individually for semantic alignment.
- **No complete Ed25519 group law.** `Ed25519GroupUniversal.v` proves
  universal group-law properties over the field structure; the draft
  `Ed25519GroupLaw.v` is not built; `scalar_mult_congruence` (ED-008a) and
  the other `PARTIALLY_PROVED` entries are not proved in F\*.
- **No proof of secrecy, forward secrecy or healing** for the Double Ratchet
  or the post-quantum renewal; `Spec.DoubleRatchet` and `Spec.PQRatchet`
  state what is computed.
- **No specification of the stored session format.** `Spec.SessionState`
  models a layout the program does not write.
- **No VRF proof.** `Spec.VRF` is a structural model, not RFC 9381 and not
  the product's VRF (which is not in the MVP).
- **No ML-KEM-768 functional correctness.** `Spec.MLKEM768` declares 9
  functions as `assume val` (MK-001..MK-009); the functional specification
  (M37.6/7) is open.
- **No formal proof of the primality of 2^255 - 19 from first principles in
  the Coq standard library**: Pocklington conditions are checked
  computationally (ED-001, X2-001, EXTERNALLY_VERIFIED).

---

## How to audit the trust boundary

1. Run `./uv evidence --fast` (ledger and hygiene: no `admit`, every
   `assume val` of the sources in the ledger and back).
2. Read `ASSUMPTIONS.md`: every active `assume val` with category,
   justification, evidence and discharge path.
3. Read `doc/assurance-matrix.md`: per-primitive evidence, including the
   runtime rows of AES-256-GCM and SHA-256 with their extracted file hashes.
4. Run `./uv verify` and the Coq build, and compare the per-module results
   with the baseline above.
5. For the extracted C: `./uv check extracted-drift` (the committed C equals
   a fresh extraction) and `./uv check provenance` (every C file registered,
   roles match the build, extracted files match their MANIFEST).

## Known limitations

- **High `z3rlimit`.** Several specifications need limits up to 200000 and
  per-module overrides (`moduleRlimits`); verification time depends on the
  Z3 version.  The gate bounds every module by wall-clock time
  (`moduleTimeouts`, default 3600 s); a module that does not finish is
  reported as `TIMEOUT`, which fails the gate.
- **ChaCha20 known answer.** `kat_block_rfc8439` checks the first 4 of the
  64 bytes of the RFC 8439 block; `kat_block_placeholder` remains.
- **Primality certificate script.** `scripts/primality-certificate.hs` is run
  inside the dev VM; it is external arithmetic evidence, not a proof.
