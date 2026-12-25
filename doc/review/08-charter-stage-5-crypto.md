# Charter stage 5: expert review of our own F*, Low* and extraction chains

Status: **OPEN. Not reviewed.** This package is prepared for an outside reviewer (D22-46, D22-48). It
decides and approves nothing.
Candidate commit: `36d8bcdc61fcbcf3351a16f201e8991aec0bcbfc`; package
`umbravox-v0.7.0-linux-x86_64-strict.tar.gz`, SHA-256
`7fb803d8aa08144892de7c76214e4ff2fd9e5e7d4efdf823967e6188330fdbd3`.

## Scope

The two chains in the runtime before the MVP: AES-256-GCM and SHA-256 (specification, Low* code, equivalence
proof, KaRaMeL extraction, hand-written adapter, tests). The charter requires this review before a primitive
goes to production; D22-48 allows release without it, with the mark.

## Questions to answer

1. Is each specification the standard (FIPS 197, SP 800-38D, FIPS 180-4)?
2. Does the proof relate the extracted code to it, with acceptable assumptions?
3. Is the extracted C what the build compiles, and is the adapter right?
4. What is the side-channel position of this code?

## Documents

- `doc/PROJECT-CHARTER.md` — Stage 5
- `doc/recovery/CRYPTO-EXTRACTION.md`
- `csrc/extracted/README.md`
- `csrc/extracted/MANIFEST.txt` — source and output hashes
- `test/evidence/formal-proofs/REVIEWER-GUIDE.md`

## Source files

- `test/evidence/formal-proofs/fstar/Impl.AES256GCM.Api.fst`
- `test/evidence/formal-proofs/fstar/Impl.SHA256.Api.fst`
- `test/evidence/formal-proofs/fstar/Spec.GCM.fst`
- `test/evidence/formal-proofs/fstar/Spec.AES256.fst`
- `test/evidence/formal-proofs/fstar/Spec.SHA256.fst`
- `scripts/fstar-extract.sh`
- `csrc/extracted/aesgcm.c`
- `csrc/extracted/sha256.c`
- `csrc/extracted/Impl_AES256GCM_Api.c`
- `csrc/extracted/Impl_SHA256_Api.c`

## Claims and their evidence

A suite name is a test that exists; it is not a statement that it passed for the candidate.

| Claim | Evidence to check |
|---|---|
| Functional correctness and memory safety are checked by the F* gate (13 Low* modules) | `./uv verify`; read the per-module lines |
| The committed C equals a fresh extraction | `./uv check extracted-drift` |
| No AES-NI, cpuid or AVX in the objects | `./uv check isa-baseline` |
| Runtime tests against vectors and oracles | `vectors-gcm`, `vectors-aes`, `extracted-gcm`, `extracted-sha256`, `differential` |

## Known limits and open points

- The gate does not prove constant time (TODO M36D.CT). Do not read it as such.
- The extraction script runs F* with `--lax`; the proofs are the gate's.
- The charter's three-way differential is not yet complete (TODO M36D.PROV).

## How to run the checks

Everything runs in the project VM through `./uv` (see `AGENTS.md`); nothing is built on the host. A wrapper's
exit status is not a result: read `build/vm-output/vm-exec.log` and `build/vm-output/vm-exec-status`. A test that
did not run is not a pass.

```bash
./uv verify
./uv check extracted-drift
./uv check isa-baseline
./uv check provenance
./uv exec -- bash scripts/dev/suites.sh vectors-gcm vectors-aes extracted-gcm extracted-sha256 differential
```

## Result (to be filled in by the reviewer)

- Reviewer (name, affiliation, qualification):
- Independent of the authors (state how):
- Date:
- Commit reviewed:
- Package or artifact digest reviewed (if any):
- What was read and run:

| Finding no. | Severity | Where (file, function) | Description | Recommendation |
|---|---|---|---|---|
| | | | | |

- Verdict:
- Conditions and residual risks:
- Signature:
