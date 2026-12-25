# MVP-11: proof, protocol, implementation, storage, service, operations and build audit

Status: **OPEN. Not reviewed.** This package is prepared for an outside reviewer (D22-46, D22-48). It
decides and approves nothing.
Candidate commit: `36d8bcdc61fcbcf3351a16f201e8991aec0bcbfc`; package
`umbravox-v0.7.0-linux-x86_64-strict.tar.gz`, SHA-256
`7fb803d8aa08144892de7c76214e4ff2fd9e5e7d4efdf823967e6188330fdbd3`.

## Scope

The whole strict profile of the candidate (EXECUTION-AND-ACCEPTANCE.md, row MVP-11). Includes the items the
handoff records as needing an independent review: relationship state and migration; lock, unlock and quit; the
passphrase policy and the identity store key (T15); the strict capability table; the privacy settings; presence
records; the non-dumpable shim; the assumption ledger entries; the ML-KEM-768 and HACL* rows (D06-C); group and
rendezvous code only as far as the strict profile must not reach it.

## Questions to answer

1. Is there an applicable critical or high finding?
2. Can an excluded feature be reached in the strict profile by any entry point?
3. Are keys, messages and secrets stored and released as documented?
4. Is the source-to-runtime mapping of the composed cryptography right, and are no proof claims overstated?
5. Is each entry of the assumption ledger acceptable?

## Documents

- `doc/recovery/EXECUTION-AND-ACCEPTANCE.md` — MVP-11, AT-01 to AT-16
- `doc/recovery/MVP-00-THREAT-MODEL.md`
- `attic/doc/recovery/MVP-IMPLEMENTATION-STATUS.md`
- `doc/recovery/OWNER-DECISIONS.md` — D06-C, T13, T14, T15
- `doc/VERIFIED-C.md` — what runs for each primitive
- `doc/assurance-matrix.md`
- `test/evidence/formal-proofs/REVIEWER-GUIDE.md` — how to reproduce the formal evidence
- `test/evidence/formal-proofs/ASSUMPTIONS.md` — ledger
- `csrc/PROVENANCE.tsv`

## Source files

- `src/UmbraVox/App/Capabilities.hs`
- `src/UmbraVox/App/MVPGate.hs`
- `src/UmbraVox/App/Startup.hs`
- `src/UmbraVox/App/Shutdown.hs`
- `src/UmbraVox/TUI/RuntimeLock.hs`
- `src/UmbraVox/Identity/Passphrase.hs`
- `src/UmbraVox/Identity/Store.hs`

## Claims and their evidence

A suite name is a test that exists; it is not a statement that it passed for the candidate.

| Claim | Evidence to check |
|---|---|
| Excluded features are refused | `mvp-gate`, `mvp-scope`, `build-profile` |
| Removing, unticking or expiry of a bootstrap list ends the use of its entries; offline, lock and discovery off are never undone by the expiry watcher | `bootstrap-effect`, `tui-bootstrap` |
| The findable node setting is off by default and never runs in relay-only | `self-announce`, `privacy-dialog` |
| Lock releases sessions and secrets as far as the program can | `lock-workflow`; threat A62 |
| Weak passphrases are refused | `identity-startup`; `Identity/Passphrase.hs` |
| Own AES-256-GCM and SHA-256 are functionally correct and memory safe (not proved constant time) | F* gate `./uv verify`; `extracted-gcm`, `extracted-sha256`; TODO M36D.CT |
| ML-KEM-768: memory safety of mlkem-native, correctness tested, not proved | T13; `vectors-mlkem-acvp`, `oracle-mlkem-pqclean` |

## Known limits and open points

- The identity store key is one HKDF-SHA256 of the passphrase until scrypt (T15, threat A02b).
- Clearing memory is best effort (A62).
- `doc/assurance-matrix.md` records reviews of two corrections as open and the HACL* rows as review open.
- The charter's three-way differential is not yet in place (TODO M36D.PROV).

## How to run the checks

Everything runs in the project VM through `./uv` (see `AGENTS.md`); nothing is built on the host. A wrapper's
exit status is not a result: read `build/vm-output/vm-exec.log` and `build/vm-output/vm-exec-status`. A test that
did not run is not a pass.

```bash
./uv test
./uv test secure-mvp-strict
./uv check
./uv verify
./uv evidence --fast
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
