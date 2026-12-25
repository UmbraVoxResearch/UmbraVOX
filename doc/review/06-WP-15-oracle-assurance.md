# WP-15: independent review of UVX-SEC-001 (oracle test assurance)

Status: **OPEN. Not reviewed.** This package is prepared for an outside reviewer (D22-46, D22-48). It
decides and approves nothing.
Candidate commit: `36d8bcdc61fcbcf3351a16f201e8991aec0bcbfc`; package
`umbravox-v0.7.0-linux-x86_64-strict.tar.gz`, SHA-256
`7fb803d8aa08144892de7c76214e4ff2fd9e5e7d4efdf823967e6188330fdbd3`.

## Scope

The remediation of the oracle harness failure (a crash could count as a pass), its regression tests, the audit
of the other oracles, the vendored patch record, and the closure of issue #1.

## Questions to answer

1. Is every finding of the remediation and of the cross-oracle audit fixed or correctly dispositioned?
2. Can a signal, abort, timeout or missing vector still turn into a pass anywhere?
3. Are the open MEDIUM and LOW dispositions (section 10) and finding D3 (ML-KEM encapsulation key check)
   acceptable?
4. May issue #1 be closed?

## Documents

- `doc/UVX-SEC-001-ORACLE-ASSURANCE.md` — sections 6 to 10
- `contrib/oracles/liboqs-PATCHES.md`
- `contrib/oracles/liboqs-MANIFEST.sha256`
- `doc/upstream/liboqs-D1-issue.md` — text the owner may file

## Source files

- `contrib/oracles/fault-injection/oqsvec_fault.c`
- `contrib/oracles/src/liboqs/tests/wycheproof_outcome.py`

## Claims and their evidence

A suite name is a test that exists; it is not a statement that it passed for the candidate.

| Claim | Evidence to check |
|---|---|
| The gate fails on fault controls and sanitizer findings | `./uv check oracle-assurance` (sections 9 and 10 of the report) |
| Oracle verdicts are not read from an exit status alone | `wycheproof_outcome_selftest.py`, `wycheproof`, `wycheproof-upstream` |

## Known limits and open points

- The report says hosted execution evidence of the gate is missing (section 9, item 12).
- Owner actions of section 8 are open, among them filing the upstream report.

## How to run the checks

Everything runs in the project VM through `./uv` (see `AGENTS.md`); nothing is built on the host. A wrapper's
exit status is not a result: read `build/vm-output/vm-exec.log` and `build/vm-output/vm-exec-status`. A test that
did not run is not a pass.

```bash
./uv check oracle-assurance
./uv exec -- bash scripts/dev/suites.sh wycheproof wycheproof-upstream oracle-mlkem-pqclean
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
