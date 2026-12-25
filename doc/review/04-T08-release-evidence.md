# T08: exact release version, digest and assurance statements

Status: **OPEN. Not reviewed.** This package is prepared for an outside reviewer (D22-46, D22-48). It
decides and approves nothing.
Candidate commit: `36d8bcdc61fcbcf3351a16f201e8991aec0bcbfc`; package
`umbravox-v0.7.0-linux-x86_64-strict.tar.gz`, SHA-256
`7fb803d8aa08144892de7c76214e4ff2fd9e5e7d4efdf823967e6188330fdbd3`.

## Scope

The candidate's version, source commit, package digests, evidence and public statements. D22-48 lets a release
go out without the outside reviews, provided that the app, documents and release notes say UmbraVOX has not been
independently verified. Signing and publishing are the owner's (D22-46).

## Questions to answer

1. Do the digests, the build manifest, the SBOM and the notices describe the same build of the named commit?
2. Is every assurance statement supported by evidence bound to this candidate? List each one that is not.
3. Is every place required by L22-02 carrying the "not independently verified" mark?
4. Is any required gate skipped, stale, missing or failed?

## Documents

- `doc/recovery/OWNER-DECISIONS.md` — T08, D22-46, D22-48, L22-02
- `doc/recovery/FINISH-PRODUCTION-MVP.md` — section C checklist, section 12
- `doc/assurance-matrix.md`
- `doc/recovery/MVP-09-ACCEPTANCE-REGISTER.md`
- `doc/RELEASES.md`
- `doc/SECURE-MVP.md`
- `packaging/linux-x86_64/INSTALL.txt`
- `packaging/targets.json`

## Source files

- `src/UmbraVox/ReviewMark.hs`
- `tools/pkg/dist/manifest.go`
- `tools/pkg/dist/archive.go`
- `tools/pkg/dist/sbom.go`
- `tools/pkg/dist/repro.go`

## Claims and their evidence

A suite name is a test that exists; it is not a statement that it passed for the candidate.

| Claim | Evidence to check |
|---|---|
| `dist/` is the output of a build of the checkout and is untampered | `./uv check dist` |
| Two clean builds give the same package digests | `./uv dist reproducible` |
| The candidate gate fails closed | `./uv release secure-mvp` |
| The mark is stated in the app and the documents | `review-mark` |

## Known limits and open points

- Ordinary `dist/` packages are unsigned development builds (`INSTALL.txt`, `STATUS.txt`).
- `./uv check pre-release` is blocked by design.
- PIE is a documented exception (D22-04).

## How to run the checks

Everything runs in the project VM through `./uv` (see `AGENTS.md`); nothing is built on the host. A wrapper's
exit status is not a result: read `build/vm-output/vm-exec.log` and `build/vm-output/vm-exec-status`. A test that
did not run is not a pass.

```bash
./uv build
./uv test
./uv check
./uv check dist
./uv dist reproducible
./uv release secure-mvp
./uv test secure-mvp-strict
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
