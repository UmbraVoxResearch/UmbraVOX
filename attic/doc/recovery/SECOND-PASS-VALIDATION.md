# Second-pass validation record

Actual environment: Linux, root shell with non-root `oai` account available;
Go 1.23.2, no GHC/Cabal, QEMU/KVM, Lean/F*/Coq/Nix. Required Go 1.26 unchanged.
The only Go module-directive changes were in `/tmp/uvcompat`, outside the
repository. Commands below executed against that compatibility copy unless
stated otherwise. No external download or actual guest execution.

- PASS: both Go modules `go test ./...` as non-root; includes new tests for
  rotating output, runtime promotion/missing/symlink cases, blocked commands,
  atomic gzip error preservation, and bounded guest status checks.
- Root run: tools failed existing `TestParseFile_UnreadableFile` because root
  can read chmod-000 file; other packages passed. Non-root rerun passed, no
  suppression or test modification for that issue. vmctl passed in both runs.
- PASS: `./uv help` in compatibility copy; `./uv test deferred`, `./uv release
  linux`, `./uv check pre-release` each returned 1. With an external exclusive
  flock on checkout directory, `./uv build` returned 1. `./uv exec -- true`
  returned 1 at prerequisite checks (not guest execution).
- PASS: gofmt on changed Go files; shell syntax check (uv and modified script).
- NOT RUN: target Go 1.26, QEMU/9p/mount/cache setup, actual Haskell suite dispatch,
  Nix image evaluation/build, native application, formal proofs, full runtime
  dependency extraction, adversarial network/crypto tests, independent review.
- Historical first-pass `UPDATE-VALIDATION.md` is retained as a prior snapshot;
  this record supersedes it where source behavior has changed.

Exact source package is research-only. No commits or remote changes made.

## Usable-MVP documentation refinement

New discovery/identity/service work orders and decision register are planning
only; no Haskell runtime changes and no new protocol/crypto claims. Prior Go
compatibility results apply to unchanged second-pass source. Packaging checks
verify archive contents, not runtime. Target VM/application/formal review
blockers above remain.
