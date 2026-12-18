# goose task (lane B): implement the next lane B package (no full gates, no commit)
Read and obey build/test-tmp/goose/RULES.md (it ends with the "Lane B" section, which overrides).
Do NOT run full `./uv build`, `./uv test`, `./uv test secure-mvp-strict` or `./uv check` except where
a package below requires a build, and do NOT commit. Wait for a VM command with ONE blocking call.
0. If the working tree already holds uncommitted changes, they are an unfinished run of the current
   package (a run that ended early, e.g. on a provider error): read `git status` and `git diff`, continue
   and finish it; do not start over. ONE package per run: when it is complete, write the report and
   stop; never start the next package in the same run.
1. Package: the first of this list whose id is not in build/test-tmp/goose/lane-b-done.txt:
   B1. UVS-BUILD-01 (doc/recovery/FINISH-PRODUCTION-MVP.md, HANDOFF section 3 "Immediately next" (c)):
       a reproducibility check of dist/ (two builds of the same tree, equal digests, the check itself
       in tools/ and run, not claimed) and `./uv release secure-mvp` consuming dist/. Packages stay
       UNSIGNED-DEVELOPMENT-NOT-PRODUCTION; never sign, tag, release or publish.
   B2. F* SHA512 stall (HANDOFF section 3 items 0-1, helpers in scripts/dev/): find with
       `--log_queries` which query spins and why; fix the proof. For B2 only you may edit
       test/evidence/formal-proofs/fstar/Spec.SHA512*.fst. Never add admit, assume, --admit_smt_queries
       or --lax, never raise the 3600 s per-module bound, never relax a gate. Then the gate on the
       repaired modules each alone (scripts/dev/fgate-many.sh), the 7 KAT modules, then `./uv verify`.
       F* may need more memory than your VM: a killed guest is a failed run; report it in BLOCKED.md.
   When every id is done, write build/test-tmp/goose/DONE.md and stop.
2. Implement code, tests and docs (Lane B docs rule). Checks: host Go tests of tools/ (RULES.md),
   `./uv exec -- bash scripts/dev/devbuild.sh` when Haskell or the build changed, the affected suites,
   and what the package itself requires. All must pass.
3. Write build/test-tmp/goose/pkg-report.md: package id, files changed, tests and why, checks run and
   their results, owner items. When a package is complete (not a part of it), append its id to
   build/test-tmp/goose/lane-b-done.txt. Then stop.
If blocked, write build/test-tmp/goose/BLOCKED.md with the reason and stop.
