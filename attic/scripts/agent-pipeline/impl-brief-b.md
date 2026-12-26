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
   B3. Launcher (doc/recovery/REVIEW-2026-12-18-v0.7.0.md R09, R10; owner decision REV-D4): the package
       launchers resolve their real location through symlinks and clear the dynamic loader variables
       (LD_PRELOAD, LD_LIBRARY_PATH, LD_AUDIT and the other LD_* the loader reads) before exec; tests:
       symlinked launcher, path with spaces, relocated package, inert LD_PRELOAD has no effect.
   B4. PIE and full RELRO (R11, REV-D4): find whether the pinned GHC toolchain links the strict
       executables as PIE with -z now/-z relro; if yes build them so and check with readelf in the dist
       smoke; if not, write the documented exception with the evidence. UmbraVox.cabal may be edited
       for this (say so in the report).
   B5. Package provenance (R08, R12): ship the generated SBOM, NOTICE and third-party license texts in
       each package and bind the package to its manifest (source commit, dirty flag, profile, target);
       the dist smoke checks they are present.
   B6. Queue item A11 of doc/recovery/REVIEW-2026-12-18-v0.7.0.md: the T01/T03 review record for the
       UVRA payload and identity store v8 (documentation for the independent reviewers; no code).
   B7. Queue item A12: doc/recovery/UX-STUDY.md, the usability study protocol and materials of owner
       decision REV-D1 (tasks, participant profiles, measures, both input modes, consent, synthetic
       identities). The study itself is the owner's.
   B8. MVP-09 test network, stage 1 (doc/recovery/TESTNET.md; HANDOFF "Next" item 2; owner decision
       "MVP-09 integration test network"): in this worktree `./uv vm build-seed` (a local seed: never
       pack, push or publish it; restricted network, never UMBRAVOX_BUILDER_UNRESTRICTED), then
       `./uv vm build-testnet-image`, then `./uv vm testnet net-smoke` until it passes; fix tools/,
       nix/, scripts/ as needed; update TESTNET.md's status with what ran.
   B9. MVP-09 scenarios `manual` (AT-06), `lan` (AT-05), `dht` (AT-13), `nat` (AT-07), and write and
       run `journeys` (AT-16). Record each result with its log path in
       doc/recovery/MVP-09-ACCEPTANCE-REGISTER.md. A scenario that needs a lane A queue item not yet
       on main (doc/recovery/REVIEW-2026-12-18-v0.7.0.md section 5: A6 relay quota and signed
       bootstrap, A7, A8 nearby requests, A9, A10) is recorded "waits for A<n>", never as a pass.
   B10. The installed-package runs consume dist/ (HANDOFF: "the installed-package AT/UAT runs do not
       yet consume dist/"; TESTNET.md open item): the test network and the installed-package UAT runs
       (UAT-13/15/16/18/19, the AT-10 probe) install the dist/ package of their target instead of
       build/runtime, and refuse a missing or unverified dist/ (`./uv check dist`).
   B11. The warning gate for the builds of `./uv test`, `./uv check` and `./uv verify` (HANDOFF "Next"
       item 4: today only `./uv build` fails on a GHC warning), with a fault control.
   B13. (before A6 and B12) Split and frozen full gates. Measured 2026-12-19: 39 min = build 6, test 11.5,
       strict 2.5, `./uv check` 19 (oracle-assurance alone 12.5), all in sequence. (a) `./uv check` runs its
       gates from ONE table in Go; a group switch runs a subset; a unit test proves that the groups together
       are exactly the full list, each gate once, so a new gate cannot be left out. (b) Group 1: build, test,
       strict and the check gates that need dist/ or the built objects; group 2: the other check gates.
       (c) A gate script takes a commit id, runs each group in its own clean checkout of that commit, in at
       most two VMs at once, and says PASS only if both groups passed for the same commit; a missing,
       killed or unread result is FAIL. `gates.sh` without arguments keeps doing everything in one
       checkout. No gate is dropped, relaxed or run less often.
   A6. (moved from lane A 2026-12-22, after A5 part 5 is committed and lane-b is rebased on it) WF-05 relay
       quota (measured CGNAT case) and WF-07 signed bootstrap invitations with the Bootstrap Peers and
       Relays modal (flow 5); REVIEW-2026-12-18-v0.7.0.md section 5, FINISH-PRODUCTION-MVP UVS-07,
       UAT-20/21/22. For A6 lane B may edit src/, app/ and test/Test/; the shared docs stay lane A's.
   B14. (owner decision D22-13) Go functions over complexity 8: none left in tools/, and the Go part of
       `./uv check complexity` fails on one (also when gocyclo is missing). Behaviour unchanged: tests of
       a function that has none come first, then the split; one package per file group.
   B12. Early evidence on the current tree: `./uv verify` (the full F* gate) and
       `./uv check oracle-assurance`; record the results in HANDOFF-LANE-B.md. Fix only what lies in
       lane B's files; never relax a gate, never edit a proof. A failure you cannot fix so goes to
       BLOCKED.md with the log path (a killed guest is a failed run).
   When every id is done, write build/test-tmp/goose/DONE.md and stop.
2. Implement code, tests and docs (Lane B docs rule). Checks: host Go tests of tools/ (RULES.md),
   `./uv exec -- bash scripts/dev/devbuild.sh` when Haskell or the build changed, the affected suites,
   and what the package itself requires. All must pass.
3. Write build/test-tmp/goose/pkg-report.md: package id, files changed, tests and why, checks run and
   their results, owner items. When a package is complete (not a part of it), append its id to
   build/test-tmp/goose/lane-b-done.txt. Then stop.
If blocked, write build/test-tmp/goose/BLOCKED.md with the reason and stop.
