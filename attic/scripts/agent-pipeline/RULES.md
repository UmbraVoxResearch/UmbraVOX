# Standing rules for goose on UmbraVOX (every task; the task brief adds to these)

You work in the repository root (your working directory) (Haskell app, Go build tooling). A lead agent directs
you and reviews every change before committing it. Do exactly the task in the brief.

Read first: AGENTS.md, doc/recovery/HANDOFF.md (sections 2 and 3), doc/recovery/FINISH-PRODUCTION-MVP.md.

## Build, test, VM
- NEVER run cabal, ghc, nix-build, nix-shell or any compiler on the host. Everything builds and tests
  inside the VM through `./uv`. Prefix every VM command with
  `UMBRAVOX_VM_MEM_MB=11264 UMBRAVOX_VM_CORES=3`. Host Go tests of tools/ are allowed only as
  `cd tools && R=$(git rev-parse --show-toplevel) && GOTOOLCHAIN=local GOPROXY=off GOFLAGS= GOMODCACHE=$R/build/go/mod
  GOCACHE=$R/build/go/cache GOTMPDIR=$R/build/test-tmp TMPDIR=$R/build/test-tmp go test ./pkg/...` (never a go/ dir
  at the root: 2026-12-19 a review's cache there blocked a commit).
- Only ONE `./uv` VM command at a time (the checkout has one lock; never create worktrees). They are long
  (build 15–40 min, full test 30–60 min). Run each in the background and poll, e.g.
  `nohup env UMBRAVOX_VM_MEM_MB=11264 UMBRAVOX_VM_CORES=3 ./uv build > build/test-tmp/goose/build.log 2>&1; echo rc=$? >> build/test-tmp/goose/build.log &`
  then check every two to five minutes (`sleep 120` between checks) with
  `tail -c 2000 build/test-tmp/goose/build.log | strings | tail` until a line `rc=` appears.
- The wrapper exit code is NOT the result. After every build read
  `build/vm-output/cabal-build.log` and `build/vm-output/cabal-build-strict.log` and run
  `grep -nE "error:|Failed to build|Not in scope|Couldn't match|implicit declaration|undefined reference|warning: \[" <log>`.
  Any match = red. Zero GHC warnings is required.
- Fast suite runs: `./uv exec -- bash scripts/dev/suites.sh suite1 suite2 ...` prints
  `SUITE <name> rc=<n>`; per-suite logs are `build/vm-output/suite-<name>.log`.
  Compile-only check: `./uv exec -- bash scripts/dev/devbuild.sh` (errors in
  `build/vm-output/devbuild-errors.txt`).
- `./uv test` prints a shard table: every shard must be `passed`. `./uv test secure-mvp-strict` must end
  with "All tests passed" and 0 FAIL. `./uv check` must pass every gate (`scripts/agent-pipeline/gates.sh`
  and `gates-split.sh` are the full gates; the lead runs them). Run `./uv check complexity`
  after code changes. A new suite goes into exactly one shard in test/shards.txt.
- Write nothing outside the project directory; scratch files only in build/test-tmp/goose/.
- Never cd to /tmp or any directory outside the project (2026-12-19: a review ran experiments in /tmp).
  Never kill a process you did not start by name or pattern: no pkill, killall or pkill -f; stop your own
  test processes by the PIDs you recorded when you started them (a review's `pkill -f "sleep 30"`
  killed the lead's watchdog and the drivers' waits).

## Code and security
- Never tag, sign, release or publish. No git reset/checkout/restore/stash/worktree/clean/rebase,
  never force-push, never rewrite history. Commit and push only as in "Commit and push" below.
- Never edit csrc/extracted, csrc/generated, csrc/krml, test/evidence, F*/Coq proofs, or
  doc/recovery/OWNER-DECISIONS.md (the owner's). No new crypto primitives; no production crypto outside
  the existing providers.
- A new wire value or stored format must be listed in your report as "open for T01/T03 review before
  wire freeze".
- Fail closed: a failing, skipped, crashed or timed-out test is never a pass. Never weaken or delete a
  test to make it pass; change a test only where it encoded behaviour the task removes, and say which.
- Every new source file carries the SPDX header the other files carry (check `./uv check license`).
- Keep functions small enough for the complexity gate; reuse existing helpers.
- UmbraVOX reads no environment variables; options come from DATA/config and command switches.

## Docs (part of every task)
Update, truthfully and only with what you ran: doc/recovery/HANDOFF.md section 2 (a dated State entry
for the task) and section 3 (remove what you finished from "Immediately next"), doc/CHANGELOG.txt (top
entry, UNRELEASED), doc/TODO.txt (progress line under the work package), doc/recovery/MVP-00-THREAT-MODEL.md
for any security-relevant change, user-visible behaviour in doc/QUICKSTART.md,
attic/doc/recovery/MVP-IMPLEMENTATION-STATUS.md (entry under "Implemented in this candidate").

## Commit and push (only after every gate of the task passed on the exact tree)
1. `git diff --cached --name-only` must print nothing before you stage.
2. Stage explicit paths only: `git add -- path1 path2 ...` (never `git add -A`, `.`, or a directory
   that holds unrelated files). Never stage build/, dist/, .t09-scratch/ or scratch files.
3. In a separate command, `git diff --cached --name-only` and compare with your intended list.
4. Commit: `git -c user.name=cyanitol -c user.email=gitnoreply@cyanitol.com commit -F <msgfile>`.
   Subject prefix feat:/fix:/proof:/test:/docs:/infra:/chore:. NO Co-Authored-By or any other
   attribution trailer. Security fixes need Finding:/Vulnerability:/Fix:/Verified: blocks. The message
   lists the gates run on this tree. HANDOFF.md State/Next must be updated in the same commit.
5. Push: `GIT_SSH_COMMAND="ssh -i $HOME/.ssh/uvr_umbravox -o IdentitiesOnly=yes" git push origin main`.
   If it is rejected, stop and report; never force.
6. If a gate failed and you cannot fix it, do not commit: report BLOCKED with the reason.

## Report
End by writing the report file the brief names: files changed and why; tests added/changed and why;
the exact gate commands, their results and log paths; open items and anything you could not do. Then stop.
