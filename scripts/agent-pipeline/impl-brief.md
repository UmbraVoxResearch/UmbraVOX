# goose task (lane A): implement the next MVP work package (no full gates, no commit)
Read and obey build/test-tmp/goose/RULES.md, except: do NOT run full `./uv build`, `./uv test`,
`./uv test secure-mvp-strict` or `./uv check` and do NOT commit (the driver runs the full gates once per
batch of commits; another step commits). Save tokens: read only the files you need; wait for a VM
command with ONE blocking call, e.g.
`timeout 1500 bash -c 'until grep -q "rc=" build/test-tmp/goose/x.log; do sleep 30; done'`, not repeated polls.
0. If the working tree already holds uncommitted changes, they are an unfinished run of the current
   package (a run that ended early, e.g. on a provider error): read `git status` and `git diff`, continue
   and finish it; do not start over. ONE package per run: when it is complete, write the report and
   stop; never start the next package in the same run.
1. Package: the first item of doc/recovery/HANDOFF.md section 3 "Immediately next" that is not lane B's
   (use a brief in scripts/agent-pipeline/packages/ if one exists for it, e.g. WF-09-lock.md). If none
   is left, the next agent-doable open item of doc/recovery/FINISH-PRODUCTION-MVP.md sections 10-12.
   Lane B (a parallel goose, doc/recovery/HANDOFF-LANE-B.md) owns: UVS-BUILD-01 reproducibility of
   dist/ and `./uv release secure-mvp`; the F* SHA512 stall and F* gate (HANDOFF section 3 items 0-1);
   MVP-09 testnet (deferred until the lanes end). Do not take those, and do not edit tools/pkg/dist,
   tools/cmd/umbravox-vm/cmd_dist.go, cmd_release*.go, scripts/dist-*, packaging/ or
   test/evidence/formal-proofs/. Owner-only items (human independent review, T08 release authorization,
   signing, builder qualification, publication): record as owner items, skip. Keep it to what one run
   can finish; leave the rest first in "Immediately next". HANDOFF section 3 must keep the line
   "Lane B (parallel worktree, branch lane-b): doc/recovery/HANDOFF-LANE-B.md"; add it if missing.
2. Implement code, tests and docs (RULES.md "Docs"). Check with `./uv exec -- bash scripts/dev/devbuild.sh`
   (zero errors and warnings), the affected suites (`./uv exec -- bash scripts/dev/suites.sh <suites>`),
   all rc=0, and `./uv check complexity` (max 8). These are the only per-package checks.
3. Write build/test-tmp/goose/pkg-report.md: package id, files changed, tests added/changed and why,
   the checks run and their results, wire/format values open for T01/T03, owner items. Then stop.
If blocked, write build/test-tmp/goose/BLOCKED.md with the reason and stop.
