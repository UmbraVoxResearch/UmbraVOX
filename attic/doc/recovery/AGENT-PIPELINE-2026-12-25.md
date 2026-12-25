# Agent pipeline: how the MVP work is run (living document)

Owner direction (2026-12-18; worker changed 2026-12-22, next section): Claude directs and reviews; goose (a
CLI agent) does the development; use
as few lead tokens as possible; maximise wall-clock speed without wasting machine time. This file is
the method, so any agent can continue it. The scripts and briefs it names are in
`scripts/agent-pipeline/` (tracked); the helpers they call are in `scripts/dev/` (tracked).

## Current worker: Claude Sonnet agents (owner direction 2026-12-22)

The z.ai usage is exhausted. Until the owner says it is available again, do not start goose or the
drivers (`driver.sh`, `driver-b.sh`, `watch.sh`). The rules, the work queues, the two tiers of checks and
the full gates (`gates-split.sh`, below) stay in force; only who does the work changes:

| Who | Does | Model |
|---|---|---|
| Lead agent | plans, writes the task briefs, reviews every package (diff, tests, logs) before it is committed, commits, runs `gates-split.sh`, integrates the lanes, pushes, handles blocked work | Claude Opus |
| Coding agent, one per lane | implements one package, fixes the lead's findings, runs the VM checks; never commits, pushes or runs the full gates | Claude Sonnet 5.6 at low effort (owner, 2026-12-22), a subagent of the lead's session |

- Both lanes are worktrees: lane A `build/worktrees/lane-a` (branch `lane-a`, 11264 MB, 3 cores), lane B
  `build/worktrees/lane-b` (branch `lane-b`, 8192 MB, 2 cores), each with its own build cache and the
  dev image shared by symlink. The main checkout runs no job. Two VM jobs at most, one per checkout.
- A coding agent reads AGENTS.md, `RULES.md` (lane B also `RULES-lane-b.md`), its queue item and the
  task the lead gives it. "goose" in those files means the coding agent. Its scratch files, logs and report
  are in `build/test-tmp/agents/` of its worktree (`<package>-report.md`).
- Every package also runs, on the final tree, `./uv check lint`, `format` and `license` (seconds, no VM), and
  all Go tests of `tools/` (host, project-local caches as in `uv`) when it touches `tools/`, a menu, a prompt or
  a screen text the test-network harness reads. No gate runs the Go tests (lesson of 2026-12-22).
- Findings go back to the same agent, which still has the context. A new package gets a new agent.
- Per batch of about 3 commits: lane B's commits are cherry-picked onto `lane-a`, then
  `bash scripts/agent-pipeline/gates-split.sh <commit>` (not under `vmslot.sh`) runs the full gates on that
  commit, and only if it says PASS the lead pushes exactly that commit to `origin/main` as a fast-forward
  (`git push origin <commit>:main`, never forced). Then lane B rebases onto it. Coding may go on meanwhile.

Time-saving rules (owner approval 2026-12-22). Measured on lane A over 22.5 h: writing packages 42%, fix
rounds 21%, full gates 16%, reviews 14%, other 7%. A quick build VM lives 32-121 s, so the coding time is
mostly the agent's, not the VM's.

- Every gate still runs on every batch of about 3 packages and in full on the release candidate. The gates
  are split over two VMs and run on a frozen commit (B13, `gates-split.sh`): each group has its own checkout
  (`build/worktrees/split-1`, `split-2`; created when missing, build caches kept), takes one of the two VM
  slots and, with one slot free, runs after the other. While both groups run, no coding VM job can start.
  - Group 1 (11264 MB, 3 cores): `./uv build`, `./uv test`, `./uv test secure-mvp-strict`,
    `./uv check --group 1` (isa-baseline and dist, which read what the build left).
    Measured 2026-12-22 on 16eb2780: 40.5 min (build 17, test 18, strict 3, isa-baseline 2.5).
  - Group 2 (8192 MB, 2 cores): `./uv sbom`, then `./uv check --group 2`, every other gate of the full run.
    The `sbom` gate fails on a missing or unreadable SBOM and on one that differs from the checkout, so both
    gate scripts generate it first, as a step that can fail. Measured in the same run, both VMs
    working: 40 min (oracle-assurance 16, warning-gate 9, complexity 7.5, extracted-drift 5, generated-drift 2).
  - The whole run took 41 min; `gates.sh` in one checkout took 62 min on 3ab3b934 with the lanes using the other
    VM. The 39 min of 2026-12-19 had no warning-gate and an idle host.
  - `./uv check` without arguments is still every gate; all come from one table
    (`tools/cmd/umbravox-vm/check_gates.go`) whose tests fail if a gate is in no group or in two.
  - The verdict is `build/test-tmp/goose/gates-split-result.txt` of the checkout the script is run from:
    PASS only if both groups passed every step for that commit in this run. `gates.sh` without arguments
    still does everything in one checkout. `bash scripts/agent-pipeline/test-gates-split.sh` tests the
    verdicts without a VM.
- Design first: for a package that adds network, protocol, storage or authorization behaviour the agent
  sends the lead a plan of at most 40 lines before it writes code: states and limits, who may cause what,
  the attack cases, the tests, new wire values. A5 part 4 needed five review rounds without one.
- A7-A9 build every new or changed screen to the A10 rules from the start (80x24 without clipping, narrow
  fallback, keyboard and mouse paths doing the same, monochrome, long values), each with a render test at
  80x24. A10 then covers only the older screens.
- Lane D (`build/worktrees/lane-d`, D22-15) does only the Go rewrite B14: host Go tests, hardly any VM.
  The lead works in `build/worktrees/lead` (branch `lead`): decisions, combining the lanes by cherry-pick,
  and the commit that the full gates run on. Never commit in a lane's checkout while its build runs: the
  build stops with "the source changed during the build".
- Three coding lanes, still two VMs (owner approval 2026-12-22): lane C is `build/worktrees/lane-c` (branch
  `lane-c`, 8192 MB, 2 cores). EVERY VM job of every lane is started through `scripts/dev/vmslot.sh`, which
  holds one of two host-wide slots and waits while both are taken.
- Lane A: the rest of A5, then A9. Lane B: B11, B13, A6, B12. Lane C: A7, then A8. A10 goes to the lane that
  is free last. The lead rebases the lanes on each other's commits after every reviewed package.
- Lanes B and C do not edit HANDOFF, CHANGELOG, TODO, the status register, the threat model or QUICKSTART;
  they keep `attic/doc/recovery/HANDOFF-LANE-B.md` and `attic/doc/recovery/HANDOFF-LANE-C.md` with the lines to fold in, and the lead folds them.

The sections below describe the goose pipeline as it ran from 2026-12-18 to 2026-12-19.

## Roles

| Who | Does | Model |
|---|---|---|
| Lead agent (Claude) | writes and corrects briefs, spot-checks reports and `git log`, handles `BLOCKED.md`, keeps this file true | Claude |
| goose `impl` | implements one work package: code, tests, docs; runs the fast checks | z.ai GLM-5.4, effort high |
| goose `fix` | fixes failing checks or blocking review findings (root cause, never weakens a test) | GLM-5.4, high |
| goose `review` | read-only review of the change: correctness, authorization bypasses, weakened tests, rule violations | GLM-5.4, medium |
| goose `commit` | stages explicit paths, commits as `cyanitol` (no attribution trailer), never pushes | GLM-5.3-flash, low |
| `gates.sh` | the full gates, no model tokens; judged from the real logs (`gates-split.sh`: the same on a frozen commit, two VMs) | none |
| driver | chains the above, integrates lane B, pushes after the full gates | none |

Provider: `zai_coding_plan` for both models (the `custom_z_ai` provider failed a probe on 2026-12-18).
The rules every goose run obeys are `scripts/agent-pipeline/RULES.md` (copied by the driver to
`build/test-tmp/goose/RULES.md`); they restate AGENTS.md for goose (VM-only builds, zero warnings, log
checks, no edits to generated/extracted C or proofs, fail closed, docs in every package).

## Two tiers of checks (the methodology)

The first driver ran the full gates (`./uv build`, all 158 suites, `./uv test secure-mvp-strict`,
every `./uv check` gate) after every package and again after every fix and every review fix. That cost
hours of VM time per package and is what made a larger machine seem necessary. It was wrong. Measured
2026-12-18 (phase 0 of S08): an incremental build, the three affected suites and the complexity gate
took 8 minutes.

1. **Per package (fast, inside `impl` and `fix`):** `./uv exec -- bash scripts/dev/devbuild.sh` (zero
   errors and warnings), the affected suites (`./uv exec -- bash scripts/dev/suites.sh <suites>`) and
   `./uv check complexity`. Then the review, then a local commit.
2. **Per batch (full, `gates.sh`):** every `BATCH` (default 3) local commits, the full gates run once on
   the exact tree. Only a batch that passes is pushed. A failure goes to `fix`, its fix is reviewed and
   committed, and the gates run again (three attempts, then `BLOCKED.md`).

Consequence (recorded trade-off): every pushed tree passed the full AGENTS.md gates; a commit inside a
batch passed only the fast checks. `BATCH=1` restores per-commit full gates at the old cost.

## Two lanes (owner approval 2026-12-18)

One checkout runs one VM job at a time, so parallel work needs a second checkout (AGENTS.md "Two VM
jobs at once"). Two lanes is the limit of the current host (5 vCPUs, 23 GB).

| | Lane A | Lane B |
|---|---|---|
| checkout | main checkout, branch `main` | worktree `build/worktrees/lane-b`, branch `lane-b` |
| driver | `scripts/agent-pipeline/driver.sh` | `scripts/agent-pipeline/driver-b.sh` |
| work | the lane A work queue A1-A12 of `REVIEW-2026-12-18-v0.7.0.md` section 5 (since 2026-12-19; it holds the former "Immediately next" items), then FINISH-PRODUCTION-MVP sections 10-12 (Haskell app) | its own list in `impl-brief-b.md`: B1 UVS-BUILD-01 reproducibility and `./uv release secure-mvp`; B2 the F* SHA512 stall and F* gate; B3 launcher; B4 PIE/full RELRO; B5 SBOM/licenses in the package. MVP-09 testnet waits until the lanes end (it needs many VMs) |
| VM | 11264 MB, 3 cores | 8192 MB, 2 cores, after `vmwait.sh` |
| shared docs | owns HANDOFF, CHANGELOG, TODO, status register, threat model, QUICKSTART | writes `attic/doc/recovery/HANDOFF-LANE-B.md` instead; folded into the shared docs when the lanes end |
| push | after the full gates on each batch | never; lane A's driver cherry-picks `lane-b` into main before its full gates; lane B's driver rebases `lane-b` onto main between packages |

Lane B never runs image builds or `./uv clean` (the dev image is shared through a symlink; AGENTS.md).
A cherry-pick that does not apply is skipped and left for lane B's rebase; a rebase that does not apply
stops lane B with `BLOCKED.md`.

## Running it

```bash
# lane A (waits first for a goose run named in build/test-tmp/goose/vm-wait-for, if any)
bash scripts/agent-pipeline/driver.sh 40 >> build/test-tmp/goose/driver.log 2>&1 &
# lane B (creates the worktree if missing)
bash scripts/agent-pipeline/driver-b.sh 20 >> build/test-tmp/goose/driver-b.log 2>&1 &
```

- Reports: `build/test-tmp/goose/report-<commit>.md` (lane A) and the same path under the worktree
  (lane B); goose transcripts `log-<step>-<time>.txt`; full-gate logs `gate-*.log`, result
  `gates-result.txt`, failure excerpts `gates-fail.txt`.
- Stop conditions: `BLOCKED.md` in the lane's `build/test-tmp/goose/`, an `impl` run that changes
  nothing or ends without `pkg-report.md`, a commit or push that does not complete, the run limit;
  lane B also stops on `DONE.md`.
- Provider errors (z.ai stream/network errors, 5xx) end a goose run; the driver starts it again (4 tries,
  2 min apart). z.ai quota exhaustion ("Usage limit reached", 2026-12-19) is retried every 15 min for up
  to 12 h with a heartbeat file (`quota-wait`) for the watchdog; the full gates need no model and still
  run and push. A dirty tree without `pkg-report.md` is an unfinished package: the next
  `impl` run continues it and never commits it half done (2026-12-18: the S08 run died on a z.ai
  stream decode error and left `Config.hs`/`Startup.hs` half changed). One package per run.
- To unblock: read `BLOCKED.md` and the last `log-*.txt`, correct the brief or the tree, delete
  `BLOCKED.md`, start the driver again. A dirty tree at start is reviewed and committed first.
- Stop a lane: kill its driver, then its `goose run` process, then `scripts/dev/stopvm.sh` for a VM
  (run in the lane's checkout).
- Package briefs for larger items go in `scripts/agent-pipeline/packages/` (e.g. `WF-09-lock.md`);
  the implement brief uses one when it exists.
- Owner-only items (independent review, T08 release authorization, signing, builder qualification,
  publication) are recorded as owner items and never attempted.

## Lead agent checklist

The owner requires the lead to watch the lanes until the work completes (2026-12-18), without
wasting tokens or leaving shells behind:

- Always keep `bash scripts/agent-pipeline/watch.sh A B` running in the background beside the drivers.
  It exits with a reason when a lane needs attention (driver gone, `BLOCKED.md`, nothing written for
  90 min, a stopped pipeline process); act on it and start it again. Never poll in between.
- Shells: exactly one background shell per driver plus the watchdog. After stopping anything, check
  that no stopped (`T`) or wrapper shell of it is left: a stopped wrapper holding a goose command line
  kept the lanes waiting for 1 h 45 min on 2026-12-18. Never `pkill -f` a pattern your own command
  line contains.
- On a driver exit: `tail build/test-tmp/goose/driver*.log`, `BLOCKED.md`, `git log --oneline -5`.
- Spot-check a pushed batch: the reports and `gate-*.log` against the commit messages.
- Keep this file, the briefs and `RULES.md` in step; change them in a commit like any other source.
