# How the work is run

For the people and agents who continue the work. [AGENTS.md](../../AGENTS.md) has the build rules and
[HANDOFF.md](HANDOFF.md) the current state. The method used until 2026-12-24, with several lanes and its
measurements, is in [the attic](../../attic/doc/recovery/AGENT-PIPELINE-2026-12-25.md).

## Roles

- The **lead** plans, writes the task for each package, reviews every change (diff, tests, logs), commits, runs the
  full gates and pushes.
- One **coding agent** implements a package in its own worktree and runs its tests. It never commits, pushes or runs
  the full gates. Findings go back to the same agent; a new package gets a new agent.

The goose scripts in `scripts/agent-pipeline/` (`driver.sh`, `driver-b.sh`, `watch.sh`) are not in use.

## Rules

- All work goes to `main`; there are no lane branches. `main` may be ahead of its last full gate run, and HANDOFF.md
  names the last fully gated commit.
- At most two VM jobs at once, one per checkout, each started through `scripts/dev/vmslot.sh`.
- For a change to network, protocol, storage or authorization behaviour the agent first sends a plan of at most 40
  lines: states and limits, who may cause what, attack cases, tests, new wire values.
- A new question is reviewed by several expert agents. The lead decides, records the decision as L22-xx in
  OWNER-DECISIONS.md and reports it.

## Checks for each package

1. Build and the affected suites: `./uv exec -- bash scripts/dev/suites.sh SUITE ...`
2. `./uv check complexity`, `lint`, `format` and `license`
3. The Go tests of `tools/`, when the change touches the tools or a screen text that the test network reads
4. `./uv test secure-mvp-strict`, when menus, status texts or refusals change
5. The affected test-network scenarios on the installed package

A change under the cryptographic paths also updates `doc/assurance-matrix.md`; run `./uv check assurance` after
committing it.

## Full gates

    bash scripts/agent-pipeline/gates-split.sh COMMIT

This runs every gate on a frozen commit in two checkouts (`build/worktrees/split-1` and `split-2`) and takes both VM
places itself, so do not start it through `vmslot.sh`. It takes about 50 minutes. The verdict is in
`build/test-tmp/goose/gates-split-result.txt`. Run it for a release candidate and after a larger group of changes.
