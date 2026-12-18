# Handoff, lane B (parallel worktree `build/worktrees/lane-b`, branch `lane-b`)

Lane B of the agent pipeline (`doc/recovery/AGENT-PIPELINE.md`). Lane B does not edit the shared docs
(`HANDOFF.md`, `CHANGELOG.txt`, `TODO.txt`, the status register, the threat model, `QUICKSTART.md`);
every lane B commit updates this file instead, and its entries are folded into the shared docs when the
lanes end.

## State

- 2026-12-18: lane created from `main`; no package started.

## Next (lane B, in order)

1. B1. UVS-BUILD-01: reproducibility check of `dist/` (two builds, equal digests) and
   `./uv release secure-mvp` consuming `dist/`.
2. B2. F* SHA512 stall (HANDOFF section 3 items 0-1), then the F* gate on the repaired modules, the 7
   KAT modules and a complete `./uv verify`.
3. After the lanes end (not lane B's while lane A runs): MVP-09 test network.

## Lines for the shared docs (to fold in)

(none yet)
