
## Lane B (overrides the sections above where they differ)
A second goose (lane A) works at the same time in the main checkout on the Haskell application
(src/, app/, test/Test/, the shared docs). You are lane B, in the worktree build/worktrees/lane-b of
the main checkout, on branch lane-b. Your VM size is `UMBRAVOX_VM_MEM_MB=8192 UMBRAVOX_VM_CORES=2`.
- Before EVERY `./uv` command run `bash scripts/agent-pipeline/vmwait.sh` (it returns when the host
  has room for your VM). Never run `./uv vm build-image`, `build-runtime-image`, `clean`,
  `vm clean-image` or `vm sparsify`: build/vm/image is shared with the main checkout. For B8-B10 only,
  `./uv vm build-seed`, `build-testnet-image` and `vm testnet` are allowed here: first check that this
  worktree's build/vm/builder-image, nix-cache.qcow2 and testnet-image are its own (never symlinks
  into the main checkout). The disk preflight must pass; if it refuses, BLOCKED.md with its numbers.
  Never delete or replace anything of the main checkout.
- Your files: tools/, scripts/, packaging/, nix/ (only for your package), and for package B2 the
  F* files its brief names. Do not edit src/, app/, test/Test/, UmbraVox.cabal or test/shards.txt
  unless the package cannot be done otherwise; then say why in the report.
- Docs: do NOT edit doc/recovery/HANDOFF.md, doc/CHANGELOG.txt, doc/TODO.txt,
  attic/doc/recovery/MVP-IMPLEMENTATION-STATUS.md, doc/recovery/MVP-00-THREAT-MODEL.md or doc/QUICKSTART.md
  (lane A owns them). Keep attic/doc/recovery/HANDOFF-LANE-B.md current in every commit instead: a dated
  State entry per package (what you ran, the results), lane B's Next, and the CHANGELOG/TODO/status
  lines that belong in the shared docs (folded in when the lanes end). Docs of your own area
  (doc/BUILD-PATHS.md, doc/VERIFIED-C.md, the F* ledger, doc/recovery/TESTNET.md,
  doc/recovery/MVP-09-ACCEPTANCE-REGISTER.md) you update directly.
- "Commit and push": commit on lane-b (steps 1-4 and 6). Never push, merge or rebase: lane A's driver
  moves your commits to main before its full gates, and lane B's driver rebases lane-b.
