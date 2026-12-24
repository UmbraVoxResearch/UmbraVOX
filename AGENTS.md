# Agent Development Guide

## Binding 2026-12-18 production completion amendment

The first production MVP is Linux x86-64 terminal, live one-to-one text, locally generated identity, accepted/pinned contacts with separate optional independent verification, unified signed card/QR/link and explicit requests, reciprocal discovery, opt-in LAN/DHT, automatic permitted direct/relay, simple settings, replaceable signed bootstrap and no central registry. Normal product builds must generate validated distributables for every supported target in repository-root `dist/`, without automatically publishing. The later decisions supersede conflicting earlier first-MVP UX/authorization instructions; D06-C, prior technical/assurance rules, deferred scope and all original charter goals remain. Read [START-HERE.md](START-HERE.md), [agent completion prompt](doc/recovery/agent-prompt.md), and [FINISH-PRODUCTION-MVP.md](doc/recovery/FINISH-PRODUCTION-MVP.md). All UVS and applicable AT/UAT gates are required. Normal `./uv build` output contract is `dist/` for all supported targets, with packages constructed in approved VMs; development packages are not authorized releases. The implementation is OPEN. Do not bypass the existing instructions below.

Instructions for AI agents working on UmbraVOX. All build, test, and
verification MUST happen inside NixOS VMs. The host system's nix store
should never be touched by compilation.

**Picking up work:** read [doc/recovery/HANDOFF.md](doc/recovery/HANDOFF.md) first: current
state, what is in progress (including uncommitted work), the next actions in order and the
recipes. **Keep it current:** every commit that changes the state of the work (a result, a
decision, a job started or finished, a finding) updates its "State" and "Next" sections, so
another agent can continue at any point from a clean checkout.

**Recovery precedence:** read [doc/SECURE-MVP.md](doc/SECURE-MVP.md) first.
Read [owner decisions](doc/recovery/OWNER-DECISIONS.md), [usable MVP design](doc/recovery/USABLE-MVP.md)
and [work orders and acceptance](doc/recovery/EXECUTION-AND-ACCEPTANCE.md).
D01–D11 are APPROVED: independent decentralized DHT plus optional private
rendezvous/project service, encrypted persistent identity/contacts, live direct
and group text (S1/S2, 2026-12-15: groups and the rendezvous service follow after the first MVP,
excluded from its profile). D06-C (2026-12-15): HACL*-first to the production MVP (portable `Hacl_*` only,
independent non-HACL* oracle each), ML-KEM-768 on portable mlkem-native (T13: memory safety proved,
correctness tested), our own extraction of AES-256-GCM and SHA-256 before it (VRF and scrypt after
it, T14/T15), and of all twelve after it, each replacing the third-party code only at parity.
Read [crypto extraction](doc/recovery/CRYPTO-EXTRACTION.md), [network/group](doc/recovery/NETWORK-AND-GROUP.md)
and [continuation](doc/recovery/POST-MVP.md). No production crypto outside D06-C.
Technical decisions T01–T08 require evidence and review; existing primitive/spec/proof
approval rules remain. Discovery never authenticates identity. Do not enable unsafe
legacy paths. Continue all original goals after MVP; retain active/deferred history.
Direct host build/test and explicit host image builds are disabled. Hosted
bootstrap-only Go tests are permitted; native macOS/Windows lanes are
informational research lanes, not application release evidence. No skipped
required gate is a pass. Do not run simultaneous VM jobs in one checkout (a second job runs in a
second worktree: "Two VM jobs at once" below).

## MANDATORY: Use the Build System

**All development, testing, and verification by agents MUST use `./uv`.**
Agents must NOT run `cabal`, `ghc`, `nix-build`, `nix-shell`, or any
compiler/build tool directly. The build system exists to catch issues
early — bypassing it means problems are discovered late or not at all.

After ANY code change, verify it works:
```bash
./uv build                # Compiles in VM — catches build errors
./uv test                 # Runs tests in VM — catches regressions
./uv check                # Runs lint/format/license/complexity/isa-baseline/generated-headers/extracted-drift/provenance/workflows/mvp-reachability gates
```

After infrastructure/nix changes, verify the full pipeline:
```bash
./uv vm build-image       # Builds dev VM image — catches nix/disk issues
./uv dev                  # Boots VM — catches boot/service issues
```

**Never assume a change works without testing it through `./uv`.** The
build system enforces VM isolation, correct toolchain versions, network
policy, and disk space checks. Bypassing it leads to broken builds that
only surface when users try to build.

## Host Prerequisites

The **only** tools needed on the host:
- **qemu** (`qemu-system-x86_64` with KVM support)
- **bash**, Go 1.26, qemu-img, genext2fs and tar (`./uv` bootstraps Go tooling)
- **curl** (for downloading the seed VM image on first run)

No GHC, cabal, GCC, or other toolchain required. Everything compiles
inside NixOS VMs. Nothing is written outside the project directory.

## Host Filesystem Isolation

**Rule: Nothing writes outside the project directory.**

Zero writes outside the project directory. No exceptions -- not even
during bootstrap. The seed VM image is downloaded (not built on host),
and all nix compilation happens inside VMs.

- Build artifacts: `dist-newstyle/`, `build/`
- Cabal store: `dist-newstyle/cabal-store/` (NOT `~/.cabal/`)
- Go cache: `build/go/mod/`, `build/go/cache/` (NOT `~/go/`)
- Test temp files: `build/test-tmp/` (NOT `/tmp/`)
- VM scratch: `build/vm/` (NOT `/nix/store/`)
- App data (dev): `.umbravox-data/` (NOT `~/.umbravox/`)

Run the client with `--data .umbravox-data` to keep runtime data
project-local. UmbraVOX reads no environment variables (owner decision S2,
2026-12-18): its options come from `DATA/config` (or `--config FILE`) and
command switches (`umbravox --help` lists them).

## Bootstrap Flow

On first `./uv vm build-image`:
1. Downloads pre-built builder VM image from GitHub release (~300MB)
   + SHA-256 verification against the sidecar and, for the default seed,
     against the hash pinned in source (`builderSHA256Default`)
2. If download fails: stop and provision a verified builder image; no implicit host Nix
3. Boots the builder VM, which downloads packages from cache.nixos.org
   and builds the full dev VM image natively (mke2fs -d, no cptofs/LKL)
4. Extracts compressed result via 9p share, decompresses on host
5. Caches the builder image at build/vm/builder-image/

### Publishing a new builder seed

Seeds are self-hosted: the published seed builds its own successor inside
the builder VM, never on the host. Seeds are published as seed-only
prereleases tagged `seed-YYYY.MM.DD` (precedent `seed-2026.05.24`), never as
application releases and never overwriting an existing release. The default
seed is `seed-2026.12.05` (`builderVersionDefault`): the first self-hosted
one, built by `v0.5.0` and published 2026-12-11 (M40.80).

```bash
UMBRAVOX_BUILDER_UNRESTRICTED=1 ./uv vm build-seed   # needed only with the v0.5.0 seed, which has no proxy routing; logged bootstrap use
./uv vm build-image && ./uv vm build-runtime-image   # exercise the new seed before publishing (restricted path)
./uv vm seed-pack                     # build/release/umbravox-builder.img.gz + .sha256
GH_TOKEN=<token with contents:write> ./uv vm seed-publish seed-YYYY.MM.DD
```

Without a token (how `seed-2026.12.05` was published): push the packed seed
on a branch named `seed-upload-<tag>` holding the file in parts under
100 MiB (`parts/umbravox-builder.img.gz.part-*`), `manifest.sha256` (the
sidecar) and `target.txt` (the commit the tag names).
`.github/workflows/publish-seed.yml` reassembles it, checks the SHA-256,
attaches both assets to a seed-only pre-release and deletes the branch.
Nothing is built on GitHub, and an existing release or asset is never
replaced. Delete the local parts afterwards: GitHub keeps the pushed
objects until its own cleanup.

A locally built seed is recorded as such (`build/vm/builder-image/version`),
so the checkout that built it needs no `UMBRAVOX_BUILDER_VERSION`.

Then set `builderVersionDefault` in `tools/cmd/umbravox-vm/cmd_image.go`
to the published tag and `builderSHA256Default` in the same file to the
SHA-256 of the published asset, and commit. Until the asset exists, fresh checkouts
must still bootstrap from the previous release, so the default only moves
after publication.

### Disk Usage

Everything `./uv` writes lives under `build/` (gitignored). Sizes are bytes
on disk as `./uv vm info` reports them; raw images are written sparse, so
their apparent size is larger (the 29GB dev image occupies about 10GB).

| Path | On disk | What it is | Regenerable |
|------|---------|------------|-------------|
| `build/vm/image/nixos.img` | 9.9GB (29GB apparent) | dev VM image (`./uv build/test/verify/exec/dev`) | `./uv vm build-image`, ~60 min cold (59 measured) |
| `build/vm/builder-image/nixos.img` | 1.7GB (3.8GB apparent) | builder seed: downloaded `seed-2026.12.05`, or one built here (`./uv vm build-seed`) | re-downloaded on demand |
| `build/vm/nix-cache.qcow2` | ~5GB (≤52GB during a cold dev build) | builder scratch: nix store, database and build dirs | a real cache with a seed built from `nix/vm-builder.nix` (trimmed before poweroff, 30GB budget); removed after every build with `v0.5.0`; `./uv vm clean-image --scratch` |
| `build/vm/runtime-qemu-image/nixos.img` | 836MB (1.6GB apparent) | runtime image for `./uv run` | `./uv vm build-runtime-image`, ~20 min (needs a seed with build-target support) |
| `build/vm/build-cache.qcow2` | ≤4GB | cabal store cache for dev VM runs | `./uv clean` |
| `build/vm/tmp/` | ~0 | per-run source disks and overlays | swept at the start of every VM command |
| `build/vm-output/` | ≤ image archive | 9p share: image archive during extraction, exec logs, one-word control files (`build-target`, `builder-network`, `run-mode`) | `./uv vm clean-image --output` |
| `build/vm-output-history/` | ~12MB | the last 20 rotated output directories | pruned automatically; `./uv clean` |
| `dist-newstyle/`, `build/go/` | ~1GB | Haskell build dir, Go modules/cache | `./uv clean --all` |

The tooling enforces what a cold build once violated (M40.73: the host ran
full during an image build that the "35GB free" preflight had passed):

- **Itemised preflight.** `./uv vm build-image` prints what the build needs
  (scratch, image, archive, margin: ~82GB cold dev, ~74GB cold runtime) and
  refuses to start without it. A cold dev build peaks at 52GB of scratch.
- **Watchdog.** The builder VM is aborted when host free space drops below
  4GB or its scratch disk passes 80GB; the guest cannot see the host.
- **The scratch disk is not a cache with the v0.5.0 seed.** Its nix database
  lives on the per-boot overlay, so every build re-fetches the 790 paths and
  re-builds the 286 derivations on top of the old files (measured), and the
  file only grows. It is therefore removed before and after every image
  build, failed or not (`--keep-scratch` keeps it).
- **With a seed built from `nix/vm-builder.nix` it is a real cache.** The
  database lives on the scratch (`/nix-scratch/nix-var`), the seed builds
  the flake package named in `build-target`, deletes its spent result
  through nix and runs `fstrim` before poweroff, and the host attaches the
  disk with `discard=unmap`. Measured 2026-12-05 (M40.74): a runtime-image
  rebuild then builds one derivation and downloads nothing, and the qcow2
  shrank from 6.3GB at its peak to 4.6GB. A cache over 30GB on disk is
  discarded instead.
- **Restricted network.** Behind the allowlist the guest can only reach the
  host-side proxy; the seed routes nix through it from `builder-network`
  (Nix 2.34 has no proxy setting; the daemon follows the standard proxy
  variables). `UMBRAVOX_BUILDER_UNRESTRICTED=1` removes the allowlist and
  tells the seed to go direct; bootstrap only, never for a candidate.
- **Sparse images.** Decompression goes through a zero-skipping writer;
  `./uv vm sparsify` hole-punches images written before that.
- **One build, one target.** `build-runtime-image` refuses on the v0.5.0
  seed, which can only build the dev image; each image is extracted into its
  own directory.

Never delete a cache by hand while a `./uv` command runs: the per-checkout
flock is what makes the tmp sweep and the budget removals safe.

## VM-First Development

**Rule: Never compile on the host.** Use VMs for all:
- Haskell builds (`cabal build`, `cabal test`)
- C compilation (generated crypto code)
- F* verification (`fstar.exe`)
- Coq proofs (`coqc`)
- Signal-Server (Maven/Java)

### Go Bootstrap Exceptions

Two Go compilations are permitted on the host — both are bootstrap
prerequisites that must exist before any VM can boot:

1. **`umbravox-vm`** (`uv` line 13): The orchestration binary compiled by
   the bootstrap wrapper. This is the chicken-and-egg case: no VM can
   start without `umbravox-vm`, so it must be built on the host. Uses
   `-trimpath -ldflags="-s -w"` for reproducibility.

2. **`vm-init`** (`tools/pkg/disk/source.go:68`): Cross-compiled
   (`CGO_ENABLED=0 GOOS=linux GOARCH=amd64`) on the host and embedded
   into the source disk image. The source disk must be created before the
   VM boots, so this binary cannot be built inside the VM it will run in.
   Static, stripped, with `-trimpath`. Falls back to a shell script if
   the cross-compile fails.

All other Go tool binaries (`vm-signal`, `vm-smoke`, `signal-test`,
`fstar-eval`, `release`, `test-coqprime`) should be compiled inside the
dev VM, which has Go in its toolchain. The on-demand host builds in
`cmd_image.go` and `cmd_buildtest.go` are technical debt to be migrated.

### CRITICAL: Always Use `./uv` Commands

**Never run `cabal build`, `cabal test`, or `nix-shell --run` directly.**
Always use `./uv` commands, which route through `vm_or_local` to ensure
builds happen inside the VM.

```bash
# CORRECT — uses VM via ./uv
./uv build               # Build in VM
./uv test                # Test in VM
./uv verify              # F* verification in VM

# WRONG — bypasses VM isolation
nix-shell shell.nix --pure --run "cabal build all"   # ← NEVER DO THIS
cabal build                                           # ← NEVER DO THIS
```

This applies to AI agents as well. When verifying that code compiles,
agents MUST use `./uv build` (or the VM exec path), never direct
`cabal build` invocations. Direct builds on the host:
- Touch the host nix store (policy violation)
- May use different toolchain versions than the VM
- Bypass VM network isolation
- Can leave stale `dist-newstyle/` state that breaks subsequent builds

### CRITICAL: Never Run nix-build on the Host

**All nix-build operations happen inside the builder VM, not on the host.**

This includes building VM images, runtime images, and any nix derivation.
The legacy `--on-host` option is disabled during recovery. Hosted seed-image
factory is a temporary quarantined research exception, not release assurance.

```bash
# CORRECT — builds inside the builder VM
./uv vm build-image              # Dev VM image
./uv vm build-runtime-image      # Lightweight QEMU runtime image

# WRONG — touches the host nix store
nix-build nix/vm-image.nix       # ← NEVER DO THIS
nix-build nix/vm-runtime.nix     # ← NEVER DO THIS
nix-shell --run "..."            # ← NEVER DO THIS
```

The builder VM has nix daemon + network + scratch disk. It downloads from
cache.nixos.org and builds images natively. Results come back via the 9p
output share. The host nix store is never written to.

**Agents: when iterating on nix configs, do NOT test with `nix-build` on
the host. Use `./uv vm build-image` or `./uv vm build-runtime-image`.
If the build fails, debug inside `./uv dev` or by reading the VM console
output — do not fall back to host nix commands.**

### VM Architecture

Three VM tiers, each built by the builder VM. All images derive from a
4-tier NixOS module hierarchy (see `doc/VM-DEVELOPMENT.md` — VM Image Tiers):

| VM | NixOS Tier | Size | Built by | Used by |
|----|------------|------|----------|---------|
| **Builder** | Tier 3 (Builder) | ~3GB | Downloaded verified seed image | `./uv vm build-image`, `./uv vm build-runtime-image` |
| **Dev** | Tier 4 (Dev) | ~29GB | Builder VM | `./uv build`, `./uv test`, `./uv verify`, `./uv dev` |
| **Runtime** | Tier 1 (Base) | ~1.6GB | Builder VM | `./uv run` (lightweight QEMU: TUI, GUI, headless) |

The builder VM is the only image that may be built on the host (bootstrap).
All other images are built inside VMs.

### Two VM jobs at once: a second worktree (owner decision 2026-12-15)

One checkout runs one VM job at a time (its `./uv` flock). A second job runs
in a second git worktree **inside the project**, never outside it:

```bash
git worktree add --detach build/worktrees/wt2 HEAD        # build/ is gitignored
mkdir -p build/worktrees/wt2/build/vm build/worktrees/wt2/build/tools/bin
ln -s "$PWD/build/vm/image" build/worktrees/wt2/build/vm/image   # shared dev image
cp -a build/tools/bin/genext2fs build/worktrees/wt2/build/tools/bin/
cd build/worktrees/wt2 && UMBRAVOX_VM_MEM_MB=8192 UMBRAVOX_VM_CORES=2 ./uv build
```

- Sharing the dev image is safe because every VM boots from a temporary qcow2
  overlay backed by it and never writes it. Never run `./uv vm build-image`
  (or anything that replaces `build/vm/image`) while the other worktree has a
  VM job.
- Each worktree has its own lock, build cache (`build/vm/build-cache.qcow2`,
  cold on first use), `build/vm-output/` and `build/test-tmp/`; read the
  logs of the worktree that ran the job.
- Size both guests explicitly (`UMBRAVOX_VM_MEM_MB`, `UMBRAVOX_VM_CORES`).
  On the current host (5 vCPUs, 23 GB) two guests fit at 2 cores and
  8–10 GB each; a third does not. Heavy F* modules can need more memory: a
  guest that is killed is a failed run, never a pass.
- A script that waits for "the VM to finish" must match its own checkout's
  overlay path (`pgrep -f "<checkout>/build/vm/tmp/vm-overlay"`), not any
  `qemu-system` process.
- Work in the worktree is committed on its detached HEAD or a branch and
  brought to `main` with the usual identity and staging check; the worktree
  is removed with `git worktree remove` when done.

### Debugging with Serial Console

All VMs expose a serial console for interactive debugging:

```bash
./uv dev                 # Interactive serial console (login as root)
./uv dev --gui           # GUI window with QEMU GTK console
```

Inside the VM:
- Workspace at `/work/umbravox`
- Run `cabal build all`, `cabal test`, `fstar.exe` directly
- Check `/output/vm-exec-status` for last exec command result
- Check `/mnt/src/.vm-exec-cmd` for the command that was sent
- Systemd journal: `journalctl -u umbravox-smoke` for boot logs

For exec mode debugging:
```bash
# Run a specific command in the VM and get its exit code
./uv exec -- cabal build all
echo $?  # exit code from the VM command
```

### Where the logs are (READ THIS before trusting a build)

Every command run inside a VM tees its full stdout/stderr to the host via the
`/output` 9p share. Agents should read these files directly on the host:

| Host path | Contents |
|-----------|----------|
| `build/vm-output/vm-exec.log` | Full output of the last in-VM command (`./uv build`, `./uv test`, `./uv exec`, codegen, cabal, cc) |
| `build/vm-output/vm-exec-status` | Exit status of the last in-VM command |

**CRITICAL: `./uv build` (and other `./uv` wrappers) can exit 0 even when the
in-VM `cabal`/`cc` build actually failed.** The wrapper's exit code reflects the
VM lifecycle, not the inner compile. Never conclude a build passed from the
wrapper's exit code alone. Always confirm by scanning the log for real failures:

```bash
grep -nE "error:|Failed to build|Not in scope|Couldn't match|implicit declaration|undefined reference|cc' failed" build/vm-output/vm-exec.log
```

An empty result there means the build is clean; any match means it is red,
regardless of what the wrapper returned.

### C objects, cc-options and the ISA baseline (M40.46/M40.47)

- GHC recompiles C/asm sources only when their mtimes change, so editing
  `cc-options` in `UmbraVox.cabal` never rebuilds existing objects in the
  persistent cache disk. `vm-init` hashes the flag-bearing cabal stanzas and
  touches `csrc/` whenever they change (`syncCSourceFlags`); never conclude
  that a flag change took effect without this rebuild or a cache wipe.
- The package-wide cc-options are the x86-64 **SSE4.2 baseline**, and since
  M36E.3 (D06-C C2, 2026-12-15) no object may contain AVX or execute cpuid:
  ChaCha20-Poly1305 is the portable `Hacl_AEAD_Chacha20Poly1305`, and the
  EverCrypt dispatch, its SIMD128/AVX2 units, `umbravox_avx2_*.h` and the
  cpuid probe are removed and must stay removed. Never add
  `-mavx*`/`-march=`/`-maes`/`-mpclmul` to the cabal file or a
  `#pragma GCC target` anywhere.
  `./uv check isa-baseline` scans every built object whose source is in the
  tree and the linked executables, and fails closed; since M40.87 it also
  enforces decision T09: AES-256-GCM is the portable C in `csrc/extracted/`
  (no AES-NI, no cpuid, no recursion), the removed EverCrypt/Vale AES-GCM
  files must stay removed and no executable may hold their code. A C object
  that a removed or delisted source left in a persistent build directory is reported as
  a leftover and not scanned (it is in no binary; `./uv clean` removes it).
- The build host is a nested QEMU guest on a Westmere-class vCPU (no AVX,
  no MOVBE, no AES-NI). The extracted AES-256-GCM runs there (it needs no
  extension), at about 0.10 MB/s in the 2-vCPU VM (0.09 MB/s encrypt,
  0.10 MB/s decrypt on a 256 KiB message, measured by the `extracted-gcm`
  suite); see
  `csrc/extracted/README.md`. The pure-Haskell `UmbraVox.Crypto.GCM` is an
  oracle only and must never be wired as a production fallback.

### Quick Reference

```bash
./uv build               # Build in VM (host needs only qemu + bash)
./uv test                # Run tests in VM
./uv verify              # F* verification in VM
./uv dev                 # Interactive dev shell in VM (serial)
./uv dev --gui           # Interactive dev shell (QEMU GTK window)
./uv vm signal build-jar   # Build Signal-Server JAR in VM
./uv vm signal update      # Refuses: it would run nix on the host; prints the steps for a VM
./uv vm signal run         # Boot Signal-Server runtime VM
./uv vm signal test        # Signal-Server integration test suite (Go, 687 lines)
./uv vm signal health      # Health-check Signal-Server
./uv check               # Run lint/format/license/complexity/isa-baseline/generated-headers/extracted-drift/provenance/workflows/mvp-reachability gates
./uv check oracle-assurance   # liboqs x Wycheproof: outcome contract, sanitizers, fault controls
```

### VM-local Nix Config (Image Builds)

`./uv vm build-image` and `./uv vm signal build-jar` use local `nix`
configuration from `nix/vm-build.env` and fail closed.
Environment variables override file values.

```bash
UMBRAVOX_NIX_BUILD_DIR=build/vm/tmp
UMBRAVOX_NIX_SANDBOX_BUILD_DIR=/build
UMBRAVOX_NIX_LOCAL_ONLY=1
UMBRAVOX_NIX_REQUIRE_CONFIG=1
```

Hard guard: remote-builder variables are rejected in local-only mode.

**Bootstrap-only override (owner decision 2026-12-04: keep, documented).**
`UMBRAVOX_BUILDER_UNRESTRICTED=1` disables the builder VM's network
allowlist when a bootstrap cannot be satisfied through the proxy (for
example a cache mirror outside the GitHub/nixpkgs allowlist).  Every use is
logged with a warning.  It must never be set for a release or image build
that produces a candidate, and the restricted path without it remains an
open verification item (see `doc/recovery/MVP-IMPLEMENTATION-STATUS.md`).

## Languages (strict)

- **Haskell**: all application code, crypto, protocol, TUI, bridge plugins
- **C**: generated crypto + FFI (csrc/) — **generated by codegen, never hand-edited**;
  C extracted by KaRaMeL from the verified Low* code (csrc/extracted/) —
  **generated by `scripts/fstar-extract.sh`, never hand-edited**
- **Go**: build orchestration (tools/cmd/, the `./uv` binary)
- **Shell**: scripts/, uv bootstrap wrapper
- **Nix**: VM images, environments
- **F***: formal specs (test/evidence/formal-proofs/fstar/)
- **Coq**: external proofs (test/evidence/formal-proofs/coq/)

No Rust or Python in production. Go is build tooling only. Python for cert-gen scripts
only, and for the vendored liboqs Wycheproof test harness under
`contrib/oracles/src/liboqs/tests/`, which runs only inside the dev VM through
`./uv check oracle-assurance` and never on the host. The fault-injection control of
that gate is C outside the vendored tree (`contrib/oracles/fault-injection/`). The
vendored harness is changed only together with its patch record
(`contrib/oracles/liboqs-PATCHES.md`, `contrib/oracles/liboqs-MANIFEST.sha256`).

## Codegen Pipeline (CRITICAL)

**Rule: never fix generated C files directly. Fix the generator.**

The codegen pipeline produces C, Haskell, and FFI wrappers from
`.spec` files:

```
app/codegen/Specs/*.spec  →  app/codegen/CryptoGen.hs  →  csrc/generated/*.c
                                                    src/UmbraVox/Crypto/Generated/*.hs
                                                    src/UmbraVox/Crypto/Generated/FFI/*.hs
```

- `./uv build` always runs codegen before compilation (assurance)
- CryptoGen is UmbraVOX's own generator (since 2026-05-05). Its FFI modules
  are the Haskell binding of every primitive, whatever C runs underneath
- Its C is **not** the runtime implementation of any primitive: eleven
  generated files are compiled only as link-probe stubs, and the C of the
  hash/MAC/stream primitives is compiled nowhere. Under the charter it is
  the middle leg of the three-way differential (extracted C = CryptoGen C =
  third-party oracle), which is not yet in place (TODO M36D.PROV). Runtime
  code of each primitive: `doc/VERIFIED-C.md` section 1
- No libsodium is linked or used by any test
- If a differential test fails, **fix CryptoGen.hs** (the generator),
  not the generated `.c` file — the fix must flow from spec to output
- The `.spec` files and the F* specifications are separate hand encodings of
  the same standards; nothing mechanical links them. Their agreement is
  evidence only through differential tests of their outputs
- Generated C branch detection is a **hard fail** gate: `./uv check`
  rejects any generated C file containing conditional branches that
  could leak secret-dependent timing information

## Extraction Pipeline (M40.87, CRITICAL)

**Rule: never edit `csrc/extracted/Impl_*_Api.*`, `csrc/extracted/internal/**`,
`csrc/extracted/MANIFEST.txt` or `csrc/krml/**`. Change the F* source or
`scripts/fstar-extract.sh` and regenerate.** The adapters
(`csrc/extracted/aesgcm.c`, `sha256.c`) are hand-written and reviewed.

```
test/evidence/formal-proofs/fstar/Impl.*.fst  (verified by ./uv verify)
    →  scripts/fstar-extract.sh  (F* + KaRaMeL from the dev VM image, fail-closed)
    →  csrc/extracted/Impl_<Api>.c/.h, internal/*.h, MANIFEST.txt ; csrc/krml/** (krmllib)
```

- Regenerate and check inside the dev VM:
  `./uv exec -- bash scripts/fstar-extract.sh` and `... --check`
- `./uv check extracted-drift` is the gate: the committed C must equal a fresh
  extraction byte for byte (also a source hash or tool change is drift)
- The script verifies nothing: F* runs `--lax`. The proofs are the F* gate's
  (`./uv verify`); `MANIFEST.txt` ties the C to the exact sources hashed
- `csrc/krml` is the only krmllib of the tree; HACL* includes it from there too
- The runtime AES-256-GCM (`UmbraVox.Crypto.Generated.FFI.GCM`) and SHA-256
  (`UmbraVox.Crypto.Generated.FFI.SHA256`) are this code. Decision T09: one
  code path, no AES-NI, no cpuid dispatch, no AVX
- What runs for each primitive: `doc/VERIFIED-C.md` section 1 (keep it true)
- The F* gate proves functional correctness and memory safety of this code,
  not constant time (plain machine integers; TODO M36D.CT). Never write that
  our extracted C is proved constant-time

**Switching a primitive to extracted C is not done until every item holds**
(the charter, `doc/PROJECT-CHARTER.md`; MVP-CR-02 in
`doc/recovery/CRYPTO-EXTRACTION.md`). Missing items found after the SHA-256
switch (2026-12-15) are TODO M36D.PROV; read the charter before advising to
keep, remove or repurpose any crypto code.

1. `Impl.<X>.*` verified by the F* gate's own run (`fstar-verify`), not a
   draft runner, after the last change to those files; listed in
   `verifiedImplModules`; ledger gate (`./uv evidence --fast`) run
2. bundle in `BUNDLES`; `--check` reproduces it; only the entry point is
   public (helpers `private`)
3. adapter with the generated FFI ABI; library `c-sources` changed; the
   replaced bridge removed
4. tests on the runtime path: standard vectors, negative tests, and the
   charter's three-way differential (extracted C = CryptoGen oracle C =
   third-party oracle, plus the Haskell reference), every comparison
   between different code, never a module compared with itself
5. `scripts/check-isa-baseline.sh` rules for the new objects
6. a row per new C file in `csrc/PROVENANCE.tsv` (origin, role, primitive,
   suite); `./uv check provenance` passes (it fails on an unregistered
   file, a role that disagrees with the cabal file, an extracted file not
   matching its MANIFEST, or a runtime extracted file without its suite,
   ISA rule or assurance-matrix entry); the SBOM is generated from that
   registry; `doc/assurance-matrix.md` evidence entry with
   spec/lemma, F* flags, F*/KaRaMeL hashes, extracted source hashes,
   generator input, link/runtime trace, tests, reviewer/closure
7. stale text swept: `doc/VERIFIED-C.md`, `csrc/extracted/README.md`, this
   file, `doc/recovery/CRYPTO-EXTRACTION.md` status, module headers, suite
   names. A stale claim is corrected to the current fact, never softened;
   an unmet target it stated becomes a TODO item
8. full `./uv test` and `./uv check`; the independent review (charter
   Stage 5) is the owner's and is recorded as open until done

## Project Structure

```
csrc/extracted/                C extracted by KaRaMeL from the verified Low* code (+ FFI adapters aesgcm.c, sha256.c)
csrc/krml/                     krmllib, the KaRaMeL runtime the extracted C needs
src/UmbraVox/Crypto/           Pure crypto (SHA, AES, X25519, Ed25519, ML-KEM)
src/UmbraVox/Crypto/Signal/    Signal protocol (X3DH, PQXDH, DoubleRatchet)
src/UmbraVox/Crypto/Signal/Compat.hs  Signal-compat params (WhisperText)
src/UmbraVox/Protocol/         Wire formats (CBOR, SignalWire, Handshake)
src/UmbraVox/Network/          Transport (TCP, UDP, SOCKS5, IPC, Providers)
src/UmbraVox/Bridge/Signal/    Signal bridge plugin (IPC subprocess)
src/UmbraVox/TUI/              Terminal UI (Render, Input, Menu, Dialog)
src/UmbraVox/App/              Core app (Config, Types, State, Defaults)
test/evidence/formal-proofs/coq/   25 Coq files, 670 Qed, 0 Admitted, 9 Axiom/Parameter (comments excluded, 2026-12-15)
test/evidence/formal-proofs/fstar/ 56 F* modules, 0 admit(); 30 active assume val (ledger ASSUMPTIONS.md)
nix/                           VM images + build configs
plugins/                       Bridge plugin manifests + templates
scripts/                       VM orchestration + test scripts
```

## Building

```bash
./uv build                            # VM (preferred)
```

## Testing

```bash
./uv test                             # required group as shards (test/shards.txt), one process each
./uv test required                    # the same suites in one process (finding D5 lane)
./uv test core                        # deterministic core suite
./uv test tcp                         # real localhost TCP end-to-end
./uv test soak                        # end-to-end and soak scenarios (also in the required group)
./uv test secure-mvp                  # MVP capability gate (development build)
./uv test secure-mvp-strict           # same gate on the strict mvp-profile build (own build dir)
./uv dist reproducible                # second, clean build of this tree in the VM; every dist/ package digest must match
./uv release secure-mvp               # fail-closed candidate gate: consumes dist/ and its reproducibility record; never signs or publishes
```

`./uv dist reproducible` and `./uv release secure-mvp` refuse a tree with
uncommitted or untracked changes.

`./uv test` prints a table of shards: passed, failed, timed out or not run.
Any shard but passed fails the gate. Shards marked `post-mvp` (owner decision
2026-12-16, `doc/recovery/OWNER-DECISIONS.md`) are run and reported every
time but do not count toward MVP acceptance; their failure is still a
failure. Adding a suite to the required group means adding it to exactly one
shard: the test binary refuses a shard file that misses or repeats a suite.
`umbravox-test suites:a,b,c` runs a chosen list in one process (diagnosis of
interference between suites).

## Coq Proofs

```bash
# Build all 14 files (runs inside builder VM via ./uv):
./uv exec make -C test/evidence/formal-proofs/coq

# Coqprime files need -native-compiler no (run inside VM):
./uv exec coqc -native-compiler no -R . UmbraVox test/evidence/formal-proofs/coq/Ed25519GroupUniversal.v

# Count Qed:
grep -ch 'Qed\.' test/evidence/formal-proofs/coq/*.v | paste -sd+ | bc
```

## Signal Bridge

IPC subprocess protocol:
```
Host → Plugin: AUTH, SEND, RECV, CONTACTS, STATUS, PING, CLOSE
Plugin → Host: AUTH_OK, OK, DATA, CONTACTS, STATUS, PONG, ERR
```

Uses own crypto with Signal params — no libsignal dependency.

## Shell-to-Go Migration Status

6 of 7 major shell scripts now have Go replacements:

| Script | Go replacement | Status |
|--------|---------------|--------|
| vm-signal-test.sh (1157 lines) | tools/cmd/signal-test (687 lines) | Done (v0.5.15) |
| fstar-eval-vectors.sh | tools/cmd/fstar-eval (498 lines) | Done (v0.5.15) |
| vm-smoke-run.sh (239 lines) | tools/cmd/vm-smoke | Done (v0.5.14) |
| test-coqprime-vm.sh | tools/cmd/test-coqprime | Done (v0.5.14) |
| release-package.sh + lib-release.sh | tools/cmd/release | Done (v0.5.14) |
| lib-vm.sh (301 lines) | partially replaced by Go pkg/ | In progress |
| Platform setup scripts | keep as shell (platform-specific) | Not planned |

## Conventions

- **Zero warnings**: `cabal build all` clean on a full build; `./uv build` fails on any GHC warning in the modules it compiles (M40.71b)
- **Zero Admitted**: all Coq files
- **No Co-Authored-By**: never add attribution to commits
- **VM isolation**: never compile on host
- **Commit prefix**: feat/fix/proof/test/docs/infra/chore
- **Security fixes**: require Finding/Vulnerability/Fix/Verified documentation
- **Fail-closed tests**: a required check that cannot run is a failure. Never turn a
  skip, a crash, a timeout, an exception or a missing input into a pass, and never
  read an oracle's verdict from an exit status alone (UVX-SEC-001,
  `doc/UVX-SEC-001-ORACLE-ASSURANCE.md`)
