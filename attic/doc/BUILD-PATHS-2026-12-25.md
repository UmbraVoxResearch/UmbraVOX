# UmbraVOX Build Path Map

> **Owner amendment 2026-12-18 — MVP-S01–S12 and MVP-BUILD-01:** MVP-BUILD-01 requires every normal product build to generate validated native distributions in dist/ for every owner-qualified supported target. Historical build/runtime and build/releases outputs, source-only/scaffold lanes or native research hosts do not satisfy this requirement. Linux x86-64 terminal first; preserve all future platforms. See §15; actual implementation is OPEN. No host builds or premature signing/publishing. [Binding execution plan](../../doc/recovery/FINISH-PRODUCTION-MVP.md). Existing technical/historical content below is retained; it is not evidence of new implementation.

Complete map of all build, test, and run paths. All compilation happens
inside VMs unless `--direct` is explicitly used.

## Host (bootstrap only)

```
./uv                              Bootstrap wrapper
  └── go build → build/tools/umbravox-vm  (one-time, -trimpath -s -w)
```

## VM Image Building

```
./uv vm build-image               Build dev VM (26GB, nix/tiers/dev.nix)
  ├── Downloads builder image from GitHub release
  │   └── build/vm/builder-image/nixos.img (~3GB)
  ├── Boots builder VM (QEMU, nix/tiers/builder.nix — nix daemon + network)
  │   ├── nix-cache.qcow2 (persistent nix store across builds)
  │   ├── Downloads packages from cache.nixos.org
  │   └── nix-build nix/vm-image.nix → nixos.img.zst
  ├── Extracts via 9p share → build/vm-output/
  └── Decompresses → build/vm/image/nixos.img (26GB)

./uv vm build-runtime-image       Build runtime VM (~1.6GB, nix/tiers/base.nix)
  ├── Same builder VM as above
  └── nix-build nix/vm-runtime.nix
      └── -A qemu → build/vm/runtime-qemu-image/nixos.img
```

## Development (Dev VM — QEMU, nix/tiers/dev.nix)

All commands share the same disk setup:
- Source disk (ext2, readonly, /dev/vdb → /mnt/src)
- Build cache disk (qcow2, /dev/vdc → /cache) — persists dist-newstyle
- Output share (9p, /output → build/vm-output/)
- Working copy at /work/umbravox/ (tmpfs, writable)

```
./uv build                        Compile in dev VM, then package dist/ (MVP-BUILD-01)
  ├── host: load packaging/targets.json (strict; a required target without a
  │         qualified builder fails the build), read the source identity
  │         (commit, tree, dirty digest), make a run token, move any old dist/
  │         to build/dist-previous/ (marked PREVIOUS-NOT-CURRENT)
  ├── tools/pkg/buildgate/step.sh codegen --enable-tests   (the gated build of the
  │         codegen executable, log build/vm-output/cabal-build-codegen.log), then
  │         cabal run codegen (regenerates C + Haskell from .spec; compiles nothing,
  │         since the step just built it: a compile outside the step never reaches the gate)
  ├── tools/pkg/buildgate/step.sh all --enable-tests     (development profile: THE gated
  │         build step of every ./uv command that compiles Haskell; full log
  │         build/vm-output/cabal-build.log; a failed build keeps cabal's exit status,
  │         any GHC warning in the modules it compiled exits 1, zero-warning rule
  │         M40.71b; fault control: ./uv check warning-gate)
  ├── Extract runtime bundle → build/runtime/   (internal VM runtime; not a distributable)
  │   ├── bin/umbravox (stripped)
  │   └── lib/*.so (ldd closure)
  ├── tools/pkg/buildgate/step.sh all --enable-tests --builddir=dist-newstyle/mvp-profile
  │         --constraint='UmbraVox +mvp-profile'          (strict profile; same gate,
  │         log build/vm-output/cabal-build-strict.log; the same step and flags as
  │         ./uv test secure-mvp-strict and ./uv dist reproducible)
  ├── scripts/dist-package-linux.sh  (per required target; linux-x86_64 now)
  │   ├── libexec/umbravox{,-headless} (strict, stripped, no run path)
  │   ├── lib/ (bundled glibc loader + ldd closure), bin/ launchers from
  │   │   packaging/linux-x86_64/launcher.sh (POSIX sh: the package found through
  │   │   the launcher's real path, symbolic links followed; every LD_* variable
  │   │   removed before the bundled loader starts; REV-D4)
  │   ├── share/doc/umbravox/{LICENSE,NOTICE,INSTALL.txt,STATUS.txt,HARDENING.txt,
  │   │                          BUNDLED-LIBRARIES.txt}
  │   ├── share/doc/umbravox/{BUILD-INFO.json,sbom.cdx.json,THIRD-PARTY-NOTICES.txt,
  │   │                          licenses/}   the package's provenance (review R08/R12):
  │   │   tools/cmd/umbravox-vm is built in the dev VM from this tree (Go of the
  │   │   image, offline) and `umbravox-vm provenance generate` writes them from the
  │   │   host-supplied identity flags (--commit --tree --dirty --dirty-digest
  │   │   --commit-time --registry-revision --registry-sha256), the cabal plan
  │   │   (cache/plan.json closure of the two executables), the bundled library
  │   │   list (sha256  soname  store path) and csrc/PROVENANCE.tsv:
  │   │   BUILD-INFO.json binds the package to its build (status, version, target,
  │   │   profile, source commit/tree/dirty/digest/commit time, registry, toolchain,
  │   │   sha256 of the SBOM, the notices and every license text); sbom.cdx.json is
  │   │   CycloneDX 1.5, timestamp = SOURCE_DATE_EPOCH, components sorted (so two
  │   │   builds of one tree write the same bytes; no run token in the package);
  │   │   THIRD-PARTY-NOTICES.txt indexes every component with its license and the
  │   │   texts under licenses/ (packaging/licenses, csrc/krml and csrc/fiat license
  │   │   files). A component without a license entry in tools/pkg/dist/licenses.go,
  │   │   a missing text, or a linked registry row of an origin without a component
  │   │   rule (only `own` is deliberately not a component) fails the packaging. The
  │   │   go build must leave go.mod and go.sum unchanged.
  │   ├── hardening of both executables read with readelf BEFORE archiving (REV-D4,
  │   │   review R11): full RELRO (GNU_RELRO + BIND_NOW, linked in UmbraVox.cabal)
  │   │   and a non-executable stack required; PIE recorded, not required (the
  │   │   documented exception, doc/RELEASES.md "Package hardening"); gcc-built
  │   │   controls show the judge and the requirement are not vacuous; the
  │   │   measurements go into HARDENING.txt and stage.json (hardening)
  │   ├── deterministic tar.gz (sorted, mtime = commit time, uid/gid 0, gzip -n)
  │   └── smoke test of the EXTRACTED archive, empty environment, under a path with
  │       spaces: --version says profile=strict, every library resolves inside the
  │       package, tooling subcommand refused, headless refuses an unknown option,
  │       launchers start through absolute/relative/chained symbolic links, a linked
  │       bin directory and a moved package, and hand the bundled loader no LD_*
  │       (with a control showing the loader honours them without the launcher);
  │       the hardening measured again on the extracted executables must equal
  │       the packaged measurement and HARDENING.txt must state it; the
  │       provenance of the extracted package is read back with
  │       `umbravox-vm provenance verify` (the code the host reads the archive
  │       with) against the build's identity, after refusal controls: read as
  │       built from another commit, a copy without a listed license text, a
  │       copy with an altered SBOM are each refused and the refusal names the
  │       cause; the SBOM, notices digests and text count measured on the
  │       extracted package go into stage.json (provenance)
  │       → stage.json
  └── host: validate the stage (run token, target set exact, names, version,
            profile, smoke PASS, archive structure: no links/traversal, ELF
            x86-64, bin/ launchers executable #!/bin/sh, executables full RELRO and
            non-executable stack read from the ELF's program headers and PT_DYNAMIC
            by tools/pkg/dist itself, the stage's hardening record equal to that
            measurement; the provenance members read from the archive
            (InspectPackage): BUILD-INFO.json consistent in itself (digests against
            the bytes beside it, the SBOM a CycloneDX 1.5 document of this version
            and build time, every listed text present and named in the notices,
            nothing unlisted), bound to THIS build (version, target, profile, commit,
            tree, dirty flag and digest, commit time, registry), and the stage's
            provenance record equal to what was measured), write dist.partial-<token>/
            with SHA256SUMS and BUILD-MANIFEST.json, re-verify, rename to dist/.
            Any failure: no dist/.

dist/                             UNSIGNED-DEVELOPMENT-NOT-PRODUCTION (never published by a build)
  ├── BUILD-MANIFEST.json          run token, source commit/tree/dirty, registry sha256,
  │                                version, toolchain (GHC, cabal, gcc, glibc, VM system),
  │                                per-target path/size/sha256/smoke checks/hardening
  │                                (pie, relro, nx per executable)/provenance (sbom
  │                                sha256, notices sha256, license text count; the same
  │                                record the package's BUILD-INFO.json yields), research
  │                                targets
  ├── SHA256SUMS
  └── linux-x86_64/umbravox-<version>-linux-x86_64-strict.tar.gz

./uv check dist                   dist/ is the complete untampered output of a build of
                                  THIS checkout and registry (also part of ./uv check)

./uv dist reproducible            Reproducibility check of dist/ (UVS-BUILD-01, UAT-32)
  ├── host: dist/ verified against THIS checkout (as ./uv check dist); its
  │         BUILD-MANIFEST.json sha256 is the digest the record is bound to
  ├── dev VM, one boot: refuse an existing build directory; need 2.5 GB free
  │         on the cache disk; cabal build all --enable-tests
  │         --builddir=dist-newstyle/mvp-profile-repro-<token> (FRESH directory:
  │         nothing compiled by the first build is reused; log
  │         build/vm-output/cabal-build-repro.log); the same
  │         scripts/dist-package-linux.sh with that directory and the same
  │         identity flags (the package's BUILD-INFO.json names the same source
  │         and registry as the first build's; the SBOM is the same document
  │         because its timestamp is the commit's time); the directory is
  │         removed again whatever the outcome
  ├── host: the log must show the library and both executables built and at
  │         least one module compiled, never "Up to date"; the stage is
  │         validated like a build's; every package's path, size, sha256,
  │         version line, toolchain, hardening record and provenance record
  │         compared with dist/
  └── build/dist-reproducibility/<manifest sha256>.json (+ the second build's
            packages beside it): REPRODUCIBLE or NOT-REPRODUCIBLE; exit 0 only
            for REPRODUCIBLE. Same VM image and dependency store as the first
            build: an independent-machine build (UAT-32) is not this check.

./uv release secure-mvp          Fail-closed candidate gate; consumes dist/, never an
                                  alternate packaging path. Refuses: no dist/ of
                                  THIS checkout, no reproducibility record bound
                                  to the exact manifest digest, NOT-REPRODUCIBLE.
                                  Then lists what is still open (independent-
                                  machine build, installed AT/UAT on the exact
                                  bytes, full test/check/verify on this tree,
                                  independent review, owner authorization T08)
                                  and exits 1. Never signs, tags, releases or
                                  publishes; dist/ stays UNSIGNED-DEVELOPMENT-
                                  NOT-PRODUCTION.

./uv test                         Required gate, sharded, in dev VM
  └── scripts/test-shards.sh <nonce>
      ├── tools/pkg/buildgate/step.sh all --enable-tests  (cached from build → instant; a GHC
      │       warning in any module it compiled fails the job, exit 3, before any shard)
      ├── umbravox-test check-shards      (test/shards.txt covers the required group once)
      └── per shard: timeout <deadline> umbravox-test shard:<name>  → SHARD-RESULT line
          (umbravox-vm reads only the lines after its own SHARD-RUN nonce;
           a shard with no line is "not run", a failure)

  The warning gate and the build cache (tools/pkg/buildgate/step.sh).  GHC warns only about the
  modules it compiles.  After a warning (also in a build that then failed) the step deletes those
  modules' objects and cabal's per-package up-to-date record, so the next run compiles them and is
  red again.  A missing, empty or unreadable build log is red.  Limits: a module stays cached and
  silent, until it changes or ./uv clean, if the job is killed before the step reads its log, if
  another cabal call compiled it (by hand, ./uv coverage, ./uv fuzz, the scripts/dev
  F* helpers), or if an older ./uv without this step did.  A cold cache shows every warning.

./uv test SUITE                   One named suite group in dev VM
  ├── tools/pkg/buildgate/step.sh all --enable-tests  (cached; a GHC warning fails before the suite)
  └── cabal test umbravox-test --test-options='<SUITE>'   (required = all 157 in one process)

./uv test secure-mvp-strict       secure-mvp on the strict mvp-profile build (own build dir)
  ├── tools/pkg/buildgate/step.sh all --enable-tests --builddir=dist-newstyle/mvp-profile
  │         --constraint=UmbraVox +mvp-profile          (same gate, log cabal-build-strict.log)
  └── cabal test umbravox-test --test-options='secure-mvp' (same build dir and constraint)

./uv test all                     Run all named suites in one VM session
  ├── tools/pkg/buildgate/step.sh all --enable-tests  (cached; same gate)
  └── cabal test umbravox-test --test-options='<all 15 named suites>'

./uv verify                       F* verification in dev VM
  ├── tools/pkg/buildgate/step.sh all --enable-tests  (cached; a GHC warning fails before F*)
  └── cabal run fstar-verify

./uv dev [--gui]                  Interactive dev shell
  ├── Boots to bash --login (serial) or VGA console (--gui)
  └── User runs commands interactively

./uv exec -- <cmd>                Arbitrary command in dev VM
  └── Runs <cmd>, writes exit status to /output/vm-exec-status
```

## Running (Runtime VM — lightweight QEMU, nix/tiers/base.nix)

Requires `./uv build` first (populates build/runtime/).

```
./uv run                          Lightweight QEMU TUI (default)
./uv run tui                      Lightweight QEMU, serial console
  ├── Creates app disk (ext2) from build/runtime/
  ├── COW overlay on runtime-qemu-image (~1.6GB)
  └── QEMU with -nographic, app on serial console

./uv run gui                      Lightweight QEMU with VGA display
  ├── Same app disk
  ├── COW overlay on runtime-qemu-image
  └── QEMU with -display gtk -vga std, app on tty1

./uv run headless                 Lightweight QEMU daemon mode
  └── Same as tui, no console output
```

QEMU is the only supported runtime hypervisor.

## Integration Test Network (nix/vm-testnet.nix, doc/recovery/TESTNET.md)

Requires `./uv build` first (a verified `dist/` of this checkout) and the
test-network image (`./uv vm build-testnet-image`).

```
./uv vm testnet <scenario>       net-smoke, at-10, manual, lan, dht, nat, journeys, study
  ├── Verifies dist/ as ./uv check dist does; refuses (no VM starts) when
  │  dist/ is missing, stale or tampered. No fallback to build/runtime/
  ├── Builds the package disk from the verified package bytes
  └── Boots one network VM and the scenario's client VMs on overlays of
     build/vm/testnet-image/; each client installs the package under
     /opt/umbravox with the documented command and runs its launchers
```

## Quality Gates (host-side)

```
./uv check                        All gates (one table: tools/cmd/umbravox-vm/check_gates.go)
./uv check --group 1              isa-baseline, dist (needs ./uv build first)
./uv check --group 2              every other gate of the full run; needs no build, but
                                  ./uv sbom first (the sbom gate fails on a missing,
                                  unreadable, old or differing build/sbom.cdx.json)
                                  (scripts/agent-pipeline/gates-split.sh runs both on a commit)
  ├── lint                         Tabs, line length, trailing newlines
  ├── format                       Code formatting
  ├── license                      License headers
  ├── complexity                   Cyclomatic complexity (needs VM for binary; its build is the gated step)
  ├── warning-gate                 Fault control of the gated build step: an injected GHC warning
  │                               must fail every build shape ./uv uses, twice in a row (VM,
                               scripts/dev/warning-gate-control.sh; the strict-profile shape is opt-in:
                               ./uv exec -- bash scripts/dev/warning-gate-control.sh strict)
  ├── isa-baseline                 SSE4.2 baseline: no AVX, no cpuid (objects scanned in VM)
  ├── generated-headers            CryptoGen marker in csrc/generated/
  ├── generated-drift              CryptoGen output == fresh run (gated build, then cabal run -v0 codegen;
  │                               report-only in the aggregate gate)
  ├── extracted-drift              csrc/extracted + csrc/krml == fresh KaRaMeL extraction (VM, fatal)
  ├── assurance                    doc/assurance-matrix.md freshness
  └── pre-release                  10 gates (F* admits, assume inventory, etc.)
```

## Signal Server (nix/tiers/builder.nix build, nix/tiers/network.nix runtime)

```
./uv vm signal build-jar          Build 333MB fat JAR in signal build VM
  ├── nix-build vm-signal-server.nix -A buildVm (if needed)
  ├── Boots QEMU with network (Maven needs deps)
  ├── git clone, mvn package -P exclude-spam-filter -Djib.skip=true
  └── 333MB shaded JAR → build/signal-server-jar/signal-server.jar

./uv vm signal health             Host-side HTTP health check
  └── Polls localhost:8081/healthcheck (30 retries, 2s apart)
```

## End-to-End Test

```
./uv test e2e                     Warm pipeline (build → test → check → runtime → SBOM)
  1. Build dev VM image            (./uv vm build-image)
  2. Build + codegen               (./uv build)
  3. Test suite                    (./uv test)
  4. Quality gates                 (./uv check)
  5. Build runtime images          (./uv vm build-runtime-image)

./uv test e2e --bootstrap         Cold start (clean → build image → full e2e)
  1. Remove existing VM image      (./uv vm clean-image)
  2. Enter nix-shell               (nix-shell shell.nix)
  3. Build dev VM image from scratch  (./uv vm build-image)
  4. Run full e2e pipeline above
```

## Direct Mode (CI without KVM)

```
./uv build --direct               WARNING + [y/N] confirmation
  └── nix-shell shell.nix --pure --run "cabal run codegen && cabal build all"

./uv test --direct                WARNING + [y/N] confirmation
  └── nix-shell shell.nix --pure --run "cabal build && cabal test"

--direct-bypass-interactive        Skip prompt, still show warning (CI scripts)
```

## Persistent Artifacts

| Path | Purpose | Persists across |
|------|---------|----------------|
| `build/vm/image/` | Dev VM image (26GB) | Until `./uv clean --all` |
| `build/vm/builder-image/` | Builder VM (symlink to nix store) | Until `./uv vm clean-image` |
| `build/vm/build-cache.qcow2` | cabal dist-newstyle + store | All dev VM boots |
| `build/vm/nix-cache.qcow2` | Builder's nix store scratch | All builder VM boots |
| `build/vm/runtime-image/` | (unused, legacy) | Until rebuild |
| `build/vm/runtime-qemu-image/` | QEMU runtime image (~1.6GB) | Until rebuild |
| `build/runtime/` | Extracted binary + libs | Each `./uv build` |
| `dist/` | The packages of the last build, bound to its tree | Until the next `./uv build` (stale after any edit) |
| `build/vm/testnet-image/` | Test-network image (~1.4 GB) | Until `./uv vm clean-image --testnet` |
| `build/signal-server-jar/` | Signal Server fat JAR | Each `./uv vm signal build-jar` |
| `build/tools/` | Compiled Go binaries | Until `./uv clean` |

## NixOS Image Tiers

All VM images derive from a 4-tier hierarchy (see doc/VM-DEVELOPMENT.md):

```
nix/tiers/base.nix      → shell, mount, run binary
nix/tiers/network.nix   → base + DHCP, DNS, curl
nix/tiers/builder.nix   → network + nix daemon
nix/tiers/dev.nix       → builder + GHC, Cabal, Go, F*, Z3, Coq, TLA+, AFL++, Valgrind
```
