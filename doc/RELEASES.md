# UmbraVOX Releases

> **Owner amendment 2026-12-18 — MVP-S01–S12 and MVP-BUILD-01:** MVP-BUILD-01 requires every normal product build to generate validated native distributions in dist/ for every owner-qualified supported target. Historical build/runtime and build/releases outputs, source-only/scaffold lanes or native research hosts do not satisfy this requirement. Linux x86-64 terminal first; preserve all future platforms. See §15; actual implementation is OPEN. No host builds or premature signing/publishing. [Binding execution plan](recovery/FINISH-PRODUCTION-MVP.md). Existing technical/historical content below is retained; it is not evidence of new implementation.

> **Status:** Existing technical/historical material retained. Owner-approved recovery scope/release sequencing in SECURE-MVP.md and recovery/OWNER-DECISIONS.md takes precedence. D06-B requires full extraction before production MVP; no interim production provider. DHT and groups required, continued charter after MVP. Verify current status from candidate evidence.

UmbraVOX now defines explicit release targets instead of treating
`dist-newstyle/.../umbravox` as a portable deliverable.

## Targets

Application release packaging through `./uv release` is closed. `./uv release` alone prints why, and
`./uv release linux`, `appimage`, `windows-cli`, `macos-terminal`, `bsd-terminal`, `freedos`, `all` and every
other target name answer
`BLOCKED: application release packaging requires candidate-bound security and assurance gates` and exit 1.
Nothing is written.

What exists today:

| Command | Result |
| --- | --- |
| `./uv build` | Builds in the VM and writes the validated packages to `dist/` (linux-x86_64 today). Not an authorized release |
| `./uv dist reproducible` | Second build of the same tree; every `dist/` package digest must match |
| `./uv release secure-mvp` | Fail-closed candidate gate over `dist/`; lists what is open, never signs or publishes |

The older packaging tool `tools/cmd/release` (writes under `build/releases/`) is not part of that route. Its
targets that run cabal (`linux`, `appimage`, `freebsd`, `openbsd`, `netbsd`, `illumos`, `linux-arm64`, `all`)
refuse outside an UmbraVOX VM; the VM smoke pipeline runs `linux` inside the guest. Its source targets
(`source`, `windows-cli`, `macos-terminal`, `bsd-terminal`, `freedos`) only copy tracked files.
`scripts/release-package.sh` follows the same rule for `linux`, `appimage` and `all`.

## Smoke Validation Status

Current smoke coverage is split between a working container-based check and
a QEMU microVM entrypoint that supports direct pinned boot:

- `./uv release --smoke linux` performs an isolated Linux bundle smoke check
  with `podman` or `docker` when available.
- Additional smoke entrypoints:
  - `scripts/release-smoke-linux.sh` -- container-based Linux bundle smoke.
  - `scripts/release-smoke-appimage.sh` -- experimental AppImage scaffold smoke.
  - `./uv vm smoke release qemu` -- QEMU microVM smoke (Go implementation).
  - `scripts/release-smoke-qemu-profile.sh` -- QEMU with `QEMU_SMOKE_PROFILE`.

## Orchestration Migration

Current release orchestration is bridge-mode:

- `./uv` (Go binary) dispatches to shell scripts for release packaging,
  lane checks, and smoke scaffolding.
- That shell layer is a compatibility bridge, not the final orchestration
  boundary.
- Haskell orchestration entrypoints exist (`runOrchestratedBuild`,
  `runOrchestratedTest`, `runOrchestratedVerify`) and can be activated
  via `UMBRAVOX_USE_HASKELL_ORCH=1` inside the VM.
- Exit codes from orchestrated subcommands follow stable mapping:
  0 = success, 1 = failure, 124 = timeout, 127 = missing tool.
- The migration is phased:
  1. add minimal Haskell entrypoints that mirror existing shell behavior
  2. keep the shell wrappers as thin adapters while parity is proven
  3. move documentation and `./uv` targets to the Haskell entrypoints
  4. retire shell-specific logic only after logs, exit codes, and coverage
     match the existing bridge behavior

Until those phases complete, release/readiness scripts should be treated as
current operational glue rather than the desired end state.

## Assurance Release Gate

The assurance gate (available via `./uv check assurance` or
the Haskell entrypoint) verifies that the assurance matrix is present,
complete, and not stale relative to crypto source changes. This gate
should be included in release checklists to ensure that material assurance
changes are reflected in the documentation before release.

## Isolated VM Pipeline

All standard `./uv` targets (`build`, `test`, `verify`, etc.)
now route through the NixOS VM by default.  The VM is not limited to
`vm *` targets -- it is the primary execution environment for all
development commands. Host-local compile bypass is disabled.

`./uv vm smoke` runs the full build/test/release pipeline inside an
isolated NixOS QEMU VM:

1. Builds (or reuses cached) NixOS VM image via `nix build .#vm-image`
2. Creates a read-only ext2 source disk from the repository via `genext2fs`
3. Boots QEMU with KVM acceleration
4. Inside the guest: copies source to writable tmpfs, runs
   `./uv build && ./uv test && ./uv verify && ./uv complexity &&
   ./uv license && ./uv format-check && ./uv release linux`
5. Reports pass/fail based on guest exit

The VM image contains all development tools (GHC, cabal, F*, Z3, etc.)
with zero external dependencies. No network access is needed in-guest.

Image caching:

- The VM image is cached at `build/vm/image` (a Nix store symlink)
- It is only rebuilt when `flake.nix` or `flake.lock` change
- Use `./uv vm clean-image` to force a rebuild on next invocation

This closes the gap between host-trusted builds and authoritative
isolated release execution (M2.4).

## VM Integration Testing

In addition to release smoke testing, the VM infrastructure supports
functional and visual testing:

These capabilities exist as shell scripts but are not yet wired into `./uv vm`
subcommands. Run them directly via `scripts/vm-screenshot-capture.sh` and
`scripts/vm-tui-scenario.sh`.

Screenshots are captured as ANSI text files (with escape codes) and
optionally converted to HTML via `aha`. Reference captures live in
`test/evidence/visual-reference/` and are committed to git.

The SOCKS5 test also has a host-side variant in `Test.Network.Socks5Live`
that spawns microsocks locally (skips gracefully when unavailable).

## Compliance Placeholder Gates

The repository now provides real compliance tooling implemented in Haskell.
These are invoked via `./uv release --compliance`, which runs the Haskell
entrypoints for SBOM generation, license bundle generation, license policy
enforcement, and linking obligation analysis in sequence.

## Release Provenance

The Haskell release binary can generate a structured provenance manifest
(`release-manifest`) and SHA-256 checksums (`release-checksums`) for all
release artifacts under `build/releases/`. These are invoked as part of
the `./uv release --compliance` pipeline or directly via the Haskell binary
inside the VM.

The microVM smoke script always does these baseline checks first:

1. confirms a Linux release artifact exists under `build/releases/`
2. checks the selected VMM binary is installed
3. checks `/dev/kvm` is present

After those checks:

1. QEMU can run a host-supplied smoke command via
   `UMBRAVOX_QEMU_SMOKE_RUNNER`
2. QEMU can invoke a direct pinned-input boot path from
   `UMBRAVOX_QEMU_KERNEL`, `UMBRAVOX_QEMU_INITRD`,
   `UMBRAVOX_QEMU_ROOTFS`, and either `UMBRAVOX_QEMU_APPEND` or
   `UMBRAVOX_QEMU_PROFILE`
3. QEMU lane checks remain prerequisite-only checks
4. Platform sanity checks only verify helper wiring

What is still not claimed here:

- UmbraVOX does not yet ship a maintained guest image/rootfs for these paths.
- The default microVM smoke command remains scaffold-only when no runner hook
  or pinned inputs are provided.
- The AppImage track is scaffold-only and does not yet claim a maintained,
  supported single-file release artifact.
- These entrypoints are not yet evidence that release packaging is executed
  end-to-end inside a guest by default.

## Reproducibility Lane (M4.2.3)

The two-stage VM image build provides the infrastructure for a
reproducibility rebuild-and-compare lane:

1. **First build**: `./uv vm smoke` builds and tests in isolated NixOS VM
2. **Second build**: Run `./uv vm smoke` again from the same commit
3. **Compare**: SHA-256 of both release artifacts should match

The VM ensures identical build environment (same Nix store, same
toolchain, no host state leakage). Nix's content-addressing guarantees
that the same inputs produce the same outputs.

Current status: the normal build's distributable (`dist/`, MVP-BUILD-01) has
its reproducibility check in `./uv dist reproducible` (2026-12-18): a second
build of the same tree in the dev VM, in a fresh build directory, must stage
packages with the SHA-256 of `dist/`; the verdict is recorded per dist/
manifest digest under `build/dist-reproducibility/`. That check shares the
VM image and the dependency store with the first build; a build on an
independent machine from a fresh environment remains required before a
production candidate (UAT-32) and is not claimed. The historical
`./uv vm smoke` procedure below predates `dist/` and is not the check.

## Candidate gate (MVP-BUILD-01)

`./uv release secure-mvp` is the fail-closed candidate gate. It takes the
validated distributable of the current checkout (`dist/`, produced by
`./uv build`) and the reproducibility record bound to its exact
`BUILD-MANIFEST.json` digest (`./uv dist reproducible`); it has no packaging
path of its own. Without either it refuses the candidate. With both it prints
the candidate digest and the gates that are still open — the independent
clean build, the installed AT/UAT runs on the exact bytes, the full test,
check and proof gates on this tree, the independent review and the owner's
authorization of the digest (T08) — and exits non-zero until reviewed
evidence for each exists for that digest. It never signs, tags, releases or
publishes; `dist/` stays `UNSIGNED-DEVELOPMENT-NOT-PRODUCTION`. See
`doc/BUILD-PATHS.md` for the exact steps.

To verify reproducibility manually (historical, `build/releases/` path):
```bash
./uv vm smoke  # produces build/releases/umbravox-*.tar.gz
sha256sum build/releases/umbravox-*-linux-x86_64.tar.gz > /tmp/hash1.txt

./uv vm clean-image && ./uv vm smoke
sha256sum build/releases/umbravox-*-linux-x86_64.tar.gz > /tmp/hash2.txt

diff /tmp/hash1.txt /tmp/hash2.txt
```

## Package hardening (owner decision REV-D4, review R11)

The Linux package's two executables (`libexec/umbravox`, `libexec/umbravox-headless`)
are **full RELRO** with a **non-executable stack**. They are **not PIE**: a documented
exception, to be reviewed with the release (REV-D4: "the binaries are PIE with full
RELRO (BIND_NOW) if the pinned GHC toolchain supports it, otherwise a documented
exception reviewed with the release"). Measured 2026-12-19 (lane B, package B4).

### What is enforced

- `UmbraVox.cabal` links both executables with `-optl-Wl,-z,relro -optl-Wl,-z,now`
  (common stanza `hardened-link`): the `GNU_RELRO` segment and `BIND_NOW`, so the
  loader resolves every PLT slot before `main` and the GOT is read-only afterwards.
  The flags reach the link step only; no compiled code and no object file changes.
- The dist smoke (`scripts/dist-package-linux.sh`, section 2b) reads the state with
  `readelf` from the files that go into the archive (judge `hardening`), requires
  full RELRO and a non-executable stack of both executables (`require_hardened`),
  writes the package's `HARDENING.txt` from these measurements and records them in
  `stage.json` (`hardening`: `pie`, `relro`, `nx` per executable). It measures the
  extracted package again (section 6) and fails on any difference. Controls built
  with `gcc` in the same run (partial RELRO, no RELRO, full RELRO without and with
  PIE, an executable stack) show that the judge reads each state as built and that
  the requirement refuses the ones that are not full RELRO.
- The host reads the same bytes itself (`tools/pkg/dist/archive.go`:
  `InspectArchive`, `readHardening`, `dynamicBindsNow`): the program headers and the
  `PT_DYNAMIC` array (not a section header, which a stripped file need not keep) must
  show `PT_GNU_RELRO`, `BIND_NOW` (`DT_BIND_NOW`, or the flag in `DT_FLAGS` or
  `DT_FLAGS_1`) and a `PT_GNU_STACK` without execute. `ValidateStage` and `Verify`
  refuse a stage record or a manifest whose hardening record is missing or differs
  from the measured ELF; `BUILD-MANIFEST.json` carries `hardening` per target and the
  reproducibility comparison includes it. `./uv check dist` and `./uv release
  secure-mvp` therefore refuse a package whose executables are not full RELRO,
  whatever its smoke record says. The package built before this change (2026-12-19
  05:26 UTC, partial RELRO) is refused by it: measured on the host.

### The exception: not PIE, and why

The pinned toolchain (the dev VM image; recorded in every `BUILD-MANIFEST.json`):
GHC 9.14.1 (`ghc-9.14.1-with-packages`), gcc wrapper 15.2.0, binutils 2.46 (GHC links
with `-fuse-ld=gold`), glibc 2.42-61. Measured in the dev VM on 2026-12-19 (the
three probe logs `build/test-tmp/goose/b4/probe*-vm-exec.log`, local evidence of
the run, not in the tree):

1. GHC 9.14.1 knows `-pie`, `-no-pie`, `-fPIC` and `-fPIE`. Its default link passes
   `-no-pie` and compiles with `-fno-PIC`; `ghc -fPIC -pie Hello.hs` compiles
   position-independent Haskell code (the object keeps only `PC32`, `PLT32` and `64`
   relocations; without the flag it has `R_X86_64_32S`) and passes `-pie` to the
   linker. The driver supports PIE.
2. The link fails on GHC's own shipped static libraries. Both executables link the
   Haskell runtime and libraries statically (no `libHS*` entry in their `NEEDED`
   lists), and the pinned GHC ships those static libraries as position-dependent
   code. `objdump -r` over the whole archives counts `R_X86_64_32`/`R_X86_64_32S`
   relocations: `libHSghc-internal-9.1401.0-7f87.a` 114,430 (285 members),
   `libHSbase-4.22.0.0-9f07.a` 17,407, `libHSunix-2.8.8.0-fc96.a` 5,844,
   `libHSrts-1.0.3.a` 2,499, `libHStemplate-haskell-2.24.0.0-e5a3.a` 1,579,
   `libHSinteger-gmp-1.1-e91c.a` 153. `ld.gold` refuses them: "requires unsupported
   dynamic reloc 11; recompile with -fPIC" (11 is `R_X86_64_32S`); `ld.bfd`
   (`-optl-fuse-ld=bfd`) refuses the same objects: "relocation R_X86_64_32S against
   `.data.the_ghc_hs_iface' can not be used when making a PIE object; recompile with
   -fPIE" (`libHSghc-internal-…a(RtsIface.o)`), then 406 further errors, the first in
   `libHSrts-1.0.3.a` (`BuiltinClosures.o`, `Capability.o`, `CloneStack.o`). A
   statically linked PIE of these executables is not possible with the pinned GHC; it
   needs a GHC whose static libraries are built as position-independent code, i.e. a
   change of the pinned toolchain (the dev VM image), not of this tree.
3. The dynamic way works: `ghc -dynamic -fPIC -pie` links a PIE executable against
   the shared libraries GHC ships (`libHSrts`, `libHSbase`, `libHSghc-internal`, ...:
   98 `.so` files in its package database) and against the store's
   `libHSnetwork-3.2.8.0-…-ghc9.14.1.so` (a program importing `Network.Socket`: PIE,
   30 `NEEDED` entries, ran). UmbraVox's only dependency outside GHC's boot libraries
   is `network` (`cabal.project.freeze`), so PIE is reachable by linking the strict
   executables dynamically. It was not done in B4: it changes the package's linking
   model and the build's cost, which is an owner/lead decision:
   - the strict build step gets `--enable-shared --enable-executable-dynamic`, so the
     UmbraVox library is compiled a second time in the dynamic way (about 420 modules
     more per strict build, hence also per reproducibility check);
   - the package carries the Haskell runtime's shared libraries (rts, base,
     ghc-internal, ghc-prim, integer-gmp, bytestring, containers, text, array, stm,
     network, unix, directory, filepath, process, time, transformers, ...) beside the
     system libraries; the launchers and the "libraries resolve inside the package"
     smoke already cover them; the size has not been measured;
   - `scripts/check-isa-baseline.sh` must scan the new shared objects, and the SBOM
     and licence bundle (B5) must list the Haskell libraries' licences;
   - runtime cost of position-independent code and of the dynamic Haskell way: not
     measured.

Until that decision the record says `pie=false` and this section is the exception.

### Residual

The launcher is a `#!/bin/sh` script (REV-D4, review R09/R10): the system's loader
starts its interpreter with the user's environment before the script clears `LD_*`.
A compiled launcher would close it; owner decision. ASLR of the two executables is
the part of review R11 that remains open.

## Package provenance (review R08, R12)

R08: "no manifest, signed digest, SBOM or source commit with the
tarball"; R12: "no SPDX/CycloneDX SBOM or third-party license bundle in
the archive". Each Linux package now carries, under
`share/doc/umbravox/` (work package B5, `doc/BUILD-PATHS.md`):

- `BUILD-INFO.json`: the package bound to its build. Status
  (`UNSIGNED-DEVELOPMENT-NOT-PRODUCTION`), version, target, profile, the
  source identity (commit, tree, dirty flag, the digest of a dirty tree,
  commit time), the target registry (path, revision, SHA-256), the
  toolchain (GHC, cabal, GCC, glibc, VM system) and the SHA-256 of the
  SBOM, the notices and every license text beside it.
- `sbom.cdx.json`: the package SBOM, CycloneDX 1.5 (the Haskell closure
  of the build's plan, the C components of `csrc/PROVENANCE.tsv`: the
  extracted C, its two adapters and krmllib by file hash, the CryptoGen
  stubs, HACL* and mlkem-native one each, with the package URL of the
  commit the tree holds; the bundled shared libraries with
  their store paths), deterministic: the timestamp is SOURCE_DATE_EPOCH,
  which is the commit time. A linked registry row of an origin without a
  component rule stops the packaging; it is never skipped.
- `THIRD-PARTY-NOTICES.txt`: every third-party component with its
  license, its copyright and the texts that apply to it.
- `licenses/`: the license texts (`packaging/licenses/`), each named by
  the notices and hashed in `BUILD-INFO.json`.

How it is made and checked:

1. The guest's packaging step (`scripts/dist-package-linux.sh`) builds
   `umbravox-vm` in the VM (offline; `go.mod`/`go.sum` must be unchanged),
   runs `umbravox-vm provenance generate`, and copies the members into the
   package before the smoke.
2. The smoke reads them back from the extracted package with
   `umbravox-vm provenance verify`, the same code the host uses, and runs
   three refusal controls every time: a record that names another commit,
   a copy without a listed text, and a copy with an altered SBOM are each
   refused by name. The registry's smoke string requires these checks
   (`packaging/targets.json`).
3. The host (`tools/pkg/dist`, `InspectPackage`) reads the same members
   from the archive. The record must equal the build's version, target,
   profile, source identity (commit, tree, dirty flag and digest, commit
   time) and registry (path, revision and SHA-256); the digests must match
   the bytes beside them; the
   SBOM must be the document of this version and build time. `stage.json`
   and `dist/BUILD-MANIFEST.json` carry the provenance record (the SBOM
   digest, the notices digest, the number of texts), which must equal the
   host's measurement; the reproducibility check compares it between the
   two builds.

A package cannot hold its own archive digest: `dist/BUILD-MANIFEST.json`
holds the package digest and the same source identity, which is the
binding. Still open: the owner's signature over the manifest (the packages
stay UNSIGNED-DEVELOPMENT-NOT-PRODUCTION); the full `./uv build` that
regenerates `dist/` with these members (the committed `dist/` predates
B5 and `./uv dist` reports it stale); the legal review of the license
bundle and of the LGPL notice practice (`doc/LICENSING.md` section 3.8).

## Linux Binary Portability

The raw executable produced by:

```sh
cabal build exe:umbravox
```

is not a portable release binary on its own when built from this `nix-shell`.
It is dynamically linked and points at a Nix store loader path.

`./uv release linux` fixes that by:

1. locating the built `umbravox` executable
2. copying the executable into a release staging directory
3. copying the ELF interpreter and shared-library closure into a local `lib/`
4. launching through a bundled loader wrapper (`run-umbravox.sh`)
5. archiving the result as a portable Linux x86_64 terminal bundle

This is still a Linux terminal release, not a static binary. Kernel/ABI
compatibility still matters.

This section describes the legacy `release` tool; `./uv release linux` is
blocked. The package of the MVP is the one `./uv build` puts into `dist/`
("Candidate gate" above).

What the `dist/` package needs of the system it runs on:

- x86-64 with SSE4.2 (no AES-NI, no AVX).
- A Linux kernel of 3.10 or later: the ABI note of the bundled C library and
  of the executables says 3.10.0 (`file` on `lib/libc.so.6` and
  `libexec/umbravox`). This lower bound comes from the toolchain and is
  untested.
- No glibc of the system's: the package carries its loader and glibc. The
  launcher uses the system's `/bin/sh` and `readlink`, and the client runs
  `stty`.

The system it was tested on is the one the result file of `./uv vm distro`
names (`build/vm-output/distro/result.json`: an unmodified Debian cloud
image without a network device, its kernel and glibc, the CPU model and the
package's SHA-256). First passed run, 2026-12-24, a development package:
Debian 13.8, kernel 6.12.122, glibc 2.41. No other distribution or kernel
has been tried.

The legacy tool writes `3.10` and `2.31` as kernel and glibc targets into its
`RELEASE-MANIFEST.txt` (`UMBRAVOX_RELEASE_ABI_ARCH`,
`UMBRAVOX_RELEASE_ABI_KERNEL_MIN`, `UMBRAVOX_RELEASE_ABI_GLIBC_MIN`, read by
`tools/cmd/release` and `scripts/release-package.sh` only). Nothing checks
those values, and they say nothing about the `dist/` package.

## Non-Linux Targets

The current repository does not ship cross-compilers or platform-native CI
toolchains for Windows, macOS, or BSD in this `nix-shell`. Those targets
therefore emit platform-specific source releases rather than pretending to
produce unverified cross-built binaries.

That keeps the release surface explicit:

- Linux gets a real native-binary bundle today.
- Windows CLI, macOS terminal, and BSD terminal get source bundles with
  platform-native build instructions.
- FreeDOS gets an explicit research/source bundle marked unsupported for
  native runtime use with the current Haskell implementation.

### BSD Source-Only Policy (M3.1.5)

BSD targets (FreeBSD, OpenBSD, NetBSD) remain source-only releases until
repo-owned native BSD builders are available. This means:

- `./uv release bsd-terminal` produces a source tarball with build
  instructions, not a prebuilt binary.
- No BSD-specific CI lane exists. Build and test evidence must come from
  a native BSD machine.
- The BSD source release includes the same `nix-shell`-based build
  instructions as other source targets. Users with a working Nix
  installation on BSD can build from source using the same workflow.
- Cross-building BSD binaries from Linux is not attempted. If it were,
  those artifacts would be treated as non-authoritative per M3.2.1.
- This policy will be revisited when a repo-owned BSD builder is
  available and can produce native build/test/release evidence.

## Examples

```sh
nix-shell
./uv release linux
./uv release appimage
./uv release all
./uv release --smoke linux
./uv release --compliance
scripts/release-smoke-linux.sh
scripts/release-smoke-appimage.sh
./uv vm smoke release qemu
UMBRAVOX_QEMU_PROFILE=bundle-basic \
UMBRAVOX_QEMU_KERNEL=/path/to/bzImage \
UMBRAVOX_QEMU_INITRD=/path/to/initrd \
UMBRAVOX_QEMU_ROOTFS=/path/to/rootfs.img \
./uv vm smoke release qemu
```
