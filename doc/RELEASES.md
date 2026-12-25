# Releases

There is no release yet. A build produces unsigned development packages, and
nothing in this repository signs or publishes them automatically.

## Packages

`./uv build` writes the packages to `dist/`. Today there is one target, Linux
on x86-64, listed in `packaging/targets.json`:

    dist/BUILD-MANIFEST.json
    dist/SHA256SUMS
    dist/linux-x86_64/umbravox-<version>-linux-x86_64-strict.tar.gz

The package is tested from its own bytes before `dist/` is written, and a
failed build leaves no `dist/`. [BUILD-PATHS.md](BUILD-PATHS.md) lists the
steps.

The names `linux`, `appimage`, `windows-cli`, `macos-terminal`,
`bsd-terminal`, `freedos` and `all` of `./uv release` are not implemented:
they print `BLOCKED` and fail.

## From a build to a release

On one commit, without uncommitted changes:

1. `./uv build`, then `./uv test`, `./uv test secure-mvp-strict`, `./uv check`
   and `./uv verify`.
2. `./uv dist reproducible` builds the packages a second time in a fresh
   directory. Every digest must match.
3. The [installed-program scenarios](TESTING.md#the-installed-program) on
   that package, and `./uv vm distro`.
4. `./uv release secure-mvp`. It checks the package and the record of step 2,
   prints the digest and lists what is still open. It always ends with an
   error until every item is closed, and it never signs or publishes.
5. The project owner decides about the exact digest, signs and publishes.

Step 2 uses the same VM image and downloaded libraries as the first build. A
build on an independent computer is a separate step and has not been done.

A release may go out before outside experts have reviewed it. The program, the
package and the documentation then say so, as they do now.

## System requirements

- an x86-64 processor with SSE4.2; AES-NI and AVX are not needed;
- a Linux kernel of 3.10 or later. This comes from the compiler and has not
  been tested on old kernels;
- `/bin/sh`, `readlink` and `stty`. The package brings its own C library.

It was tested on Debian 13.8 (kernel 6.12). No other distribution has been
tried.

## Package hardening

The two programs in the Linux package (`libexec/umbravox`, `libexec/umbravox-headless`) have **full RELRO** and a
**non-executable stack**. They are **not position-independent (PIE)**. This is a documented exception that a reviewer
should look at before a release.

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
  whatever its smoke record says.

### The exception: not PIE, and why

The pinned toolchain (the dev VM image; recorded in every `BUILD-MANIFEST.json`):
GHC 9.14.1 (`ghc-9.14.1-with-packages`), gcc wrapper 15.2.0, binutils 2.46 (GHC links
with `-fuse-ld=gold`), glibc 2.42-61. Measured in the dev VM on 2026-12-19:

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
   executables dynamically. It has not been done, because it changes how the
   package is linked and what a build costs:
   - the strict build step gets `--enable-shared --enable-executable-dynamic`, so the
     UmbraVox library is compiled a second time in the dynamic way (about 420 modules
     more per strict build, hence also per reproducibility check);
   - the package carries the Haskell runtime's shared libraries (rts, base,
     ghc-internal, ghc-prim, integer-gmp, bytestring, containers, text, array, stm,
     network, unix, directory, filepath, process, time, transformers, ...) beside the
     system libraries; the launchers and the "libraries resolve inside the package"
     smoke already cover them; the size has not been measured;
   - `scripts/check-isa-baseline.sh` must scan the new shared objects, and the SBOM
     and licence bundle must list the Haskell libraries' licences;
   - runtime cost of position-independent code and of the dynamic Haskell way: not
     measured.

Until then the record says `pie=false`.

### What remains

The launcher is a `#!/bin/sh` script: the system's loader
starts its interpreter with the user's environment before the script clears `LD_*`.
A compiled launcher would close this. Without PIE, the code of the two executables is not placed at
a random address.

## Package provenance

Each Linux package carries, under `share/doc/umbravox/`:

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
binding. The manifest is not signed; signing is part of a release.
