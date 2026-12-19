# Software Bill of Materials (SBOM) Strategy

## 1. What Is an SBOM?

A Software Bill of Materials is a machine-readable inventory of every
component that ships in (or contributes to) a software artifact. It lists
each dependency's name, version, supplier, and license so that consumers
can assess supply-chain risk, verify license compliance, and respond
quickly to vulnerability disclosures.

## 2. Why UmbraVOX Needs One

UmbraVOX is a cryptographic messaging system. Its users need to know
exactly what code runs on their machine, what trust properties that code
carries, and whether any component introduces a license obligation.
An SBOM makes that audit mechanical rather than manual.

Because UmbraVOX vendors its C dependencies and avoids third-party
Haskell packages beyond GHC boot libraries, the SBOM is unusually short
and stable. That is a feature, not an accident.

## 3. Dependency Inventory

### 3.1 Runtime (compiled into binary)

These components end up in the final executable.

| Component | Location | License (SPDX) | Notes |
|-----------|----------|-----------------|-------|
| GHC runtime (RTS) | linked by GHC | BSD-3-Clause | Haskell runtime system |
| base | GHC boot lib | BSD-3-Clause | Prelude, IO, basic types |
| bytestring | GHC boot lib | BSD-3-Clause | Byte arrays |
| containers | GHC boot lib | BSD-3-Clause | Maps, sets |
| network | Hackage, `network-3.2.8.0` (the one library of the executables that is not a GHC boot library) | BSD-3-Clause | TCP/UDP sockets |
| text | GHC boot lib | BSD-3-Clause | Unicode text |
| time | GHC boot lib | BSD-3-Clause | Clock, calendar |
| unix | GHC boot lib | BSD-3-Clause | POSIX bindings |
| array | GHC boot lib | BSD-3-Clause | Mutable/immutable arrays |
| stm | GHC boot lib | BSD-3-Clause | Software transactional memory |
| directory | GHC boot lib | BSD-3-Clause | Filesystem operations |
| filepath | GHC boot lib | BSD-3-Clause | Path manipulation |
| process | GHC boot lib | BSD-3-Clause | Process spawning |
| Extracted C | `csrc/extracted/Impl_*_Api.c` + adapters | Apache-2.0 | Our C extracted by KaRaMeL from verified Low* (AES-256-GCM, SHA-256); one component per file with its SHA-256 |
| KaRaMeL krmllib | `csrc/krml/` | Apache-2.0 / MIT | Runtime of the extracted C; one component per C source with its SHA-256 |
| CryptoGen C | `csrc/generated/*.c` | Apache-2.0 | Our generated C: only the files the library compiles (link-probe stubs); generated files compiled nowhere are not components |
| HACL* (`hacl-star` 504c298) | `csrc/hacl/` | MIT | F*-verified crypto; `pkg:github/hacl-star/hacl-star@504c298` |
| (none since M36E.1) | `csrc/fiat/curve25519_64.c` | MIT (of MIT OR Apache-2.0 OR BSD-1-Clause) | Not a component: genuine fiat-crypto v0.1.6 (M36E.2a, 2026-12-15), compiled only into the test binary as an oracle. The file it replaced, `fiat_25519_64.c`, was labelled fiat-crypto v0.0.9 but was not its output (origin `unverified`); while linked it was listed as `unverified-fiat_25519_64` under its own SHA-256, never as fiat-crypto |
| ct_helpers.h | `csrc/ct_helpers.h` | Apache-2.0 | Constant-time helpers (our code) |
| constant_time.c | `csrc/constant_time.c` | Apache-2.0 | Constant-time comparisons (our code) |
| secure_zero.c | `csrc/secure_zero.c` | Apache-2.0 | Secure memory zeroing (our code) |
| secure_mlock.c | `csrc/secure_mlock.c` | Apache-2.0 | Memory locking (our code) |
| sqlite3_shim.c | `csrc/sqlite3_shim.c` | Apache-2.0 | SQLite FFI shim (our code) |
| SQLite | bundled `libsqlite3.so` in the Linux package (3.1b; linked via pkgconfig) | blessing (public domain) | Embedded database engine |

See [VERIFIED-C.md](VERIFIED-C.md) for provenance and trust properties of
all C dependencies.

### 3.1b Bundled shared libraries (the Linux package's `lib/`)

The Linux x86-64 package ships the dynamic loader and every shared library
the two executables need, under `lib/`: the nixpkgs build outputs, with
only the run-path entry removed from the ELF dynamic section by
`patchelf --remove-rpath` (`doc/LICENSING.md` section 3.8 has the
measurement; nixpkgs revision pinned in `flake.lock`;
`BUNDLED-LIBRARIES.txt` in the package names the store path and the SHA-256
of each packaged file). Each is one component of the package SBOM (section
5b), keyed by the package name of its store path. The licenses are the
upstream statements at the shipped versions; the texts travel in the package
(`packaging/licenses/`, `tools/pkg/dist/licenses.go`).

| Component (store path name) | Libraries | License (SPDX) | Notes |
|-----------|----------|-----------------|-------|
| glibc | `ld-linux-x86-64.so.2`, `libc.so.6`, `libm.so.6`, `libdl.so.2`, `libpthread.so.0`, `librt.so.1` | LGPL-2.1-or-later | per-file copyright notices in the source |
| gcc (`gcc-15.2.0-lib`) | `libatomic.so.1` | GPL-3.0-or-later WITH GCC-exception-3.1 | the GCC runtime library |
| bzip2 | `libbz2.so.1` | bzip2-1.0.6 | the licence text of bzip2 1.0.8 |
| elfutils | `libdw.so.1`, `libelf.so.1` | GPL-2.0-only OR LGPL-3.0-or-later | nixpkgs metadata: gpl2Only, lgpl3Plus, gpl3Plus |
| libffi | `libffi.so.8` | MIT | |
| gmp (`gmp-with-cxx`) | `libgmp.so.10` | LGPL-3.0-only OR GPL-2.0-only | GMP 6.3.0 |
| xz | `liblzma.so.5` | 0BSD | upstream 5.8.3 COPYING; nixpkgs' gpl2Plus/lgpl21Plus apply to the tools and scripts |
| numactl | `libnuma.so.1` | LGPL-2.1-only | nixpkgs metadata: gpl2Only, lgpl21 |
| sqlite | `libsqlite3.so` | blessing | public domain |
| zlib | `libz.so.1` | Zlib | |
| zstd | `libzstd.so.1` | BSD-3-Clause OR GPL-2.0-only | |

### 3.2 Build-time Only (not in binary)

These tools participate in the build but produce no code in the final
artifact.

| Component | Location / Source | License (SPDX) | Notes |
|-----------|-------------------|-----------------|-------|
| Go tools | `tools/` | Apache-2.0 | Our code; zero external Go deps |
| Nix / nixpkgs | NixOS project | MIT | Reproducible build environment |
| GHC | haskell.org | BSD-3-Clause | Haskell compiler |
| Cabal | haskell.org | BSD-3-Clause | Haskell build system |
| F* | Project Everest | Apache-2.0 | Proof language for HACL* |
| Z3 | Microsoft | MIT | SMT solver for proofs |
| Coq | Inria | LGPL-2.1-only | Proof assistant (UmbraVOX's Coq proofs; not linked) |
| Maven / JDK | Apache / Oracle | GPL-2.0-only WITH Classpath-exception-2.0 | Signal Server build only |

### 3.3 Test-time Only

These are used in differential testing and never linked into the
production binary.

| Component | Source | License (SPDX) | Notes |
|-----------|--------|-----------------|-------|
| libsodium | libsodium.org | ISC | Not used by any test that `./uv` runs; only `contrib/oracles/vm-primitive-oracle-suite.nix` names it, and no `./uv` command runs that suite |
| HACL* reference | Project Everest | Apache-2.0 | Differential oracle |

## 4. SBOM Format

UmbraVOX targets **CycloneDX** (OWASP) as its SBOM format. CycloneDX
provides:

- JSON and XML serialization
- First-class support for license expressions (SPDX identifiers)
- Component classification (library, framework, application, firmware)
- Vulnerability correlation via CPE and PURL
- Composition completeness assertions (the SBOM can declare itself
  "complete" or "incomplete")

CycloneDX is preferred over SPDX for this project because the dependency
set is small and hand-audited, and CycloneDX's JSON schema integrates
more naturally with CI tooling.

## 5. Generation: `./uv sbom`

Run `./uv sbom` to generate a CycloneDX 1.5 JSON document covering all
runtime dependencies. The command:

1. Parses `cabal.project.freeze` for pinned Haskell package versions.
2. Walks `csrc/generated/` for CryptoGen-generated C sources.
3. Detects vendored HACL* in `csrc/hacl/` and emits a single `hacl-star`
   component at commit `504c298` (MIT, `pkg:github/hacl-star/hacl-star@504c298`).
4. Emits a single `fiat-crypto` component at tag `v0.1.6` (MIT, the package
   URL naming commit 9d068246) only for a linked row of origin `fiat`; there
   is none (the one fiat row is a test oracle).  A linked row of origin `unverified`
   becomes a component `unverified-<file>` with the file's SHA-256 and no
   licence or package URL, so a claimed origin never reaches the SBOM.
5. Parses `tools/go.mod` for Go tool dependencies.
6. Parses `flake.lock` for pinned Nix inputs.
7. Emits `build/sbom.cdx.json`.

Run `./uv check sbom` to validate the generated file.

### 5b. The package SBOM (review R08/R12, work package B5)

`build/sbom.cdx.json` is a host-side inventory and is not shipped. Every
Linux package carries its own SBOM under `share/doc/umbravox/sbom.cdx.json`,
generated in the dev VM by `scripts/dist-package-linux.sh`
(`umbravox-vm provenance generate`, `tools/cmd/umbravox-vm/cmd_provenance.go`)
from what the package actually holds:

1. The bundled shared libraries: the packaging script's list
   `<sha256>  <soname>  <nix store path>` of every file under `lib/`
   (digest of the packaged bytes; `tools/pkg/dist.ParseBundledLibraries`,
   `ParseStorePath`, `BundledComponents`).
2. The Haskell libraries: the transitive closure of `exe:umbravox` and
   `exe:umbravox-headless` in the build's cabal plan
   (`dist-newstyle/mvp-profile/cache/plan.json`), one component per package
   with its version and `pkg:hackage/<name>@<version>` (`HaskellComponents`).
3. The C components of `csrc/PROVENANCE.tsv` with role `runtime` or
   `link-probe` (`CComponents`): our extracted C, the two hand-written
   adapters over it (`csrc/extracted/aesgcm.c`, `sha256.c`) and KaRaMeL
   krmllib, one component per file with its hash; the CryptoGen link-probe
   stubs, one per file without a hash; one component each for HACL* and
   mlkem-native, with the package URL of the commit the tree holds as
   section 3 names it (`pkg:github/hacl-star/hacl-star@504c298`,
   `pkg:github/pq-code-package/mlkem-native@d2cae2be…`; a `fiat-crypto`
   component, which only a linked row of that origin would give, would
   carry `pkg:github/mit-plv/fiat-crypto@9d068246…`). A file of our own
   making has no package URL. The rows of origin `own` (our bridges and
   helpers) are not components: that is UmbraVOX's own code and the only
   origin deliberately without a component rule. A linked row of origin
   `unverified` would be listed as `unverified-<file>` without a license.

Every component carries its SPDX license (`tools/pkg/dist/licenses.go`); a
bundled library, a Haskell package or a C origin without an entry is an
error, never an omission, and so is a linked row of any other origin (one
without a component rule): `CComponents` stops, it never skips the row
(`TestRepositoryCComponents` derives the count from the registry by its own
table, `TestCComponentsRefuseLinkedOriginWithoutRule` checks the refusal,
and `TestCComponentsVendoredLibraries` checks the vendored libraries'
version, package URL and license — the review of the B5 fix found the
package URLs dropped by the moved reader, with nothing to catch it). Where
a component is offered under alternatives, the notices name them and the
one UmbraVOX uses; mlkem-native is recorded under Apache-2.0 alone, the
option UmbraVOX uses of Apache-2.0 OR ISC OR MIT (LICENSING.md section 2),
as the repository SBOM always recorded it. The document is CycloneDX 1.5 with the application
as the metadata component, components in a fixed order and the timestamp
derived from the build's `SOURCE_DATE_EPOCH` (the source commit's time), so
two builds of one tree write byte for byte the same SBOM; no run token is in
it. `BUILD-INFO.json` beside it holds the SHA-256 of the SBOM, of
`THIRD-PARTY-NOTICES.txt` and of every text under `licenses/`, and binds the
package to its build (source commit, tree, dirty flag and digest, commit
time, version, target, profile, target registry).

The guest reads the extracted package back (`umbravox-vm provenance verify`)
and the host reads the same members from the archive (`dist.InspectPackage`,
`ValidatePackageSBOM`): both refuse a package whose digests do not match the
bytes beside them, whose SBOM is not the document of this version and build
time, that lists a text it does not hold or holds one it does not list,
whose notices do not name a text, or that names another source, target,
profile, version or registry than the build's. The stage record and
`dist/BUILD-MANIFEST.json` carry the measured SBOM digest, notices digest
and text count, which `./uv dist reproducible` compares like the package
digest (`CompareArtifacts`).

## 6. SPDX License Summary

All runtime components use one of:

- `Apache-2.0` -- our code (UmbraVOX sources, CryptoGen C)
- `BSD-3-Clause` -- GHC and its boot libraries
- `MIT` -- HACL* (`hacl-star` 504c298), nixpkgs
- `MIT` -- HACL* (`hacl-star` 504c298), libffi, nixpkgs
- `blessing` (public domain) -- SQLite

No copyleft license applies to UmbraVOX's own code. The Linux package
bundles shared libraries under the LGPL (glibc, libnuma; GMP and elfutils
under LGPL-3.0 or GPL-2.0 at the recipient's option) and the GCC runtime
library under the GPL with the GCC Runtime Library Exception; they are
listed in the package SBOM (section 3.1b) with their texts in the package.

See [LICENSING.md](LICENSING.md) for the full compatibility analysis.
