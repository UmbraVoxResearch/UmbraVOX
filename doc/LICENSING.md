# License Compatibility Analysis

## 1. Project License

UmbraVOX is licensed under **Apache-2.0**.

This document analyzes every dependency for license compatibility with
Apache-2.0 and documents any obligations that distribution creates.

## 2. Compatibility Matrix

| Dependency | License (SPDX) | Compatible? | Category | Notes |
|-----------|-----------------|-------------|----------|-------|
| GHC boot libs | BSD-3-Clause | Yes | Runtime | Permissive; requires copyright notice |
| network (`network-3.2.8.0`, Hackage) | BSD-3-Clause | Yes | Runtime | The one Haskell library of the executables that is not a GHC boot library |
| SQLite | blessing (public domain) | Yes | Runtime | No restrictions whatsoever; bundled as `libsqlite3.so` |
| HACL* (`hacl-star` 504c298, `csrc/hacl/`) | MIT OR Apache-2.0, used under MIT | Yes | Runtime | Every vendored file carries the MIT notice; same permissive terms as UmbraVOX's own licence |
| glibc (bundled `lib/`) | LGPL-2.1-or-later | Yes, as a separate shared library | Runtime | The loader, libc, libm, libdl, libpthread, librt; unmodified; the recipient can replace them (section 3.8) |
| GCC runtime library `libatomic.so.1` (bundled) | GPL-3.0-or-later WITH GCC-exception-3.1 | Yes | Runtime | The exception permits linking without the GPL applying to UmbraVOX |
| bzip2 `libbz2.so.1` (bundled) | bzip2-1.0.6 | Yes | Runtime | BSD-like |
| elfutils `libdw.so.1`, `libelf.so.1` (bundled) | GPL-2.0-only OR LGPL-3.0-or-later | Yes, under LGPL-3.0 as a separate shared library | Runtime | nixpkgs metadata gpl2Only, lgpl3Plus, gpl3Plus; the libraries are LGPL-3.0 or GPL-2.0 at the recipient's option |
| libffi `libffi.so.8` (bundled) | MIT | Yes | Runtime | |
| GMP `libgmp.so.10` (bundled) | LGPL-3.0-only OR GPL-2.0-only | Yes, under LGPL-3.0 as a separate shared library | Runtime | GMP 6.3.0 |
| xz `liblzma.so.5` (bundled) | 0BSD | Yes | Runtime | xz 5.8.3 COPYING; nixpkgs' gpl2Plus/lgpl21Plus apply to the tools and scripts, not to liblzma |
| numactl `libnuma.so.1` (bundled) | LGPL-2.1-only | Yes, as a separate shared library | Runtime | nixpkgs metadata gpl2Only, lgpl21 |
| zlib `libz.so.1` (bundled) | Zlib | Yes | Runtime | |
| zstd `libzstd.so.1` (bundled) | BSD-3-Clause OR GPL-2.0-only, used under BSD-3-Clause | Yes | Runtime | |
| fiat-crypto `csrc/fiat/curve25519_64.c` (v0.1.6, byte-identical; M36E.2a) | MIT OR Apache-2.0 OR BSD-1-Clause, used under MIT | Yes | Test only (field code of the X25519 ladder oracle in umbravox-test) | `csrc/fiat/LICENSE-MIT`, `COPYRIGHT` and `AUTHORS` are upstream's; never in a shipped binary |
| Monocypher (`contrib/oracles/src/monocypher`, 077a010) | BSD-2-Clause OR CC0-1.0 | Yes | Test only | X25519 and Ed25519 oracle (`monocypher.c`, `optional/monocypher-ed25519.c`) compiled into `umbravox-test` only; never in a shipped binary |
| mlkem-native (`csrc/mlkem-native/`, T13) | Apache-2.0 OR ISC OR MIT | Yes | Runtime | Used under Apache-2.0, the project's licence; ML-KEM-768 runtime for the MVP |
| KaRaMeL krmllib (`csrc/krml/`, since M40.87) | Apache-2.0 / MIT | Yes | Runtime | The runtime of the extracted C (AES-256-GCM, SHA-256); both license texts are vendored |
| CryptoGen C | Apache-2.0 | Yes | Runtime | Our own code |
| Helper C files | Apache-2.0 | Yes | Runtime | Our own code |
| Go tools | Apache-2.0 | Yes | Build-time | Our own code; zero external deps |
| Nix / nixpkgs | MIT | Yes | Build-time | Not linked; build environment only |
| GHC (compiler) | BSD-3-Clause | Yes | Build-time | Not linked; compiler only |
| Cabal | BSD-3-Clause | Yes | Build-time | Not linked; build tool only |
| F* | Apache-2.0 | Yes | Build-time | Not linked; proof language only |
| Z3 | MIT | Yes | Build-time | Not linked; solver only |
| Coq | LGPL-2.1-only | Yes | Build-time | Not linked; proof assistant only |
| Maven / JDK | GPL-2.0 WITH Classpath-exception-2.0 | N/A | Build-time | Signal Server VM only |
| Signal Server | AGPL-3.0-only | N/A | Separate VM | Never linked into UmbraVOX |
| HACL* reference | Apache-2.0 | Yes | Test-time | Differential oracle only |

## 3. Analysis Notes

### 3.1 No Copyleft in UmbraVOX's Code; LGPL Libraries Bundled Separately

Every component compiled into the UmbraVOX executables (UmbraVOX's own
code, the extracted C, krmllib, HACL*, mlkem-native, the GHC boot
libraries, network) uses a permissive license (Apache-2.0, BSD-3-Clause,
MIT). No copyleft obligation propagates to the distributed executables
from them.

The Linux package does bundle shared libraries under copyleft terms: glibc
and libnuma (LGPL-2.1), GMP and elfutils (LGPL-3.0 or GPL-2.0 at the
recipient's option) and the GCC runtime library (GPL-3.0 with the GCC
Runtime Library Exception). They are shipped as separate files under
`lib/` (the nixpkgs build outputs with only the run-path entry removed
from their ELF dynamic section, section 3.8), loaded at run time by the
bundled loader through the launchers, so the recipient can replace them
with other versions; their
licenses and texts are in the package (section 4). Section 3.8 states the
LGPL obligations this distribution meets; the legal review of that statement
is an owner item (review record of work package B5).

### 3.2 AGPL-3.0 Signal Server

The Signal Server is licensed AGPL-3.0. It runs inside its own VM and
communicates with UmbraVOX only over the network. It is never linked,
statically or dynamically, into the UmbraVOX binary. The AGPL's
copyleft therefore does not apply to UmbraVOX itself. Users who modify
the Signal Server and expose it over a network must comply with the
AGPL independently.

### 3.3 Coq LGPL-2.1

Coq is used at build time to check UmbraVOX's own proofs.  (fiat-crypto
generates its C from Coq; the tree holds its generated C, not Coq, in
`csrc/fiat/curve25519_64.c`, a test oracle.)
The Coq runtime and proof checker are never linked into the UmbraVOX
binary. The proof evidence artifacts
in `test/evidence/formal-proofs/coq/` are outputs of Coq, not
derivative works of Coq itself.

### 3.4 fiat-crypto MIT Obligations

`csrc/fiat/curve25519_64.c` is genuine fiat-crypto (v0.1.6, M36E.2a), which
upstream licenses as MIT OR Apache-2.0 OR BSD-1-Clause; UmbraVOX uses it
under MIT.  The MIT license requires that the copyright notice and permission
notice be included in all copies or substantial portions of the software:
`csrc/fiat/LICENSE-MIT` and `csrc/fiat/COPYRIGHT` (upstream's files) are
kept with it.  It is compiled into the test binary only, so no shipped binary
carries it.

### 3.5 HACL* MIT Obligations

The HACL* files vendored into `csrc/hacl/` (hacl-star 504c298,
`dist/gcc-compatible/`) carry the MIT header in every file ("Copyright
(c) 2016-2022 INRIA, CMU and Microsoft Corporation; Copyright (c) 2022-2023
HACL* Contributors"); upstream offers them under MIT or Apache-2.0 and
UmbraVOX uses them under MIT. The MIT license requires that the copyright
notice and the permission notice be included in all copies or substantial
portions: the package ships them as `licenses/hacl-star-MIT-NOTICE.txt`
and names HACL* in `THIRD-PARTY-NOTICES.txt`. (Apache-2.0's NOTICE and
changed-file rules apply only to a use under Apache-2.0; UmbraVOX's
choice is MIT, recorded in `tools/pkg/dist/licenses.go`.)

### 3.6 GHC Boot Libraries BSD-3-Clause

BSD-3-Clause requires that the copyright notice and list of conditions
appear in redistributions. Because GHC boot libraries are compiled into
the binary, the package carries the GHC 9.14.1 licence file (which covers
the boot libraries) as `licenses/GHC-9.14.1-LICENSE.txt`
(`packaging/licenses/`: the dev VM's nix store holds no licence file for
GHC, so the upstream text is vendored). network's BSD-3-Clause text ships
as `licenses/network-3.2.8.0-LICENSE.txt`.

### 3.7 KaRaMeL krmllib Apache-2.0 / MIT Obligations

Since M40.87 the UmbraVox binary contains krmllib, the C runtime of KaRaMeL
(the extractor of UmbraVOX's own verified C).  Its files are vendored in
`csrc/krml/` together with both license texts (`LICENSE-APACHE`,
`LICENSE-MIT`), unmodified; `csrc/krml/KRMLLIB.txt` records which file comes
from where.  The MIT license requires the copyright notice and the permission
notice to travel with the software: the package ships both texts as
`licenses/krmllib-LICENSE-APACHE.txt` and `licenses/krmllib-LICENSE-MIT.txt`.

### 3.8 The LGPL Shared Libraries of the Linux Package

LGPL-2.1 and LGPL-3.0 permit distributing a work that uses an LGPL
library together with the library, provided that the library accompanies
the work in form suitable for relinking (here: as separate shared objects
under `lib/`), that the library's license and copyright notices accompany
it, and that the recipient can replace the library with a modified
compatible version. The package meets these points: the libraries are the
nixpkgs build outputs (store path and SHA-256 in `BUNDLED-LIBRARIES.txt`
and `sbom.cdx.json`), with one change: the packaging step runs
`patchelf --remove-rpath` (0.15.2) on the packaged copy so that nothing in
the package points into the build machine's store. Measured in the dev VM
on 2026-12-19: each of the 17 packaged files is byte for byte the store
file after that one step; the six glibc files (the loader, libc, libm,
libdl, libpthread, librt), which carry no run-path entry, are
byte-identical to the store; in the three examined (`libz`, `libdw`,
`libsqlite3`) every differing byte lies inside the `.dynamic` section (the
`DT_RUNPATH` entry removed; the file size, `.text` and `.rodata` are
unchanged). The launchers resolve the
libraries through the bundled loader with `--inhibit-cache --library-path
<package>/lib` and clear every `LD_*` variable (REV-D4), so a recipient
replaces a library by replacing the file under `lib/` (or re-adds a
run-path entry of their own with the same tool); the
license texts and the notices travel in `share/doc/umbravox/licenses/`
and `THIRD-PARTY-NOTICES.txt`; the corresponding source is the nixpkgs
revision pinned in `flake.lock` (the store path names the exact
derivation). The per-file copyright notices of the FSF-owned works
(glibc, GMP, the GCC runtime library) and of elfutils and numactl are in
their sources, which the pinned revision names; the package does not
reproduce them file by file. Whether that satisfies the notice
requirement of LGPL-2.1 section 6 and LGPL-3.0 section 4 for this form of
distribution is for the independent legal review (owner item of work
package B5, `doc/recovery/HANDOFF-LANE-B.md`); the package's licence
bundle is recorded in `packaging/licenses/SOURCES.txt`.

## 4. Distribution Checklist

Every Linux package carries the following under `share/doc/umbravox/`
(`scripts/dist-package-linux.sh` section 4b, `tools/pkg/dist`;
`tools/pkg/dist/provenance_test.go` holds the table and text integrity,
`dist_test.go` the archive checks, and the guest's installed smoke test
reads the extracted package back with refusal controls):

1. `LICENSE` and `NOTICE`: Apache-2.0 (repository root).
2. (Source distributions) keep `csrc/fiat/LICENSE-MIT` and `csrc/fiat/COPYRIGHT`
   with the fiat-crypto file; no shipped binary contains it (the package
   licence table has the text for a linked row of that origin; there is
   none).
3. HACL*'s MIT notice (`licenses/hacl-star-MIT-NOTICE.txt`);
   `csrc/krml/LICENSE-APACHE` and `csrc/krml/LICENSE-MIT`
   (`licenses/krmllib-LICENSE-APACHE.txt`, `licenses/krmllib-LICENSE-MIT.txt`).
4. GHC boot library licence (`licenses/GHC-9.14.1-LICENSE.txt`) and
   network's (`licenses/network-3.2.8.0-LICENSE.txt`).
5. SQLite's blessing (`licenses/SQLite-blessing.txt`).
6. The bundled shared libraries' licenses and texts (section 3.8):
   glibc and numactl `LGPL-2.1.txt`; GMP and elfutils `LGPL-3.0.txt` and
   `GPL-2.0.txt`; the GCC runtime library `GPL-3.0.txt` and
   `GCC-Runtime-Library-Exception-3.1.txt`; `bzip2-1.0.8-LICENSE.txt`,
   `libffi-3.5.2-LICENSE.txt`, `0BSD.txt` with `xz-5.8.3-COPYING.txt`,
   `zlib-1.3.2-LICENSE.txt`, `zstd-1.5.7-LICENSE.txt`.
7. `THIRD-PARTY-NOTICES.txt`: every component of the package with its
   license, its texts and its copyright line; `sbom.cdx.json`: the same
   inventory, machine-readable (SBOM.md 5b); `BUILD-INFO.json`: the digests
   of both and of every text, bound to the source commit.
8. Build-time and test-time dependencies need no action (table above).

A bundled library, a Haskell package or a C origin that has no entry in
`tools/pkg/dist/licenses.go` fails the packaging, and so does a linked row
of `csrc/PROVENANCE.tsv` (role `runtime` or `link-probe`) whose origin has
no component rule in `tools/pkg/dist/sbom.go` (`CComponents`; the rows of
origin `own`, our hand-written C, are the only ones deliberately not
components): nothing ships without its license recorded, and no linked
file is left out silently. The SBOM names each vendored library by the
commit the tree holds, with its package URL (`pkg:github/…`, the
correlation identifier of a scanner) and the license UmbraVOX uses for it
(HACL*: MIT; mlkem-native: Apache-2.0, of Apache-2.0 OR ISC OR MIT; the
alternatives are in the notices); `TestRepositoryCComponents` and
`TestCComponentsVendoredLibraries` hold the package SBOM and `./uv sbom`
to that record. The package is also bound to the target registry by its
path, not only by its revision and digest (`checkBinding`;
`TestInspectPackageRecordFaults`).

## 5. Related Documents

- [SBOM.md](SBOM.md) -- full dependency inventory with versions
- [VERIFIED-C.md](VERIFIED-C.md) -- provenance and trust properties of C code
- [LEGAL-NOTICE.md](LEGAL-NOTICE.md) -- general legal notice for the project
- `packaging/licenses/README.txt` and `SOURCES.txt` -- the vendored license
  texts, where each comes from and its SHA-256
