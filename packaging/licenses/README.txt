Third-party license texts shipped with every UmbraVOX package (review R12; work package B5).

What this directory is
----------------------
The license texts of every third-party component a Linux package contains, as
text files, plus SOURCES.txt, which says where each text comes from and its
SHA-256. tools/pkg/dist/licenses.go (the Go table) records which component uses
which text and the component's copyright line where the upstream text carries
one; the package gets

    share/doc/umbravox/THIRD-PARTY-NOTICES.txt   the index of this package
    share/doc/umbravox/licenses/<file>           the texts, copied from here

Texts taken from the tree at package time instead of from here:
csrc/krml/LICENSE-APACHE and csrc/krml/LICENSE-MIT (KaRaMeL krmllib) and
csrc/fiat/LICENSE-MIT (fiat-crypto, only for a linked row of that origin).
UmbraVOX's own Apache-2.0 text and NOTICE are the repository's LICENSE and
NOTICE.

What is in a package (linux-x86_64, strict profile)
----------------------------------------------------
  bundled shared libraries (lib/), one SBOM component each: glibc (libc,
  libm, libdl, libpthread, librt, the loader), the GCC runtime library
  libatomic, bzip2, elfutils (libdw, libelf), libffi, GMP, xz (liblzma),
  numactl (libnuma), SQLite, zlib, zstd
  Haskell libraries linked statically into the two executables (the closure
  of the cabal plan): GHC 9.14.1's boot libraries (BSD-3-Clause) and
  network (BSD-3-Clause)
  C compiled into the library, as csrc/PROVENANCE.tsv lists it with role
  runtime or link-probe: our extracted C and the two hand-written adapters
  over it (csrc/extracted/aesgcm.c, sha256.c), one component per file with
  its hash, and the CryptoGen link-probe stubs (all Apache-2.0, our own
  code like UmbraVOX itself), HACL* (MIT), mlkem-native (Apache-2.0 OR ISC
  OR MIT, used under Apache-2.0), KaRaMeL krmllib (Apache-2.0 OR MIT). The
  rows of origin own (the bridges over HACL*, the helpers) are not listed
  as components: they are UmbraVOX's own code and nothing else, and they
  are the only linked rows without a component rule. In the SBOM, HACL* and
  mlkem-native carry the package URL of the commit the tree holds
  (pkg:github/<owner>/<repo>@<commit>); the SBOM records mlkem-native under
  Apache-2.0, the option UmbraVOX uses, and the notices name the alternatives.

Copyleft
--------
The package contains works under the LGPL (glibc, libnuma; GMP and elfutils
under LGPL-3.0 or GPL-2.0 at the recipient's option) and under the GPL with the
GCC Runtime Library Exception (libatomic). They are shipped as separate shared
libraries under lib/ (the nixpkgs build outputs; patchelf --remove-rpath removes
their run-path entry, nothing else), which the executables load at run time, so the
recipient can replace them; the corresponding source is the nixpkgs revision
pinned in flake.lock (BUNDLED-LIBRARIES.txt names the store path of each).
UmbraVOX's own code and the statically linked parts are under Apache-2.0,
BSD-3-Clause, MIT or the licenses named above without copyleft effect on the
whole.

Rules
-----
- A text is never edited here: if upstream changes a text, fetch the new file
  and update SOURCES.txt (sha256) and the Go table together.
- The packaging fails closed when a bundled library, a Haskell package or a C
  component has no entry in the Go table, when a linked row of the registry
  (role runtime or link-probe) has an origin without a component rule
  (everything but own), or when a text the table names is missing here
  (tools/pkg/dist/licenses.go, provenance_test.go).
- The dev VM's nix store holds no license files for the bundled libraries
  (measured 2026-12-19), so they cannot be taken from there; that is why they
  are vendored here.
