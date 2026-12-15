# License Compatibility Analysis

## 1. Project License

UmbraVOX is licensed under **Apache-2.0**.

This document analyzes every dependency for license compatibility with
Apache-2.0 and documents any obligations that distribution creates.

## 2. Compatibility Matrix

| Dependency | License (SPDX) | Compatible? | Category | Notes |
|-----------|-----------------|-------------|----------|-------|
| GHC boot libs | BSD-3-Clause | Yes | Runtime | Permissive; requires copyright notice |
| SQLite | Public-domain | Yes | Runtime | No restrictions whatsoever |
| HACL* | Apache-2.0 | Yes | Runtime | Same license as UmbraVOX |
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

### 3.1 No Copyleft in the Runtime

Every component compiled into the UmbraVOX binary uses a permissive
license (Apache-2.0, BSD-3-Clause, MIT, or public domain). No copyleft
obligation propagates to the distributed binary.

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

### 3.5 HACL* Apache-2.0 Obligations

Apache-2.0 requires preservation of NOTICE files. When HACL* files are
vendored into `csrc/hacl/`, the upstream NOTICE file (if present) must
be preserved alongside the source. Apache-2.0 also requires that
modified files carry a notice stating they have been changed.

### 3.6 GHC Boot Libraries BSD-3-Clause

BSD-3-Clause requires that the copyright notice and list of conditions
appear in redistributions. Because GHC boot libraries are compiled into
the binary, the relevant copyright notices must be accessible. These
are included in the GHC distribution and preserved by the Nix build.

### 3.7 KaRaMeL krmllib Apache-2.0 / MIT Obligations

Since M40.87 the UmbraVox binary contains krmllib, the C runtime of KaRaMeL
(the extractor of UmbraVOX's own verified C).  Its files are vendored in
`csrc/krml/` together with both license texts (`LICENSE-APACHE`,
`LICENSE-MIT`), unmodified; `csrc/krml/KRMLLIB.txt` records which file comes
from where.  The MIT license requires the copyright notice and the permission
notice to travel with the software.

## 4. Distribution Checklist

When distributing UmbraVOX binaries:

1. Include the Apache-2.0 LICENSE file (repository root).
2. (Source distributions) keep `csrc/fiat/LICENSE-MIT` and `csrc/fiat/COPYRIGHT`
   with the fiat-crypto file; no shipped binary contains it.
3. Preserve any HACL* NOTICE file in `csrc/hacl/`.
   Include `csrc/krml/LICENSE-APACHE` and `csrc/krml/LICENSE-MIT` (the krmllib
   runtime is compiled into the binary since M40.87).
4. Include GHC boot library copyright notices (shipped with GHC; the Nix
   closure retains them).
5. No action needed for SQLite (public domain).
6. No action needed for build-time or test-time dependencies.

## 5. Related Documents

- [SBOM.md](SBOM.md) -- full dependency inventory with versions
- [VERIFIED-C.md](VERIFIED-C.md) -- provenance and trust properties of C code
- [LEGAL-NOTICE.md](LEGAL-NOTICE.md) -- general legal notice for the project
