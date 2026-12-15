# Third-Party Licenses — Oracle Sources

The source trees under `contrib/oracles/src/` are used **exclusively** to build
hermetic NixOS oracle VMs for differential testing against UmbraVOX's own
implementations.  They are **not** linked into, distributed with, or shipped as
part of UmbraVOX.  Each tree retains its original license.

The main UmbraVOX project is licensed under Apache-2.0.

---

## Vendored Sources

| Directory | Upstream | Commit | License |
|---|---|---|---|
| `src/kyber` | [UmbraVoxResearch/kyber](https://github.com/UmbraVoxResearch/kyber) | 4768bd3 | Apache-2.0 |
| `src/monocypher` | [LoupVaillant/Monocypher](https://github.com/LoupVaillant/Monocypher) | 077a010 | BSD-2-Clause / CC0-1.0 |
| `src/hacl-star` | [hacl-star/hacl-star](https://github.com/hacl-star/hacl-star) | 504c298 | MIT / Apache-2.0 |
| `src/boringssl` | [google/boringssl](https://github.com/google/boringssl) | main tip | OpenSSL / BSD / ISC (see src/boringssl/LICENSE) |
| `src/pqclean` | [PQClean/PQClean](https://github.com/PQClean/PQClean) | 202a8f9 (202a8f96315f9ed219387a50f7e40d04af037ea8; `crypto_kem/ml-kem-768/clean` and `common` equal upstream file for file, checked 2026-12-15) | Public Domain / CC0-1.0 / MIT (per algorithm) |
| `src/liboqs` | [open-quantum-safe/liboqs](https://github.com/open-quantum-safe/liboqs) | f986aea | MIT (see src/liboqs/LICENSE.txt) |
| `src/libsignal` | [signalapp/libsignal](https://github.com/signalapp/libsignal) | 46d867c | AGPLv3 (see src/libsignal/LICENSE) |
| `src/hacl-star` (interim: csrc/hacl/) | [hacl-star/hacl-star](https://github.com/hacl-star/hacl-star) | 504c298 | MIT / Apache-2.0 (see csrc/hacl/README.md) |
| mlkem-native inside `src/liboqs` (runtime copy: csrc/mlkem-native/, T13) | [pq-code-package/mlkem-native](https://github.com/pq-code-package/mlkem-native) | d2cae2be | Apache-2.0 OR ISC OR MIT (used under Apache-2.0; see csrc/mlkem-native/README.md) |
| fiat-crypto `fiat-c/src/curve25519_64.c` (vendored at csrc/fiat/, test oracle only; M36E.2a) | [mit-plv/fiat-crypto](https://github.com/mit-plv/fiat-crypto) | v0.1.6 (9d068246; byte-identical, csrc/fiat/SHA256SUMS) | MIT OR Apache-2.0 OR BSD-1-Clause (used under MIT; csrc/fiat/COPYRIGHT, LICENSE-MIT) |
| `contrib/karamel` (build tool — F* Low* → C extractor, not an oracle) | [FStarLang/karamel](https://github.com/FStarLang/karamel) | 4697965 | Apache-2.0 / MIT |

Each source tree's own LICENSE file is present under its directory and is
authoritative.

**`contrib/karamel`** is the KaRaMeL compiler (Low* → C), vendored full-source and
built from source as a local-path nixpkgs derivation (flake.nix `mkKaramelHome`).
Unlike the oracle sources above it is part of the assurance *toolchain* (M36A): it
extracts UmbraVOX's own formally-verified C into `csrc/extracted/` (first
primitive: AES-256-GCM, M40.87).  The compiler itself is a build-time dependency
and is not linked into the UmbraVOX binary. Its runtime library is: since M40.87
22 krmllib files of the same commit (18 headers and the four C sources
`prims.c`, `fstar_int32.c`, `fstar_uint8.c`, `fstar_uint32.c`) are vendored in
`csrc/krml/` with the Apache-2.0 and MIT license texts, because the extracted C
needs them. `scripts/fstar-extract.sh` copies them from the KaRaMeL home and
`csrc/krml/KRMLLIB.txt` lists their sha256.
Commit 4697965 (2026-03-25) is pinned to match the F* our toolchain ships
(2026.03.24~dev / nixpkgs ocaml5.4.1-fstar-2026.03.24): it is the first KaRaMeL
revision with the OCaml-5.4.0 build fix (PR #695) required by our OCaml 5.4.1, and
is contemporaneous with F* 2026.03.24 for krmllib extraction compatibility.

---

## Important Notes

- **`src/libsignal`** is licensed under the GNU Affero General Public License v3
  (AGPLv3).  It is used only to build an oracle VM for differential testing; it
  is not linked into or distributed with UmbraVOX.

- **`src/boringssl`** is a Google project with a mix of OpenSSL, BSD, and ISC
  licensed components.  See `src/boringssl/LICENSE` for the full text.

- **`src/pqclean`** contains algorithm implementations with varying public-domain,
  CC0, and MIT licenses depending on the algorithm.  See individual
  `src/pqclean/crypto_*/*/LICENSE` files.

- **`csrc/hacl/` (will become `contrib/hacl-oracle/` after the MVP, TODO M36E.BF.13)**:
  HACL* is production C under owner decision D06-C (2026-12-15) until our own extraction
  of each primitive reaches parity; today for 6 cryptographic primitives (SHA-512, ChaCha20, Poly1305, Keccak/SHA-3,
  HMAC, HKDF; AES-256-GCM left in M40.87 and SHA-256 on 2026-12-15 for
  csrc/extracted/, where HACL*'s SHA-256 is a test oracle). It will be relocated to contrib/hacl-oracle/ as
  UmbraVOX's own KaRaMeL-extracted C (csrc/extracted/) replaces it primitive-by-primitive.

- **`csrc/fiat/`**: genuine fiat-crypto v0.1.6 GF(2^255-19) field arithmetic, a test
  oracle only (the field code of the X25519 ladder oracle in umbravox-test; M36E.2a,
  2026-12-15). It is no production C: X25519 and Ed25519 run on HACL* (M36E.1/2). Until
  M36E.2a this directory held a file labelled fiat-crypto that was not its output
  (csrc/fiat/README.md).

---

## Refreshing a Vendored Source

To update a vendored source to a newer commit:

```sh
rm -rf contrib/oracles/src/<name>
git clone --depth=1 https://github.com/<owner>/<repo> contrib/oracles/src/<name>
rm -rf contrib/oracles/src/<name>/.git
# Update the commit SHA in this file
git add contrib/oracles/src/<name> contrib/oracles/THIRD_PARTY_LICENSES.md
git commit -m "chore(oracles): refresh <name> to <new-sha>"
```
