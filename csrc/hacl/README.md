# csrc/hacl — HACL* Formally Verified C (Third-Party; MVP production under D06-C)

## Status

Owner decision D06-C (2026-12-15, `doc/recovery/OWNER-DECISIONS.md`): HACL*'s portable
`Hacl_*` C is the production runtime of the production MVP for SHA-512, ChaCha20, Poly1305,
ChaCha20-Poly1305, Keccak/SHA-3, HMAC and HKDF, and of X25519 (`Hacl_Curve25519_51`,
TODO M36E.2) and Ed25519 (`Hacl_Ed25519`, if its compatibility check passes, M36E.1), each
with an independent non-HACL* oracle (M36E.4); HACL*'s proofs are an upstream assumption
in the ledger (T10, M36E.5). No EverCrypt dispatch and no vectorised variant (M36E.3).
After the MVP, UmbraVOX's own KaRaMeL-extracted C replaces each primitive at parity and
this C becomes a test oracle only (TODO M36E.BF). Until then it is the runtime for the 6
primitives listed below, as before.
(X25519 uses the csrc/fiat/ bridge; Ed25519 runs the Haskell reference; neither uses
HACL*.  Runtime code of every primitive: doc/VERIFIED-C.md section 1.)

**Intended final state**: Our own formally-extracted C in `csrc/extracted/` will replace
HACL* in production. HACL* will then move to `contrib/hacl-oracle/` and serve as a
differential oracle.

**Do not add production callers** to HACL* directly. All callers go through
`src/UmbraVox/Crypto/Generated/FFI/<prim>.hs` which CryptoGen generates to call the
appropriate bridge function.

## Third-party provenance

HACL* is developed by Microsoft Research and Inria. It is NOT our code.
- Upstream: https://github.com/hacl-star/hacl-star
- Commit: 504c298, directory `dist/gcc-compatible/`; that tree is tracked at
  `contrib/oracles/src/hacl-star/dist/gcc-compatible/` and is the reference
  `./uv check provenance` compares this directory with
- License: MIT / Apache-2.0
- Formal basis: F* + Low* specifications extracted via KaRaMeL by the HACL* team

## Local modifications to vendored sources

Every file in this directory other than documentation is one of: the upstream
file of the same path in `dist/gcc-compatible/` at 504c298 with inserted
comment lines or the AVX2 include pair (`umbravox_avx2_begin.h` first,
`umbravox_avx2_end.h` last; M40.47); UmbraVOX's own C registered with origin
`own` in `csrc/PROVENANCE.tsv` (the `bridge_*.c` adapters and
`hacl_fsmath.c`); or a file in the table below.  `./uv check provenance` fails
on anything else, and on a table entry that is identical to upstream or not in
the tree.  A vendor refresh re-applies this table.

The table was completed on 2026-12-15, when the gate was added: before that it
listed only the AVX2 includes and `config.h`, and the five header changes
marked "found 2026-12-15" were undocumented.

| File | Change | Why |
|---|---|---|
| `Hacl_Chacha20_Vec256.c` | AVX2 include pair | TU uses AVX2 intrinsics; ISA enabled per translation unit (M40.47) |
| `Hacl_AEAD_Chacha20Poly1305_Simd256.c` | same | same |
| `Hacl_MAC_Poly1305_Simd256.c` | same | same |
| `config.h` | not upstream: project-owned config (`HACL_CAN_COMPILE_VALE/VEC128/VEC256`) | EverCrypt dispatch build flags |
| `umbravox_avx2_begin.h` | not upstream: project-owned | enables AVX2 for the three TUs above only |
| `umbravox_avx2_end.h` | not upstream: project-owned | restores the SSE4.2 baseline after them |
| `Hacl_Krmllib.h` | `static KRML_NOINLINE` declarations of the `FStar_UInt*_eq_mask`/`gte_mask` helpers (and the `FStar_UInt128` helpers) replaced by `extern` declarations; found 2026-12-15 | the helpers are defined once in `hacl_fsmath.c`, whose bodies equal upstream krmllib's `FStar_UInt_8_16_32_64.h` (7 functions compared 2026-12-15; `FStar_UInt16_gte_mask` is not defined) |
| `internal/Hacl_Krmllib.h` | same as `Hacl_Krmllib.h`; found 2026-12-15 | same |
| `internal/Hacl_Spec.h` | rewritten ("reconstructed"): includes `Hacl_Spec.h` instead of `../Hacl_Spec.h`, cipher-expansion macros typed `uint8_t`, Frodo definitions dropped; found 2026-12-15 | origin not recorded; the EverCrypt files compiled here use only the cipher-expansion values, which equal upstream |
| `internal/Hacl_Impl_Blake2_Constants.h` | rewritten ("reconstructed"): includes and `extern "C"` guard dropped; found 2026-12-15 | origin not recorded; the three tables (sigma, BLAKE2b and BLAKE2s IVs) equal upstream value for value (compared 2026-12-15) |
| `internal/libintvector.h` | upstream `libintvector.h` (top level), byte-identical, placed under `internal/` | include path of the vendored sources |
| `Hacl_MAC_Poly1305_Simd128.h` | MIT notice and one declaration re-wrapped, comment added; found 2026-12-15 | origin not recorded; the notice's words are unchanged |
| `Hacl_MAC_Poly1305_Simd256.h` | same | same |

## AES-256-GCM is not here (M40.87)

From M38.2 to M40.86 the library used EverCrypt's AES-NI implementation
(`bridge_aesgcm.c` → `EverCrypt_AEAD.c` → Vale assembly), which needs
AES-NI, PCLMULQDQ and AVX. Decision T09 replaced it with UmbraVOX's own
verified implementation, extracted by KaRaMeL into `csrc/extracted/`
(see `csrc/extracted/README.md`). Those files are removed:
`bridge_aesgcm.c`, `EverCrypt_AEAD.c`, `EverCrypt_AEAD.h`, `Vale.c`,
`aesgcm-x86_64-linux.S`, `aesgcm-x86_64-darwin.S` and
`internal/EverCrypt_AEAD.h`. `scripts/check-isa-baseline.sh` fails if one
of them returns or if any C object contains an AES-NI, PCLMULQDQ or
SHA-extension instruction.

What remains of EverCrypt here serves only the ChaCha20-Poly1305 dispatch:
`EverCrypt_AutoConfig2.c` (the gates), `cpuid-x86_64-linux.S` (the probe
object, Linux x86-64 only) and `internal/Vale.h` (the probe declarations;
its AES-GCM declarations have no definition). On macOS there is no probe
object, so `HACL_CAN_COMPILE_VALE` is 0 there and `EverCrypt_AutoConfig2_init`
runs no probes: ChaCha20-Poly1305 takes its scalar path on macOS.

Background: with `-mavx -mavx2` in the package-wide cabal `cc-options`, GCC
auto-vectorized unrelated scalar C (HMAC, SHA-2, HKDF, the fiat bridges), so the
binary required AVX and crashed with SIGILL on any AVX-less CPU (the faulting
instruction was the VEX `vpxor %xmm0,%xmm0,%xmm0` that GCC emitted as the
first instruction of `Hacl_HMAC_compute_sha2_512`). cabal has no per-file
cc-options, so the global flags now describe the x86-64 SSE4.2 baseline and
only the three AVX2 translation units opt in through the project-owned
`umbravox_avx2_begin.h` / `umbravox_avx2_end.h` pair (`#pragma GCC
push_options` + `target("avx2,avx,bmi,bmi2")`). Execution of those units is
reachable only through EverCrypt's runtime `has_vec256()` gate (AVX2 + OSXSAVE
+ XCR0.YMM). `bridge_chacha20poly1305.c` (project-owned) additionally calls
`EverCrypt_AutoConfig2_init()` before dispatch so the gate is actually armed.

The `bridge_*.c` files, `config.h`, `evercrypt_targetconfig.h` and the
`umbravox_avx2_*.h` headers are UmbraVox-owned, not vendored.

## Path to test-only (charter: HACL* is an oracle only)

`doc/PROJECT-CHARTER.md` moves HACL* to `contrib/hacl-oracle/` primitive by
primitive, as each primitive's own extracted C takes over.  A file can leave
the shipped binaries only when no runtime code calls it, which for the SHA-2
group means three primitives at once (TODO M36D.SHA2):

- `Hacl_Hash_SHA2.c` is called by `bridge_sha512.c` (SHA-512) and by
  `Hacl_HMAC.c` (HMAC), and `Hacl_HKDF.c` calls `Hacl_HMAC.c`.  SHA-256 no
  longer needs it (2026-12-15), but it stays linked until SHA-512, HMAC and
  HKDF run on extracted C as well.
- `Hacl_HMAC.c` is the only reason `Hacl_Hash_Blake2b.c`, `Hacl_Hash_Blake2s.c`,
  `Hacl_Hash_MD5.c` and `Hacl_Hash_SHA1.c` are linked; they go with it.
- "Test-only" is enforced, not intended: the files are listed only in the
  test-suite stanza's `c-sources`, test code reaches them only through its own
  foreign imports (as `Test.Crypto.Extracted.SHA256` does for
  `Hacl_Hash_SHA2_hash_256` today), and `scripts/check-isa-baseline.sh` fails
  if a shipped executable defines one of their symbols.

They are kept rather than deleted because an independently written and
independently verified implementation is the strongest differential oracle
available.

## Primitives covered (production until the M36E.BF backfill)

The following primitives use HACL* C as production, wired through CryptoGen FFI:
- SHA-512 (bridge_sha512.c → Hacl_Hash_SHA2_hash_512)
- ChaCha20 (bridge_chacha20.c → Hacl_Chacha20_*)
- Poly1305 (bridge_poly1305.c → Hacl_MAC_Poly1305_*)
- Keccak/SHA-3 (bridge_keccak.c → Hacl_Hash_SHA3_*; also the FIPS 202 of the ML-KEM-768 runtime, through `csrc/mlkem-native/integration/umbravox/fips202_hacl.h`, T13)
- HMAC (bridge_hmac.c → Hacl_HMAC_*)
- HKDF (bridge_hkdf.c → Hacl_HKDF_*)

(HMAC and HKDF hash with HACL*'s own SHA-256 inside `Hacl_HMAC.c`.)

SHA-256 and AES-256-GCM run UmbraVOX's own extracted C (`csrc/extracted/`);
HACL*'s `Hacl_Hash_SHA2_hash_256` is a test oracle for SHA-256
(`Test.Crypto.Extracted.SHA256`).

`Hacl_Ed25519.c` and `Hacl_Curve25519_51.c` (upstream, byte-identical) are
test-only already (2026-12-15): role `test-oracle` in `csrc/PROVENANCE.tsv`,
compiled by the test-suite stanza only, the independent Ed25519 of
`differential-fiat-vs-cryptogen`.  `./uv check provenance` fails if the
library compiles them; `scripts/check-isa-baseline.sh` fails if an executable
other than `umbravox-test` holds their symbols.

## Differential oracle role

Charter requirement: for each primitive, HACL* = CryptoGen oracle C
(csrc/generated/<prim>.c) = our extracted C, plus the Haskell reference
(src/UmbraVox/Crypto/<prim>.hs); any divergence is a bug.  Today HACL* is
compared with the Haskell reference only (suite differential-hacl-vs-cryptogen),
and with the extracted C for SHA-256; the CryptoGen C of these primitives is
compiled nowhere (TODO M36D.PROV).

## Migration plan

See doc/IMPLEMENTATION-PLAN.md M36B for the KaRaMeL extraction plan. As each primitive
gets our own extracted C, its HACL* files will move to contrib/hacl-oracle/.
Done: AES-256-GCM (M40.87) and SHA-256 (2026-12-15), both in `csrc/extracted/`;
the extraction tool is `scripts/fstar-extract.sh` and its drift gate is
`./uv check extracted-drift`.  HACL*'s SHA-2 file can leave the library only
with SHA-512, HMAC and HKDF (TODO M36D.SHA2).

## What HACL* Is

HACL* is written in Low* (a subset of F*) and extracted to portable C via the
KaRaMeL compiler. The extraction preserves machine-checked proofs of:

- Functional correctness (output matches the F* spec on all inputs)
- Memory safety (no buffer overflows, no use-after-free)
- Constant-time execution (no secret-dependent branches or memory accesses)

The extracted C files are ordinary C with no runtime dependency on F* or
KaRaMeL. They compile with any standard C compiler.

## Vendored files

The vendored files are the upstream files of the same path, checked as above;
the list is the directory itself (`VENDORING.md` describes a refresh).
`Hacl_SHA2_Types.h` is upstream and included by nothing.

Coverage note: AES-256, AES-GCM, and ML-KEM-768 have no HACL* C coverage (see
`doc/hacl-evaluation.md` §2 for the structural reasons). AES-256-GCM is
UmbraVOX's own verified C in `csrc/extracted/` since M40.87.

The KaRaMeL runtime headers are not a second copy under `csrc/hacl/krml/`.
Since M40.87 the tree has one krmllib, `csrc/krml/`, which
`scripts/fstar-extract.sh` copies from the KaRaMeL home and lists with
sha256 in `csrc/krml/KRMLLIB.txt`; the HACL* sources include it from there.
