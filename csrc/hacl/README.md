# csrc/hacl — HACL* Formally Verified C (Third-Party, INTERIM Production)

## Status

HACL* serves as the INTERIM production implementation for the 7 cryptographic primitives
listed below, until UmbraVOX's own KaRaMeL-extracted C (from our F* Low* specs) is ready.
(Ed25519 and X25519 use csrc/fiat/ bridges — not HACL*.)

**Intended final state**: Our own formally-extracted C in `csrc/extracted/` will replace
HACL* in production. HACL* will then move to `contrib/hacl-oracle/` and serve as a
differential oracle.

**Do not add production callers** to HACL* directly. All callers go through
`src/UmbraVox/Crypto/Generated/FFI/<prim>.hs` which CryptoGen generates to call the
appropriate bridge function.

## Third-party provenance

HACL* is developed by Microsoft Research and Inria. It is NOT our code.
- Upstream: https://github.com/hacl-star/hacl-star
- Commit: 504c298
- License: MIT / Apache-2.0
- Formal basis: F* + Low* specifications extracted via KaRaMeL by the HACL* team

## Local modifications to vendored sources (M40.47)

The vendored algorithm sources are upstream HACL* except for the following
UmbraVox-local, build-related edits. Every one of them is a one-line include
and is recorded here so a vendor refresh can re-apply them:

| File | Change | Why |
|---|---|---|
| `Hacl_Chacha20_Vec256.c` | `#include "umbravox_avx2_begin.h"` first, `umbravox_avx2_end.h` last | TU uses AVX2 intrinsics; ISA enabled per translation unit |
| `Hacl_AEAD_Chacha20Poly1305_Simd256.c` | same | same |
| `Hacl_MAC_Poly1305_Simd256.c` | same | same |
| `config.h` | project-owned config (`HACL_CAN_COMPILE_VALE/VEC128/VEC256`) | EverCrypt dispatch build flags |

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

## Primitives covered (interim production)

The following primitives use HACL* C as interim production, wired through CryptoGen FFI:
- SHA-256 (bridge_sha256.c → Hacl_Hash_SHA2_hash_256)
- SHA-512 (bridge_sha512.c → Hacl_Hash_SHA2_hash_512)
- ChaCha20 (bridge_chacha20.c → Hacl_Chacha20_*)
- Poly1305 (bridge_poly1305.c → Hacl_MAC_Poly1305_*)
- Keccak/SHA-3 (bridge_keccak.c → Hacl_Hash_SHA3_*)
- HMAC (bridge_hmac.c → Hacl_HMAC_*)
- HKDF (bridge_hkdf.c → Hacl_HKDF_*)

[Ed25519, X25519 use csrc/fiat/ bridge instead]

## Differential oracle role

HACL* output is compared against:
1. CryptoGen-generated C (csrc/generated/<prim>.c)
2. Haskell reference implementation (src/UmbraVox/Crypto/<prim>.hs)

Any divergence between the three is a bug.

## Migration plan

See doc/IMPLEMENTATION-PLAN.md M36B for the KaRaMeL extraction plan. As each primitive
gets our own extracted C, its HACL* files will move to contrib/hacl-oracle/.

## What HACL* Is

HACL* is written in Low* (a subset of F*) and extracted to portable C via the
KaRaMeL compiler. The extraction preserves machine-checked proofs of:

- Functional correctness (output matches the F* spec on all inputs)
- Memory safety (no buffer overflows, no use-after-free)
- Constant-time execution (no secret-dependent branches or memory accesses)

The extracted C files are ordinary C with no runtime dependency on F* or
KaRaMeL. They compile with any standard C compiler.

## Files to Vendor

The following files must be fetched from the upstream distribution and placed
here. See `VENDORING.md` for the exact fetch procedure.

### Algorithm sources

| File | Algorithm |
|---|---|
| `Hacl_SHA2_256.c` / `Hacl_SHA2_256.h` | SHA-256 |
| `Hacl_SHA2_512.c` / `Hacl_SHA2_512.h` | SHA-512 |
| `Hacl_Chacha20.c` / `Hacl_Chacha20.h` | ChaCha20 |
| `Hacl_Poly1305_32.c` / `Hacl_Poly1305_32.h` | Poly1305 (32-bit limbs) |
| `Hacl_SHA3.c` / `Hacl_SHA3.h` | Keccak / SHA-3 / SHAKE |
| `Hacl_HMAC.c` / `Hacl_HMAC.h` | HMAC (generic over hash) |
| `Hacl_HKDF.c` / `Hacl_HKDF.h` | HKDF (over HMAC) |

Coverage note: AES-256, AES-GCM, and ML-KEM-768 have no HACL* C coverage (see
`doc/hacl-evaluation.md` §2 for the structural reasons).

### Shared runtime headers

These headers are required by all algorithm sources above and must accompany
them:

| Path | Purpose |
|---|---|
| `Hacl_Krmllib.h` | KaRaMeL runtime (integer ops, endianness) |
| `krml/FStar_UInt128.h` | 128-bit integer support |
| `krml/FStar_UInt_8_16_32_64.h` | Fixed-width integer helpers |
| `krml/internal/target.h` | Compiler portability macros |
| `krml/lowstar_ignore.h` | `KRML_HOST_IGNORE` and related macros |
| `lib/memfunctions.h` | `memcpy`/`memset` wrappers |
