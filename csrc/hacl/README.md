# csrc/hacl — HACL* Formally Verified C (Third-Party, INTERIM Production)

## Status

HACL* serves as the INTERIM production implementation for the 6 cryptographic primitives
listed below, until UmbraVOX's own KaRaMeL-extracted C (from our F* Low* specs) is ready.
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

## Primitives covered (interim production)

The following primitives use HACL* C as interim production, wired through CryptoGen FFI:
- SHA-512 (bridge_sha512.c → Hacl_Hash_SHA2_hash_512)
- ChaCha20 (bridge_chacha20.c → Hacl_Chacha20_*)
- Poly1305 (bridge_poly1305.c → Hacl_MAC_Poly1305_*)
- Keccak/SHA-3 (bridge_keccak.c → Hacl_Hash_SHA3_*)
- HMAC (bridge_hmac.c → Hacl_HMAC_*)
- HKDF (bridge_hkdf.c → Hacl_HKDF_*)

(HMAC and HKDF hash with HACL*'s own SHA-256 inside `Hacl_HMAC.c`.)

SHA-256 and AES-256-GCM run UmbraVOX's own extracted C (`csrc/extracted/`);
HACL*'s `Hacl_Hash_SHA2_hash_256` is a test oracle for SHA-256
(`Test.Crypto.Extracted.SHA256`).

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
`doc/hacl-evaluation.md` §2 for the structural reasons). AES-256-GCM is
UmbraVOX's own verified C in `csrc/extracted/` since M40.87.

### Shared runtime headers

These headers are required by all algorithm sources above and must accompany
them:

| Path | Purpose |
|---|---|
| `Hacl_Krmllib.h` | KaRaMeL runtime (integer ops, endianness) |
| `lib/memfunctions.h` | `memcpy`/`memset` wrappers |

The KaRaMeL runtime headers are no longer a second copy under `csrc/hacl/krml/`.
Since M40.87 the tree has one krmllib, `csrc/krml/`, which
`scripts/fstar-extract.sh` copies from the KaRaMeL home and lists with
sha256 in `csrc/krml/KRMLLIB.txt`; the HACL* sources include it from there.
