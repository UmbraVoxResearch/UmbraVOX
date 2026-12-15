# csrc/extracted — C that KaRaMeL extracts from UmbraVOX's verified Low*

This directory holds the production C of the primitives UmbraVOX verifies
itself: an F* specification, a Low* implementation proved against it, and the
C that KaRaMeL extracts from that implementation. The C is compiled exactly
as extracted. Nobody edits it by hand and nothing in it is checked at the C
level; the assurance comes from the F* proofs.

## Contents (AES-256-GCM M40.87, SHA-256 2026-12-15)

| File | Origin | Role |
|------|--------|------|
| `Impl_AES256GCM_Api.c`, `Impl_AES256GCM_Api.h`, `internal/Impl_AES256GCM_Api.h`, `internal/FStar.h`, `internal/Prims.h` | KaRaMeL, generated | AES-256-GCM: key schedule, CTR, GHASH, tag check |
| `Impl_SHA256_Api.c`, `Impl_SHA256_Api.h`, `internal/Impl_SHA256_Api.h` | KaRaMeL, generated | SHA-256 (FIPS 180-4) |
| `MANIFEST.txt` | generated | sha256 of the generated files, of the 18 F* sources read and of the F* and KaRaMeL binaries |
| `aesgcm.c` | hand-written (116 lines) | the AES-256-GCM FFI adapter: keeps the `umbravox_aes256gcm_*` ABI, owns the scratch buffer, zeroes it |
| `sha256.c` | hand-written (62 lines) | the SHA-256 FFI adapter: keeps the `sha256_hash` / `sha256_link_probe` ABI, owns the scratch (state, schedule, last blocks), zeroes it |

The krmllib runtime the generated C needs (4 C sources, 18 headers) is
vendored in `csrc/krml/` and listed in `csrc/krml/KRMLLIB.txt`.

F* sources: `test/evidence/formal-proofs/fstar/Impl.AES256GCM.{Sbox,AES,CT,GF128,SpecAux,Buf,Low,GCM,Api}.fst`
on top of `Spec.{AES256,GaloisField,GCM,UIntFacts}.fst`. `Impl.AES256GCM.Api`
is the bundle's entry module; the F* gate (`./uv verify`) proves all nine
implementation modules.

SHA-256: `test/evidence/formal-proofs/fstar/Impl.SHA256.{Core,SpecAux,Low,Api}.fst`
on top of `Spec.SHA256.fst`; `Impl.SHA256.Api.sha256` is proved equal to
`Spec.SHA256.sha256` for every message shorter than 2^32 bytes (the F* gate
passed all four modules and `Spec.SHA256` itself on 2026-12-15; before
that day's proof repairs `Spec.SHA256` failed or timed out in the gate).

Still to extract (the runtime keeps the interim implementations until then):
SHA-512, ChaCha20, Poly1305, Keccak/SHA-3, HMAC, HKDF, X25519, Ed25519, VRF,
ML-KEM-768 (runtime code of each: `doc/VERIFIED-C.md` section 1).

## How the C is produced

```sh
./uv exec -- bash scripts/fstar-extract.sh            # regenerate (dev VM)
./uv exec -- bash scripts/fstar-extract.sh --check    # must equal a fresh extraction
./uv check extracted-drift                             # the same, as a gate
```

`scripts/fstar-extract.sh` runs F* and KaRaMeL from the dev VM image, and
fails closed: any F* or KaRaMeL message other than an explicit allowlist
stops it, an unexpected file among the outputs stops `--check`, and every
committed file is byte-compared with a fresh extraction. A hand edit, a
changed F* source and a tool update all turn the gate red. Two runs give
identical bytes (verified 2026-12-13: the header of each generated file
records the complete invocation, with fixed paths).

The script is not a verifier. It reads the F* modules in `--lax` mode; the
proofs are checked by the F* gate, which is why `MANIFEST.txt` also hashes
the sources: a source that changes without a new extraction is drift.

KaRaMeL options that matter:

- `-bundle 'Impl.AES256GCM.Api=Impl.AES256GCM.*,Spec.*[rename-prefix]'`:
  one C file; the bundled functions carry the prefix `Impl_AES256GCM_Api_`
  (the leaf helpers are C `static`; the loop functions made from tail calls
  have external linkage under that prefix).  Two functions, the wrappers,
  are declared in the header; the adapter calls nothing else.
- `-bundle 'Impl.SHA256.Api=Impl.SHA256.*,Spec.*[rename-prefix]'`: the same
  for SHA-256; its header declares only `Impl_SHA256_Api_sha256` (the other
  helpers are F* `private`).  It uses no krmllib integer helpers, so it
  produces no `internal/FStar.h` or `internal/Prims.h` and no "not Low*"
  declarations.
- `-ftail-calls`: the F* loops are tail-recursive functions. With this option
  KaRaMeL emits 13 C `while` loops; without it the C keeps 13 recursive
  calls, and whether they use constant stack then depends on the C
  compiler's optimization level. `scripts/check-isa-baseline.sh` rejects a
  self-call in the built object.

## Properties of the AES-256-GCM implementation (decision T09)

- **One code path** for every CPU: no cpuid probe, no AES-NI, no PCLMULQDQ,
  no AVX. The object scans of `scripts/check-isa-baseline.sh` enforce it.
- **Constant time** by construction of the Low* code (`Impl.AES256GCM.CT`):
  the S-box is computed by inversion in GF(2^8) with branch-free squaring
  and masked selection, and the tag is compared by an accumulating
  branch-free equality (`ct_eq_buf`). Every branch in the generated C is on
  a public value: loop bounds, a round or word index, or the tag result,
  which only selects the zeroing of the output and the return code (the
  success bit the caller receives either way). On a tag mismatch the
  adapter returns `3` with the plaintext buffer zeroed.
- **Portable by construction**: C11 on top of krmllib, no intrinsics, no
  assembly. It has been built and tested on Linux x86-64 only; the macOS
  and Windows lanes are informational and have not compiled it.

## Properties of the SHA-256 implementation

- **One code path**, no SHA extensions, no cpuid, no recursion (enforced by
  `scripts/check-isa-baseline.sh`).
- **No secret-dependent branch or index** by construction: every branch and
  index depends on the message length or a loop counter.  Not proved (plain
  machine integers; see limitation 3 and TODO M36D.CT).
- **Lengths** are `uint32_t`; the Haskell wrapper refuses messages of 2^32
  bytes or more (`len32`).  Input and output must not overlap.
- **Throughput** about 74 MB/s in the dev VM (`extracted-sha256`, 4 x 1 MiB).
- **Tests** (`extracted-sha256`): FIPS 180-4 vectors, every length 0..300 and
  200 random lengths against the Haskell reference and HACL*, buffer and
  length-guard tests.  The charter's CryptoGen leg is missing (TODO
  M36D.PROV).

## Known limitations

1. **Throughput is low.** Measured 2026-12-13 in the 2-vCPU dev VM by the
   `extracted-gcm` suite on an otherwise idle VM: 0.09 MB/s to encrypt and
   0.10 MB/s to decrypt a 256 KiB message (about 2.9 s and 2.6 s), and
   0.03 MB/s in an earlier measurement while an F* verification shared the
   VM; a small message costs 0.15–0.2 ms (key schedule
   plus two block cipher passes). The S-box inversion dominates. This is
   enough for text messages and for the field-level encryption of
   `UmbraVox.Storage.Encryption` (short fields, empty AAD) and too slow for
   bulk data (1 MB ≈ 10 s). A performance work order follows; it must keep
   the single code path (no AES-NI, no dispatch).
2. **25 declarations are "not Low\*".** Their loop indices are `Prims.int`,
   so index arithmetic goes through the krmllib int32 runtime
   (`csrc/krml/runtime/`, 4 short C sources). That runtime is therefore part
   of the trusted computing base. The exact list is `NOT_LOWSTAR` in
   `scripts/fstar-extract.sh`; the script fails if KaRaMeL reports any other
   declaration or stops reporting a listed one. In all of them the `Prims.int`
   values are bounded loop counters and byte positions (reviewed; the list
   contains whole functions, operators and four `Spec` helpers, not only
   counters). Follow-up: UInt32-indexed twins plus bridging lemmas, which
   empties the list and removes the runtime sources.
3. **No C-level constant-time gate.** The branch check of `./uv check`
   ("no `if (` at all") applies to `csrc/generated/` (CryptoGen output) and
   cannot apply here: loops and the tag check need branches on public
   values. For this directory the constant-time argument is the structure
   of the Low* code (the branch-free primitives of `Impl.AES256GCM.CT`,
   loops indexed by public counters): a reviewed property of the code, not
   a machine-checked theorem. `MANIFEST.txt` pins the C byte for byte, so
   a new branch cannot arrive without a new extraction.
4. `gcc -Wall -Wextra` reports `-Wparentheses` suggestions on the generated
   C (the precedence is right). The cabal build shows no warning.

All extracted C files carry the ASSURANCE_PENDING tag until expert review
(M35A+B+C) signs off. See doc/CRYPTO-SAFETY.md and the assurance matrix for
the assurance tracking system.
