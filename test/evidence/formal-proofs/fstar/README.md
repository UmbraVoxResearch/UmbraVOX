# UmbraVOX F* Formal Verification Specifications

Formal specifications of UmbraVOX cryptographic primitives written in
F* (https://fstar-lang.org). These specifications are handwritten formal
models of the intended standards targets. They are not generated from NIST or
RFC prose.

## Current Assurance Boundary

The current repository does **not** have a three-way, independent production
assurance stack.

What is true today:

- the active runtime crypto path is handwritten Haskell
- the F* suite is a handwritten formal model layer; the complete
  `./uv verify` runs are **not** green (the per-module state of the latest
  complete run is recorded under M40.75 in
  `doc/recovery/MVP-IMPLEMENTATION-STATUS.md`; a `[FAIL]` or `[TIMEOUT]`
  module is open work, never a pass)
- the generated Haskell namespace is wrapper-style and delegates to the active
  handwritten Haskell implementations
- the generated C artifacts are currently link-probe stubs
- the generated FFI modules currently call the C probes and then delegate back
  to handwritten Haskell crypto

What is **not** true today:

- the generated C path is not an independent active cryptographic
  implementation
- the generated FFI path is not an independent semantic execution path
- the repo does not yet have a machine-checked refinement proof from the F*
  models to the active Haskell implementation
- the repo should not currently claim DAL-A/DO-style publication assurance

## Current Evidence Structure

### 1. F* Specification -> Standards Model
Each `.fst` file is a handwritten formalization of the intended NIST/RFC or
protocol target. Structural lemmas are machine-checked by F* and Z3.
Some parts of the current proof corpus still rely on `assume`-based trusted
facts or placeholder security axioms.

### 2. Haskell Implementation -> Runtime Test Evidence
The Haskell implementation is tested against NIST/RFC vectors, property tests,
fuzz tests, edge cases, and end-to-end integration suites. This is the main
evidence for the active runtime semantics today.

### 3. Generated Surface Participation
The generated Haskell/C/FFI surfaces are wired into the build and exercised by
wrapper/linkage parity checks. This is useful coverage, but it is not
independent cryptographic assurance.

## Module Inventory

| Module | Standard | F* Spec | Haskell | C FFI | KAT Vectors | Status |
|--------|----------|---------|---------|-------|-------------|--------|
| SHA-256 | FIPS 180-4 | Spec.SHA256.fst | SHA256.hs | probe/bridge only | 9 NIST | model + runtime evidence |
| SHA-512 | FIPS 180-4 | Spec.SHA512.fst | SHA512.hs | probe/bridge only | 4 NIST | model + runtime evidence |
| HMAC | RFC 2104 | Spec.HMAC.fst | HMAC.hs | probe/bridge only | 10 RFC 4231 | model + runtime evidence, assumption-heavy |
| HKDF | RFC 5869 | Spec.HKDF.fst | HKDF.hs | probe/bridge only | 3 RFC 5869 | model + runtime evidence, assumption-heavy |
| AES-256 | FIPS 197 | Spec.AES256.fst | AES.hs | probe/bridge only | 3 NIST | model + runtime evidence |
| GF(2^128) | SP 800-38D | Spec.GaloisField.fst | GCM.hs | n/a | - | model component |
| AES-GCM | SP 800-38D | Spec.GCM.fst | GCM.hs | probe/bridge only | 2 NIST | model + runtime evidence, assumption-heavy |
| ChaCha20 | RFC 8439 | Spec.ChaCha20.fst | Random.hs | probe/bridge only | 3 RFC | model + runtime evidence |
| X25519 | RFC 7748 | Spec.X25519.fst | Curve25519.hs | probe/bridge only | 6 RFC | model + runtime evidence |
| Ed25519 | RFC 8032 | Spec.Ed25519.fst | Ed25519.hs | n/a | 3 RFC | model + runtime evidence |
| Keccak/SHA-3 | FIPS 202 | Spec.Keccak.{Permutation,Sponge,SHA3}.fst | Keccak.hs | probe/bridge only | 10 NIST | model + runtime evidence |
| ML-KEM-768 | FIPS 203 | Spec.MLKEM768.fst | MLKEM.hs | probe/bridge only | 8 self | model + runtime evidence |
| VRF | RFC 9381 | **TODO** | **TODO** | TODO | - | not active |

## What Each File Proves

### Spec.SHA256.fst
- Pure functional specification of SHA-256 matching FIPS 180-4
- Padding correctness (output length is a multiple of block size)
- Compression function preserves 8-word state length
- Logical function identities for Ch and Maj
- Output is always exactly 32 bytes
- KAT vectors: `""`, `"abc"`, and the 448-bit two-block message

### Spec.SHA512.fst
- Pure functional specification of SHA-512 matching FIPS 180-4
- Padding with 128-bit length field for 1024-bit blocks
- All structural properties analogous to SHA-256
- KAT vectors: `""` and `"abc"`

### Spec.HMAC.fst
- Generic HMAC construction parameterized over hash function
- Key preparation: hashing long keys, zero-padding short keys
- HMAC structural lemma: two nested hash invocations
- PRF security assumption (stated as axiom per Bellare-Canetti-Krawczyk)
- KAT vectors from RFC 4231 Test Cases 1 and 2

### Spec.HKDF.fst
- Extract-then-Expand structure with HMAC
- Default salt behavior (zero-filled when empty)
- Output length refinement type guarantees
- Maximum output length constraint (255 * HashLen)
- KAT vectors from RFC 5869 Test Case 1 (Extract, Expand, and combined)

### Spec.AES256.fst
- Complete AES-256 specification: SubBytes, ShiftRows, MixColumns, AddRoundKey
- S-box and inverse S-box as lists looked up by a list recursion
  (FIPS 197 Table 4/5), so the table normalizes on literal bytes
- GF(2^8) arithmetic with xtime and gmul
- Key expansion for AES-256 (8-word key, 14 rounds, 60 schedule words)
- Cipher and InvCipher round sequences
- S-box/InvS-box roundtrip lemma
- Encrypt/Decrypt roundtrip lemma
- Known-answer tests in `Spec.AES256KAT.fst`: FIPS 197 Appendix C.3 and
  SP 800-38A F.1.5, encrypt and decrypt, proved by normalizer evaluation

### Impl.AES256GCM.Sbox.fst
- The circuit S-box of the portable constant-time AES-256 (T09): xtime by a
  mask instead of a branch, squaring, shift-and-xor multiplication,
  inversion by exponentiation x^254, and rotate
- Proved equal to the specification at every byte: `sbox_ct_correct`
  (`sbox_ct b == S.sub_byte b`), the 256-entry table by `assert_norm`,
  `sub_word_ct_eq`, `rot_word_ct_eq`, `rcon_ct_eq`
- The first implementation module in the verification gate
  (`UmbraVox.Tools.FStarVerify.verifiedImplModules`)

### Spec.GaloisField.fst
- GF(2^128) element representation as (UInt64, UInt64) pairs
- XOR (addition), schoolbook multiplication with MSB-first ordering
- Reduction polynomial R = 0xe1 || 0^120
- Algebraic properties: commutativity, associativity, identity, self-inverse
- Byte-sequence roundtrip conversion

### Spec.GCM.fst
- GHASH universal hash function
- GCTR counter-mode encryption
- GCM-AE (authenticated encryption) and GCM-AD (authenticated decryption)
- Constant-time tag comparison
- Encrypt/decrypt roundtrip lemma
- Tag integrity (tampering detected)
- GHASH universal hash and linearity properties
- KAT vectors: NIST Test Cases 14 (empty) and 16 (with data)

### Spec.ChaCha20.fst
- Quarter-round specification with RFC 8439 test vectors
- Double-round structure (column + diagonal)
- Initial state construction from key/nonce/counter
- KAT vectors: RFC 8439 Section 2.3.2 and 2.4.2

### Spec.X25519.fst
- Field arithmetic mod p = 2^255 - 19
- Montgomery ladder with a24 = 121666
- Scalar clamping per RFC 7748 Section 5
- DH commutativity lemma: [a]([b]G) = [b]([a]G)
- KAT vectors: RFC 7748 Section 6.1 vectors 1-2 + shared secret

### Spec.Ed25519.fst
- Twisted Edwards curve: -x^2 + y^2 = 1 + d*x^2*y^2
- Extended coordinates (X, Y, Z, T)
- Point addition, doubling, scalar multiplication
- Basepoint construction from y = 4/5
- Key generation, signing (RFC 8032 Section 5.1.6), verification
- Sign-then-verify roundtrip lemma
- KAT vectors: RFC 8032 Section 7.1 Test Vectors 1-2

### Spec.Keccak.Permutation.fst
- Keccak-f[1600] permutation: theta, rho, pi, chi, iota
- 24 round constants and 25 rotation offsets
- State type (`keccak_state`), byte encoding helpers
- Structural lemmas: state size, permutation size preservation, chi identity

### Spec.Keccak.Sponge.fst
- Sponge construction: pad10*1, absorb, squeeze
- Padding structural lemmas (length divisibility, non-emptiness)

### Spec.Keccak.SHA3.fst
- SHA3-224/256/384/512 parameters (rate, suffix=0x06)
- SHAKE-128/256 XOF parameters (rate, suffix=0x1F)
- 7 KAT vectors (empty string for all variants + "abc" for SHA3-256)
- Output length structural lemmas

### Spec.Keccak.fst
- Thin re-export wrapper opening Permutation, Sponge, and SHA3 sub-modules

## Running Verification

### Prerequisites
- **F*** and **Z3**: in the dev VM image; nothing is installed on the host.
  All verification runs inside the VM through `./uv` (see AGENTS.md).

### Commands
```bash
# Verify every discovered module inside the dev VM: all Spec.*.fst files
# plus the Impl.*.fst files listed in UmbraVox.Tools.FStarVerify.verifiedImplModules.
# The runner takes no module argument; each module runs under its own
# wall-clock bound and is reported [PASS], [FAIL] or [TIMEOUT].
./uv verify

# Run the fast messaging-MVP gate
./uv test

# Run the generated/reference equivalence coverage
./uv test core
```

One module is verified with the implementation of `FStar.Seq` exposed
(`--expose_interfaces`, `FStar.Seq.Base.fst` on the command line): the
known-answer tests of `Spec.AES256KAT`.  F* keeps sequences abstract behind
`FStar.Seq.Base.fsti`, so without it the normalizer cannot evaluate the
specification and the known-answer test hangs (M40.75).

The other T09 modules are drafts outside the gate: `Impl.AES256GCM.AES`
(does not verify yet: Error 19 at `gmul_2`, M40.75),
`Impl.AES256GCM.CT` (a type error at its own signature), and the
`Impl.AES256GCM.GF128` and `Impl.AES256GCM.SpecAux` that depend on it.
They are not verified, not extracted and not linked; nothing in the runtime
depends on them.

## Design Decisions

- **`assume` usage**: the SHA-256 KAT vector lemmas use `assume` because
  fully normalizing a complete SHA-256 computation in the F* type checker
  is prohibitively slow.  These are validated by the Haskell test suite
  running the actual implementation against the same vectors.  Structural
  properties (length preservation, type refinements) are proven without
  `assume` where possible.  The AES-256 known-answer tests are **not**
  assumed: `Spec.AES256KAT` proves them by `assert_norm`, with the
  implementation of `FStar.Seq` exposed so that the normalizer evaluates
  the whole cipher (see the module comment and M40.75).

- **HACL* compatibility**: The module naming (`Spec.*`), use of
  `FStar.Seq`, `FStar.UInt32`/`UInt64`, and the separation of spec
  from implementation follow HACL*/EverCrypt conventions.

- **Separation of GaloisField**: GF(2^128) operations are factored
  into `Spec.GaloisField` for reuse and to isolate the algebraic
  properties from the GCM protocol logic.

- **3-way requirement**: F* formal verification is a MANDATORY design
  requirement for every cryptographic primitive (see doc/TODO.txt).
