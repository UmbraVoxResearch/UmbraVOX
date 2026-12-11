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
  complete run is recorded under M40.75, that of the AES-256 modules
  under M40.76, that of the GF(2^128) modules under M40.77 and that of
  the GCM modules under M40.79 in
  `doc/recovery/MVP-IMPLEMENTATION-STATUS.md`; a `[FAIL]`
  or `[TIMEOUT]` module is open work, never a pass)
- four implementation modules of the portable AES-256-GCM
  (`Impl.AES256GCM.Sbox`, `.AES`, `.CT`, `.GF128`) are proved equal to
  their specification by F* and are part of the gate; they are not
  extracted, not linked, and nothing in the runtime uses them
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
| AES-256 | FIPS 197 | Spec.AES256.fst; Impl.AES256GCM.{Sbox,AES,CT}.fst (not extracted) | AES.hs | probe/bridge only | 3 NIST | model + runtime evidence; implementation = specification proved in F* (M40.76) |
| GF(2^128) | SP 800-38D | Spec.GaloisField.fst; Impl.AES256GCM.GF128.fst (not extracted) | GCM.hs | n/a | none in F* | model component; implementation = specification proved in F* (M40.77) |
| AES-GCM | SP 800-38D | Spec.GCM.fst; Spec.GCMKAT.fst | GCM.hs | probe/bridge only | 2 GCM spec (McGrew-Viega) | specification verified in F* (M40.79); model + runtime evidence |
| ChaCha20 | RFC 8439 | Spec.ChaCha20.fst | Random.hs | probe/bridge only | 3 RFC | model + runtime evidence |
| X25519 | RFC 7748 | Spec.X25519.fst | Curve25519.hs | probe/bridge only | 6 RFC | model + runtime evidence |
| Ed25519 | RFC 8032 | Spec.Ed25519.fst | Ed25519.hs | n/a | 3 RFC | model + runtime evidence |
| Keccak/SHA-3 | FIPS 202 | Spec.Keccak.{Permutation,Sponge,SHA3}.fst | Keccak.hs | probe/bridge only | 10 NIST | model + runtime evidence |
| ML-KEM-768 | FIPS 203 | Spec.MLKEM768.fst | MLKEM.hs | probe/bridge only | 8 self | model + runtime evidence |
| VRF | RFC 9381 | **TODO** | **TODO** | TODO | - | not active |

## What Each File Proves

The lists below state what each file *contains*.  Whether F* accepted a
file is a separate question, answered by the gate (see Running
Verification); several specification modules still fail there.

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
- GF(2^8) arithmetic with `xtime` and the field product `gmul`.  `gmul`
  recurses on its first argument (the multiplier), so the constant-first
  products of MixColumns and InvMixColumns are its base cases; `gmul_2`
  and `gmul_3` state the two MixColumns multipliers as lemmas (M40.76)
- Key expansion for AES-256 (8-word key, 14 rounds, 60 schedule words)
- Cipher and InvCipher round sequences
- Helper lemmas for the solver: table lookup, a byte of SubWord, the Rcon
  values, the key-schedule prefix and its length, the two multipliers
- No algebraic property of the cipher is proved in this file (in
  particular no inverse relationship between cipher and inverse cipher);
  it is the executable specification that the known-answer tests and the
  implementation modules refer to
- Known-answer tests in `Spec.AES256KAT.fst`: FIPS 197 Appendix C.3 and
  SP 800-38A F.1.5, encrypt and decrypt, proved by normalizer evaluation;
  FIPS 197 Section 4.2's worked example of the field product; and the six
  multipliers of MixColumns/InvMixColumns against all 256 bytes in either
  argument position, compared with an independent product written in
  integer arithmetic (M40.76)

### Impl.AES256GCM.Sbox.fst
- The circuit S-box of the portable constant-time AES-256 (T09): xtime by a
  mask instead of a branch, squaring, shift-and-xor multiplication,
  inversion by exponentiation x^254, and rotate
- Proved equal to the specification at every byte: `sbox_ct_correct`
  (`sbox_ct b == S.sub_byte b`), the 256-entry table by `assert_norm`,
  `sub_word_ct_eq`, `rot_word_ct_eq`, `rcon_ct_eq`
- The first implementation module in the verification gate
  (`UmbraVox.Tools.FStarVerify.verifiedImplModules`)

### Impl.AES256GCM.AES.fst
- The portable constant-time AES-256 block cipher (T09): the state is
  four 32-bit words read at fixed positions, `xtime` selects by a mask
  instead of a branch, and the S-box is the circuit of
  `Impl.AES256GCM.Sbox` -- no table indexed by secret data and no branch
  on secret data
- Key schedule (`aes_expand_ct`), cipher round (`cipher_round_ct`), the
  round loop and the whole cipher, each proved equal to the specification
  for every key and input: `aes_expand_ct_eq`,
  `aes256_encrypt_block_ct_eq` (`aes256_encrypt_block_ct key pt ==
  S.aes_encrypt key pt`) and `aes256_encrypt_ct_eq` (byte-sequence form)
- The proofs relate each transform to the specification byte by byte;
  the per-byte lemmas enumerate the sixteen state positions with literal
  indices, which need the implementation of `FStar.Seq` exposed (M40.76)
- The constant-time property is by construction and is not itself a
  theorem of this file; the file proves functional equivalence
- Verified, in the gate since M40.76; not extracted, not linked

### Impl.AES256GCM.CT.fst
- Branch-free primitives for the Low* AES-256-GCM: 8-bit and 64-bit masks
  (`mask8`, `mask64`), the conditional exclusive-or `cxor64`, each with a
  lemma giving its exact value (`and_mask8`, `and_mask64`, `and_mask64'`,
  `v_mask64`, `cxor64_eq`)
- Verified with the default flags (the module does not use `FStar.Seq`);
  in the gate since M40.76; used by `Impl.AES256GCM.GF128`, not extracted

### Impl.AES256GCM.GF128.fst
- The constant-time GF(2^128) multiplier of GHASH (SP 800-38D Section
  6.3): for each bit of X, V is XORed into Z through a mask, and V is
  shifted right with the reduction polynomial selected by a mask -- no
  branch and no table access that depends on secret data; only the loop
  index selects which half of X is read
- Proved equal to the specification for every pair of elements:
  `gf_mul_ct_eq` (`gf_mul_ct x y == Spec.GaloisField.gf_mul x y`), by
  induction on the loop index over three step lemmas (`xbit_mask_test`,
  `zstep_eq`, `shift_ct_eq`)
- The step facts come from the mask lemmas of `Impl.AES256GCM.CT` and
  the integer lemmas of `Spec.UIntFacts`; verified with the default
  flags (the module does not use `FStar.Seq`)
- Verified, in the gate since M40.77; not extracted, not linked.  No
  known-answer test runs through this multiplier yet: the GCM
  known-answer tests (`Spec.GCMKAT.fst`, M40.79) evaluate the
  specification, `Spec.GaloisField.gf_mul`, not this implementation

### Spec.GaloisField.fst
- GF(2^128) element representation as (UInt64, UInt64) pairs
- XOR (addition), schoolbook multiplication with MSB-first ordering
- Reduction polynomial R = 0xe1 || 0^120
- Algebraic properties: commutativity, associativity, identity, self-inverse
- Byte-sequence roundtrip conversion
- No known-answer test of the field product is in this file; the GCM
  known-answer tests of `Spec.GCMKAT.fst` (M40.79) exercise it, as a
  part of GHASH
- Verified; in the gate since it is discovered as a `Spec.*` module.  A
  cold run failed at `v_be_bytes_to_uint64` until M40.77: a private
  helper lemma was asked for multiples of 48, 16 and 32 where the
  callers meant 2^48, 2^16 and 2^32

### Spec.GCM.fst
- GHASH universal hash function
- GCTR counter-mode encryption
- GCM-AE (authenticated encryption) and GCM-AD (authenticated decryption)
- Constant-time tag comparison
- Encrypt/decrypt roundtrip lemma
- Tag integrity (tampering detected)
- GHASH universal hash and linearity properties
- Proved for every block cipher that meets the length contract of
  `aes_encrypt_fn_full`; the file has no `assume` and no `admit`
- Verified; in the gate since it is discovered as a `Spec.*` module.
  It was an unverified draft until M40.79, which repaired it (the
  goals, the times and the evidence rule are recorded there)
- The known-answer tests are not in this file: they are in
  `Spec.GCMKAT.fst`, because they need the implementation of
  `FStar.Seq` exposed and this module does not

### Spec.GCMKAT.fst
- Known-answer tests of the GCM specification of McGrew and Viega
  ("The Galois/Counter Mode of Operation (GCM)", Appendix B, AES Test
  Vectors): Test Case 13 (all-zero 256-bit key, all-zero 96-bit IV,
  empty plaintext, tag `530f8afb…738b`) and Test Case 15
  (`feffe992…8308` twice, IV `cafebabe…f888`, 64 bytes of plaintext,
  ciphertext `522dc1f0…15ad`, tag `b094dac5…cc6c`)
- Proved by `assert_norm` evaluation of `Spec.GCM.gcm_encrypt`, with
  `Spec.AES256.aes_encrypt` as the block cipher; a third check gives
  Test Case 15 a corrupted tag byte to `Spec.GCM.gcm_decrypt` and gets
  `None`
- The expected bytes are literals of the file; its comment records
  where they were read (M40.79)
- Verified with the implementation of `FStar.Seq` exposed, like
  `Spec.AES256KAT`; in the gate since M40.79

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
# Each module runs under its own wall-clock bound and is reported
# [PASS], [FAIL] or [TIMEOUT]; the exit code is non-zero unless all pass.
./uv verify

# Run the fast messaging-MVP gate
./uv test

# Run the generated/reference equivalence coverage
./uv test core
```

Every module log (`_output/fstar-verify-<module>.log`) carries one
`Query-stats` line per goal, so a pass shows how many goals were proved
and how much of the rlimit the hardest one used (M40.76).

Three modules are verified with the implementation of `FStar.Seq`
exposed (`--expose_interfaces`, `FStar.Seq.Base.fst` on the command
line): the known-answer tests of `Spec.AES256KAT`, the block cipher
`Impl.AES256GCM.AES` and the GCM known-answer tests of `Spec.GCMKAT`
(M40.79).  F* keeps sequences abstract behind
`FStar.Seq.Base.fsti`; without the implementation the normalizer cannot
evaluate the specification and the known-answer test hangs (M40.75), and
the literal-index facts of the implementation's transform lemmas do not
reduce (M40.76).

Four implementation modules are verified and part of the gate
(`verifiedImplModules`): `Impl.AES256GCM.Sbox`, `Impl.AES256GCM.AES`,
`Impl.AES256GCM.CT` and `Impl.AES256GCM.GF128`.  Together they state
that the constant-time block cipher equals the specification of
`Spec.AES256` and that the masked GF(2^128) multiplier equals
`Spec.GaloisField.gf_mul`, at every input.  They are not extracted and
not linked; nothing in the runtime depends on them, and the runtime
AES-GCM path is unchanged.

The remaining T09 draft is `Impl.AES256GCM.SpecAux`.  It is committed
on `main` since M40.78 as an unverified draft, is not in
`verifiedImplModules`, and is not run by the gate.  `Spec.GCM` was in
the same state from M40.78 to M40.79 and is verified since.  Nothing of
T09 is extracted or linked; the runtime AES-GCM path is unchanged.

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

- **Field product orientation (M40.76)**: `Spec.AES256.gmul` recurses on
  its first argument, the multiplier.  The earlier definition recursed on
  the second argument, so `gmul 2uy b` with a symbolic [b] went through
  the general loop instead of a base case and the implementation's
  MixColumns proofs could not reduce it.  The values are unchanged (the
  four NIST known-answer tests, FIPS 197 Section 4.2, and the six AES
  multipliers against all 256 bytes in either argument position are
  checked in `Spec.AES256KAT`).

- **Step lemmas for the masked GF(2^128) loop (M40.77)**: the
  refinement of the masked multiplier is proved by induction on the loop
  index over three separate step lemmas (the mask is set exactly when
  the specification tests the bit; the masked XOR is the conditional
  XOR; the masked shift is the shift with its reduction).  With the step
  and the induction in one query the lemma did not finish in 2400 s (at
  fuel 8); with the split the module verifies in about 10 s.

- **Preconditions of a lemma statement (M40.79)**: F* checks the
  statement of a `val` on its own; the lemma calls of the proof body
  are not available there.  A statement that needs a fact about a
  function of the arguments (`gctr_cons` needs
  `all_blocks_bounded (split_blocks plaintext)`) gets it from a lemma
  with an `[SMTPat (split_blocks bs)]` pattern, which the solver can
  instantiate without a call.

- **Known-answer tests in their own module (M40.79)**: the GCM tests
  live in `Spec.GCMKAT.fst`, not in `Spec.GCM.fst`.  They need the
  implementation of `FStar.Seq` exposed, and a separate module keeps
  the specification itself in the default configuration.  The vectors
  are read from the primary document and their origin is written in
  the module; the unverified draft had mislabelled them.

- **HACL* compatibility**: The module naming (`Spec.*`), use of
  `FStar.Seq`, `FStar.UInt32`/`UInt64`, and the separation of spec
  from implementation follow HACL*/EverCrypt conventions.

- **Separation of GaloisField**: GF(2^128) operations are factored
  into `Spec.GaloisField` for reuse and to isolate the algebraic
  properties from the GCM protocol logic.

- **3-way requirement**: F* formal verification is a MANDATORY design
  requirement for every cryptographic primitive (see doc/TODO.txt).
