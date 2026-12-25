# UmbraVOX F* Formal Verification Specifications

Formal specifications of UmbraVOX cryptographic primitives written in
F* (https://fstar-lang.org). These specifications are handwritten formal
models of the intended standards targets. They are not generated from NIST or
RFC prose.

## Current Assurance Boundary

The current repository does **not** have a three-way, independent production
assurance stack.

What is true today:

- the active runtime crypto path is handwritten Haskell, except AES-256-GCM:
  since M40.87 that is the C KaRaMeL extracts from the verified Low* code
  below (`csrc/extracted/`)
- the F* suite is a handwritten formal model layer; the complete
  `./uv verify` runs are **not** green (the per-module state of the latest
  complete run is recorded under M40.75, that of the AES-256 modules
  under M40.76, that of the GF(2^128) modules under M40.77 and that of
  the GCM modules under M40.79 in
  `attic/doc/recovery/MVP-IMPLEMENTATION-STATUS.md`; a `[FAIL]`
  or `[TIMEOUT]` module is open work, never a pass)
- nine implementation modules of the portable AES-256-GCM
  (`Impl.AES256GCM.Sbox`, `.AES`, `.CT`, `.GF128`, `.SpecAux`, `.Buf`,
  `.Low`, `.GCM`, `.Api`) are verified by F* and are part of the gate;
  four are proved equal to their specification, `.SpecAux` and `.Buf` are
  proved against the functions of `Spec.GCM`, `.Low` states its key
  schedule and block cipher in terms of `Spec.AES256`, and `.GCM` states
  its counter increment, GHASH, counter mode, tag and top-level functions
  in terms of `Spec.GCM`.  Since M40.87 KaRaMeL extracts them
  (`scripts/fstar-extract.sh`) into `csrc/extracted/Impl_AES256GCM_Api.c`;
  the library builds that C and the runtime's AES-256-GCM FFI calls it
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
| AES-256 | FIPS 197 | Spec.AES256.fst; Impl.AES256GCM.{Sbox,AES,CT}.fst (extracted since M40.87) | AES.hs | extracted C, inside AES-GCM (M40.87) | 3 NIST | model + runtime evidence; implementation = specification proved in F* (M40.76) |
| GF(2^128) | SP 800-38D | Spec.GaloisField.fst; Impl.AES256GCM.GF128.fst (extracted since M40.87) | GCM.hs | extracted C, inside AES-GCM (M40.87) | none in F* | model component; implementation = specification proved in F* (M40.77) |
| AES-GCM | SP 800-38D | Spec.GCM.fst; Spec.GCMKAT.fst; Impl.AES256GCM.Buf.fst; Impl.AES256GCM.Low.fst; Impl.AES256GCM.GCM.fst; Impl.AES256GCM.Api.fst (extracted since M40.87) | GCM.hs | extracted C, the runtime path (M40.87) | 2 GCM spec (McGrew-Viega); 375 + 375 NIST CAVP on the extracted C | implementation verified in F* (M40.86), extracted and linked (M40.87) |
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
- Gate result (2026-12-19, lane B, dev VM): the module passes alone (`scripts/dev/fgate-many.sh
  Spec.SHA512`: 373 s, 201 queries, none failed) and in the complete `./uv verify` run (`[PASS]`).
  The 3600 s TIMEOUT of 2026-12-16 was the wildcard case of `initial_schedule_prefix_index` under
  `--split_queries always` (found with `--log_queries`: the one query Z3 4.13.3 never answered);
  that region now runs with `--split_queries no`. No statement or assumption changed.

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
- Verified, in the gate since M40.76; extracted since M40.87 (as a part
  of `Impl.AES256GCM.Api`)

### Impl.AES256GCM.CT.fst
- Branch-free primitives for the Low* AES-256-GCM: 8-bit and 64-bit masks
  (`mask8`, `mask64`), the conditional exclusive-or `cxor64`, each with a
  lemma giving its exact value (`and_mask8`, `and_mask64`, `and_mask64'`,
  `v_mask64`, `cxor64_eq`)
- Verified with the default flags (the module does not use `FStar.Seq`);
  in the gate since M40.76; used by `Impl.AES256GCM.GF128`; extracted
  since M40.87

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
- Verified, in the gate since M40.77; extracted since M40.87.  The GCM
  known-answer tests (`Spec.GCMKAT.fst`, M40.79) evaluate the
  specification, `Spec.GaloisField.gf_mul`; the extracted multiplier is
  exercised at runtime by every AES-256-GCM vector (each tag depends on
  it), see `Test.Crypto.Extracted.GCM`

### Impl.AES256GCM.SpecAux.fst
- Auxiliary lemmas about the pure GCM specification, for the Low*
  implementation that will process its inputs in segments (padded AAD,
  padded ciphertext, length block).  Nothing here changes `Spec.GCM`
- The content: GHASH over a concatenation (`ghash_loop_slice`,
  `ghash_append`, `ghash_three`); a loop-shaped GCTR, `gctr_from`,
  proved equal to `Spec.GCM.gctr` by induction (`gctr_from_concat`,
  `gctr_from_eq`); the two forms of `pad_to_16`; and the tag,
  encryption and decryption stated with a GHASH over the padded
  ciphertext from the state after the padded AAD, one multiplication
  for the length block, and the loop-shaped GCTR (`gcm_tag_split`,
  `gcm_encrypt_split`, `gcm_decrypt_split`)
- Proof discipline (M40.82): one fact per small lemma, composition
  lemmas whose hypotheses are those facts, and two induction hypotheses
  in the inductive proofs.  No query is split
- Depends on the counter increment `Spec.GCM.incr32` being hidden from
  the solver (see `Spec.GCM.fst` below): with its definition visible,
  every counter-mode goal of this file failed at every resource limit
  tried
- Flags in the module: `--z3rlimit 40 --fuel 2 --ifuel 1` from
  `slice_head_tail` on.  Verified by the real gate runner cold (dev VM,
  2026-12-12 07:31–07:35 UTC, M40.82): 71 queries, none failed, 41 s
  for the module, largest rlimit used 10.8 of 40, file SHA-256
  `67d80b8e…65163`, 542 lines; in the gate since M40.82.  It replaces
  the unverified draft that was on `main` from M40.78
- Lemmas only, nothing to extract; used by `Impl.AES256GCM.GCM` since
  M40.84 (the statement of `gctr_buf`)

### Impl.AES256GCM.Buf.fst
- The generic Low* buffer loops of the portable AES-256-GCM (T09), as
  used by the counter mode and GHASH: `copy_loop` (copy `n` bytes) and
  `xor_loop` (`dst[doff + k]` receives `src[soff + k]` XOR
  `ks[koff + k]` for `k < n`, the keystream buffer being 16 bytes)
- Each loop's postcondition is stated with the pure functions of
  `Spec.GCM`: the destination is `put` (the pure image of a write,
  defined in this module) of a slice of the source, or of
  `Spec.GCM.xor_bytes` of two slices.  The proof discipline is one
  unfolding per step: the recursion of `put` is the loop, byte by
  byte, so each loop lemma is `put_cons` and the induction hypothesis;
  the sequence facts come from `FStar.Seq.Properties`, and the two
  missing ones (`init_cons`, `slice_upd_snoc`) are proved pointwise.
  Offsets grow with the bounds-respecting `UInt32.add`/`UInt32.sub`,
  so no modular arithmetic is needed
- `xor_loop` reads the keystream buffer through `LowStar.Buffer.index`
  at `koff`, which grows with the loop index: no access depends on
  secret data.  This is a property of the code, not a machine-checked
  constant-time statement, and no C-level constant-time gate covers the
  extracted C either (`csrc/extracted/README.md`, known limitation 3)
- Flags in the module: `--z3rlimit 100 --fuel 2 --ifuel 1`.  Verified
  by the real gate runner cold (dev VM, 2026-12-12 05:13–05:14 UTC,
  M40.82): 22 queries, none failed, 56 s for the module, file SHA-256
  `3239df9f…613f81`, 333 lines; in the gate since M40.82; verified
  again in the run of 07:31–07:35 UTC with the counter increment of
  `Spec.GCM` hidden from the solver (22 queries, none failed, 58 s)
- Extracted since M40.87; used by `Impl.AES256GCM.GCM` since M40.84

### Impl.AES256GCM.Low.fst
- The buffer-level AES-256 of the portable AES-256-GCM (T09): the
  layer KaRaMeL extracts.  `expand_key_buf` writes the key schedule of
  `Spec.AES256.aes_expand_key` into a 60-word buffer; `encrypt_block_buf`
  encrypts one 16-byte block with the round keys read from that buffer
  and writes `Spec.AES256.cipher`; `aes256_encrypt_block` is the two in
  sequence, `Spec.AES256.aes_encrypt`
- Machine integers and buffers only in the code: every index, shift
  amount and selector is a `UInt32.t`, each bounds-respecting
  (`UInt32.add`, `UInt32.sub`, `UInt32.mul`, `UInt32.div`,
  `UInt32.rem`).  The unbounded indices of the pure modules appear in
  lemmas alone.  The meaning comes from `Impl.AES256GCM.AES` on the
  four-word state: the three machine-integer selectors (`word_sel`,
  `byte_at_u32`, `rcon32`) are each related to it by one small lemma
- Proof discipline, that of `Impl.AES256GCM.Buf` and
  `Impl.AES256GCM.SpecAux`: a loop's postcondition is
  `as_seq h1 b == image k (as_seq h0 b)` for a pure image built with
  `put` (bytes, from `Impl.AES256GCM.Buf`) or `putw` (words, defined
  here); the key schedule loop, which reads what earlier iterations
  wrote, carries the continuation invariant `expand_from`.  The
  composition points state their results on byte sequences
  (`load_state`, `cipher_buf`), so `encrypt_block_buf` is a chain of
  three equations: with the same result stated on the four-word state
  its query exhausted the resource limit and was discharged only by
  query splitting, in 243 s; now it takes a fraction of a second and no
  query is split
- Flags in the module: `--z3rlimit 100 --fuel 2 --ifuel 1`, with
  `--fuel 2 --ifuel 0` on the cipher's round loop and on
  `expand_build_prefix`, and `--fuel 0 --ifuel 0` on
  `encrypt_block_buf` and `aes256_encrypt_block`.  Verified by the
  real gate runner cold (dev VM, 2026-12-12 09:07–09:09 UTC, M40.83):
  59 queries, none failed, 205 s for the module, largest rlimit used
  18.3 of 100, file SHA-256 `bb3d52d0…6002e`, 557 lines; in the gate
  since M40.83
- Extracted since M40.87 (`scripts/fstar-extract.sh`): the runtime's
  AES-256-GCM is this code

### Impl.AES256GCM.GCM.fst
- The buffer-level AES-256-GCM of the portable AES-256-GCM (T09), above
  `Impl.AES256GCM.Low`, the second layer KaRaMeL is to extract; the
  module is complete since M40.86.  In the gate since M40.84: the
  counter increment (`incr32_buf`, equal to `Spec.GCM.incr32`), GHASH
  over a buffer with an explicit machine-integer length (`ghash_buf`
  and `ghash_pad`, equal to `Spec.GCM.ghash_loop` over the full blocks
  and over `Spec.GCM.pad_to_16`), the initial counter block
  (`make_j0_buf`, equal to `Spec.GCM.make_j0`) and counter mode over
  full blocks and a final partial block (`gctr_buf`, equal to
  `Impl.AES256GCM.SpecAux.gctr_from` under `Spec.AES256.cipher` applied
  to the key schedule buffer).  In the gate since M40.86: the hash
  subkey (`gcm_hash_subkey_buf`, equal to `Spec.GCM.gcm_hash_subkey`),
  the tag (`gcm_tag_buf`, equal to `Spec.GCM.gcm_tag`: GHASH over the
  associated data and the ciphertext, the length block, and the mask
  E_K(J0)), the constant-time tag comparison (`ct_eq_buf`, the
  specification's accumulator `Spec.GCM.constant_eq_go` over two
  blocks) and the top-level authenticated encryption and decryption
  (`aes256_gcm_encrypt` and `aes256_gcm_decrypt`, equal to
  `Spec.GCM.gcm_encrypt` and `Spec.GCM.gcm_decrypt` at every input;
  decryption states that the counter-mode step is always carried out
  and that the plaintext is zeroed when the tag is not the right one)
- Machine integers and buffers only in the code; the unbounded indices
  appear in lemmas alone.  Three rules carry the proofs.  (1) A
  definition hidden from the solver is restated verbatim and proved
  equal by normalization: `Spec.GCM.incr32` is hidden since M40.82, so
  `incr32_form` is its visible twin and `incr32_eq` is `assert_norm`.
  (2) The cipher is always the named function
  `Spec.AES256.cipher (as_seq h rk)`, never a lambda, so congruence is
  enough and no functional extensionality is used.  (3) A buffer's
  length is erased, so every loop is stated on
  `Seq.slice (as_seq h b) 0 len` with the length a `UInt32.t`
  argument, and the step lemmas bridge slice of slice with
  `FStar.Seq.Properties.slice_slice`
- One solver limit, met and worked around: at `--fuel 1 --ifuel 1` the
  solver does not evaluate the length of a four-element list literal,
  so `lemma_seq_of_list_index` rejects the index 2; `j0_tail_eq` is
  verified under `--fuel 9 --ifuel 3`, pushed and popped around that
  lemma alone
- Three more rules carry the tag and the top-level functions.  (4) A
  fact the solver does not look for is a lemma with an SMT pattern:
  `slice_len_bits` states that the first `n` bytes of a buffer, `n` a
  32-bit word, are short enough for the specification's 64-bit bit
  length, and its pattern fires whenever such a length appears.  (5)
  The equational step is a pure lemma over sequences
  (`tag_from_parts`: GHASH of the three parts, XORed with the mask,
  is `Spec.GCM.gcm_tag`), and the code on buffers only names it, with
  two `assert`s that give it its arguments.  (6) A buffer a call does
  not touch is carried across the call with `modifies_buffer_elim`,
  which needs the buffer disjoint from the set the call modifies, so
  every such pair is a precondition of the function, and the set
  named is the union of everything every call crossed modifies
- Second solver limit, met and worked around: Z3 does not settle the
  verification conditions of `gcm_tag_buf` and of the two top-level
  functions as one query (one was canceled at rlimit 200 after 440 s
  although its thirteen conjuncts each took 0.3 s), so
  `--split_queries always` is pushed around `gcm_tag_buf` and around
  the top-level section.  The last goal of the decryption is over the
  module's limit in the complete module (canceled at rlimit 200 after
  577 s on the first cold run); four `assert`s now name its steps, but
  the solver keeps them in that one query, so the top-level section is
  under `--z3rlimit 600` and the query passes at 279.2.  The heaviest
  queries pass near their limit: `aes256_gcm_decrypt` 858 s at rlimit 279.2, `gcm_s_buf` 463 s at rlimit 176.1, `aes256_gcm_encrypt` 330 s at rlimit 141.8, `aes256_gcm_decrypt` 337 s at rlimit 132.9 (`--z3rlimit 200`; the top-level section allows 600).
- Flags in the module: `--z3rlimit 200 --fuel 1 --ifuel 1`, with
  `--fuel 9 --ifuel 3` on `j0_tail_eq`, `--split_queries always` on
  `gcm_tag_buf` and `--split_queries always --z3rlimit 600` on the
  top-level section (the module's limit is 200).  Verified by the real
  gate runner cold twice.  M40.86 (dev VM, 2026-12-12 17:23-18:36 UTC;
  1642 lines, SHA-256 `08eccdb5…feada`): 510 queries, 510 succeeded,
  0 failed, 8 split, 3476.3 s for the module, largest rlimit used
  279.2 (200 for the module, 600 for its top-level section).
  M40.87, on the file as it is (dev VM, 2026-12-13 02:06-03:27 UTC, in
  a cold run of all nine implementation modules): 510 queries, 510
  succeeded, 0 failed, 8 split, 3723 s for the module, largest rlimit
  used 279.2; the slowest queries took 969 s at rlimit 279.2, 457 s at
  176.1, 417 s at 132.9, 358 s at 141.8 and 350 s at 126.7; file
  SHA-256 `85f77d68…cab23`, 1648 lines.  The file differs from the
  M40.86 one in three names only, changed for the extraction (M40.87):
  `load64_be`, `store64_be` and `store128_be` carry `_buf`, because
  the bare names are macros of KaRaMeL's `krml/lowstar_endianness.h`,
  which the extracted C includes; no proof step changed.  A cold run
  of the same day (00:39-01:59 UTC) in which other jobs shared the
  two-vCPU VM ended this module at the runner's one-hour default bound
  with 509 of 510 queries succeeded and none failed (`[TIMEOUT]`, not
  verified).  Since M40.87 the bound of this module is 7200 s
  (`UmbraVox.Tools.FStarVerify`, `moduleTimeouts`); an overrun is
  still reported and still counted as a failure.  The first part of the
  module alone was verified by the same runner at M40.84
  (10:21-10:43 UTC: 59 queries, none split, 428 s, largest rlimit
  used 46.3 of 200; 836 lines, `6dda20e4…c894b`); in the gate since
  M40.84

### Impl.AES256GCM.Api.fst
- The public surface of the implementation (M40.87): two functions,
  `aes256_gcm_encrypt` and `aes256_gcm_decrypt`, each the function of
  that name of `Impl.AES256GCM.GCM` applied to the wrapper's own
  arguments.  KaRaMeL extracts this module as the API of one bundle
  (`scripts/fstar-extract.sh`): `Impl.AES256GCM.GCM` and the modules
  below it are bundled into it under its name prefix
  (`Impl_AES256GCM_Api_`), and the proof-only helpers of the
  implementation modules are not extracted.  The header
  `Impl_AES256GCM_Api.h` declares these two wrappers only; the adapter
  (`csrc/extracted/aesgcm.c`) calls nothing else.  The bundled code is
  not all C `static`: the leaf helpers are, and the fourteen loop
  functions that `-ftail-calls` made from tail calls have external
  linkage under the prefix (visible as global symbols of the binary).
  A wrapper written as a plain alias would extract to a closure, so
  each one is written applied to its arguments.
- Each wrapper has the signature of its callee, copied verbatim.
  Finding (M40.87): with the types inferred, the solver did not prove
  the callee's preconditions at the call site.  Observed in the first
  cold run in which the complete `Impl.AES256GCM.GCM` was verified
  before this module (2026-12-13 03:27 UTC): `Error 19`, "unknown
  because (incomplete quantifiers)", the first of them `live h key`,
  after 6.7 s at rlimit 8.7 of 2000, at every fuel setting tried.
  Fix: the signatures are stated.  A later change to a callee's
  signature that is not copied here fails here.
- Verified by the real gate runner (dev VM, 2026-12-13
  03:34-03:35 UTC): 2 queries, 2 succeeded, 0 failed (6.1 s at
  rlimit 6.7 and 5.1 s at rlimit 5.7; the limit is 2000), 65 s for the
  module, file SHA-256 `d76701b9…08d27`, 229 lines.  The dependencies
  were loaded from the checked files that the cold run of
  02:06-03:27 UTC produced (F* checks their hashes against the
  sources).  A single cold run of all nine modules with this file as
  it is has not been made.
- In the gate since M40.87; the last of the nine implementation
  modules (`verifiedImplModules`).

### Extraction (M40.87)
- `scripts/fstar-extract.sh` extracts the bundle `Impl.AES256GCM.Api`
  with KaRaMeL (the vendored `contrib/karamel`, commit 4697965, built
  into the dev VM image) into `csrc/extracted/`:
  `Impl_AES256GCM_Api.c` and `.h`, the internal headers and
  `MANIFEST.txt` (the SHA-256 of every source and of the options), and
  copies the 22 krmllib files that C needs into `csrc/krml/`.  The
  options are `-bundle` and `-ftail-calls`, so that the thirteen
  `while` loops of the Low* code are loops in C and no extracted
  function calls itself.  The script verifies nothing: it runs F*
  `--lax`.  The proofs are the gate's.
- Two extractions of the same sources were byte-identical
  (2026-12-13).  After the signatures of `Impl.AES256GCM.Api.fst` were
  stated the generated C did not change; only `MANIFEST.txt` did, by
  that file's hash.
- `./uv check extracted-drift` fails when the committed C differs
  from a fresh extraction, and also on a changed source hash or tool.
- The runtime path is `UmbraVox.Crypto.Generated.FFI.GCM` to
  `csrc/extracted/aesgcm.c`, the hand-written adapter over the two
  extracted entry points.  The tests of that path are in
  `Test.Crypto.Extracted.GCM`; `scripts/check-isa-baseline.sh` checks
  the built objects (decision T09).
- Not covered by the proofs: the extraction and the C compiler;
  constant time of the C, which is by construction of the Low* code
  (a reviewed property: every branch is on a public value, the S-box
  is computed by inversion with branch-free squaring and masked
  selection, the tag comparison is `ct_eq_buf`) and not a theorem; and
  the 25 listed "not Low*" declarations of the implementation modules,
  whose `Prims.int` indices make krmllib's `int32` runtime part of the
  trusted computing base.  `csrc/extracted/README.md` lists the limits.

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
- The counter increment `incr32` is hidden from the SMT solver
  (`opaque_to_smt`, M40.82): its definition carries nonlinear
  arithmetic that made every counter-mode goal of a dependent module
  fail at every resource limit tried, and no proof outside the file
  needs it.  The file verifies with it hidden (129 queries, none
  failed), and the known-answer tests evaluate it with the normalizer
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

Nine implementation modules are verified and part of the gate
(`verifiedImplModules`): `Impl.AES256GCM.Sbox`, `Impl.AES256GCM.AES`,
`Impl.AES256GCM.CT`, `Impl.AES256GCM.GF128`, `Impl.AES256GCM.SpecAux`,
`Impl.AES256GCM.Buf`, `Impl.AES256GCM.Low`, `Impl.AES256GCM.GCM` and
`Impl.AES256GCM.Api` (M40.82, M40.83, M40.84, M40.86, M40.87).  The
first four state that the constant-time block cipher equals the
specification of `Spec.AES256` and that the masked GF(2^128) multiplier
equals `Spec.GaloisField.gf_mul`, at every input; the fifth proves the
lemmas about `Spec.GCM` that the buffer implementation needs; the sixth
states the postconditions of the buffer loops in terms of `Spec.GCM`;
the seventh is the buffer-level key schedule and block cipher, stated
in terms of `Spec.AES256`; the eighth is the buffer-level AES-256-GCM (counter
increment, GHASH, counter mode, the tag, the constant-time tag
comparison and the top-level authenticated encryption and
decryption), stated in terms of `Spec.GCM`; the ninth,
`Impl.AES256GCM.Api`, is the bundle's entry module, two wrappers that
delegate to `.GCM`, because KaRaMeL takes a module of its own as the API.
Since M40.87 they are extracted by `scripts/fstar-extract.sh` and linked:
the runtime's AES-256-GCM is the extracted C.

`Impl.AES256GCM.SpecAux` was an unverified draft on `main` from M40.78
to M40.82.  The buffer implementation of GCM is complete and verified
(`Impl.AES256GCM.GCM`, M40.84 and M40.86); its extraction and the FFI
switch are done (M40.87).  Still open, see `csrc/extracted/README.md`:
the performance work order (about 0.10 MB/s in the dev VM) and the
removal of the `Prims.int` loop indices (25 "not Low*" declarations,
which put the krmllib int32 runtime in the trusted computing base).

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
