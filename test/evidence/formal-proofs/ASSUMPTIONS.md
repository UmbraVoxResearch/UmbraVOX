<!-- SPDX-License-Identifier: Apache-2.0 -->

# F* Trust Boundary — Assumption Ledger

**Date:** 2026-12-23 (decision L22-11)
**assume val count:** 30 active. The `.fst` sources hold 30 `assume val`, all listed below; none is struck through. `check-assumption-ledger.sh` checks this by module and name.
**admit() count:** 0

L22-11 (2026-12-23): assumptions that were false, or that stated nothing (`Lemma True`), were removed with the
lemmas resting on them: CP-001, DR-001, DR-002, ED-010, SA-001, VR-001..003, EE-001..003, PQ-001, PQ-002, SS-001,
WF-001; EE-004 (double_negate) is now proved. Each place keeps a "NOT PROVED" comment. Ten entries formerly shown
as discharged through Coq are active again: the Coq theorem backs only part of the F* statement (see each row).
Ed25519 group statements carry on-curve preconditions.

---

## Inventory

| ID | F* File | Declaration | Category | Independent? | Depends On | Reason Still Assumed | External Evidence | Discharge Path | Status |
|----|---------|-------------|----------|--------------|------------|---------------------|-------------------|----------------|--------|
| ED-001 | Spec.Ed25519 | `prime_is_prime` | ALGEBRAIC_EXTERNAL | yes | none | Z3 cannot do trial division on 255-bit number | scripts/primality-certificate.hs (Miller-Rabin), CAS verification | Coq Pocklington certificate or vm_compute | EXTERNALLY_VERIFIED (arithmetic evidence) |
| ED-002 | Spec.Ed25519 | `group_order_lemma` | ALGEBRAIC_EXTERNAL | yes | none | [L]B = O (as a group-theoretic fact, i.e. `proj_eq` to the identity; the Coq axioms were restated 2026-12-23 from Leibniz equality of unnormalised coordinates, which was very likely false) requires ~2^252 scalar mult steps; computationally infeasible in any proof assistant; verified externally by SageMath and Magma; RFC 8032 §5.2 published fact | Published Ed25519 spec (Bernstein et al. 2012); SageMath E.order()==l; Magma; RFC 8032 §5.2 | Computationally infeasible in any prover | EXTERNALLY_VERIFIED |
| ED-003 | Spec.Ed25519 | `point_add_assoc` | ALGEBRAIC_EXTERNAL | no | see text | Coq backs only part of it | te_assoc_x_cross/te_assoc_y_cross (Ed25519AssocUniversal.v): for three on-curve AFFINE points, the cross-multiplied x and y identities. Not stated: HWCD extended point_add, encode_point, nonzero denominators. | Prove the F* statement | PARTIALLY_PROVED |
| ED-004 | Spec.Ed25519 | `scalar_mult_add` | DERIVED_FROM_ALGEBRA | no | see text | Coq backs only part of it | scalar_mult_add_univ (Ed25519ScalarMultAddUniversal.v): proj_eq, for on-curve P, under Section hypotheses (on-curve closure, associativity, left congruence, transitivity, Z invertible) that are hypotheses, not theorems there. | Prove the F* statement | PARTIALLY_PROVED |
| ED-005 | Spec.Ed25519 | `scalar_mult_compose` | DERIVED_FROM_ALGEBRA | no | see text | Coq backs only part of it | X25519DH.v takes [m]([n]P) = [m*n]P as a Section HYPOTHESIS; only small concrete instances are computed. No universal proof. | Prove the F* statement | PARTIALLY_PROVED |
| ED-006 | Spec.Ed25519 | `scalar_mod_L_equiv` | DERIVED_FROM_ALGEBRA | no | see text | Coq backs only part of it | scalar_mod_L_equiv_univ: proj_eq for the basepoint only, under the hypotheses of ED-004 and the Axiom group_order_axiom (`proj_eq` form since L22-11; the Leibniz form was very likely false and is replaced; the induction `esm_qL_is_O` was reproved with left congruence and commutativity, to be confirmed by the Coq build). | Prove the F* statement | PARTIALLY_PROVED |
| ED-007 | Spec.Ed25519 | `point_add_congruence_right` | ALGEBRAIC_EXTERNAL | no | see text | Coq backs only part of it | point_add_congruence_right (Ed25519CongruenceUniversal.v): cross-multiplied X and Y identities for projectively equal inputs with Z <> 0 and consistent T. Not stated: equality of encodings, Z3 <> 0. | Prove the F* statement | PARTIALLY_PROVED |
| ~~ED-008~~ | ~~Spec.Ed25519~~ | ~~`sign_then_verify`~~ | ~~DERIVED_FROM_ALGEBRA~~ | -- | -- | **PROVED** (v0.1.8) via 4 narrow algebraic assumptions: point_add/double_preserves_on_curve_ext, scalar_mult_preserves_on_curve_ext, scalar_mult_congruence. | -- | -- | **DISCHARGED** |
| ED-008a | Spec.Ed25519 | `scalar_mult_congruence` | DERIVED_FROM_ALGEBRA | no | ED-003 | Projective equivalence preserved by scalar_mult. Ed25519ScalarMultCongruence.v now has `scalar_mult_congruence_concrete` (Section WithHypotheses, induction on n, using H_cong_right + point_add_comm_universal) + vm_compute evidence for k∈{1..5}. Residual: H_wf hypothesis (fmul_invertible on EP_Z of intermediate points) not yet separately proved. | Standard projective geometry | Prove Z-coord invertibility (ext_wf preservation) for ext_point_add | PARTIALLY_PROVED |
| ED-008b | Spec.Ed25519 | `point_add_preserves_on_curve_ext` | ALGEBRAIC_EXTERNAL | no | see text | Coq backs only part of it | te_add_closure_cross (Ed25519GroupUniversal.v): cross-multiplied affine closure. Not stated: the extended-coordinate point_add of the F* module. | Prove the F* statement | PARTIALLY_PROVED |
| ED-008c | Spec.Ed25519 | `point_double_preserves_on_curve_ext` | ALGEBRAIC_EXTERNAL | no | see text | Coq backs only part of it | te_double_on_curve/te_double_wf (Ed25519GroupUniversal.v) over the Coq model of doubling; the link to the F* point_double is by reading. | Prove the F* statement | PARTIALLY_PROVED |
| ED-008d | Spec.Ed25519 | `scalar_mult_preserves_on_curve_ext` | DERIVED_FROM_ALGEBRA | no | see text | Coq backs only part of it | scalar_mult_preserves_on_curve_ext (Ed25519ScalarMultPreserves.v): under the hypothesis add_preserves_on_curve_ext. | Prove the F* statement | PARTIALLY_PROVED |
| ~~ED-009~~ | ~~Spec.Ed25519~~ | ~~`encode_decode_round_trip`~~ | ~~ALGEBRAIC_EXTERNAL~~ | -- | -- | **PROVED** (2026-05-17) by decomposition into 5 lemmas: encode_y_canonical, decode_y_inverse, sign_bit_consistency, on_curve_implies_quadratic_residue (all proved), plus sqrt_ratio_correct (narrow field-arithmetic assumption, see ED-009a). | -- | -- | **DISCHARGED** |
| ED-009a | Spec.Ed25519 | `sqrt_ratio_correct` | FIELD_ARITHMETIC | yes | ED-001 (prime) | Narrow: recover_x produces x with v*x^2 = u when u/v is a QR. Requires 2^252 exponentiation (Tonelli-Shanks for p = 5 mod 8). | Coq Ed25519Curve.v vm_compute, Python cryptography library, nacl/libsodium | Coq vm_compute or specialized certificate | BLOCKED_BY_TOOLING |
| X2-001 | Spec.X25519 | `prime_is_prime` | ALGEBRAIC_EXTERNAL | yes | none | Primality of 2^255-19 (same as ED-001). Z3 cannot trial-divide a 255-bit number. | CAS verification, Coq Pocklington certificate | Coq or CAS | EXTERNALLY_VERIFIED |
| ~~X2-001~~ | ~~Spec.X25519~~ | ~~`fmul_inverse`~~ | ~~DERIVED_FROM_ALGEBRA~~ | — | — | **PROVED** in v0.1.3 via Fermat's little theorem (ported from Ed25519 proof). Replaced by X2-001 prime_is_prime root. | — | — | **DISCHARGED** |
| ~~X2-002~~ | ~~Spec.X25519~~ | ~~`decode_encode_round_trip`~~ | ~~ALGEBRAIC_EXTERNAL~~ | — | — | **PROVED** via byte-level induction on 32-byte sequence. | — | — | **DISCHARGED** |
| ~~X2-003~~ | ~~Spec.X25519~~ | ~~`scalar_mult_zero`~~ | ~~DERIVED_FROM_ALGEBRA~~ | — | — | **PROVED** via z_2=0 invariant: all bits of k=0 are zero, so no swap occurs and ladder_step preserves z_2=0; finv 0 = 0, so result is fmul x_2 0 = 0. | — | — | **DISCHARGED** |
| ~~X2-004~~ | ~~Spec.X25519~~ | ~~`scalar_mult_one`~~ | ~~DERIVED_FROM_ALGEBRA~~ | — | — | **PROVED** (v0.1.8) via Montgomery ladder analysis for k=1: bits 254..1 zero, x_2=1/z_2=0 invariant, ratio_preservation lemma, final swap at bit 0. 12 helper lemmas. | — | — | **DISCHARGED** |
| X2-005 | Spec.X25519 | `dh_commutativity` | DERIVED_FROM_ALGEBRA | no | see text | Coq backs only part of it | X25519DH.v Section MontgomeryGroup: commutativity of an ABSTRACT scalar multiplication that is assumed to compose. Not the ladder of Spec.X25519, no clamping or encoding. | Prove the F* statement | PARTIALLY_PROVED |
| X2-006 | Spec.X25519 | `dh_commutativity_general` | DERIVED_FROM_ALGEBRA | no | see text | Coq backs only part of it | As X2-005. | Prove the F* statement | PARTIALLY_PROVED |
| ~~X2-007~~ | ~~Spec.X25519~~ | ~~`x25519_zero_u`~~ | ~~DERIVED_FROM_ALGEBRA~~ | — | — | **PROVED** via Montgomery ladder invariant: when u=0, after the first step x_3=0, z_2=0, z_3=0; this invariant is preserved by induction; final projection yields fmul xr (finv 0) = 0. | — | — | **DISCHARGED** |
| SR-001 | Spec.SHA256.Refinement | `bs_of_seq` | CROSS_TOOLCHAIN_BOUNDARY | yes | none | Models Haskell ByteString at F*/GHC boundary; no shared extraction | Semantic model definition | Cannot be proved without shared extraction | CROSS_TOOLCHAIN_BOUNDARY |
| SR-002 | Spec.SHA256.Refinement | `seq_of_bs` | CROSS_TOOLCHAIN_BOUNDARY | yes | none | Inverse of bs_of_seq; models ByteString→Seq | Semantic model definition | Cannot be proved without shared extraction | CROSS_TOOLCHAIN_BOUNDARY |
| SR-003 | Spec.SHA256.Refinement | `bs_seq_roundtrip` | CROSS_TOOLCHAIN_BOUNDARY | yes | none | seq_of_bs(bs_of_seq(s)) = s; abstract boundary model | Semantic model definition | Cannot be proved without shared extraction | CROSS_TOOLCHAIN_BOUNDARY |
| SR-004 | Spec.SHA256.Refinement | `seq_of_bs_length_bound` | CROSS_TOOLCHAIN_BOUNDARY | yes | none | Physical memory constraint on ByteString length | Runtime invariant | Cannot be proved in F* | CROSS_TOOLCHAIN_BOUNDARY |
| SR-005 | Spec.SHA256.Refinement | `haskell_sha256` | CROSS_TOOLCHAIN_BOUNDARY | yes | none | Uninterpreted Haskell SHA-256 at F* boundary | NIST FIPS 180-4 KAT; Haskell tests | Cannot be proved without shared extraction | CROSS_TOOLCHAIN_BOUNDARY |
| SR-006 | Spec.SHA256.Refinement | `sha256_refinement_axiom` | REFINEMENT_BOUNDARY | no | SR-001..005 | Haskell SHA-256 agrees with F* spec for all inputs | Haskell differential tests; NIST KAT | Definitional (states the refinement claim) | REFINEMENT_BOUNDARY |
| MK-001 | Spec.MLKEM768 | `shake128` | SPEC_DEPENDENCY | yes | none | SHAKE-128 (FIPS 202) as an abstract function of its output length; the XOF of SampleNTT. Not connected to Spec.Keccak.SHA3 in F* | Spec.Keccak.SHA3; FIPS 202 KATs of the Haskell and C Keccak | Instantiate with Spec.Keccak.SHA3 (shake128) | OPEN |
| MK-002 | Spec.MLKEM768 | `shake256` | SPEC_DEPENDENCY | yes | none | SHAKE-256 (FIPS 202), the PRF and J of FIPS 203. Not connected to Spec.Keccak.SHA3 in F* | Spec.Keccak.SHA3; FIPS 202 KATs | Instantiate with Spec.Keccak.SHA3 (shake256) | OPEN |
| MK-003 | Spec.MLKEM768 | `sha3_256` | SPEC_DEPENDENCY | yes | none | SHA3-256 (FIPS 202), the H function of FIPS 203 (the source comment calls it G: the names are swapped in the comment, FIPS 203 §4.1 has G = SHA3-512, H = SHA3-256) | Spec.Keccak.SHA3; FIPS 202 KATs | Instantiate with Spec.Keccak.SHA3 (sha3_256) | OPEN |
| MK-004 | Spec.MLKEM768 | `sha3_512` | SPEC_DEPENDENCY | yes | none | SHA3-512 (FIPS 202), the G function of FIPS 203 (the source comment calls it H, see MK-003) | Spec.Keccak.SHA3; FIPS 202 KATs | Instantiate with Spec.Keccak.SHA3 (sha3_512) | OPEN |
| MK-005 | Spec.MLKEM768 | `byte_encode` | UNSPECIFIED | yes | none | ByteEncode_d (FIPS 203 Algorithm 5) is not defined in F*: the encapsulation-key check of FIPS 203 §7.2 (decision D3) and every encoding rest on it | Wycheproof ML-KEM-768 corpus (encaps, decaps, keygen) against the Haskell and C | Define FIPS 203 Algorithm 5 in F* | OPEN |
| MK-006 | Spec.MLKEM768 | `byte_decode` | UNSPECIFIED | yes | none | ByteDecode_d (FIPS 203 Algorithm 6) is not defined in F* | As MK-005 | Define FIPS 203 Algorithm 6 in F* | OPEN |
| MK-007 | Spec.MLKEM768 | `mlkem_keygen` | UNSPECIFIED | yes | MK-001..006 | ML-KEM.KeyGen_internal (FIPS 203 Algorithm 16) is abstract: K-PKE.KeyGen is specified, the ML-KEM layer is not | Wycheproof ML-KEM-768 keygen vectors | Define from kpke_keygen, H and the z seed | OPEN |
| MK-008 | Spec.MLKEM768 | `mlkem_encaps` | UNSPECIFIED | yes | MK-001..006 | ML-KEM.Encaps_internal (FIPS 203 Algorithm 17) is abstract | Wycheproof ML-KEM-768 encaps vectors (233 required answers in `vectors-mlkem-kat`) | Define from K-PKE.Encrypt, G and H | OPEN |
| MK-009 | Spec.MLKEM768 | `mlkem_decaps` | UNSPECIFIED | yes | MK-001..006 | ML-KEM.Decaps_internal (FIPS 203 Algorithm 18) with implicit rejection is abstract | Wycheproof ML-KEM-768 decaps vectors | Define from K-PKE.Decrypt, re-encryption and J | OPEN |

---

## Summary by Category

| Category | Count | Items |
|----------|-------|-------|
| ALGEBRAIC_EXTERNAL | 7 | ED-001, ED-002, ED-003, ED-007, ED-008b, ED-008c, X2-001 |
| DERIVED_FROM_ALGEBRA | 7 | ED-004, ED-005, ED-006, ED-008a, ED-008d, X2-005, X2-006 |
| FIELD_ARITHMETIC | 1 | ED-009a |
| CROSS_TOOLCHAIN_BOUNDARY | 5 | SR-001..005 |
| REFINEMENT_BOUNDARY | 1 | SR-006 |
| SPEC_DEPENDENCY | 4 | MK-001..MK-004 |
| UNSPECIFIED | 5 | MK-005..MK-009 |
| **Total (active)** | **30** | |

No computational hardness claim is written as an F* assumption: unforgeability, collision resistance,
uniqueness, unlinkability and IND-CCA2 are not statements of these modules.

---

## Upstream assumptions (third-party runtime C; decisions T10, T13)

Not `assume val`s in our F* sources: what the shipped executables rely on
without our own proof, because the runtime code of a primitive is third-party
C (owner decisions D06-C/T10 and T13, 2026-12-15, `doc/recovery/OWNER-DECISIONS.md`).
HACL*'s proofs (functional correctness against HACL*'s own specifications,
memory safety, secret independence) are taken as upstream claims for the MVP
and are not re-run here (T10 (b)); re-verifying them in the dev VM is M36E.BF.12
(T10 (a)), and each entry closes when our own extraction replaces that code
(M36E.BF.1–7, BF.15). The evidence that the code is the upstream code is the
vendor check of `./uv check provenance` (`csrc/hacl` = HACL* 504c298 plus the
documented changes; `csrc/mlkem-native/mlkem` = mlkem-native d2cae2be
unmodified). That HACL*'s specification means FIPS/RFC is upstream's claim too;
the oracles that test it on our runtime path are M36E.4 (in place for every row: `oracle-symmetric`, `oracle-x25519`, `oracle-ed25519`, `oracle-mlkem-pqclean`; tests, not proofs). `./uv check provenance`
fails when a primitive whose runtime code is HACL* or mlkem-native has no entry
here. IDs `T10.n`/`T13.n` deliberately do not match the `assume val` table's
`XX-nnn` format.

| ID | Primitive | Runtime C | Upstream claim relied on | Evidence here | Closes with | Status |
|----|-----------|-----------|--------------------------|---------------|-------------|--------|
| T10.1 | sha512 | `csrc/hacl/Hacl_Hash_SHA2.c` | HACL* F*: functional correctness, memory safety, secret independence | vendor check; SHA-512 vectors; runtime = Monocypher = PQClean = reference (`oracle-symmetric`, M36E.4) | M36E.BF.1 | RECORDED per owner decision T10 (2026-12-15); entry review open |
| T10.2 | chacha20 | `csrc/hacl/Hacl_Chacha20.c` (portable only; the Vec128/Vec256 units were removed by M36E.3) | as T10.1 | vendor check; RFC 8439 vectors; runtime = Monocypher = reference (`oracle-symmetric`, M36E.4) | M36E.BF.2 | RECORDED per owner decision T10 (2026-12-15); entry review open |
| T10.3 | poly1305 | `csrc/hacl/Hacl_MAC_Poly1305.c` (portable only; the Simd units were removed by M36E.3) | as T10.1 | vendor check; RFC 8439 vectors; runtime = Monocypher = reference (`oracle-symmetric`, M36E.4) | M36E.BF.3 | RECORDED per owner decision T10 (2026-12-15); entry review open |
| T10.4 | chacha20poly1305 | `csrc/hacl/Hacl_AEAD_Chacha20Poly1305.c` (called directly by the bridge since M36E.3; no EverCrypt dispatch) | as T10.1 | vendor check; RFC 8439 / local Wycheproof-format vectors; runtime = Monocypher, cross-opening and tamper rejection (`oracle-symmetric`, M36E.4) | M36E.BF.4 | RECORDED per owner decision T10 (2026-12-15); entry review open |
| T10.5 | keccak | `csrc/hacl/Hacl_Hash_SHA3.c` (also FIPS 202 of ML-KEM-768, T13) | as T10.1 | vendor check; FIPS 202 vectors; runtime = PQClean fips202 = reference (`oracle-symmetric`, M36E.4) | M36E.BF.5 | RECORDED per owner decision T10 (2026-12-15); entry review open |
| T10.6 | hmac | `csrc/hacl/Hacl_HMAC.c` (with HACL*'s SHA-2) | as T10.1 | vendor check; RFC 4231 vectors; runtime = Monocypher (SHA-512) / RFC 2104 over PQClean SHA-256 = reference (`oracle-symmetric`, M36E.4) | M36E.BF.6 | RECORDED per owner decision T10 (2026-12-15); entry review open |
| T10.7 | hkdf | `csrc/hacl/Hacl_HKDF.c` | as T10.1 | vendor check; RFC 5869 vectors; runtime = Monocypher (SHA-512) / RFC 5869 over PQClean SHA-256 = reference (`oracle-symmetric`, M36E.4) | M36E.BF.7 | RECORDED per owner decision T10 (2026-12-15); entry review open |
| T10.8 | x25519 | `csrc/hacl/Hacl_Curve25519_51.c` (runtime since M36E.2; before it a ladder over the csrc/fiat field code of that time, of unverified origin and not fiat-crypto output; that file was replaced by genuine fiat-crypto in M36E.2a and serves the ladder oracle only) | as T10.1 | vendor check; RFC 7748 5.2/6.1 vectors and the 1000-iteration value; runtime = Monocypher = the former ladder = Haskell reference (`oracle-x25519`) | M36E.BF.8 | RECORDED per owner decision T10 (2026-12-15); entry review open |
| T10.9 | ed25519 | `csrc/hacl/Hacl_Ed25519.c` (runtime since M36E.1, behind `csrc/hacl/bridge_ed25519.c`, which adds the small-order refusal; the variable-time Haskell reference before it) | as T10.1 | vendor check; RFC 8032 7.1 vectors; runtime = Monocypher = Haskell reference on keys, signatures and verdicts (`oracle-ed25519`) | M36E.BF.9 | RECORDED per owner decision T10 (2026-12-15); entry review open |
| T13.1 | mlkem768 | `csrc/mlkem-native/mlkem/src/*.c` | mlkem-native CBMC: memory safety and type safety; **functional correctness is not proved upstream or here** (a weaker category than T10, stated as such) | vendor check; Wycheproof on the runtime binding (`vectors-mlkem-kat`); NIST ACVP ML-KEM-768 (80 vectors, `vectors-mlkem-acvp`); runtime = PQClean = Haskell reference (`oracle-mlkem-pqclean`) | M36E.BF.15 | RECORDED per owner decision T13 (2026-12-15); entry review open; test run pending (M36E.8) |

## In-body `assume` (not `assume val`)

An `assume (...)` inside a `let` proves its lemma by assumption. Each one
carries an `AUDIT NOTE:` naming its entry here, which
`check-proof-hygiene.sh` requires.

None at present (`check-proof-hygiene.sh` step 3 fails on any in-body `assume (` without an
`AUDIT NOTE:` naming a ledger entry).

Removed under L22-11: MK-B1 (`ntt_roundtrip`) and MK-B2 (`mlkem_correctness`).
**MK-B1 correction (found 2026-12-23 by computation):** the lemma was false three ways: without
a `< mlkem_q` bound (`inv_ntt` reduces, so f[0] = q is a counterexample), and, even with the bound,
because `inv_groups` used `zeta_of (k - 1)` where FIPS 203 Algorithm 10 uses `zeta_of k` (254 of
256 unit vectors failed in a Python port). `inv_groups` is corrected to `zeta_of k`; the round trip
is then computed true on all 256 unit vectors and 50 random reduced polynomials, and `ntt` agrees with
the CRT definition (f mod X^2 - 17^(2 BitRev7(i)+1)), `basemul` composed with `ntt`/`inv_ntt` equals
schoolbook multiplication mod X^256+1 on 10 random pairs. Computed, not proved; the proof of the round
trip is post-MVP. Neither the runtime code nor the Haskell reference was affected.
MK-B2: not true of ML-KEM-768 (decryption failure about 2^-164, a property of FIPS 203 cited, not proved).

## Coq axioms and parameters

The Coq gates fail on an `Axiom` or `Parameter` outside a comment that is
not listed here (`check-assumption-ledger.sh`, check 4). Format: file,
name, kind, justification.

| Coq file | Name | Kind | Justification |
|----------|------|------|---------------|
| Ed25519Prime.v | `pocklington_criterion` | Axiom | Pocklington's theorem (1914), a published theorem; not proved in this tree (coq-bignums blocker, see the file) |
| Ed25519Prime.v | `q0_prime` | Axiom | Primality of the largest factor of p − 1; the primality certificate (`scripts/primality-certificate.hs`, checked by `check-external-evidence.sh`) is the external evidence |
| Ed25519ScalarMult.v | `group_order_lemma` | Axiom | `proj_eq ([L]B) O`, ED-002 (restated from Leibniz equality in L22-11; EXTERNALLY_VERIFIED: SageMath, Magma, RFC 8032 §5.2) |
| Ed25519ScalarMultAddUniversal.v | `group_order_axiom` | Axiom | The same `proj_eq` fact as `group_order_lemma` for `ext_scalar_mult` |
| StructuralProofs.v | `ByteString` | Parameter | Abstract model of the Haskell ByteString (SR-001) |
| StructuralProofs.v | `seq_of_bs` | Parameter | SR-002 |
| StructuralProofs.v | `bs_of_seq` | Parameter | SR-001 |
| StructuralProofs.v | `bs_seq_roundtrip` | Axiom | SR-003 |
| StructuralProofs.v | `seq_of_bs_length_bound` | Axiom | SR-004 |
