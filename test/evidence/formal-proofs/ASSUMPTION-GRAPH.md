# Assumption Dependency Graph

Rewritten 2026-12-23 from `ASSUMPTIONS.md` (30 active `assume val`, decision L22-11).  The ledger is
authoritative: this document only groups its entries.  The complete `./uv verify` passed 2026-12-24 on
commit 45542030 (56 of 56 modules) with these assumptions.  `Spec.VRF` holds none and is a structural model,
not the product's VRF.

## Clusters

1. Primality of 2^255 - 19: ED-001 and X2-001 (one fact, two declarations); ED-009a depends on ED-001.
2. Ed25519 group law: ED-002 (group order), ED-003, ED-007, ED-008b, ED-008c -> ED-004, ED-005, ED-006,
   ED-008a, ED-008d. Coq backs parts of these, not the F* statements.
3. X25519 commutativity: X2-005, X2-006.
4. SHA-256 refinement boundary (Haskell reference, not the runtime): SR-001..005 -> SR-006.
5. ML-KEM-768 specification gaps: MK-001..006 used by MK-007..009.

## Full index (from ASSUMPTIONS.md)

| ID | Module | Declaration | Category | Independent? | Depends on | Status |
|---|---|---|---|---|---|---|
| ED-001 | Spec.Ed25519 | `prime_is_prime` | ALGEBRAIC_EXTERNAL | yes | none | EXTERNALLY_VERIFIED (arithmetic evidence) |
| ED-002 | Spec.Ed25519 | `group_order_lemma` | ALGEBRAIC_EXTERNAL | yes | none | EXTERNALLY_VERIFIED |
| ED-003 | Spec.Ed25519 | `point_add_assoc` | ALGEBRAIC_EXTERNAL | no | see text | PARTIALLY_PROVED |
| ED-004 | Spec.Ed25519 | `scalar_mult_add` | DERIVED_FROM_ALGEBRA | no | see text | PARTIALLY_PROVED |
| ED-005 | Spec.Ed25519 | `scalar_mult_compose` | DERIVED_FROM_ALGEBRA | no | see text | PARTIALLY_PROVED |
| ED-006 | Spec.Ed25519 | `scalar_mod_L_equiv` | DERIVED_FROM_ALGEBRA | no | see text | PARTIALLY_PROVED |
| ED-007 | Spec.Ed25519 | `point_add_congruence_right` | ALGEBRAIC_EXTERNAL | no | see text | PARTIALLY_PROVED |
| ED-008a | Spec.Ed25519 | `scalar_mult_congruence` | DERIVED_FROM_ALGEBRA | no | ED-003 | PARTIALLY_PROVED |
| ED-008b | Spec.Ed25519 | `point_add_preserves_on_curve_ext` | ALGEBRAIC_EXTERNAL | no | see text | PARTIALLY_PROVED |
| ED-008c | Spec.Ed25519 | `point_double_preserves_on_curve_ext` | ALGEBRAIC_EXTERNAL | no | see text | PARTIALLY_PROVED |
| ED-008d | Spec.Ed25519 | `scalar_mult_preserves_on_curve_ext` | DERIVED_FROM_ALGEBRA | no | see text | PARTIALLY_PROVED |
| ED-009a | Spec.Ed25519 | `sqrt_ratio_correct` | FIELD_ARITHMETIC | yes | ED-001 (prime) | BLOCKED_BY_TOOLING |
| X2-001 | Spec.X25519 | `prime_is_prime` | ALGEBRAIC_EXTERNAL | yes | none | EXTERNALLY_VERIFIED |
| X2-005 | Spec.X25519 | `dh_commutativity` | DERIVED_FROM_ALGEBRA | no | see text | PARTIALLY_PROVED |
| X2-006 | Spec.X25519 | `dh_commutativity_general` | DERIVED_FROM_ALGEBRA | no | see text | PARTIALLY_PROVED |
| SR-001 | Spec.SHA256.Refinement | `bs_of_seq` | CROSS_TOOLCHAIN_BOUNDARY | yes | none | CROSS_TOOLCHAIN_BOUNDARY |
| SR-002 | Spec.SHA256.Refinement | `seq_of_bs` | CROSS_TOOLCHAIN_BOUNDARY | yes | none | CROSS_TOOLCHAIN_BOUNDARY |
| SR-003 | Spec.SHA256.Refinement | `bs_seq_roundtrip` | CROSS_TOOLCHAIN_BOUNDARY | yes | none | CROSS_TOOLCHAIN_BOUNDARY |
| SR-004 | Spec.SHA256.Refinement | `seq_of_bs_length_bound` | CROSS_TOOLCHAIN_BOUNDARY | yes | none | CROSS_TOOLCHAIN_BOUNDARY |
| SR-005 | Spec.SHA256.Refinement | `haskell_sha256` | CROSS_TOOLCHAIN_BOUNDARY | yes | none | CROSS_TOOLCHAIN_BOUNDARY |
| SR-006 | Spec.SHA256.Refinement | `sha256_refinement_axiom` | REFINEMENT_BOUNDARY | no | SR-001..005 | REFINEMENT_BOUNDARY |
| MK-001 | Spec.MLKEM768 | `shake128` | SPEC_DEPENDENCY | yes | none | OPEN |
| MK-002 | Spec.MLKEM768 | `shake256` | SPEC_DEPENDENCY | yes | none | OPEN |
| MK-003 | Spec.MLKEM768 | `sha3_256` | SPEC_DEPENDENCY | yes | none | OPEN |
| MK-004 | Spec.MLKEM768 | `sha3_512` | SPEC_DEPENDENCY | yes | none | OPEN |
| MK-005 | Spec.MLKEM768 | `byte_encode` | UNSPECIFIED | yes | none | OPEN |
| MK-006 | Spec.MLKEM768 | `byte_decode` | UNSPECIFIED | yes | none | OPEN |
| MK-007 | Spec.MLKEM768 | `mlkem_keygen` | UNSPECIFIED | yes | MK-001..006 | OPEN |
| MK-008 | Spec.MLKEM768 | `mlkem_encaps` | UNSPECIFIED | yes | MK-001..006 | OPEN |
| MK-009 | Spec.MLKEM768 | `mlkem_decaps` | UNSPECIFIED | yes | MK-001..006 | OPEN |
