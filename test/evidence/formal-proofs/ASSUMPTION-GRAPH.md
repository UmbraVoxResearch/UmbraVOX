# Assumption Dependency Graph

Rewritten 2026-12-15 from `ASSUMPTIONS.md` (34 active `assume val`; the
earlier version covered 30 and predated MK-001..MK-009).  The ledger is
authoritative: this document only groups its entries by the "Depends On"
and "Independent?" columns.  Twelve further declarations stay in the F\*
sources with a Coq proof behind them (struck through in the ledger); they
are not trust roots of F\*, but the Coq-to-F\* correspondence is by
reading, not mechanised.

## Clusters

### 1. Cryptographic hardness (11, each an independent root)

CP-001 (Poly1305 UF-CMA), DR-001 and DR-002 (HMAC PRF / collision
resistance in the ratchet), ED-010 (SHA-512 collisions + discrete log),
SA-001 (stealth-address unlinkability), VR-002 and VR-003 (VRF uniqueness
and collision resistance), PQ-001 (IND-CCA2 of the hybrid), PQ-002 (ML-KEM
implicit rejection), SS-001 and WF-001 (HMAC integrity / unforgeability).
Unprovable without an adversary model; no discharge path.

### 2. Primality of 2^255 - 19 (one fact, two declarations)

ED-001 (`Spec.Ed25519`) and X2-001 (`Spec.X25519`), both
EXTERNALLY_VERIFIED by computation (Pocklington conditions in Coq,
`scripts/primality-certificate.hs`).  ED-009a depends on ED-001.

### 3. Ed25519 curve algebra (6)

```
ED-001 (prime) ──> ED-009a sqrt_ratio_correct      FIELD_ARITHMETIC, BLOCKED_BY_TOOLING
ED-003 (discharged in Coq) ──> ED-008a scalar_mult_congruence   PARTIALLY_PROVED (not independent)
ED-002 group_order_lemma                            root, EXTERNALLY_VERIFIED
EE-001 cofactor_clearing                            root, BLOCKED_BY_TOOLING
EE-003 identity_neutral_add                         root, BLOCKED_BY_STUB
EE-004 double_negate                                root, BLOCKED_BY_TOOLING
```

### 4. SHA-256 refinement boundary (6)

```
SR-001 bs_of_seq ─┐
SR-002 seq_of_bs ─┤
SR-003 bs_seq_roundtrip ─┼──> SR-006 sha256_refinement_axiom   REFINEMENT_BOUNDARY (not independent)
SR-004 seq_of_bs_length_bound ─┤
SR-005 haskell_sha256 ─┘
```

SR-001..SR-005 state the F\*/Haskell boundary (`ByteString` and the Haskell
`sha256`); SR-006 states that the Haskell function equals `Spec.SHA256`.
This boundary concerns the Haskell reference.  The runtime SHA-256 is the C
extracted from `Impl.SHA256.*`, which is proved equal to `Spec.SHA256`
without these assumptions (KaRaMeL, the C compiler and the FFI adapter
remain trusted).

### 5. ML-KEM-768 specification gaps (9, all OPEN)

```
MK-001 shake128, MK-002 shake256, MK-003 sha3_256, MK-004 sha3_512   SPEC_DEPENDENCY
MK-005 byte_encode, MK-006 byte_decode                               UNSPECIFIED
        └─────────────── used by ──> MK-007 mlkem_keygen, MK-008 mlkem_encaps, MK-009 mlkem_decaps
```

MK-001..MK-004 are not connected to `Spec.Keccak.SHA3`; MK-005..MK-009 are
declared, not specified.  Closing them is the functional specification of
M37.6/7.  The ledger marks MK-007..MK-009 "independent" although it lists
MK-001..MK-006 as their dependencies; to be reconciled in the ledger (TODO
M-DOC.FP).

## Counts

| | Entries |
|---|---|
| Active `assume val` | 34 |
| Marked independent in the ledger | 32 |
| Not independent (ED-008a, SR-006) | 2 |
| Of which cryptographic hardness (no discharge path) | 11 |
| Duplicated fact (ED-001 = X2-001) | 1 |

## Full index (from ASSUMPTIONS.md)

| ID | Module | Declaration | Category | Independent? | Depends on | Status |
|---|---|---|---|---|---|---|
| CP-001 | Spec.ChaChaPoly | `tag_forgery_ct_axiom` | CRYPTO_HARDNESS | yes | none | CRYPTO_HARDNESS |
| DR-001 | Spec.DoubleRatchet | `hmac_non_fixpoint` | CRYPTO_HARDNESS | yes | none | CRYPTO_HARDNESS |
| DR-002 | Spec.DoubleRatchet | `hmac_collision_resistance` | CRYPTO_HARDNESS | yes | none | CRYPTO_HARDNESS |
| ED-001 | Spec.Ed25519 | `prime_is_prime` | ALGEBRAIC_EXTERNAL | yes | none | EXTERNALLY_VERIFIED (arithmetic evidence) |
| ED-002 | Spec.Ed25519 | `group_order_lemma` | ALGEBRAIC_EXTERNAL | yes | none | EXTERNALLY_VERIFIED |
| ED-008a | Spec.Ed25519 | `scalar_mult_congruence` | DERIVED_FROM_ALGEBRA | no | ED-003 | PARTIALLY_PROVED |
| ED-009a | Spec.Ed25519 | `sqrt_ratio_correct` | FIELD_ARITHMETIC | yes | ED-001 (prime) | BLOCKED_BY_TOOLING |
| ED-010 | Spec.Ed25519 | `distinct_messages_distinct_sigs` | CRYPTO_HARDNESS | yes | none | CRYPTO_HARDNESS |
| EE-001 | Spec.Ed25519Extended | `cofactor_clearing` | ALGEBRAIC_EXTERNAL | yes | none | BLOCKED_BY_TOOLING |
| EE-003 | Spec.Ed25519Extended | `identity_neutral_add` | ALGEBRAIC_EXTERNAL | yes | none | BLOCKED_BY_STUB |
| EE-004 | Spec.Ed25519Extended | `double_negate` | FIELD_ARITHMETIC | yes | none | BLOCKED_BY_TOOLING |
| MK-001 | Spec.MLKEM768 | `shake128` | SPEC_DEPENDENCY | yes | none | OPEN |
| MK-002 | Spec.MLKEM768 | `shake256` | SPEC_DEPENDENCY | yes | none | OPEN |
| MK-003 | Spec.MLKEM768 | `sha3_256` | SPEC_DEPENDENCY | yes | none | OPEN |
| MK-004 | Spec.MLKEM768 | `sha3_512` | SPEC_DEPENDENCY | yes | none | OPEN |
| MK-005 | Spec.MLKEM768 | `byte_encode` | UNSPECIFIED | yes | none | OPEN |
| MK-006 | Spec.MLKEM768 | `byte_decode` | UNSPECIFIED | yes | none | OPEN |
| MK-007 | Spec.MLKEM768 | `mlkem_keygen` | UNSPECIFIED | yes | MK-001..006 | OPEN |
| MK-008 | Spec.MLKEM768 | `mlkem_encaps` | UNSPECIFIED | yes | MK-001..006 | OPEN |
| MK-009 | Spec.MLKEM768 | `mlkem_decaps` | UNSPECIFIED | yes | MK-001..006 | OPEN |
| PQ-001 | Spec.PQWrapper | `ind_cca2_security` | CRYPTO_HARDNESS | yes | none | CRYPTO_HARDNESS |
| PQ-002 | Spec.PQWrapper | `mlkem_implicit_rejection` | CRYPTO_HARDNESS | yes | none | CRYPTO_HARDNESS |
| SA-001 | Spec.StealthAddress | `unlinkability` | CRYPTO_HARDNESS | yes | none | CRYPTO_HARDNESS |
| SR-001 | Spec.SHA256.Refinement | `bs_of_seq` | CROSS_TOOLCHAIN_BOUNDARY | yes | none | CROSS_TOOLCHAIN_BOUNDARY |
| SR-002 | Spec.SHA256.Refinement | `seq_of_bs` | CROSS_TOOLCHAIN_BOUNDARY | yes | none | CROSS_TOOLCHAIN_BOUNDARY |
| SR-003 | Spec.SHA256.Refinement | `bs_seq_roundtrip` | CROSS_TOOLCHAIN_BOUNDARY | yes | none | CROSS_TOOLCHAIN_BOUNDARY |
| SR-004 | Spec.SHA256.Refinement | `seq_of_bs_length_bound` | CROSS_TOOLCHAIN_BOUNDARY | yes | none | CROSS_TOOLCHAIN_BOUNDARY |
| SR-005 | Spec.SHA256.Refinement | `haskell_sha256` | CROSS_TOOLCHAIN_BOUNDARY | yes | none | CROSS_TOOLCHAIN_BOUNDARY |
| SR-006 | Spec.SHA256.Refinement | `sha256_refinement_axiom` | REFINEMENT_BOUNDARY | no | SR-001..005 | REFINEMENT_BOUNDARY |
| SS-001 | Spec.SessionState | `hmac_integrity` | CRYPTO_HARDNESS | yes | none | CRYPTO_HARDNESS |
| VR-002 | Spec.VRF | `vrf_strong_uniqueness` | CRYPTO_HARDNESS | yes | none | CRYPTO_HARDNESS |
| VR-003 | Spec.VRF | `vrf_collision_resistance` | CRYPTO_HARDNESS | yes | none | CRYPTO_HARDNESS |
| WF-001 | Spec.WireFormat | `hmac_unforgeability` | CRYPTO_HARDNESS | yes | none | CRYPTO_HARDNESS |
| X2-001 | Spec.X25519 | `prime_is_prime` | ALGEBRAIC_EXTERNAL | yes | none | EXTERNALLY_VERIFIED |
