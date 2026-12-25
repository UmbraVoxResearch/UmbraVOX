<!-- SPDX-License-Identifier: Apache-2.0 -->
# UmbraVOX assurance statement

The level reached for each part is in the [assurance matrix](assurance-matrix.md).

## Bounded MVP Assurance Statement

Revision of 2026-12-25. **Not for sensitive use.** Version 0.7.0 has not been
released, and no outside expert has reviewed it.

What the source tree provides, and the command that checks it:

- AES-256-GCM and SHA-256 are UmbraVOX's own code, written in Low* and
  extracted to C. The proofs cover correct results and memory safety, not
  constant running time (`./uv verify`, `./uv check extracted-drift`). HMAC and
  HKDF use the SHA-2 code of HACL*.
- The other primitives run portable HACL* code, and ML-KEM-768 runs
  mlkem-native. For mlkem-native, memory safety is proved upstream and correct
  results are tested. [VERIFIED-C.md](VERIFIED-C.md) lists the code and the
  independent comparison for each primitive.
- The comparison libraries are themselves tested with the complete Wycheproof
  collection (`./uv check oracle-assurance`). Six ML-DSA vectors are accepted
  deviations; UmbraVOX does not use ML-DSA.
- The assumptions behind the proofs are listed, and the Coq proofs build
  (`./uv evidence --fast`).
- The full proof run passed on 2026-12-24 (56 of 56 modules), and the required
  tests and checks passed on commit 7f4af713 on 2026-12-25.

What is missing:

- Every outside review. The packages for reviewers are in
  [review/](review/README.md).
- Proof that UmbraVOX's own C code runs in constant time.
- A proof that connects the F* models to the Haskell program. The two are
  compared by tests only.
- Slow key derivation for the passphrase. The identity store uses one fast
  step (HKDF); scrypt is planned after the first release.
- A build on an independent computer that gives the same package.
- The findings still open in
  [the oracle assurance record](UVX-SEC-001-ORACLE-ASSURANCE.md).

UmbraVOX claims nothing beyond what the matrix records.
