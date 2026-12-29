# Formal Assurance Matrix (F\* modules)

Regenerated 2026-12-24 from the F\* sources and `ASSUMPTIONS.md`; it
replaces the table of 2026-12-15 (50 modules, 46 `assume val`, 34 active).
Counts exclude comments.

What this table does not hold: test evidence and per-primitive runtime
status are in `doc/assurance-matrix.md` and `doc/VERIFIED-C.md` (maintained
with the code); the trust roots are in `ASSUMPTION-GRAPH.md`; the result of a
gate run is in its log and in `attic/doc/recovery/MVP-IMPLEMENTATION-STATUS.md`
(2026-12-24: the complete `./uv verify` passed on commit 45542030, 56 of 56
modules).  `Spec.PQRatchet` and `Spec.PQRatchetKAT` were added on 2026-12-29, after
that run, and `Spec.DoubleRatchet` was changed: the three passed on their own
on that day, not yet in a complete run.  A passing module shows only what its statements say.  Not
independently verified.

## Summary

- 58 modules in the F\* gate (`./uv verify`): 45 `Spec.*.fst` and the 13
  Low\* modules of `verifiedImplModules`; 57 count for the MVP, `Spec.VRF`
  is post-MVP.
- `assume val`: 30 in the sources, all 30 active in the ledger (11 of them
  `PARTIALLY_PROVED`: a Coq theorem backs only part of the F\* statement).
- `admit()`: 0.
- Low\* modules prove functional correctness against the specification and
  memory safety, not constant time (TODO M36D.CT).
- `Spec.VRF` is a structural model, not RFC 9381 and not the product's VRF;
  the VRF is not in the MVP.
- Coq (separate build): 25 files, 671 `Qed`, 0 `Admitted`, 9
  `Axiom`/`Parameter`; the unbuilt draft `coq/draft/Ed25519GroupLaw.v` has 8
  `Admitted`.

## Modules

| Module | Role | assume val (source) | active (ledger) | partly proved in Coq | admit() | assert_norm |
|---|---|---|---|---|---|---|
| Impl.AES256GCM.AES | Low* AES-256-GCM (refines Spec.AES256/Spec.GCM); C extracted, runtime | 0 | 0 | 0 | 0 | 32 |
| Impl.AES256GCM.Api | Low* AES-256-GCM (refines Spec.AES256/Spec.GCM); C extracted, runtime | 0 | 0 | 0 | 0 | 0 |
| Impl.AES256GCM.Buf | Low* AES-256-GCM (refines Spec.AES256/Spec.GCM); C extracted, runtime | 0 | 0 | 0 | 0 | 0 |
| Impl.AES256GCM.CT | Low* AES-256-GCM (refines Spec.AES256/Spec.GCM); C extracted, runtime | 0 | 0 | 0 | 0 | 0 |
| Impl.AES256GCM.GCM | Low* AES-256-GCM (refines Spec.AES256/Spec.GCM); C extracted, runtime | 0 | 0 | 0 | 0 | 12 |
| Impl.AES256GCM.GF128 | Low* AES-256-GCM (refines Spec.AES256/Spec.GCM); C extracted, runtime | 0 | 0 | 0 | 0 | 0 |
| Impl.AES256GCM.Low | Low* AES-256-GCM (refines Spec.AES256/Spec.GCM); C extracted, runtime | 0 | 0 | 0 | 0 | 0 |
| Impl.AES256GCM.Sbox | Low* AES-256-GCM (refines Spec.AES256/Spec.GCM); C extracted, runtime | 0 | 0 | 0 | 0 | 8 |
| Impl.AES256GCM.SpecAux | Low* AES-256-GCM (refines Spec.AES256/Spec.GCM); C extracted, runtime | 0 | 0 | 0 | 0 | 0 |
| Impl.SHA256.Api | Low* SHA-256 (refines Spec.SHA256); C extracted, runtime | 0 | 0 | 0 | 0 | 5 |
| Impl.SHA256.Core | Low* SHA-256 (refines Spec.SHA256); C extracted, runtime | 0 | 0 | 0 | 0 | 9 |
| Impl.SHA256.Low | Low* SHA-256 (refines Spec.SHA256); C extracted, runtime | 0 | 0 | 0 | 0 | 0 |
| Impl.SHA256.SpecAux | Low* SHA-256 (refines Spec.SHA256); C extracted, runtime | 0 | 0 | 0 | 0 | 22 |
| Spec.AES256 | specification | 0 | 0 | 0 | 0 | 15 |
| Spec.AES256KAT | known-answer tests (assert_norm), split from the specification | 0 | 0 | 0 | 0 | 32 |
| Spec.ChaCha20 | specification | 0 | 0 | 0 | 0 | 3 |
| Spec.ChaCha20KAT | known-answer tests (assert_norm), split from the specification | 0 | 0 | 0 | 0 | 4 |
| Spec.ChaChaPoly | specification | 0 | 0 | 0 | 0 | 4 |
| Spec.Dandelion | specification | 0 | 0 | 0 | 0 | 0 |
| Spec.DoubleRatchet | specification | 0 | 0 | 0 | 0 | 0 |
| Spec.Ed25519 | specification | 12 | 12 | 9 | 0 | 43 |
| Spec.Ed25519Extended | specification | 0 | 0 | 0 | 0 | 2 |
| Spec.Ed25519KAT | known-answer tests (assert_norm), split from the specification | 0 | 0 | 0 | 0 | 12 |
| Spec.GCM | specification | 0 | 0 | 0 | 0 | 3 |
| Spec.GCMKAT | known-answer tests (assert_norm), split from the specification | 0 | 0 | 0 | 0 | 12 |
| Spec.GaloisField | specification | 0 | 0 | 0 | 0 | 2 |
| Spec.HKDF | specification | 0 | 0 | 0 | 0 | 2 |
| Spec.HKDFKAT | known-answer tests (assert_norm), split from the specification | 0 | 0 | 0 | 0 | 3 |
| Spec.HMAC | specification | 0 | 0 | 0 | 0 | 1 |
| Spec.HMACKAT | known-answer tests (assert_norm), split from the specification | 0 | 0 | 0 | 0 | 3 |
| Spec.IntBridge | specification | 0 | 0 | 0 | 0 | 0 |
| Spec.Keccak | specification | 0 | 0 | 0 | 0 | 0 |
| Spec.Keccak.Permutation | specification | 0 | 0 | 0 | 0 | 45 |
| Spec.Keccak.SHA3 | specification | 0 | 0 | 0 | 0 | 7 |
| Spec.Keccak.Sponge | specification | 0 | 0 | 0 | 0 | 0 |
| Spec.MLKEM768 | specification | 9 | 9 | 0 | 0 | 11 |
| Spec.MessageFormat | specification | 0 | 0 | 0 | 0 | 0 |
| Spec.NetworkProtocol | specification | 0 | 0 | 0 | 0 | 0 |
| Spec.NoiseIK | specification | 0 | 0 | 0 | 0 | 0 |
| Spec.PQRatchet | specification (key schedule and layouts of the post-quantum renewal) | 0 | 0 | 0 | 0 | 4 |
| Spec.PQRatchetKAT | known-answer tests (assert_norm), from the vector file of the renewal | 0 | 0 | 0 | 0 | 23 |
| Spec.PQWrapper | specification | 0 | 0 | 0 | 0 | 0 |
| Spec.PQXDH | specification | 0 | 0 | 0 | 0 | 0 |
| Spec.Poly1305 | specification | 0 | 0 | 0 | 0 | 1 |
| Spec.Poly1305KAT | known-answer tests (assert_norm), split from the specification | 0 | 0 | 0 | 0 | 3 |
| Spec.SHA256 | specification | 0 | 0 | 0 | 0 | 122 |
| Spec.SHA256.Refinement | specification | 6 | 6 | 0 | 0 | 5 |
| Spec.SHA256KAT | known-answer tests (assert_norm), split from the specification | 0 | 0 | 0 | 0 | 12 |
| Spec.SHA512 | specification | 0 | 0 | 0 | 0 | 137 |
| Spec.SHA512KAT | known-answer tests (assert_norm), split from the specification | 0 | 0 | 0 | 0 | 6 |
| Spec.SenderKeys | specification | 0 | 0 | 0 | 0 | 0 |
| Spec.SessionState | model of a layout that is not the program's stored format (never was) | 0 | 0 | 0 | 0 | 0 |
| Spec.StealthAddress | specification | 0 | 0 | 0 | 0 | 3 |
| Spec.UIntFacts | specification | 0 | 0 | 0 | 0 | 1 |
| Spec.VRF | structural model (not RFC 9381, not the product VRF); post-MVP | 0 | 0 | 0 | 0 | 0 |
| Spec.WireFormat | specification | 0 | 0 | 0 | 0 | 0 |
| Spec.X25519 | specification | 3 | 3 | 2 | 0 | 29 |
| Spec.X3DH | specification | 0 | 0 | 0 | 0 | 0 |
| **Total** | | **30** | **30** | **11** | **0** | **638** |
