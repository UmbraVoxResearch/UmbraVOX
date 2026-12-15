# Formal Assurance Matrix (F\* modules)

Regenerated 2026-12-15 from the F\* sources and `ASSUMPTIONS.md`; it
replaces the table of 2026-06-07 (v0.7.0), which listed 32 specifications,
25 active `assume val` and, for `Spec.MLKEM768`, 2 `assume val` and 2
`admit()` (the sources hold 9 and 0).  Counts exclude comments.

What this table does not hold: test evidence and per-primitive runtime
status are in `doc/assurance-matrix.md` and `doc/VERIFIED-C.md` (maintained
with the code); the trust roots are in `ASSUMPTION-GRAPH.md`; the result of a
gate run is in its log and in `doc/recovery/MVP-IMPLEMENTATION-STATUS.md`
(2026-12-15: `Impl.SHA256.*` passed the gate's own run, `Spec.SHA256`
failed, cause under investigation).  A module's presence here is not a
claim that it verifies.

## Summary

- 50 modules in the F\* gate (`./uv verify`): every `Spec.*.fst` and
  the 13 Low\* modules of `verifiedImplModules`.
- `assume val`: 46 in the sources, 34 active in the ledger, 12 kept in the
  source with a Coq proof behind them (correspondence by reading).
- `admit()`: 0.
- Low\* modules prove functional correctness against the specification and
  memory safety, not constant time (TODO M36D.CT).
- Coq (separate build): 25 files, 670 `Qed`, 0 `Admitted`, 9
  `Axiom`/`Parameter`; the unbuilt draft `coq/draft/Ed25519GroupLaw.v` has 8
  `Admitted`.

## Modules

| Module | Role | assume val (source) | active (ledger) | Coq-backed | admit() | assert_norm |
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
| Spec.ChaCha20 | specification | 0 | 0 | 0 | 0 | 5 |
| Spec.ChaChaPoly | specification | 1 | 1 | 0 | 0 | 4 |
| Spec.Dandelion | specification | 0 | 0 | 0 | 0 | 0 |
| Spec.DoubleRatchet | specification | 2 | 2 | 0 | 0 | 0 |
| Spec.Ed25519 | specification | 13 | 5 | 8 | 0 | 44 |
| Spec.Ed25519Extended | specification | 4 | 3 | 1 | 0 | 0 |
| Spec.GCM | specification | 0 | 0 | 0 | 0 | 4 |
| Spec.GCMKAT | known-answer tests (assert_norm), split from the specification | 0 | 0 | 0 | 0 | 12 |
| Spec.GaloisField | specification | 0 | 0 | 0 | 0 | 2 |
| Spec.HKDF | specification | 0 | 0 | 0 | 0 | 5 |
| Spec.HMAC | specification | 0 | 0 | 0 | 0 | 4 |
| Spec.IntBridge | specification | 0 | 0 | 0 | 0 | 0 |
| Spec.Keccak.Permutation | specification | 0 | 0 | 0 | 0 | 45 |
| Spec.Keccak.SHA3 | specification | 0 | 0 | 0 | 0 | 7 |
| Spec.Keccak.Sponge | specification | 0 | 0 | 0 | 0 | 0 |
| Spec.Keccak | specification | 0 | 0 | 0 | 0 | 0 |
| Spec.MLKEM768 | specification | 9 | 9 | 0 | 0 | 11 |
| Spec.MessageFormat | specification | 0 | 0 | 0 | 0 | 0 |
| Spec.NetworkProtocol | specification | 0 | 0 | 0 | 0 | 0 |
| Spec.NoiseIK | specification | 0 | 0 | 0 | 0 | 0 |
| Spec.PQWrapper | specification | 2 | 2 | 0 | 0 | 0 |
| Spec.PQXDH | specification | 0 | 0 | 0 | 0 | 0 |
| Spec.Poly1305 | specification | 0 | 0 | 0 | 0 | 4 |
| Spec.SHA256.Refinement | specification | 6 | 6 | 0 | 0 | 4 |
| Spec.SHA256 | specification | 0 | 0 | 0 | 0 | 100 |
| Spec.SHA256KAT | known-answer tests (assert_norm), split from the specification | 0 | 0 | 0 | 0 | 9 |
| Spec.SHA512 | specification | 0 | 0 | 0 | 0 | 118 |
| Spec.SenderKeys | specification | 0 | 0 | 0 | 0 | 0 |
| Spec.SessionState | specification | 1 | 1 | 0 | 0 | 0 |
| Spec.StealthAddress | specification | 1 | 1 | 0 | 0 | 5 |
| Spec.UIntFacts | specification | 0 | 0 | 0 | 0 | 1 |
| Spec.VRF | specification | 3 | 2 | 1 | 0 | 0 |
| Spec.WireFormat | specification | 1 | 1 | 0 | 0 | 0 |
| Spec.X25519 | specification | 3 | 1 | 2 | 0 | 24 |
| Spec.X3DH | specification | 0 | 0 | 0 | 0 | 0 |
| **Total** | | **46** | **34** | **12** | **0** | **543** |
