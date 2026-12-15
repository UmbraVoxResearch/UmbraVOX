<!-- SPDX-License-Identifier: Apache-2.0 -->
# UmbraVOX Assurance Roadmap

The plan of record is `doc/SECURE-MVP.md` and the documents it names
under `doc/recovery/`; the per-domain levels are in
`doc/assurance-matrix.md`.  This file holds the bounded statement that
`./uv check assurance` requires.  The roadmap of 2026-05 that stood here
is kept, superseded, at `attic/assurance-roadmap.md`.

## Bounded MVP Assurance Statement

Revision of 2026-12-14.  **NO-GO for sensitive use.**  The tree is the
unreleased v0.7.0 development baseline; no production MVP exists.

What the tree provides today, each with its gate:

- AES-256-GCM and SHA-256 at runtime are UmbraVOX's own Low* code, verified
  by the F* gate (functional correctness and memory safety; constant time is
  not proved) and extracted with KaRaMeL (`csrc/extracted/`,
  `./uv check extracted-drift`, `./uv check isa-baseline`).
- The oracle gate `./uv check oracle-assurance` runs the complete
  Wycheproof corpus against liboqs in four builds and reports `PASS WITH
  ACCEPTED DEVIATIONS` for the six accepted ML-DSA vectors, each in two signing modes (decision D1).
- The proof-evidence gate `./uv evidence --fast` checks the assumption
  ledger and proof hygiene and builds the Coq proofs in the dev VM.

What the production MVP requires and the tree does not yet have:

- Ten of the twelve charter primitives are not extracted (D06-B); they run
  as third-party interim C (HACL*, fiat-crypto) or as Haskell reference code
  behind a link probe, neither of which is production crypto under D06-B
  (runtime map: `doc/VERIFIED-C.md` section 1).
- The independent review (WP-15, MVP-11) has not taken place.
- `./uv test` is red: the open defects are listed in
  `doc/recovery/MVP-IMPLEMENTATION-STATUS.md` (among them D5, the
  `unicode` suite exceeding its bound in the `required` group).
- The store's key derivation is HKDF; decision T02 replaces it with
  scrypt, specified, proved and extracted like the charter primitives.
- The audit finding M3 is open and closes with the extractions; M13 is
  deferred (`doc/UVX-SEC-001-ORACLE-ASSURANCE.md` §10.2). M1, M2, M5, M6,
  M7, M8 and M18 were corrected on 2026-12-14; until M13 is corrected,
  `differential-oracle` fails on the absent Kyber trace file.

No claim of constant time, refinement between the F* models and the
Haskell code, reproducible binaries or interoperability is made beyond
what the matrix records.
