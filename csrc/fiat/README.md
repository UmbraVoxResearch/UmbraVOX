# csrc/fiat — genuine fiat-crypto field arithmetic (test oracle only)

## Status (2026-12-15, M36E.2a, owner decision)

`curve25519_64.c` is fiat-crypto's `fiat-c/src/curve25519_64.c` at tag
**v0.1.6** (commit `9d0682462646bf645cba7409fa45794dee0418aa`), byte for byte.
`LICENSE-MIT`, `COPYRIGHT` and `AUTHORS` are upstream's files at the same tag.
`SHA256SUMS` pins all four, and `./uv check provenance` fails if any of them
changes or if a C file here is not pinned. How they were fetched, and how to
move to a later tag: `VENDORING.md`.

**Role:** test oracle only (`csrc/PROVENANCE.tsv`, origin `fiat`, role
`test-oracle`).
- It is the field arithmetic of `csrc/oracle/ladder_x25519.c`. That X25519
  Montgomery ladder is hand-written UmbraVOX code and is one leg of suite
  `oracle-x25519`, beside Monocypher's `crypto_x25519` and the Haskell
  reference. The runtime X25519 is HACL*'s `Hacl_Curve25519_51`.
- Its functions are `static`, so the ladder includes the `.c` file. The test
  stanza of `UmbraVox.cabal` also lists it, so that the file's role is
  explicit; on its own it is an empty translation unit.
- It is in no library object and no shipped executable. The ISA gate
  (`scripts/check-isa-baseline.sh`) fails if a `fiat_25519_` symbol appears
  in any executable other than `umbravox-test`.

What fiat-crypto proves (in Coq) holds for this file as upstream generated
it: functional correctness of the field operations under their input bounds,
and code with no secret-dependent branches or memory accesses. The ladder
above it is not covered by those proofs. Neither is any other code in the
tree.

## History: the file it replaced (finding, 2026-12-15, M36E.2)

Until M36E.2a this directory held `fiat_25519_64.c` and `fiat_25519_64.h`.
They were labelled fiat-crypto v0.0.9 output, but were not:
- the functions were named `fiat_25519_mul` and `fiat_25519_square`, where
  fiat-crypto's are `fiat_25519_carry_mul` and `fiat_25519_carry_square`;
- the file had a hand-written `mul64` helper;
- its carry propagation had been fixed by hand in 29a6af86;
- the header called itself a stub;
- no checksum or upstream copy had ever been recorded;
- fiat-crypto has no `fiat-c/src/fiat_25519_64.c` at v0.0.9 (its file there
  is `curve25519_64.c`).

The comparison with genuine upstream before the replacement found that the
two files share no text: 578 lines against 972, with a different structure.
It was a rewrite under the fiat-crypto label, not a modified copy.

Until M36E.2 the runtime X25519 ran a ladder over that code, and the
documentation called it "third-party verified" and "Coq-verified", which was
false. M36E.2 moved the runtime X25519 to HACL*, and M36E.1 had already taken
this directory out of the library. M36E.2a removed the two files.
