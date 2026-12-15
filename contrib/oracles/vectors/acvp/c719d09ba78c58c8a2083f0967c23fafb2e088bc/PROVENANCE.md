# Pinned NIST ACVP vectors: ML-KEM (FIPS 203) (M36E.8)

The internal projections (inputs and expected results in one file) of the
ACVP-Server sample vector sets for ML-KEM.  Suite `vectors-mlkem-acvp`
(`test/Test/Crypto/Vectors/ACVP_MLKEM.hs`) runs the ML-KEM-768 vectors on the
runtime binding (mlkem-native, decision T13) and on the Haskell reference.

| Item | Value |
|---|---|
| Upstream repository | https://github.com/usnistgov/ACVP-Server |
| Upstream revision | `c719d09ba78c58c8a2083f0967c23fafb2e088bc` (release v1.1.0.44, 2026-12-01) |
| Upstream directory | `gen-val/json-files/` |
| URL base | https://raw.githubusercontent.com/usnistgov/ACVP-Server/c719d09ba78c58c8a2083f0967c23fafb2e088bc/gen-val/json-files/ |
| License | NIST software notice (`LICENSE-NIST.md`, the "License" section of the upstream README, verbatim) |
| Vendored | 2026-12-15 |
| Integrity | `SHA256SUMS` lists every other file here; the suite checks each file's SHA-256 before it reads it |

## Files

| File | Content | Tests | Bytes | SHA-256 |
|---|---|---|---|---|
| `ML-KEM-keyGen-FIPS203/internalProjection.json` | keyGen AFT, 25 per parameter set | 75 | 558841 | `1708c2d54d17a53577cd56694c002ef7a6687baaf05d567a077fee770a56d713` |
| `ML-KEM-encapDecap-FIPS203/internalProjection.json` | encapsulation AFT (25), decapsulation VAL (10), encapsulationKeyCheck and decapsulationKeyCheck VAL (10 each), per parameter set | 165 | 1466549 | `42d4cf0816c9998fd43259ffd28773944be096a94dff2140346fa3f6de75f055` |

## How the suite reads each function (ML-KEM-768)

* keyGen: (d, z) must give ek and dk.
* encapsulation: (ek, m) must give c and k.
* decapsulation: (dk, c) must give k for all ten, including the five with a
  modified ciphertext (`testPassed` false), whose k is the implicit-rejection
  value.
* encapsulationKeyCheck: the runtime encapsulation must refuse exactly the
  five keys with `testPassed` false (FIPS 203 7.2 modulus check).
* decapsulationKeyCheck: the runtime decapsulation must refuse exactly the
  five keys with `testPassed` false (FIPS 203 7.3 hash check).

ML-KEM-512 and ML-KEM-1024 (160 tests) are counted and not run.

## Update policy

Do not update a file to obtain a passing result and do not remove vectors.
A newer revision goes in its own revision directory beside this one.
