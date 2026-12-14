# Pinned Wycheproof corpus (UVX-SEC-001)

This directory is the complete set of Wycheproof test vectors for ML-KEM and
ML-DSA at one fixed upstream revision.  It is the only corpus the oracle
assurance gate (`./uv check oracle-assurance`) accepts, so that release
evidence is reproducible offline and cannot drift with the upstream
repository.

| Item | Value |
|---|---|
| Upstream repository | https://github.com/C2SP/wycheproof |
| Upstream revision | `032b56abd1368843e4def50b4975032ec1ec7ba4` |
| Upstream directory | `testvectors_v1/` |
| Upstream URL base | https://raw.githubusercontent.com/C2SP/wycheproof/032b56abd1368843e4def50b4975032ec1ec7ba4/testvectors_v1/ |
| License | Apache-2.0 (`LICENSE` in this directory, SHA-256 `58d1e17ffe5109a7ae296caafcadfdbe6a7d176f0bc4ab01e12a689b0499d8bd`) |
| Files | 21 JSON files, 15442206 bytes, 2517 test vectors |
| Vendored | 2026-12-13 (UVX-SEC-001 remediation) |
| Integrity | `SHA256SUMS` in this directory lists every other file here |

## Files

| File | Vectors | Bytes | SHA-256 |
|---|---|---|---|
| `mldsa_44_sign_noseed_test.json` | 72 | 528686 | `dbb10d9537059e3364c66383aaf8baff5b2a1353f24f68ce4845c2e53811ef89` |
| `mldsa_44_sign_seed_test.json` | 66 | 394694 | `c138e502e51878e6cdd13a1ae9a98daed02440853c5119e9dcc5f9923dba82cc` |
| `mldsa_44_verify_test.json` | 121 | 719939 | `fcf10f762855a8c3c6f847914a04803c61fba3bca94d0e43dd12541c05f1e22a` |
| `mldsa_65_sign_noseed_test.json` | 77 | 773630 | `aa69702429953e52b466381a15f87ccd33985aa306cb877a35e7fcc8e0cbd9cc` |
| `mldsa_65_sign_seed_test.json` | 73 | 588559 | `f0c2c2b0f38e677c0bd2efc1ff3114bace74d7f3a1d6e13a0a3fdc32ecf175f3` |
| `mldsa_65_verify_test.json` | 134 | 1053108 | `56fb9bc6cf98ccd6725d51529724611b0aa637bc981887cdd26ba426fac64fa3` |
| `mldsa_87_sign_noseed_test.json` | 68 | 939486 | `30aabbc57eb13bec7e3892a47686661835cdaede41aa0db55627905011baf2aa` |
| `mldsa_87_sign_seed_test.json` | 64 | 713839 | `2307777d11a75171e4c22818ab49d2d50d847c18353499b33ea7cf60e6d9333e` |
| `mldsa_87_verify_test.json` | 147 | 1569600 | `c47f52396b978b3283e45314dd1a94ae16b7fdeabe933c89fb650a009e526a18` |
| `mlkem_1024_encaps_test.json` | 269 | 1324275 | `17308726370656440981a1d0c497ce8abddfa483fc58c312670b37d010d8b1f5` |
| `mlkem_1024_keygen_seed_test.json` | 100 | 980689 | `cd9241bf5d65a78e005866ea2c660615c17f50caa9afc2b96fd1573cc65617b5` |
| `mlkem_1024_semi_expanded_decaps_test.json` | 7 | 68817 | `09d1f271753fe4f66f9908a9d17e2bf1684713842defb35b6bb12760ff722a7d` |
| `mlkem_1024_test.json` | 193 | 1207566 | `394c997a67ab86a5e7eae9d96007931cc594126b27b3a4f47b8ab7c4f0826bf9` |
| `mlkem_512_encaps_test.json` | 261 | 697109 | `52f4f9c84bd7fb597950cbb9a420a73bb6b96d527514de8378f053090ab06831` |
| `mlkem_512_keygen_seed_test.json` | 100 | 519888 | `877ae6f5550d0e802086e5812bdbd23c16afa31cd3bff9669cd9661d3fbf2d85` |
| `mlkem_512_semi_expanded_decaps_test.json` | 7 | 36108 | `6156ec62c0edbf67d3e505e04379916549a91ab257a6987342aab45e9312f197` |
| `mlkem_512_test.json` | 193 | 641816 | `2f72b5f6db7410d8b7be7030e26f0980fca542c674e4902558f74af8236353b9` |
| `mlkem_768_encaps_test.json` | 265 | 988233 | `861c1b8710081c07013802733dce84859cc1d84a8ec7cadcedae176f2e1a04eb` |
| `mlkem_768_keygen_seed_test.json` | 100 | 750288 | `fde5abe284396f4cb3c4610b90d680f0b57782e94c3365c97aee59e24881ebe4` |
| `mlkem_768_semi_expanded_decaps_test.json` | 7 | 51344 | `ae39e5a218de97933e3398e5092a0167f3114b022865b5f0ac4ed8ad7fce7f04` |
| `mlkem_768_test.json` | 193 | 894532 | `c2bc0264a150c3a4399da72701d154672e9f708420cff8f01340ef0b1f17f4f7` |

## How this corpus was obtained and verified

Each file was fetched once, during the remediation, from the URL base above at
the pinned revision.  Every SHA-256 in `SHA256SUMS` is recorded in
`doc/UVX-SEC-001-ORACLE-ASSURANCE.md`.  The gate verifies the listing before
any vector runs:

    (cd contrib/oracles/vectors/wycheproof/032b56abd1368843e4def50b4975032ec1ec7ba4 && sha256sum -c --quiet SHA256SUMS)

The gate also refuses to run if the directory holds a file that the listing
does not name, or if a listed file is missing.

## Update policy

The pinned corpus is retained for baseline comparison (directive section 12).
Do not update it to obtain passing results, and do not remove vectors.  A newer
revision is evaluated separately: vendor it under its own revision directory,
record its hashes here and in the remediation record, run both corpora, and
only then retire this one through a reviewed change.

## What each file is

File names are `<algorithm>_<kind>_test.json`.  The JSON `notes` member
describes every flag; the harness (`contrib/oracles/src/liboqs/tests/
wycheproof_outcome.py`) documents the semantics it attaches to each vector
class and fails on any class or flag it does not know.

* `mlkem_{512,768,1024}_keygen_seed_test.json`: `MLKEMKeyGen`, seeded key
  generation known answers (seed, ek, dk).
* `mlkem_*_encaps_test.json`: `MLKEMEncapsTest`, encapsulation known answers
  (ek, m, K, c) plus invalid encapsulation keys: unreduced (modulus overflow),
  too short and too long.
* `mlkem_*_test.json`: `MLKEMTest`, decapsulation known answers from a seed
  (seed, ek, c, K), including implicit-rejection vectors (`Random ciphertext`,
  `Bit flipped ciphertext`, flag `Strcmp`), plus invalid seeds and ciphertext
  lengths.
* `mlkem_*_semi_expanded_decaps_test.json`: `MLKEMDecapsValidationTest`,
  decapsulation with a supplied dk and c and no known-answer secret, plus
  invalid ciphertext lengths and invalid decapsulation keys.
* `mldsa_{44,65,87}_verify_test.json`: `MlDsaVerify`, signature verification
  (public key at group or test level, msg, sig, optional ctx): valid, modified
  signatures, norm violations, invalid hint encodings, null byte in challenge,
  and structural length/context errors.
* `mldsa_*_sign_noseed_test.json`, `mldsa_*_sign_seed_test.json`: `MlDsaSign`,
  signature generation known answers with an expanded key or with a 32-byte
  seed (msg, mu, sig, optional ctx; internal vectors flagged `Internal` carry
  mu and no msg), plus invalid signing inputs (private key length, context
  length, out-of-range private key).
