# NIST CAVP AES-256-GCM known-answer tests

| File | Cases | Used by |
|------|-------|---------|
| `gcmEncryptExtIV256-iv96-tag128.rsp` | 375 | `Test.Crypto.Extracted.GCM` |
| `gcmDecrypt256-iv96-tag128.rsp` | 375 (191 with an invalid tag) | `Test.Crypto.Extracted.GCM` |

These are the AES-256 (256-bit key) cases of NIST's Cryptographic Algorithm
Validation System for GCM, restricted to the two parameters UmbraVOX's
AES-256-GCM has: a 96-bit IV and a 128-bit tag. Plaintext lengths are 0, 13, 16,
32 and 51 bytes and AAD lengths 0, 16, 20, 48 and 90 bytes, so every file covers
empty, whole-block and partial-final-block messages and AADs. Each decryption
case either gives the plaintext (the tag must verify) or says `FAIL` (the tag
must be rejected).

## Where they come from

Source: <https://csrc.nist.gov/CSRC/media/Projects/Cryptographic-Algorithm-Validation-Program/documents/mac/gcmtestvectors.zip>
("CAVS 14.0", files dated 2012-08-31), downloaded 2026-12-13.

SHA-256 of `gcmtestvectors.zip`:
`f9fc479e134cde2980b3bb7cddbcb567b2cd96fd753835243ed067699f26a023`

The two files here are derived, not edited: `scripts/cavp-gcm-subset.sh` copies
every line (CRLF line endings included) of the sections `[IVlen = 96]` ...
`[Taglen = 128]` of `gcmEncryptExtIV256.rsp` and `gcmDecrypt256.rsp` and drops
all other sections. To reproduce:

```sh
curl -sSO https://csrc.nist.gov/CSRC/media/Projects/Cryptographic-Algorithm-Validation-Program/documents/mac/gcmtestvectors.zip
unzip gcmtestvectors.zip -d gcm
./scripts/cavp-gcm-subset.sh gcm
```

The printed SHA-256 values must equal the entries for these two files in
`test/vectors/SHA256SUMS`, which `Test.VectorIntegrity` checks.

Cases the files do not hold, because the implementation does not have them:
IV lengths other than 96 bits and tag lengths other than 128 bits. The adapter
(`csrc/extracted/aesgcm.c`) rejects any other IV length before calling the
verified code.
