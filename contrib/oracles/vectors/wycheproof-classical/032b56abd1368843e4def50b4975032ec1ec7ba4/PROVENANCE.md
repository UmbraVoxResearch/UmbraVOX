# Pinned Wycheproof vectors for the classical primitives (M36E.4)

Eight upstream Wycheproof files for primitives whose runtime code is HACL*
(Ed25519, X25519, HMAC, HKDF, ChaCha20-Poly1305) or our own extracted C
(AES-256-GCM), at the same pinned
revision as the ML-KEM/ML-DSA corpus of the oracle assurance gate
(`../../wycheproof/032b56abd1368843e4def50b4975032ec1ec7ba4/`).  They sit in
their own directory so that the gate's corpus, which refuses any file its
listing does not name, is unchanged.  Suite `wycheproof-upstream`
(`test/Test/Crypto/Vectors/WycheproofUpstream.hs`) runs them on the runtime
bindings.

The files in `test/vectors/wycheproof/` are a different thing: local files in
the Wycheproof format (generatorVersion `umbravox-0.1`), a few RFC/NIST cases
each, not upstream vectors.

| Item | Value |
|---|---|
| Upstream repository | https://github.com/C2SP/wycheproof |
| Upstream revision | `032b56abd1368843e4def50b4975032ec1ec7ba4` |
| Upstream directory | `testvectors_v1/` |
| Upstream URL base | https://raw.githubusercontent.com/C2SP/wycheproof/032b56abd1368843e4def50b4975032ec1ec7ba4/testvectors_v1/ |
| License | Apache-2.0 (`LICENSE`, copied from the corpus directory, SHA-256 `58d1e17ffe5109a7ae296caafcadfdbe6a7d176f0bc4ab01e12a689b0499d8bd`) |
| Vendored | 2026-12-15 |
| Integrity | `SHA256SUMS` in this directory lists every other file here; the suite checks each file's SHA-256 before it reads it |

## Files

| File | Algorithm, schema | Vectors | Bytes | SHA-256 |
|---|---|---|---|---|
| `ed25519_test.json` | EDDSA, `eddsa_verify_schema_v1.json` | 150 (88 valid, 62 invalid) | 122087 | `70471c053c711731f2195ef4875b60ea7f5d6793939d99058ac12da810cb8e00` |
| `x25519_test.json` | XDH, `xdh_comp_schema_v1.json` | 518 (264 valid, 254 acceptable) | 253890 | `35c3f5231cf25cc640b524d403461deee9e49441d5d915a3a25b2c8ff5adbe7d` |
| `aes_gcm_test.json` | AES-GCM, `aead_test_schema_v1.json` | 316, of which 105 AES-256 (66 with a 96-bit IV) | 213177 | `985e5ecc172e181eaf49e89508b9470dcf478002eb7e8559c707eb42dc97dfe7` |
| `hmac_sha256_test.json` | HMACSHA256, `mac_test_schema_v1.json` | 174 (66 valid, 108 invalid) | 69111 | `2d201cfa61d1bf95e6f5d07d96634b4a348b31e8eaa277ad7c8d09677b7a743f` |
| `hmac_sha512_test.json` | HMACSHA512, `mac_test_schema_v1.json` | 174 (66 valid, 108 invalid) | 88023 | `b6c90477bdb4a6fc8ee3d1f7b2c0b69a8dfffab34718abaa6cabd71cc2ba1207` |
| `hkdf_sha256_test.json` | HKDF-SHA-256, `hkdf_test_schema_v1.json` | 86 (83 valid, 3 invalid) | 92505 | `bb2b462a38b251cb52a2aede706d6d4b62b26864f4e80c95497507ddb07c5f1e` |
| `hkdf_sha512_test.json` | HKDF-SHA-512, `hkdf_test_schema_v1.json` | 83 (80 valid, 3 invalid) | 141660 | `bb9a21f4e86041caf5d7792b030349f8ff289087f195b2fbc0fc0afc39deca6f` |
| `chacha20_poly1305_test.json` | CHACHA20-POLY1305, `aead_test_schema_v1.json` | 325 (256 valid, 69 invalid; 316 with a 96-bit nonce) | 241127 | `fe61d25f90e1bde4461d00eafe61049e5f29bd999f36b766df9cda90906ad53d` |

## How the suite reads each verdict

* Ed25519: the runtime verdict must equal the file's (`valid` accepts,
  `invalid` refuses) for all 150.  No `valid` vector uses one of the eight
  small-order encodings our bridge refuses (ledger T10.9); eleven `invalid`
  ones do.
* X25519: `valid` must give the expected shared secret.  `acceptable`
  vectors whose expected secret is all zero (flag `ZeroSharedSecret`, a
  low-order public key) must be refused: the binding refuses an all-zero
  result.  Every other `acceptable` vector (twist points, non-canonical
  encodings) must give the expected secret, as RFC 7748 computes it.
* AES-GCM: the runtime is AES-256 with a 96-bit nonce and a 128-bit tag.  An
  AES-256 vector with a 96-bit IV runs: `valid` must give the expected
  ciphertext and tag and decrypt back; `invalid` must be refused by
  decryption.  An AES-256 vector with another IV length must be refused by
  the binding (it accepts 12-byte nonces only).  AES-128 and AES-192 vectors
  are another primitive: counted and reported, not run.

* HMAC: the expected tag is the MAC truncated to `tagSize` bits; `valid`
  must equal the runtime MAC so truncated, `invalid` must differ from it.
* HKDF: `valid` must give the expected output; the three `invalid` vectors
  ask for 255 * HashLen + 1 bytes and must be refused by the binding.
* ChaCha20-Poly1305: as AES-GCM, with a 96-bit nonce; the nine vectors with
  another nonce length must be refused in both directions.

The eight files were fetched on 2026-12-15 (the first three, then the other
five the same day).

## Update policy

As for the corpus directory: do not update a file to obtain a passing result
and do not remove vectors.  A newer revision goes in its own revision
directory beside this one.
