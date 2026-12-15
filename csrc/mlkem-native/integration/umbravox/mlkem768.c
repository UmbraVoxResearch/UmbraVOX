/* SPDX-License-Identifier: Apache-2.0 */
/*
 * UmbraVOX ML-KEM-768 adapter over mlkem-native (decision T13, TODO M36E.8).
 *
 * The cryptography is NOT here.  It is mlkem-native's portable C
 * (csrc/mlkem-native/mlkem/src, byte-identical to the upstream copy pinned
 * at d2cae2be in contrib/oracles/src/liboqs, checked by ./uv check
 * provenance), configured by mlkem_native_config.h, with FIPS 202 from
 * HACL* (fips202_hacl.h).  Upstream proves memory safety and type safety of
 * that C with CBMC; functional correctness is tested here, not proved
 * (ML-KEM-PROVIDER-EVALUATION.md; threat model A25).
 *
 * This adapter only:
 *   - gives src/UmbraVox/Crypto/Generated/FFI/MLKEM768.hs a fixed-size C ABI
 *     on the deterministic FIPS 203 entry points (KeyGen_internal(d, z),
 *     Encaps_internal(ek, m), Decaps) and keeps mlkem768_link_probe;
 *   - joins d || z into the coins of keypair_derand and wipes them;
 *   - passes mlkem-native's status through: Encaps returns non-zero when the
 *     encapsulation key fails the FIPS 203 section 7.2 modulus check, Decaps
 *     when the decapsulation key fails the section 7.3 hash check.  The
 *     Haskell wrapper turns the first into Nothing and the second into an
 *     error; it also checks every length (a ciphertext of the wrong length
 *     never reaches this file: it is rejected implicitly in Haskell).
 */

#include <stddef.h>
#include <stdint.h>
#include <string.h>

#include "../../mlkem/src/kem.h"

/* kem.h maps mlk_kem_* to the namespaced entry points through
 * MLK_CONTEXT_PARAMETERS_n, whose last argument is a context.  This
 * configuration does not define MLK_CONFIG_CONTEXT_PARAMETER, so the macro
 * drops it: the NULL below never reaches mlkem-native. */

/* csrc/secure_zero.c */
void umbravox_secure_zero(void *ptr, size_t len);

int mlkem768_link_probe(void) { return 1; }

int umbravox_mlkem768_keypair(uint8_t pk[MLKEM_INDCCA_PUBLICKEYBYTES],
                              uint8_t sk[MLKEM_INDCCA_SECRETKEYBYTES],
                              const uint8_t d[MLKEM_SYMBYTES],
                              const uint8_t z[MLKEM_SYMBYTES])
{
  uint8_t coins[2 * MLKEM_SYMBYTES];
  int rc;
  memcpy(coins, d, MLKEM_SYMBYTES);
  memcpy(coins + MLKEM_SYMBYTES, z, MLKEM_SYMBYTES);
  rc = mlk_kem_keypair_derand(pk, sk, coins, NULL);
  umbravox_secure_zero(coins, sizeof coins);
  return rc;
}

int umbravox_mlkem768_enc(uint8_t ct[MLKEM_INDCCA_CIPHERTEXTBYTES],
                          uint8_t ss[MLKEM_SSBYTES],
                          const uint8_t pk[MLKEM_INDCCA_PUBLICKEYBYTES],
                          const uint8_t m[MLKEM_SYMBYTES])
{
  return mlk_kem_enc_derand(ct, ss, pk, m, NULL);
}

int umbravox_mlkem768_dec(uint8_t ss[MLKEM_SSBYTES],
                          const uint8_t ct[MLKEM_INDCCA_CIPHERTEXTBYTES],
                          const uint8_t sk[MLKEM_INDCCA_SECRETKEYBYTES])
{
  return mlk_kem_dec(ss, ct, sk, NULL);
}
