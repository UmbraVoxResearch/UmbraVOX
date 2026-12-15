/* SPDX-License-Identifier: Apache-2.0
 *
 * csrc/hacl/bridge_x25519.c — runtime X25519 (RFC 7748) over HACL*'s
 * portable Hacl_Curve25519_51.
 *
 * Owner decision D06-C (2026-12-15), TODO M36E.2: X25519 moves from the
 * fiat-crypto ladder (now the test oracle csrc/oracle/fiat_x25519.c) to
 * HACL*'s portable 51-bit-limb implementation, one code path on every CPU.
 * HACL*'s proofs (functional correctness against RFC 7748, memory safety,
 * secret independence) are an upstream assumption, ledger entry T10.8 in
 * test/evidence/formal-proofs/ASSUMPTIONS.md; our own extraction replaces
 * this code after the MVP at parity (TODO M36E.BF).
 *
 * ABI: unchanged from the fiat bridge it replaces, so the CryptoGen-generated
 * binding UmbraVox.Crypto.Generated.FFI.X25519 is the same:
 *
 *   umbravox_x25519(out, scalar, u)   out = X25519(scalar, u)
 *   umbravox_x25519_base(out, scalar) out = X25519(scalar, 9)
 *
 * Hacl_Curve25519_51_scalarmult clamps the scalar and masks bit 255 of u as
 * RFC 7748 section 5 requires, and returns the all-zero value for a
 * low-order u.  It does not reject that value: the Haskell binding does
 * (RFC 7748 section 6.1), as it did for the fiat bridge.  HACL* takes
 * non-const pointers but only reads scalar and u.
 */

#include <stdint.h>

#include "Hacl_Curve25519_51.h"

void umbravox_x25519(uint8_t out[32],
                     const uint8_t scalar[32],
                     const uint8_t u_in[32]);
void umbravox_x25519_base(uint8_t out[32], const uint8_t scalar[32]);

void umbravox_x25519(uint8_t out[32],
                     const uint8_t scalar[32],
                     const uint8_t u_in[32]) {
    Hacl_Curve25519_51_scalarmult(out, (uint8_t *)scalar, (uint8_t *)u_in);
}

void umbravox_x25519_base(uint8_t out[32], const uint8_t scalar[32]) {
    Hacl_Curve25519_51_secret_to_public(out, (uint8_t *)scalar);
}
