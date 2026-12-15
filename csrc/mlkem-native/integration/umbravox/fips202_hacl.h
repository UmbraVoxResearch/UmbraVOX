/* SPDX-License-Identifier: Apache-2.0 */
/*
 * FIPS 202 for mlkem-native on HACL*'s portable SHA-3 (csrc/hacl/
 * Hacl_Hash_SHA3.c, already a runtime file).  Selected by
 * MLK_CONFIG_FIPS202_CUSTOM_HEADER in mlkem_native_config.h; with
 * MLK_CONFIG_SERIAL_FIPS202_ONLY mlkem-native needs only these seven names.
 *
 * SHAKE128 is incremental: absorb once, then squeeze whole 168-byte blocks.
 * HACL* exposes exactly that shape (absorb_nblocks for the full blocks,
 * absorb_final for the padded remainder, squeeze_nblocks, which outputs a
 * block and then permutes), so the state is HACL*'s uint64_t[25].
 *
 * Lengths: every input here is an ML-KEM-768 buffer (at most 32 + 1088
 * bytes, J's input), far below 2^32, so the uint32_t of the HACL* interface
 * cannot truncate.  HACL* takes non-const pointers but does not write its
 * inputs, hence the casts.
 */
#ifndef UMBRAVOX_MLKEM_FIPS202_HACL_H
#define UMBRAVOX_MLKEM_FIPS202_HACL_H

#include <stddef.h>
#include <stdint.h>
#include <string.h>

#include "Hacl_Hash_SHA3.h"

#define UMBRAVOX_SHAKE128_RATE 168

/* The rate names mlkem-native's sources expect from a FIPS 202 header
 * (symmetric.h: MLK_XOF_RATE is SHAKE128_RATE), as its own fips202.h and
 * liboqs' shim define them.  FIPS 202: rate = 1600 - 2*capacity bits. */
#define SHAKE128_RATE 168
#define SHAKE256_RATE 136
#define SHA3_256_RATE 136
#define SHA3_512_RATE 72

typedef struct
{
  uint64_t s[25];
} mlk_shake128ctx;

/* csrc/secure_zero.c */
void umbravox_secure_zero(void *ptr, size_t len);

static inline void mlk_shake128_init(mlk_shake128ctx *ctx)
{
  memset(ctx->s, 0, sizeof ctx->s);
}

static inline void mlk_shake128_absorb_once(mlk_shake128ctx *ctx,
                                            const uint8_t *input, size_t inlen)
{
  Hacl_Hash_SHA3_shake128_absorb_nblocks(ctx->s, (uint8_t *)input,
                                         (uint32_t)inlen);
  Hacl_Hash_SHA3_shake128_absorb_final(ctx->s, (uint8_t *)input,
                                       (uint32_t)inlen);
}

static inline void mlk_shake128_squeezeblocks(uint8_t *output, size_t nblocks,
                                              mlk_shake128ctx *ctx)
{
  Hacl_Hash_SHA3_shake128_squeeze_nblocks(
      ctx->s, output, (uint32_t)(nblocks * UMBRAVOX_SHAKE128_RATE));
}

static inline void mlk_shake128_release(mlk_shake128ctx *ctx)
{
  umbravox_secure_zero(ctx->s, sizeof ctx->s);
}

static inline void mlk_shake256(uint8_t *output, size_t outlen,
                                const uint8_t *input, size_t inlen)
{
  Hacl_Hash_SHA3_shake256(output, (uint32_t)outlen, (uint8_t *)input,
                          (uint32_t)inlen);
}

static inline void mlk_sha3_256(uint8_t *output, const uint8_t *input,
                                size_t inlen)
{
  Hacl_Hash_SHA3_sha3_256(output, (uint8_t *)input, (uint32_t)inlen);
}

static inline void mlk_sha3_512(uint8_t *output, const uint8_t *input,
                                size_t inlen)
{
  Hacl_Hash_SHA3_sha3_512(output, (uint8_t *)input, (uint32_t)inlen);
}

#endif /* UMBRAVOX_MLKEM_FIPS202_HACL_H */
