/* SPDX-License-Identifier: Apache-2.0 */
/*
 * UmbraVOX AES-256-GCM adapter (M40.87).
 *
 * The cryptography is NOT here.  It is the C that scripts/fstar-extract.sh
 * extracts with KaRaMeL from the Low* implementation in
 * test/evidence/formal-proofs/fstar/Impl.AES256GCM.*.fst, which the F* gate
 * (./uv verify) proves: functional correctness against the specification, and
 * the bounds and aliasing of every buffer access.  (That no branch nor memory
 * access of that code depends on secret data is by construction of the Low*
 * code, a reviewed property, not a theorem.)  The generated file is
 * csrc/extracted/Impl_AES256GCM_Api.c,
 * compiled as is, and csrc/extracted/MANIFEST.txt ties it to its sources.
 *
 * This adapter only:
 *   - keeps the C ABI that src/UmbraVox/Crypto/Generated/FFI/GCM.hs imports
 *     (unchanged since the EverCrypt wiring it replaces, M38.2);
 *   - supplies the scratch buffers of the verified interface on the stack,
 *     and wipes them before returning (the expanded key is secret);
 *   - gives zero-length inputs a valid stand-in pointer: the caller may pass
 *     NULL for an empty ByteString, and the verified code never reads or writes
 *     a buffer beyond its length.
 *
 * One code path for every CPU: no AES-NI, no PCLMULQDQ, no AVX, no cpuid
 * dispatch (T09).  scripts/check-isa-baseline.sh fails if the extracted object
 * contains such instructions.
 *
 * Return codes (the values the M38.2 bridge used, so no Haskell caller changes):
 *   0  success
 *   3  authentication failure (decrypt only): the output buffer is zeroed
 *   4  invalid IV length (only 12-byte nonces are implemented or accepted)
 */

#include "Impl_AES256GCM_Api.h"
#include <stddef.h>
#include <stdint.h>

/* csrc/secure_zero.c */
void umbravox_secure_zero(void *ptr, size_t len);

/* Scratch of the verified interface: rk is the expanded key (secret), the four
 * 16-byte blocks hold key-dependent state.  Sizes are the lengths the F* type
 * of Impl_AES256GCM_Api_aes256_gcm_encrypt demands. */
struct umbravox_aesgcm_scratch {
    uint32_t rk[60];
    uint8_t cb[16];
    uint8_t ks[16];
    uint8_t blk[16];
    uint8_t ek[16];
};

/* One byte per possibly-empty input, so that no two arguments alias. */
static uint8_t umbravox_aesgcm_empty_aad[1];
static uint8_t umbravox_aesgcm_empty_msg[1];

static uint8_t *umbravox_aesgcm_ptr(const uint8_t *p, uint32_t len, uint8_t *empty)
{
    return len != 0u ? (uint8_t *)(uintptr_t)p : empty;
}

int
umbravox_aes256gcm_encrypt(
    const uint8_t *key,
    const uint8_t *iv,  uint32_t iv_len,
    const uint8_t *aad, uint32_t aad_len,
    const uint8_t *plain, uint32_t plain_len,
    uint8_t *cipher_out,
    uint8_t *tag_out
)
{
    struct umbravox_aesgcm_scratch s;
    if (iv_len != 12u)
        return 4;
    Impl_AES256GCM_Api_aes256_gcm_encrypt(
        (uint8_t *)(uintptr_t)key,
        (uint8_t *)(uintptr_t)iv,
        umbravox_aesgcm_ptr(aad, aad_len, umbravox_aesgcm_empty_aad), aad_len,
        umbravox_aesgcm_ptr(plain, plain_len, umbravox_aesgcm_empty_msg), plain_len,
        cipher_out,
        tag_out,
        s.rk, s.cb, s.ks, s.blk, s.ek
    );
    umbravox_secure_zero(&s, sizeof(s));
    return 0;
}

int
umbravox_aes256gcm_decrypt(
    const uint8_t *key,
    const uint8_t *iv,  uint32_t iv_len,
    const uint8_t *aad, uint32_t aad_len,
    const uint8_t *cipher, uint32_t cipher_len,
    const uint8_t *tag,
    uint8_t *plain_out
)
{
    struct umbravox_aesgcm_scratch s;
    bool ok;
    if (iv_len != 12u)
        return 4;
    ok = Impl_AES256GCM_Api_aes256_gcm_decrypt(
        (uint8_t *)(uintptr_t)key,
        (uint8_t *)(uintptr_t)iv,
        umbravox_aesgcm_ptr(aad, aad_len, umbravox_aesgcm_empty_aad), aad_len,
        umbravox_aesgcm_ptr(cipher, cipher_len, umbravox_aesgcm_empty_msg), cipher_len,
        (uint8_t *)(uintptr_t)tag,
        plain_out,
        s.rk, s.cb, s.ks, s.blk, s.ek
    );
    umbravox_secure_zero(&s, sizeof(s));
    return ok ? 0 : 3;
}

int
umbravox_aesgcm_link_probe(void)
{
    return 1;
}
