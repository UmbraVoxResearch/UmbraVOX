/* Third-party: HACL* (hacl-star/hacl-star commit 504c298, MIT/Apache-2.0)
 * Formally verified C extracted from F* Low* via KaRaMeL by Microsoft Research and Inria.
 * Portable ChaCha20-Poly1305 (Hacl_AEAD_Chacha20Poly1305): one code path on
 * every CPU, no SIMD, no cpuid dispatch.  This bridge connects it to the
 * UmbraVOX FFI (INTERIM PRODUCTION, decision D06-C; our own extraction
 * replaces it after the MVP, TODO M36E.BF.4).
 * See contrib/oracles/THIRD_PARTY_LICENSES.md and csrc/hacl/README.md.
 *
 * Finding    M38.4.1 — ChaChaPoly.hs called reference Haskell poly1305/chacha20Block
 *            implementations internally (NOT constant-time), missed during M38.4 because
 *            ChaChaPoly is a composition layer and not a direct Crypto.* importer.
 * Fix:       Bridge HACL* ChaCha20-Poly1305 (F*-proved, formally CT by type system)
 *            via unsafePerformIO in ChaChaPoly.hs, removing all reference Haskell crypto.
 *
 * M36E.3 (D06-C condition C2, 2026-12-15): this bridge called
 * EverCrypt_Chacha20Poly1305, whose dispatch chose a scalar, SIMD128 or AVX2
 * implementation at runtime from EverCrypt_AutoConfig2's cpuid probes.  It
 * now calls the portable Hacl_AEAD_Chacha20Poly1305 directly; the EverCrypt
 * dispatch, the SIMD/AVX2 translation units and the cpuid probe are removed
 * from the tree (scripts/check-isa-baseline.sh keeps them removed).
 */

/* Bridge: HACL* portable ChaCha20-Poly1305 → UmbraVOX FFI interface.
 *
 * API exposed to Haskell (src/UmbraVox/Crypto/ChaChaPoly.hs):
 *
 *   int umbravox_chacha20poly1305_link_probe(void);
 *   Returns 1 to confirm linkage.
 *
 *   void umbravox_chacha20poly1305_encrypt(
 *       const uint8_t *key,                       // 32 bytes
 *       const uint8_t *nonce,                     // 12 bytes
 *       const uint8_t *aad,     uint32_t aad_len,
 *       const uint8_t *plain,   uint32_t pt_len,
 *       uint8_t *cipher_out,                      // pt_len bytes, caller-allocated
 *       uint8_t *tag_out                          // 16 bytes, caller-allocated
 *   );
 *
 *   uint32_t umbravox_chacha20poly1305_decrypt(
 *       const uint8_t *key,                       // 32 bytes
 *       const uint8_t *nonce,                     // 12 bytes
 *       const uint8_t *aad,       uint32_t aad_len,
 *       const uint8_t *ciphertext, uint32_t ct_len,
 *       const uint8_t *tag,                       // 16 bytes
 *       uint8_t *plain_out                        // ct_len bytes, caller-allocated
 *   );
 *   Returns 0 on success, 1 on authentication failure (plain_out is then left
 *   unchanged by HACL*).
 *
 * HACL* takes non-const uint8_t* pointers; casts are safe: neither the key,
 * nonce, aad, nor plaintext/ciphertext input buffers are mutated.
 */

#include "Hacl_AEAD_Chacha20Poly1305.h"
#include <stdint.h>
#include <stddef.h>

int
umbravox_chacha20poly1305_link_probe(void)
{
    return 1;
}

void
umbravox_chacha20poly1305_encrypt(
    const uint8_t *key,
    const uint8_t *nonce,
    const uint8_t *aad,   uint32_t aad_len,
    const uint8_t *plain, uint32_t pt_len,
    uint8_t *cipher_out,
    uint8_t *tag_out
)
{
    Hacl_AEAD_Chacha20Poly1305_encrypt(
        cipher_out,
        tag_out,
        (uint8_t *)(uintptr_t) plain, pt_len,
        (uint8_t *)(uintptr_t) aad,   aad_len,
        (uint8_t *)(uintptr_t) key,
        (uint8_t *)(uintptr_t) nonce
    );
}

uint32_t
umbravox_chacha20poly1305_decrypt(
    const uint8_t *key,
    const uint8_t *nonce,
    const uint8_t *aad,        uint32_t aad_len,
    const uint8_t *ciphertext, uint32_t ct_len,
    const uint8_t *tag,
    uint8_t *plain_out
)
{
    return Hacl_AEAD_Chacha20Poly1305_decrypt(
        plain_out,
        (uint8_t *)(uintptr_t) ciphertext, ct_len,
        (uint8_t *)(uintptr_t) aad,        aad_len,
        (uint8_t *)(uintptr_t) key,
        (uint8_t *)(uintptr_t) nonce,
        (uint8_t *)(uintptr_t) tag
    );
}
