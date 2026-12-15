/* SPDX-License-Identifier: Apache-2.0 */
/*
 * UmbraVOX SHA-256 adapter (D06-B, the second charter primitive extracted).
 *
 * The cryptography is NOT here.  It is the C that scripts/fstar-extract.sh
 * extracts with KaRaMeL from the Low* implementation in
 * test/evidence/formal-proofs/fstar/Impl.SHA256.*.fst, which the F* gate
 * (./uv verify) proves functionally correct against Spec.SHA256 (FIPS 180-4)
 * and memory safe.  (That no branch nor memory access of that code depends on
 * the message bytes is by construction of the Low* code, a reviewed property,
 * not a theorem; every branch depends on the length only.)  The generated file
 * is csrc/extracted/Impl_SHA256_Api.c, compiled as is, and
 * csrc/extracted/MANIFEST.txt ties it to its sources.
 *
 * This adapter only:
 *   - keeps the C ABI that src/UmbraVox/Crypto/Generated/FFI/SHA256.hs
 *     imports (sha256_hash, sha256_link_probe: unchanged since the HACL*
 *     bridge it replaces, csrc/hacl/bridge_sha256.c);
 *   - supplies the scratch of the verified interface on the stack and wipes
 *     it before returning (it holds message-derived state);
 *   - gives an empty message a valid stand-in pointer: the caller may pass
 *     NULL for an empty ByteString, and the verified code never reads a
 *     buffer beyond its length.
 *
 * Messages are at most 2^32 - 1 bytes long (the length is a uint32_t, as in
 * the verified interface); the Haskell wrapper refuses longer ones (len32,
 * src/UmbraVox/Crypto/FFILength.hs).  The output must not overlap the input:
 * the verified precondition requires disjoint buffers, and the Haskell
 * wrapper always writes the digest into a freshly allocated buffer.
 */

#include "Impl_SHA256_Api.h"
#include <stddef.h>
#include <stdint.h>

/* csrc/secure_zero.c */
void umbravox_secure_zero(void *ptr, size_t len);

/* Scratch of the verified interface: the sizes are the lengths the F* type of
 * Impl_SHA256_Api_sha256 demands. */
struct umbravox_sha256_scratch {
    uint32_t st[8];
    uint32_t ws[64];
    uint8_t last[128];
};

static uint8_t umbravox_sha256_empty_msg[1];

void
sha256_hash(uint8_t *output, const uint8_t *input, uint32_t input_len)
{
    struct umbravox_sha256_scratch s;
    uint8_t *msg = input_len != 0u ? (uint8_t *)(uintptr_t)input : umbravox_sha256_empty_msg;
    Impl_SHA256_Api_sha256(msg, input_len, output, s.st, s.ws, s.last);
    umbravox_secure_zero(&s, sizeof(s));
}

int
sha256_link_probe(void)
{
    return 1;
}
