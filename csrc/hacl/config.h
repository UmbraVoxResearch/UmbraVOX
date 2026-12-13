/* SPDX-License-Identifier: Apache-2.0
 * UmbraVOX HACL* EverCrypt configuration — x86-64.
 *
 * Written for the UmbraVOX project (upstream HACL* has no config.h of its own).
 * These compile-time flags only enable code paths; what runs is decided at
 * runtime by EverCrypt_AutoConfig2's cpuid probes.
 *
 * M40.87: AES-256-GCM is no longer HACL* (EverCrypt, Vale) code.  It is UmbraVOX's
 * own C, extracted by KaRaMeL from the verified Low* implementation
 * (csrc/extracted, scripts/fstar-extract.sh), and needs none of the flags
 * below.  The EverCrypt files kept here serve ChaCha20-Poly1305 only.
 */
#ifndef UMBRAVOX_EVERCRYPT_CONFIG_H
#define UMBRAVOX_EVERCRYPT_CONFIG_H

/* Architecture: x86-64 */
#define TARGET_ARCHITECTURE TARGET_ARCHITECTURE_ID_X64

/* SSE intrinsics: required by Hacl_AEAD_Chacha20Poly1305_Simd128 and
 * Hacl_MAC_Poly1305_Simd128.  Runtime use is gated by EverCrypt_AutoConfig2. */
#define HACL_CAN_COMPILE_VEC128 1

/* EverCrypt's cpuid probes (named HACL_CAN_COMPILE_VALE upstream).
 *
 * What the flag does today (M40.87): EverCrypt_AutoConfig2_init wraps all of
 * its cpuid probes in #if HACL_CAN_COMPILE_VALE, and the ChaCha20-Poly1305
 * dispatch reads the AVX2/AVX flags those probes set (cpuid-x86_64-linux.S).
 * The flag therefore stays defined on Linux.  It enables no AES-GCM code:
 * Vale.c, EverCrypt_AEAD.c and aesgcm-x86_64-*.S are removed from the tree.
 * On macOS there is no cpuid object; UmbraVox.cabal defines the flag to 0 there,
 * so no probe runs and ChaCha20-Poly1305 takes its scalar path.
 *
 * History of the flag in this tree, kept because it is a security-fix record:
 *
 * Finding:       AES-256-GCM via EverCrypt always returned UnsupportedAlgorithm
 *                (rc=1) at runtime, crashing the Double Ratchet encrypt/decrypt
 *                path. EverCrypt_AEAD_encrypt_expand_aes256_gcm wraps its ENTIRE
 *                body (and EverCrypt_AutoConfig2_init's cpuid probes) in
 *                #if HACL_CAN_COMPILE_VALE; with the flag undefined the function
 *                degenerated to an unconditional `return UnsupportedAlgorithm`.
 * Vulnerability: The M38.2 EverCrypt AES-256-GCM interim-production wiring was
 *                inert — the verified Vale AES-NI assembly (aesgcm-x86_64-*.S,
 *                cpuid-x86_64-*.S, already in cabal asm-sources and built with
 *                -maes -mpclmul -mavx2) was linked but never reachable, so
 *                AES-256-GCM was non-functional on every CPU.
 * Fix:           Define HACL_CAN_COMPILE_VALE to enable the verified Vale AES-GCM
 *                dispatch and the AutoConfig2 cpuid capability probes. Actual use
 *                remains runtime-gated by check_aesni/has_pclmulqdq/has_avx.
 * Verified:      Double Ratchet basic encrypt/decrypt suite passes in-VM; full
 *                ./uv test all green on an AES-NI host. AES-NI was still
 *                required at runtime (no portable fallback).
 * Superseded:    M40.87 removed that path.  The runtime AES-256-GCM is the
 *                portable, F*-verified, KaRaMeL-extracted C in csrc/extracted;
 *                it has one code path for every CPU (no cpuid dispatch).
 */
#ifndef HACL_CAN_COMPILE_VALE
#define HACL_CAN_COMPILE_VALE 1
#endif

/* AVX2 (VEC256): required by Hacl_AEAD_Chacha20Poly1305_Simd256 and Hacl_MAC_Poly1305_Simd256.
 * Runtime use is gated by EverCrypt_AutoConfig2 (CPU capability check). */
#define HACL_CAN_COMPILE_VEC256 1

#endif /* UMBRAVOX_EVERCRYPT_CONFIG_H */
