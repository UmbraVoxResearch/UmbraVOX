/* SPDX-License-Identifier: Apache-2.0
 * UmbraVOX HACL* configuration: portable C only.
 *
 * Written for the UmbraVOX project (upstream HACL* has no config.h of its own).
 * Included through __has_include by Lib_Memzero0.c and lib_intrinsics.h.
 *
 * M36E.3 (decision D06-C, condition C2, 2026-12-15): every HACL* file still in
 * the runtime is portable C with one code path.  The EverCrypt dispatch, its
 * cpuid probe (cpuid-x86_64-linux.S) and the SIMD128/AVX2 units of ChaCha20,
 * Poly1305 and ChaCha20-Poly1305 are removed from the tree, and with them the
 * flags this file used to define (TARGET_ARCHITECTURE, HACL_CAN_COMPILE_VEC128,
 * HACL_CAN_COMPILE_VEC256, HACL_CAN_COMPILE_VALE).  It defines none now:
 * nothing left reads them, and scripts/check-isa-baseline.sh fails on an AVX
 * instruction or a cpuid in any object.
 *
 * M40.87: AES-256-GCM is no longer HACL* (EverCrypt, Vale) code.  It is UmbraVOX's
 * own C, extracted by KaRaMeL from the verified Low* implementation
 * (csrc/extracted, scripts/fstar-extract.sh).
 *
 * History of HACL_CAN_COMPILE_VALE in this tree, kept because it is a security-fix record:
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
#ifndef UMBRAVOX_HACL_CONFIG_H
#define UMBRAVOX_HACL_CONFIG_H

#endif /* UMBRAVOX_HACL_CONFIG_H */
