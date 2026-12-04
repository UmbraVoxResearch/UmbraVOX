/* SPDX-License-Identifier: Apache-2.0 */
/*
 * umbravox_avx2_begin.h — enable the AVX2 ISA for one translation unit.
 *
 * Include this as the FIRST include of a C source that implements an AVX2
 * (Vec256 / Simd256) primitive, and close the file with
 * <umbravox_avx2_end.h>.  Those sources inline the always_inline _mm256_*
 * helpers from <immintrin.h>, which GCC only permits when the AVX2 ISA is
 * enabled for the function being compiled.
 *
 * Why per translation unit and not cc-options: cabal applies cc-options to
 * every c-source of the package.  With -mavx/-mavx2 in the global cc-options
 * GCC auto-vectorized unrelated scalar code (HMAC, SHA-2, HKDF, the fiat
 * bridges), so the whole binary required AVX and every HMAC-SHA-512 FFI call
 * died with SIGILL on an AVX-less CPU (M40.46/M40.47).  cabal keeps the global
 * cc-options at the x86-64 SSE4.2 baseline; only the files that genuinely use
 * AVX2 intrinsics opt in here.
 *
 * Reachability is runtime-gated: EverCrypt dispatch consults
 * EverCrypt_AutoConfig2_has_vec256(), which requires AVX2 *and* OSXSAVE *and*
 * XCR0.YMM state before any code in such a unit can execute.
 *
 * The guards keep this a no-op on non-x86-64 targets and non-GNU compilers
 * (the wasm and Windows builds do not compile these sources at all).
 */
#ifndef UMBRAVOX_AVX2_BEGIN_H
#define UMBRAVOX_AVX2_BEGIN_H

#if defined(__x86_64__) && defined(__GNUC__)
#pragma GCC push_options
#pragma GCC target("avx2,avx,bmi,bmi2")
#endif

#endif /* UMBRAVOX_AVX2_BEGIN_H */
