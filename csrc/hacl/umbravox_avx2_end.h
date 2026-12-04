/* SPDX-License-Identifier: Apache-2.0 */
/*
 * umbravox_avx2_end.h — restore the compiler target options after an AVX2
 * translation unit opened with <umbravox_avx2_begin.h>.  Include this as the
 * last line of the source file.
 */
#ifndef UMBRAVOX_AVX2_END_H
#define UMBRAVOX_AVX2_END_H

#if defined(__x86_64__) && defined(__GNUC__)
#pragma GCC pop_options
#endif

#endif /* UMBRAVOX_AVX2_END_H */
