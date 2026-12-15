/* SPDX-License-Identifier: Apache-2.0
 *
 * Test-only (csrc/PROVENANCE.tsv role test-oracle).  PQClean's kem.c calls
 * randombytes() from its randomized entry points; the ML-KEM oracle tests
 * call only the *_derand entry points, with inputs they choose.  A call here
 * is therefore a test defect: abort instead of returning bytes, so it can
 * never pass silently.
 */
#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

int PQCLEAN_randombytes(uint8_t *output, size_t n);

int PQCLEAN_randombytes(uint8_t *output, size_t n)
{
    (void)output;
    (void)n;
    fputs("PQCLEAN_randombytes called: the ML-KEM oracle must use the derand entry points\n", stderr);
    abort();
}
