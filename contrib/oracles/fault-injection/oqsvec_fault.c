/* SPDX-License-Identifier: Apache-2.0
 *
 * UVX-SEC-001: fault-injection control for the oracle assurance gate
 * (scripts/oracle-wycheproof.sh).
 *
 * The gate compiles this program twice: with AddressSanitizer,
 * UndefinedBehaviorSanitizer and LeakSanitizer, and without any sanitizer.
 * The harness regression test (wycheproof_outcome_selftest.py) runs both
 * through the same supervision as a native vector program and requires that
 * a real sanitizer report is detected and fails the operation, that the same
 * fault without a sanitizer leaves no trace (which is why the sanitized
 * builds exist), and that a clean run under the sanitizers is an ordinary
 * operation.
 *
 * The program is not part of liboqs and is never built into it.
 *
 * Usage: oqsvec_fault-<kind> --result-v1 <alg> <leak|uaf|ub|ok>
 * The operation name is the fault, exactly as the harness passes an operation
 * to a native vector program.  Any other argument count is an invocation error
 * (exit 5, no record).
 *   leak  allocates a block and loses it                (LeakSanitizer)
 *   uaf   writes into a freed heap block                (AddressSanitizer)
 *   ub    overflows a signed integer                    (UndefinedBehaviorSanitizer)
 *   ok    prints a well-formed record and exits 0
 *
 * Each fault is hidden from the compiler's own analysis (the release of the
 * block and the sizes are not visible at the fault), so the report comes
 * from the sanitizer runtime and not from a compile-time check: a store past
 * a block of known size is reported by the compiler's object-size check of
 * UndefinedBehaviorSanitizer before AddressSanitizer sees it.
 */

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/* The free happens where the compiler cannot see it: no -Wuse-after-free, and
 * nothing but the sanitizer's shadow memory knows the block is gone. */
static __attribute__((noinline, noipa)) void release(unsigned char *block) {
	free(block);
}

int main(int argc, char **argv) {
	const char *mode;
	const char *op;

	if (argc != 4 || strcmp(argv[1], "--result-v1") != 0) {
		fprintf(stderr, "usage: %s --result-v1 <alg> <leak|uaf|ub|ok>\n", argv[0]);
		return 5;
	}
	op = argv[3];
	mode = op;
	if (strcmp(mode, "leak") == 0) {
		unsigned char *block = (unsigned char *)malloc(4096);
		if (block == NULL) {
			return 6;
		}
		memset(block, (unsigned char)op[0], 4096); /* used: not optimised away */
		fprintf(stderr, "fault: a 4096-byte block is leaked\n");
		return 0;
	}
	if (strcmp(mode, "uaf") == 0) {
		unsigned char *table = (unsigned char *)malloc(4096);
		size_t index;
		if (table == NULL) {
			return 6;
		}
		memset(table, 0, 4096);
		release(table);
		/* Byte 32..4031: past the allocator's own bookkeeping in the freed
		 * block, so without a sanitizer nothing aborts and no trace is
		 * left; the write itself is the fault. */
		index = 32 + (size_t)((unsigned char)op[0] % 4000);
		table[index] = 1;
		fprintf(stderr, "fault: one byte was written into a freed 4096-byte heap block "
		        "(index %zu)\n", index);
		return 0;
	}
	if (strcmp(mode, "ub") == 0) {
		volatile int limit = 2147483647;
		int sum;
		sum = limit + (int)strlen(op); /* signed overflow: undefined behaviour */
		fprintf(stderr, "fault: the signed sum is %d\n", sum);
		return 0;
	}
	if (strcmp(mode, "ok") == 0) {
		printf("OQSVEC v=1 alg=%s op=%s outcome=OPERATION_SUCCESS reason=NONE "
		       "compare=not_requested complete=1\n", argv[2], op);
		return 0;
	}
	fprintf(stderr, "unknown fault mode %s\n", mode);
	return 5;
}
