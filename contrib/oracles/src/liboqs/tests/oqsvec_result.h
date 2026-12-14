// SPDX-License-Identifier: MIT

/* UVX-SEC-001: versioned structured result contract of the liboqs vector
 * tools (tests/vectors_kem.c and tests/vectors_sig.c).
 *
 * Invoked as
 *
 *     vectors_kem --result-v1 algname testname [testargs]
 *     vectors_sig --result-v1 algname testname [testargs]
 *
 * a tool prints what it printed before and, as the LAST line of stdout,
 * exactly one machine-readable record of what actually happened:
 *
 *     OQSVEC v=1 alg=<alg> op=<op> outcome=<OUTCOME> reason=<REASON> \
 * compare=<match|mismatch|not_requested> complete=<0|1>
 *
 * The record reports the observed result, never the caller's expectation.
 * It is written once, by the normal exit path, after every other output.
 * A process that dies (signal, sanitizer abort, kill) therefore leaves no
 * record, and a record cannot precede a later crash.  The exit code is the
 * number of the outcome (OQSVEC_EXIT_*).  An argument that is not a plain
 * identifier is reported as "-".
 *
 * Outcomes (UVX-SEC-001 directive, section 8.2):
 *   OPERATION_SUCCESS        the operation ran and completed
 *   KNOWN_ANSWER_MISMATCH    it ran, but its output differs from the
 *                            expected value supplied by the caller
 *   CRYPTOGRAPHIC_REJECTION  verification ran and rejected the signature
 *   STRUCTURAL_REJECTION     the input was refused before the operation:
 *                            argument length or encoding, the FIPS 203 key
 *                            checks of the tool, or an API that refused it
 *   UNSUPPORTED_OPERATION    the algorithm is not compiled in
 *   INVALID_TEST_INVOCATION  the arguments do not name a runnable test
 *   INTERNAL_ERROR           allocation failure or an API failure on an
 *                            input that passed every check
 * UNEXPECTED_ACCEPTANCE is a conclusion of the supervising harness (an
 * operation succeeded where the vector required a rejection); no tool
 * emits it.
 *
 * complete=1 means the library call of the requested operation was reached
 * and returned; complete=0 means the request ended before that call.  The
 * only operation without a library call is KEM modOverflow, which runs the
 * tool's own FIPS 203 section 7.2 check of the encapsulation key and is
 * complete once that check has returned.
 *
 * compare=match|mismatch is set only when the caller supplied the expected
 * value of the operation's output; it is then compared.  compare=
 * not_requested means there was nothing to compare.  A mismatch is always
 * the outcome KNOWN_ANSWER_MISMATCH.
 *
 * Every argument is validated before anything is executed: its text must be
 * well-formed hexadecimal of exactly the length the algorithm requires, or
 * the result is STRUCTURAL_REJECTION with the reason ARG_HEX (odd length or
 * a non-hexadecimal character) or ARG_LENGTH_<argument>.  An expected value
 * that a caller omits is absent (a NULL pointer in the tool): nothing is
 * invented in its place and the operation runs for completion only.
 *
 * KEM operations and their reason codes:
 *   keyGen seed [ek dk]   OPERATION_SUCCESS, or KNOWN_ANSWER_MISMATCH
 *                         KEYGEN_OUTPUT; INTERNAL_ERROR API_FAILURE or
 *                         GENERATED_KEY_CHECK (the generated keys fail the
 *                         tool's FIPS 203 checks)
 *   encDecAFT m ek [k c]  STRUCTURAL_REJECTION PUBLIC_KEY_MODULUS_CHECK
 *                         (the tool's section 7.2 check rejects ek before
 *                         the library is called), OPERATION_SUCCESS, or
 *                         KNOWN_ANSWER_MISMATCH ENCAPSULATION_OUTPUT
 *   encDecVAL dk c [k]    STRUCTURAL_REJECTION DECAPSULATION_KEY_HASH_CHECK
 *                         (section 7.3 check of the tool) or INTERNAL_ERROR
 *                         API_FAILURE (OQS_KEM_decaps returned an error), otherwise
 *                         as
 *                         above with KNOWN_ANSWER_MISMATCH SHARED_SECRET
 *   strcmp seed ek c [k]  key generation then decapsulation with the
 *                         generated keys; KNOWN_ANSWER_MISMATCH KEYGEN_OUTPUT
 *                         or SHARED_SECRET
 *   modOverflow ek        STRUCTURAL_REJECTION PUBLIC_KEY_MODULUS_CHECK
 *                         when ek does not re-encode to itself, otherwise
 *                         OPERATION_SUCCESS NONE
 * FIPS 203 implicit rejection is not an API error: a decapsulation whose
 * ciphertext check fails returns a shared secret and OQS_SUCCESS, so such a
 * vector is OPERATION_SUCCESS and, with an expected secret, a comparison.
 *
 * The legacy invocation without --result-v1 keeps its stdout format and its
 * EXIT_SUCCESS / EXIT_FAILURE contract.
 */

#ifndef OQSVEC_RESULT_H
#define OQSVEC_RESULT_H

#include <stdbool.h>
#include <stdio.h>
#include <string.h>

#include <oqs/oqs.h>

#define OQSVEC_VERSION 1
#define OQSVEC_PREFIX "OQSVEC "

/* Exit codes of --result-v1 mode: one per outcome, in this order. */
enum {
	OQSVEC_EXIT_OPERATION_SUCCESS = 0,
	OQSVEC_EXIT_KNOWN_ANSWER_MISMATCH = 1,
	OQSVEC_EXIT_CRYPTOGRAPHIC_REJECTION = 2,
	OQSVEC_EXIT_STRUCTURAL_REJECTION = 3,
	OQSVEC_EXIT_UNSUPPORTED_OPERATION = 4,
	OQSVEC_EXIT_INVALID_TEST_INVOCATION = 5,
	OQSVEC_EXIT_INTERNAL_ERROR = 6
};

/* Reason codes, by outcome.  The tools report them as strings; this
 * table is the reference copy of the table in wycheproof_outcome.py, whose
 * regression test checks that the two are identical. */
#define OQSVEC_REASON_ALGORITHM_NOT_ENABLED                      "ALGORITHM_NOT_ENABLED"
#define OQSVEC_REASON_ALLOCATION                                 "ALLOCATION"
#define OQSVEC_REASON_API_FAILURE                                "API_FAILURE"
#define OQSVEC_REASON_ARG_COUNT                                  "ARG_COUNT"
#define OQSVEC_REASON_ARG_HEX                                    "ARG_HEX"
#define OQSVEC_REASON_ARG_LENGTH_C                               "ARG_LENGTH_C"
#define OQSVEC_REASON_ARG_LENGTH_CTX                             "ARG_LENGTH_CTX"
#define OQSVEC_REASON_ARG_LENGTH_DK                              "ARG_LENGTH_DK"
#define OQSVEC_REASON_ARG_LENGTH_EK                              "ARG_LENGTH_EK"
#define OQSVEC_REASON_ARG_LENGTH_K                               "ARG_LENGTH_K"
#define OQSVEC_REASON_ARG_LENGTH_M                               "ARG_LENGTH_M"
#define OQSVEC_REASON_ARG_LENGTH_PK                              "ARG_LENGTH_PK"
#define OQSVEC_REASON_ARG_LENGTH_RND                             "ARG_LENGTH_RND"
#define OQSVEC_REASON_ARG_LENGTH_SEED                            "ARG_LENGTH_SEED"
#define OQSVEC_REASON_ARG_LENGTH_SIG                             "ARG_LENGTH_SIG"
#define OQSVEC_REASON_ARG_LENGTH_SK                              "ARG_LENGTH_SK"
#define OQSVEC_REASON_ARG_VALUE                                  "ARG_VALUE"
#define OQSVEC_REASON_CONTRADICTORY_RESULT                       "CONTRADICTORY_RESULT"
#define OQSVEC_REASON_DECAPSULATION_KEY_HASH_CHECK               "DECAPSULATION_KEY_HASH_CHECK"
#define OQSVEC_REASON_ENCAPSULATION_OUTPUT                       "ENCAPSULATION_OUTPUT"
#define OQSVEC_REASON_GENERATED_KEY_CHECK                        "GENERATED_KEY_CHECK"
#define OQSVEC_REASON_KEYGEN_OUTPUT                              "KEYGEN_OUTPUT"
#define OQSVEC_REASON_NONE                                       "NONE"
#define OQSVEC_REASON_NO_RESULT_SET                              "NO_RESULT_SET"
#define OQSVEC_REASON_NULL_INPUT                                 "NULL_INPUT"
#define OQSVEC_REASON_OPERATION_NOT_SUPPORTED_FOR_ALGORITHM      "OPERATION_NOT_SUPPORTED_FOR_ALGORITHM"
#define OQSVEC_REASON_OPERATION_UNKNOWN                          "OPERATION_UNKNOWN"
#define OQSVEC_REASON_PUBLIC_KEY_MODULUS_CHECK                   "PUBLIC_KEY_MODULUS_CHECK"
#define OQSVEC_REASON_SHARED_SECRET                              "SHARED_SECRET"
#define OQSVEC_REASON_SIGNATURE                                  "SIGNATURE"
#define OQSVEC_REASON_VERIFY_REJECTED                            "VERIFY_REJECTED"

/* Comparison status. */
enum {
	OQSVEC_COMPARE_NOT_REQUESTED = 0,
	OQSVEC_COMPARE_MATCH = 1,
	OQSVEC_COMPARE_MISMATCH = 2
};

static bool oqsvec_structured = false;
static const char *oqsvec_outcome = "INTERNAL_ERROR";
static const char *oqsvec_reason = "NO_RESULT_SET";
static int oqsvec_compare = OQSVEC_COMPARE_NOT_REQUESTED;
static bool oqsvec_executed = false;

/* Record the observed result.  Every path sets it explicitly; the default
 * above makes a path that forgets to do so fail instead of passing. */
static void oqsvec_result(const char *outcome, const char *reason) {
	oqsvec_outcome = outcome;
	oqsvec_reason = reason;
}

static void oqsvec_set_compare(int compare) {
	oqsvec_compare = compare;
}

/* The caller supplied the expected output and the operation produced a
 * different one. */
static void oqsvec_mismatch(const char *reason) {
	oqsvec_result("KNOWN_ANSWER_MISMATCH", reason);
	oqsvec_set_compare(OQSVEC_COMPARE_MISMATCH);
}

/* Only an identifier reaches the record, so it stays one parseable line. */
static const char *oqsvec_token(const char *s) {
	const char *p;
	if (s == NULL) {
		return "-";
	}
	for (p = s; *p != '\0'; p++) {
		if (!(('A' <= *p && *p <= 'Z') || ('a' <= *p && *p <= 'z') ||
		      ('0' <= *p && *p <= '9') || *p == '_' || *p == '-' || *p == '.')) {
			return "-";
		}
	}
	return s;
}

static int oqsvec_exit_code(const char *outcome) {
	static const char *const names[] = {
		"OPERATION_SUCCESS",
		"KNOWN_ANSWER_MISMATCH",
		"CRYPTOGRAPHIC_REJECTION",
		"STRUCTURAL_REJECTION",
		"UNSUPPORTED_OPERATION",
		"INVALID_TEST_INVOCATION",
		"INTERNAL_ERROR"
	};
	size_t i;
	for (i = 0; i < sizeof(names) / sizeof(names[0]); i++) {
		if (0 == strcmp(outcome, names[i])) {
			return (int) i;
		}
	}
	return OQSVEC_EXIT_INTERNAL_ERROR;
}

static const char *oqsvec_compare_name(void) {
	switch (oqsvec_compare) {
	case OQSVEC_COMPARE_MATCH:
		return "match";
	case OQSVEC_COMPARE_MISMATCH:
		return "mismatch";
	default:
		return "not_requested";
	}
}

/* Write the single record and return the exit code of its outcome. */
static int oqsvec_emit(const char *alg, const char *op) {
	int code = oqsvec_exit_code(oqsvec_outcome);
	printf("%sv=%d alg=%s op=%s outcome=%s reason=%s compare=%s complete=%d\n",
	       OQSVEC_PREFIX, OQSVEC_VERSION, oqsvec_token(alg), oqsvec_token(op),
	       oqsvec_outcome, oqsvec_reason, oqsvec_compare_name(),
	       oqsvec_executed ? 1 : 0);
	fflush(stdout);
	return code;
}

/* Argument handling, shared by both tools.  `text` is the argument as
 * given on the command line and is NULL for an omitted optional argument,
 * which is accepted without a buffer.  A rejected argument sets rc = OQS_ERROR
 * and jumps to the tool's cleanup label; the legacy invocation then exits
 * with EXIT_FAILURE as it always did for a bad length. */
#define OQSVEC_ALLOC(text, len, bytes) \
	do { \
		(bytes) = ((text) != NULL) ? OQS_MEM_malloc(len) : NULL; \
		if ((text) != NULL && (bytes) == NULL) { \
			oqsvec_result("INTERNAL_ERROR", "ALLOCATION"); \
			rc = OQS_ERROR; \
			goto cleanup; \
		} \
	} while (0)

#define OQSVEC_HEXDEC(text, bytes) \
	do { \
		if ((text) != NULL && !hexStringToByteArray((text), (bytes))) { \
			oqsvec_result("STRUCTURAL_REJECTION", "ARG_HEX"); \
			rc = OQS_ERROR; \
			goto cleanup; \
		} \
	} while (0)

#define OQSVEC_LENCHK(text, want_hex, arg) \
	do { \
		if ((text) != NULL && strlen(text) != (want_hex)) { \
			oqsvec_result("STRUCTURAL_REJECTION", "ARG_LENGTH_" arg); \
			rc = OQS_ERROR; \
			goto cleanup; \
		} \
	} while (0)

/* Text of any length that must be whole bytes (message, context). */
#define OQSVEC_EVENCHK(text) \
	do { \
		if ((text) != NULL && strlen(text) % 2 != 0) { \
			oqsvec_result("STRUCTURAL_REJECTION", "ARG_HEX"); \
			rc = OQS_ERROR; \
			goto cleanup; \
		} \
	} while (0)

/* One argument, completely: length, buffer, decoding. */
#define OQSVEC_ARG(text, len, bytes, arg) \
	do { \
		OQSVEC_LENCHK((text), 2 * (len), arg); \
		OQSVEC_ALLOC((text), (len), (bytes)); \
		OQSVEC_HEXDEC((text), (bytes)); \
	} while (0)

#endif /* OQSVEC_RESULT_H */
