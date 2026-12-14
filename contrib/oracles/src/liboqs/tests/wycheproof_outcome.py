#!/usr/bin/env python3
# SPDX-License-Identifier: MIT
"""Fail-closed supervision of the liboqs Wycheproof vector programs.

UmbraVOX local patch for UVX-SEC-001 (upstream liboqs revision f986aea,
``tests/test_wycheproof_vectors.py``).  The upstream harness read the exit
status and a few stderr strings of ``vectors_kem`` and ``vectors_sig`` and
treated any nonzero status of an invalid vector as a correct rejection.  A
crash, an abort, an external kill, a launch failure, an unrelated error or a
known-answer mismatch was therefore indistinguishable from the expected
result.

This module is the only code in this tree that starts those two programs for
Wycheproof testing.  It never reads an exit status as a verdict.  Every run is
judged through the versioned native outcome contract (``oqsvec_result.h``)::

    OQSVEC v=1 alg=<alg> op=<op> outcome=<outcome> reason=<reason>
           compare=<not_requested|match|mismatch> complete=<0|1>

printed once, as the last stdout line, with the process exit status equal to
the outcome number.  A verdict is reached only when all of the following hold:

* no sanitizer marker in stdout or stderr;
* the process terminated normally (not by signal, timeout or launch failure);
* the output decoded, exactly one record exists and it is the last line;
* the record is well formed, of a supported contract version, self-consistent
  and consistent with the exit status;
* the record names the algorithm and operation that were requested;
* the outcome matches the expectation derived from the vector.

Anything else raises :class:`AssuranceError`.  The module contains no
``assert`` statement, so optimisation (``python3 -O``) cannot disable a check.

Vector semantics (directive UVX-SEC-001 sections 8.3 to 8.5) are encoded in
:func:`plan_kem_vector`, :func:`plan_dsa_verify_vector` and
:func:`plan_dsa_sign_vector`.  Every vector of every supported group type is
executed; a vector whose class, flags or fields are not recognised fails with
``VECTOR_CLASSIFICATION`` / ``VECTOR_UNSUPPORTED`` / ``VECTOR_FIELD`` instead
of being skipped.  The ``evidence`` of each plan says what a pass proves:

``native_kat``         known-answer comparison against the vector;
``native_rejection``   the library rejected through signature verification;
``native_completion``  the library completed the operation (no expected value);
``tool_structural``    the vector program's own length or sanity check
                       rejected the input before the library was called.

Run ``python3 wycheproof_outcome.py --help`` for the command line.  The
regression tests are in ``wycheproof_outcome_selftest.py``.
"""

import argparse
import datetime
import hashlib
import json
import os
import re
import signal
import subprocess
import sys
import time

CONTRACT_VERSION = 1
REPORT_VERSION = 1
RECORD_PREFIX = "OQSVEC "

# Outcome -> process exit status, as in oqsvec_result.h (OQSVEC_EXIT_*).
EXIT_CODES = {
    "OPERATION_SUCCESS": 0,
    "KNOWN_ANSWER_MISMATCH": 1,
    "CRYPTOGRAPHIC_REJECTION": 2,
    "STRUCTURAL_REJECTION": 3,
    "UNSUPPORTED_OPERATION": 4,
    "INVALID_TEST_INVOCATION": 5,
    "INTERNAL_ERROR": 6,
}

# Every reason code the native programs can emit, by outcome.
REASONS = {
    "OPERATION_SUCCESS": {"NONE"},
    "KNOWN_ANSWER_MISMATCH": {"KEYGEN_OUTPUT", "ENCAPSULATION_OUTPUT", "SHARED_SECRET",
                              "SIGNATURE"},
    "CRYPTOGRAPHIC_REJECTION": {"VERIFY_REJECTED"},
    "STRUCTURAL_REJECTION": {"ARG_HEX", "ARG_LENGTH_SEED", "ARG_LENGTH_EK", "ARG_LENGTH_DK",
                             "ARG_LENGTH_C", "ARG_LENGTH_K", "ARG_LENGTH_M", "ARG_LENGTH_RND",
                             "ARG_LENGTH_PK", "ARG_LENGTH_SK", "ARG_LENGTH_SIG",
                             "ARG_LENGTH_CTX", "PUBLIC_KEY_MODULUS_CHECK",
                             "DECAPSULATION_KEY_HASH_CHECK"},
    "UNSUPPORTED_OPERATION": {"ALGORITHM_NOT_ENABLED"},
    "INVALID_TEST_INVOCATION": {"ARG_COUNT", "ARG_VALUE",
                                "OPERATION_NOT_SUPPORTED_FOR_ALGORITHM", "OPERATION_UNKNOWN"},
    "INTERNAL_ERROR": {"ALLOCATION", "NULL_INPUT", "API_FAILURE", "GENERATED_KEY_CHECK",
                       "CONTRADICTORY_RESULT", "NO_RESULT_SET"},
}

COMPARE_VALUES = ("not_requested", "match", "mismatch")

_TOKEN = r"(?:[A-Za-z0-9_.-]+|-)"
RECORD_RE = re.compile(
    r"OQSVEC v=([0-9]+) alg=(" + _TOKEN + r") op=(" + _TOKEN + r") outcome=(" + _TOKEN +
    r") reason=(" + _TOKEN + r") compare=(not_requested|match|mismatch) complete=([01])")
HEX_RE = re.compile(r"(?:[0-9a-fA-F]{2})*")

STATE_NORMAL = "NORMAL"
STATE_NONZERO = "NONZERO"
STATE_SIGNAL = "SIGNAL"
STATE_TIMEOUT = "TIMEOUT"
STATE_LAUNCH_FAILURE = "LAUNCH_FAILURE"
STATE_OUTPUT_FAILURE = "OUTPUT_FAILURE"

# A sanitizer report anywhere in the output of a native run is a failure of
# that run, whatever the record or the exit status says.
SANITIZER_MARKERS = (
    "ERROR: AddressSanitizer",
    "ERROR: LeakSanitizer",
    "ERROR: UndefinedBehaviorSanitizer",
    "ERROR: MemorySanitizer",
    "ERROR: ThreadSanitizer",
    "SUMMARY: AddressSanitizer",
    "SUMMARY: LeakSanitizer",
    "SUMMARY: UndefinedBehaviorSanitizer",
    "SUMMARY: MemorySanitizer",
    "SUMMARY: ThreadSanitizer",
    "AddressSanitizer:DEADLYSIGNAL",
    "LeakSanitizer: detected memory leaks",
    "UndefinedBehaviorSanitizer:undefined-behavior",
    "runtime error:",
    "SEGV on unknown address",
    "deadly signal",
)

# Sanitizer options are fixed for every child process.  The configuration
# cannot replace them: detect_leaks=0, halt_on_error=0, suppressions and the
# like are exactly how a sanitizer finding gets hidden.
SANITIZER_ENVIRONMENT = ("ASAN_OPTIONS", "LSAN_OPTIONS", "UBSAN_OPTIONS", "MSAN_OPTIONS",
                         "TSAN_OPTIONS")
CHILD_SANITIZER_ENVIRONMENT = {
    "ASAN_OPTIONS": "halt_on_error=1:detect_leaks=1",
    "UBSAN_OPTIONS": "halt_on_error=1:print_stacktrace=1",
}

DEFAULT_TIMEOUT = 120.0
TIMEOUT_VARIABLE = "OQS_WYCHEPROOF_TIMEOUT"
REAP_SECONDS = 30.0
# A run that keeps timing out is stopped: every vector after it would time out
# too, and the report says so instead of spending hours.
MAX_TIMEOUTS = 3


class AssuranceError(Exception):
    """A test, a vector or the infrastructure failed.  Never caught as a pass."""

    def __init__(self, code, message):
        Exception.__init__(self, message)
        self.code = code
        self.message = message

    def __str__(self):
        return "[%s] %s" % (self.code, self.message)


# ---------------------------------------------------------------------------
# Subprocess supervision
# ---------------------------------------------------------------------------

class NativeRun(object):
    """What a native process actually did.  Never a verdict by itself."""

    __slots__ = ("state", "exit", "stdout", "stderr", "duration", "command", "detail")


def child_environment(extra=None):
    """A minimal environment for a native test process."""

    environment = {}
    for name in ("PATH", "HOME", "TMPDIR"):
        value = os.environ.get(name)
        if value:
            environment[name] = value
    environment.setdefault("PATH", "/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin")
    environment["LC_ALL"] = "C"
    environment.update(CHILD_SANITIZER_ENVIRONMENT)
    for name, value in sorted((extra or {}).items()):
        if name in SANITIZER_ENVIRONMENT:
            raise AssuranceError("ENV_OVERRIDE",
                                 "refusing to override %s for a native test process" % name)
        if not isinstance(value, str):
            raise AssuranceError("ARGUMENT", "environment value of %s is not a string" % name)
        environment[name] = value
    return environment


def _timeout_value(timeout, where):
    if isinstance(timeout, bool) or not isinstance(timeout, (int, float)):
        raise AssuranceError("ARGUMENT", "%s: timeout must be a number of seconds" % where)
    seconds = float(timeout)
    if not (seconds > 0.0) or seconds == float("inf"):
        raise AssuranceError("ARGUMENT", "%s: timeout must be finite and positive, got %r"
                             % (where, timeout))
    return seconds


def _terminate_group(process):
    """SIGKILL the whole process group of `process` (it is the group leader)."""

    try:
        os.killpg(process.pid, signal.SIGKILL)
    except OSError:
        try:
            process.kill()
        except OSError:
            pass


def run_native(command, timeout, env_extra=None, where="native test process"):
    """Run `command` and report what happened.  The caller judges the result.

    `command` is a list (never a shell string).  The child gets no stdin and a
    controlled environment, runs in its own process group, and is killed with
    that whole group and reaped when `timeout` seconds elapse.
    """

    if isinstance(command, (str, bytes)) or not isinstance(command, (list, tuple)) or not command:
        raise AssuranceError("ARGUMENT", "%s: command must be a non-empty list" % where)
    for part in command:
        if not isinstance(part, str) or "\x00" in part:
            raise AssuranceError("ARGUMENT", "%s: command parts must be strings without NUL" % where)
    seconds = _timeout_value(timeout, where)
    started = time.monotonic()
    run = NativeRun()
    run.state = STATE_LAUNCH_FAILURE
    run.exit = None
    run.stdout = ""
    run.stderr = ""
    run.detail = ""
    run.command = list(command)
    try:
        environment = child_environment(env_extra)
        process = subprocess.Popen(command, stdin=subprocess.DEVNULL, stdout=subprocess.PIPE,
                                   stderr=subprocess.PIPE, env=environment,
                                   start_new_session=True)
    except OSError as error:
        run.detail = "%s: %s" % (type(error).__name__, error)
        run.duration = time.monotonic() - started
        return run

    timed_out = False
    try:
        out, err = process.communicate(timeout=seconds)
    except subprocess.TimeoutExpired:
        timed_out = True
        _terminate_group(process)
        try:
            out, err = process.communicate(timeout=REAP_SECONDS)
        except subprocess.TimeoutExpired:
            out, err = b"", b""
            run.detail = "not reaped within %.0f s of SIGKILL" % REAP_SECONDS
            for stream in (process.stdout, process.stderr):
                if stream is not None:
                    stream.close()
    except BaseException:
        _terminate_group(process)
        raise
    run.duration = time.monotonic() - started
    run.exit = process.returncode
    if timed_out:
        run.state = STATE_TIMEOUT
    elif run.exit == 0:
        run.state = STATE_NORMAL
    elif run.exit is not None and run.exit > 0:
        run.state = STATE_NONZERO
    else:
        run.state = STATE_SIGNAL
    try:
        run.stdout = out.decode("utf-8", "strict")
        run.stderr = err.decode("utf-8", "strict")
    except UnicodeDecodeError as error:
        if not timed_out:
            run.state = STATE_OUTPUT_FAILURE
        run.detail = "output is not valid UTF-8: %s" % error
        run.stdout = out.decode("utf-8", "replace")
        run.stderr = err.decode("utf-8", "replace")
    return run


def signal_name(number):
    try:
        return signal.Signals(number).name
    except ValueError:
        return "signal %d" % number


def sanitizer_marker(run):
    """The first sanitizer marker found in the output, with its line."""

    for stream, name in ((run.stdout, "stdout"), (run.stderr, "stderr")):
        for line in stream.splitlines():
            for marker in SANITIZER_MARKERS:
                if marker in line:
                    return "%s (in %s: %s)" % (marker, name, line.strip()[:200])
    return None


# ---------------------------------------------------------------------------
# Native outcome contract
# ---------------------------------------------------------------------------

class NativeRecord(object):
    __slots__ = ("version", "alg", "op", "outcome", "reason", "compare", "complete", "line")

    def describe(self):
        return self.line


def parse_record(run):
    """Parse and validate the single result record of a finished native run."""

    lines = run.stdout.split("\n")
    if lines and lines[-1] == "":
        lines.pop()
    positions = [index for index, line in enumerate(lines) if line.startswith(RECORD_PREFIX)]
    if not positions:
        raise AssuranceError("RECORD_MISSING", "stdout holds no result record")
    if len(positions) != 1:
        raise AssuranceError("RECORD_DUPLICATE", "stdout holds %d result records" % len(positions))
    index = positions[0]
    if index != len(lines) - 1:
        raise AssuranceError("RECORD_NOT_LAST", "output follows the result record")
    match = RECORD_RE.fullmatch(lines[index])
    if not match:
        raise AssuranceError("RECORD_MALFORMED", "result record is malformed: %s"
                             % lines[index][:200])
    record = NativeRecord()
    record.line = lines[index]
    record.version = int(match.group(1))
    record.alg = match.group(2)
    record.op = match.group(3)
    record.outcome = match.group(4)
    record.reason = match.group(5)
    record.compare = match.group(6)
    record.complete = int(match.group(7))
    if record.version != CONTRACT_VERSION:
        raise AssuranceError("RECORD_VERSION",
                             "result record is contract version %d, this harness supports %d"
                             % (record.version, CONTRACT_VERSION))
    if record.outcome not in EXIT_CODES:
        raise AssuranceError("OUTCOME_UNKNOWN", "unknown outcome %s" % record.outcome)
    if record.reason not in REASONS[record.outcome]:
        raise AssuranceError("OUTCOME_UNKNOWN", "unknown reason %s for outcome %s"
                             % (record.reason, record.outcome))
    inconsistent = None
    if record.outcome == "OPERATION_SUCCESS" and record.complete != 1:
        inconsistent = "success without completion"
    elif record.outcome == "OPERATION_SUCCESS" and record.compare == "mismatch":
        inconsistent = "success with a failed comparison"
    elif record.outcome == "OPERATION_SUCCESS" and record.compare == "mismatch":
        inconsistent = "success with a failed comparison"
    elif record.outcome == "KNOWN_ANSWER_MISMATCH" and not (record.compare == "mismatch"
                                                           and record.complete == 1):
        inconsistent = "mismatch without a completed comparison"
    elif record.outcome == "CRYPTOGRAPHIC_REJECTION" and record.complete != 1:
        inconsistent = "cryptographic rejection without completion"
    elif (record.outcome in ("STRUCTURAL_REJECTION", "UNSUPPORTED_OPERATION",
                             "INVALID_TEST_INVOCATION") and record.compare != "not_requested"):
        inconsistent = "%s reports a comparison" % record.outcome
    if inconsistent:
        raise AssuranceError("RECORD_INCONSISTENT", "contradictory result record (%s): %s"
                             % (inconsistent, record.line))
    if run.exit is not None and run.exit != EXIT_CODES[record.outcome]:
        raise AssuranceError("RECORD_INCONSISTENT",
                             "exit status %d contradicts the record (expected %d): %s"
                             % (run.exit, EXIT_CODES[record.outcome], record.line))
    return record


class Accept(object):
    """One admissible native result: an outcome plus the reason, comparison and
    completion values required with it (``None`` means: any)."""

    __slots__ = ("outcome", "reasons", "compare", "complete")

    def __init__(self, outcome, reasons=None, compare=None, complete=None):
        self.outcome = outcome
        self.reasons = None if reasons is None else frozenset(reasons)
        self.compare = None if compare is None else frozenset(compare)
        self.complete = complete

    def matches(self, record):
        if record.outcome != self.outcome:
            return False
        if self.reasons is not None and record.reason not in self.reasons:
            return False
        if self.compare is not None and record.compare not in self.compare:
            return False
        if self.complete is not None and record.complete != self.complete:
            return False
        return True

    def describe(self):
        text = self.outcome
        if self.reasons is not None:
            text += "/" + "|".join(sorted(self.reasons))
        if self.compare is not None:
            text += " compare=" + "|".join(sorted(self.compare))
        if self.complete is not None:
            text += " complete=%d" % self.complete
        return text


def judge(run, alg, op, accepts, where):
    """Return the native record of `run` if it is one of `accepts`, else raise."""

    marker = sanitizer_marker(run)
    if marker:
        raise AssuranceError("SANITIZER", "%s: sanitizer finding: %s" % (where, marker))
    if run.state == STATE_TIMEOUT:
        raise AssuranceError("PROCESS_TIMEOUT", "%s: %s did not finish" % (where, op))
    if run.state == STATE_LAUNCH_FAILURE:
        raise AssuranceError("PROCESS_LAUNCH", "%s: %s could not be started: %s"
                             % (where, run.command[0], run.detail))
    if run.state == STATE_SIGNAL:
        raise AssuranceError("PROCESS_SIGNAL", "%s: %s terminated by %s"
                             % (where, op, signal_name(-run.exit)))
    if run.state == STATE_OUTPUT_FAILURE:
        raise AssuranceError("PROCESS_OUTPUT", "%s: %s" % (where, run.detail))
    record = parse_record(run)
    if record.alg != alg or record.op != op:
        raise AssuranceError("RESULT_IDENTITY",
                             "%s: result record names %s %s, requested %s %s"
                             % (where, record.alg, record.op, alg, op))
    for accept in accepts:
        if accept.matches(record):
            return record
    if record.outcome == "OPERATION_SUCCESS":
        code = "UNEXPECTED_ACCEPTANCE"
    elif record.outcome == "KNOWN_ANSWER_MISMATCH":
        code = "KNOWN_ANSWER_MISMATCH"
    elif record.outcome in ("CRYPTOGRAPHIC_REJECTION", "STRUCTURAL_REJECTION"):
        code = "UNEXPECTED_REJECTION"
    else:
        code = "OUTCOME_UNEXPECTED"
    expected = " or ".join(accept.describe() for accept in accepts) \
        or "no completed operation (the vector must not be processed successfully)"
    raise AssuranceError(code, "%s: %s yielded %s, expected %s"
                         % (where, op, record.describe(), expected))


# ---------------------------------------------------------------------------
# Corpus schema
# ---------------------------------------------------------------------------

class KemParams(object):
    __slots__ = ("ek", "dk", "c")

    def __init__(self, ek, dk, c):
        self.ek = ek
        self.dk = dk
        self.c = c


class DsaParams(object):
    __slots__ = ("pk", "sk", "sig")

    def __init__(self, pk, sk, sig):
        self.pk = pk
        self.sk = sk
        self.sig = sig


# Byte lengths from FIPS 203 and FIPS 204: shared secret 32 and seed 64
# (ML-KEM), message representative 32 (ML-KEM), signing seed and randomness 32
# and message digest 64 (ML-DSA), context at most 255 bytes (ML-DSA).
KEM_SHARED_SECRET = 32
KEM_SEED = 64
KEM_MESSAGE_REPRESENTATIVE = 32
DSA_SEED = 32
DSA_RANDOMNESS = 32
DSA_MU = 64

KEM_PARAMS = {
    "ML-KEM-512": KemParams(800, 1632, 768),
    "ML-KEM-768": KemParams(1184, 2400, 1088),
    "ML-KEM-1024": KemParams(1568, 3168, 1568),
}
DSA_PARAMS = {
    "ML-DSA-44": DsaParams(1312, 2560, 2420),
    "ML-DSA-65": DsaParams(1952, 4032, 3309),
    "ML-DSA-87": DsaParams(2592, 4896, 4627),
}
MANDATORY_ALGORITHMS = tuple(KEM_PARAMS) + tuple(DSA_PARAMS)

# Vector file suffix -> the only group types the file may hold.
KEM_FILES = (
    ("keygen_seed_test", ("MLKEMKeyGen",)),
    ("encaps_test", ("MLKEMEncapsTest",)),
    ("test", ("MLKEMTest",)),
    ("semi_expanded_decaps_test", ("MLKEMDecapsValidationTest",)),
)
DSA_FILES = (
    ("verify_test", ("MlDsaVerify",)),
    ("sign_noseed_test", ("MlDsaSign",)),
    ("sign_seed_test", ("MlDsaSign",)),
)

KEM_IMPLICIT_REJECTION_COMMENTS = ("Random ciphertext", "Bit flipped ciphertext")

DSA_VERIFY_VALID_FLAGS = frozenset(("ValidSignature", "BoundaryCondition", "ManySteps",
                                    "InvalidPrivateKey", "ZeroPublicKey"))
DSA_VERIFY_CRYPTOGRAPHIC_FLAGS = frozenset(("ModifiedSignature", "InfinityNormViolation",
                                             "InvalidHintsEncoding", "NullByteInChallenge"))
DSA_VERIFY_STRUCTURAL_FLAGS = {
    "IncorrectPublicKeyLength": "ARG_LENGTH_PK",
    "IncorrectSignatureLength": "ARG_LENGTH_SIG",
    "InvalidContext": "ARG_LENGTH_CTX",
}
DSA_SIGN_VALID_FLAGS = frozenset(("ValidSignature", "BoundaryCondition", "ManySteps"))
DSA_SIGN_INTERNAL_FLAG = "Internal"

SUCCESS = Accept("OPERATION_SUCCESS", ("NONE",))
MATCH = Accept("OPERATION_SUCCESS", ("NONE",), ("match",), 1)
COMPLETION = Accept("OPERATION_SUCCESS", ("NONE",), ("not_requested",), 1)
CRYPTOGRAPHIC_REJECTION = Accept("CRYPTOGRAPHIC_REJECTION", ("VERIFY_REJECTED",),
                                 ("not_requested",), 1)

# Sentinel understood by the native programs in --result-v1 mode: no expected
# signature, completion only.
NO_EXPECTED_SIGNATURE = "-"


def structural(reason, complete=0):
    return Accept("STRUCTURAL_REJECTION", (reason,), ("not_requested",), complete)


def is_hex(text):
    return isinstance(text, str) and HEX_RE.fullmatch(text) is not None


def vector_flags(tc, where):
    flags = tc.get("flags", [])
    if not isinstance(flags, list) or any(not isinstance(flag, str) for flag in flags):
        raise AssuranceError("VECTOR_SCHEMA", "%s: flags is not a list of strings" % where)
    if len(set(flags)) != len(flags):
        raise AssuranceError("VECTOR_SCHEMA", "%s: repeated flag" % where)
    return flags


def vector_result(tc, where):
    result = tc.get("result")
    if result == "acceptable":
        # Wycheproof's third class: an implementation may accept or reject.
        # This oracle has no semantics for it, so it is never silently passed.
        raise AssuranceError("VECTOR_UNSUPPORTED",
                             "%s: result 'acceptable' has no defined expectation" % where)
    if result not in ("valid", "invalid"):
        raise AssuranceError("VECTOR_CLASSIFICATION", "%s: result %r is not a known class"
                             % (where, result))
    return result


def field(tc, name, where, length=None):
    """A required hexadecimal field.  Missing, null, non-string, non-hex or
    (when `length` is given) wrong byte length is a failure."""

    if name not in tc:
        raise AssuranceError("VECTOR_FIELD", "%s: field %r is missing" % (where, name))
    value = tc[name]
    if not isinstance(value, str):
        kind = "null" if value is None else type(value).__name__
        raise AssuranceError("VECTOR_FIELD", "%s: field %r is %s, not a hexadecimal string"
                             % (where, name, kind))
    if not is_hex(value):
        raise AssuranceError("VECTOR_HEX", "%s: field %r is not even-length hexadecimal"
                             % (where, name))
    if length is not None and len(value) != 2 * length:
        raise AssuranceError("VECTOR_FIELD", "%s: field %r is %d bytes, expected %d"
                             % (where, name, len(value) // 2, length))
    return value


def optional_field(tc, name, where, length=None):
    """A field that may be absent (-> None) or present and possibly empty."""

    if name not in tc:
        return None
    return field(tc, name, where, length)


def group_field(tc, group, name, where, length=None):
    """A field taken from the vector, or from its group when the vector has none."""

    if name in tc:
        return field(tc, name, where, length)
    if not isinstance(group, dict) or name not in group:
        raise AssuranceError("VECTOR_FIELD", "%s: field %r is in neither the vector nor its group"
                             % (where, name))
    return field(group, name, where, length)


def flip_last_byte(text, where):
    if not text:
        raise AssuranceError("VECTOR_FIELD", "%s: cannot flip an empty value" % where)
    return text[:-2] + "%02x" % (int(text[-2:], 16) ^ 1)


def zeros(length):
    return "00" * length


class Plan(object):
    """One native operation planned for a vector."""

    __slots__ = ("op", "args", "accepts", "evidence", "detail", "derived")

    def __init__(self, op, args, accepts, evidence, detail, derived=False):
        self.op = op
        self.args = list(args)
        self.accepts = list(accepts)
        self.evidence = evidence
        self.detail = detail
        self.derived = derived


def plan_kem_vector(alg, group_type, tc, where):
    params = KEM_PARAMS[alg]
    result = vector_result(tc, where)
    flags = vector_flags(tc, where)
    comment = tc.get("comment") if isinstance(tc.get("comment"), str) else ""
    unknown = "%s: unknown %s vector class (%s)" % (where, group_type,
                                                     comment or ",".join(flags) or "no comment")

    if group_type == "MLKEMKeyGen":
        if result != "valid" or flags:
            raise AssuranceError("VECTOR_CLASSIFICATION", unknown)
        seed = field(tc, "seed", where, KEM_SEED)
        ek = field(tc, "ek", where, params.ek)
        dk = field(tc, "dk", where, params.dk)
        return [Plan("keyGen", [seed, ek, dk], [MATCH], "native_kat",
                     "seeded key generation known answer")]

    if group_type == "MLKEMEncapsTest":
        if result == "valid":
            if flags:
                raise AssuranceError("VECTOR_CLASSIFICATION", unknown)
            m = field(tc, "m", where, KEM_MESSAGE_REPRESENTATIVE)
            ek = field(tc, "ek", where, params.ek)
            k = field(tc, "K", where, KEM_SHARED_SECRET)
            c = field(tc, "c", where, params.c)
            return [Plan("encDecAFT", [m, ek, k, c], [MATCH], "native_kat",
                         "encapsulation known answer")]
        ek = field(tc, "ek", where)
        if "ModulusOverflow" in flags or comment == "Public key not reduced":
            if len(ek) != 2 * params.ek:
                raise AssuranceError("VECTOR_CLASSIFICATION",
                                     "%s: unreduced key is not %d bytes" % (where, params.ek))
            # FIPS 203 section 7.2: an encapsulation key with unreduced
            # coefficients is rejected.  The rejection evidenced here is the
            # modulus check of the vector program: the library API takes no key
            # length and performs no modulus check of its own.
            return [Plan("modOverflow", [ek], [structural("PUBLIC_KEY_MODULUS_CHECK", 1)],
                         "tool_structural",
                         "unreduced encapsulation key: FIPS 203 modulus check")]
        if comment in ("Public key is too short", "Public key is too long"):
            short = len(ek) < 2 * params.ek
            if short != (comment == "Public key is too short") or len(ek) == 2 * params.ek:
                raise AssuranceError("VECTOR_CLASSIFICATION", "%s: %s but the key is %d bytes"
                                     % (where, comment, len(ek) // 2))
            return [Plan("modOverflow", [ek], [structural("ARG_LENGTH_EK")], "tool_structural",
                         "encapsulation key of wrong length: tool length check")]
        raise AssuranceError("VECTOR_CLASSIFICATION", unknown)

    if group_type == "MLKEMTest":
        if result == "valid":
            if set(flags) - {"Strcmp"}:
                raise AssuranceError("VECTOR_CLASSIFICATION", unknown)
            seed = field(tc, "seed", where, KEM_SEED)
            ek = field(tc, "ek", where, params.ek)
            c = field(tc, "c", where, params.c)
            k = field(tc, "K", where, KEM_SHARED_SECRET)
            if comment in KEM_IMPLICIT_REJECTION_COMMENTS or "Strcmp" in flags:
                detail = ("decapsulation known answer through the implicit-rejection path "
                          "(%s)" % (comment or ",".join(flags)))
            else:
                detail = "decapsulation known answer from a seed"
            return [Plan("strcmp", [seed, ek, c, k], [MATCH], "native_kat", detail)]
        if comment in ("Private key too short", "Private key too long"):
            seed = field(tc, "seed", where)
            short = len(seed) < 2 * KEM_SEED
            if short != (comment == "Private key too short") or len(seed) == 2 * KEM_SEED:
                raise AssuranceError("VECTOR_CLASSIFICATION", "%s: %s but the seed is %d bytes"
                                     % (where, comment, len(seed) // 2))
            return [Plan("keyGen", [seed], [structural("ARG_LENGTH_SEED")], "tool_structural",
                         "key generation seed of wrong length: tool length check")]
        if comment in ("Ciphertext too short", "Ciphertext too long"):
            seed = field(tc, "seed", where, KEM_SEED)
            ek = field(tc, "ek", where, params.ek)
            c = field(tc, "c", where)
            short = len(c) < 2 * params.c
            if short != (comment == "Ciphertext too short") or len(c) == 2 * params.c:
                raise AssuranceError("VECTOR_CLASSIFICATION", "%s: %s but the ciphertext is %d bytes"
                                     % (where, comment, len(c) // 2))
            return [Plan("strcmp", [seed, ek, c], [structural("ARG_LENGTH_C")], "tool_structural",
                         "ciphertext of wrong length: tool length check")]
        raise AssuranceError("VECTOR_CLASSIFICATION", unknown)

    if group_type == "MLKEMDecapsValidationTest":
        dk = field(tc, "dk", where)
        c = field(tc, "c", where)
        if result == "valid":
            if flags:
                raise AssuranceError("VECTOR_CLASSIFICATION", unknown)
            if len(dk) != 2 * params.dk or len(c) != 2 * params.c:
                raise AssuranceError("VECTOR_FIELD", "%s: valid vector is not %d/%d bytes"
                                     % (where, params.dk, params.c))
            k = optional_field(tc, "K", where, KEM_SHARED_SECRET)
            if k is None:
                # No known-answer secret exists for this vector: success is
                # completion of the decapsulation, never a comparison.
                return [Plan("encDecVAL", [dk, c], [COMPLETION], "native_completion",
                             "decapsulation without a known-answer secret: completion only")]
            return [Plan("encDecVAL", [dk, c, k], [MATCH], "native_kat",
                         "decapsulation known answer with a supplied decapsulation key")]
        expected = {
            "IncorrectCiphertextLength": "ARG_LENGTH_C",
            "IncorrectDecapsulationKeyLength": "ARG_LENGTH_DK",
            "InvalidDecapsulationKey": "DECAPSULATION_KEY_HASH_CHECK",
        }
        if len(flags) != 1 or flags[0] not in expected:
            raise AssuranceError("VECTOR_CLASSIFICATION", unknown)
        return [Plan("encDecVAL", [dk, c], [structural(expected[flags[0]])], "tool_structural",
                     "%s: tool check before decapsulation" % flags[0])]

    raise AssuranceError("VECTOR_UNSUPPORTED", "%s: unsupported vector type %s"
                         % (where, group_type))


def plan_dsa_verify_vector(alg, group, tc, where):
    params = DSA_PARAMS[alg]
    result = vector_result(tc, where)
    flags = vector_flags(tc, where)
    msg = field(tc, "msg", where)
    sig = field(tc, "sig", where)
    ctx = optional_field(tc, "ctx", where) or ""
    pk = group_field(tc, group, "publicKey", where)
    unknown = "%s: unknown signature verification vector class (%s)" % (
        where, ",".join(flags) or "no flags")
    plans = []
    if result == "valid":
        if set(flags) - DSA_VERIFY_VALID_FLAGS:
            raise AssuranceError("VECTOR_CLASSIFICATION", unknown)
        if len(pk) != 2 * params.pk or len(sig) != 2 * params.sig:
            raise AssuranceError("VECTOR_FIELD",
                                 "%s: valid vector has a wrong key or signature length" % where)
        plans.append(Plan("sigVer_ext", [pk, msg, sig, ctx], [COMPLETION], "native_kat",
                          "external signature verification accepts"))
        plans.append(Plan("sigVer_ext", [pk, msg, flip_last_byte(sig, where), ctx],
                          [CRYPTOGRAPHIC_REJECTION], "native_rejection",
                          "derived: the same signature with its last byte flipped is rejected",
                          derived=True))
        return plans
    if len(flags) != 1:
        raise AssuranceError("VECTOR_CLASSIFICATION", unknown)
    flag = flags[0]
    if flag in DSA_VERIFY_STRUCTURAL_FLAGS:
        plans.append(Plan("sigVer_ext", [pk, msg, sig, ctx],
                          [structural(DSA_VERIFY_STRUCTURAL_FLAGS[flag])], "tool_structural",
                          "%s: tool check before verification" % flag))
    elif flag in DSA_VERIFY_CRYPTOGRAPHIC_FLAGS:
        plans.append(Plan("sigVer_ext", [pk, msg, sig, ctx], [CRYPTOGRAPHIC_REJECTION],
                          "native_rejection", "%s: rejected by signature verification" % flag))
    else:
        raise AssuranceError("VECTOR_CLASSIFICATION", unknown)
    return plans


def plan_dsa_sign_vector(alg, group, tc, where, secret_key):
    params = DSA_PARAMS[alg]
    result = vector_result(tc, where)
    flags = vector_flags(tc, where)
    rnd = optional_field(tc, "rnd", where, DSA_RANDOMNESS)
    if rnd is None:
        # The pinned corpus carries no rnd.  All-zero randomness selects the
        # deterministic signing of FIPS 204; the known-answer match proves it.
        rnd = zeros(DSA_RANDOMNESS)
    unknown = "%s: unknown signature generation vector class (%s)" % (
        where, ",".join(flags) or "no flags")
    plans = []
    if result == "valid":
        if not is_hex(secret_key) or len(secret_key) != 2 * params.sk:
            raise AssuranceError("VECTOR_FIELD",
                                 "%s: private key is not a %d-byte key" % (where, params.sk))
        sig = field(tc, "sig", where, params.sig)
        if DSA_SIGN_INTERNAL_FLAG in flags:
            if set(flags) - DSA_SIGN_VALID_FLAGS - {DSA_SIGN_INTERNAL_FLAG} or "msg" in tc:
                raise AssuranceError("VECTOR_CLASSIFICATION", unknown)
            mu = field(tc, "mu", where, DSA_MU)
            pk = group_field(tc, group, "publicKey", where, params.pk)
            plans.append(Plan("sigGen_int", [secret_key, mu, sig, rnd, "1"], [MATCH], "native_kat",
                              "internal (pre-hashed) signing known answer"))
            plans.append(Plan("sigVer_int", [pk, mu, sig, "1", "1"], [COMPLETION], "native_kat",
                              "derived: internal verification accepts the internal signature",
                              derived=True))
            plans.append(Plan("sigVer_int", [pk, mu, flip_last_byte(sig, where), "1", "1"],
                              [CRYPTOGRAPHIC_REJECTION], "native_rejection",
                              "derived: internal verification rejects the flipped signature",
                              derived=True))
            return plans
        if set(flags) - DSA_SIGN_VALID_FLAGS:
            raise AssuranceError("VECTOR_CLASSIFICATION", unknown)
        msg = field(tc, "msg", where)
        ctx = optional_field(tc, "ctx", where) or ""
        pk = group_field(tc, group, "publicKey", where, params.pk)
        plans.append(Plan("sigGen_ext", [secret_key, msg, sig, ctx, rnd], [MATCH], "native_kat",
                          "external signing known answer"))
        # Not derived: liboqs' internal signing path with external-mu off and
        # no domain-separation prefix does not reproduce the external signature.
        plans.append(Plan("sigVer_ext", [pk, msg, sig, ctx], [COMPLETION], "native_kat",
                          "derived: the known signature verifies under the public key",
                          derived=True))
        return plans

    # Invalid signing input.  The vector's `sig` is explicitly empty: no
    # signature may be produced, so '-' asks for completion only.
    msg = field(tc, "msg", where)
    ctx = optional_field(tc, "ctx", where) or ""
    if "sig" not in tc or tc["sig"] != "":
        raise AssuranceError("VECTOR_CLASSIFICATION",
                             "%s: invalid signing vector carries a signature" % where)
    if len(flags) != 1:
        raise AssuranceError("VECTOR_CLASSIFICATION", unknown)
    flag = flags[0]
    args = [secret_key, msg, NO_EXPECTED_SIGNATURE, ctx, rnd]
    if flag == "IncorrectPrivateKeyLength":
        plans.append(Plan("sigGen_ext", args, [structural("ARG_LENGTH_SK")], "tool_structural",
                          "private key of wrong length: tool length check"))
    elif flag == "InvalidContext":
        plans.append(Plan("sigGen_ext", args, [structural("ARG_LENGTH_CTX")], "tool_structural",
                          "context longer than 255 bytes: tool length check"))
    elif flag == "InvalidPrivateKey":
        # The private key holds out-of-range s1 or s2 coefficients.  The corpus
        # expects that signing fails: no completed signing is acceptable, so the
        # plan admits no result.  What the oracle really does is recorded as the
        # documented deviation UVX-SEC-001.D1 (see DEVIATIONS), never as a pass.
        mu = field(tc, "mu", where, DSA_MU)
        plans.append(Plan("sigGen_ext", args, [], "native_rejection",
                          "out-of-range private key: signing must not succeed"))
        plans.append(Plan("sigGen_int", [secret_key, mu, NO_EXPECTED_SIGNATURE, rnd, "1"], [],
                          "native_rejection",
                          "out-of-range private key, internal signing: must not succeed"))
    else:
        raise AssuranceError("VECTOR_CLASSIFICATION", unknown)
    return plans


class Deviation(object):
    """A documented, reviewed difference between a vector's expectation and
    the oracle's behaviour.  Reported on its own; it is never a pass.

    It covers only the listed operations (`ops`) and only the listed outcomes
    (`accepts`).  `decision` names the owner decision that accepts it; a
    deviation without one is an open finding and keeps the run red.  An
    accepted deviation must carry the `warning` that every run showing it
    prints."""

    __slots__ = ("finding", "accepts", "rationale", "ops", "decision", "warning")

    def __init__(self, finding, accepts, rationale, ops, decision=None, warning=None):
        if not ops:
            raise ValueError("a deviation names the operations it covers")
        if decision is not None and not warning:
            raise ValueError("an accepted deviation carries its warning")
        self.finding = finding
        self.accepts = list(accepts)
        self.rationale = rationale
        self.ops = tuple(ops)
        self.decision = decision
        self.warning = warning


# Empty until a deviation has been observed, investigated and recorded with a
# finding identifier (key: algorithm, file suffix, vector id; each entry names
# the operations and the outcome it covers).  A deviation that is not listed
# here fails the run, and so does a listed vector with another outcome or on
# another operation.
# UVX-SEC-001.D1 (open finding): liboqs performs no range check of the ML-DSA
# secret key when signing.  With an s1 or s2 vector out of range, signing
# completes and returns a signature (operation success, completion only),
# alike in the debug, release, asan and ubsan builds (observed 2026-12-13).
# The corpus marks these vectors invalid; FIPS 204 requires no such check.
# Accepted by the owner on 2026-12-14 (doc/recovery/OWNER-DECISIONS.md, D1):
# an allowlisted deviation, by exact vector, operation and outcome; reported
# as a deviation, never counted as a pass, and every run that shows it prints
# D1_WARNING.  Re-reviewed whenever the liboqs or the corpus pin changes; the
# independent review (WP-15) must accept it.  A run whose only deviations are
# accepted ends PASS_WITH_ACCEPTED_DEVIATIONS.
D1 = "liboqs signs with an ML-DSA secret key whose s1 or s2 vector is out of " \
     "range: the operation completes and returns a signature"
D1_DECISION = "owner decision D1 of 2026-12-14 (doc/recovery/OWNER-DECISIONS.md)"
D1_WARNING = "WARNING (UVX-SEC-001 D1): liboqs ML-DSA signs with out-of-range secret " \
             "keys. Do not use liboqs ML-DSA in UmbraVOX, in production or as an oracle " \
             "for secret-key validation, unless this is fixed."
D1_OPS = ("sigGen_ext", "sigGen_int")


def _d1():
    return Deviation("UVX-SEC-001.D1", [COMPLETION], D1, D1_OPS, D1_DECISION, D1_WARNING)


DEVIATIONS = {
    ("ML-DSA-44", "sign_noseed_test", 52): _d1(),
    ("ML-DSA-44", "sign_noseed_test", 53): _d1(),
    ("ML-DSA-65", "sign_noseed_test", 56): _d1(),
    ("ML-DSA-65", "sign_noseed_test", 57): _d1(),
    ("ML-DSA-87", "sign_noseed_test", 47): _d1(),
    ("ML-DSA-87", "sign_noseed_test", 48): _d1(),
}


def deviation_for(alg, suffix, tc):
    return DEVIATIONS.get((alg, suffix, tc.get("tcId")))


# ---------------------------------------------------------------------------
# Private key expansion
# ---------------------------------------------------------------------------

def expand_private_key(config, alg, seed, expected_pk, where):
    """Expand a 32-byte ML-DSA seed with `vectors_sig keyGen` and return the
    expanded private key as lower-case hex.

    Every step is required: a normal run, a successful key generation, exactly
    one sk and one pk line, strict hex with no surrounding whitespace, the exact key length, and a public key
    equal to the group's.
    """

    params = DSA_PARAMS[alg]
    if not is_hex(seed) or len(seed) != 2 * DSA_SEED:
        raise AssuranceError("VECTOR_FIELD", "%s: privateSeed is not %d bytes" % (where, DSA_SEED))
    if not is_hex(expected_pk) or len(expected_pk) != 2 * params.pk:
        raise AssuranceError("VECTOR_FIELD", "%s: publicKey is not a %d-byte key"
                             % (where, params.pk))
    run = config.run("vectors_sig", alg, "keyGen", [seed], where)
    try:
        judge(run, alg, "keyGen", [COMPLETION], where)
    except AssuranceError as error:
        raise AssuranceError("EXPANSION_FAILED", "%s: key expansion failed: %s" % (where, error))
    lines = run.stdout.splitlines()
    sk_lines = [line for line in lines if line.startswith("sk: ")]
    pk_lines = [line for line in lines if line.startswith("pk: ")]
    if len(sk_lines) != 1 or len(pk_lines) != 1:
        raise AssuranceError("EXPANSION_RECORD",
                             "%s: key expansion printed %d sk and %d pk lines"
                             % (where, len(sk_lines), len(pk_lines)))
    # Exactly what the program printed: no whitespace is tolerated around the key.
    sk = sk_lines[0][4:]
    pk = pk_lines[0][4:]
    if not is_hex(sk):
        raise AssuranceError("EXPANSION_HEX", "%s: expanded private key is not hexadecimal" % where)
    if len(sk) != 2 * params.sk:
        raise AssuranceError("EXPANSION_LENGTH",
                             "%s: expanded private key is %d bytes, expected %d"
                             % (where, len(sk) // 2, params.sk))
    if not is_hex(pk) or len(pk) != 2 * params.pk:
        raise AssuranceError("EXPANSION_PUBLIC_KEY",
                             "%s: expanded public key is not a %d-byte key" % (where, params.pk))
    if pk.lower() != expected_pk.lower():
        raise AssuranceError("EXPANSION_PUBLIC_KEY",
                             "%s: expanded public key differs from the vector group" % where)
    return sk.lower()


def pkcs8_holds_seed(pkcs8, seed, where):
    """The corpus wraps each privateSeed in a PKCS#8 structure.  Check that the
    wrapper really holds the seed it is used with."""

    if not is_hex(pkcs8):
        raise AssuranceError("VECTOR_HEX", "%s: privateKeyPkcs8 is not hexadecimal" % where)
    raw = bytes.fromhex(pkcs8)
    want = b"\x80\x20" + bytes.fromhex(seed)

    def read(index):
        tag = raw[index]
        length = raw[index + 1]
        if length & 0x80:
            if length & 0x7f != 1:
                raise ValueError("long-form length")
            length = raw[index + 2]
            index += 1
        return tag, index + 2, length

    try:
        tag, body, length = read(0)
        if tag != 0x30 or length != len(raw) - body:
            raise ValueError("outer sequence")
        tag, inner, count = read(body)
        if tag != 0x02 or count != 1 or raw[inner] != 0:
            raise ValueError("version")
        tag, inner, count = read(inner + count)
        if tag != 0x30:
            raise ValueError("algorithm identifier")
        tag, inner, count = read(inner + count)
        if tag != 0x04 or raw[inner:inner + count] != want or inner + count != len(raw):
            raise ValueError("private key octet string")
    except (ValueError, IndexError) as error:
        raise AssuranceError("VECTOR_SCHEMA",
                             "%s: privateKeyPkcs8 does not wrap privateSeed (%s)" % (where, error))


# ---------------------------------------------------------------------------
# Corpus execution
# ---------------------------------------------------------------------------

class Config(object):
    """Where the programs are, how long they may run, and how a run is labelled."""

    def __init__(self, build_dir=None, timeout=None, env_extra=None, label="unlabelled",
                 source_revision=None, command_prefix=None):
        if timeout is None:
            raw = os.environ.get(TIMEOUT_VARIABLE)
            if raw is None:
                timeout = DEFAULT_TIMEOUT
            else:
                try:
                    timeout = float(raw)
                except ValueError:
                    raise AssuranceError("ARGUMENT",
                                         "%s is not a number: %r" % (TIMEOUT_VARIABLE, raw))
        self.timeout = _timeout_value(timeout, TIMEOUT_VARIABLE)
        self.build_dir = build_dir
        self.env_extra = dict(env_extra or {})
        self.label = label
        self.source_revision = source_revision
        self.command_prefix = None if command_prefix is None else list(command_prefix)

    def command(self, program, alg, op, args):
        if self.command_prefix is not None:
            prefix = self.command_prefix
        else:
            if not self.build_dir:
                raise AssuranceError("ARGUMENT", "no build directory configured")
            prefix = [os.path.join(self.build_dir, program)]
        return list(prefix) + ["--result-v1", alg, op] + list(args)

    def run(self, program, alg, op, args, where):
        return run_native(self.command(program, alg, op, args), self.timeout, self.env_extra,
                          where)


class Fatal(Exception):
    """The run cannot continue; nothing further would be meaningful."""

    def __init__(self, error):
        Exception.__init__(self, str(error))
        self.error = error


COUNTERS = ("discovered", "executed", "passed", "failed", "deviations", "excluded", "skipped",
            "unsupported", "derived", "derived_failed")


class FileStats(object):
    __slots__ = ("file", "algorithm", "sha256", "failures", "deviation_records", "classes",
                 "evidence", "seconds", "timeouts") + COUNTERS

    def __init__(self, name, alg):
        self.file = name
        self.algorithm = alg
        self.sha256 = None
        self.failures = []
        self.deviation_records = []
        self.classes = {}
        self.evidence = {}
        self.seconds = 0.0
        self.timeouts = 0
        for counter in COUNTERS:
            setattr(self, counter, 0)

    def as_dict(self):
        out = {}
        for name in self.__slots__:
            out[name] = getattr(self, name)
        out["failures"] = list(self.failures)
        out["deviation_records"] = list(self.deviation_records)
        return out


def sha256_file(path):
    digest = hashlib.sha256()
    with open(path, "rb") as handle:
        for block in iter(lambda: handle.read(1 << 20), b""):
            digest.update(block)
    return digest.hexdigest()


def load_vector_file(path, family, suffix, allowed_types, where):
    if not os.path.isfile(path):
        raise AssuranceError("CORPUS", "%s: vector file is missing" % where)
    try:
        with open(path, "rb") as handle:
            raw = handle.read()
        data = json.loads(raw.decode("utf-8"))
    except (OSError, UnicodeDecodeError, ValueError) as error:
        raise AssuranceError("CORPUS", "%s: vector file cannot be read: %s" % (where, error))
    if not isinstance(data, dict):
        raise AssuranceError("VECTOR_SCHEMA", "%s: top level is not an object" % where)
    if data.get("algorithm") != family:
        raise AssuranceError("VECTOR_SCHEMA", "%s: algorithm is %r, expected %r"
                             % (where, data.get("algorithm"), family))
    groups = data.get("testGroups")
    count = data.get("numberOfTests")
    if not isinstance(groups, list) or not groups or isinstance(count, bool) \
            or not isinstance(count, int) or count < 1:
        raise AssuranceError("VECTOR_SCHEMA",
                             "%s: testGroups or numberOfTests is malformed" % where)
    total = 0
    for group in groups:
        if not isinstance(group, dict) or not isinstance(group.get("type"), str) \
                or not isinstance(group.get("tests"), list) or not group["tests"]:
            raise AssuranceError("VECTOR_SCHEMA", "%s: malformed test group" % where)
        if group["type"] not in allowed_types:
            raise AssuranceError("VECTOR_UNSUPPORTED",
                                 "%s: unsupported test group type %s in %s"
                                 % (where, group["type"], suffix))
        total += len(group["tests"])
    if total != count:
        raise AssuranceError("VECTOR_SCHEMA", "%s: numberOfTests is %d but the groups hold %d"
                             % (where, count, total))
    return data, hashlib.sha256(raw).hexdigest()


def _outcome(run):
    if run.state in (STATE_NORMAL, STATE_NONZERO):
        try:
            return parse_record(run).line[len(RECORD_PREFIX):]
        except AssuranceError:
            return None
    return None


def _failure(where, plan, code, message, run):
    return {
        "vector": where,
        "op": plan.op,
        "evidence": plan.evidence,
        "derived": plan.derived,
        "code": code,
        "message": message,
        "state": run.state if run is not None else None,
        "exit": run.exit if run is not None else None,
        "outcome": _outcome(run) if run is not None else None,
    }


class Run(object):
    """State of one corpus execution."""

    def __init__(self, config, evidence_out):
        self.config = config
        self.evidence_out = evidence_out
        self.timeouts = 0
        self.files = []
        self.probes = {}
        self.used_deviations = set()
        self.fatal = None

    def new_file(self, alg, name):
        stats = FileStats(name, alg)
        self.files.append(stats)
        return stats


def deviation_matches(run, alg, plan, deviation):
    """A documented deviation is recognised only through the real record of a
    process that finished, for the requested algorithm and for an operation
    that the deviation covers."""

    if plan.op not in deviation.ops:
        return False
    try:
        actual = parse_record(run)
    except AssuranceError:
        return False
    return (run.state in (STATE_NORMAL, STATE_NONZERO) and actual.alg == alg
            and actual.op == plan.op
            and any(accept.matches(actual) for accept in deviation.accepts))


def execute(run_state, stats, alg, program, plan, where, base):
    """Run one planned operation and record its status in `stats`."""

    config = run_state.config
    run = config.run(program, alg, plan.op, plan.args, where)
    status = "fail"
    code = None
    message = None
    deviation = None
    try:
        judge(run, alg, plan.op, plan.accepts, where)
        status = "pass"
    except AssuranceError as error:
        code = error.code
        message = error.message
        if code == "PROCESS_LAUNCH":
            stats.failed += 1
            stats.failures.append(_failure(where, plan, code, message, run))
            raise Fatal(error)
        if code == "PROCESS_TIMEOUT":
            stats.timeouts += 1
            run_state.timeouts += 1
            if run_state.timeouts > MAX_TIMEOUTS:
                stats.failed += 1
                stats.failures.append(_failure(where, plan, code, message, run))
                raise Fatal(AssuranceError(
                    "PROCESS_TIMEOUT", "more than %d native runs timed out; the run is stopped"
                    % MAX_TIMEOUTS))
        if base["deviation"] is not None and deviation_matches(run, alg, plan,
                                                                base["deviation"]):
            deviation = base["deviation"]
            status = "deviation"
            if base.get("deviation_key") is not None:
                run_state.used_deviations.add(base["deviation_key"] + (plan.op,))
    stats.executed += 1
    stats.classes[base["class"]] = stats.classes.get(base["class"], 0) + 1
    if plan.derived:
        stats.derived += 1
    if status == "pass":
        stats.passed += 1
        stats.evidence[plan.evidence] = stats.evidence.get(plan.evidence, 0) + 1
    elif status == "deviation":
        stats.deviations += 1
        if plan.derived:
            stats.derived_failed += 1
        record = _failure(where, plan, deviation.finding, deviation.rationale, run)
        record["decision"] = deviation.decision
        record["warning"] = deviation.warning
        stats.deviation_records.append(record)
    else:
        stats.failed += 1
        if plan.derived:
            stats.derived_failed += 1
        stats.failures.append(_failure(where, plan, code, message, run))
    if run_state.evidence_out is not None:
        entry = dict(base["evidence"])
        entry.update({
            "class": base["class"],
            "op": plan.op,
            "evidence": plan.evidence,
            "derived": plan.derived,
            "state": run.state,
            "exit": run.exit,
            "outcome": _outcome(run),
            "duration_ms": int(run.duration * 1000),
            "status": status,
            "code": code if status == "fail" else (deviation.finding if deviation else None),
        })
        run_state.evidence_out.write(json.dumps(entry, sort_keys=True) + "\n")
    return status


def probe_algorithm(run_state, alg, seed_hex, evidence_base):
    """A mandatory algorithm must be enabled in this build.  Zero seed, key
    generation, completion only."""

    is_kem = alg in KEM_PARAMS
    program = "vectors_kem" if is_kem else "vectors_sig"
    where = "%s mandatory algorithm probe" % alg
    stats = run_state.new_file(alg, "(mandatory algorithm probe)")
    plan = Plan("keyGen", [seed_hex], [COMPLETION], "native_completion",
                "mandatory algorithm enabled in this build")
    run = None
    try:
        run = run_state.config.run(program, alg, plan.op, plan.args, where)
        judge(run, alg, "keyGen", [COMPLETION], where)
    except AssuranceError as error:
        stats.discovered = 1
        stats.failed = 1
        stats.failures.append(_failure(where, plan, "ALGORITHM_DISABLED",
                                       "%s is not available in this build: %s" % (alg, error),
                                       run))
        run_state.probes[alg] = "DISABLED"
        if run_state.evidence_out is not None:
            entry = dict(evidence_base)
            entry.update({"file": "(probe)", "vector": None, "class": "probe", "op": "keyGen",
                          "evidence": "native_completion", "derived": False,
                          "state": run.state if run is not None else None,
                          "exit": run.exit if run is not None else None,
                          "outcome": _outcome(run) if run is not None else None,
                          "duration_ms": int(run.duration * 1000) if run is not None else None,
                          "status": "fail", "code": "ALGORITHM_DISABLED"})
            run_state.evidence_out.write(json.dumps(entry, sort_keys=True) + "\n")
        if error.code == "PROCESS_LAUNCH":
            raise Fatal(error)
        return False
    stats.discovered = 1
    stats.executed = 1
    stats.passed = 1
    stats.evidence["native_completion"] = 1
    stats.classes["probe"] = 1
    run_state.probes[alg] = "ok"
    if run_state.evidence_out is not None:
        entry = dict(evidence_base)
        entry.update({"file": "(probe)", "vector": None, "class": "probe", "op": "keyGen",
                      "evidence": "native_completion", "derived": False, "state": run.state,
                      "exit": run.exit, "outcome": _outcome(run),
                      "duration_ms": int(run.duration * 1000), "status": "pass", "code": None})
        run_state.evidence_out.write(json.dumps(entry, sort_keys=True) + "\n")
    return True


def record_unexecuted(stats, where, code, message):
    """A vector that could not be executed fails; it is never dropped."""

    stats.failed += 1
    stats.failures.append({"vector": where, "op": None, "evidence": None, "derived": False,
                           "code": code, "message": message, "state": None, "exit": None,
                           "outcome": None})


def run_corpus(config, vectors_dir, algs=None, evidence_out=None):
    """Execute the complete pinned corpus for `algs`; return (report, status)."""

    if not os.path.isdir(vectors_dir):
        raise AssuranceError("CORPUS", "vector directory %s does not exist" % vectors_dir)
    if algs is None:
        algs = list(MANDATORY_ALGORITHMS)
    unknown = [alg for alg in algs if alg not in MANDATORY_ALGORITHMS]
    if unknown:
        raise AssuranceError("ARGUMENT", "unsupported algorithms: %s" % ", ".join(unknown))
    wall_start = datetime.datetime.now(datetime.timezone.utc)
    started = time.time()
    run_state = Run(config, evidence_out)
    for alg in algs:
        is_kem = alg in KEM_PARAMS
        family_files = KEM_FILES if is_kem else DSA_FILES
        program = "vectors_kem" if is_kem else "vectors_sig"
        prefix = ("mlkem_" if is_kem else "mldsa_") + alg.split("-")[-1] + "_"
        evidence_base = {
            "report_version": REPORT_VERSION,
            "contract_version": CONTRACT_VERSION,
            "build": config.label,
            "source_revision": config.source_revision,
            "corpus_revision": os.path.basename(os.path.normpath(vectors_dir)),
            "alg": alg,
            "flags": [],
            "result": "valid",
        }
        if not probe_algorithm(run_state, alg, zeros(KEM_SEED if is_kem else DSA_SEED),
                               evidence_base):
            continue
        expansion_cache = {}
        for suffix, types in family_files:
            name = prefix + suffix + ".json"
            where_file = "%s %s" % (alg, name)
            stats = run_state.new_file(alg, name)
            file_started = time.time()
            try:
                data, digest = load_vector_file(os.path.join(vectors_dir, name),
                                                "ML-KEM" if is_kem else alg, suffix, types,
                                                where_file)
            except AssuranceError as error:
                record_unexecuted(stats, where_file, error.code, error.message)
                stats.unsupported = 1 if error.code == "VECTOR_UNSUPPORTED" else 0
                stats.seconds = time.time() - file_started
                continue
            stats.sha256 = digest
            for group in data["testGroups"]:
                secret_key = None
                group_error = None
                if is_kem and group.get("parameterSet") != alg:
                    group_error = ("VECTOR_SCHEMA",
                                   "%s: parameterSet %r is not %s" % (where_file,
                                                                       group.get("parameterSet"), alg))
                elif not is_kem and suffix == "sign_seed_test":
                    try:
                        seed = group_field({}, group, "privateSeed", where_file + " group",
                                           DSA_SEED)
                        expected_pk = group_field({}, group, "publicKey", where_file + " group",
                                                  DSA_PARAMS[alg].pk)
                        if "privateKeyPkcs8" in group:
                            pkcs8_holds_seed(group["privateKeyPkcs8"], seed,
                                             where_file + " group")
                        if seed in expansion_cache:
                            secret_key = expansion_cache[seed]
                        else:
                            secret_key = expand_private_key(config, alg, seed, expected_pk,
                                                            "%s group %s key expansion"
                                                            % (where_file, group.get("type")))
                            expansion_cache[seed] = secret_key
                    except AssuranceError as error:
                        group_error = (error.code, error.message)
                for tc in group["tests"]:
                    stats.discovered += 1
                    if not isinstance(tc, dict):
                        record_unexecuted(stats, where_file, "VECTOR_SCHEMA",
                                          "test case is not an object")
                        continue
                    where = "%s tc %s" % (where_file, tc.get("tcId"))
                    if group_error is not None:
                        record_unexecuted(stats, where, group_error[0], group_error[1])
                        continue
                    deviation = None
                    base = None
                    try:
                        tc_id = tc.get("tcId")
                        if isinstance(tc_id, bool) or not isinstance(tc_id, int):
                            raise AssuranceError("VECTOR_SCHEMA", "%s: tcId is not an integer"
                                                 % where)
                        deviation = deviation_for(alg, suffix, tc)
                        if is_kem:
                            plans = plan_kem_vector(alg, group["type"], tc, where)
                        elif suffix == "verify_test":
                            plans = plan_dsa_verify_vector(alg, group, tc, where)
                        else:
                            key = secret_key
                            if suffix == "sign_noseed_test":
                                key = group_field(tc, group, "privateKey", where)
                            plans = plan_dsa_sign_vector(alg, group, tc, where, key)
                        flags = tc.get("flags", [])
                        result = tc.get("result")
                        comment = tc.get("comment") if isinstance(tc.get("comment"), str) else ""
                        if flags:
                            klass = "%s/%s/%s" % (group["type"], result, ",".join(flags))
                        elif result == "invalid":
                            klass = "%s/invalid/%s" % (group["type"], comment[:40])
                        else:
                            klass = "%s/valid" % group["type"]
                        base = {
                            "class": klass,
                            "deviation": deviation,
                            "deviation_key": (alg, suffix, tc_id) if deviation is not None
                            else None,
                            "evidence": dict(evidence_base, file=name, vector=tc_id,
                                             flags=list(flags), result=result),
                        }
                    except AssuranceError as error:
                        record_unexecuted(stats, where, error.code, error.message)
                        if error.code == "VECTOR_UNSUPPORTED":
                            stats.unsupported += 1
                        continue
                    for plan in plans:
                        try:
                            execute(run_state, stats, alg, program, plan, where, base)
                        except Fatal as fatal:
                            run_state.fatal = fatal.error
                            break
                    if run_state.fatal is not None:
                        break
                if run_state.fatal is not None:
                    break
            stats.seconds = time.time() - file_started
            if run_state.fatal is not None:
                break
        if run_state.fatal is not None:
            break

    files = [stats.as_dict() for stats in run_state.files]
    vector_files = [item for item in files if not item["file"].startswith("(")]
    totals = {}
    for counter in COUNTERS:
        totals[counter] = sum(item[counter] for item in vector_files)
    evidence = {}
    for item in vector_files:
        for kind, count in item["evidence"].items():
            evidence[kind] = evidence.get(kind, 0) + count
    failed = sum(item["failed"] for item in files)
    # A documented deviation that the corpus never showed is stale: the oracle's
    # behaviour changed, or the corpus did.  It fails the run.
    unused = sorted(key + (op,) for key, deviation in DEVIATIONS.items() for op in deviation.ops
                    if key[0] in algs and key + (op,) not in run_state.used_deviations)
    deviation_records = [record for item in files for record in item["deviation_records"]]
    warnings = sorted({record["warning"] for record in deviation_records
                       if record.get("warning")})
    accepted = bool(deviation_records) and all(record.get("decision") and record.get("warning")
                                               for record in deviation_records)
    status = "FAIL"
    if failed == 0 and totals["unsupported"] == 0 and totals["skipped"] == 0 \
            and totals["discovered"] > 0 and run_state.fatal is None \
            and len(run_state.probes) == len(algs) \
            and all(value == "ok" for value in run_state.probes.values()) \
            and totals["executed"] >= totals["discovered"] and not unused:
        if totals["deviations"] == 0:
            status = "PASS"
        elif accepted and len(deviation_records) == totals["deviations"]:
            status = "PASS_WITH_ACCEPTED_DEVIATIONS"
        else:
            status = "PASS_WITH_DEVIATIONS"
    report = {
        "report_version": REPORT_VERSION,
        "status": status,
        "label": config.label,
        "source_revision": config.source_revision,
        "python": sys.version.split()[0],
        "optimized": not __debug__,
        "contract_version": CONTRACT_VERSION,
        "timeout_seconds": config.timeout,
        "build_dir": config.build_dir,
        "binaries": {},
        "vectors": {
            "directory": vectors_dir,
            "revision": os.path.basename(os.path.normpath(vectors_dir)),
            "files": {item["file"]: item["sha256"] for item in vector_files},
        },
        "algorithms": list(algs),
        "complete_corpus": list(algs) == list(MANDATORY_ALGORITHMS),
        "probes": dict(run_state.probes),
        "started": wall_start.isoformat(),
        "finished": datetime.datetime.now(datetime.timezone.utc).isoformat(),
        "duration_s": round(time.time() - started, 3),
        "totals": totals,
        "evidence": evidence,
        "files": files,
        "fatal": str(run_state.fatal) if run_state.fatal is not None else None,
        "unused_deviations": [list(key) for key in unused],
        "warnings": warnings,
    }
    if config.build_dir:
        for program in ("vectors_kem", "vectors_sig"):
            path = os.path.join(config.build_dir, program)
            try:
                report["binaries"][program] = sha256_file(path)
            except OSError as error:
                report["binaries"][program] = "unreadable: %s" % error
    return report, status


def text_report(report):
    """The report as lines of text."""

    lines = []
    for warning in report.get("warnings", []):
        lines.append(warning)
    lines.append("wycheproof_outcome: build=%s python=%s optimized=%d contract=v%d "
                 "corpus=%s source=%s" % (report["label"], report["python"],
                                          1 if report["optimized"] else 0,
                                          report["contract_version"],
                                          report["vectors"]["revision"],
                                          report["source_revision"]))
    lines.append("probes: %s" % ", ".join("%s %s" % (alg, state)
                                          for alg, state in sorted(report["probes"].items())))
    for item in report["files"]:
        if item["file"].startswith("("):
            continue
        lines.append("%s: discovered %d executed %d passed %d failed %d deviations %d "
                     "unsupported %d skipped %d excluded %d derived %d (failed %d) [%.1f s]"
                     % (item["algorithm"] + " " + item["file"], item["discovered"],
                        item["executed"], item["passed"], item["failed"], item["deviations"],
                        item["unsupported"], item["skipped"], item["excluded"], item["derived"],
                        item["derived_failed"], item["seconds"]))
    totals = report["totals"]
    lines.append("TOTAL: discovered %(discovered)d executed %(executed)d passed %(passed)d "
                 "failed %(failed)d deviations %(deviations)d unsupported %(unsupported)d "
                 "skipped %(skipped)d excluded %(excluded)d; derived checks %(derived)d "
                 "(failed %(derived_failed)d)" % totals)
    lines.append("evidence: %s" % ", ".join("%s %d" % (kind, report["evidence"][kind])
                                            for kind in sorted(report["evidence"])))
    if report["fatal"] is not None:
        lines.append("FATAL: %s" % report["fatal"])
    deviations = [record for item in report["files"] for record in item["deviation_records"]]
    if deviations:
        lines.append("DEVIATIONS (documented, never passes): %d" % len(deviations))
        for record in deviations[:20]:
            lines.append("  %s: %s %s | %s | observed %s | %s"
                         % (record["code"], record["vector"], record["op"], record["message"],
                            record["outcome"], record.get("decision") or "OPEN finding"))
    if report.get("unused_deviations"):
        lines.append("STALE DEVIATION ENTRIES (this corpus never showed them; FAIL): %s"
                     % "; ".join("%s %s tc %s %s" % tuple(key)
                                 for key in report["unused_deviations"]))
    failures = [(item["file"], record) for item in report["files"] for record in item["failures"]]
    if failures:
        lines.append("FAILURES: %d" % len(failures))
        for name, record in failures[:40]:
            lines.append("  [%s] %s %s: %s | observed %s | state %s exit %s"
                         % (record["code"], record["vector"], record["op"] or "",
                            record["message"], record["outcome"], record["state"],
                            record["exit"]))
        if len(failures) > 40:
            lines.append("  ... %d more" % (len(failures) - 40))
    for warning in report.get("warnings", []):
        lines.append(warning)
    lines.append("STATUS: %s" % report["status"])
    return "\n".join(lines)


def main(argv=None):
    parser = argparse.ArgumentParser(
        description="Run the pinned Wycheproof corpus against the liboqs vector programs "
                    "and fail on anything that is not a verified, expected native outcome.")
    parser.add_argument("--build-dir", required=True,
                        help="directory holding the vectors_kem and vectors_sig executables")
    parser.add_argument("--vectors-dir", required=True,
                        help="directory holding the pinned Wycheproof JSON files")
    parser.add_argument("--algs", nargs="+", default=None, metavar="ALG",
                        help="subset of algorithms (a subset run is not release evidence)")
    parser.add_argument("--label", default="unlabelled", help="build configuration label")
    parser.add_argument("--source-revision", default=None, help="revision of the sources tested")
    parser.add_argument("--timeout", type=float, default=None,
                        help="seconds per native run (default %s or %s)"
                             % (DEFAULT_TIMEOUT, TIMEOUT_VARIABLE))
    parser.add_argument("--report", default=None, help="write the JSON report to this file")
    parser.add_argument("--evidence", default=None,
                        help="write one JSON line per native run to this file")
    args = parser.parse_args(argv)
    if args.source_revision is None:
        args.source_revision = os.environ.get("OQS_WYCHEPROOF_SOURCE_REVISION", "unrecorded")
    handle = None
    try:
        config = Config(build_dir=args.build_dir, timeout=args.timeout, label=args.label,
                        source_revision=args.source_revision)
        if args.evidence:
            handle = open(args.evidence, "w")
        report, status = run_corpus(config, args.vectors_dir, args.algs, handle)
    except AssuranceError as error:
        print("wycheproof_outcome: FATAL %s" % error)
        return 2
    finally:
        if handle is not None:
            handle.close()
    if args.report:
        with open(args.report, "w") as out:
            out.write(json.dumps(report, indent=1, sort_keys=True) + "\n")
    print(text_report(report))
    # 0: every operation behaved as the corpus expects.  4: no failure; every
    # deviation shown is accepted by an owner decision and its warning was
    # printed (the deviations are not passes).  3: no failure, but documented
    # deviations without an owner decision were shown: open findings.  1: a
    # failure.  2: the run could not be made (see above).
    return {"PASS": 0, "PASS_WITH_ACCEPTED_DEVIATIONS": 4,
            "PASS_WITH_DEVIATIONS": 3}.get(status, 1)


if __name__ == "__main__":
    sys.exit(main())
