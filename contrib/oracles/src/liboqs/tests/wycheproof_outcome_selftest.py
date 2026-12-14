#!/usr/bin/env python3
# SPDX-License-Identifier: MIT
"""Regression tests for the Wycheproof oracle harness (UVX-SEC-001).

Covers the mandatory matrix RT-01 .. RT-40 of the directive with

* real subprocess test doubles (one script driven by a small specification:
  valid and rejected operations, every kind of abnormal termination, timeout
  with a grandchild, missing and unrunnable executables, malformed, duplicate,
  contradictory, unknown and wrong-version records, sanitizer reports),
* judge-level and planner-level synthetic vectors (classification, missing
  fields, silently omitted vectors, implicit rejection, completion-only
  decapsulation, modulus overflow, identity, empty message and context),
* a verbatim copy of the defective baseline predicates, showing that the
  seven reproduced scenarios of directive section 6 pass there and fail here,
* the pytest adapter (test_wycheproof_vectors.py) run through stub pytest and
  helpers modules,
* native integration tests against the real vector programs when a build
  directory is given,
* a check that no file of the harness contains an ``assert`` statement.

The file itself contains no ``assert`` statement: every check raises
SelftestFailure explicitly, so ``python3 -O`` changes nothing.

Usage:
    python3 wycheproof_outcome_selftest.py [--build-dir DIR] [--vectors-dir DIR] [--label L]
"""

import argparse
import ast
import hashlib
import importlib.util
import json
import os
import re
import re
import shutil
import signal
import stat
import subprocess
import sys
import tempfile
import time
import types
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import wycheproof_outcome as wo  # noqa: E402 (local module next to this file)

BUILD_DIR = None
VECTORS_DIR = None
FAULT_DIR = None
LABEL = "selftest"

ALG = "ML-KEM-768"
OP = "encDecAFT"
SIG_ALG = "ML-DSA-65"
MISSING = object()

DOUBLE_SOURCE = '''#!@PYTHON@
import os
import resource
import signal
import sys
import time

resource.setrlimit(resource.RLIMIT_CORE, (0, 0))
alg = sys.argv[2] if len(sys.argv) > 2 else "-"
op = sys.argv[3] if len(sys.argv) > 3 else "-"
spec = os.environ.get("OQSVEC_DOUBLE_SPEC", "")
codes = @CODES@


def emit(version, outcome, reason, compare, complete):
    sys.stdout.write("OQSVEC v=" + version + " alg=" + alg + " op=" + op + " outcome=" + outcome
                     + " reason=" + reason + " compare=" + compare + " complete=" + complete
                     + chr(10))
    sys.stdout.flush()


for directive in spec.split(chr(10)):
    directive = directive.strip()
    if not directive:
        continue
    kind, _, rest = directive.partition("=")
    text = rest.replace("{alg}", alg).replace("{op}", op)
    if kind == "out":
        sys.stdout.write(text + chr(10))
        sys.stdout.flush()
    elif kind == "err":
        sys.stderr.write(text + chr(10))
        sys.stderr.flush()
    elif kind == "record":
        emit(*text.split(","))
    elif kind == "queue":
        path = os.environ["OQSVEC_DOUBLE_QUEUE"]
        with open(path + ".index") as handle:
            index = int(handle.read())
        with open(path) as handle:
            line = handle.read().split(chr(10))[index]
        with open(path + ".index", "w") as handle:
            handle.write(str(index + 1))
        segments = line.split(";")
        for segment in segments[:-1]:
            name, _, value = segment.partition("=")
            sys.stdout.write(name + ": " + value + chr(10))
        sys.stdout.flush()
        fields = segments[-1].split(",")
        emit(*fields)
        sys.exit(codes.get(fields[1], 6))
    elif kind == "env":
        sys.stdout.write("ENV " + text + "=" + os.environ.get(text, "<unset>") + chr(10))
        sys.stdout.flush()
    elif kind == "exit":
        sys.exit(int(rest))
    elif kind == "signal":
        number = getattr(signal, "SIG" + rest)
        try:
            signal.signal(number, signal.SIG_DFL)
        except OSError:
            pass
        os.kill(os.getpid(), number)
    elif kind == "sleep":
        time.sleep(float(rest))
    elif kind == "fork":
        pid = os.fork()
        if pid == 0:
            time.sleep(120)
            os._exit(0)
        with open(os.environ["OQSVEC_DOUBLE_PIDFILE"], "w") as handle:
            handle.write(str(pid))
        time.sleep(120)
    elif kind == "hang":
        while True:
            time.sleep(60)
    else:
        sys.stderr.write("unknown double directive " + kind + chr(10))
        sys.exit(99)
sys.exit(0)
'''


class SelftestFailure(Exception):
    """A regression check did not hold."""


def recd(outcome, reason="NONE", compare="not_requested", complete=1, version=1):
    """A double specification that prints one record (other output may follow it)."""
    return "record=%d,%s,%s,%s,%d" % (version, outcome, reason, compare, complete)


def recd(outcome, reason="NONE", compare="not_requested", complete=1, version=1):
    """A double specification that prints one record (other output may follow it)."""
    return "record=%d,%s,%s,%s,%d" % (version, outcome, reason, compare, complete)


def rec(outcome, reason="NONE", compare="not_requested", complete=1, version=1, exit=None):
    """A double specification that prints one record and exits with its code."""

    code = wo.EXIT_CODES[outcome] if exit is None else exit
    return recd(outcome, reason, compare, complete, version) + chr(10) + "exit=%d" % code


def z(length):
    return "00" * length


def temp_root():
    """Temp files stay inside the project (TMPDIR, or build/oracle-assurance)."""

    base = os.environ.get("TMPDIR")
    if not base:
        base = os.path.abspath(os.path.join(HERE, "..", "..", "..", "..", "..", "build",
                                            "oracle-assurance"))
        os.makedirs(base, exist_ok=True)
    return base


class Double(object):
    """A controllable stand-in for vectors_kem / vectors_sig."""

    def __init__(self, directory, source=None):
        self.path = os.path.join(directory, "double")
        with open(self.path, "w") as handle:
            handle.write((source or DOUBLE_SOURCE).replace("@PYTHON@", sys.executable)
                         .replace("@CODES@", repr(wo.EXIT_CODES)))
        os.chmod(self.path, stat.S_IRWXU)

    def config(self, spec, timeout=60.0, env=None):
        extra = {"OQSVEC_DOUBLE_SPEC": spec}
        if env:
            extra.update(env)
        return wo.Config(command_prefix=[self.path], timeout=timeout, env_extra=extra,
                         label="double")


class Base(unittest.TestCase):
    def check(self, condition, message):
        if not condition:
            raise SelftestFailure(message)

    def equal(self, actual, expected, message):
        if actual != expected:
            raise SelftestFailure("%s: got %r, expected %r" % (message, actual, expected))

    def fails_value(self, function, message):
        try:
            function()
        except ValueError:
            return
        raise SelftestFailure("%s was accepted" % message)

    def fails(self, code, function, *args, **keywords):
        try:
            function(*args, **keywords)
        except wo.AssuranceError as error:
            self.equal(error.code, code, "failure code for %s" % getattr(function, "__name__", "?"))
            return error
        raise SelftestFailure("expected %s, but the call returned normally" % code)

    def accepted(self, accept, run, alg=ALG, op=OP):
        return wo.judge(run, alg, op, [accept], "test")

    def run_double(self, spec, alg=ALG, op=OP, args=None, timeout=60.0, env=None, config=None):
        config = config or self.double.config(spec, timeout, env)
        return config.run("vectors_kem", alg, op, args if args is not None else [z(32)], "test")


# ---------------------------------------------------------------------------
# Synthetic vectors
# ---------------------------------------------------------------------------

KEM = wo.KEM_PARAMS[ALG]
DSA = wo.DSA_PARAMS[SIG_ALG]


def kem_tc(group_type, result="valid", tc_id=1, **fields):
    base = {"tcId": tc_id, "result": result, "comment": ""}
    if group_type == "MLKEMKeyGen":
        base.update(seed=z(wo.KEM_SEED), ek=z(KEM.ek), dk=z(KEM.dk))
    elif group_type == "MLKEMEncapsTest":
        base.update(m=z(wo.KEM_MESSAGE_REPRESENTATIVE), ek=z(KEM.ek), K=z(wo.KEM_SHARED_SECRET),
                    c=z(KEM.c))
    elif group_type == "MLKEMTest":
        base.update(seed=z(wo.KEM_SEED), ek=z(KEM.ek), c=z(KEM.c), K=z(wo.KEM_SHARED_SECRET))
    else:
        base.update(dk=z(KEM.dk), c=z(KEM.c))
    for name, value in fields.items():
        if value is MISSING:
            base.pop(name, None)
        else:
            base[name] = value
    return base


def dsa_group():
    return {"type": "MlDsaSign", "privateKey": z(DSA.sk), "publicKey": z(DSA.pk),
            "tests": []}


def dsa_tc(result="valid", tc_id=1, **fields):
    base = {"tcId": tc_id, "result": result, "msg": "0011", "sig": z(DSA.sig)}
    for name, value in fields.items():
        if value is MISSING:
            base.pop(name, None)
        else:
            base[name] = value
    return base


# ---------------------------------------------------------------------------
# Subprocess supervision: RT-06 .. RT-18, RT-35, RT-36/37
# ---------------------------------------------------------------------------

class WithDouble(Base):

    @classmethod
    def setUpClass(cls):
        cls.directory = tempfile.mkdtemp(prefix="wycheproof-selftest-", dir=temp_root())
        cls.double = Double(cls.directory)

    @classmethod
    def tearDownClass(cls):
        shutil.rmtree(cls.directory, ignore_errors=True)


class SupervisionTests(WithDouble):

    def test_rt01_valid_operation_with_correct_output_passes(self):
        run = self.run_double(rec("OPERATION_SUCCESS", compare="match"))
        self.equal(run.state, wo.STATE_NORMAL, "state")
        self.accepted(wo.MATCH, run)

    def test_rt02_structural_rejection_passes(self):
        spec = rec("STRUCTURAL_REJECTION", "ARG_LENGTH_EK", complete=0)
        run = self.run_double(spec)
        self.equal(run.state, wo.STATE_NONZERO, "state")
        self.equal(run.exit, 3, "exit status")
        self.accepted(wo.structural("ARG_LENGTH_EK"), run)

    def test_rt03_cryptographic_rejection_passes(self):
        run = self.run_double(rec("CRYPTOGRAPHIC_REJECTION", "VERIFY_REJECTED"))
        self.equal(run.exit, 2, "exit status")
        self.accepted(wo.CRYPTOGRAPHIC_REJECTION, run)

    def test_rt04_invalid_input_unexpectedly_accepted_fails(self):
        run = self.run_double(rec("OPERATION_SUCCESS"))
        self.fails("UNEXPECTED_ACCEPTANCE", self.accepted, wo.structural("ARG_LENGTH_EK"), run)

    def test_rt05_valid_input_incorrectly_rejected_fails(self):
        run = self.run_double(rec("CRYPTOGRAPHIC_REJECTION", "VERIFY_REJECTED"))
        self.fails("UNEXPECTED_REJECTION", self.accepted, wo.MATCH, run)

    def abnormal(self, name, number):
        run = self.run_double("signal=" + name)
        self.equal(run.state, wo.STATE_SIGNAL, "state after " + name)
        self.equal(run.exit, -number, "exit status after " + name)
        self.equal(run.stdout, "", "stdout after " + name)
        self.equal(run.stderr, "", "stderr after " + name)
        self.fails("PROCESS_SIGNAL", self.accepted, wo.MATCH, run)
        self.fails("PROCESS_SIGNAL", self.accepted, wo.structural("ARG_LENGTH_EK"), run)

    def test_rt06_sigsegv_with_empty_output_fails(self):
        self.abnormal("SEGV", signal.SIGSEGV)

    def test_rt07_sigabrt_with_empty_output_fails(self):
        self.abnormal("ABRT", signal.SIGABRT)

    def test_rt08_sigill_fails(self):
        self.abnormal("ILL", signal.SIGILL)

    def test_rt09_sigkill_fails(self):
        self.abnormal("KILL", signal.SIGKILL)

    def test_other_signals_fail(self):
        for name in ("BUS", "FPE", "TERM", "TRAP", "QUIT", "PIPE"):
            self.abnormal(name, getattr(signal, "SIG" + name))

    def test_rt10_unrelated_nonzero_status_fails(self):
        for spec in ("exit=7", "exit=1", "exit=139", "exit=255",
                     "err=[vectors_kem] something unrelated" + chr(10) + "exit=1",
                     "out=k: 0011" + chr(10) + "exit=1"):
            run = self.run_double(spec)
            self.equal(run.state, wo.STATE_NONZERO, "state for " + spec)
            self.fails("RECORD_MISSING", self.accepted, wo.structural("ARG_LENGTH_EK"), run)
            self.fails("RECORD_MISSING", self.accepted, wo.CRYPTOGRAPHIC_REJECTION, run)
        contradictory = rec("OPERATION_SUCCESS", compare="match", exit=3)
        self.fails("RECORD_INCONSISTENT", self.accepted, wo.MATCH, self.run_double(contradictory))

    def test_rt11_marker_then_crash_fails(self):
        # Partial output never establishes completion, whatever follows it.
        crashes = (
            recd("OPERATION_SUCCESS", compare="match") + chr(10) + "signal=SEGV",
            recd("OPERATION_SUCCESS") + chr(10) + "out=k: 0011" + chr(10) + "signal=SEGV",
            "out=k: 00112233" + chr(10) + "signal=SEGV",
            "out=testPassed: 1" + chr(10) + "signal=ABRT",
            "out=k: 00112233" + chr(10) + "signal=KILL",
        )
        for spec in crashes:
            self.fails("PROCESS_SIGNAL", self.accepted, wo.MATCH, self.run_double(spec))
        self.fails("RECORD_MISSING", self.accepted, wo.MATCH,
                   self.run_double("out=k: 00112233" + chr(10) + "exit=139"))
        self.fails("RECORD_MISSING", self.accepted, wo.MATCH,
                   self.run_double("out=testPassed: 1" + chr(10) + "exit=1"))
        late = recd("OPERATION_SUCCESS") + chr(10) + "out=late output" + chr(10) + "exit=0"
        self.fails("RECORD_NOT_LAST", self.accepted, wo.MATCH, self.run_double(late))

    def test_rt12_exit_zero_without_record_fails(self):
        for spec in ("exit=0", "out=k: 0011" + chr(10) + "exit=0",
                     "out=pk: 00" + chr(10) + "out=sk: 00" + chr(10) + "exit=0"):
            self.fails("RECORD_MISSING", self.accepted, wo.MATCH, self.run_double(spec))

    def test_rt13_malformed_record_fails(self):
        head = "out=OQSVEC v=%s alg={alg} op={op} outcome=OPERATION_SUCCESS reason=NONE %s" \
            + chr(10) + "exit=0"
        for spec in (
            "out=OQSVEC v=1 alg={alg} op={op}" + chr(10) + "exit=0",
            head % ("1", "compare=maybe complete=1"),
            head % ("1", "compare=match complete=x"),
            head % ("1", "compare=match"),
            head % ("2x", "compare=match complete=1"),
            head % ("1", "compare=match complete=1 extra"),
        ):
            self.fails("RECORD_MALFORMED", self.accepted, wo.MATCH, self.run_double(spec))
        # A line that merely contains the prefix is not a record.
        inside = "out=prefix OQSVEC v=1 alg={alg} op={op} outcome=OPERATION_SUCCESS " \
            "reason=NONE compare=match complete=1" + chr(10) + "exit=0"
        self.fails("RECORD_MISSING", self.accepted, wo.MATCH, self.run_double(inside))

    def test_rt14_duplicate_or_contradictory_records_fail(self):
        twice = recd("OPERATION_SUCCESS", compare="match") + chr(10) \
            + "record=1,OPERATION_SUCCESS,NONE,match,1" + chr(10) + "exit=0"
        self.fails("RECORD_DUPLICATE", self.accepted, wo.MATCH, self.run_double(twice))
        contradictory = (
            ("OPERATION_SUCCESS", "NONE", "mismatch", 1, 0),
            ("KNOWN_ANSWER_MISMATCH", "SHARED_SECRET", "match", 1, 1),
            ("OPERATION_SUCCESS", "NONE", "not_requested", 0, 0),
            ("STRUCTURAL_REJECTION", "ARG_HEX", "match", 0, 3),
            ("CRYPTOGRAPHIC_REJECTION", "VERIFY_REJECTED", "not_requested", 0, 2),
            ("UNSUPPORTED_OPERATION", "ALGORITHM_NOT_ENABLED", "match", 0, 4),
        )
        for outcome, reason, compare, complete, code in contradictory:
            spec = "record=1,%s,%s,%s,%d" % (outcome, reason, compare, complete)
            spec += chr(10) + "exit=%d" % code
            self.fails("RECORD_INCONSISTENT", self.accepted, wo.MATCH, self.run_double(spec))
        internal = self.run_double(rec("INTERNAL_ERROR", "CONTRADICTORY_RESULT", compare="match"))
        self.fails("OUTCOME_UNEXPECTED", self.accepted, wo.MATCH, internal)

    def test_rt15_unknown_outcome_fails(self):
        unknown = "record=1,SOMETHING_ELSE,NONE,not_requested,1" + chr(10) + "exit=0"
        self.fails("OUTCOME_UNKNOWN", self.accepted, wo.MATCH, self.run_double(unknown))
        reason = "record=1,OPERATION_SUCCESS,ARG_COUNT,not_requested,1" + chr(10) + "exit=0"
        self.fails("OUTCOME_UNKNOWN", self.accepted, wo.MATCH, self.run_double(reason))

    def test_rt16_missing_executable_fails(self):
        config = wo.Config(command_prefix=[os.path.join(self.directory, "not-there")])
        run = config.run("vectors_kem", ALG, OP, [z(32)], "test")
        self.equal(run.state, wo.STATE_LAUNCH_FAILURE, "state")
        self.fails("PROCESS_LAUNCH", self.accepted, wo.MATCH, run)

    def test_rt17_executable_permission_failure_fails(self):
        path = os.path.join(self.directory, "not-executable")
        with open(path, "w") as handle:
            handle.write("#!/bin/sh" + chr(10) + "exit 0" + chr(10))
        if os.geteuid() == 0:
            # Root bypasses mode bits; a directory cannot be executed by anyone.
            path = os.path.join(self.directory, "not-executable-dir")
            os.makedirs(path, exist_ok=True)
        else:
            os.chmod(path, stat.S_IRUSR | stat.S_IWUSR)
        config = wo.Config(command_prefix=[path])
        run = config.run("vectors_kem", ALG, OP, [z(32)], "test")
        self.equal(run.state, wo.STATE_LAUNCH_FAILURE, "state")
        self.fails("PROCESS_LAUNCH", self.accepted, wo.MATCH, run)

    def test_rt18_timeout_fails_and_kills_the_whole_group(self):
        pid_file = os.path.join(self.directory, "grandchild.pid")
        if os.path.exists(pid_file):
            os.remove(pid_file)
        spec = "fork" + chr(10) + "hang"
        started = time.time()
        run = self.run_double(spec, timeout=1.5, env={"OQSVEC_DOUBLE_PIDFILE": pid_file})
        self.check(time.time() - started < 30, "the run did not stop at its deadline")
        self.equal(run.state, wo.STATE_TIMEOUT, "state")
        self.equal(run.exit, -signal.SIGKILL, "the child must be killed and reaped")
        self.fails("PROCESS_TIMEOUT", self.accepted, wo.MATCH, run)
        self.fails("PROCESS_TIMEOUT", self.accepted, wo.structural("ARG_LENGTH_EK"), run)
        self.check(os.path.exists(pid_file), "the double did not report its grandchild")
        with open(pid_file) as handle:
            pid = int(handle.read())
        deadline = time.time() + 15
        while time.time() < deadline:
            try:
                os.kill(pid, 0)
            except ProcessLookupError:
                break
            time.sleep(0.1)
        try:
            os.kill(pid, 0)
            alive = True
        except ProcessLookupError:
            alive = False
        self.check(not alive, "the grandchild %d survived the timeout" % pid)
        plain = self.run_double("hang", timeout=1.5)
        self.equal(plain.state, wo.STATE_TIMEOUT, "state")
        self.fails("PROCESS_TIMEOUT", self.accepted, wo.MATCH, plain)

    def test_bad_arguments_are_refused(self):
        for timeout in (0, -1, float("inf"), float("nan"), "10", True):
            self.fails("ARGUMENT", self.run_double, "exit=0", timeout=timeout)
        for command in ("a string", [], [b"bytes"], ["x" + chr(0) + "y"]):
            self.fails("ARGUMENT", wo.run_native, command, 10)

    def test_environment_is_controlled(self):
        spec = "env=ASAN_OPTIONS" + chr(10) + "env=UBSAN_OPTIONS" + chr(10) + "env=LSAN_OPTIONS" \
            + chr(10) + "env=OQSVEC_DOUBLE_SPEC" + chr(10) \
            + rec("OPERATION_SUCCESS", compare="match")
        run = self.run_double(spec)
        self.accepted(wo.MATCH, run)
        self.check("ENV ASAN_OPTIONS=halt_on_error=1:detect_leaks=1" in run.stdout,
                   "ASan options not applied: " + run.stdout)
        self.check("ENV UBSAN_OPTIONS=halt_on_error=1:print_stacktrace=1" in run.stdout,
                   "UBSan options not applied")
        self.check("ENV LSAN_OPTIONS=<unset>" in run.stdout, "LSan options must not be set")
        self.check("ENV OQSVEC_DOUBLE_SPEC=" in run.stdout, "extra environment not passed")
        for name in wo.SANITIZER_ENVIRONMENT:
            self.fails("ENV_OVERRIDE", self.run_double, "exit=0", env={name: "detect_leaks=0"})

    def test_rt35_sanitizer_finding_fails(self):
        specs = (
            "err==================================================================" + chr(10)
            + "err==12==ERROR: AddressSanitizer: heap-buffer-overflow on address 0x602000000155" + chr(10)
            + rec("OPERATION_SUCCESS", compare="match"),
            "err==12==ERROR: LeakSanitizer: detected memory leaks" + chr(10)
            + rec("OPERATION_SUCCESS", compare="match", exit=0),
            "out=/src/ml-kem.c:314:9: runtime error: signed integer overflow: 2147483647 + 1 cannot be represented in type 'int'" + chr(10)
            + rec("OPERATION_SUCCESS", compare="match", exit=0),
            "err==12==ERROR: UndefinedBehaviorSanitizer: undefined-behavior /src/x.c:1:5" + chr(10)
            + "out=SUMMARY: UndefinedBehaviorSanitizer: undefined-behavior" + chr(10)
            + rec("OPERATION_SUCCESS", compare="match", exit=0),
            "err==12==ERROR: AddressSanitizer:DEADLYSIGNAL" + chr(10)
            + "err==12==ERROR: AddressSanitizer: SEGV on unknown address 0x000000000000" + chr(10)
            + rec("STRUCTURAL_REJECTION", "ARG_LENGTH_EK", complete=0),
            "err==12==ERROR: ThreadSanitizer: data race" + chr(10) + "exit=66",
            "out==1==ERROR: MemorySanitizer: use-of-uninitialized-value" + chr(10) + "exit=0",
        )
        for spec in specs:
            run = self.run_double(spec)
            self.fails("SANITIZER", self.accepted, wo.MATCH, run)
            self.fails("SANITIZER", self.accepted, wo.structural("ARG_LENGTH_EK"), run)

    def test_rt36_37_verdicts_are_identical_under_optimisation(self):
        """The verdict table does not depend on python3 -O (both runs are made
        by the gate; this prints the mode and holds the table)."""

        cases = (
            ("valid", rec("OPERATION_SUCCESS", compare="match"), wo.MATCH, None),
            ("invalid accepted", rec("OPERATION_SUCCESS"), wo.structural("ARG_LENGTH_EK"),
             "UNEXPECTED_ACCEPTANCE"),
            ("valid rejected", rec("CRYPTOGRAPHIC_REJECTION", "VERIFY_REJECTED"), wo.MATCH,
             "UNEXPECTED_REJECTION"),
            ("wrong known answer", rec("KNOWN_ANSWER_MISMATCH", "SHARED_SECRET", "mismatch"),
             wo.MATCH, "KNOWN_ANSWER_MISMATCH"),
            ("crash", "signal=SEGV", wo.MATCH, "PROCESS_SIGNAL"),
            ("abort", "signal=ABRT", wo.structural("ARG_LENGTH_EK"), "PROCESS_SIGNAL"),
            ("unrelated failure", "exit=7", wo.structural("ARG_LENGTH_EK"), "RECORD_MISSING"),
            ("no record", "exit=0", wo.MATCH, "RECORD_MISSING"),
            ("sanitizer", "out=x.c:1:1: runtime error: load of misaligned address" + chr(10)
             + rec("OPERATION_SUCCESS", compare="match", exit=0), wo.MATCH, "SANITIZER"),
        )
        table = {}
        for name, spec, accept, expected in cases:
            run = self.run_double(spec)
            try:
                wo.judge(run, ALG, OP, [accept], "table")
                verdict = "pass"
            except wo.AssuranceError as error:
                verdict = error.code
            table[name] = verdict
        self.equal(table, {
            "valid": "pass",
            "invalid accepted": "UNEXPECTED_ACCEPTANCE",
            "valid rejected": "UNEXPECTED_REJECTION",
            "wrong known answer": "KNOWN_ANSWER_MISMATCH",
            "crash": "PROCESS_SIGNAL",
            "abort": "PROCESS_SIGNAL",
            "unrelated failure": "RECORD_MISSING",
            "no record": "RECORD_MISSING",
            "sanitizer": "SANITIZER",
        }, "verdict table (python optimize=%d)" % sys.flags.optimize)


# ---------------------------------------------------------------------------
# Verdicts, records and private key expansion: RT-19 .. RT-23, RT-28 .. RT-34, RT-38, RT-39
# ---------------------------------------------------------------------------

class VerdictTests(WithDouble):

    def test_rt19_incorrect_known_answer_fails(self):
        run = self.run_double(rec("KNOWN_ANSWER_MISMATCH", "SHARED_SECRET", "mismatch"))
        self.equal(run.exit, 1, "exit status")
        self.fails("KNOWN_ANSWER_MISMATCH", self.accepted, wo.MATCH, run)
        self.fails("KNOWN_ANSWER_MISMATCH", self.accepted, wo.structural("ARG_LENGTH_EK"), run)

    def expansion(self, spec, seed=None, expected_pk=None):
        config = self.double.config(spec)
        return wo.expand_private_key(config, SIG_ALG, seed or z(wo.DSA_SEED),
                                     expected_pk or z(DSA.pk), "expansion")

    def expansion_stdout(self, sk, pk=None):
        """The key lines of a complete key generation, then its record."""
        return "out=pk: %s" % (pk or z(DSA.pk)) + chr(10) + "out=sk: %s" % sk \
            + chr(10) + rec("OPERATION_SUCCESS")

    def test_private_key_expansion_accepts_only_a_complete_result(self):
        self.equal(self.expansion(self.expansion_stdout(z(DSA.sk))), z(DSA.sk), "expanded key")
        upper = self.expansion_stdout(z(DSA.sk).upper(), z(DSA.pk).upper())
        self.equal(self.expansion(upper), z(DSA.sk), "hexadecimal case is normalised")
        self.equal(self.expansion(self.expansion_stdout("AB" * DSA.sk)),
                   "ab" * DSA.sk, "the key is returned in lower case")

    def test_rt20_failed_expansion_fails(self):
        complete = self.expansion_stdout(z(DSA.sk))
        specs = (
            "out=sk: %s" % z(DSA.sk) + chr(10) + "exit=1",
            "out=sk: %s" % z(DSA.sk) + chr(10) + "exit=0",
            rec("KNOWN_ANSWER_MISMATCH", "KEYGEN_OUTPUT", "mismatch"),
            rec("INTERNAL_ERROR", "API_FAILURE"),
            rec("STRUCTURAL_REJECTION", "ARG_LENGTH_RND", complete=0),
            rec("UNSUPPORTED_OPERATION", "ALGORITHM_NOT_ENABLED", complete=0),
            "out=pk: %s" % z(DSA.pk) + chr(10) + "out=sk: %s" % z(DSA.sk) + chr(10) + "exit=0",
            "out=pk: %s" % z(DSA.pk) + chr(10) + "out=sk: %s" % z(DSA.sk) + chr(10) + "exit=1",
            "out=pk: %s" % z(DSA.pk) + chr(10) + "out=sk: %s" % z(DSA.sk) + chr(10) + "signal=ABRT",
            complete.replace(chr(10) + "exit=0", "") + chr(10) + "signal=SEGV",
            recd("OPERATION_SUCCESS") + chr(10) + "out=late output" + chr(10) + "exit=0",
        )
        for spec in specs:
            self.fails("EXPANSION_FAILED", self.expansion, spec)
        self.fails("VECTOR_FIELD", self.expansion, rec("OPERATION_SUCCESS"), seed="zz" + z(31))
        self.fails("VECTOR_FIELD", self.expansion, rec("OPERATION_SUCCESS"), expected_pk="00")

    def test_rt21_incorrect_private_key_length_fails(self):
        for sk in (z(DSA.sk - 1), z(DSA.sk + 1), "00", z(32)):
            self.fails("EXPANSION_LENGTH", self.expansion, self.expansion_stdout(sk))

    def test_rt22_truncated_private_key_output_fails(self):
        truncated = "out=pk: %s" % z(DSA.pk) + chr(10) + "out=sk: %s" \
            % z(DSA.sk)[:2 * DSA.sk - 2] + chr(10) + rec("OPERATION_SUCCESS")
        self.fails("EXPANSION_LENGTH", self.expansion, truncated)
        cut = "out=pk: %s" % z(DSA.pk) + chr(10) + "out=sk: %s" % z(DSA.sk)[:40] + chr(10) \
            + "exit=0"
        self.fails("EXPANSION_FAILED", self.expansion, cut)
        no_key = "out=pk: %s" % z(DSA.pk) + chr(10) + rec("OPERATION_SUCCESS")
        self.fails("EXPANSION_RECORD", self.expansion, no_key)
        no_pk = "out=sk: %s" % z(DSA.sk) + chr(10) + rec("OPERATION_SUCCESS")
        self.fails("EXPANSION_RECORD", self.expansion, no_pk)
        # A key line printed after the record is not part of the result.
        late = recd("OPERATION_SUCCESS") + chr(10) + "out=sk: %s" % z(DSA.sk) \
            + chr(10) + "exit=0"
        self.fails("EXPANSION_FAILED", self.expansion, late)

    def test_rt23_malformed_hexadecimal_fails(self):
        for sk in ("zz" + z(DSA.sk - 1), z(DSA.sk)[:-1], z(DSA.sk) + "0", " " + z(DSA.sk),
                   "0x" + z(DSA.sk - 1), "AB CD" + z(DSA.sk - 3)):
            self.fails("EXPANSION_HEX", self.expansion, self.expansion_stdout(sk))

    def test_expansion_rejects_duplicate_and_contradictory_output(self):
        duplicate = "out=sk: %s" % z(DSA.sk) + chr(10) + "out=sk: %s" % z(DSA.sk) \
            + chr(10) + "out=pk: %s" % z(DSA.pk) + chr(10) + rec("OPERATION_SUCCESS")
        self.fails("EXPANSION_RECORD", self.expansion, duplicate)
        twice = "out=pk: %s" % z(DSA.pk) + chr(10) + self.expansion_stdout(z(DSA.sk))
        self.fails("EXPANSION_RECORD", self.expansion, twice)
        self.fails("EXPANSION_PUBLIC_KEY", self.expansion,
                   self.expansion_stdout(z(DSA.sk), "11" + z(DSA.pk - 1)))
        self.fails("EXPANSION_PUBLIC_KEY", self.expansion,
                   self.expansion_stdout(z(DSA.sk), z(DSA.pk)[:-2]))
        self.fails("EXPANSION_PUBLIC_KEY", self.expansion,
                   self.expansion_stdout(z(DSA.sk), "zz" + z(DSA.pk - 1)))

    def test_rt28_correct_implicit_rejection_passes(self):
        for comment in ("Random ciphertext", "Bit flipped ciphertext"):
            tc = kem_tc("MLKEMTest", comment=comment)
            plan = wo.plan_kem_vector(ALG, "MLKEMTest", tc, "tc")[0]
            self.equal(plan.op, "strcmp", "operation")
            self.equal(len(plan.args), 4, "the expected shared secret must be compared")
            self.equal(plan.args[3], tc["K"], "expected shared secret")
            run = self.run_double(rec("OPERATION_SUCCESS", compare="match"), op="strcmp")
            self.accepted(plan.accepts[0], run, op="strcmp")
        flagged = kem_tc("MLKEMTest", flags=["Strcmp"])
        plan = wo.plan_kem_vector(ALG, "MLKEMTest", flagged, "tc")[0]
        self.equal(plan.args[3], flagged["K"], "expected shared secret")

    def test_rt29_incorrect_implicit_rejection_fails(self):
        tc = kem_tc("MLKEMTest", comment="Bit flipped ciphertext")
        plan = wo.plan_kem_vector(ALG, "MLKEMTest", tc, "tc")[0]
        run = self.run_double(rec("KNOWN_ANSWER_MISMATCH", "SHARED_SECRET", "mismatch"), op="strcmp")
        self.fails("KNOWN_ANSWER_MISMATCH", self.accepted, plan.accepts[0], run, op="strcmp")

    def test_rt30_completion_only_decapsulation(self):
        tc = kem_tc("MLKEMDecapsValidationTest")
        plan = wo.plan_kem_vector(ALG, "MLKEMDecapsValidationTest", tc, "tc")[0]
        self.equal(plan.op, "encDecVAL", "operation")
        self.equal(plan.args, [tc["dk"], tc["c"]], "no expected secret may be passed")
        run = self.run_double(rec("OPERATION_SUCCESS"), op="encDecVAL")
        record = self.accepted(plan.accepts[0], run, op="encDecVAL")
        self.equal(record.compare, "not_requested", "completion is not a comparison")
        self.fails("UNEXPECTED_ACCEPTANCE", self.accepted, plan.accepts[0],
                   self.run_double(rec("OPERATION_SUCCESS", compare="match"), op="encDecVAL"),
                   op="encDecVAL")
        self.fails("KNOWN_ANSWER_MISMATCH", self.accepted, plan.accepts[0],
                   self.run_double(rec("KNOWN_ANSWER_MISMATCH", "SHARED_SECRET", "mismatch"),
                            op="encDecVAL"), op="encDecVAL")
        marker = self.run_double("out=k: 0011" + chr(10) + "signal=SEGV", op="encDecVAL")
        self.fails("PROCESS_SIGNAL", self.accepted, plan.accepts[0], marker, op="encDecVAL")

    def test_rt31_modulus_overflow_rejection_passes(self):
        tc = kem_tc("MLKEMEncapsTest", result="invalid", flags=["ModulusOverflow"])
        plan = wo.plan_kem_vector(ALG, "MLKEMEncapsTest", tc, "tc")[0]
        self.equal(plan.op, "modOverflow", "operation")
        self.equal(plan.evidence, "tool_structural", "evidence label")
        run = self.run_double(rec("STRUCTURAL_REJECTION", "PUBLIC_KEY_MODULUS_CHECK"), op="modOverflow")
        self.accepted(plan.accepts[0], run, op="modOverflow")
        short = kem_tc("MLKEMEncapsTest", result="invalid", comment="Public key is too short",
                       ek=z(KEM.ek - 1))
        plan = wo.plan_kem_vector(ALG, "MLKEMEncapsTest", short, "tc")[0]
        run = self.run_double(rec("STRUCTURAL_REJECTION", "ARG_LENGTH_EK", complete=0), op="modOverflow")
        self.accepted(plan.accepts[0], run, op="modOverflow")

    def test_rt32_unexpected_acceptance_of_unreduced_key_fails(self):
        tc = kem_tc("MLKEMEncapsTest", result="invalid", comment="Public key not reduced")
        plan = wo.plan_kem_vector(ALG, "MLKEMEncapsTest", tc, "tc")[0]
        run = self.run_double(rec("OPERATION_SUCCESS"), op="modOverflow")
        self.fails("UNEXPECTED_ACCEPTANCE", self.accepted, plan.accepts[0], run, op="modOverflow")

    def test_rt33_wrong_algorithm_or_operation_fails(self):
        run = self.run_double(rec("OPERATION_SUCCESS", compare="match"))
        self.fails("RESULT_IDENTITY", wo.judge, run, "ML-KEM-512", OP, [wo.MATCH], "test")
        self.fails("RESULT_IDENTITY", wo.judge, run, ALG, "strcmp", [wo.MATCH], "test")
        # The program names another algorithm than the one under test.
        other = self.run_double(rec("OPERATION_SUCCESS", compare="match"), alg="ML-KEM-512")
        self.fails("RESULT_IDENTITY", self.accepted, wo.MATCH, other)

    def test_rt34_unsupported_contract_version_fails(self):
        for version in (0, 2, 10):
            run = self.run_double(rec("OPERATION_SUCCESS", compare="match", version=version))
            self.fails("RECORD_VERSION", self.accepted, wo.MATCH, run)

    def test_rt38_explicitly_empty_message_and_context_are_preserved(self):
        plan = wo.plan_dsa_sign_vector(SIG_ALG, dsa_group(), dsa_tc(msg="", ctx=""), "tc",
                                       z(DSA.sk))[0]
        self.equal(plan.args[1], "", "an empty message must be passed as empty")
        self.equal(plan.args[3], "", "an empty context must be passed as empty")
        absent = wo.plan_dsa_sign_vector(SIG_ALG, dsa_group(), dsa_tc(ctx=MISSING), "tc",
                                         z(DSA.sk))[0]
        self.equal(absent.args[3], "", "an absent context means no context")
        self.fails("VECTOR_FIELD", wo.plan_dsa_sign_vector, SIG_ALG, dsa_group(),
                   dsa_tc(msg=MISSING), "tc", z(DSA.sk))
        self.fails("VECTOR_FIELD", wo.plan_dsa_sign_vector, SIG_ALG, dsa_group(),
                   dsa_tc(msg=None), "tc", z(DSA.sk))
        verify = {"type": "MlDsaVerify", "publicKey": z(DSA.pk), "tests": []}
        plan = wo.plan_dsa_verify_vector(SIG_ALG, verify, dsa_tc(msg="", ctx=""), "tc")[0]
        self.equal(plan.args, [z(DSA.pk), "", z(DSA.sig), ""], "verification arguments")
        self.fails("VECTOR_FIELD", wo.plan_dsa_verify_vector, SIG_ALG, verify, dsa_tc(msg=MISSING),
                   "tc")
        internal = dsa_tc(flags=["ValidSignature", "Internal"], msg="", mu=z(wo.DSA_MU))
        self.fails("VECTOR_CLASSIFICATION", wo.plan_dsa_sign_vector, SIG_ALG, dsa_group(), internal,
                   "tc", z(DSA.sk))

    def test_rt39_invalid_hexadecimal_transport_input_is_not_normalised(self):
        nowhere = os.path.join(self.directory, "not-there")
        config = wo.Config(command_prefix=[nowhere])
        for seed in ("zz" + z(63), z(64)[:-1], "0x" + z(63), z(64) + " ", " " + z(64)):
            tc = kem_tc("MLKEMKeyGen", seed=seed)
            self.fails("VECTOR_HEX", wo.plan_kem_vector, ALG, "MLKEMKeyGen", tc, "tc")
        run = config.run("vectors_kem", ALG, "keyGen", ["zz" + z(63)], "tc")
        self.equal(run.state, wo.STATE_LAUNCH_FAILURE, "a malformed vector must never be launched")


# ---------------------------------------------------------------------------
# Vector classification and coverage: RT-24 .. RT-27
# ---------------------------------------------------------------------------

class ClassificationTests(Base):

    @classmethod
    def setUpClass(cls):
        cls.directory = tempfile.mkdtemp(prefix="wycheproof-selftest-", dir=temp_root())
        cls.double = Double(cls.directory)
        cls.corpus = os.path.join(cls.directory, "corpus")
        os.makedirs(cls.corpus, exist_ok=True)
        cls.write_corpus()

    @classmethod
    def tearDownClass(cls):
        shutil.rmtree(cls.directory, ignore_errors=True)

    @classmethod
    def write_file(cls, name, groups):
        data = {"algorithm": "ML-KEM" if name.startswith("mlkem") else "ML-DSA-44",
                "header": ["x"],
                "notes": {}, "numberOfTests": sum(len(group["tests"]) for group in groups),
                "schema": "https://raw.githubusercontent.com/C2SP/wycheproof/master/schemas/vm/_ml_kem_test_schema-3.xsd",
                "testGroups": groups}
        with open(os.path.join(cls.corpus, name), "w") as handle:
            json.dump(data, handle)

    @classmethod
    def write_corpus(cls, kem512=True, dsa44=True, mutate=None):
        """A small corpus with every vector class, one vector each (ML-KEM-512
        and ML-DSA-44)."""

        p = wo.KEM_PARAMS["ML-KEM-512"]
        d = wo.DSA_PARAMS["ML-DSA-44"]

        def kem(group_type, tests, **extra):
            group = {"type": group_type, "parameterSet": "ML-KEM-512", "tests": tests}
            group.update(extra)
            return group

        def tc(tc_id, comment, result="valid", flags=None, **fields):
            base = {"tcId": tc_id, "comment": comment, "result": result}
            if flags:
                base["flags"] = flags
            base.update(fields)
            return base

        files = {}
        if kem512:
            files["mlkem_512_keygen_seed_test.json"] = [kem("MLKEMKeyGen", [
                tc(1, "baseline", seed=z(64), ek=z(p.ek), dk=z(p.dk)),
            ])]
            files["mlkem_512_encaps_test.json"] = [
                kem("MLKEMEncapsTest", [tc(1, "", "invalid", ["ModulusOverflow"], ek=z(p.ek),
                                           m=z(64))], source="x"),
                kem("MLKEMEncapsTest", [
                    tc(2, "baseline", m=z(32), ek=z(p.ek), K=z(32), c=z(p.c)),
                    tc(3, "Public key not reduced", "invalid", ek=z(p.ek), m=z(64)),
                    tc(4, "Public key is too short", "invalid", ek=z(p.ek - 1), m=z(64)),
                    tc(5, "Public key is too long", "invalid", ek=z(p.ek + 1), m=z(64)),
                ], source="y"),
            ]
            files["mlkem_512_test.json"] = [
                kem("MLKEMTest", [tc(1, "", flags=["Strcmp"], seed=z(64), ek=z(p.ek), c=z(p.c),
                                     K=z(32))]),
                kem("MLKEMTest", [
                    tc(2, "baseline", seed=z(64), ek=z(p.ek), c=z(p.c), K=z(32)),
                    tc(3, "Bit flipped ciphertext", seed=z(64), ek=z(p.ek), c=z(p.c), K=z(32)),
                    tc(4, "Private key too short", "invalid", seed=z(63), c=z(p.c)),
                    tc(5, "Ciphertext too long", "invalid", seed=z(64), ek=z(p.ek),
                       c=z(p.c + 1)),
                ]),
            ]
            files["mlkem_512_semi_expanded_decaps_test.json"] = [kem("MLKEMDecapsValidationTest", [
                tc(1, "valid", dk=z(p.dk), c=z(p.c)),
                tc(2, "bad length", "invalid", ["IncorrectCiphertextLength"], dk=z(p.dk),
                   c=z(p.c - 1)),
                tc(3, "bad key", "invalid", ["InvalidDecapsulationKey"], dk=z(p.dk), c=z(p.c)),
            ])]
        if dsa44:
            files["mldsa_44_verify_test.json"] = [
                {"type": "MlDsaVerify", "publicKey": z(d.pk), "tests": [
                    tc(1, "baseline", msg="0011", sig=z(d.sig)),
                    tc(2, "flipped", "invalid", ["ModifiedSignature"], msg="0011", sig=z(d.sig)),
                    tc(3, "short", "invalid", ["IncorrectSignatureLength"], msg="0011",
                       sig=z(d.sig - 1)),
                ]},
                {"type": "MlDsaVerify", "publicKey": z(d.pk), "tests": [
                    tc(4, "short key", "invalid", ["IncorrectPublicKeyLength"], publicKey=z(d.pk - 1),
                       msg="0011", sig=z(d.sig)),
                ]},
            ]
            seed = "ab" * 32
            files["mldsa_44_sign_noseed_test.json"] = [
                {"type": "MlDsaSign", "privateKey": z(d.sk), "publicKey": z(d.pk), "tests": [
                    tc(1, "baseline", msg="0011", mu=z(64), sig=z(d.sig)),
                    tc(2, "kat", flags=["ValidSignature", "Internal"], mu=z(64), sig=z(d.sig)),
                    tc(3, "context too long", "invalid", ["InvalidContext"], msg="0011", sig="",
                       ctx="ab" * 256),
                    tc(4, "short key", "invalid", ["IncorrectPrivateKeyLength"], privateKey=z(d.sk - 1),
                       msg="0011", sig=""),
                    # UVX-SEC-001.D1: the corpus expects failure, the oracle signs.
                    tc(52, "private key with s1 vector out of range", "invalid",
                       ["InvalidPrivateKey"], msg="0011", mu=z(64), sig=""),
                    tc(53, "private key with s2 vector out of range", "invalid",
                       ["InvalidPrivateKey"], msg="0011", mu=z(64), sig=""),
                ]},
            ]
            files["mldsa_44_sign_seed_test.json"] = [
                {"type": "MlDsaSign", "privateSeed": seed, "publicKey": z(d.pk),
                 "privateKeyPkcs8": pkcs8(seed), "tests": [
                     tc(1, "baseline", msg="0011", mu=z(64), sig=z(d.sig)),
                     tc(2, "empty context", msg="0011", ctx="", mu=z(64), sig=z(d.sig)),
                 ]},
            ]
        if mutate:
            mutate(files)
        for name, groups in files.items():
            cls.write_file(name, groups)

    def queue(self, algs):
        """Records the double must print, in execution order, for a healthy oracle."""

        lines = ["1,OPERATION_SUCCESS,NONE,not_requested,1"]  # the algorithm probe
        for suffix, types in wo.KEM_FILES:
            data, _ = wo.load_vector_file(os.path.join(self.corpus, "mlkem_512_" + suffix + ".json"),
                                       "ML-KEM", suffix, types, "queue")
            for group in data["testGroups"]:
                for tc in group["tests"]:
                    for plan in wo.plan_kem_vector("ML-KEM-512", group["type"], tc, "queue"):
                        lines.append(planned_line("ML-KEM-512", suffix, tc, plan))
        if "ML-DSA-44" in algs:
            lines.append("1,OPERATION_SUCCESS,NONE,not_requested,1")  # the algorithm probe
            data, _ = wo.load_vector_file(os.path.join(self.corpus, "mldsa_44_verify_test.json"),
                                       "ML-DSA-44", "verify_test", ("MlDsaVerify",), "queue")
            for group in data["testGroups"]:
                for tc in group["tests"]:
                    for plan in wo.plan_dsa_verify_vector("ML-DSA-44", group, tc, "queue"):
                        lines.append(planned_line("ML-DSA-44", "verify_test", tc, plan))
            for suffix in ("sign_noseed_test", "sign_seed_test"):
                data, _ = wo.load_vector_file(os.path.join(self.corpus, "mldsa_44_" + suffix + ".json"),
                                           "ML-DSA-44", suffix, ("MlDsaSign",), "queue")
                for group in data["testGroups"]:
                    key = z(wo.DSA_PARAMS["ML-DSA-44"].sk)
                    if suffix == "sign_seed_test":
                        lines.append(expansion_line("ML-DSA-44"))
                    for tc in group["tests"]:
                        for plan in wo.plan_dsa_sign_vector("ML-DSA-44", group, tc, "queue", key):
                            lines.append(planned_line("ML-DSA-44", suffix, tc, plan))
        return lines

    def corpus_run(self, lines, algs=("ML-KEM-512", "ML-DSA-44")):
        path = os.path.join(self.directory, "queue.txt")
        with open(path, "w") as handle:
            handle.write(chr(10).join(lines) + chr(10))
        with open(path + ".index", "w") as handle:
            handle.write("0")
        config = self.double.config("queue", env={"OQSVEC_DOUBLE_QUEUE": path})
        report, status = wo.run_corpus(config, self.corpus, list(algs))
        return report, status

    def test_rt24_unrecognized_classification_fails(self):
        kem_cases = (
            ("MLKEMEncapsTest", kem_tc("MLKEMEncapsTest", result="weird")),
            ("MLKEMEncapsTest", kem_tc("MLKEMEncapsTest", result="invalid", flags=["NewFlag"])),
            ("MLKEMEncapsTest", kem_tc("MLKEMEncapsTest", flags=["NewFlag"])),
            ("MLKEMEncapsTest", kem_tc("MLKEMEncapsTest", result="invalid",
                                       comment="A new kind of invalid key")),
            ("MLKEMKeyGen", kem_tc("MLKEMKeyGen", result="invalid")),
            ("MLKEMKeyGen", kem_tc("MLKEMKeyGen", flags=["ValidSignature"])),
            ("MLKEMTest", kem_tc("MLKEMTest", result="invalid",
                                 comment="A new kind of invalid ciphertext")),
            ("MLKEMTest", kem_tc("MLKEMTest", flags=["NewFlag"])),
            ("MLKEMTest", kem_tc("MLKEMTest", result="invalid", comment="Private key too short")),
            ("MLKEMDecapsValidationTest", kem_tc("MLKEMDecapsValidationTest", result="invalid",
                                                 flags=["NewFlag"])),
            ("MLKEMDecapsValidationTest", kem_tc("MLKEMDecapsValidationTest", result="invalid",
                                                 flags=["A", "B"])),
            ("MLKEMDecapsValidationTest", kem_tc("MLKEMDecapsValidationTest", result="invalid")),
        )
        for group_type, tc in kem_cases:
            self.fails("VECTOR_CLASSIFICATION", wo.plan_kem_vector, ALG, group_type, tc, "tc")
        # 'acceptable' has no expectation in this oracle: unsupported, never passed.
        for group_type in ("MLKEMEncapsTest", "MLKEMKeyGen", "MLKEMTest",
                           "MLKEMDecapsValidationTest"):
            self.fails("VECTOR_UNSUPPORTED", wo.plan_kem_vector, ALG, group_type,
                       kem_tc(group_type, result="acceptable"), "tc")
        self.fails("VECTOR_SCHEMA", wo.plan_kem_vector, ALG, "MLKEMEncapsTest",
                   kem_tc("MLKEMEncapsTest", flags="ModifiedSignature"), "tc")
        self.fails("VECTOR_SCHEMA", wo.plan_kem_vector, ALG, "MLKEMEncapsTest",
                   kem_tc("MLKEMEncapsTest", flags=["ValidSignature", "ValidSignature"]), "tc")
        for tc in (dsa_tc(result="acceptable"), dsa_tc(result="dubious"),
                   dsa_tc(flags=["NewFlag"]), dsa_tc(result="invalid", flags=["NewFlag"]),
                   dsa_tc(result="invalid")):
            code = "VECTOR_UNSUPPORTED" if tc["result"] == "acceptable" else "VECTOR_CLASSIFICATION"
            self.fails(code, wo.plan_dsa_verify_vector, SIG_ALG, {"publicKey": z(DSA.pk)}, tc, "tc")
            self.fails(code, wo.plan_dsa_sign_vector, SIG_ALG, dsa_group(), tc, "tc", z(DSA.sk))
        # A valid vector whose signature is malformed, truncated, empty or absent.
        for tc, code in ((dsa_tc(sig="zz"), "VECTOR_HEX"),
                         (dsa_tc(sig=z(DSA.sig)[:-1]), "VECTOR_HEX"),
                         (dsa_tc(sig=z(DSA.sig)[:-2]), "VECTOR_FIELD"),
                         (dsa_tc(sig=""), "VECTOR_FIELD"), (dsa_tc(sig=MISSING), "VECTOR_FIELD")):
            self.fails(code, wo.plan_dsa_verify_vector, SIG_ALG, {"publicKey": z(DSA.pk)}, tc,
                       "tc")
            self.fails(code, wo.plan_dsa_sign_vector, SIG_ALG, dsa_group(), tc, "tc", z(DSA.sk))
        self.fails("VECTOR_FIELD", wo.plan_dsa_sign_vector, SIG_ALG, dsa_group(), dsa_tc(), "tc",
                   z(DSA.sk - 1))

    def test_rt25_unsupported_required_vector_type_fails(self):
        self.fails("VECTOR_UNSUPPORTED", wo.plan_kem_vector, ALG, "MLKEMRoundTrip",
                   kem_tc("MLKEMTest"), "tc")
        lines = self.queue(("ML-KEM-512",))
        self.write_corpus(mutate=lambda files: files["mlkem_512_test.json"].append(
            {"type": "MLKEMNewTest", "parameterSet": "ML-KEM-512", "tests": [kem_tc("MLKEMTest")]}))
        try:
            report, status = self.corpus_run(lines, ("ML-KEM-512",))
            self.equal(status, "FAIL", "status")
            self.equal(report["totals"]["unsupported"], 1, "the unsupported type is not reported")
            self.check(any(record["code"] == "VECTOR_UNSUPPORTED"
                           for item in report["files"] for record in item["failures"]),
                       "the unsupported type is not in the failure list")
        finally:
            self.write_corpus()
        # A vector of the class 'acceptable' has no expectation here.
        lines = self.queue(("ML-KEM-512",))
        self.write_corpus(mutate=lambda files: files["mlkem_512_keygen_seed_test.json"][0]
                          ["tests"].append(
                              {"tcId": 2, "comment": "either way", "result": "acceptable",
                               "seed": z(64), "ek": z(wo.KEM_PARAMS["ML-KEM-512"].ek),
                               "dk": z(wo.KEM_PARAMS["ML-KEM-512"].dk)}))
        try:
            report, status = self.corpus_run(lines, ("ML-KEM-512",))
            self.equal(status, "FAIL", "status")
            self.equal(report["totals"]["unsupported"], 1, "'acceptable' is not supported")
            self.equal(report["totals"]["discovered"], 15, "the vector is discovered")
        finally:
            self.write_corpus()

    def test_rt26_missing_required_field_fails(self):
        cases = (
            ("MLKEMEncapsTest", kem_tc("MLKEMEncapsTest", K=MISSING), "VECTOR_FIELD"),
            ("MLKEMEncapsTest", kem_tc("MLKEMEncapsTest", K=None), "VECTOR_FIELD"),
            ("MLKEMEncapsTest", kem_tc("MLKEMEncapsTest", K="001"), "VECTOR_HEX"),
            ("MLKEMEncapsTest", kem_tc("MLKEMEncapsTest", c=""), "VECTOR_FIELD"),
            ("MLKEMEncapsTest", kem_tc("MLKEMEncapsTest", ek=z(KEM.ek - 1)), "VECTOR_FIELD"),
            ("MLKEMEncapsTest", kem_tc("MLKEMEncapsTest", m=""), "VECTOR_FIELD"),
            ("MLKEMEncapsTest", kem_tc("MLKEMEncapsTest", m=z(31)), "VECTOR_FIELD"),
            ("MLKEMKeyGen", kem_tc("MLKEMKeyGen", seed=MISSING), "VECTOR_FIELD"),
            ("MLKEMKeyGen", kem_tc("MLKEMKeyGen", ek=None), "VECTOR_FIELD"),
            ("MLKEMKeyGen", kem_tc("MLKEMKeyGen", dk=z(KEM.dk)[:-1]), "VECTOR_HEX"),
            ("MLKEMTest", kem_tc("MLKEMTest", K=None), "VECTOR_FIELD"),
            ("MLKEMTest", kem_tc("MLKEMTest", c="zz"), "VECTOR_HEX"),
            ("MLKEMTest", kem_tc("MLKEMTest", ek=MISSING), "VECTOR_FIELD"),
            ("MLKEMDecapsValidationTest",
             kem_tc("MLKEMDecapsValidationTest", dk=MISSING), "VECTOR_FIELD"),
            ("MLKEMDecapsValidationTest", kem_tc("MLKEMDecapsValidationTest", dk="00"),
             "VECTOR_FIELD"),
            ("MLKEMDecapsValidationTest", kem_tc("MLKEMDecapsValidationTest", c=None),
             "VECTOR_FIELD"),
        )
        for group_type, tc, code in cases:
            self.fails(code, wo.plan_kem_vector, ALG, group_type, tc, "tc")
        # A missing shared secret is not an error for the completion-only type.
        plans = wo.plan_kem_vector(ALG, "MLKEMDecapsValidationTest",
                                   kem_tc("MLKEMDecapsValidationTest", K=MISSING), "tc")
        self.equal(plans[0].args, [z(KEM.dk), z(KEM.c)], "completion-only decapsulation")

    def test_rt27_no_applicable_vector_is_omitted(self):
        lines = self.queue(("ML-KEM-512", "ML-DSA-44"))
        report, status = self.corpus_run(lines)
        if status not in ("PASS", "PASS_WITH_ACCEPTED_DEVIATIONS"):
            raise SelftestFailure("the healthy synthetic corpus does not pass:\n"
                                  + wo.text_report(report)[-2500:])
        totals = report["totals"]
        self.equal(totals["discovered"], 26, "discovered vectors")
        for name in ("executed", "passed"):
            self.check(totals[name] >= totals["discovered"],
                       "%s (%d) must account for every discovered vector (%d)"
                       % (name, totals[name], totals["discovered"]))
        self.equal(totals["failed"], 0, "failed")
        self.equal(totals["skipped"], 0, "skipped")
        self.equal(totals["excluded"], 0, "excluded")
        # The two out-of-range-key vectors are documented deviations (two
        # signing paths each): executed, reported, never passed.
        self.equal(totals["deviations"], 4, "deviations")
        self.equal(totals["passed"] + totals["deviations"] + totals["failed"], totals["executed"],
                   "every executed operation is a pass, a deviation or a failure")
        self.check(report["status"] == "PASS_WITH_ACCEPTED_DEVIATIONS",
                   "status with the accepted D1 deviations")
        self.equal(report["unused_deviations"], [], "every documented deviation of these "
                   "algorithms was shown")
        # Every planned native run was made, and every run is accounted for:
        # the key expansions and the mandatory-algorithm probes are the only
        # native runs that are not vector operations.
        with open(os.path.join(self.directory, "queue.txt.index")) as handle:
            consumed = int(handle.read())
        expansions = len([line for line in lines if line.startswith("pk=")])
        # The report's totals count vector files only; the probes are separate.
        probes = len(report["probes"])
        self.check(consumed == len(lines)
                   and totals["executed"] + expansions + probes == len(lines),
                   "every native run was expected: %d planned, %d consumed, %d executed, "
                   "%d expansions, %d probes"
                   % (len(lines), consumed, totals["executed"], expansions, probes))
        # A vector whose class is unknown is reported, not dropped.
        self.write_corpus(mutate=lambda files: files["mlkem_512_test.json"][1]["tests"].append(
            {"tcId": 99, "comment": "A new kind of vector", "result": "invalid", "flags": ["New"],
             "seed": z(64), "ek": z(wo.KEM_PARAMS["ML-KEM-512"].ek)}))
        try:
            report, status = self.corpus_run(lines)
            self.equal(status, "FAIL", "status")
            self.equal(report["totals"]["discovered"], 27, "the vector is discovered")
            self.equal(report["totals"]["failed"], 1, "the vector fails")
            recorded = [record for item in report["files"] for record in item["failures"]]
            self.check(any("tc 99" in record["vector"] and record["code"] == "VECTOR_CLASSIFICATION"
                           for record in recorded), "the vector is not in the failure list")
        finally:
            self.write_corpus()
        # A wrong result in the middle of the corpus is attributed to its vector.
        wrong = list(lines)
        wrong[3] = "1,KNOWN_ANSWER_MISMATCH,SHARED_SECRET,mismatch,1"
        report, status = self.corpus_run(wrong)
        self.equal(status, "FAIL", "status")
        self.equal(report["totals"]["failed"], 1, "failed")
        recorded = [record for item in report["files"] for record in item["failures"]]
        self.equal(recorded[0]["code"], "KNOWN_ANSWER_MISMATCH", "failure code")
        self.check("mlkem_512_encaps_test.json tc 2" in recorded[0]["vector"], "attributed vector")
        # A crash is never a rejection.
        self.write_corpus()
        # numberOfTests must equal the vectors the groups hold.
        path = os.path.join(self.corpus, "mlkem_512_keygen_seed_test.json")
        with open(path) as handle:
            data = json.load(handle)
        data["numberOfTests"] = 2
        with open(path, "w") as handle:
            json.dump(data, handle)
        try:
            self.fails("VECTOR_SCHEMA", wo.load_vector_file, path, "ML-KEM", "keygen_seed_test",
                       ("MLKEMKeyGen",), "file")
        finally:
            self.write_corpus()

    def test_deviations_are_reported_and_never_pass(self):
        saved = dict(wo.DEVIATIONS)
        tc = {"tcId": 4, "comment": "short key", "result": "invalid",
              "flags": ["IncorrectPrivateKeyLength"], "privateKey": z(DSA.sk - 1), "msg": "0011",
              "sig": ""}
        plans = wo.plan_dsa_sign_vector(SIG_ALG, dsa_group(), tc, "tc", z(DSA.sk - 1))
        config = self.double.config(rec("OPERATION_SUCCESS"))
        run_state = wo.Run(config, None)
        stats = wo.Run.new_file(run_state, SIG_ALG, "x")
        base = {"class": "c", "deviation": None,
                "evidence": {"file": "f", "vector": 4, "flags": ["IncorrectPrivateKeyLength"],
                             "result": "invalid"}}
        try:
            # Undocumented: the oracle's completion is a failure.
            self.equal(wo.execute(run_state, stats, SIG_ALG, "vectors_sig", plans[0], "tc", base),
                       "fail", "status")
            self.equal(stats.failed, 1, "failed")
            # Documented: reported as a deviation, still not a pass.
            wo.DEVIATIONS[(SIG_ALG, "sign_noseed_test", 4)] = wo.Deviation(
                "UVX-SEC-001.TEST", [wo.COMPLETION], "test deviation", ("sigGen_ext",))
            base["deviation"] = wo.DEVIATIONS[(SIG_ALG, "sign_noseed_test", 4)]
            self.equal(wo.execute(run_state, stats, SIG_ALG, "vectors_sig", plans[0], "tc", base),
                       "deviation", "status")
            self.equal(stats.deviations, 1, "deviations")
            self.equal(stats.passed, 0, "a deviation is not a pass")
        finally:
            wo.DEVIATIONS.clear()
            wo.DEVIATIONS.update(saved)

    def test_rt41_allowlisted_deviation_is_exact_and_warns(self):
        # Owner decision D1 of 2026-12-14: the ML-DSA out-of-range-key vectors
        # are accepted by exact vector, operation and outcome; each run that
        # shows them prints the warning; they are never counted as passes.
        self.fails_value(lambda: wo.Deviation("X", [wo.COMPLETION], "r", ()),
                         "a deviation without operations")
        self.fails_value(lambda: wo.Deviation("X", [wo.COMPLETION], "r", ("sigGen_ext",),
                                              decision="accepted"),
                         "an accepted deviation without its warning")
        keys = sorted(key for key in wo.DEVIATIONS)
        self.equal(len(keys), 6, "allowlisted vectors")
        for key in keys:
            deviation = wo.DEVIATIONS[key]
            self.equal(deviation.ops, ("sigGen_ext", "sigGen_int"), "%s operations" % (key,))
            self.equal(len(deviation.accepts), 1, "%s outcomes" % (key,))
            self.check(deviation.accepts[0] is wo.COMPLETION, "%s outcome" % (key,))
            self.equal(deviation.decision, wo.D1_DECISION, "%s decision" % (key,))
            self.equal(deviation.warning, wo.D1_WARNING, "%s warning" % (key,))
        plan = wo.Plan("sigVer_ext", [], [], "x", "an operation D1 does not cover")
        self.check(not wo.deviation_matches(None, "ML-DSA-44", plan,
                                            wo.DEVIATIONS[keys[0]]),
                   "a deviation must not match an operation it does not list")

        lines = self.queue(("ML-KEM-512", "ML-DSA-44"))
        report, status = self.corpus_run(lines)
        self.equal(status, "PASS_WITH_ACCEPTED_DEVIATIONS", "status")
        self.equal(report["warnings"], [wo.D1_WARNING], "warnings in the report")
        self.equal(report["totals"]["deviations"], 4, "deviations")
        self.equal(report["totals"]["failed"], 0, "failed")
        text = wo.text_report(report)
        self.check(text.splitlines()[0] == wo.D1_WARNING
                   and text.splitlines()[-2] == wo.D1_WARNING,
                   "the warning opens and closes the text report")
        records = [record for item in report["files"] for record in item["deviation_records"]]
        self.equal(sorted(record["op"] for record in records),
                   ["sigGen_ext", "sigGen_ext", "sigGen_int", "sigGen_int"], "operations")

        saved = dict(wo.DEVIATIONS)
        try:
            # Without the owner decision the same deviations are open findings.
            for key in keys:
                wo.DEVIATIONS[key] = wo.Deviation("UVX-SEC-001.D1", [wo.COMPLETION], wo.D1,
                                                  wo.D1_OPS)
            report, status = self.corpus_run(lines)
            self.equal(status, "PASS_WITH_DEVIATIONS", "status without the decision")
            self.equal(report["warnings"], [], "no warning without the decision")
            # An allowlist that omits one operation turns that operation into
            # a failure: nothing outside the list is accepted.
            for key in keys:
                wo.DEVIATIONS[key] = wo.Deviation("UVX-SEC-001.D1", [wo.COMPLETION], wo.D1,
                                                  ("sigGen_ext",), wo.D1_DECISION, wo.D1_WARNING)
            report, status = self.corpus_run(lines)
            self.equal(status, "FAIL", "status with an operation outside the allowlist")
            self.equal(report["totals"]["failed"], 2, "the two sigGen_int runs fail")
            self.equal(report["totals"]["deviations"], 2, "the two sigGen_ext runs")
        finally:
            wo.DEVIATIONS.clear()
            wo.DEVIATIONS.update(saved)


PROBE = "1,OPERATION_SUCCESS,NONE,not_requested,1"


def accept_record(accept):
    return "%d,%s,%s,%s,%d" % (wo.CONTRACT_VERSION, accept.outcome, sorted(accept.reasons)[0],
                               sorted(accept.compare)[0], accept.complete)


def accept_line(plan):
    return accept_record(plan.accepts[0])


def planned_line(alg, suffix, tc, plan):
    """The record a healthy oracle prints for one plan.  A plan that admits no
    result (the corpus expects failure) exists only with a documented
    deviation, whose record is then the expected one."""
    if plan.accepts:
        return accept_line(plan)
    deviation = wo.deviation_for(alg, suffix, tc)
    if deviation is None:
        raise SelftestFailure("plan without an admissible result and without a deviation: "
                              "%s %s tc %s" % (alg, suffix, tc.get("tcId")))
    return accept_record(deviation.accepts[0])


def expansion_line(alg):
    """The record the double prints for a healthy key expansion: the expanded
    private and public keys of the synthetic corpus, then the record."""

    return "pk=%s;sk=%s;1,OPERATION_SUCCESS,NONE,not_requested,1" % (
        z(wo.DSA_PARAMS[alg].pk), z(wo.DSA_PARAMS[alg].sk))


def pkcs8(seed):
    """PKCS#8 SEQUENCE { INTEGER 0, SEQUENCE { OID }, OCTET STRING (80 20 || seed) }."""

    body = bytes.fromhex("020100") + bytes.fromhex("300b0609608648016503040311") \
        + bytes.fromhex("04228020") + bytes.fromhex(seed)
    return "30" + "%02x" % len(body) + body.hex()


# ---------------------------------------------------------------------------
# Defective baseline (WP-02)
# ---------------------------------------------------------------------------

# Verbatim excerpt of tests/test_wycheproof_vectors.py as vendored from
# upstream liboqs f986aea (blob ec9078d74a52; identical in UmbraVOX up to
# and including commit d28d02d1): the two decision functions, lines 110-188
# of the baseline file (sha256 de624553f140a8303de479928ff234125ed6741089b63da77630118718c6fbdf).
REPO = os.path.dirname(os.path.dirname(os.path.dirname(os.path.dirname(
    os.path.dirname(HERE)))))
BASELINE_BLOB = ("d28d02d100343b9a2ae4315e34bbd015f3cd5183:"
                "contrib/oracles/src/liboqs/tests/test_wycheproof_vectors.py")
BASELINE_SHA256 = "395ad47ba40a96dc0d4c5656b1362270094899cd2133ba7b72ff19006e4c22f8"
BASELINE_EXCERPT = r'''
def run_kem_test_case(cmd, tc):
    """
    Executes vector_kem and verifies the exit code.
    The C test harness internally checks values via memcmp() and returns 0 for success.
    """
    result = subprocess.run(cmd, capture_output=True, text=True)
    is_valid = tc.get("result") == "valid"
    cmd_type = cmd[2]

    if cmd_type == "modOverflow":
        # 1. Modulus Overflow edge case
        # vector_kem returns 0 only if it successfully blocked the unreduced key
        assert result.returncode == 0, (
            f"TC {tc['tcId']} FAILED: Accepted unreduced key.\nCmd: {' '.join(cmd)}"
        )
    elif not is_valid:
        # 2. Structural Errors & Expected Rejections
        # Invalid inputs must cause vector_kem to return a non-zero exit code
        assert result.returncode != 0, (
            f"TC {tc['tcId']} FAILED: Expected rejection, but binary accepted it.\nCmd: {' '.join(cmd)}"
        )
    elif cmd_type == "encDecVAL" and "K" not in tc:
        # 3. Standard Valid Tests (Edge Case)
        # Wycheproof's 'semi_expanded' file omits 'K' for valid decapsulation tests.
        # Since we padded 'K' with dummy zeroes for argv parsing, vector_kem memcmp will 
        # intentionally fail (returncode 1). We verify success by checking if it completed decapsulation.
        assert "k: " in result.stdout, (
            f"TC {tc['tcId']} FAILED: Decapsulation failed early.\n"
            f"Stderr: {result.stderr}\nCmd: {' '.join(cmd)}"
        )
    else:
        # 4. All other valid tests must exit cleanly
        assert result.returncode == 0, (
            f"TC {tc['tcId']} FAILED: Rejected valid input.\n"
            f"Stderr: {result.stderr}\nCmd: {' '.join(cmd)}"
        )

def run_sig_test_case(cmd, tc):
    """
    Executes vectors_sig and verifies the exit code against Wycheproof expectations.
    """
    result = subprocess.run(cmd, capture_output=True, text=True)
    is_valid = tc.get("result") == "valid"
    if "sigVer" in cmd[2]:
        # Return code 0 means exact match with expected behavior.
        if result.returncode != 0:
            # Scenario 1 (PASS): Early Rejection. 
            # Invalid input (e.g., bad length) caught before crypto API.
            if not is_valid and "ERROR: OQS_SIG_verify" not in result.stderr and "failed!" not in result.stderr:
                return 
            # Scenario 2 (FAIL): Cryptographic False Accept. 
            # API successfully verified a forged/invalid signature.
            elif not is_valid and "failed!" in result.stderr:
                pytest.fail(f"TC {tc['tcId']} FAILED: Binary accepted an invalid signature.\n"
                            f"Stderr: {result.stderr}\nStdout: {result.stdout}\nCmd: {' '.join(cmd)}")
            # Scenario 3 (FAIL): Unexpected Failure.
            # Valid signature failed verification, or binary crashed.
            else:
                pytest.fail(f"TC {tc['tcId']} FAILED: Verification assertion mismatch.\n"
                            f"Stderr: {result.stderr}\nStdout: {result.stdout}\nCmd: {' '.join(cmd)}")
        # Scenario 4 (PASS): Expected behavior (Valid accepted OR Invalid cryptographically rejected).
    else:
        if result.returncode != 0:
            # Scenario 1 (PASS): Expected Failure.
            # Invalid inputs (e.g., bad key) naturally failed to generate a signature.
            if not is_valid:
                return  
            # Scenario 2 (FAIL): Mismatch or Crash.
            # Valid inputs resulted in bad math; signature didn't match JSON.
            else:
                pytest.fail(f"TC {tc['tcId']} FAILED: Signature generation failed or mismatched.\n"
                            f"Stderr: {result.stderr}\nStdout: {result.stdout}\nCmd: {' '.join(cmd)}")
        else: 
            # Scenario 3 (FAIL): False Match.
            # Invalid test inputs somehow perfectly generated the dummy signature.
            if not is_valid:
                pytest.fail(f"TC {tc['tcId']} FAILED: Generated signature unexpectedly matched invalid test.\n"
                            f"Cmd: {' '.join(cmd)}")
            
'''


class BaselineFailed(Exception):
    pass


def baseline_functions():
    """The baseline decision functions, compiled without optimisation so that
    their ``assert`` statements behave exactly as they did."""

    stub = types.ModuleType("pytest")

    def fail(message):
        raise BaselineFailed(message)

    stub.fail = fail
    namespace = {"subprocess": subprocess, "pytest": stub}
    exec(compile(BASELINE_EXCERPT, "<baseline test_wycheproof_vectors.py>", "exec", optimize=0),
         namespace)
    return namespace["run_kem_test_case"], namespace["run_sig_test_case"]


class BaselineReproductionTests(Base):
    """WP-02: the seven scenarios of directive section 6, against the verbatim
    baseline predicates and against the native outcome contract."""

    @classmethod
    def setUpClass(cls):
        cls.directory = tempfile.mkdtemp(prefix="wycheproof-selftest-", dir=temp_root())
        cls.double = Double(cls.directory)

    @classmethod
    def tearDownClass(cls):
        shutil.rmtree(cls.directory, ignore_errors=True)

    def scenario(self, number, legacy_spec, expected, baseline, cmd, tc, accept, op):
        """The baseline predicate accepts the legacy run; the contract rejects it."""

        os.environ["OQSVEC_DOUBLE_SPEC"] = legacy_spec
        try:
            baseline(cmd, tc)  # raises BaselineFailed only on a baseline failure
        finally:
            del os.environ["OQSVEC_DOUBLE_SPEC"]
        run = self.run_double(legacy_spec, op=op)
        try:
            self.accepted(accept, run, op=op)
        except wo.AssuranceError as error:
            self.equal(error.code, expected, "contract verdict for reproduced scenario %d" % number)
            return
        raise SelftestFailure("reproduced scenario %d passed the contract" % number)

    def test_excerpt_is_the_recorded_baseline(self):
        self.equal(hashlib.sha256(BASELINE_EXCERPT.lstrip("\n").encode("utf-8")).hexdigest(),
                   BASELINE_SHA256, "baseline excerpt digest")
        whole = subprocess.run(["git", "-C", REPO, "show", BASELINE_BLOB], capture_output=True)
        if whole.returncode != 0:
            # No git in the guest (the source disk has no .git): the excerpt is
            # still verified against its recorded digest above.
            return
        self.check(BASELINE_EXCERPT.lstrip("\n").encode("utf-8") in whole.stdout,
                   "the excerpt is not part of the recorded baseline file")

    def test_all_seven_reproduced_scenarios(self):
        run_kem, run_sig = baseline_functions()
        # 1 and 4: an invalid KEM decapsulation input (short ciphertext).
        invalid_kem = kem_tc("MLKEMTest", result="invalid", comment="Ciphertext too short",
                             c="00")
        kem = [self.double.path, ALG, "strcmp", z(wo.KEM_SEED), z(KEM.ek), invalid_kem["c"],
               z(wo.KEM_SHARED_SECRET)]
        plan_kem = wo.plan_kem_vector(ALG, "MLKEMTest", invalid_kem, "tc")[0]
        # 2 and 5: an invalid signature (ModifiedSignature).
        invalid_sig = dsa_tc(result="invalid", flags=["ModifiedSignature"])
        verify = [self.double.path, SIG_ALG, "sigVer_ext", z(DSA.pk), "0011", z(DSA.sig), "",
                  "0"]
        plan_sig = wo.plan_dsa_verify_vector(SIG_ALG, {"publicKey": z(DSA.pk)}, invalid_sig,
                                             "tc")[0]
        # 3 and 6: an invalid signing input (context too long, no signature).
        invalid_sign = dsa_tc(result="invalid", flags=["InvalidContext"], sig="")
        sign = [self.double.path, SIG_ALG, "sigGen_ext", z(DSA.sk), "0011", "", "", z(32)]
        plan_sign = wo.plan_dsa_sign_vector(SIG_ALG, dsa_group(), invalid_sign, "tc",
                                            z(DSA.sk))[0]
        # 7: a valid decapsulation without a known-answer secret.
        valid_decaps = kem_tc("MLKEMDecapsValidationTest")
        decaps = [self.double.path, ALG, "encDecVAL", z(KEM.dk), z(wo.KEM_SHARED_SECRET),
                  z(KEM.c)]
        plan_decaps = wo.plan_kem_vector(ALG, "MLKEMDecapsValidationTest", valid_decaps, "tc")[0]

        crash = "signal=SEGV"
        unrelated = "exit=7"
        failure = "exit=1" + chr(10) + "err=unrelated failure"
        marker = "out=k: 0011" + chr(10) + "signal=SEGV"
        self.scenario(1, crash, "PROCESS_SIGNAL", run_kem, kem, invalid_kem,
                      plan_kem.accepts[0], "strcmp")
        self.scenario(2, crash, "PROCESS_SIGNAL", run_sig, verify, invalid_sig,
                      plan_sig.accepts[0], "sigVer_ext")
        self.scenario(3, crash, "PROCESS_SIGNAL", run_sig, sign, invalid_sign,
                      plan_sign.accepts[0], "sigGen_ext")
        self.scenario(4, unrelated, "RECORD_MISSING", run_kem, kem, invalid_kem,
                      plan_kem.accepts[0], "strcmp")
        self.scenario(5, failure, "RECORD_MISSING", run_sig, verify, invalid_sig,
                      plan_sig.accepts[0], "sigVer_ext")
        self.scenario(6, failure, "RECORD_MISSING", run_sig, sign, invalid_sign,
                      plan_sign.accepts[0], "sigGen_ext")
        self.scenario(7, marker, "PROCESS_SIGNAL", run_kem, decaps, valid_decaps,
                      plan_decaps.accepts[0], "encDecVAL")


# ---------------------------------------------------------------------------
# pytest adapter through stub modules
# ---------------------------------------------------------------------------

class AdapterSkipped(Exception):
    pass


class AdapterFailed(Exception):
    pass


def load_adapter(enabled):
    """Import test_wycheproof_vectors.py with stub pytest and helpers modules."""

    stub = types.ModuleType("pytest")

    class Mark(object):
        @staticmethod
        def parametrize(argnames, argvalues):
            def decorate(function):
                function.param_values = argvalues
                function.param_names = argnames
                return function
            return decorate

    stub.mark = Mark

    def fail(message):
        raise AdapterFailed(message)

    def skip(message):
        raise AdapterSkipped(message)

    stub.fail = fail
    stub.skip = skip
    helpers = types.ModuleType("helpers")
    helpers.filtered_test = lambda function: function
    helpers.available_kems_by_name = lambda: ["ML-KEM-512", "ML-KEM-768", "ML-KEM-1024", "Kyber768"]
    helpers.available_sigs_by_name = lambda: ["ML-DSA-44", "ML-DSA-65", "ML-DSA-87", "Falcon-512"]
    helpers.is_kem_enabled_by_name = lambda name: name in enabled
    helpers.is_sig_enabled_by_name = lambda name: name in enabled
    helpers.get_current_build_dir_name = lambda: os.path.join(HERE, "no-build")
    helpers.cached_requests_get = None
    sys.modules["pytest"] = stub
    sys.modules["helpers"] = helpers
    try:
        spec = importlib.util.spec_from_file_location(
            "test_wycheproof_vectors_shim", os.path.join(HERE, "test_wycheproof_vectors.py"))
        module = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(module)
    finally:
        sys.modules.pop("pytest", None)
        sys.modules.pop("helpers", None)
    return module


def adapter_queue(corpus, kem, dsa, only=None):
    """Records in the adapter's execution order (probe, then each file).
    `only` names one adapter test function (keygen, encaps, decaps, verify,
    sign); the other functions are left out."""

    def wanted(function):
        return only is None or function == only

    lines = []
    if kem:
        kem_id = kem.lower().replace("ml-kem-", "mlkem_")
        for function, suffix, group_type in (
                ("keygen", "keygen_seed_test", "MLKEMKeyGen"),
                ("encaps", "encaps_test", "MLKEMEncapsTest"),
                ("decaps", "test", "MLKEMTest"),
                ("decaps", "semi_expanded_decaps_test", "MLKEMDecapsValidationTest")):
            if not wanted(function):
                continue
            if suffix != "semi_expanded_decaps_test":  # one probe per test function
                lines.append(PROBE)
            data, _ = wo.load_vector_file(os.path.join(corpus, kem_id + "_" + suffix + ".json"),
                                       "ML-KEM", suffix, (group_type,), "queue")
            for group in data["testGroups"]:
                for tc in group["tests"]:
                    for plan in wo.plan_kem_vector(kem, group_type, tc, "queue"):
                        lines.append(planned_line(kem, suffix, tc, plan))
    if dsa:
        dsa_id = dsa.lower().replace("ml-dsa-", "mldsa_")
        if wanted("verify"):
            lines.append(PROBE)
            data, _ = wo.load_vector_file(os.path.join(corpus, dsa_id + "_verify_test.json"),
                                       dsa, "verify_test", ("MlDsaVerify",), "queue")
            for group in data["testGroups"]:
                for tc in group["tests"]:
                    for plan in wo.plan_dsa_verify_vector(dsa, group, tc, "queue"):
                        lines.append(planned_line(dsa, "verify_test", tc, plan))
        if wanted("sign"):
            lines.append(PROBE)
            for suffix in ("sign_noseed_test", "sign_seed_test"):
                data, _ = wo.load_vector_file(
                    os.path.join(corpus, dsa_id + "_" + suffix + ".json"),
                    dsa, suffix, ("MlDsaSign",), "queue")
                for group in data["testGroups"]:
                    expanded = set()
                    for tc in group["tests"]:
                        if suffix == "sign_seed_test":
                            seed = wo.group_field(tc, group, "privateSeed", "queue", wo.DSA_SEED)
                            if seed not in expanded:
                                lines.append(expansion_line(dsa))  # once per seed
                                expanded.add(seed)
                            key = z(wo.DSA_PARAMS[dsa].sk)
                        else:
                            key = wo.group_field(tc, group, "privateKey", "queue")
                        for plan in wo.plan_dsa_sign_vector(dsa, group, tc, "queue", key):
                            lines.append(planned_line(dsa, suffix, tc, plan))
    return lines


class AdapterTests(Base):

    @classmethod
    def setUpClass(cls):
        # unittest runs the classes in name order: the synthetic corpus of the
        # classification tests is created here when they have not run yet.
        if not hasattr(ClassificationTests, "corpus"):
            ClassificationTests.setUpClass()
        cls.directory = tempfile.mkdtemp(prefix="wycheproof-selftest-", dir=temp_root())
        cls.double = Double(cls.directory)

    @classmethod
    def tearDownClass(cls):
        shutil.rmtree(cls.directory, ignore_errors=True)

    def install(self, lines, enabled, vectors_dir):
        path = os.path.join(self.directory, "queue.txt")
        with open(path, "w") as handle:
            handle.write(chr(10).join(lines) + chr(10))
        with open(path + ".index", "w") as handle:
            handle.write("0")
        os.environ["OQSVEC_DOUBLE_SPEC"] = "queue"
        os.environ["OQSVEC_DOUBLE_QUEUE"] = path
        os.environ["OQS_WYCHEPROOF_COMMAND_PREFIX"] = self.double.path
        os.environ["WYCHEPROOF_VECTORS_DIR"] = vectors_dir
        self.addCleanup(os.environ.pop, "OQSVEC_DOUBLE_SPEC", None)
        self.addCleanup(os.environ.pop, "OQSVEC_DOUBLE_QUEUE", None)
        self.addCleanup(os.environ.pop, "OQS_WYCHEPROOF_COMMAND_PREFIX", None)
        self.addCleanup(os.environ.pop, "WYCHEPROOF_VECTORS_DIR", None)
        return load_adapter(enabled)

    def test_disabled_mandatory_algorithm_fails_instead_of_skipping(self):
        self.install(["1,OPERATION_SUCCESS,NONE,not_requested,1"], set(), self.corpus_of("kem"))
        module = load_adapter(set())
        for function, name in ((module.test_wycheproof_vec_kem_keygen, "ML-KEM-512"),
                               (module.test_wycheproof_vec_kem_encaps, "ML-KEM-768"),
                               (module.test_wycheproof_vec_kem_decaps, "ML-KEM-1024"),
                               (module.test_wycheproof_vec_sig_verify, "ML-DSA-44"),
                               (module.test_wycheproof_vec_sig_sign, "ML-DSA-87")):
            try:
                function(name)
            except AdapterFailed as error:
                self.check("disabled" in str(error), "failure text: %s" % error)
            else:
                raise SelftestFailure("%s did not fail for a disabled mandatory algorithm"
                                      % function.__name__)
        for function in (module.test_wycheproof_vec_kem_keygen, module.test_wycheproof_vec_kem_encaps,
                         module.test_wycheproof_vec_kem_decaps):
            try:
                function("Kyber768")
            except AdapterSkipped:
                pass
            else:
                raise SelftestFailure("a non-mandatory algorithm must keep the upstream skip")

    def corpus_of(self, part):
        if part == "synthetic":
            return ClassificationTests.corpus
        return VECTORS_DIR

    def test_every_vector_is_executed_and_a_crash_fails(self):
        corpus = self.corpus_of("synthetic")
        lines = adapter_queue(corpus, "ML-KEM-512", "ML-DSA-44")
        module = self.install(lines, {"ML-KEM-512", "ML-DSA-44", "ML-KEM-768", "ML-KEM-1024",
                                      "ML-DSA-65", "ML-DSA-87"}, corpus)
        for function, name in ((module.test_wycheproof_vec_kem_keygen, "ML-KEM-512"),
                               (module.test_wycheproof_vec_kem_encaps, "ML-KEM-512"),
                               (module.test_wycheproof_vec_kem_decaps, "ML-KEM-512"),
                               (module.test_wycheproof_vec_sig_verify, "ML-DSA-44"),
                               (module.test_wycheproof_vec_sig_sign, "ML-DSA-44")):
            if function is module.test_wycheproof_vec_sig_sign:
                # The two out-of-range-key vectors are documented deviations
                # (UVX-SEC-001.D1): every vector is still executed, and the
                # test fails with the finding.
                try:
                    function(name)
                except AdapterFailed as error:
                    self.check("UVX-SEC-001.D1" in str(error) and "never a pass" in str(error),
                               "failure text: %s" % error)
            else:
                function(name)  # AdapterFailed would propagate: nothing may fail
        with open(os.path.join(self.directory, "queue.txt.index")) as handle:
            self.equal(int(handle.read()), len(lines), "every planned native run was made")
        self.check(len(lines) > 20, "the adapter ran surprisingly few operations: %d" % len(lines))
        # Only the encaps function runs again, on a queue of its own: probe,
        # tc 1, then the first plan of tc 2 (valid).
        wrong = adapter_queue(corpus, "ML-KEM-512", None, only="encaps")
        self.check(len(wrong) > 2, "too few planned operations")
        wrong[2] = "1,KNOWN_ANSWER_MISMATCH,SHARED_SECRET,mismatch,1"
        module = self.install(wrong, {"ML-KEM-512"}, corpus)
        try:
            module.test_wycheproof_vec_kem_encaps("ML-KEM-512")
        except AdapterFailed as error:
            self.check("KNOWN_ANSWER_MISMATCH" in str(error), "failure text: %s" % error)
        else:
            raise SelftestFailure("a known-answer mismatch passed through the adapter")

    def test_crashing_native_program_fails_the_adapter(self):
        corpus = self.corpus_of("synthetic")
        os.environ["OQSVEC_DOUBLE_SPEC"] = "signal=SEGV"
        os.environ["OQS_WYCHEPROOF_COMMAND_PREFIX"] = self.double.path
        os.environ["WYCHEPROOF_VECTORS_DIR"] = corpus
        for name in ("OQSVEC_DOUBLE_SPEC", "OQS_WYCHEPROOF_COMMAND_PREFIX",
                     "WYCHEPROOF_VECTORS_DIR"):
            self.addCleanup(os.environ.pop, name, None)
        module = load_adapter({"ML-KEM-512"})
        for function in (module.test_wycheproof_vec_kem_keygen, module.test_wycheproof_vec_kem_encaps,
                         module.test_wycheproof_vec_kem_decaps):
            try:
                function("ML-KEM-512")
            except AdapterFailed as error:
                self.check("disabled" in str(error) or "PROCESS_SIGNAL" in str(error),
                           "failure text: %s" % error)
            else:
                raise SelftestFailure("%s accepted a crashing native program" % function.__name__)

    def test_missing_vectors_are_not_skipped(self):
        self.install(["1,OPERATION_SUCCESS,NONE,not_requested,1"], {"ML-KEM-512"},
                     os.path.join(self.directory, "no-vectors"))
        module = load_adapter({"ML-KEM-512"})
        try:
            module.test_wycheproof_vec_kem_keygen("ML-KEM-512")
        except AdapterSkipped:
            raise SelftestFailure("missing vectors were skipped")
        except AdapterFailed as error:
            self.check("cannot be read" in str(error), "failure text: %s" % error)
        else:
            raise SelftestFailure("missing vectors were not reported")

    def test_an_unknown_vector_class_fails_the_adapter(self):
        corpus = self.corpus_of("synthetic")
        lines = adapter_queue(corpus, "ML-KEM-512", None)
        self.check(len(lines) >= 3, "too few planned operations")
        ClassificationTests.write_corpus(mutate=lambda files: files[
            "mlkem_512_keygen_seed_test.json"][0]["tests"].append(
                {"tcId": 77, "comment": "new", "result": "invalid", "seed": z(64)}))
        try:
            self.install(lines, {"ML-KEM-512"}, corpus)
            module = load_adapter({"ML-KEM-512"})
            try:
                module.test_wycheproof_vec_kem_keygen("ML-KEM-512")
            except AdapterFailed as error:
                self.check("77" in str(error) and "VECTOR_CLASSIFICATION" in str(error),
                           "failure text: %s" % error)
            else:
                raise SelftestFailure("an unknown vector class passed the adapter")
        finally:
            ClassificationTests.write_corpus()

    def test_expansion_is_strict_through_the_adapter(self):
        module = load_adapter({"ML-DSA-44"})
        seed = "ab" * 32
        config = self.double.config("out=sk: %s" % z(wo.DSA_PARAMS["ML-DSA-44"].sk) + chr(10)
                                    + "exit=0")
        self.fails("EXPANSION_FAILED", module.expand_private_key_from_seed, config, "ML-DSA-44",
                   seed, z(wo.DSA_PARAMS["ML-DSA-44"].pk))


# ---------------------------------------------------------------------------
# Native integration tests (real vector programs)
# ---------------------------------------------------------------------------

class NativeIntegrationTests(Base):
    """Controlled native runs against the built vector programs."""

    def setUp(self):
        if BUILD_DIR is None or VECTORS_DIR is None:
            raise unittest.SkipTest("native integration needs --build-dir and --vectors-dir")
        self.config = wo.Config(build_dir=BUILD_DIR, label=LABEL, source_revision="selftest")

    def corpus(self, alg, suffix, types):
        name = ("mlkem_" if alg in wo.KEM_PARAMS else "mldsa_") + alg.split("-")[-1] + "_" \
            + suffix + ".json"
        # The corpus names the family for ML-KEM and the parameter set for ML-DSA.
        family = "ML-KEM" if alg in wo.KEM_PARAMS else alg
        data, _ = wo.load_vector_file(os.path.join(VECTORS_DIR, name), family, suffix, types, name)
        return data

    def plan_run(self, alg, program, plan, where):
        run = self.config.run(program, alg, plan.op, plan.args, where)
        return run, wo.judge(run, alg, plan.op, plan.accepts, where)

    def test_rt01_03_19_28_40_real_vectors_every_parameter_set(self):
        for alg in wo.MANDATORY_ALGORITHMS:
            is_kem = alg in wo.KEM_PARAMS
            program = "vectors_kem" if is_kem else "vectors_sig"
            # RT-40: the mandatory algorithm is enabled in this build.
            run = self.config.run(program, alg, "keyGen", [z(64 if is_kem else 32)], alg)
            wo.judge(run, alg, "keyGen", [wo.COMPLETION], "%s probe" % alg)
            if is_kem:
                keygen = self.corpus(alg, "keygen_seed_test", ("MLKEMKeyGen",))["testGroups"][0]
                plans = wo.plan_kem_vector(alg, "MLKEMKeyGen", keygen["tests"][0], alg)
                _, record = self.plan_run(alg, program, plans[0], "%s RT-01" % alg)
                self.equal(record.compare, "match", "%s known-answer comparison" % alg)
                # RT-19: a wrong known answer is a mismatch, never a rejection.
                wrong = dict(keygen["tests"][0])
                wrong["dk"] = wo.flip_last_byte(wrong["dk"], "x")
                bad = wo.plan_kem_vector(alg, "MLKEMKeyGen", wrong, alg)[0]
                run = self.config.run(program, alg, bad.op, bad.args, "%s RT-19" % alg)
                self.fails("KNOWN_ANSWER_MISMATCH", wo.judge, run, alg, bad.op, bad.accepts,
                           "%s RT-19" % alg)
                # RT-28 / RT-29: implicit rejection.
                tests = self.corpus(alg, "test", ("MLKEMTest",))["testGroups"][1]["tests"]
                implicit = [tc for tc in tests if tc.get("comment") == "Bit flipped ciphertext"][0]
                plan = wo.plan_kem_vector(alg, "MLKEMTest", implicit, alg)[0]
                _, record = self.plan_run(alg, program, plan, "%s RT-28" % alg)
                self.equal(record.compare, "match", "%s implicit rejection known answer" % alg)
                altered = dict(implicit)
                altered["K"] = wo.flip_last_byte(altered["K"], "x")
                plan = wo.plan_kem_vector(alg, "MLKEMTest", altered, alg)[0]
                run = self.config.run(program, alg, plan.op, plan.args, "%s RT-29" % alg)
                self.fails("KNOWN_ANSWER_MISMATCH", wo.judge, run, alg, plan.op, plan.accepts,
                           "%s RT-29" % alg)
                # RT-30: completion-only decapsulation.
                decaps = self.corpus(alg, "semi_expanded_decaps_test",
                                     ("MLKEMDecapsValidationTest",))["testGroups"][0]["tests"][0]
                plan = wo.plan_kem_vector(alg, "MLKEMDecapsValidationTest", decaps, alg)[0]
                self.equal(len(plan.args), 2, "%s no expected secret" % alg)
                _, record = self.plan_run(alg, program, plan, "%s RT-30" % alg)
                self.equal(record.compare, "not_requested", "%s completion is no comparison" % alg)
                # RT-31: modulus overflow.
                encap = self.corpus(alg, "encaps_test", ("MLKEMEncapsTest",))["testGroups"][0]
                plan = wo.plan_kem_vector(alg, "MLKEMEncapsTest", encap["tests"][0], alg)[0]
                _, record = self.plan_run(alg, program, plan, "%s RT-31" % alg)
                self.equal(record.reason, "PUBLIC_KEY_MODULUS_CHECK", "%s modulus check" % alg)
            else:
                noseed = self.corpus(alg, "sign_noseed_test", ("MlDsaSign",))["testGroups"][0]
                plan = wo.plan_dsa_sign_vector(alg, noseed, noseed["tests"][0], alg,
                                               noseed["privateKey"])[0]
                _, record = self.plan_run(alg, program, plan, "%s RT-01" % alg)
                self.equal(record.compare, "match", "%s signature known answer" % alg)
                verify = self.corpus(alg, "verify_test", ("MlDsaVerify",))["testGroups"][0]
                valid = verify["tests"][0]
                plan = wo.plan_dsa_verify_vector(alg, verify, valid, alg)[0]
                self.plan_run(alg, program, plan, "%s verify" % alg)
                # RT-03: the flipped signature is rejected by verification.
                plan = wo.plan_dsa_verify_vector(alg, verify, valid, alg)[1]
                _, record = self.plan_run(alg, program, plan, "%s RT-03" % alg)
                self.equal(record.reason, "VERIFY_REJECTED", "%s rejection reason" % alg)
                # UVX-SEC-001.D1: the oracle signs with an out-of-range private
                # key.  Nothing is admissible, and the record is exactly the
                # documented deviation, on both signing paths.
                out_of_range = [(group, tc) for group in self.corpus(
                    alg, "sign_noseed_test", ("MlDsaSign",))["testGroups"]
                    for tc in group["tests"] if tc.get("flags") == ["InvalidPrivateKey"]]
                self.check(len(out_of_range) == 2, "%s out-of-range-key vectors" % alg)
                for group, tc in out_of_range:
                    self.check(wo.deviation_for(alg, "sign_noseed_test", tc) is not None
                               and wo.deviation_for(alg, "sign_noseed_test", tc).finding
                               == "UVX-SEC-001.D1", "%s tc %s has no D1 entry" % (alg, tc["tcId"]))
                    plans = wo.plan_dsa_sign_vector(alg, group, tc, alg, group["privateKey"])
                    self.equal(len(plans), 2, "signing paths of the out-of-range key")
                    for plan in plans:
                        self.equal(plan.accepts, [], "nothing is admissible")
                        run = self.config.run(program, alg, plan.op, plan.args, "%s D1" % alg)
                        self.fails("UNEXPECTED_ACCEPTANCE", wo.judge, run, alg, plan.op,
                                   plan.accepts, "%s D1" % alg)
                        self.check(wo.deviation_matches(run, alg, plan,
                                                        wo.deviation_for(alg, "sign_noseed_test",
                                                                         tc)),
                                   "%s D1: the oracle no longer shows the documented deviation" % alg)

    def test_rt02_33_39_structural_identity_and_transport_errors(self):
        run = self.config.run("vectors_kem", ALG, "encDecAFT",
                              [z(32), z(KEM.ek - 1), z(32), z(KEM.c)], "RT-02 kem")
        record = wo.judge(run, ALG, "encDecAFT", [wo.structural("ARG_LENGTH_EK")], "RT-02 kem")
        self.equal(record.complete, 0, "the library was not reached")
        run = self.config.run("vectors_sig", SIG_ALG, "sigVer_ext",
                              [z(DSA.pk - 1), "0011", z(DSA.sig), ""], "RT-02 sig")
        wo.judge(run, SIG_ALG, "sigVer_ext", [wo.structural("ARG_LENGTH_PK")], "RT-02 sig")
        # RT-33: the record names what was requested; a mismatch is detected.
        run = self.config.run("vectors_kem", "ML-KEM-512", "keyGen", [z(64)], "RT-33")
        self.fails("RESULT_IDENTITY", wo.judge, run, ALG, "keyGen", [wo.COMPLETION], "RT-33")
        # RT-39: malformed transport hexadecimal is rejected, not normalised.
        # The tool checks the length of an argument before its hexadecimal form.
        for seed, reason in (("zz" + z(63), "ARG_HEX"), (z(64)[:-1], "ARG_LENGTH_SEED"),
                             ("gg", "ARG_LENGTH_SEED")):
            run = self.config.run("vectors_kem", ALG, "keyGen", [seed], "RT-39")
            record = wo.judge(run, ALG, "keyGen", [wo.structural(reason)], "RT-39")
            self.equal(record.complete, 0, "the library was not reached")
        # Invocation errors are distinguished from rejections.
        run = self.config.run("vectors_kem", ALG, "noSuchOperation", [z(32)], "invocation")
        wo.judge(run, ALG, "noSuchOperation", [wo.Accept("INVALID_TEST_INVOCATION",
                                                          ("OPERATION_UNKNOWN",),
                                                          ("not_requested",), 0)], "invocation")
        run = self.config.run("vectors_kem", ALG, "encDecAFT", [z(32)], "invocation")
        wo.judge(run, ALG, "encDecAFT", [wo.Accept("INVALID_TEST_INVOCATION", ("ARG_COUNT",),
                                                    ("not_requested",), 0)], "invocation")
        run = self.config.run("vectors_kem", "ML-KEM-NONE", "keyGen", [z(64)], "invocation")
        wo.judge(run, "ML-KEM-NONE", "keyGen", [wo.Accept("UNSUPPORTED_OPERATION",
                                                          ("ALGORITHM_NOT_ENABLED",),
                                                          ("not_requested",), 0)], "invocation")
        self.fails("OUTCOME_UNEXPECTED", wo.judge, run, "ML-KEM-NONE", "keyGen",
                   [wo.COMPLETION], "a disabled algorithm must not pass as a valid run")

    def test_rt20_real_key_expansion(self):
        data = self.corpus(SIG_ALG, "sign_seed_test", ("MlDsaSign",))
        group = data["testGroups"][0]
        seed = group["privateSeed"]
        key = wo.expand_private_key(self.config, SIG_ALG, seed, group["publicKey"], "RT-20")
        self.equal(len(key), 2 * DSA.sk, "expanded key length")
        again = wo.expand_private_key(self.config, SIG_ALG, seed, group["publicKey"], "RT-20")
        self.equal(key, again, "expansion is deterministic")
        self.fails("EXPANSION_PUBLIC_KEY", wo.expand_private_key, self.config, SIG_ALG, seed,
                   wo.flip_last_byte(group["publicKey"], "x"), "RT-20")
        # A malformed seed is refused before any native run.
        self.fails("VECTOR_FIELD", wo.expand_private_key, self.config, SIG_ALG, "zz" + z(31),
                   group["publicKey"], "RT-20")

    def test_legacy_invocation_is_preserved(self):
        """Without --result-v1 the programs keep their stdout and exit contract."""

        keygen = self.corpus(ALG, "keygen_seed_test", ("MLKEMKeyGen",))["testGroups"][0]["tests"][0]
        legacy = [os.path.join(BUILD_DIR, "vectors_kem"), ALG, "keyGen", keygen["seed"],
                  keygen["ek"], keygen["dk"]]
        run = wo.run_native(legacy, 120.0, None, "legacy")
        self.equal(run.state, wo.STATE_NORMAL, "legacy success exits 0")
        self.check(run.stdout.startswith("ek: "), "legacy key lines: %r" % run.stdout[:20])
        self.check("OQSVEC" not in run.stdout, "no record in legacy mode")
        self.check(not run.stderr.strip(), "legacy success is silent on stderr: %r" % run.stderr)
        altered = list(legacy)
        altered[-1] = wo.flip_last_byte(altered[-1], "x")
        run = wo.run_native(altered, 120.0, None, "legacy")
        self.equal(run.state, wo.STATE_NONZERO, "legacy mismatch exits nonzero")
        self.check("OQSVEC" not in run.stdout, "no record in legacy mode")


class FaultControlTests(Base):
    """RT-35 with real sanitizer output: the fault-injection controls the gate
    builds with and without sanitizers, run exactly like a native operation."""

    def setUp(self):
        if BUILD_DIR is None or VECTORS_DIR is None:
            raise unittest.SkipTest("native integration needs --build-dir and --vectors-dir")
        if FAULT_DIR is None:
            raise SelftestFailure("native integration needs --fault-dir: the gate builds the "
                                  "fault-injection controls")
        self.config = wo.Config(build_dir=FAULT_DIR, label=LABEL, source_revision="selftest")

    def control(self, kind, mode):
        run = self.config.run("oqsvec_fault-" + kind, ALG, mode, [],
                              "fault control %s %s" % (kind, mode))
        return run, wo.sanitizer_marker(run)

    def test_rt35_real_sanitizer_findings_fail_the_operation(self):
        for mode, marker in (("leak", "LeakSanitizer"), ("uaf", "AddressSanitizer"),
                             ("ub", "runtime error:")):
            run, found = self.control("asan", mode)
            self.check(found is not None and marker in found,
                       "no %s report for the %s fault: %r (state=%s exit=%r stderr=%r)"
                       % (marker, mode, found, run.state, run.exit, run.stderr[-300:]))
            self.fails("SANITIZER", wo.judge, run, ALG, mode, [wo.COMPLETION], "fault control")
        # The same faults without a sanitizer leave no trace: that is why the
        # sanitized builds exist.
        for mode in ("leak", "uaf", "ub"):
            run, found = self.control("plain", mode)
            self.equal(found, None, "marker without a sanitizer (%s)" % mode)
            self.equal(run.state, wo.STATE_NORMAL, "state without a sanitizer (%s)" % mode)
            self.fails("RECORD_MISSING", wo.judge, run, ALG, mode, [wo.COMPLETION],
                       "fault control")
        # A clean run under the sanitizers is an ordinary operation.
        run, found = self.control("asan", "ok")
        self.equal(found, None, "marker on a clean sanitized run")
        record = wo.judge(run, ALG, "ok", [wo.COMPLETION], "clean sanitized run")
        self.equal(record.complete, 1, "completion of the clean sanitized run")


# ---------------------------------------------------------------------------
# No assert statements anywhere in the harness
# ---------------------------------------------------------------------------

class SourceTests(Base):

    def test_no_assert_statements(self):
        for name in ("wycheproof_outcome.py", "wycheproof_outcome_selftest.py",
                     "test_wycheproof_vectors.py"):
            with open(os.path.join(HERE, name), "rb") as handle:
                source = handle.read()
            tree = ast.parse(source.decode("utf-8"), name)
            statements = [node for node in ast.walk(tree) if isinstance(node, ast.Assert)]
            self.equal(statements, [], "assert statements in " + name)
            if name != "wycheproof_outcome_selftest.py":  # this file names it in this check
                self.check(b"pytest.approx" not in source, "approximate comparison in " + name)

    def test_native_sources_report_only_contract_outcomes_and_reasons(self):
        call = re.compile(r'oqsvec_result\(\s*"([A-Z_]+)"\s*,\s*"([A-Z_]+)"\s*\)')
        mismatch = re.compile(r'oqsvec_mismatch\(\s*"([A-Z_]+)"\s*\)')
        reported = set()
        for name in ("vectors_kem.c", "vectors_sig.c", "oqsvec_result.h"):
            with open(os.path.join(HERE, name)) as handle:
                source = handle.read()
            for outcome, reason in call.findall(source):
                self.check(reason in wo.REASONS.get(outcome, ()),
                           "%s reports %s/%s, which is not in the contract"
                           % (name, outcome, reason))
                reported.add((outcome, reason))
            for reason in mismatch.findall(source):
                self.check(reason in wo.REASONS["KNOWN_ANSWER_MISMATCH"],
                           "%s reports a known-answer mismatch on %s, which is not in the "
                           "contract" % (name, reason))
                reported.add(("KNOWN_ANSWER_MISMATCH", reason))
        with open(os.path.join(HERE, "oqsvec_result.h")) as handle:
            header = handle.read()
        # The length checks name their argument by string concatenation.
        for reason in sorted(wo.REASONS["STRUCTURAL_REJECTION"]):
            if reason.startswith("ARG_LENGTH_"):
                self.check('"ARG_LENGTH_"' in header, "the header does not build ARG_LENGTH_*")
                reported.add(("STRUCTURAL_REJECTION", reason))
        # A path that sets no result reports the initial values.
        self.check('oqsvec_outcome = "INTERNAL_ERROR"' in header
                   and 'oqsvec_reason = "NO_RESULT_SET"' in header,
                   "the header does not start from INTERNAL_ERROR / NO_RESULT_SET")
        reported.add(("INTERNAL_ERROR", "NO_RESULT_SET"))
        table = {(outcome, reason) for outcome in wo.REASONS for reason in wo.REASONS[outcome]}
        self.equal(reported, table, "outcomes and reasons the native sources can report")

    def test_contract_tables_match_the_header(self):
        with open(os.path.join(HERE, "oqsvec_result.h")) as handle:
            header = handle.read()
        for outcome, code in wo.EXIT_CODES.items():
            self.check("OQSVEC_EXIT_%s = %d" % (outcome, code) in header,
                       "exit code of %s differs from oqsvec_result.h" % outcome)
            for reason in sorted(wo.REASONS[outcome]):
                self.check(re.search(r'#define\s+OQSVEC_REASON_%s\s+"%s"' % (reason, reason),
                                     header) is not None,
                           "reason %s is not in oqsvec_result.h" % reason)
        # The header's table holds every reason once, under its own name, and
        # nothing else.
        macros = dict(re.findall(r'#define\s+(OQSVEC_REASON_[A-Z_]+)\s+"([A-Z_]+)"', header))
        reasons = {reason for outcome in wo.REASONS for reason in wo.REASONS[outcome]}
        self.equal(set(macros.values()), reasons, "reasons in the oqsvec_result.h table")
        self.check(all(name == "OQSVEC_REASON_" + value for name, value in macros.items()),
                   "a macro name differs from its value in oqsvec_result.h")
        self.equal(wo.CONTRACT_VERSION, 1, "contract version")
        self.check("#define OQSVEC_VERSION %d" % wo.CONTRACT_VERSION in header,
                   "contract version differs from oqsvec_result.h")
        self.equal("OQSVEC " , wo.RECORD_PREFIX, "record prefix")
        self.check('#define OQSVEC_PREFIX "OQSVEC "' in header, "record prefix differs")


def main(argv=None):
    global BUILD_DIR, VECTORS_DIR, FAULT_DIR, LABEL
    parser = argparse.ArgumentParser(description=__doc__.split(chr(10))[1])
    parser.add_argument("--build-dir", help="directory holding vectors_kem and vectors_sig")
    parser.add_argument("--vectors-dir", help="directory holding the pinned Wycheproof corpus")
    parser.add_argument("--label", default="selftest")
    parser.add_argument("--fault-dir",
                        help="directory holding the fault-injection controls oqsvec_fault-asan "
                             "and oqsvec_fault-plain")
    args, rest = parser.parse_known_args(argv)
    BUILD_DIR = args.build_dir
    VECTORS_DIR = args.vectors_dir
    FAULT_DIR = args.fault_dir
    LABEL = args.label
    if (BUILD_DIR is None) != (VECTORS_DIR is None):
        parser.error("--build-dir and --vectors-dir go together")
    print("wycheproof_outcome_selftest: python %s optimize=%d native=%s"
          % (sys.version.split()[0], sys.flags.optimize,
             "RUN" if BUILD_DIR else "NOT RUN"))
    program = unittest.main(argv=[sys.argv[0]] + rest, exit=False, verbosity=2)
    skipped = len(program.result.skipped)
    # A skipped test is not a pass.  Only the native integration tests may be
    # skipped, and only when no --build-dir was given at all.
    ok = program.result.wasSuccessful() and (skipped == 0 or BUILD_DIR is None)
    print("wycheproof_outcome_selftest: tests=%d failures=%d errors=%d skipped=%d -> %s"
          % (program.result.testsRun, len(program.result.failures), len(program.result.errors),
             len(program.result.skipped), "PASS" if ok else "FAIL"))
    return 0 if ok else 1


if __name__ == "__main__":
    sys.exit(main())
