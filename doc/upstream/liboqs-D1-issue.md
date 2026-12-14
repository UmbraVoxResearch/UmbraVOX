# Upstream report to open-quantum-safe/liboqs (paste-ready)

Owner decision of 2026-12-14 (`doc/recovery/OWNER-DECISIONS.md`): the owner
files these reports personally. Two separate issues are suggested, because
they concern different things (a test-harness defect, and a question about
library behaviour). Before filing, re-check that upstream `main` has not
changed `tests/test_wycheproof_vectors.py` since `b1cbbb10` (2026-12-11),
and search the issue tracker again for an existing report.

After filing, record the issue numbers in `contrib/oracles/liboqs-PATCHES.md`
(history table) and in section 5 of `doc/UVX-SEC-001-ORACLE-ASSURANCE.md`.

---

## Issue 1

**Title:** `test_wycheproof_vectors.py` counts crashes and other abnormal exits of the native test programs as expected rejections

**Body:**

The Wycheproof driver `tests/test_wycheproof_vectors.py` decides the outcome
of a negative vector from the exit status of the native program alone. For a
vector whose expected result is `invalid`, any non-zero exit status passes:
a segmentation fault, an abort, a sanitizer report, a timeout kill or an
argument-parsing error is indistinguishable from the library rejecting the
input.

Where (at `main`, `b1cbbb105ca2e1822ccbf8e981cd7a966ec23244`, 2026-12-11):

- `assert result.returncode == 0` / `assert result.returncode != 0` at
  lines 119 and 125;
- the `"k: " in result.stdout` check at line 133;
- the verification and signing branches at lines 152 and 169.

The negative-acceptance logic was introduced by PR #2373 ("Add latest
Wycheproof tests [ML-KEM]", `94662d92`) and PR #2378 ("Add Wycheproof tests
[ML-DSA]", `e0de251b`). Later changes (PR #2366, PR #2387) did not alter it.

Minimal reproduction (derived from the code; we demonstrated it with
subprocess doubles against our vendored copy, not against `main`): replace
`tests/vectors_sig` (or `tests/vectors_kem`) with a program that crashes,
for example `int main(void) { return *(volatile int *)0; }`, and run the
driver. Every vector expected to be `invalid` should then be reported as
passed.

Impact: a regression that makes the library crash on malformed input, or a
build in which the test program cannot run at all, makes the negative
Wycheproof tests more green instead of red.

We corrected this in our vendored copy (based on `7c13b48c`): the native
programs report a versioned outcome contract (a distinct exit status and an
explicit completion line for "rejected by the library", "completed",
"wrong argument" and so on), and the driver supervises each process and
treats any abnormal termination, timeout or unknown status as a failure.
The change, a regression matrix of 60 tests with subprocess doubles and
fault-injection controls, and the record are available, and we are happy to
offer it as a pull request if that approach suits the project.

Credit: the defect was first reported to us by **@jiliheng0123**.

---

## Issue 2

**Title:** ML-DSA signing accepts secret keys with out-of-range `s1`/`s2` coefficients (Wycheproof `InvalidPrivateKey`)

**Body:**

With the pinned Wycheproof corpus (`032b56abd1368843e4def50b4975032ec1ec7ba4`),
the six signing vectors flagged `InvalidPrivateKey` ("The private key
contains out-of-range value(s)", result `invalid`) are signed successfully
by liboqs in debug, release, ASan+UBSan and UBSan builds:

| File | tcId | Comment |
|---|---|---|
| `mldsa_44_sign_noseed_test.json` | 52, 53 | `s1` / `s2` vector out of range |
| `mldsa_65_sign_noseed_test.json` | 56, 57 | `s1` / `s2` vector out of range |
| `mldsa_87_sign_noseed_test.json` | 47, 48 | `s1` / `s2` vector out of range |

As we read FIPS 204, this is conformant: the standard notes that `skDecode`
can return out-of-range values for malformed input and should only be run
on keys from trusted sources, and it does not require the signer to
validate its secret key. Wycheproof is stricter. Is the current behaviour
intended? If so, would the project consider documenting it (and perhaps
marking these vectors as expected-to-sign in the test driver); if not,
would a range check in secret-key decoding be welcome?

For now we record these six vectors as a documented, allowlisted deviation
in our own oracle gate.

Credit: found while remediating the harness defect reported by
**@jiliheng0123**.
