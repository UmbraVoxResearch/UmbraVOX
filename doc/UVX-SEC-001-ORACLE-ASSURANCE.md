# UVX-SEC-001 — Cryptographic Oracle Test Assurance Failure

Finding register, baseline inventory and remediation record for
[UmbraVoxResearch/UmbraVOX issue #1](https://github.com/UmbraVoxResearch/UmbraVOX/issues/1),
"Negative Wycheproof harnesses count native crashes as expected rejections"
(reported 2026-12-02 by `jiliheng0123`; drafted with AI assistance, as the
report says).

| Field | Value |
|---|---|
| Classification | Confirmed cryptographic test assurance defect; inherited third-party test-harness weakness (liboqs); fail-open result classification |
| Priority | P1 — High |
| Disposition | Accepted 2026-12-13 by owner directive (Appendix A, verbatim). Remediation required. |
| Release status | Production release blocked until section 7 is satisfied and the independent review (WP-15) is done. The application is a developer preview meanwhile and is not relabelled. |
| CWE | CWE-252, CWE-703, CWE-754 |
| CVSS / CVE | Not assigned; no production exploitability demonstrated (directive section 19) |
| Record | Sections 1–8 are the UmbraVOX record. Appendix A is the directive as received, unmodified. |

## 1. Subject

The Wycheproof harness of the vendored liboqs oracle, under
`contrib/oracles/src/liboqs/tests/`:

- `test_wycheproof_vectors.py` — the Python driver that runs every vector as a
  native subprocess and decides pass or fail;
- `vectors_kem.c`, `vectors_sig.c` — the native programs it drives
  (`tests/vectors_kem`, `tests/vectors_sig`);
- `helpers.py` — the shared liboqs test helpers (vector download, enabled
  algorithm lists).

Algorithm families: ML-KEM-512, ML-KEM-768, ML-KEM-1024, ML-DSA-44, ML-DSA-65,
ML-DSA-87.

The trees under `contrib/oracles/src/` exist only to build hermetic oracle
VMs for differential testing. They are not linked into, distributed with or
shipped as part of UmbraVOX (`contrib/oracles/THIRD_PARTY_LICENSES.md`). The
defect is therefore an assurance defect of a reference oracle, not a defect
in the shipped application code.

## 2. Baseline and revision inventory (WP-01)

Recorded 2026-12-13 before any change. Each row states how it was verified.

| Item | Value | Verified by |
|---|---|---|
| UmbraVOX at commencement | `9be47d3415d8504bfb036fa3fb2c8c17e44147f0` (`main`, "feat(crypto): own verified AES-256-GCM replaces the EverCrypt/Vale path (M40.87)"); tree clean except the untracked, never-added `.t09-scratch/` | `git rev-parse HEAD`, `git status --short` |
| Revision named by issue #1 | `a696488480dc8f8df4edf1f44aedf2f912937540` (2026-06-15). The three affected files are byte-identical between it and the commencement revision: `git diff a696488 9be47d34 -- contrib/oracles/src/liboqs/tests/` is empty | `git diff --stat` |
| Vendoring commit | `7c13b48ce364cec53c15c0ec388be901a4ec2848` (2026-06-06, "feat(oracles): vendor oracle source trees into contrib/oracles/src/"); no later commit touched the directory (`git log --follow`: one commit per file) | `git log` |
| Vendored liboqs revision | `f986aea60a9f3cb4055474aa212538bb0b14f1fe` (2026-05-27, "fix: incorrect incremental absorption in AVX512VL impl of SHA3-512 (#2442)"), as `contrib/oracles/THIRD_PARTY_LICENSES.md` records. **Unmodified:** all 6,662 files of the vendored tree have the path and git blob id of `f986aea:<path>` (tree `429355e8b94fb1500d74990a74f35f7ef8e3c516`); zero differences. UmbraVOX applied no patch before this remediation | `git ls-tree -r HEAD contrib/oracles/src/liboqs` against `git ls-tree -r f986aea` of a fresh clone of `open-quantum-safe/liboqs` |
| Harness SHA-256 at baseline | `test_wycheproof_vectors.py` `de624553f140a8303de479928ff234125ed6741089b63da77630118718c6fbdf` (git blob `ec9078d74a52`); `vectors_kem.c` `f73d29b652836525f09a3921db98baca5d67321e2368367b4d80776b26e3fe53` (blob `48046dee9e56`); `vectors_sig.c` `9ac2987cfd5c1be16f8f212619e46063909e156c47d4b003bdb06b00c667a0ca` (blob `2366be34090a`); `helpers.py` `e04fa66a21b53b1b88d942073e4d52316ce196047f0c962d0a689c277ecfa1ae` | `sha256sum`, `git hash-object` |
| Wycheproof corpus | `032b56abd1368843e4def50b4975032ec1ec7ba4`, pinned at `test_wycheproof_vectors.py:15`. The harness uses 21 files of `testvectors_v1/` (4 ML-KEM and 3 ML-DSA files per parameter set), 15,346,510 bytes in total | `grep`, 21 downloads from `raw.githubusercontent.com` on 2026-12-13 |
| How the corpus reaches the harness | **Over the network at test time**: `helpers.cached_requests_get` is `requests.get(url)` (`helpers.py:268-270`) against `https://raw.githubusercontent.com/C2SP/wycheproof/<commit>/testvectors_v1/`. Nothing is vendored and nothing checks a hash, so the corpus is not available offline and not integrity-checked | source |
| Build configuration | `contrib/oracles/vm-primitive-oracle-suite.nix:122-135` builds liboqs with `-DBUILD_SHARED_LIBS=OFF -DOQS_BUILD_ONLY_LIB=ON`. `OQS_BUILD_ONLY_LIB` suppresses every test target (`CMakeLists.txt:24, 311`), so **no UmbraVOX configuration builds `tests/vectors_kem` or `tests/vectors_sig`** | source |
| Pin record | `nix/oracles/liboqs-pin.json` records `"rev": "main"` — a branch name, not the vendored commit. This contradicts the "Pin Requirements" of `nix/oracles/ORACLE-SECURITY.md` (exact commit SHA and content hash) and is corrected by this remediation | source |
| Execution reachability | **Nothing in UmbraVOX runs the harness.** No `./uv` command, `./uv check` gate, cabal test suite, script, nix file or `.github/workflows/*.yml` names `test_wycheproof_vectors`, `vectors_kem` or `vectors_sig` (search over `tools/`, `scripts/`, `nix/`, `test/`, `src/`, `doc/`, `.github/`). `nix/oracles/oracle-cli/` is empty and the oracle-suite service is a stub ("TODO: uncomment / adjust once the oracle CLI crate exists", `vm-primitive-oracle-suite.nix:217-221`). The dev VM image has no `python3`, `cmake` or `clang` on `PATH` (probe in the dev VM, 2026-12-13) and no network at runtime | search; VM probe |
| Test environment | NixOS dev VM (`./uv exec`), 2 vCPUs, 11.7 GB RAM, Westmere-class vCPU without AVX or AES-NI; `gcc`, `make`, `valgrind`, `nix` 2.34.7 present | VM probe |

Consequence for the plan: the defect is in code UmbraVOX carries but does not
execute. Remediation therefore has two halves — correct the vendored harness
and native tools (sections 5–6 of the directive), and make them *executed,
offline and gating* evidence (sections 10–12) — plus the cross-oracle audit of
UmbraVOX's own tooling (UVX-SEC-001.10).

## 3. Confirmation at the commencement revision

Every finding was confirmed by reading the source at `9be47d34` on
2026-12-13. Line numbers are those of the baseline files. "Reproduced" means
an automated test demonstrates the defect against the baseline logic (WP-02);
see section 6 for the state of that work.

| Finding | Status at baseline | Evidence |
|---|---|---|
| .01 ML-KEM negative tests accept abnormal termination | Confirmed | `test_wycheproof_vectors.py:125-130`: `elif not is_valid: assert result.returncode != 0`. A negative return code (signal death) satisfies it |
| .02 ML-DSA verification tests accept unrelated failures | Confirmed | `:153-170`. Nonzero exit passes an invalid vector when neither the substring `ERROR: OQS_SIG_verify` nor `failed!` is in stderr (`:158`); zero exit passes unconditionally (`:170`) |
| .03 ML-DSA signing tests accept unrelated failures | Confirmed | `:171-176`: any nonzero exit passes an invalid vector. Also: every invalid sign vector of the pinned corpus has `sig: ""`, so `vectors_sig.c:1077-1080` rejects it in the argument-length check before the library is called. The "rejection" evidence is the empty expected signature, not a signing-input rejection |
| .04 Valid decapsulation accepts incomplete execution evidence | Confirmed | `:131-139`: pass when `"k: "` is a substring of stdout, whatever the exit status |
| .05 Verification lacks independent completion evidence | Confirmed | `:170`: zero exit is the whole criterion. The native tool prints the *expected* value: `vectors_sig.c:450, 516, 585` print `testPassed` (the argv expectation), not the observed verification result |
| .06 Cryptographic mismatches confused with expected rejection | Confirmed | `vectors_kem.c`: every failure path converges on `err: ret = OQS_ERROR` (`:234, 311, 379, 451, 493, 718`) → `EXIT_FAILURE`. `vectors_sig.c:1373`: `rc = EXIT_FAILURE` for usage errors, length checks, mismatches and API failures alike. `vectors_kem.c:715` (unknown test name) falls through with `rc` still `OQS_SUCCESS`: an unknown operation **exits 0** |
| .07 Private-key expansion consumes unchecked output | Confirmed | `:82-108`: return code ignored, first `sk: ` line returned, no length, hex, count or public-key check |
| .08 No subprocess timeouts | Confirmed | `:102, 115, 151`: no `timeout=` argument |
| .09 Vector classification and coverage accounting | Confirmed in part | `:270-271` `else: continue` silently omits vectors: 60 of the pinned corpus (per parameter set tcId 102-111 "Private key too short" and 122-131 "Private key too long" of `mlkem_*_test.json`). Missing fields are replaced by zero strings (`:235-238, 255-256, 348`). Classification is `valid` versus everything else (`:116, 152`). A disabled algorithm is `pytest.skip`, not a failure (`:193, 209, 245, 279, 317`). No vector counts are reported. `rnd` is absent from every sign vector of the pinned corpus; the zero fallback is what makes them pass |
| .10 Other oracles may contain equivalent weaknesses | Audit required | Scope and result: section 6, WP-11 |
| .11 Native argument parsing | Confirmed in source; not reachable from the pinned corpus | `vectors_kem.c:48-62`, `vectors_sig.c:171-195`: `hexCharToDecimal` prints "Invalid hex character" and returns `0`, so a malformed character becomes a zero nibble. All 7,894 hex fields of the 21 corpus files match `^[0-9a-fA-F]*$` (scan of 2026-12-13), so the pinned corpus cannot trigger it; any malformed transport can |

Two further observations made during the examination, recorded here so they
are not lost:

- `algo_not_enabled: ret = OQS_SUCCESS` (`vectors_kem.c:239, 316, 384, 498`;
  `vectors_sig.c:381, 459, 525, 594, 674, 777, 877`): in the native functions an
  algorithm that is not compiled in is reported as success. `main` checks
  `OQS_KEM_new`/`OQS_SIG_new` first, so the branch is unreachable today, but it
  is the same fail-open pattern one edit away from being live.
- The comment at `test_wycheproof_vectors.py:14` ("032b56a is the last good
  commit with which all test cases pass") is not evidence that the library
  passes the corpus: with this logic an implementation that crashed on every
  invalid vector and matched every valid one would also "pass".

What was **not** demonstrated, as the directive states: no production
cryptographic compromise, no native crash on any actual vector (the
native programs were not built or run before this remediation — nothing in
UmbraVOX could build them).

## 4. Historical assurance review (directive section 14)

Question: which UmbraVOX assurance evidence relied on the affected harness?

**None.** The harness has never been executable in UmbraVOX (section 2): no
build produces the native programs it drives, no gate or workflow calls it,
the VMs have no Python and no network at runtime. No document under `doc/`
cites a liboqs Wycheproof result. The only mentions of liboqs outside
`contrib/oracles/src/` are the licence table
(`contrib/oracles/THIRD_PARTY_LICENSES.md`), the oracle security review
(`nix/oracles/ORACLE-SECURITY.md`, which lists liboqs as a "second PQ oracle"
candidate and as not fully independent of PQClean), and one planned row in
`doc/VERIFIED-C.md` (an ECVRF oracle, M34.3, not built).

Classification of existing evidence:

| Evidence | Depends on the affected harness? | Disposition |
|---|---|---|
| F* gate (`./uv verify`), Coq proofs, KaRaMeL extraction and its drift gate | No | Unaffected |
| Haskell suites `wycheproof` (AES-GCM, Ed25519, X25519 vectors under `test/vectors/wycheproof/`, hash-checked by `test/vectors/SHA256SUMS`), `vectors-*` (8 suites, incl. `vectors-mlkem-kat`), `differential-*` (libsodium, Monocypher, HACL*, PQClean, kyber, libsignal oracles), `extracted-gcm` | No | Unaffected by this finding; their own subprocess and expected-failure logic is the subject of WP-11 (UVX-SEC-001.10) |
| Any future liboqs Wycheproof result produced before this remediation | Yes | None exists. Any produced after must come from the corrected harness through `./uv check oracle-assurance` |

So no evidence needs revalidation on account of this finding. The review also
found no assurance claim about ML-KEM or ML-DSA conformance that rests on
liboqs: UmbraVOX's ML-KEM-768 evidence is its NIST known-answer suite and the
differential suites. The record must not be read as a conformance claim for
liboqs, which has none here.

## 5. Upstream state (directive section 13)

Verified 2026-12-13 against a fresh clone of
[open-quantum-safe/liboqs](https://github.com/open-quantum-safe/liboqs).

| Item | Finding |
|---|---|
| Upstream revision at review | `b1cbbb105ca2e1822ccbf8e981cd7a966ec23244` (main, 2026-12-11) |
| Defect present upstream | Yes. `tests/test_wycheproof_vectors.py` at main (blob `63d6b9387014`) still has `assert result.returncode == 0` / `!= 0` at lines 119 and 125, the `"k: " in result.stdout` check at 133, and the verification and signing branches at 152 and 169 |
| First upstream revision with the file | `f06ade94068fdd2d994c5f7de1647793e5753034` (2025-06-05, PR #2145) |
| Upstream revisions that introduced the negative-acceptance logic | `94662d924ecd2b257f6a279d206085ec0b59dcf8` (2026-03-09, PR #2373 "Add latest Wycheproof tests [ML-KEM]") and `e0de251b6b43914f0232e9f1365ff53784603a21` (2026-03-17, PR #2378 "Add Wycheproof tests [ML-DSA]") — `git log -S'result.returncode != 0'` |
| Upstream commits since the vendored revision that touched the harness | `4eecb3aa` (2026-07-14, PR #2366 external-MU signing), `9d200511` (2026-07-28, PR #2387 "Adapt/Fix latest Wycheproof tests"); neither changes the acceptance logic |
| Existing upstream report or fix | **None found.** GitHub issue search of 2026-12-13 over `repo:open-quantum-safe/liboqs` for `wycheproof` with `crash`, `rejection`, `returncode`, `negative`, `exit code`, and for `test_wycheproof_vectors`, returns only unrelated items: issue #2495 (open, "Make Wycheproof CI (network) failure resistant"), PR #2665 (open, "Let ML-DSA Wycheproof verify vectors reach the library with wrong lengths"), PR #2397 and PR #2373 (closed) |
| UmbraVOX issue #1 state | Open; one comment (maintainer, 2026-12-13: remediation in progress). Not closed by this record |

Upstream actions 1, 2 and 8 of the directive are done above (exact revision,
existing report determined, local correction maintained). Actions 3–7
(submit the report, minimal reproduction, credit `jiliheng0123`, offer the
patch, track disposition) are outward actions in the owner's name and need
the owner's GitHub account; see section 8.

## 6. Work packages (directive section 16)

Status at this revision (the documentation revision; see the later entries
for the remediation state).

| WP | Deliverable | Status |
|---|---|---|
| WP-01 | Reproducible baseline and revision inventory | Done — section 2 |
| WP-02 | Reproduce the confirmed defects in repository tests | Pending |
| WP-03 | Native outcome contract | Pending |
| WP-04 | Python subprocess supervision and classification | Pending |
| WP-05 | Native KEM test execution and reporting | Pending |
| WP-06 | Native signature test execution and reporting | Pending |
| WP-07 | Private-key expansion and vector parsing | Pending |
| WP-08 | Regression and fault-injection tests (RT-01 … RT-40) | Pending |
| WP-09 | Complete pinned vector corpus executed | Pending |
| WP-10 | Sanitizer and differential testing | Pending |
| WP-11 | Audit of other UmbraVOX oracles | Pending |
| WP-12 | Mandatory CI assurance gate | Pending |
| WP-13 | Vendor patch and upstream coordination record | Pending |
| WP-14 | Regenerate affected assurance evidence | No evidence affected (section 4); new evidence comes from WP-09/10/12 |
| WP-15 | Independent review and issue closure | Requires a human reviewer; cannot be performed by an AI (AGENTS.md) |

## 7. Acceptance criteria (directive section 17)

State at this revision: **no implementation item is satisfied yet.** The
checklist is reproduced here so the completion report can account for each
item; the completion report is section 9.

Implementation: all confirmed Issue #1 acceptance defects corrected — **open**;
all confirmed additional findings corrected — **open**; native result contract
documented and implemented — **open**; abnormal termination cannot pass —
**open**; unrelated execution failures cannot pass — **open**; timeouts and
launch failures handled explicitly — **open**; partial output cannot establish
completion — **open**; known-answer mismatches cannot pass as rejection —
**open**; private-key expansion strictly validated — **open**; ML-KEM
implicit-rejection semantics preserved — **open**; ML-DSA internal and external
semantics preserved — **open**; legacy test consumers compatible — **open**.

Testing: regression matrix implemented — **open**; regression tests fail
against the defective baseline — **open**; regression tests pass against the
correction — **open**; native integration tests — **open**; pinned corpus —
**open**; no unexplained exclusions or skips — **open**; sanitizers — **open**;
differential testing — **open**; cross-oracle audit — **open**; mandatory CI
gate — **open**.

Provenance and documentation: revisions recorded — **done** (section 2);
vendored patch documented — **open**; corpus provenance — **open**;
reproducible offline execution — **open**; historical evidence reviewed —
**done** (section 4); affected evidence regenerated — **none affected**;
upstream coordination — **partly done** (section 5); reporter credited —
**done** (header); authoritative plan updated — **done** (`doc/TODO.txt`,
`doc/recovery/MVP-IMPLEMENTATION-STATUS.md` M40.88); no approved decision
superseded — **none is** (the remediation changes no architecture, dependency,
algorithm or platform decision).

Governance: independent engineering review, cryptographic assurance review,
owner decisions, release authorization — **open, human**.

## 8. Owner decisions and actions outstanding

1. **Upstream report and patch offer** (directive section 13, actions 3–7):
   filing an issue or pull request against `open-quantum-safe/liboqs` in the
   project's name. The reproduction and the patch are prepared by the
   remediation; the owner files them or authorises filing.
2. **Issue #1 closure** after WP-15.
3. Any decision the remediation records as open in its completion report
   (section 9).

## 9. Completion report

Not yet available. It will contain the twenty items of directive section 18.

---

## Appendix A — Remediation directive as received (verbatim)

The text below is the owner's directive of 2026-12-12/13, unmodified.
Line numbers it cites refer to the reported revision `a696488`; they equal
the baseline line numbers in section 3.

----- BEGIN DIRECTIVE -----
# UmbraVOX Security Engineering Remediation Directive

## UVX-SEC-001 — Cryptographic Oracle Test Assurance Failure

**Date:** December 12, 2026  
**Project:** UmbraVoxResearch/UmbraVOX  
**Audience:** Engineering, cryptographic assurance, quality assurance, and release management  
**Classification:** Confirmed security assurance defect  
**Recommended priority:** P1 — High  
**Recommended release status:** Production release blocked pending remediation  
**Disposition:** Remediation required  
**Origin:** GitHub Issue #1 and independent follow-up analysis

---

## 1. Executive summary

An independently reported defect in UmbraVOX's vendored liboqs Wycheproof test harness has been confirmed through source-code examination and controlled reproduction of its subprocess acceptance logic.

The harness incorrectly interprets certain native process failures as successful rejection of invalid cryptographic test vectors. Consequently, a native crash, internal execution failure, or incorrect cryptographic result can potentially produce a passing test result.

Additional examination identified related deficiencies involving valid decapsulation tests, signature verification completion, private-key expansion, subprocess timeouts, and outcome classification.

The original issue is valid. However, remediation must extend beyond the specific examples identified by the reporter.

The affected logic also exists in upstream Open Quantum Safe liboqs. This is therefore an inherited third-party assurance defect, not necessarily a defect introduced by UmbraVOX.

No production cryptographic compromise has been demonstrated. Nevertheless, the defect undermines the reliability of cryptographic conformance evidence and must be addressed before UmbraVOX can be considered production-ready.

## 2. Governing project requirements

Remediation shall preserve all previously approved UmbraVOX architecture, security, dependency, governance, and release decisions.

In particular:

- Third-party application dependencies must remain source-vendored.
- Dependency provenance and modifications must be documented.
- Builds must use approved, pinned toolchains.
- Offline and reproducible build requirements must be maintained.
- Cryptographic extraction and independent assurance requirements must not be weakened.
- Production release authorization remains under owner control.
- Internal candidates must not be represented as production-ready until applicable release gates pass.
- No cryptographic algorithms, protocol designs, supported platforms, or previously approved security requirements shall be silently removed or modified to accommodate remediation.

This directive does not authorize changes to established product architecture.

## 3. Affected components

Repository:

https://github.com/UmbraVoxResearch/UmbraVOX

Original report:

https://github.com/UmbraVoxResearch/UmbraVOX/issues/1

Reported source revision:

`a696488480dc8f8df4edf1f44aedf2f912937540`

Primary affected source directory:

`contrib/oracles/src/liboqs/tests/`

Primary files requiring examination:

- `test_wycheproof_vectors.py`
- `vectors_kem.c`
- `vectors_sig.c`
- Associated test helpers
- Associated build and CI configurations
- Dependency provenance and vendor patch documentation
- Cryptographic assurance and release-gate documentation

Affected algorithm families:

- ML-KEM-512
- ML-KEM-768
- ML-KEM-1024
- ML-DSA-44
- ML-DSA-65
- ML-DSA-87

The retrieved UmbraVOX source pins its Wycheproof vectors to:

`032b56abd1368843e4def50b4975032ec1ec7ba4`

The engineering team shall independently record the exact checked-out UmbraVOX revision, vendored liboqs revision, vector corpus revision, and applicable build configuration before implementing corrections.

## 4. Findings register

| Finding | Description | Status | Priority |
|---|---|---|---|
| UVX-SEC-001.01 | ML-KEM negative tests accept abnormal termination | Confirmed | P1 |
| UVX-SEC-001.02 | ML-DSA verification tests accept unrelated failures | Confirmed | P1 |
| UVX-SEC-001.03 | ML-DSA signing tests accept unrelated failures | Confirmed | P1 |
| UVX-SEC-001.04 | Valid ML-KEM decapsulation accepts incomplete execution evidence | Confirmed | P1 |
| UVX-SEC-001.05 | Signature verification lacks independent completion evidence | Confirmed harness weakness | P1 |
| UVX-SEC-001.06 | Cryptographic mismatches can be confused with expected rejection | Confirmed | P1 |
| UVX-SEC-001.07 | Private-key expansion consumes unchecked process output | Confirmed | P1 |
| UVX-SEC-001.08 | Affected subprocess calls lack explicit timeouts | Confirmed | P2 |
| UVX-SEC-001.09 | Vector classification and coverage accounting require hardening | Additional review required | P1 |
| UVX-SEC-001.10 | Other cryptographic oracles may contain equivalent weaknesses | Audit required | P1 |
| UVX-SEC-001.11 | Native vector argument parsing requires additional validation | Additional review required | P2 |

Priorities are recommended engineering classifications and are subject to project-owner approval.

## 5. Detailed technical findings

### UVX-SEC-001.01 — ML-KEM negative testing

**Location:** `run_kem_test_case()`

The negative-test branch treats a nonzero process status as evidence that an invalid input was correctly rejected.

This does not establish whether the native operation performed the required validation.

The following outcomes can therefore be indistinguishable to the existing harness:

- Intentional input rejection.
- Segmentation fault.
- Process abort.
- Illegal instruction.
- External process termination.
- Memory allocation failure.
- Incorrect cryptographic output.
- Other internal execution errors.

**Required correction:** An invalid-vector test shall pass only when the observed operation-specific result matches the expected vector semantics and the native process completes normally.

### UVX-SEC-001.02 — ML-DSA verification

**Location:** `run_sig_test_case()`, signature-verification branch.

The existing implementation can infer correct rejection from the absence of particular failure diagnostics.

A process that terminates abnormally without producing diagnostic output can satisfy this condition.

**Required correction:** Verification tests must positively establish one of the following applicable outcomes:

- Valid signature accepted.
- Invalid signature rejected through cryptographic verification.
- Invalid input rejected through the expected structural validation.

No conclusion shall be inferred solely from absent error messages.

### UVX-SEC-001.03 — ML-DSA signing

**Location:** `run_sig_test_case()`, signature-generation branch.

The negative signing path can accept unsuccessful process execution without establishing whether the signing operation encountered the anticipated input-validation condition.

**Required correction:** Distinguish intentional input rejection from cryptographic mismatches, unsupported operations, internal failures, and abnormal termination.

A generated signature differing from a dummy or expected signature must not automatically be interpreted as successful rejection of invalid input.

### UVX-SEC-001.04 — Valid decapsulation completion

**Location:** `run_kem_test_case()`, valid `encDecVAL` vectors without an expected shared secret.

The current implementation can accept a shared-secret output marker even when the process does not complete successfully.

A native process that emits partial output before crashing could therefore produce a passing result.

**Required correction:** Introduce an explicit decapsulation-only completion mode for vectors that do not provide a known-answer shared secret.

This mode shall establish successful completion, appropriate output length, and applicable validation conditions without manufacturing an intentional known-answer mismatch.

Successful execution without a supplied expected shared secret must not be recorded as a known-answer comparison.

### UVX-SEC-001.05 — Verification completion evidence

A zero process exit status is treated as evidence that the native verification expectation was satisfied.

Although the existing C implementation performs verification comparisons, the Python layer does not independently require an operation-completion result.

**Required correction:** Require explicit, validated completion evidence that corresponds to the requested operation and expected result.

A process exiting successfully without performing the required operation must fail the harness.

This is a defense-in-depth requirement; no specific current native zero-exit bypass has been demonstrated.

### UVX-SEC-001.06 — Result classification ambiguity

Several native test outcomes share generic error statuses.

This prevents the Python harness from reliably distinguishing expected validation failures from incorrect cryptographic results or infrastructure problems.

**Required correction:** Define a documented native-to-Python outcome contract with unambiguous result categories.

Known-answer mismatches must always fail when comparison is required.

### UVX-SEC-001.07 — Private-key expansion

**Location:** `expand_private_key_from_seed()`

The implementation extracts private-key material from native process output without first establishing successful process completion.

**Required correction:** Require:

- Normal process termination.
- Successful key-generation outcome.
- Exactly one expected private-key output record.
- Strict hexadecimal validation.
- Correct algorithm-specific key length.
- Consistent public-key output where available and applicable.
- Rejection of truncated, duplicate, malformed, or contradictory results.

A failed expansion must terminate the affected test rather than allow incomplete material to enter subsequent testing.

### UVX-SEC-001.08 — Unbounded subprocess execution

The affected native subprocess invocations do not impose an explicit execution deadline.

A stalled native operation can delay or prevent completion of the assurance pipeline.

**Required correction:** Apply documented, configurable execution deadlines appropriate to the supported algorithm, platform, and instrumented build.

Timeouts must be classified as failures, not rejections or skipped tests.

Ensure timed-out child processes are terminated and reaped.

### UVX-SEC-001.09 — Vector classification and coverage accounting

The current classification logic largely separates vectors marked valid from all other classifications.

Some paths also substitute dummy values for missing fields or omit vectors that do not match the expected structure.

The engineering team must verify whether these behaviors are justified for every supported vector category.

**Required corrective review:**

- Distinguish valid, invalid, acceptable where supported, and unknown classifications.
- Reject unexpected schema changes.
- Document the semantics of every supported vector type and relevant flag.
- Prevent silent omission of applicable vectors.
- Report unsupported vectors separately.
- Preserve intentional empty messages and contexts.
- Distinguish missing fields from explicitly empty fields.
- Eliminate dummy-value substitutions where they change the intended validation semantics.
- Record discovered, executed, passed, failed, excluded, and skipped vector counts.

No applicable test vector shall disappear from the assurance evidence without an explicit documented disposition.

### UVX-SEC-001.10 — Cross-oracle assurance review

The identified defect represents a broader failure pattern: interpreting infrastructure failure as successful validation.

Review all other UmbraVOX cryptographic reference oracles and assurance tooling for equivalent behavior, including:

- Subprocess execution.
- Exit-status interpretation.
- Error-message parsing.
- Expected-failure testing.
- Native process crashes.
- Timeout handling.
- Incomplete output.
- Missing known-answer values.
- Silent skipping or exclusion.
- Disabled assertions.
- Unsupported algorithm handling.
- Differential-test comparison failures.

Extend the findings register where additional defects are discovered.

### UVX-SEC-001.11 — Native argument parsing

Preliminary review of the native vector utilities indicates that certain hexadecimal-conversion paths can report invalid characters while substituting a zero value.

The engineering team shall examine whether malformed textual input can reach these paths and whether it can be silently transformed into a different binary input.

Strictly distinguish malformed test transport data from intentionally malformed cryptographic byte sequences.

This finding requires further reachability and behavior verification before being classified as an independently demonstrated native defect.

## 6. Independent reproduction evidence

The original acceptance logic was reproduced using controlled Python subprocess test doubles.

A synthetic native child-process termination was also used to verify Linux subprocess signal reporting.

Observed subprocess state:

- Return code: `-11`
- Standard output: empty
- Standard error: empty

The affected negative-test acceptance logic allows this state to be interpreted as successful rejection.

| Scenario | Current reproduced result | Required result |
|---|---|---|
| Invalid KEM input followed by SIGSEGV | Pass | Fail |
| Invalid signature verification followed by SIGSEGV | Pass | Fail |
| Invalid signing input followed by SIGSEGV | Pass | Fail |
| Invalid KEM input followed by unrelated execution failure | Pass | Fail |
| Invalid verification input followed by unrelated execution failure | Pass | Fail |
| Invalid signing input followed by unrelated execution failure | Pass | Fail |
| Valid decapsulation marker followed by abnormal termination | Pass | Fail |

These reproductions establish defects in the Python decision logic.

They do not establish that the actual liboqs implementation crashes on a particular Wycheproof vector.

## 7. Security impact

The identified weaknesses can undermine confidence in:

- Cryptographic conformance testing.
- Negative-input validation.
- Memory-safety assurance.
- Known-answer testing.
- Independent reference-oracle comparisons.
- Regression testing.
- Continuous integration results.
- Production-release readiness evidence.

A native memory-safety defect or incorrect cryptographic result could potentially remain undetected.

The principal demonstrated impact is corruption of assurance evidence.

The findings do not presently demonstrate:

- Production encryption compromise.
- Private-key recovery.
- Authentication bypass.
- Production signature forgery.
- Remote code execution.
- Exploitation of the UmbraVOX communications protocol.

Production exploitability must be evaluated separately if an underlying native defect is discovered.

## 8. Required remediation architecture

### 8.1 Centralized subprocess execution

Introduce a common subprocess execution mechanism for the affected native tests.

The execution layer must capture and classify:

- Normal completion.
- Normal nonzero termination.
- Signal termination.
- Timeout.
- Launch failure.
- Output decoding failure.
- Missing or malformed result records.
- Contradictory results.

Abnormal termination must override any previously emitted output indicating success.

The implementation shall fail closed.

Do not rely exclusively on Python assertions for security-critical test-result validation. Explicit failure handling must remain effective when Python optimization settings change.

### 8.2 Native outcome contract

Define a machine-readable result contract between the C test executables and Python harness.

The contract should include, at minimum:

| Field | Purpose |
|---|---|
| Contract version | Prevent incompatible interpretation |
| Algorithm | Identify the tested primitive |
| Operation | Identify the requested operation |
| Outcome | Establish the actual observed result |
| Reason code | Distinguish validation and failure conditions |
| Comparison status | Identify whether a known-answer comparison occurred |
| Completion status | Establish successful completion of the native test |

Recommended outcome categories:

- `OPERATION_SUCCESS`
- `STRUCTURAL_REJECTION`
- `CRYPTOGRAPHIC_REJECTION`
- `KNOWN_ANSWER_MISMATCH`
- `UNEXPECTED_ACCEPTANCE`
- `UNSUPPORTED_OPERATION`
- `INVALID_TEST_INVOCATION`
- `INTERNAL_ERROR`

Process-level failures such as crashes and timeouts should be classified by the supervising Python process.

The native result must describe what actually occurred. It must not simply repeat the expected vector result.

Numeric exit codes and serialization details remain engineering implementation decisions, provided they are documented, unambiguous, versioned, and regression-tested.

### 8.3 Strict result interpretation

The Python harness shall compare the actual result to the operation-specific vector expectation.

Expected rejection must be supported by positive evidence.

Unknown, missing, contradictory, or unsupported outcomes shall fail unless an explicitly authorized exclusion applies.

Error diagnostics may supplement structured outcomes but must not substitute for them.

### 8.4 ML-KEM semantic requirements

ML-KEM invalid-input testing must account for the distinction between:

- Structural public-key rejection.
- Structural private-key rejection.
- Incorrect ciphertext length.
- Encapsulation validation.
- Decapsulation validation.
- Implicit rejection.
- Shared-secret comparison.
- Public-key modulus validation.

In particular, ML-KEM implicit rejection is not necessarily an API-level failure. A valid-length ciphertext that fails internal ciphertext verification may produce a shared secret through the algorithm's implicit-rejection behavior.

The test harness must verify the expected behavior rather than require all invalid vectors to produce unsuccessful process exit statuses.

Consult FIPS 203 and the pinned Wycheproof vector definitions.

### 8.5 ML-DSA semantic requirements

Distinguish:

- Signature verification success.
- Cryptographic signature rejection.
- Structural input rejection.
- Signing completion.
- Invalid signing inputs.
- Known-answer signature mismatch.
- Internal errors.
- Unsupported operations.

Both internal and external signing and verification paths must be covered.

Consult FIPS 204 and the pinned Wycheproof vector definitions.

### 8.6 Compatibility requirements

Changes to the native executables must not inadvertently break unrelated ACVP, known-answer, differential, or other liboqs test consumers.

Where necessary, introduce a versioned structured-output mode while preserving legacy invocation compatibility.

Do not weaken any existing positive or negative cryptographic test to accommodate the new outcome contract.

## 9. Mandatory regression-test matrix

Implement automated tests covering the following scenarios.

| ID | Test condition | Expected disposition |
|---|---|---|
| RT-01 | Valid operation with correct output | Pass |
| RT-02 | Invalid input with expected structural rejection | Pass |
| RT-03 | Invalid signature with confirmed cryptographic rejection | Pass |
| RT-04 | Invalid input unexpectedly accepted | Fail |
| RT-05 | Valid input incorrectly rejected | Fail |
| RT-06 | SIGSEGV with empty output | Fail |
| RT-07 | SIGABRT with empty output | Fail |
| RT-08 | SIGILL | Fail |
| RT-09 | SIGKILL | Fail |
| RT-10 | Unrelated nonzero process status | Fail |
| RT-11 | Correct result marker followed by a crash | Fail |
| RT-12 | Successful exit without required completion record | Fail |
| RT-13 | Malformed result record | Fail |
| RT-14 | Duplicate or contradictory result records | Fail |
| RT-15 | Unknown outcome classification | Fail |
| RT-16 | Missing executable | Fail |
| RT-17 | Executable permission failure | Fail |
| RT-18 | Subprocess timeout | Fail |
| RT-19 | Incorrect known-answer result | Fail |
| RT-20 | Failed private-key expansion | Fail |
| RT-21 | Incorrect private-key length | Fail |
| RT-22 | Truncated private-key output | Fail |
| RT-23 | Malformed hexadecimal output | Fail |
| RT-24 | Unrecognized vector classification | Fail |
| RT-25 | Unsupported required vector type | Fail |
| RT-26 | Missing required vector field | Fail |
| RT-27 | Applicable vector silently omitted | Fail |
| RT-28 | Correct ML-KEM implicit-rejection result | Pass |
| RT-29 | Incorrect ML-KEM implicit-rejection result | Fail |
| RT-30 | Valid completion-only decapsulation without known-answer secret | Pass as completion-only |
| RT-31 | Valid modulus-overflow rejection | Pass |
| RT-32 | Unexpected acceptance of unreduced public key | Fail |
| RT-33 | Incorrect algorithm or operation in result record | Fail |
| RT-34 | Unsupported outcome-contract version | Fail |
| RT-35 | Sanitizer-detected native failure | Fail |
| RT-36 | Correct operation under optimized Python execution | Pass |
| RT-37 | Incorrect operation under optimized Python execution | Fail |
| RT-38 | Explicitly empty message or context preserved | Pass where valid |
| RT-39 | Invalid hexadecimal transport input silently normalized | Fail |
| RT-40 | Mandatory algorithm disabled in assurance configuration | Fail release gate |

Run applicable cases across every supported ML-KEM and ML-DSA parameter set.

Use both subprocess test doubles and controlled native integration tests.

Mocked tests alone are insufficient for final closure.

## 10. Native implementation assurance

Build and execute the affected native test binaries using approved toolchains with applicable instrumentation.

Required validation configurations:

| Configuration | Requirement |
|---|---|
| Normal development build | Required |
| Optimized release-equivalent build | Required |
| AddressSanitizer | Required on supported assurance platform |
| UndefinedBehaviorSanitizer | Required on supported assurance platform |
| Leak detection | Required where supported |
| Fault-injection regression testing | Required |
| Offline vector execution | Required |
| Differential testing against approved independent implementations | Required where applicable |

Sanitizer findings shall not be suppressed merely to obtain passing CI results.

Any justified suppression must be documented and independently reviewed.

Investigate every unexpected failure discovered after correcting the harness. Previously hidden failures must be recorded as separate defects rather than bypassed.

## 11. Continuous integration requirements

Determine which existing UmbraVOX CI jobs execute the affected tests and how their results influence release authorization.

The team shall establish mandatory CI coverage for:

- Harness-level regression tests.
- Native integration tests.
- Complete applicable pinned Wycheproof corpus.
- Known-answer tests.
- Cryptographic differential tests.
- Sanitizer-instrumented execution.
- Vector coverage accounting.
- Vendor patch integrity.
- Dependency provenance verification.
- Offline execution.

CI must fail on applicable test failures, missing required results, unexpected skips, disabled mandatory algorithms, or incomplete execution.

Do not use non-blocking job settings or equivalent mechanisms for mandatory cryptographic assurance gates.

Where test results are currently cached or reused, invalidate any affected assurance evidence generated using the defective harness.

## 12. Dependency and vector provenance

Preserve the project's approved source-vendoring policy.

The correction must not introduce a dependency on an unpinned package registry, externally hosted binary, or runtime download.

Record:

- Original vendored liboqs revision.
- Original Wycheproof corpus revision.
- Source and license provenance.
- Cryptographic hashes of relevant vendored inputs.
- Local patch contents and justification.
- Patch review history.
- Applicable upstream issue and pull-request references.
- Reproducible build instructions.
- Exact test environment.
- Conditions for removing or replacing the local patch.

The currently pinned Wycheproof corpus shall be retained for baseline comparison.

Evaluate newer vector revisions separately. Do not silently update the corpus during remediation or remove vectors to obtain passing results.

If vectors are currently retrieved from the Internet during testing, provide a verified, pinned, locally available corpus for mandatory offline release assurance.

## 13. Upstream coordination

The affected acceptance logic has also been observed in upstream Open Quantum Safe liboqs.

Upstream repository:

https://github.com/open-quantum-safe/liboqs

Affected upstream source:

https://github.com/open-quantum-safe/liboqs/blob/main/tests/test_wycheproof_vectors.py

Required actions:

1. Identify the exact upstream revision containing the defect.
2. Determine whether an upstream report or corrective pull request already exists.
3. Submit or coordinate an upstream report if appropriate.
4. Provide a minimal reproduction and regression tests.
5. Credit the original UmbraVOX issue reporter.
6. Offer the corrective patch upstream.
7. Track upstream disposition.
8. Maintain the documented local correction until an approved upstream revision incorporates an equivalent fix.

UmbraVOX remediation shall not be delayed solely because an upstream correction has not yet been accepted.

## 14. Historical assurance review

Identify any previous assurance results that relied on the affected harness.

At minimum, examine:

- Historical Wycheproof results.
- Cryptographic conformance claims.
- Independent implementation comparison results.
- Prior release-candidate approvals.
- Published assurance documentation.
- Internal cryptographic verification milestones.

Classify affected evidence as potentially unreliable until regenerated using the corrected harness.

Do not invalidate unrelated formal proofs or independent test results unless their dependencies warrant it.

The revised assurance record must distinguish unaffected evidence from evidence requiring revalidation.

## 15. Relationship to formal verification

Where UmbraVOX employs or plans formal cryptographic verification, the defect reinforces the need to validate the relationship between formal specifications, executable implementations, and external reference oracles.

Formal proofs must not be treated as a replacement for:

- Native implementation testing.
- Runtime memory-safety validation.
- Parser validation.
- Test-harness integrity.
- Compiler and platform assurance.
- Independent interoperability testing.

Conversely, successful Wycheproof execution must not be represented as a mathematical proof of protocol or implementation security.

Evaluate whether the native outcome contract and Python interpretation logic are suitable for additional formal specification or verification.

This is an assurance enhancement, not authorization to replace the project's approved cryptographic architecture or delay correction of the confirmed defect.

## 16. Implementation work packages

| Work package | Deliverable | Dependency |
|---|---|---|
| WP-01 | Establish reproducible baseline and revision inventory | None |
| WP-02 | Reproduce confirmed defects in repository tests | WP-01 |
| WP-03 | Define native outcome contract | WP-02 |
| WP-04 | Correct Python subprocess supervision and classification | WP-03 |
| WP-05 | Correct native KEM test execution and reporting | WP-03 |
| WP-06 | Correct native signature test execution and reporting | WP-03 |
| WP-07 | Correct private-key expansion and vector parsing | WP-03 |
| WP-08 | Implement regression and fault-injection tests | WP-04–07 |
| WP-09 | Execute complete pinned vector corpus | WP-08 |
| WP-10 | Execute sanitizer and differential testing | WP-08 |
| WP-11 | Audit other cryptographic oracles | WP-02 |
| WP-12 | Integrate mandatory CI assurance gates | WP-08 |
| WP-13 | Document vendor patch and upstream coordination | WP-04–07 |
| WP-14 | Regenerate affected assurance evidence | WP-09–12 |
| WP-15 | Independent review and issue closure | WP-13–14 |

Parallel implementation is permitted where dependencies allow.

Suggested engineering branch:

`fix/uvx-sec-001-oracle-assurance`

Suggested commit subject:

`fix(assurance): reject ambiguous and abnormal cryptographic oracle outcomes`

## 17. Production-release acceptance criteria

The following checklist shall be satisfied before closing the remediation and authorizing production release under the existing project governance requirements.

### Implementation

- [ ] All confirmed Issue #1 acceptance defects corrected.
- [ ] All confirmed additional findings corrected.
- [ ] Native result contract documented and implemented.
- [ ] Abnormal termination cannot produce a passing result.
- [ ] Unrelated execution failures cannot produce a passing result.
- [ ] Timeouts and launch failures are handled explicitly.
- [ ] Partial output cannot establish successful completion.
- [ ] Known-answer mismatches cannot be interpreted as successful rejection.
- [ ] Private-key expansion results are strictly validated.
- [ ] ML-KEM implicit-rejection semantics are preserved.
- [ ] ML-DSA internal and external operation semantics are preserved.
- [ ] Applicable legacy test consumers remain compatible.

### Testing

- [ ] Mandatory regression matrix implemented.
- [ ] Regression tests demonstrate failure against the defective baseline.
- [ ] Regression tests pass against the corrected implementation.
- [ ] Native integration tests pass.
- [ ] Applicable pinned Wycheproof vectors pass.
- [ ] No unexplained test exclusions or skipped vectors remain.
- [ ] Sanitizer validation completed without unresolved findings.
- [ ] Differential testing completed where applicable.
- [ ] Cross-oracle assurance audit completed.
- [ ] Mandatory CI gates established.

### Provenance and documentation

- [ ] Affected source revisions recorded.
- [ ] Vendored dependency patch documented.
- [ ] Vector corpus provenance documented.
- [ ] Reproducible offline execution verified.
- [ ] Historical assurance evidence reviewed.
- [ ] Affected assurance evidence regenerated.
- [ ] Upstream coordination documented.
- [ ] Original issue reporter credited.
- [ ] Authoritative project plan updated.
- [ ] No previous approved architectural decisions silently superseded.

### Governance

- [ ] Independent engineering review completed.
- [ ] Cryptographic assurance review completed.
- [ ] Unresolved findings documented.
- [ ] Any required owner decisions obtained.
- [ ] Remediation evidence retained.
- [ ] Release authorization processed under existing governance policy.

Correcting the Python condition alone does not satisfy these acceptance criteria.

## 18. Required completion report

Upon completion, the engineering team shall provide a remediation report containing:

1. Executive summary.
2. Original and corrected Git revisions.
3. Root-cause analysis.
4. Changes made for every finding.
5. Native outcome-contract specification.
6. Regression-test implementation.
7. Before-and-after reproduction results.
8. Complete Wycheproof execution statistics.
9. Sanitizer results.
10. Differential-test results.
11. Other-oracle audit results.
12. CI configuration and execution evidence.
13. Reproducible offline build and test instructions.
14. Dependency and vector provenance.
15. Upstream issue or pull-request references.
16. Remaining limitations.
17. Outstanding owner decisions.
18. Independent review disposition.
19. Production-release gate status.
20. Recommended Issue #1 closure disposition.

For each test execution, retain sufficient information to reproduce the result, including algorithm, operation, vector identifier, build configuration, and source revision.

Do not include actual production private keys, credentials, or sensitive user material in assurance logs.

## 19. Vulnerability classification

Recommended classification:

- Confirmed cryptographic test assurance defect.
- Inherited third-party test-harness weakness.
- Fail-open result classification.
- Insufficient error and exceptional-condition handling.

Potential applicable weakness classifications:

| CWE | Description |
|---|---|
| CWE-252 | Unchecked Return Value |
| CWE-754 | Improper Check for Unusual or Exceptional Conditions |
| CWE-703 | Improper Check or Handling of Exceptional Conditions |

A CVSS score has not been assigned because direct production exploitability has not been established.

The available evidence does not independently justify a CVE assignment.

Reassess both classifications if remediation reveals an underlying exploitable cryptographic or native memory-safety defect.

## 20. Verification limitations

The independent assessment reviewed publicly accessible Python and C source files and reproduced the defective subprocess acceptance predicates.

The full native liboqs implementation was not compiled or executed during the independent assessment.

The following remain to be verified by the engineering team:

- Actual native failure behavior across the complete vector corpus.
- Exact vendored liboqs revision.
- Exact current repository HEAD at implementation commencement.
- Existing CI execution and enforcement.
- Production dependency and runtime reachability.
- Whether other cryptographic reference oracles contain similar defects.
- Whether upstream remediation is already under development.
- Native argument-parsing reachability.
- Any additional failures exposed by correcting the harness.

No repository modifications were made during the independent verification.

## 21. References

1. UmbraVOX GitHub Issue #1  
   https://github.com/UmbraVoxResearch/UmbraVOX/issues/1

2. Reported source snapshot  
   https://github.com/UmbraVoxResearch/UmbraVOX/blob/a696488480dc8f8df4edf1f44aedf2f912937540/contrib/oracles/src/liboqs/tests/test_wycheproof_vectors.py

3. UmbraVOX current Python harness  
   https://github.com/UmbraVoxResearch/UmbraVOX/blob/main/contrib/oracles/src/liboqs/tests/test_wycheproof_vectors.py

4. UmbraVOX native KEM vector implementation  
   https://github.com/UmbraVoxResearch/UmbraVOX/blob/main/contrib/oracles/src/liboqs/tests/vectors_kem.c

5. UmbraVOX native signature vector implementation  
   https://github.com/UmbraVoxResearch/UmbraVOX/blob/main/contrib/oracles/src/liboqs/tests/vectors_sig.c

6. Upstream liboqs Wycheproof harness  
   https://github.com/open-quantum-safe/liboqs/blob/main/tests/test_wycheproof_vectors.py

7. C2SP Wycheproof  
   https://github.com/C2SP/wycheproof

8. NIST FIPS 203 — ML-KEM  
   https://doi.org/10.6028/NIST.FIPS.203

9. NIST FIPS 204 — ML-DSA  
   https://doi.org/10.6028/NIST.FIPS.204

10. Python subprocess documentation  
    https://docs.python.org/3/library/subprocess.html

## 22. Final engineering directive

Accept GitHub Issue #1 as a confirmed defect.

Expand remediation to encompass all confirmed related assurance weaknesses and perform the additional reviews identified in this report.

Preserve all approved UmbraVOX architectural and governance decisions. Integrate this remediation into the authoritative project plan, maintain full documentation and provenance, and provide independently reviewable evidence of completion.

Do not close Issue #1 merely because abnormal exit codes are rejected. Closure requires evidence that the cryptographic test infrastructure reliably distinguishes correct cryptographic behavior from incorrect results, abnormal termination, and infrastructure failures.

Production release should remain blocked until the applicable remediation and existing release requirements have been satisfied.

**End of remediation directive — UVX-SEC-001**
----- END DIRECTIVE -----

