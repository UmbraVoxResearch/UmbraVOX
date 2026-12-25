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
| Disposition | Accepted 2026-12-13 by owner directive (Appendix A, verbatim). Remediation implemented on 2026-12-13 (sections 6 to 10); the independent review (WP-15) and the owner decisions of section 8 are open. |
| Release status | Production release blocked until section 7 is satisfied and the independent review (WP-15) is done. The application is a developer preview meanwhile and is not relabelled. |
| CWE | CWE-252, CWE-703, CWE-754 |
| CVSS / CVE | Not assigned; no production exploitability demonstrated (directive section 19) |
| Record | Sections 1–10 are the UmbraVOX record. Appendix A is the directive as received, unmodified. |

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
in the shipped application code. (The remediation found a separate defect of
the application's own ML-KEM-768, D2 in section 10.3; it is not part of
issue #1.)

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

Status at the remediation revision. "Done" means the deliverable is in this
tree and was executed by the oracle gate in the development VM; the gate
results of record are in section 9, item 12.

| WP | Deliverable | Status |
|---|---|---|
| WP-01 | Reproducible baseline and revision inventory | Done — section 2 (recorded at `d28d02d1`) |
| WP-02 | Reproduce the confirmed defects in repository tests | Done — `wycheproof_outcome_selftest.py`: `test_all_seven_reproduced_scenarios`, `test_excerpt_is_the_recorded_baseline` (section 9, item 7) |
| WP-03 | Native outcome contract | Done — `contrib/oracles/src/liboqs/tests/oqsvec_result.h` |
| WP-04 | Python subprocess supervision and classification | Done — `wycheproof_outcome.py` (no `assert` statement) |
| WP-05 | Native KEM test execution and reporting | Done — `vectors_kem.c` |
| WP-06 | Native signature test execution and reporting | Done — `vectors_sig.c` |
| WP-07 | Private-key expansion and vector parsing | Done — `expand_private_key` and the vector planners in `wycheproof_outcome.py` |
| WP-08 | Regression and fault-injection tests (RT-01 … RT-40) | Done — `wycheproof_outcome_selftest.py` (60 tests) and `contrib/oracles/fault-injection/oqsvec_fault.c` |
| WP-09 | Complete pinned vector corpus executed | Done — 2,517 vectors in four builds per run (section 9, item 8) |
| WP-10 | Sanitizer and differential testing | Done — ASan+UBSan+LeakSanitizer and UBSan builds; differential as far as an independent implementation exists (section 9, items 9 and 10) |
| WP-11 | Audit of other UmbraVOX oracles | Done — 4 HIGH, 18 MEDIUM, 13 LOW findings; every HIGH and nine MEDIUM findings corrected, the rest dispositioned (section 10) |
| WP-12 | Mandatory CI assurance gate | Established — `./uv check oracle-assurance` is part of `./uv check` and a mandatory step of the nightly workflow; hosted execution evidence is still missing (section 9, item 12) |
| WP-13 | Vendor patch and upstream coordination record | Done as a record — `contrib/oracles/liboqs-PATCHES.md`, `nix/oracles/*.json`; filing upstream is the owner's action (section 8) |
| WP-14 | Regenerate affected assurance evidence | Done — no evidence depended on the harness (section 4); the ML-KEM evidence changed by finding D2 is regenerated (section 9, item 19) |
| WP-15 | Independent review and issue closure | Open — requires a human reviewer (AGENTS.md) |

## 7. Acceptance criteria (directive section 17)

State at the remediation revision. Items are marked **done** only where the
evidence is named; **open** items are carried in section 8 or section 10.

### Implementation

- All confirmed Issue #1 acceptance defects corrected — **done** (.01 to
  .11; section 10.1).
- All confirmed additional findings corrected — **open**. Of the findings
  the remediation itself confirmed, D2 is corrected; D1, D3 and the open
  MEDIUM and LOW findings of the cross-oracle audit are recorded with their
  dispositions (section 10) and need either a correction or an owner
  decision.
- Native result contract documented and implemented — **done**
  (`oqsvec_result.h`; section 9, item 5).
- Abnormal termination cannot produce a passing result — **done** (RT-06 to
  RT-11, RT-18, RT-35).
- Unrelated execution failures cannot produce a passing result — **done**
  (RT-10, RT-12 to RT-15, RT-33, RT-34).
- Timeouts and launch failures are handled explicitly — **done** (RT-16,
  RT-17, RT-18).
- Partial output cannot establish successful completion — **done** (RT-11,
  RT-12, RT-22).
- Known-answer mismatches cannot be interpreted as successful rejection —
  **done** (RT-19, RT-29).
- Private-key expansion results are strictly validated — **done** (RT-20 to
  RT-23).
- ML-KEM implicit-rejection semantics are preserved — **done** (RT-28,
  RT-29, RT-30).
- ML-DSA internal and external operation semantics are preserved — **done**
  (seed and expanded-key forms of signing and verification are planned and
  judged separately; RT-01, RT-03, RT-19, RT-38). The out-of-range secret
  key finding D1 is recorded as a deviation, never as a pass.
- Applicable legacy test consumers remain compatible — **done**
  (`test_legacy_invocation_is_preserved`: without `--result-v1` the upstream
  command lines and exit contract are unchanged).

### Testing

- Mandatory regression matrix implemented — **done** (RT-01 to RT-40;
  section 9, item 6).
- Regression tests demonstrate failure against the defective baseline —
  **done** for the decision logic: the seven reproduced scenarios are
  replayed through the baseline's own decision functions (restored from the
  recorded excerpt) and through the corrected judge, which must reject each
  one where the baseline accepts it. The native programs could not be run at
  the baseline revision because nothing built them (section 3); this is the
  limit of that reproduction.
- Regression tests pass against the corrected implementation — **done**
  (60 tests, no failure, error or skip, in every run of the gate).
- Native integration tests pass — **done** (controlled native integration in
  the same gate, all six parameter sets).
- Applicable pinned Wycheproof vectors pass — **done except D1**: 0 failed;
  the six out-of-range secret key vectors are reported as deviations, which
  the gate counts as non-passing (section 9, item 8).
- No unexplained test exclusions or skipped vectors remain — **done**
  (unsupported, skipped and excluded are 0 and must stay 0; deviations are
  explained and named).
- Sanitizer validation completed without unresolved findings — **done**
  (section 9, item 9).
- Differential testing completed where applicable — **done where an
  independent implementation exists** (section 9, item 10).
- Cross-oracle assurance audit completed — **done** (section 10.2).
- Mandatory CI gates established — **established, execution evidence
  missing**: the gate is wired into `./uv check` and the nightly workflow;
  the hosted workflow has not yet run it (section 9, item 12).

### Provenance and documentation

- Affected source revisions recorded — **done** (sections 2 and 9).
- Vendored dependency patch documented — **done**
  (`contrib/oracles/liboqs-PATCHES.md`).
- Vector corpus provenance documented — **done** (`nix/oracles/wycheproof-pin.json`,
  `PROVENANCE.md` and `SHA256SUMS` of the corpus).
- Reproducible offline execution verified — **done** (section 9, item 13).
- Historical assurance evidence reviewed — **done** (section 4).
- Affected assurance evidence regenerated — **done** (section 9, item 19).
- Upstream coordination documented — **done as a record** (section 5 and
  `liboqs-PATCHES.md`); the filing itself is the owner's action.
- Original issue reporter credited — **done** (header and section 5).
- Authoritative project plan updated — **done** (`doc/TODO.txt`,
  `attic/doc/recovery/MVP-IMPLEMENTATION-STATUS.md` M40.88, `CHANGELOG.md`).
- No previous approved architectural decisions silently superseded —
  **none is** (the remediation changes no architecture, dependency,
  algorithm or platform decision; D01 to D11 and T09 stand).

### Governance

Independent engineering review, cryptographic assurance review, owner
decisions and release authorization — **open, human**.

## 8. Owner decisions and actions outstanding

**Decided by the owner on 2026-12-14** (binding text and evidence:
`doc/recovery/OWNER-DECISIONS.md`, section "UVX-SEC-001 findings and T02"):
item 1 (D1) allowlisted deviation with a mandatory warning; item 2 the owner
files the report personally (text: `doc/upstream/liboqs-D1-issue.md`); item
3 (D3) check added now in the Haskell ML-KEM-768 and again in the
extraction; item 4 (D4) development profile ephemeral by default, tests
cover both the ephemeral and the store path; item 5 the open audit findings
are fixed before the production MVP (M3 with the extractions, M13
deferred); item 7 (D5) timeboxed investigation before the charter work.
Item 6 (WP-15, issue closure) remains open.

**Status 2026-12-15.** Implemented: the D1 allowlist with its mandatory
warning (be8ec527; the oracle gate passes with the warning), the D3 check in
the Haskell ML-KEM-768 (d695f52f; the extraction must carry it again), the D4
tests of both identity paths (d0ec2674), the audit fixes M1, M2, M5 to M8 and
M18 and all five points of D6. Open: WP-15 and the closure of issue #1 (the
owner; a human reviewer); the upstream report, which the owner files (text in
`doc/upstream/liboqs-D1-issue.md`; its filing is not recorded in the tree);
D5 (carried as a documented defect); M3 (independent oracles written
2026-12-15, see its entry, not yet run); M13 (deferred); L1 to L13.

1. **Finding D1 (section 10.3):** liboqs signs with out-of-range ML-DSA
   secret keys. Choose: accept it as a permanent, documented deviation; or
   require the vendored library to reject such keys (a change of library
   behaviour, beyond a test-harness patch); or follow the upstream answer.
   Until then the oracle gate exits non-zero on every run, by design.
2. **Upstream report and patch offer** (directive section 13, actions 3 to
   7): filing an issue or pull request against `open-quantum-safe/liboqs` in
   the project's name. `contrib/oracles/liboqs-PATCHES.md` is the text of
   the record; the owner files it or authorises filing. The report should
   carry D1 and the Wycheproof expectation question with it.
3. **Finding D3 (section 10.3):** the pure-Haskell ML-KEM-768 does not
   reject an encapsulation key with a coefficient of 12 bits or more. Decide
   whether the extraction of ML-KEM-768 (the charter work) or an earlier
   change introduces the FIPS 203 input check.
4. **Finding D4 (section 10.3):** the default identity across process
   restarts (status register, "Known open work" item 11) makes
   `app-startup` red independently of this remediation.
5. **Dispositions** of the open MEDIUM and LOW findings of the cross-oracle
   audit (section 10.2), in particular M1, M2, M3 and M5.
6. **Independent review (WP-15)** and **Issue #1 closure** after it.
7. **Finding D5 (section 10.3):** the `required` group stalls intermittently
   in one suite. Decide whether it is corrected before the charter work (the
   next step is an eventlog run) or carried as a documented defect of the
   gate.

---

## 9. Completion report

(A record at the remediation revision; the current status is section 8,
"Status 2026-12-15".)

The twenty items of directive section 18, at the remediation revision. The
gate results of record were produced through `./uv` on the tree of this
revision; results of development-VM runs that preceded them are named as
such.

### 1. Executive summary

The vendored liboqs Wycheproof harness read the exit status of a native
program, and the presence of a few strings, as the verdict of a
cryptographic test. A crash, an abort, an external kill, a launch failure, an
unrelated error and a known-answer mismatch were all indistinguishable from
an expected rejection, and nothing in this repository ever built or ran the
two programs, so no gate contradicted the reading.

The remediation replaces the verdict logic with a versioned native outcome
contract (`oqsvec_result.h`), a supervision module that never reads an exit
status as a verdict and contains no `assert` statement
(`wycheproof_outcome.py`), a regression matrix of RT-01 to RT-40 in 60 tests
(`wycheproof_outcome_selftest.py`), fault-injection controls, the complete
pinned Wycheproof corpus executed in four build configurations (including
ASan+UBSan+LeakSanitizer and UBSan alone), and a mandatory gate,
`./uv check oracle-assurance`. Provenance is recorded in
`contrib/oracles/liboqs-PATCHES.md`, `nix/oracles/*.json` and the integrity
manifest.

The cross-oracle audit required by finding .10 (WP-11) found 4 HIGH, 18
MEDIUM and 13 LOW weaknesses in UmbraVOX's own test and assurance tooling,
of the same fail-open kind. Every HIGH and nine MEDIUM findings are
corrected. Writing the ML-KEM-768 known-answer suite that replaces a
permanent skip exposed a real cryptographic defect: the pure-Haskell
ML-KEM-768 was not FIPS 203 and matched none of its 386 known answers. It is
corrected (D2).

The oracle gate is non-zero on this tree for exactly one reason: liboqs
signs with out-of-range ML-DSA secret keys (D1). The harness reports those
vectors as deviations and never as passes. D1 needs an owner decision, the
open findings of the audit need corrections or dispositions, and the
independent human review (WP-15) has not happened. Production release stays
blocked; the application stays a developer preview.

### 2. Original and corrected Git revisions

| Role | Revision |
|---|---|
| Revision reported in issue #1 | `a696488480dc8f8df4edf1f44aedf2f912937540` |
| Commencement of the remediation (the three files byte-identical to the reported revision) | `9be47d3415d8504bfb036fa3fb2c8c17e44147f0` |
| The harness vendored in UmbraVOX | `7c13b48ce364cec53c15c0ec388be901a4ec2848` |
| Documentation revision (baseline and plan) | `d28d02d100343b9a2ae4315e34bbd015f3cd5183` |
| Corrected revision | the commit that contains this report |

Upstream liboqs `f986aea60a9f3cb4055474aa212538bb0b14f1fe` (tree
`429355e8b94fb1500d74990a74f35f7ef8e3c516`) and Wycheproof
`032b56abd1368843e4def50b4975032ec1ec7ba4` are the dependency and corpus
revisions (item 14).

### 3. Root-cause analysis

1. **The verdict logic.** The native programs had one failure status for
   structural, cryptographic and internal errors, exit 0 for an unknown
   operation name, and printed the *expected* `testPassed`. The Python
   harness could therefore only guess from the status and from strings, and
   it guessed "rejected" for every abnormal termination.
2. **Nothing exercised it.** UmbraVOX vendored the harness with the library
   but built liboqs with `OQS_BUILD_ONLY_LIB=ON`; no command, gate, script,
   workflow or VM built the two programs or ran the harness, and the
   development VM had neither Python nor cmake. A defect in a check that
   never runs cannot be seen by a green gate.
3. **Assertions as checks.** The harness's own controls were `assert`
   statements, which `python3 -O` removes.
4. **The same pattern in UmbraVOX's tooling.** Finding .10 required a
   review of the other oracles: exit statuses, exception texts, missing
   files and helpers that could not run were treated as skips that pass
   (section 10.2), and the only ML-KEM-768 known-answer suite had never had
   its input file (H1). That is why D2 could exist: no independent answer
   was ever compared.

### 4. Changes made for every finding

Findings .01 to .11: section 10.1. In the vendored tree
(`contrib/oracles/src/liboqs/tests/`, patch record
`contrib/oracles/liboqs-PATCHES.md`):

| File | Change |
|---|---|
| `oqsvec_result.h` | new (282 lines): the outcome contract, its reasons and exit statuses, shared by both native programs |
| `vectors_kem.c` | +229 / −191: every operation reports one contract record; strict argument parsing |
| `vectors_sig.c` | +371 / −80: the same, for signing and verification in the seed and expanded-key forms |
| `wycheproof_outcome.py` | new (1577 lines): the only code that starts the two programs; classification, verdicts, private-key expansion, timeouts, coverage accounting |
| `test_wycheproof_vectors.py` | +251 / −283: the upstream entry point, now a thin caller of the supervision module; the legacy command lines are kept |
| `wycheproof_outcome_selftest.py` | new (1933 lines): the regression matrix |
| `helpers.py` | unchanged |

Outside the vendored tree: `contrib/oracles/fault-injection/oqsvec_fault.c`
(new), `contrib/oracles/liboqs-MANIFEST.sha256` (new),
`contrib/oracles/vectors/wycheproof/032b56ab…/` (the pinned corpus, new),
`scripts/oracle-wycheproof.sh` (the gate, new), `nix/tiers/dev.nix` (cmake
and Python in the development VM),
`nix/oracles/liboqs-pin.json` and `nix/oracles/wycheproof-pin.json`
(corrected: the pins now name the vendored commit and the corpus revision),
`tools/cmd/umbravox-vm/cmd_check.go` (`./uv check oracle-assurance`, part of
`./uv check`; records the source revision), `.github/workflows/ci-nightly.yml`
(mandatory step).

The cross-oracle audit: the corrections are listed per finding in section
10.2 and D2 in section 10.3; the files are named there.

### 5. Native outcome-contract specification

With the flag `--result-v1`, a native program prints exactly one record as
the last line of its standard output and exits with the number of the
outcome:

```
OQSVEC v=1 alg=<alg> op=<op> outcome=<OUTCOME> reason=<REASON> compare=<not_requested|match|mismatch> complete=<0|1>
```

| Outcome | Exit | Meaning |
|---|---|---|
| `OPERATION_SUCCESS` | 0 | the operation completed; `compare` says whether a known answer was requested and matched |
| `KNOWN_ANSWER_MISMATCH` | 1 | the operation completed and its result differs from the known answer: never a rejection |
| `CRYPTOGRAPHIC_REJECTION` | 2 | the library rejected the input through its cryptographic check (an invalid signature; an invalid decapsulation input, by implicit rejection) |
| `STRUCTURAL_REJECTION` | 3 | the input was refused by a length or sanity check before or inside the library |
| `UNSUPPORTED_OPERATION` | 4 | the algorithm or operation is not compiled in |
| `INVALID_TEST_INVOCATION` | 5 | the arguments are malformed (count, length, hexadecimal) |
| `INTERNAL_ERROR` | 6 | anything else, including an allocation or file failure |

`UNEXPECTED_ACCEPTANCE` exists only in the harness: an input the vector
declares invalid that the library accepted. The record is self-consistent
(`complete=1` only with a success outcome and a consistent `compare`), names
the algorithm and operation that were requested, and agrees with the exit
status. `v=1` is the contract version; any other version is refused.

A verdict additionally requires: no sanitizer marker in the output; a
normal termination (no signal, timeout or launch failure); exactly one
record, as the last line. Anything else is an `AssuranceError` that stops
the run.

Without `--result-v1` the upstream command lines and exit contract are kept
(the legacy consumers); malformed arguments now exit with `EXIT_FAILURE`
instead of proceeding with invented key material.

Each executed vector is recorded with its evidence class, which says what a
pass proves: `native_kat` (compared with the vector's answer),
`native_rejection` (rejected by the library's own verification),
`native_completion` (completed, no answer to compare) and
`tool_structural` (refused by the vector program's own length check).

### 6. Regression-test implementation

`wycheproof_outcome_selftest.py`, 60 tests, no skip accepted by the gate
(the gate fails if any test is skipped):

- **Subprocess supervision, with a programmable double** — RT-06 to RT-18,
  RT-35, RT-36/37: signals (segv, abrt, ill, kill, others), unrelated
  statuses, a marker followed by a crash, exit 0 without a record, malformed,
  duplicate and contradictory records, an unknown outcome, a missing
  executable, a permission failure, a timeout that kills the whole process
  group, a sanitizer finding, identical verdicts under `python3` and
  `python3 -O`.
- **Verdicts, records and private-key expansion** — RT-01 to RT-05, RT-19 to
  RT-23, RT-28 to RT-34, RT-38, RT-39.
- **Vector classification and coverage** — RT-24 to RT-27, and that
  deviations are reported and never pass and that a stale deviation entry
  fails.
- **Baseline reproduction** — `test_excerpt_is_the_recorded_baseline`,
  `test_all_seven_reproduced_scenarios`.
- **The harness entry point, through stub test modules** — a disabled
  mandatory algorithm fails instead of skipping (RT-40), every vector is
  executed and a crash fails, a crashing program fails, missing vectors are
  not skipped, an unknown class fails, expansion stays strict.
- **Controlled native integration, with the real programs** — RT-01, RT-03,
  RT-19, RT-28, RT-30, RT-31 and RT-40 on real vectors of all six parameter
  sets; RT-02, RT-33, RT-39 (structural, identity and transport errors);
  RT-20 with a real key expansion; RT-35 with real sanitizer output from the
  fault-injection controls; the legacy invocation.
- **Source checks** — no `assert` statement in the harness; the native
  sources report only contract outcomes and reasons; the contract tables of
  the three languages agree with the header.

The gate runs the 60 tests eight times: for each of the four builds, under
`python3` and under `python3 -O`.

### 7. Before-and-after reproduction results

- **Before, at the reported and commencement revision.** The reporter's
  reproduction is reproduced by source examination (section 3 of this
  record): the predicates of the baseline accept all seven scenarios below.
  The native programs could not be executed at that revision, because
  nothing in the repository built them; no other reproduction is claimed.
- **After, in this tree.** Each of the seven scenarios is replayed through
  the baseline's own decision functions, restored from the recorded excerpt
  (whose digest is checked against the recorded blob), and through the
  corrected judge:

| Scenario | Baseline reads | Corrected judge |
|---|---|---|
| 1. Native `SIGSEGV` on an invalid decapsulation input | expected rejection | `PROCESS_SIGNAL` |
| 2. Native `SIGSEGV` on an invalid signature | expected rejection | `PROCESS_SIGNAL` |
| 3. Native `SIGSEGV` on an invalid signing input | expected rejection | `PROCESS_SIGNAL` |
| 4. Unrelated exit status 7, no record, on the invalid decapsulation input | expected rejection | `RECORD_MISSING` |
| 5. Unrelated exit status 1 with an unrelated error text, on the invalid signature | expected rejection | `RECORD_MISSING` |
| 6. The same, on the invalid signing input | expected rejection | `RECORD_MISSING` |
| 7. The expected marker followed by `SIGSEGV` on a valid decapsulation | completed | `PROCESS_SIGNAL` |

  The test passes only if the baseline accepts and the judge rejects every
  one of the seven, and it passed in every run of the gate.

### 8. Complete Wycheproof execution statistics

Corpus: Wycheproof `032b56abd136`, directory `testvectors_v1`, 21 JSON
files (ML-KEM-512, ML-KEM-768, ML-KEM-1024, ML-DSA-44, ML-DSA-65, ML-DSA-87),
2,517 vectors, vendored and verified by `SHA256SUMS` before every run. The
first complete run was in the development VM on 2026-12-13
(`gate6`, 18:40 to 18:51 UTC); the run of record is in item 12.

Per build (the figures are identical for debug, release, asan and ubsan):

| Count | Value |
|---|---|
| Discovered | 2,517 |
| Executed | 3,163 |
| Passed | 3,151 |
| Failed | 0 |
| Deviations (D1, never a pass) | 12 |
| Unsupported, skipped, excluded | 0, 0, 0 |
| Derived secrets compared (implicit rejection), failed | 640, 0 |

A vector that carries both a seed and an expanded key is executed twice
(internal and external form), which is why 2,517 vectors give 3,163
executions. Evidence classes of the 3,151 passes: `native_kat` 2,146,
`tool_structural` 561, `native_rejection` 441, `native_completion` 3.

Durations of the corpus runs: debug 34 s, release 17 s, asan 165 s, ubsan
29 s (Python 3.13.12, 120 s limit per native process).

### 9. Sanitizer results

- The `asan` build (`-fsanitize=address,undefined`, LeakSanitizer included,
  unoptimised so that the library's assertions are active) and the `ubsan`
  build (`-fsanitize=undefined` alone, optimised) executed the complete
  corpus: no sanitizer reported anything; no option was relaxed, and a
  marker anywhere in a child's output fails the operation.
- The fault-injection control (`contrib/oracles/fault-injection/oqsvec_fault.c`:
  a deliberate leak, a use-after-free write, an undefined behaviour, and a
  clean run) proves that detection is real: each fault is reported in the
  sanitized build and fails the operation, and leaves no trace in the
  plain build, which is why the sanitized builds exist.

### 10. Differential-test results

Applicable where an independent implementation of the same primitive exists
in the tree:

- **Across build configurations.** The unoptimised, the optimised and the
  two sanitized builds of liboqs give identical results for all 3,163
  executions; a difference would be a failure of a run.
- **ML-KEM-768 against an independent implementation.** UmbraVox's
  pure-Haskell ML-KEM-768 and liboqs are compared with the same pinned
  vectors: liboqs through this gate; the Haskell implementation through the
  suite `vectors-mlkem-kat` (100 key generations, 133 encapsulations, 153
  decapsulations — 386 known answers, all matching after D2). This is
  agreement with a common corpus, not a direct comparison of the two
  implementations.
- **ML-DSA.** There is no second implementation in the tree; not applicable.
- The existing `differential-oracle` suites (HACL* and the generated C
  against the Haskell reference) are not part of this gate; their weaknesses
  are M3, M5 and M7 in section 10.2.

### 11. Other-oracle audit results

Section 10.2: 4 HIGH, 18 MEDIUM, 13 LOW; every HIGH and nine MEDIUM findings
corrected (H1 to H4, M4, M9 to M12, M14 to M17), nine MEDIUM and the LOW
findings dispositioned as open or deferred (M1, M2, M3, M5, M6, M7, M8 in
part, M13, M18).

### 12. CI configuration and execution evidence

- `./uv check oracle-assurance` is a named gate of `./uv check`
  (`tools/cmd/umbravox-vm/cmd_check.go`). It records the source revision of
  the tree it runs on (`<commit>`, `<commit>+dirty`, or it refuses to run).
- `.github/workflows/ci-nightly.yml` runs it as a mandatory step
  (`Oracle assurance (liboqs x Wycheproof: outcomes, sanitizers, fault
  controls)`), with no `continue-on-error`.
- `scripts/ci-overnight-verify.sh` fails on any skip and has a timeout on
  every step.

Execution evidence:

- Runs of record (2026-12-13, dev VM of this repository, invoked as `bash
  scripts/oracle-wycheproof.sh`, the script that `./uv check oracle-assurance`
  runs; source revision `<d28d02d1>+dirty`, the tree of this commit before it
  was committed): the gate run of 18:40 to 18:51 UTC. Python 3.13.12, cmake
  4.1.2, gcc 15.2.0. Manifest 6,665 of 6,665 files verified.
  Outcome-classifier self-test 60 of 60 cases for each of 8 algorithms. For
  each native build (debug, release, ASan, UBSan) the corpus run discovered
  2,517 vectors and executed 3,163 cases: 3,151 passed, 0 failed, 12
  documented deviations (D1), 0 unsupported, 0 skipped, 0 excluded, 640
  derived; evidence classes native_kat 2,146, tool_structural 561,
  native_rejection 441, native_completion 3; durations 33.8 s, 17 s, 165 s and
  29 s. Exit status 1, from D1 alone (`oracle-assurance: FAIL: one or more
  corpus runs failed`). The same vectors give the pure-Haskell ML-KEM-768 386
  of 386 (D2).
- Run of record through the wrapper (2026-12-14, `./uv check` on a clean
  checkout of `011f9ca1`, source revision
  `011f9ca1c33eff3fe7ef80fff3c314e7e568b62b` without `+dirty`): for each
  native build (debug, release, ASan, UBSan) 3,163 cases executed, 3,151
  passed, 0 failed, 12 deviations, 0 unsupported, 0 skipped; corpus revision
  `032b56abd136`. The 12 deviations are D1 alone: the six `InvalidPrivateKey`
  vectors, each in both signing modes (`sigGen_ext`, `sigGen_int`), outcome
  `OPERATION_SUCCESS`. The gate exited non-zero for that reason only, and its
  publish step copied the reports to `build/vm-output/oracle-assurance/`.
- Not yet done: the hosted workflow.


The hosted nightly job has not executed the gate: it is still stopped at its
VM provisioning step (status register). No hosted evidence is claimed.

### 13. Reproducible offline build and test instructions

On a host with the usual prerequisites (qemu, bash, Go 1.26; nothing else):

```bash
./uv check oracle-assurance
```

The command boots the development VM from the project's image, checks the
vendored liboqs tree against `contrib/oracles/liboqs-MANIFEST.sha256` and the
corpus against its `SHA256SUMS`, builds liboqs and the two vector programs in
the four configurations with the cmake, C compiler and Python of the image,
builds the fault-injection controls, runs the 60 regression tests eight
times, and runs the complete corpus four times. It downloads nothing: the
vendored tree and the pinned corpus are the only inputs, and the builds are
configured without liboqs' run-time CPU dispatch. Inside a development VM the
same is `UMBRAVOX_SOURCE_REVISION=<rev> bash scripts/oracle-wycheproof.sh`
(`--build-only` stops after the builds; `OQS_WYCHEPROOF_KINDS` selects the
builds).

The gate log, with the statistics above, is teed to the host
(`build/vm-output/vm-exec.log`); the JSON reports, the per-vector evidence
(algorithm, operation, vector identifier, build, source revision) and the
selftest logs are copied to `build/vm-output/oracle-assurance/`. The exit
status is 0 for a pass, 1 for a failure, and non-zero for a run that shows
documented deviations (D1): they are open findings, not passes.

### 14. Dependency and vector provenance

| Item | Value |
|---|---|
| liboqs | `open-quantum-safe/liboqs` `f986aea60a9f3cb4055474aa212538bb0b14f1fe`, tree `429355e8…`, MIT; vendored at `contrib/oracles/src/liboqs` in `7c13b48c`; 6,662 upstream files, of which 3 patched and 3 added, all under `tests/` |
| Integrity of the vendored tree | `contrib/oracles/liboqs-MANIFEST.sha256`, 6,665 files, itself `9d174a16b7054beb85c37d9580bd864a5759e153a10e05473e226b8b06dc64f7` |
| Patch record | `contrib/oracles/liboqs-PATCHES.md` (per-file digests before and after, the reason per finding, removal conditions) |
| Pin records | `nix/oracles/liboqs-pin.json`, `nix/oracles/wycheproof-pin.json` |
| Corpus | `C2SP/wycheproof` `032b56abd1368843e4def50b4975032ec1ec7ba4`, directory `testvectors_v1`, Apache-2.0; vendored at `contrib/oracles/vectors/wycheproof/032b56ab…/` with `LICENSE`, `PROVENANCE.md` and `SHA256SUMS` |
| Algorithms compiled in | ML-KEM-512, ML-KEM-768, ML-KEM-1024, ML-DSA-44, ML-DSA-65, ML-DSA-87 (nothing else: a disabled mandatory algorithm fails the run) |

No secret key, credential or user material appears in any log: the keys of
the corpus are published test values.

### 15. Upstream issue or pull-request references

None yet. The upstream state is recorded in section 5: liboqs `main` at
`b1cbbb105ca2` still contains the logic (it entered with `94662d924ecd`, PR
#2373, and `e0de251b6b43`, PR #2378), and no upstream report or fix was
found. The report, with the patch offer and the credit to `jiliheng0123`, is
prepared in `contrib/oracles/liboqs-PATCHES.md`; filing it is the owner's
action (section 8).

### 16. Remaining limitations

- The independent review (WP-15) has not happened; this report is the
  implementing agent's own account.
- D1 is undecided and keeps the gate non-zero; D3, D4 and D5 are open; the open
  findings of the cross-oracle audit (M1, M2, M3, M5, M6, M7, M8 in part,
  M13, M18, L1 to L13) are not corrected.
- The oracle gate has run only on one host, in VMs of this repository; the
  hosted workflow has not run it.
- The baseline reproduction replays the decision logic, not the native
  programs: they could not be built at the baseline revision (section 7).
- The gate covers the six mandatory post-quantum algorithms of the corpus.
  UmbraVox's own ML-KEM-768 is compared with the same vectors but is not
  extracted code yet; there is no second ML-DSA implementation.
- The `differential-oracle` suites are not part of the `required` group and
  carry the weaknesses M3, M5 and M7. (Since 2026-12-23 all of them but
  `differential-kyber`, red on M13, are in the `required` group.)
- D5 makes the `required` group non-deterministic: a stalled suite is a FAIL,
  so nothing passes that should not, but a clean run cannot be relied on.
- `./uv test` and `./uv check` have not been run through the wrapper on the
  committed tree (section 9, item 19).

### 17. Outstanding owner decisions

Section 8.

### 18. Independent review disposition

Not done; it requires a human reviewer (AGENTS.md). The agent session that
performed the audit of section 10.2 is not that reviewer.

### 19. Production-release gate status

Blocked, and to stay blocked:

1. The oracle gate exits non-zero while D1 is undecided (by design).
2. The `required` test group is red with the pre-existing failures of
   section 10.4.
3. The wrapper gates on the committed tree `011f9ca1` (2026-12-14):
   `./uv build` passed (status 0, no compiler error in the log; also
   2026-12-13). `./uv test` failed with the known failures only: all 149
   suites ran in 28.5 minutes, 3,781 passed, 10 FAIL lines (the eight of
   `tui-paths`, `unicode` at the 600 s bound (D5), `app-startup` "process
   boot restart preserves fingerprint" (D4)), one SKIP (`socks5-live`,
   `microsocks` not in PATH); `dht-transport` passed. `./uv check` failed
   with the known failures only: complexity (the four entries
   `Compat.hs:249` 12, `DoubleRatchet.hs:481` 14, `Pin.hs:303` 14,
   `CryptoGen.hs:1403` 9), the assurance matrix
   (`doc/assurance-roadmap.md` missing), `oracle-assurance` (D1, item 12),
   and the SBOM (not generated); lint, format, license, ISA baseline,
   generated headers, generated drift and extracted drift passed. Earlier,
   on the same sources inside the dev VM (component results): `cabal
   build all` clean with zero warnings; the `required` group in one complete
   run and five diagnostic runs (red with the pre-existing failures; stalled
   suites in section 10.3, D5); `./uv check isa-baseline` passed (428 objects,
   9 executables); the complexity gate reports only the four entries that
   predate this work; the oracle gate as in item 12. These are component
   results, not the gate.
4. WP-15 is open.
5. The charter work before the production MVP is open: eleven primitives to
   extract, T02 to T07, MVP-09 and MVP-11, reproducible builds.

The application remains a developer preview. No evidence of this report is
release evidence.

### 20. Recommended Issue #1 closure disposition

Do not close issue #1 yet. The remediation is in the tree and this report
accounts for the acceptance checklist, but three things remain: the owner's
decision on D1 and on the open audit findings, the filing of the upstream
report in the project's name, and the independent review (WP-15). Once that
review accepts this report and the dispositions, close issue #1 as
remediated in the corrected revision, crediting `jiliheng0123`.

---

## 10. Findings register

### 10.1 Findings of the directive (.01 to .11)

All eleven are corrected in the vendored harness. The last column names the
regression tests that hold the correction (section 9, item 6).

| Finding | Correction | Held by |
|---|---|---|
| .01 ML-KEM negative testing | An invalid vector is judged by the outcome of the native operation, never by an exit status: an invalid decapsulation input passes only as `CRYPTOGRAPHIC_REJECTION` with the derived secret equal to the vector's (implicit rejection), and a malformed one only as `STRUCTURAL_REJECTION` | RT-03, RT-28, RT-29 |
| .02 ML-DSA verification | A verification verdict requires the `OQSVEC v=1` record naming the requested algorithm and operation: `CRYPTOGRAPHIC_REJECTION` for an invalid signature, `OPERATION_SUCCESS` with `compare=match` for a valid one | RT-01, RT-03, RT-05, RT-19 |
| .03 ML-DSA signing | Signing is planned per vector class and form (seed, expanded key); the result is `OPERATION_SUCCESS` with a known-answer comparison where the vector has one, or a named rejection | RT-02, RT-19, RT-38 |
| .04 Valid decapsulation completion | A decapsulation without a known answer passes only with `OPERATION_SUCCESS` and `complete=1`, and is recorded as the evidence class `native_completion` — it proves no key agreement | RT-12, RT-30 |
| .05 Verification completion evidence | The record carries `complete`; it must be the last stdout line, so a marker followed by a crash is not a completion | RT-11, RT-12 |
| .06 Result classification ambiguity | Seven outcomes with distinct exit statuses 0 to 6; structural, cryptographic, known-answer, unsupported, invocation and internal failures are no longer one `EXIT_FAILURE` | RT-13, RT-14, RT-15, RT-33, RT-34 |
| .07 Private-key expansion | `expand_private_key` requires `OPERATION_SUCCESS`, `compare=not_requested`, `complete=1`, a single record, an exact key length, well-formed hexadecimal and the same key on a repeated run; the public key of the group is supplied so that a seed that does not belong to it fails | RT-20, RT-21, RT-22, RT-23 |
| .08 Unbounded subprocess execution | Every native process runs under a timeout that kills the whole process group; a timeout is a failure of the gate, and no later vector of that program is run | RT-18 |
| .09 Vector classification and coverage accounting | Every vector is classified before execution; an unknown class, an unsupported type or a missing field fails instead of being omitted, and the counts (discovered, executed, passed, failed, deviations, unsupported, skipped, excluded) must reconcile, with unsupported, skipped and excluded equal to 0 | RT-24, RT-25, RT-26, RT-27 |
| .10 Cross-oracle assurance review | Section 10.2 | — |
| .11 Native argument parsing | Malformed arguments give `INVALID_TEST_INVOCATION`; hexadecimal transport input is decoded strictly, so an invalid character is rejected and never turned into a zero nibble | RT-02, RT-39 |

### 10.2 Cross-oracle audit (WP-11, finding .10)

Method: a separate read-only audit session (an agent, not the independent
reviewer of WP-15) examined, at `d28d02d1`, every place where the tree turns
the outcome of a subprocess, a test or a check into a pass: the test harness
and its suite lists, the known-answer and differential suites, the F* and Coq
gates, the build and evidence tooling and the shell gates. It read the files
and ran nothing. Its severity rule: HIGH where an infrastructure failure, a
missing input or a crash is reported as a pass and no stronger gate would
catch the condition; MEDIUM where a positive control or a stronger gate limits
the damage, or where the evidence is weak; LOW for hygiene. The tree was then
corrected where a correction was determinate, and each correction was
verified by running the suite or check it belongs to.

Result: 4 HIGH, 18 MEDIUM, 13 LOW. Every HIGH and nine MEDIUM findings are
corrected in this revision, M1, M2, M5, M6, M7, M8 and M18 on 2026-12-14;
the others (M3, M13) are dispositioned below. None of them
is a defect of the liboqs harness; they are defects of UmbraVOX's own oracle
and assurance tooling, which finding .10 required to be reviewed.

**HIGH — all corrected**

| ID | Site | Defect | Correction and verification |
|---|---|---|---|
| H1 | `test/Test/Crypto/Vectors/MLKEM_KAT.hs` | The known-answer file never existed in the repository; the only ML-KEM-768 known-answer suite of the `required` group printed `SKIP` and passed | The suite now runs the pinned Wycheproof ML-KEM-768 corpus (386 known answers); a missing or altered file, a wrong vector count or any mismatch is `FAIL`. Writing it exposed finding D2. Verified: `vectors-mlkem-kat` 386/386 |
| H2 | `test/Test/App/Startup.hs` | Exit status 139 (a signal death of the application) was classified as an unstable helper and passed | Every exit status of the application is its own verdict; a helper that cannot run is a failure. Verified: `app-startup`, the terminal boot path 7/7 (the suite stays red for D4 only) |
| H3 | `tools/cmd/umbravox-vm/cmd_evidence.go` | A failing `grep` (no grep, missing directory, I/O error) read as "no match", so `assume val` and `Admitted` could not be found | Any grep status other than 1, a missing directory and a missing or non-executable external-evidence script are failures. Verified: `go vet`; not exercised through `./uv` in this revision |
| H4 | `test/Test/Storage/Anthony.hs`, `test/Test/App/Startup.hs`, `test/Test/Hardening/Recovery.hs` | Any exception in the storage bootstrap probe skipped a whole suite, or three recovery tests, as a pass | An exception in the probe is `FAIL` with its text; asynchronous exceptions are rethrown. Verified: `anthony`, `hardening-recovery` pass |

**MEDIUM — corrected in this revision**

| ID | Site | Defect | Correction and verification |
|---|---|---|---|
| M4 | `test/Test/Crypto/Wycheproof.hs` | A missing file, an unparsable object or key and an unknown result passed; an empty run was vacuously true | The three loaders fail closed and require at least one executed test. Verified: `wycheproof` |
| M9 | `test/Test/Security/RegressionNet.hs` | An exception whose text contained a common word skipped a scenario as a pass | Every exception of a scenario is `FAIL` with its text. Verified: `regression-net` |
| M10 | `test/Test/Security/RegressionAudit.hs` | `ok1 \|\| ok2` discarded the printed failure of the exact bound | `ok1 && ok2`. Verified: `audit-regression` |
| M11 | `tools/cmd/umbravox-vm/cmd_check.go` | The assurance staleness check was silently skipped without git or on a git error | A check that cannot be performed fails. Verified: `go vet`; not exercised through `./uv` in this revision |
| M12 | `tools/cmd/umbravox-vm/cmd_evidence.go` | A missing external-evidence script was silently skipped | It is a failure (see H3) |
| M14 | `scripts/ci-overnight-verify.sh` | A missing F* tool was a `SKIP` and the script still passed; steps had no timeout | The F* step is mandatory, every step has a timeout, and any `SKIP` fails the script. Verified: `bash -n`; the hosted job has not run |
| M15 | `scripts/check-isa-baseline.sh` | A failing preprocessor or disassembler read as "no forbidden instruction" | The exit status of both is checked per file and object. Verified: `bash -n` and `./uv check isa-baseline` |
| M16 | `src/UmbraVox/Tools/FStarVerify.hs`, `scripts/fstar-verify/Main.hs` | The nine verified `Impl` modules were verified only if present; zero modules verified printed success | Every `Impl.AES256GCM.*` module is required, and a run that verifies nothing fails. Verified: `tools-fstar-verify` |
| M1 | About 25 negative tests in the `required` group (`Security/Negative.hs`, `MCDC.hs`, the M11 VRF and X25519 sites, `SenderKeys*`, `FuzzConnection.hs`, `CryptoIntegrity.hs`, `TUI/HandshakeEdge.hs`) and `Differential/Negative.hs` | Any exception, or any `Left`, counts as "correctly rejected"; removing the SenderKey maximum-skip guard would not be detected | Corrected 2026-12-14 (owner decision 5: fix before MVP). Every site names its expected outcome: the exact `ErrorCall` text in `MCDC.hs`, the exact `PQXDH:` message of a handshake rejection, `ChainTooFarAhead` (with the at-bound case, iteration 2000, required to reach the signature check) and `SignatureVerificationFailed`/`DecryptionFailed` in the SenderKey tests, `Right Nothing` for a rejected ratchet message, `Nothing` for X25519 low-order points and a rejected VRF proof, exactly J(z‖c) for an ML-KEM implicit rejection. An exception is a failure everywhere. The VRF sites written for the former stub test the implemented VRF (determinism, honest proof verifies, proof bound to its message). Setup failures that printed `SKIP` and passed fail. Exposed D7–D10. Verified: `audit-negative`, `mcdc`, `differential-oracle`, the ten M11 suites concerned, `sender-keys`, `sender-keys-edge`, `fuzz-connection`, `crypto-integrity`, `tui-handshake-edge` |
| M2 | `FuzzConnection.hs`, `TUI/HandshakeEdge.hs`, `CryptoIntegrity.hs`, several `INFO` lines counted as passes | Assertions true on every branch | Corrected 2026-12-14. Each assertion has one passing outcome: the read returns the bytes sent, a truncated frame must wait (the timeout was caught as an exception by a `try` inside `timeout`), garbage and every one-bit flip are rejected and the session still decrypts the next genuine message, simultaneous handshakes both succeed, an empty message is delivered exactly. The `INFO` lines that passed on a defect fail: KM-001 (key bytes readable in the key file), KM-014 (exception on an empty or zero salt), KM-018 (failed setup), IB-011 (tested a copy of the old decoder; now the production decoder, D9). `INFO` lines that only print residual-risk notes beside a real assertion are unchanged. Verified: as M1, plus `m11-keymgmt`, `m11-high-keyimpl`, `m11-high-km3`, `m11-medium`, `double-ratchet` |
| M17 | `tools/cmd/vm-smoke/main.go` | A failed or partial source copy was marked ready and tested | A failed copy, directory or marker is `SMOKE_RESULT=FAIL`. Verified: `gofmt`, `go vet`, `go build` |
| M5 | `Differential/Kyber.hs`, `Differential/HaclVsCryptogen.hs` | Oracle vector files are optional and records are dropped silently | Corrected 2026-12-14 (owner decision 5). The RFC known-answer files of `HaclVsCryptogen` are required: a missing file, a record count other than the pinned one (3 each) or a record without every field fails, and an HKDF length is never defaulted. The Kyber trace phases fail when `build/differential/traces/kyber-kat.json` is absent, and a malformed record (id missing, wrong ek/dk/ct/ss length) is an error; so `differential-oracle` stays red until the generator is corrected and run (M13). The libsignal trace replay of `ProtocolLibsignal`, which does not exist, is reported as not implemented and no longer counted as a passed suite. Verified: `differential-oracle` red with exactly the two Kyber trace failures, every other phase passing |
| M6 | `Crypto/Differential/Fuzz.hs`, `Fuzz.hs` | An X25519 that rejects every input passes | Corrected 2026-12-14. On uniformly random inputs a `Nothing` (all-zero result, probability about 2^-251) is a failure, and Diffie–Hellman agreement x25519(a, B) = x25519(b, A) is required, so neither a reject-all nor a constant function passes. Verified: `fuzz`, `differential-oracle` (`differential-fuzz`) |
| M7 | `test/Test/Util.hs` (`checkPropertyIO`), byte ramps in two differential suites | The generator advances one word per iteration whatever the property consumed; ramp inputs are not random | Corrected 2026-12-14. Each property iteration gets its own generator (SplitMix64 of the seed and the iteration index), so iterations no longer see the same stream shifted by four bytes. The two ramp generators (`HaclVsCryptogen.genBytes`, the FFI fuzz of `Primitives.hs`) draw LCG bytes from a mixed seed. Every property suite now runs on different inputs. Verified: the full `required` run of 2026-12-14 and `differential-oracle` |
| M8 | `Network/Socks5Live.hs`, `Network/Transport.hs`, `Hardening/TCP.hs`, `Security/RegressionAudit.hs` (CVE-1 file) | A missing dependency skips a check as a pass | Corrected 2026-12-14. `microsocks` is in the development image (`nix/tiers/dev.nix`); `socks5-live` fails without it and now runs its two tests through the proxy. The IPv6 loopback test, the CVE-1 bridge file check and the TCP fallback port window fail instead of skipping. Verified: dev image rebuilt (`./uv vm build-image`), `socks5-live` 2/2, `transport`, `audit-regression`, `hardening-tcp` |
| M18 | `tools/cmd/test-coqprime`, `tools/cmd/vm-smoke`, legacy gate code, `ci-overnight-verify.sh`, two `readCreateProcessWithExitCode` sites | No subprocess timeout | Corrected 2026-12-14. `test-coqprime` bounds each `coqc` run (10 min, a timeout is a failed variant); `vm-smoke` bounds each step (build 180, test 120, verify 180, release 60 min); the startup tests run every child through `readChildTimed` (120 s, a timeout is a failure, never a fail-closed exit); the unused legacy pre-release gate of `cmd_check.go` is removed; `ci-overnight-verify.sh` already bounds every step. Verified: `go vet` of the three tools in the dev VM, `app-startup` |

**MEDIUM — open, with disposition**

| ID | Site | Defect | Disposition |
|---|---|---|---|
| M3 | `Equivalence.hs`, `Crypto/Differential.hs`, `Differential/Primitives.hs`, `Differential/FiatVsCryptogen.hs` | "Differential" checks of AES-256, ML-KEM and Ed25519 compare the Haskell reference with itself over placeholder C | Open. The placeholders are replaced by extracted code as the charter primitives land; until then these assertions are not evidence. The production AES-256-GCM path is the extracted C of M40.87 and has its own known-answer suites. 2026-12-15: independent oracles added beside them, compiled into the test suite only: HACL* Ed25519 (`differential-fiat-vs-cryptogen`), PQClean ML-KEM-768 (`oracle-mlkem-pqclean`), and the AES-256 block function against the extracted AES-256-GCM C and FIPS 197 C.3 (`differential`, `differential-primitives`); commits fbf5059f and 5174402e. M3 stays open until those suites have passed in the VM; `Equivalence.testGeneratedFFIBridgeParity` (AES ok10/ok11, ML-KEM ok18..ok20) still compares each module with itself |
| M13 | `tools/cmd/umbravox-vm/cmd_kyber.go`, `contrib/oracles/vm-kyber-oracle.nix` | The generator has no guest status file and would accept a truncated JSON file | Deferred: no gate runs the generator and, since H1, nothing consumes its output. It must be corrected before the generator is used again |

**LOW — recorded, open (hygiene)**

L1 `hexDecode` drops a stray nibble; L2 malformed `SHA256SUMS` lines are
skipped and unlisted files are unchecked; L3 the negative loop of
`Crypto/Extracted/GCM.hs` has no `complete` check; L4 a wrong tag length is
indistinguishable from an authentication failure in one wrapper; L5
`Differential/Evidence.hs` prints hard-coded `PASS` lines (no caller) (removed 2026-12-23); L6
`assertNoPlaintextInTraffic` passes on an empty log; L7 two regression tests
are string-presence checks; L8 documented report-only checks and greps that
pass on a grep error in the aggregate `./uv check`; L9 `vm-smoke` `runStatus`
and its hygiene walkers pass on unexpected input; L10 ignored errors in
`fstar-eval` hex arguments and an unwritten results file; L13 lists the
tests that were examined and found sound (L11 and L12 likewise: the
`fstar-eval` script and the VM verdict handling are fail-closed).

### 10.3 Defects found by the remediation

These were hidden at the commencement revision because nothing executed the
native programs, or, for D2, because the known-answer suite never ran. They
are recorded as separate findings as the directive requires.

- **D1 — liboqs signs with out-of-range ML-DSA secret keys. Decided
  2026-12-14 (allowlisted deviation with a warning); implemented the same
  day (see the end of this entry).** For the
  six Wycheproof `InvalidPrivateKey` signing vectors (ML-DSA-44 tc 52 and 53,
  ML-DSA-65 tc 56 and 57, ML-DSA-87 tc 47 and 48) the library completes the
  signature in every build. The corrected harness reports these vectors as
  deviations, never as passes, so the gate exits non-zero. FIPS 204 does not
  require a signer to validate its own secret key, and the expectation of the
  corpus is a question for upstream: owner decision 1.

  **Implementation (2026-12-14).** `DEVIATIONS` names each vector with the
  operations it covers (`sigGen_ext`, `sigGen_int`), the one outcome
  (completion), the owner decision and the warning; a deviation on another
  operation or with another outcome fails, and so does an entry the corpus no
  longer shows. A run whose only deviations are accepted ends
  `PASS_WITH_ACCEPTED_DEVIATIONS` (exit 4); `scripts/oracle-wycheproof.sh`
  accepts it only when the JSON report confirms it, and the warning is
  printed by the harness (first and last line of its text report), by the
  gate script after each build and at its end, by `./uv check` after the
  run, and stored in each report (`warnings`). Deviations are still counted
  as deviations, never as passes. A run without the owner decision still
  ends `PASS_WITH_DEVIATIONS` (exit 3, red). New regression test RT-41.
  Patch record: `contrib/oracles/liboqs-PATCHES.md` section 7; manifest
  `cf6697f3…`. Run `./uv check oracle-assurance` in the dev VM on
  `e2b08f17+dirty` (the uncommitted change itself, 2026-12-14): harness
  regression tests 61 of 61 in each build under `python3` and `python3 -O`,
  0 skipped; corpus in debug, release, asan and ubsan: 3,163 executed, 3,151
  passed, 0 failed, 12 deviations (the six vectors × `sigGen_ext`,
  `sigGen_int`), 0 skipped, 0 unsupported, status
  `PASS_WITH_ACCEPTED_DEVIATIONS`, one warning each; guest status 0, wrapper
  exit 0. The independent review (WP-15) must still accept the allowlist.
- **D2 — the pure-Haskell ML-KEM-768 was not FIPS 203. Corrected.**
  `mlkemKeyGen` hashed `d` instead of `d ‖ Byte(3)`, and `sampleMatrix`
  derived `A[i][j]` from `ρ ‖ i ‖ j` instead of `ρ ‖ j ‖ i`. All 386 known
  answers of the corpus failed; after the two-line correction in
  `src/UmbraVox/Crypto/MLKEM.hs` all 386 match (100 key generations, 133
  encapsulations, 153 decapsulations, 22 of them implicit rejections). Before
  the correction the primitive was exercised only by round trips, which a
  transposed matrix and a different noise seed do not disturb. The reference
  for the correction was the vendored `mlkem-native` reference code.
- **D3 — `mlkemEncaps` does not reject a non-canonical encapsulation key.**
  Decided 2026-12-14: the check is added now in Haskell and again in the
  extraction. Haskell part implemented 2026-12-14 (see the end of this
  entry); the extraction carries it when ML-KEM-768 is extracted. FIPS 203 requires `K-PKE.Encrypt` to fail when a coefficient decoded
  with 12 bits is at least `q`; liboqs rejects such a key
  (`PUBLIC_KEY_MODULUS_CHECK`), the Haskell function has no failure channel
  (13 call sites). Owner decision 3.

  **Haskell implementation (2026-12-14).** `mlkemEncapKeyValid` performs the
  two checks of FIPS 203 section 7.2 (length 384k + 32; every 12-bit
  coefficient of the 384k-byte prefix below q, read directly from each
  3-byte group). `mlkemEncaps` returns `Maybe` and gives `Nothing` for a
  key that fails; the generated wrappers (`CryptoGen` and the committed
  output, in step), `pqEncrypt` (`IO (Maybe ByteString)`) and
  `pqxdhInitiate` (no session) propagate it. The five tests that encoded
  the old behaviour (a malformed key yields a ciphertext or an exception)
  now require the rejection; the other test call sites unwrap valid keys
  with `requireJust`, which fails the suite on `Nothing`. The ML-KEM KAT
  suite now executes the 100 corpus vectors "Public key not reduced" and
  requires their rejection (233/233 match). A boundary test covers q − 1
  and q at both packing positions of each polynomial. A first version of
  the check decoded and re-encoded the key through bit lists and slowed
  every PQXDH handshake (the run hit the 45-minute VM deadline;
  `vectors-mlkem-kat` 70 s → 299 s); the byte check replaced it. `./uv
  build` passed; `./uv test`: the known failures only (eight `tui-paths`,
  `unicode` at 600 s (D5), `app-startup` (D4); `socks5-live` skipped),
  3,793 PASS lines; suite time 1,563 s (run of record 1,625 s). Afterwards
  two lines of `M11HighPQHash` were shortened for the lint gate (a local
  helper, no change of logic): the test suite recompiled without warnings
  and `m11-high-pqhash` passed 16 of 16. Check gates on the change: lint,
  format, license, generated headers and generated drift passed; complexity
  shows only the four known entries.
  Observation: with the parallel build the log of `./uv build` showed only
  `Failed to build test:umbravox-test` without the compiler's message; a
  serial `cabal build -j1` through `./uv exec` showed it.
- **D4 — `app-startup`, "process boot restart preserves fingerprint". Decided
  2026-12-14 (ephemeral development profile, as in M41; the test is replaced
  by tests of both paths); implemented the same day; not from this
  remediation.** Since M17 (commit `4f14c5f6`, ephemeral
  identity by default) a child process that boots with the default
  configuration gets a new identity on every boot; the test encodes a
  persistent identity. It is the open item 11 of the status register. The
  correction of H2 removed the exit-139 skip that could have hidden it.
  Owner decision 4.
  
  **Implementation (2026-12-14).** The startup child of the test boots
  through `initializePersistentIdentity`, the real boot path. Two process
  tests replace the stale one: without a store, two boots give two
  identities and no identity file is written (in the strict profile the boot
  fails closed instead); with the store, the fingerprint survives the
  restart, the store file exists, and a wrong passphrase ends the process
  without a boot. `app-startup` in the dev VM: all assertions passed
  (9 new); lint and format passed.
- **D5 — the `required` test group stalls intermittently in one suite. Open,
    not from this remediation; the cause is not established. Owner decision
    2026-12-14: timeboxed investigation before the charter work.** In some group
    runs the thread of one suite stops making progress until the harness
    abandons it at the 600 s bound (`FAIL: suite '<name>' exceeded timeout
    (600s) — abandoning suite thread (likely hang)`); the remaining suites
    then run normally, and other runs of the same tree complete without any
    suite timeout. The suite differs from run to run (`vectors-mlkem-kat`,
    `identity-startup`, `chat-groups`, `tui-paths`, `unicode`,
    `m11-high-sc2`), and every suite that stalled passes when it is run alone
    (`unicode`: 6 of 6 in 100 s). It predates this remediation: the run of
    record of M40.87 already had `unicode` at the bound. It is not fail-open
    (the abandoned suite is counted as a FAIL), but it makes the gate
    non-deterministic.
  Evidence (dev VM of this repository, 2026-12-13 and 14, `required` group, 2
  vCPUs, GHC 9.14.1):
  - Run 1 (2026-12-13, 2,267 s): 149 suites, 3,781 tests passed, 11 FAIL
    lines: the eight `tui-paths` failures, D4, and two suites at the bound
    (`tui-paths`, `unicode`).
  - Run with `+RTS -S` (23:17 to 00:21 UTC): three suites at the bound
    (`tui-paths`, `unicode`, `m11-high-sc2`). 2.84 million garbage collections
    took 87 s in total and the mutator accounts for 2,288 s of 3,817 s of wall
    time; the rest is time in which no Haskell thread was running, and it
    covers the three stalled suites (1,800 s). Garbage collection is not the
    cause.
  - Run with `-N1`: `unicode` at the bound again; one capability is not a
    workaround.
  - A pure allocation reproducer (about 195,000 collections in 240 s, four RTS
    configurations) did not stall.
  - A run of the M40.88 tree with the test log on guest-local tmpfs
    (2026-12-14) stalled again, in `unicode`. Intervals of 150 s or more
    before the next suite started: `fuzz` 216 s, `vectors-mlkem-kat` 311 s,
    `unicode` 602 s, `m11-sidechannel` 160 s, `fuzz-connection` 401 s.
  - Observed on the way, cause not shown: 24 file descriptors that an earlier
    suite left open on `umbravox-ratchet-persist-test/counter`, and four
    pipes.
  Next steps, in order: run the group with `+RTS -l` and read the eventlog at
  a stall (the event of the stalled thread tells whether it waits on an MVar,
  an STM transaction, a foreign call or a timer), find the suite that leaves
  the wait behind, correct it or the RTS options, and record the result here.
  Owner decision 7.

  **Timeboxed investigation (owner decision D5 of 2026-12-14).** Measured in
  the dev VM on `d0ec2674`: `unicode` run alone (`cabal test umbravox-test
  --test-options=unicode`) passes in 115 s including cabal start-up; in the
  `required` group it ran past its 600 s bound in each of the three wrapper
  runs of 2026-12-14. The suite's own work is therefore not the cause: state
  that earlier suites leave behind (threads, file descriptors, pipes; see
  the leak above) slows it more than fivefold. The eventlog recipe cannot be
  read in the VM as it stands: the test binary accepts `+RTS -l`
  (`-rtsopts`), but no reader (`ghc-events`) is installed. The timebox ends
  here; D5 is carried as a documented defect. Next steps: (1) bisect the
  `required` list with `unicode` appended to each half, which needs a test
  option that runs a list of suites; (2) or add an eventlog reader to the
  dev image (a nix change) and read the eventlog at the stall. Neither the
  suite timeout nor the RTS options in the cabal file is changed.
  Run of 2026-12-14 (tree of the M1/M2 corrections): `tui-paths` and
  `unicode` again at the bound, and the two stalls (1,200 s) took the
  whole `./uv test` past the wrapper's 45-minute VM deadline during the
  111th suite, so the remaining 37 never started. They were run as a
  separate VM job (all passed). The next run (tree of M5–M18, dev image
  rebuilt with `microsocks`) stalled in the same two suites and stopped
  after 111 suites in the same way; the remaining 37 again passed as a
  separate job. D5 can therefore cost not only one
  suite but the tail of the gate; the deadline is not raised, for the
  same reason as the suite timeout.
- **D6 — the proof-evidence gates fail open and compile on the host. Found
  2026-12-14 by `./uv evidence --fast` on `dce6d628` (not from this
  remediation; the same class as findings .01–.11). Points 1 to 4 corrected
  the same day (see the end of this entry); point 5 corrected the same day
  (owner decision 5; see "Point 5 corrected" below).**
  1. `test/evidence/formal-proofs/coq/Makefile` turns every `coqc` failure
     into `SKIP: <file> (coqprime not available)` or `SKIP: <file>
     (ZArith/stdlib not available …)` followed by `&& true`, so `make`
     succeeds and prints "Coq proofs: all checked." whatever `coqc`
     reports. Every consumer that trusts the exit status of that `make`
     therefore passes without a proof being checked: the `[5/11] Coq build`
     gate of `tools/cmd/umbravox-vm/cmd_check.go`, step 1 of
     `check-external-evidence.sh`, and the documented `./uv exec make -C
     test/evidence/formal-proofs/coq`. In the run of record every one of the
     Coq files printed `SKIP` (no `coqc` on the host) and the script printed
     "Coq proofs: PASS". Earlier runs in the dev VM may well have checked
     every file, but no gate run could tell a checked file from a failed
     one, so the Coq counts claimed elsewhere (613 Qed, 0 Admitted) are to
     be re-established by a dev-VM build once this is corrected.
  2. `./uv evidence --fast` announces "no compilation" but runs
     `check-external-evidence.sh` on the host, which runs `make`/`coqc` and,
     where GHC is installed, `runghc` there (AGENTS.md: nothing is compiled
     on the host).
  3. `check-external-evidence.sh` runs under `set -e` and counts with
     `((PASS++))`; with `PASS=0` the expression is 0, its status 1, and the
     script exits right after its first PASS line. Steps 2 to 4 never ran;
     the gate failed for that reason, not for a finding.
  4. The same script reports a primality certificate that cannot run or
     times out as `SKIP`, and a missing Coq directory as "skipped".
  5. The fast gate fails on any `assume val` (including the declarations
     the assumption ledger `ASSUMPTIONS.md` records by design) and greps
     `Admitted` through comments ("Zero Admitted."), so it cannot pass on
     any tree: fail-closed, but it gives no signal.
  The corrections H3 and M12 behave as recorded: grep errors and a missing
  script fail.

  **Correction (2026-12-14).** (1) The Coq Makefile has no `SKIP`: a file
  `coqc` does not accept fails `make`. (2) `./uv evidence --fast` runs only
  grep on the host; `check-external-evidence.sh` runs in the dev VM through
  `execInVM` and refuses to run anywhere else (it is rooted from its own
  location, since the VM source disk carries no `.git`; so are
  `check-assumption-ledger.sh` and `check-proof-hygiene.sh`, with unchanged
  results). (3) Counters no longer end the script under `set -e`; the
  script passes only with all four checks passed. (4) Every check that
  cannot run fails: no `coqc`, no `runghc`, a certificate run that times out
  (600 s) or certifies fewer than both constants, fewer `.vo` files than
  `_CoqProject` lists, no F* sources. The F* admit scan now removes
  comments (nested `(* *)`, `//`) and strings before it looks for an
  `admit` token, so a commented "admit()" no longer counts and an `admit`
  that shares a line with `//` or a comment marker no longer escapes (the
  old filters dropped such lines; tested on a planted sample: 4 of 4 found,
  comment and string cases ignored). Run in the dev VM on the corrected tree
  (2026-12-14): Coq 25 of 25 files checked by `coqc` (the first gate run
  that establishes it), primality certificate 2 of 2 constants, F* admits 0
  outside comments, 8 differential vector files: 4 passed, 0 failed, guest
  status 0. The wrapper still exits 1 because of point 5.

  **Point 5 corrected (2026-12-14, owner decision 5).** The fast gate no
  longer greps: it runs `check-assumption-ledger.sh` and
  `check-proof-hygiene.sh` (read-only, on the host; exit 0 and a final
  `RESULT: PASS` line required). Both strip comments with
  `strip-comments.awk` (nested `(* *)`, `//` for F*, strings kept) and
  fail closed on a missing input. The ledger check requires every
  `assume val` to have a ledger row naming its module (46 found, 34 active,
  12 discharged stubs), every active row to exist in the source, and every
  Coq `Axiom`/`Parameter`/`Conjecture` to be in the new Coq table (9). The
  hygiene check rejects an admit, `--admit_smt_queries true` or `--lax` in
  code, a `Lemma (True)` that is neither a named placeholder nor a ledger
  entry, and an in-body `assume` without an `AUDIT NOTE` naming a ledger ID.
  The ledger was brought in line: the nine `Spec.MLKEM768` declarations
  (MK-001 to MK-009; FIPS 203 G is SHA3-512 and H SHA3-256, the source
  comments had them swapped), the module of SR-001 to SR-006
  (`Spec.SHA256.Refinement`), and the two in-body assumptions MK-B1
  (`ntt_roundtrip`) and MK-B2 (`mlkem_correctness`, which is false as
  stated: ML-KEM decryption fails with probability about 2^-164, so it must
  be restated before it can be discharged). Negative controls: every
  planted violation fails, every comment-only case passes. Run:
  `./uv evidence --fast` passes (ledger PASS, hygiene PASS; dev VM Coq 25 of
  25, primality 2 of 2, F* admits 0, 8 vector files; 4 passed, 0 failed).

  Point 5 was open by intent until then: whether the fast gate should accept the
  assumptions that the ledger records (and whether `ASSUMPTIONS.md` should
  first be brought in line: `check-assumption-ledger.sh` reports nine
  `Spec.MLKEM768` declarations missing from it, and `check-proof-hygiene.sh`
  two in-body `assume` without an audit note in the same file and four
  `Lemma (True)` findings) is a change of what the gate accepts, so it is
  not made here.

- **D7 — a forged ratchet message zeroed the receiver's keys (DR-ZERO).
  Found 2026-12-14 by the corrected `fuzz-connection` [10] (M2); corrected
  the same day.** `dhRatchet` zeroed the root key and both chain keys of the
  state it was given, and the skipped-key eviction zeroed cache entries of
  that state, before the message authenticated. `SecureBytes` are zeroed in
  place, so a message whose header carried an unseen DH key (no key
  material needed) failed GCM and left the receiver holding a state with an
  all-zero root key and all-zero chain keys: its next messages were
  encrypted under keys derived from a zero chain key, which anyone can
  compute, and it could no longer decrypt. The old test passed because it
  never decrypted anything after the flips. Correction: the erasure of
  material the caller's state holds is an action run only after GCM
  succeeds (`decryptInReceivingChain`); on failure nothing the caller holds
  is touched. Verified: `double-ratchet` DR-ZERO (state unchanged by a
  rejected forgery, genuine message and reply decrypt), `fuzz-connection`
  [10] (93 of 93 flips rejected, original still decrypts), `regression-m7`,
  `ratchet-persist`, `m11-high`, `crypto-integrity`.
- **D8 — `mlkemDecaps` raised an exception on a short ciphertext. Found
  2026-12-14 by the corrected `differential-negative` (M1); corrected the
  same day.** The length check ran after `kpkeDecrypt` had been forced,
  which slices with `bsSliceUnsafe`: a 512-byte ciphertext raised
  "bsSliceUnsafe: out of bounds". The production seam
  (`Generated.FFI.MLKEM768`) still delegates to this code (M3), and PQXDH
  passes the peer's ciphertext to it. Correction: a ciphertext that is not
  1088 bytes (the FIPS 203 §7.3 type check) is implicitly rejected with
  J(z‖c) before any decoding. Verified: `differential-oracle`
  (`mlkem-truncated-ct` equals J(z‖c)), `vectors-mlkem-kat` 386/386,
  `m11-high-pq`.
- **D9 — the trusted-key loader accepted non-hex keys as zero bytes (IB-011).
  Found 2026-12-14 by the corrected `m11-high-keyimpl` (M2); corrected the
  same day.** `Storage.Anthony.fromHex` promised `Nothing` on invalid input
  and mapped every non-hex byte to 0: a stored key "GG"×32 loaded as 32
  zero bytes and passed the length check of `loadTrustedKeys`. The test
  tested a copy of that decoder and passed on it with `INFO`. Correction:
  the storage layer has one strict decoder, `Storage.Encryption.decodeHexStrict`;
  `Anthony` uses it. Verified: `m11-high-keyimpl` IB-011 against the
  production decoder, `anthony`, `storage-encryption`.
- **D10 — SC-006 tested a mis-encoded "low-order" point. Found 2026-12-14 by
  the corrected `m11-sidechannel` (M1); corrected the same day.** The bytes
  of the order-8 point decoded to a point of large order (checked by an
  x-only ladder: [8]u is not the identity), so X25519 rightly returned a
  value; the test passed on any outcome. Correction: the list is the seven
  standard encodings (0, 1, both order-8 points, p−1, p, p+1) and their
  top-bit-set forms, checked against the reference and the production
  (generated C) X25519. No defect of X25519. Verified: `m11-sidechannel`.

### 10.4 Red tests of the `required` group that are not from this remediation

`tui-paths` (eight failures, status register item 10; in some group runs the
  suite also reaches the 600 s bound, D5), `unicode` (only when its suite
  stalls in a group run, D5; it passes alone), `app-startup` (D4), and the
  `SKIP` line of `socks5-live` (M8). They are listed with the run of record in
  section 9, item 19.

### 10.5 Observations recorded for later work

- In a binary built with `-fsanitize=address,undefined` by GCC 15.2, a heap
  out-of-bounds store is reported first by UBSan's object-size check and a
  leak by LeakSanitizer; a use-after-free write through a noinline helper is
  reported by AddressSanitizer and signed overflow by UBSan. The gate
  therefore builds an ASan+UBSan+LeakSanitizer configuration and a UBSan-only
  one. Its fault-injection controls (a deliberate leak, a use-after-free
  write, an undefined behaviour and a clean run) show that the three faults
  are reported in the sanitized build, where each one fails the operation,
  and leave no trace without a sanitizer — which is why the sanitized builds
  exist; the clean control passes under the sanitizers.
- The Wycheproof corpus keeps the shared-secret field under `"K"`; key
  generation groups carry no `flags`.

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

