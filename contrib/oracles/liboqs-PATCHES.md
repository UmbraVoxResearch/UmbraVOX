# Vendored liboqs: patch record (UVX-SEC-001, WP-13)

The post-quantum oracle `liboqs` is vendored under
`contrib/oracles/src/liboqs/`.  UmbraVOX builds it only inside the dev VM as
an independent oracle.  Nothing in the library itself is modified: the patch
is confined to its Wycheproof test programs, which UmbraVOX runs as the
native side of the oracle assurance gate (`./uv check oracle-assurance`,
implemented by `scripts/oracle-wycheproof.sh`).

## 1. Upstream revision

| Item | Value |
|---|---|
| Upstream | https://github.com/open-quantum-safe/liboqs |
| Revision | `f986aea60a9f3cb4055474aa212538bb0b14f1fe` |
| Tree | `429355e8b94fb1500d74990a74f35f7ef8e3c516` |
| Vendored in UmbraVOX | commit `7c13b48ce364cec53c15c0ec388be901a4ec2848` |
| License | MIT (`LICENSE.txt` in the vendored tree) |
| Pin record | `nix/oracles/liboqs-pin.json` |
| Integrity | `contrib/oracles/liboqs-MANIFEST.sha256`: SHA-256 of every file of the vendored tree (6665 files); the gate refuses to run on any difference |
| Manifest SHA-256 | `9d174a16b7054beb85c37d9580bd864a5759e153a10e05473e226b8b06dc64f7` |

The vendored tree is a snapshot, not a git submodule: the manifest is what
ties the sources in the tree to the revision above.

## 2. Files changed relative to upstream (`tests/`)

| File | Upstream SHA-256 | Patched SHA-256 | Lines |
|---|---|---|---|
| `vectors_kem.c` | `f73d29b652836525f09a3921db98baca5d67321e2368367b4d80776b26e3fe53` | `7f51d99b011f75d8adbf7d4b8df0a719fdf2e8a742292b9567fcb9f1997d2266` | +229 / −191 |
| `vectors_sig.c` | `9ac2987cfd5c1be16f8f212619e46063909e156c47d4b003bdb06b00c667a0ca` | `42b45cbe1a98f616c69de1f705b0c173490c66eace60490c5e4872b9e1c99a40` | +371 / −80 |
| `test_wycheproof_vectors.py` | `de624553f140a8303de479928ff234125ed6741089b63da77630118718c6fbdf` | `75a63d7d6fa32a19f6c398d583772fcff63731646d5bcf730601cffec2b8a9d7` | +251 / −283 |

`tests/helpers.py` is unchanged (SHA-256 `e04fa66a21b53b1b88d942073e4d52316ce196047f0c962d0a689c277ecfa1ae`).

## 3. Files added inside the vendored tree (`tests/`)

| File | SHA-256 |
|---|---|
| `oqsvec_result.h` | `0112a08acaed2b7fb20d7c3e251c53db4e337b2fe88663378d43e12227235b08` |
| `wycheproof_outcome.py` | `ce069c8eccfd081e443e3795954524095f985ccaee45c6cf7fb0d7f3bf114c55` |
| `wycheproof_outcome_selftest.py` | `ccba39f5b0966d358dba9aeb0eb61b6a7d293afc2c05e56398926dc947870833` |

| Path | Purpose |
|---|---|
| `tests/oqsvec_result.h` | The versioned native outcome contract (`--result-v1`), documented in the header itself |
| `tests/wycheproof_outcome.py` | Standard-library-only supervision: subprocess execution, outcome classification, deviations, JSON evidence report |
| `tests/wycheproof_outcome_selftest.py` | The regression matrix RT-01 … RT-40 as 60 `unittest` tests (subprocess doubles, controlled native integration, real sanitizer controls) |

Added outside the vendored tree:

| Path | Purpose |
|---|---|
| `contrib/oracles/fault-injection/oqsvec_fault.c` | Fault-injection control program with the same argument contract (leak, use-after-free, signed overflow, clean run) |
| `contrib/oracles/vectors/wycheproof/032b56abd1368843e4def50b4975032ec1ec7ba4/` | The pinned corpus (21 files, 2517 vectors) with `PROVENANCE.md` and `SHA256SUMS` |
| `contrib/oracles/liboqs-MANIFEST.sha256` | Integrity manifest of the vendored tree |
| `scripts/oracle-wycheproof.sh` | The gate: builds four configurations, checks the configuration, runs the regression matrix and the complete corpus |

## 4. Why each file is patched

Directive findings are UVX-SEC-001.01 … .11 (`doc/UVX-SEC-001-ORACLE-ASSURANCE.md`).

| Finding | Defect in the upstream harness | Correction |
|---|---|---|
| .01, .02, .04, .05 | A vector was judged from the exit status and a few strings on stderr: an abort, a crash, a sanitizer report or an unrelated error read as "correctly rejected" | Every native run ends with exactly one machine-readable record of what was observed; the record is the only input to the verdict |
| .03 | Signing was judged by a success exit | Signing reports completion and compares against the expected signature when the vector has one |
| .06 | Success, rejection, crash and infrastructure failure were not distinguishable | Eight outcomes with distinct exit codes (0 … 6); abnormal states (signal, timeout, launch failure, output failure) never produce a verdict |
| .07 | Private keys were expanded from seeds without validating the result | A key is used only when key generation completes and its public key equals the vector group's; length and hex are checked strictly |
| .08 | Subprocesses ran without a bound | Process groups with a deadline; a timeout kills the whole group and fails the operation |
| .09 | Vectors were dropped silently; coverage was not accounted | Every applicable vector is executed; discovered, executed, passed, failed, unsupported and omitted counts are reported and must agree |
| .10 | Python `assert` decided the verdict (disabled under `-O`) | No `assert` statement remains in the harness; verdicts are explicit and identical under `python3 -O` |
| .11 | Arguments were parsed without validation | Every argument is validated (hex, exact length) before anything runs |

## 5. The native outcome contract

With `--result-v1` a vector program prints its former output and, as the
last line of stdout, exactly one record:

```
OQSVEC v=1 alg=<alg> op=<op> outcome=<OUTCOME> reason=<REASON> compare=<not_requested|match|mismatch> complete=<0|1>
```

Outcomes and exit codes: `OPERATION_SUCCESS` 0, `KNOWN_ANSWER_MISMATCH` 1,
`CRYPTOGRAPHIC_REJECTION` 2, `STRUCTURAL_REJECTION` 3,
`UNSUPPORTED_OPERATION` 4, `INVALID_TEST_INVOCATION` 5, `INTERNAL_ERROR` 6.
`UNEXPECTED_ACCEPTANCE` is a conclusion of the harness (an operation
succeeded where the vector required a rejection); no tool emits it and a
record carrying it is rejected.  The record is written once by the normal
exit path, so
a process that dies leaves no record and a record cannot precede a later
crash.  The full specification, the reason codes and the argument forms are
in `tests/oqsvec_result.h`.

## 6. Compatibility with the upstream invocation

* Without `--result-v1` both vector programs keep the upstream command
  lines, stdout text and the `EXIT_SUCCESS` / `EXIT_FAILURE` contract.
* Two corrections apply to legacy invocations as well, on purpose: a
  malformed argument (bad flag, bad hex, wrong length) makes the tool exit
  with `EXIT_FAILURE` instead of running on a misread argument, and a
  missing expected value is never replaced by invented key material.
* `test_wycheproof_vectors.py` keeps the upstream collection (same files,
  same parameter sets) and remains runnable with pytest; its verdict is now
  fail-closed: a disabled mandatory algorithm fails instead of being
  skipped, and every vector is executed.
* Without `WYCHEPROOF_VECTORS_DIR` the adapter fetches vectors from the
  network and announces that this is not release evidence.  The gate always
  sets it to the pinned corpus.

## 7. Removal conditions

The patch is removed when an upstream liboqs revision provides equivalent
assurance and UmbraVOX vendors it: a machine-readable outcome contract or an
equivalent fail-closed supervision of the vector programs, no reliance on
Python `assert`, bounded subprocesses, strict private-key expansion and
complete coverage accounting.  Until then every re-vendoring must carry the
patch forward and re-run `./uv check oracle-assurance`.

## 8. Review history

| Date | Event |
|---|---|
| 2026-12-02 | Issue #1 filed by jiliheng0123: negative Wycheproof harnesses count native crashes as expected rejections |
| 2026-12-13 | Directive UVX-SEC-001 recorded (commit `d28d02d1`); patch, harness, gate and this record written; regression matrix and corpus executed in the dev VM (see the completion report, `doc/UVX-SEC-001-ORACLE-ASSURANCE.md` section 9) |
| pending | Independent review (WP-15, human) and upstream report / patch offer (owner) |
