# Handoff — current state and how to continue (living document)

**Keep this file current.** Any agent that changes the state of the work
(a commit, a decision, a job started or finished, a finding) updates the
"State" and "Next" sections in the same commit. Another agent must be
able to continue from a clean checkout with this file alone, plus the
documents it points to. It is a map, not evidence: evidence lives in
`doc/recovery/MVP-IMPLEMENTATION-STATUS.md`, `doc/TODO.txt`,
`doc/assurance-matrix.md` and the commit messages.

Last updated: 2026-12-15 19:45 (this file's commit).

## 0. Read first, in this order

1. `AGENTS.md`: build rules (everything through `./uv`, never on the host;
   one VM job per checkout; a second job runs in a second worktree).
2. `doc/SECURE-MVP.md` and `doc/recovery/OWNER-DECISIONS.md`: what is
   approved. The decisions of 2026-12-15 are D06-C, S1/S2, T13, T14, T15
   and "M36E.2a, process dumpability, VM scheduling".
3. `doc/TODO.txt`, the open items of the first 360 lines (MVP work).
4. `doc/recovery/MVP-09-ACCEPTANCE-REGISTER.md` (AT-01 to AT-16) and
   `doc/recovery/EXECUTION-AND-ACCEPTANCE.md` (acceptance matrix).
5. This file, section 3, for the next actions.

## 1. Lines not to cross

- Owner decisions are the owner's: list them and ask; never decide.
- The independent review (AT-12, WP-15, MVP-11, charter stage 5) cannot be
  done by an AI.
- Fail closed: a skip, crash, timeout or missing input is never a pass;
  never relax a gate, raise the F* per-module bound (3600 s) or change the
  RTS options to pass.
- A wrapper's exit code is not a result: read
  `build/vm-output/vm-exec.log` and `vm-exec-status`. Report every check as
  passed, failed (with its lines) or not run. Never write "verified" for
  something that was not run.
- No production crypto from the Haskell references (they are oracles;
  `./uv check mvp-reachability` enforces it). T09: one AES-GCM code path, no
  AES-NI/cpuid/AVX.
- Never hand-edit generated or extracted C: fix CryptoGen or the F* source
  and regenerate.
- Commits: identity `cyanitol <gitnoreply@cyanitol.com>`, prefix
  feat/fix/proof/test/docs/infra/chore, no Co-Authored-By, explicit paths
  only (check `git diff --cached --name-only` before committing), security
  fixes carry Finding/Vulnerability/Fix/Verified. Push to `main` with the
  repository's deploy key, then confirm `git rev-parse HEAD origin/main`.
- Nothing is written outside the project directory (scratch in
  `build/test-tmp/` or an excluded scratch directory).

## 2. State (2026-12-15)

Done today (see `MVP-IMPLEMENTATION-STATUS.md` for evidence):

- **Crypto assurance:** every HACL* runtime primitive has a non-HACL*
  oracle (`oracle-symmetric`, `oracle-x25519`, `oracle-ed25519`,
  `oracle-mlkem-pqclean`). Upstream Wycheproof passes on the runtime
  (`wycheproof-upstream`), as do NIST ACVP ML-KEM-768 (80/80,
  `vectors-mlkem-acvp`). No shipped code calls a Haskell reference.
- **F\*:** `Spec.SHA256` passes the gate (179 s); against it the four
  `Impl.SHA256.*` modules pass (1207 s); extraction and extracted-drift
  pass.
- **AT-10 (strict client):**
  - The 25 tooling subcommands are refused.
  - `umbravox-headless` refuses unsupported options.
  - Core-file limits are 0 in the strict profile.
  - A disk-write audit found that only `identity.store` (0600) is written.
  - The log, swap and core-dump risks are documented in the MVP-09 register.
- **Quality:**
  - Zero warnings on a full build, and `./uv build` fails on any warning.
  - The traffic verifier fails closed.
  - The plugin resolver lists each dependency once and refuses a cycle.
  - Editor toolbar clicks work again.
  - The passphrase of a new store is entered twice.

In progress, **not committed** (working tree of the main checkout):

- `test/evidence/formal-proofs/fstar/Spec.Ed25519.fst` (M36E.0):
  - `prime` and `group_order` are written as literals, with
    `prime_value`/`group_order_value` lemmas. The old `normalize_term`
    form failed its own `pos` refinement: Error 19 at line 25, the first
    declaration, so the gate never reached anything else.
  - `decode_point` refuses x = 0 with the sign bit set (RFC 8032 5.1.3
    step 4); its dead `u % prime = 0` branch is removed.
  - The false comment near `encode_decode_round_trip` is corrected.
  - If the edit is lost, re-apply it from this description.
  - Diagnostic of the edited file (2026-12-15, main checkout, 2700 s
    timeout, exit 124): every declaration up to `encode_le_32` passes,
    including the new constants. The body of `encode_point` (unchanged, never
    reached before) was still being checked when the diagnostic timed out,
    at rlimit 300. A low rlimit makes a Z3 loop unlikely and points at the
    normaliser, but that is not shown. Next for it: a run with
    `--split_queries always` on `encode_point` and a shorter timeout, to
    find the exact step.

Also uncommitted, written 2026-12-15 17:30, host checks only (lint, format,
license, provenance and Go tests pass; nothing built or run in the VM yet):

- **M36E.2a, fiat-crypto vendored.**
  - `csrc/fiat/curve25519_64.c` is upstream's `fiat-c/src/curve25519_64.c`
    at tag v0.1.6 (commit 9d068246), byte for byte. With it come
    `LICENSE-MIT`, `COPYRIGHT`, `AUTHORS` and `SHA256SUMS`.
  - `fiat_25519_64.c/.h` are removed. Compared with upstream first: no
    shared text, 578 lines against 972.
  - `csrc/oracle/ladder_x25519.c` includes the `.c` file (its functions are
    static) and calls `carry_mul`/`carry_square`.
  - The cabal test stanza lists the vendored file; the PROVENANCE row has
    origin `fiat`.
  - New `tools/cmd/umbravox-vm/check_fiat_vendor.go`, with tests, is part of
    the provenance gate. It fails if a pinned file changes or a C file is
    unpinned; a live fault control was refused (rc 1).
  - Docs swept: csrc/fiat README and VENDORING, LICENSING, SBOM, the
    charter, VERIFIED-C, the assurance matrix, ASSUMPTIONS T10.8 and
    THIRD_PARTY_LICENSES.
  - To verify: `./uv build`, suite `oracle-x25519`, `./uv check isa-baseline`.
- **PR_SET_DUMPABLE.**
  - `csrc/process_dumpable.c` is a hand-written adapter:
    `umbravox_set_nondumpable`/`umbravox_get_dumpable`. It is in the library
    c-sources, with a PROVENANCE row of origin `own`.
  - `UmbraVox.App.CoreDump`: `applyCoreDumpPolicy` also calls it in the
    strict profile and fails closed on -1. `processDumpable` is new.
  - MVPScope asserts PR_GET_DUMPABLE = 0 in the strict build, and no change
    in development.
  - The out-of-process probe runs the strict and development headless
    builds as `nobody` and checks that the same user cannot read
    `/proc/<pid>/environ` and that `/proc/<pid>/mem` is owned by root. The
    development build is the control. The script is in the excluded
    scratch directory; its logic: setpriv --reuid=65534, then stat and cat
    of /proc/<pid>.
  - To verify: `./uv build`, `./uv test secure-mvp-strict`, the probe.

Results since then:

- `Spec.SHA256KAT` alone in the gate (wt2): TIMEOUT at 3600 s, so not
  verified.
  - Its first query passed in 0.4 s. The time went after it, probably into
    a normaliser evaluation of SHA-256 on the KAT input (not confirmed).
  - It is recorded in TODO "F* gate findings".

Running when this was written (owner order, alone, no second VM):
`./uv build`, then `./uv test`, then `./uv check`, with 16 GB and 4 cores,
started 19:45. Each step's VM log is copied to `build/test-tmp/full/`.

## 3. Next, in order (owner decision 2026-12-15 on scheduling)

1. Let the running F* jobs finish; record their results (TODO "F* gate
   findings", M36B.1 item; assurance matrix).
2. **Full `./uv test` and full `./uv check`, alone** (no second VM running).
   Record per suite; re-run a failure alone only to diagnose it, never to
   overwrite the full-run result.
3. **M36E.2a:** vendor genuine fiat-crypto into `csrc/fiat` by
   `csrc/fiat/VENDORING.md` (tagged release, pinned checksums). Compare with
   the current file first; update `csrc/PROVENANCE.tsv` and the record.
4. **`PR_SET_DUMPABLE`:** add a hand-written C shim in `csrc/` (prctl is
   variadic) called at strict-profile startup next to
   `UmbraVox.App.CoreDump`; add a PROVENANCE row (hand-written) and an ISA
   rule if needed; test that `/proc/self/status` reads `Dumpable: 0`; add it
   to the owner's review list.
5. **M36E.0:**
   - `Spec.Ed25519` through the gate, alone, with statements unchanged
     except the decoder fix; re-prove `encode_decode_round_trip` (on-curve
     and x = 0 imply sign bit 0).
   - Then `Spec.VRF` and `Spec.StealthAddress`, which call `decode_point`.
6. **The rest of the gate:**
   - `Spec.SHA256KAT`, `Spec.HMAC` and `Spec.HKDF`, each alone.
   - Then the modules that fail today: `Spec.ChaCha20`, `Spec.ChaChaPoly`,
     `Spec.Ed25519Extended` (its `decode_point` is a structural stub).
7. **MVP-09 adversarial integration on built clients:**
   - AT-05 LAN, AT-06 manual endpoint, AT-07 NAT/relay;
   - AT-13 multi-node DHT, AT-16 journeys;
   - mostly in-process today.
8. **Release packaging** (`./uv release secure-mvp`, blocked by design until
   its gates pass). Then the installed-package AT-10 probe and AT-11
   (two reproducible builds, signed manifest/SBOM/NOTICE).
9. Smaller items:
   - installed-client guide (MVP-07, with the T15 passphrase text);
   - PcapVerify's entropy measure and packet slicing (TODO M40.71b);
   - the builds of `./uv test`/`check`/`verify` are not covered by the
     warning check.

Owner only (list them, never do them):

- the independent review (AT-12, WP-15, MVP-11, stage 5 of the AES-256-GCM
  and SHA-256 chains, and the new C shim);
- review of each ledger entry T10.1–T10.9 and T13 (`ASSUMPTIONS.md`);
- seed publication; issue #1 and the liboqs upstream report.

After the MVP (owner S1/S2, T14, T15, D06-C): live groups (AT-14), the
rendezvous service, VRF, scrypt, and our own extraction of every primitive
(M36E.BF).

## 4. How to run things (recipes)

Every command runs in a VM through `./uv`. Size the guest explicitly:

```bash
UMBRAVOX_VM_MEM_MB=8192 UMBRAVOX_VM_CORES=2 ./uv build      # fails on any GHC warning
UMBRAVOX_VM_MEM_MB=8192 UMBRAVOX_VM_CORES=2 ./uv test       # full suite
UMBRAVOX_VM_MEM_MB=8192 UMBRAVOX_VM_CORES=2 ./uv test secure-mvp-strict
UMBRAVOX_VM_MEM_MB=8192 UMBRAVOX_VM_CORES=2 ./uv check      # all gates
```

**Several exact suites in one VM job.** Write this to an excluded scratch
file and run it with `./uv exec -- bash <file> <suite> ...`. An unknown
suite name exits 1 with "Unknown suite": check the names in `test/Main.hs`.

```bash
cd /work/umbravox || exit 2
cabal build umbravox-test --enable-tests > /output/suites-build.log 2>&1 || exit 3
bin=$(cabal list-bin umbravox-test); fail=0
for s in "$@"; do "$bin" "$s" > "/output/suite-$s.log" 2>&1; r=$?
  echo "SUITE $s rc=$r"; [ $r -ne 0 ] && fail=1; done; exit $fail
```

**The F\* gate on named modules** (the gate's own runner; F* stops at the
first failing declaration of a module):

```bash
cd /work/umbravox && cabal run -v0 fstar-verify -- Spec.X Impl.Y > /output/fgate.log 2>&1
# full F* log of a module: test/evidence/formal-proofs/fstar/_output/fstar-verify-<Mod_Name>.log
```

**Per-declaration diagnostic (not a gate)**, to find a failing or slow
declaration: in `test/evidence/formal-proofs/fstar`, run `fstar.exe
--cache_checked_modules --already_cached Prims,FStar --include <ulib>
--include . --odir /tmp/o --cache_dir /tmp/c --z3rlimit 2000
--admit_smt_queries false --query_stats --timing <Mod>.fst` under a
`timeout`. `<ulib>` is `$(dirname $(readlink -f $(command -v
fstar.exe)))/../lib/fstar/ulib`.

**After changing an F\* module that an extraction hashes:**

1. Run `./uv exec -- bash scripts/fstar-extract.sh` and `... --check`.
2. Copy `csrc/extracted/MANIFEST.txt` back. Only the source hash changes
   when the C is identical.
3. Run `./uv check extracted-drift`.

**A full build that shows every warning**: `cabal build all --enable-tests
--builddir=dist-newstyle/<fresh>`, then remove that directory (an
incremental build shows only the recompiled modules).

**Host-side checks** (allowed on the host: the Go tool and its tests).
Build the probe with `GOTOOLCHAIN=local GOPROXY=off GOFLAGS=` and the
module and build caches under `build/go/`, then run `<probe> check lint |
license | format | provenance | assurance | workflows | mvp-reachability`.
`assurance` compares commit times: a commit that touches crypto sources
must also touch `doc/assurance-matrix.md`.

**Second worktree** (AGENTS.md "Two VM jobs at once"):
`build/worktrees/wt2`. Sync changed files with `cp`, then `cmp`. Its logs
are in its own `build/vm-output/`. Never rebuild `build/vm/image` while
either worktree has a VM job.

## 5. Pitfalls met (so the next agent does not repeat them)

- `cabal build -v0` hides warnings: never use it as warning evidence.
- A suite that times out beside a second VM may pass alone; record both,
  and treat the full run as the result. The owner wants the full run alone.
- `$!` of `timeout cmd &` is the `timeout` process: read the child's
  `/proc/<pid>` through `pgrep -P`.
- The old handoff (`HANDOFF-2026-12-14.md`) is history; this file
  supersedes it.
