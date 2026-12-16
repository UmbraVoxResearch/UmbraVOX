# Handoff — current state and how to continue (living document)

**Keep this file current.** Any agent that changes the state of the work
(a commit, a decision, a job started or finished, a finding) updates the
"State" and "Next" sections in the same commit. Another agent must be
able to continue from a clean checkout with this file alone, plus the
documents it points to. It is a map, not evidence: evidence lives in
`doc/recovery/MVP-IMPLEMENTATION-STATUS.md`, `doc/TODO.txt`,
`doc/assurance-matrix.md` and the commit messages.

Last updated: 2026-12-16 08:50 (this file's commit).

## 0. Read first, in this order

1. `AGENTS.md`: build rules (everything through `./uv`, never on the host;
   one VM job per checkout; a second job runs in a second worktree).
2. `doc/SECURE-MVP.md` and `doc/recovery/OWNER-DECISIONS.md`: what is
   approved. The decisions of 2026-12-15 are D06-C, S1/S2, T13, T14, T15,
   "M36E.2a, process dumpability, VM scheduling" and "F* gate scope"; of
   2026-12-16, "Test shards, suite scope and DNS bootstrap".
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

## 2. State (2026-12-15, evening)

Done today (see `MVP-IMPLEMENTATION-STATUS.md` for evidence):

- **Crypto assurance:** every HACL* runtime primitive has a non-HACL*
  oracle (`oracle-symmetric`, `oracle-x25519`, `oracle-ed25519`,
  `oracle-mlkem-pqclean`). Upstream Wycheproof passes on the runtime
  (`wycheproof-upstream`), as does NIST ACVP ML-KEM-768 (80/80,
  `vectors-mlkem-acvp`). No shipped code calls a Haskell reference.
- **M36E.2a (3afac92d):** `csrc/fiat/curve25519_64.c` is fiat-crypto
  v0.1.6 byte for byte, pinned and checked by `./uv check provenance`;
  `oracle-x25519` 44/44 over it.
- **AT-10 (strict client):**
  - The 25 tooling subcommands are refused.
  - `umbravox-headless` refuses unsupported options.
  - Core-file limits are 0 in the strict profile.
  - The process is non-dumpable (6fc9e2d7): `secure-mvp-strict` passes, and
    the out-of-process probe shows root-owned `/proc/<pid>` and an
    unreadable environ for the strict node, while the dev control is
    readable. The shim's review is on the owner list.
  - A disk-write audit found that only `identity.store` (0600) is written.
- **F\*:** `Spec.SHA256` passes the gate (179 s); against it the four
  `Impl.SHA256.*` modules pass (1207 s); extraction and extracted-drift pass.
- **Full runs, alone (owner order), 16 GB and 4 cores:**
  - `./uv build`: clean.
  - `./uv check`: every gate passed.
  - `./uv test`: **no result**. Run 1 was ended by the 45 min deadline at
    suite 106 of 160, without stalls. Its one failure, stale expectations in
    `tools-fstar-verify`, is fixed (139b45ad).
  - Run 2 was the same command with a 150 min host deadline. It ended after
    9009 s, in the recovery group. In it, 11 suites passed the 600 s bound
    one after another, and `transport` and `hardening-tcp` aborted with
    "Connection refused". This is **D5, reproduced with no second VM**.
  - Logs of both runs: `build/test-tmp/full/` and `build/test-tmp/full2/`
    (not committed; local).
- **Owner decision, F\* gate scope:** post-MVP modules (`Spec.VRF`) stay in
  the gate and are reported, but do not count for the MVP.
  Implementation is open.
- **D5, third defect, fixed (this commit):** `thClose` and the UDP tests
  closed a socket while its receive loop still read it. The descriptor
  number is reused by the next socket, whose datagrams the old loop can
  take. The receive loop is now the socket's only closer.
  - Seen as: `udp-transport` stalled after the 24 suites before it (two
    group runs, never alone).
  - The bisection (five chosen lists in one process) found no stall, but
    every run printed the race's uncaught server-send failures.
  - Verified in the VM: `udp-transport` 25 times in one process, 8/8 each,
    no uncaught exception; a mixed list passed. The race depends on
    timing, so there is no deterministic fault control.
  - **D5 CLOSED 2026-12-16:** `./uv test required` three times in a row,
    alone (02:49-03:30 UTC): 13, 12 and 13 min, every suite passed, no
    timeout, no uncaught exception (logs `build/test-tmp/req1..3/`).
- **Owner decisions 2026-12-16** (`OWNER-DECISIONS.md` "Test shards, suite
  scope and DNS bootstrap"):
  - `./uv test` runs the required group as shards;
  - 18 suites are post-MVP: run and reported, not counted for the MVP;
  - DHT bootstrap from a plain DNS TXT record, in the MVP, with the eclipse
    risk accepted; our own minimal resolver; the domain is configured only.

- **`./uv test` is green (2026-12-16 02:25 UTC):** the required group as
  13 shards, every shard passed, about 12 min, 0 warnings (16 GB, 4 cores,
  alone; logs `build/test-tmp/shards3/`). The two runs before it found two
  more hangs and test defects, fixed:
  - `m11-high-proto` PL-018(b) waited on a loopback pair that was never
    closed (loopback `thClose` was a no-op); the close now ends the peer's
    read, and PL-018 bounds each wait at 10 s;
  - `dht-transport` read a 200 ms timeout as "no response"; it now asserts
    the server's close.
- **PcapVerify fixed (this commit):** the entropy and nonce checks read
  the capture themselves and measure bits per byte over TCP/UDP payload
  only (the old measure counted tcpdump's 16-bit groups with headers, so
  plaintext passed). Green in the dev VM; `./uv build` clean; complexity
  gate passed.
- **`./uv check` on 6de8c947 (2026-12-16 02:48 UTC): every gate passed**
  (lint, format, license, complexity, ISA baseline with 467 objects and 10
  executables, generated headers and drift, extracted drift, provenance,
  workflows, MVP reachability, assurance, SBOM); oracle assurance "PASS
  WITH ACCEPTED DEVIATIONS" (12 documented deviations, never passes; the
  D1 warning).
- **Committed with it:** shards (`test/shards.txt`, deadlines from the
  measured times), DHT bootstrap from DNS TXT
  (`UMBRAVOX_DHT_BOOTSTRAP_DNS`, suite `dht-dns-bootstrap`), the F\* gate
  scope (`postMVPModules = [Spec.VRF]`, MVP and post-MVP counts in the
  summary) and the harness diagnostics (`suites:a,b,c`, stuck-thread
  report).

In progress:

- `test/evidence/formal-proofs/fstar/Spec.Ed25519.fst` (M36E.0) is
  **committed but does not pass the gate yet** (it did not pass before
  either: Error 19 at line 25):
  - `prime` and `group_order` are literals, with `prime_value`/
    `group_order_value` lemmas.
  - `decode_point` refuses x = 0 with the sign bit set; its dead
    `u % prime = 0` branch is removed; the comment near
    `encode_decode_round_trip` is corrected.
  - `encode_point` is under `--fuel 0 --ifuel 0 --z3rlimit 300` with
    `lemma_div_lt_nat` and `small_mod`: it now passes.
  - Gate run 2026-12-16 03:34-04:35 UTC (alone): `[TIMEOUT]` at 3600 s,
    listed under "MVP modules" (the new summary lines work). Every query up
    to `pow_mod_equiv` (line 768) succeeded; then no query: `fmul_inverse`
    stated FLT with the literal `prime` and called `fermat` where
    `fermat_alt` is the needed lemma. Now `fermat_inverse` proves it for a
    variable prime and is applied to `prime`: both check in under 100 ms
    (diagnostic `.t09-scratch/ed-diag.sh`, `--timing --query_stats`, log
    `build/vm-output/ed-diag/fstar.log`, copied to
    `build/test-tmp/ed-diag1/`).
  - Survey method (not the gate): `.t09-scratch/ed-survey.sh` runs the
    module with a 120 s soft Z3 bound per query (`--z3cliopt -t:120000`);
    `.t09-scratch/survey-loop.sh <n>` runs it through `./uv exec` and
    summarises (log copied to `build/test-tmp/ed-survey-<n>/`). F\* stops
    soon after the first failing declaration, so it is one fix per round
    (3-9 min). Fixed and passing in the survey so far: `point_double_is_add`
    (now 33 s), `scalar_mult_zero/one`, the signing lemmas (`trefl` for the
    unfolding of `ed25519_sign`), `euler_criterion_square`, `sqrt_unity`,
    `fsqr_fmul`; details in TODO M36E.0.
  - Map (08:48 UTC; `.t09-scratch/map-round.sh`, a scratch copy that
    admits the SMT queries of named declarations, never committed): with
    only `encode_decode_round_trip` and the six KAT lemmas admitted, the
    module verifies. Left: move the KATs unchanged to `Spec.Ed25519KAT`
    (Seq exposed, the `Spec.SHA256KAT` precedent); prove
    `encode_decode_round_trip` (never proved: see TODO M36E.0). Then the
    gate on the module alone (`.t09-scratch/fgate-ed.sh`, 90 min bound).
- **Spec.SHA256KAT diagnostic** (scratch, ready, not run): six one-line
  modules time `assert_norm` on pieces of `Spec.SHA256` (one
  `UInt32.rotate_right`, `ssig0`, `pad`, the schedule of the "abc" block,
  one round, one compression), 300 s each, Seq exposed as in the gate.
  - Recipe: section 4. Expected values, computed on the host, check out:
    the compression output equals the FIPS "abc" digest.
  - Hypothesis to test: `rotate_right` is not a normaliser primitive and
    unfolds to bit vectors.

## 3. Next, in order

1. **M36E.0:** `Spec.Ed25519` through the gate, alone, with the
   `encode_point` change (`.t09-scratch/fgate-ed.sh`: build,
   `tools-fstar-verify`, then the gate on that module; the summary must show
   the new MVP and post-MVP lines); then `Spec.StealthAddress`. `Spec.VRF`
   follows, but as post-MVP.
2. **Spec.SHA256KAT:** run the diagnostic (section 4); repair the slow
   piece without changing any statement; then the gate alone.
3. **The rest of the gate:** `Spec.HMAC` and `Spec.HKDF`, each alone; then
   `Spec.ChaCha20`, `Spec.ChaChaPoly` and `Spec.Ed25519Extended`.
4. **MVP-09 adversarial integration on built clients:** AT-05 LAN, AT-06
   manual endpoint, AT-07 NAT/relay, AT-13 multi-node DHT, AT-16
   journeys.
5. **Release packaging** (`./uv release secure-mvp`, blocked by design until
   its gates pass). Then the installed-package AT-10 probe and AT-11 (two
   reproducible builds, a signed manifest, SBOM and NOTICE).
6. **Smaller items:**
   - the installed-client guide (MVP-07, with the T15 passphrase text);
   - the warning check for the builds of `./uv test`, `check` and `verify`.

Owner only (list them, never do them):

- the independent review: AT-12, WP-15, MVP-11, stage 5 of the AES-256-GCM
  and SHA-256 chains, and `csrc/process_dumpable.c`;
- review of each ledger entry T10.1–T10.9 and T13 (`ASSUMPTIONS.md`);
- seed publication; issue #1 and the liboqs upstream report.

After the MVP (owner S1/S2, T14, T15, D06-C): live groups (AT-14), the
rendezvous service, VRF (its proofs are reported in the gate but not
counted), scrypt, and our own extraction of every primitive (M36E.BF).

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

**Spec.SHA256KAT diagnostic (not a gate).** Write to an excluded scratch
directory one module per piece, each holding one top-level `let _ =
assert_norm (...)` against a value computed independently (open
`FStar.Seq` and `Spec.SHA256`):

- `UInt32.rotate_right 0x12345678ul 7ul == 0xf02468acul`;
- `ssig0 0x12345678ul == 0xe7fce6eeul`;
- `Seq.length (pad abc) = 64`;
- `Seq.index (schedule blk) 63 == 0x12b1edebul`;
- round 0 of the initial state, word 4, `== 0xfa2a4622ul`;
- `Seq.index (compress init_hash blk) 0 == 0xba7816bful`.

Here `blk` is the padded "abc" block as a 64-byte literal. Run each with
the gate's flags for Seq-exposing modules, under `timeout 300`:
`--already_cached Prims --expose_interfaces <ulib>/FStar.Seq.Base.fst`,
with `--include` for ulib, the F* directory and the scratch directory,
plus `--query_stats --timing`. Then record which module times out.

**A full run of the required group with timing**, when `./uv test`'s
45 min deadline is too short: through `./uv exec` with
`UMBRAVOX_EXEC_TIMEOUT_MIN=150`, a script that runs `cabal build all
--enable-tests` and then `cabal test umbravox-test
--test-options='required'`, timing each. This is the same command; only
the host deadline differs, and it must be reported as such.

**Out-of-process dumpability probe (AT-10).** Build the strict
(`--builddir=dist-newstyle/mvp-profile --constraint='UmbraVox
+mvp-profile'`) and the development `umbravox-headless`, and copy both to
`/var/tmp`. Run each with `setpriv --reuid=65534 --regid=65534
--clear-groups env -i ... timeout 30 <bin> --timeout 6 --port <p> &`, with
`UMBRAVOX_DATA` and `UMBRAVOX_STORE_PASSPHRASE_FILE` in a directory owned by
`nobody`. Find the node by executable path (`readlink /proc/<p>/exe` for
each pid of `pgrep -u 65534`), and check:

- `stat -c %U /proc/<node>/mem`: root for strict;
- whether `setpriv ... cat /proc/<node>/environ` succeeds: it must fail for
  strict and succeed for development.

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
- `$!` of `timeout cmd &` is the `timeout` process, and `$!` of a shell
  *function* run with `&` is a subshell, whose child is the wrapper, not
  the program. Find the program by `readlink /proc/<pid>/exe`. A probe
  that looked at the `timeout` process reported the strict node dumpable
  (2026-12-15).
- A host deadline that ends a VM is "not run" for the suites it cut off,
  never a pass; report how far the run got.
- The old handoff (`HANDOFF-2026-12-14.md`) is history; this file
  supersedes it.
