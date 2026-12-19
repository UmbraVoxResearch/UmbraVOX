# Handoff, lane B (parallel worktree `build/worktrees/lane-b`, branch `lane-b`)

Lane B of the agent pipeline (`doc/recovery/AGENT-PIPELINE.md`). Lane B does not edit the shared docs
(`HANDOFF.md`, `CHANGELOG.txt`, `TODO.txt`, the status register, the threat model, `QUICKSTART.md`);
every lane B commit updates this file instead, and its entries are folded into the shared docs when the
lanes end.

## State

- 2026-12-19 04:35 UTC, **B2 F* SHA512 stall (HANDOFF section 3 items 0-1): found with `--log_queries`,
  repaired, gate PASS alone and in the complete run (done; the complete run is red for other reasons, below).**
  - **Finding.** `--log_queries` on the whole module with the gate's flags (`.t09-scratch/sha512-logq2.sh`,
    evidence `build/test-tmp/goose/b2/logq2/sha512-logq2/`): F* writes one file `queries-Spec.SHA512.smt2`
    (16.1 MB); 318 of its 319 queries carry a `; STATUS: unsat` trailer. The query without an answer is the
    LAST query of the body of `initial_schedule_prefix_index` (lines 939-978): the wildcard case of the
    16-branch `match t` (`~(t = 0) /\ ... /\ ~(t = 15)`, `t < 16`). It is not the val of
    `schedule_low_words_spec` (the earlier note was off by one declaration). The process that spins is
    `z3-4.13.3` (`/nix/store/f9pqwlwac656m4yw1wamy9gjfbgk88z4-z3-4.13.3`, the Z3 that F* 2026.03.24~dev starts
    itself, not the z3 4.16.0 on PATH), state R for the whole stall while `fstar.exe` waits in `read` on
    its pipe. Replayed alone in that Z3 with its persistent level-1 context (`.t09-scratch/sha512-replay.sh`,
    `build/test-tmp/goose/b2/replay1/`): no result in 240 s at its own rlimit 150000000 (F* 300); at rlimit
    2000000 `unknown` in 3 s (94929 quantifier instantiations). Earlier "the declaration alone passes"
    diagnostics were void: `--admit_except` admitted `initial_schedule_prefix_index` itself, and
    `--admit_smt_queries false` was missing.
  - **Why.** The region of line 860 ran under `--split_queries always`. Variant v5 (the wildcard
    contradiction as a lemma of its own, splitting kept) stalled in that lemma's body; variant v4 (only
    `always` -> `no`) verified the module in 356 s (201 queries, none failed). `Spec.SHA256` has the same
    lemma structure under `--fuel 0 --ifuel 1` without splitting and passes. So the split encoding of that
    query (goal `(or label_1 goal)`) is what z3-4.13.3 does not settle; the context size is not the cause.
  - **Fix.** `Spec.SHA512.fst` line 860: `#push-options "--fuel 0 --ifuel 1 --split_queries no"` plus the
    comment (the only file changed for B2; sha256
    `331accb76fd385daa07f5e85621a60b6c256a97cbe7e25da87e891bb81e357bb`, 1191 lines). No statement changed,
    no admit/assume, no gate flag or bound changed; the file is not in `csrc/extracted/MANIFEST.txt`.
  - **Gate.** `scripts/dev/fgate-many.sh Spec.SHA512`: `FG build rc=0 warnings=0`,
    `FG Spec.SHA512 rc=0 secs=373 ok=201 failed=0 [PASS]` (`build/test-tmp/goose/b2/fgate-sha512/`).
    The 7 KAT modules (`build/test-tmp/goose/b2/fgate-kat/`): PASS Spec.SHA512KAT (35 s), Spec.HMACKAT
    (44 s), Spec.HKDFKAT (50 s), Spec.Poly1305KAT (17 s); FAIL Spec.SHA256KAT (Error 19 at (113,21-113,33):
    subtyping `seq UInt8.t` <: `msg:seq UInt8.t{Seq.length msg < Prims.pow2 61}`, unknown, rlimit 300),
    Spec.Ed25519KAT (Error 19 at (184,2-184,75): assertion failed, unknown, rlimit 600000), Spec.ChaCha20KAT
    (Error 19 at (41,36-41,39): subtyping of a 32-element list literal to
    `key:seq UInt8.t{Seq.length key = key_size}`). Outside B2's edit scope (`Spec.SHA512*.fst` only): open.
  - **Complete `./uv verify`** (00:55-02:55 UTC, `build/test-tmp/goose/b2/verify/vm-exec.log`): the wrapper's
    120-minute VM bound ended it ("context deadline exceeded") in module 36 of 56 (Spec.VRF, post-MVP,
    35 min in). 35 modules reported: 29 PASS, 5 FAIL, 1 TIMEOUT; 20 not run (WireFormat, X25519, X3DH, the
    ten `Impl.*`, Keccak x3, MLKEM768). **Spec.SHA512 [PASS] (30/56), Spec.SHA512KAT [PASS] (31/56).**
    Findings outside B2:
    - `[TIMEOUT] Spec.Ed25519` at 3600 s. It passed the gate alone in 266 s on 2026-12-16 (421 queries, 212 s
      of query time). Today in the lane B VM (8192 MB, 2 cores) it also did not finish alone
      (`fgate-many.sh Spec.Ed25519`, the guest ended by `./uv exec`'s 30-minute default while the module
      ran; `build/test-tmp/goose/b2/post-verify/ed25519-alone-cut/`; set `UMBRAVOX_EXEC_TIMEOUT_MIN` for
      longer runs). A scratch copy with `--split_queries no` in all five of its regions reached line 730 of
      3938 in 1200 s with 50 queries totalling 9.4 s (`post-verify/run2/`): the time is F*'s own, not Z3
      search, and not the split option. The shared cache is not the cause either: a seq-exposing KAT run
      writes nothing to `--cache_dir` (0 entries), and Spec.Poly1305 takes 1.9 s with or without that
      directory (`post-verify/run2/cache-poison/`). The one known difference from 2026-12-16 is the VM size
      (the main checkout's guest: 11264 MB, 3 cores). Open.
    - FAIL Spec.MessageFormat (Error 72 at (178,2-178,16): `Identifier not found: be16_roundtrip`, 13 s) and
      FAIL Spec.SHA256.Refinement (Error 19 at (150,66-150,80): subtyping; 7 queries ok, 1 failed, 12 s)
      (`post-verify/run2/fgate-many/`). Neither is in the TODO's F* findings. Open.
  - Not run for B2 (no Haskell, build or tools change): `devbuild.sh`, suites, host Go tests.
- 2026-12-18 22:56 UTC, **B1 UVS-BUILD-01: dist/ reproducibility check and `./uv release secure-mvp`
  consuming dist/ (done, measured).**
  - New `./uv dist reproducible` (`tools/pkg/dist/repro.go`, `guest.go`;
    `tools/cmd/umbravox-vm/cmd_dist.go`): verifies `dist/` against the checkout (as `./uv check dist`),
    then boots the dev VM once and builds the same tree a second time in a FRESH build directory
    (`dist-newstyle/mvp-profile-repro-<token>`: an existing one is refused; 2.5 GB must be free on the
    cache disk), with the same strict step and the same `scripts/dist-package-linux.sh`; the directory
    is removed again whatever the outcome. The host requires the second build's log to show the
    library and both executables built and modules compiled (never "Up to date"), validates the stage
    like a build's, and compares path, size, sha256, version line and toolchain of every package
    with `dist/`. Verdict `REPRODUCIBLE` / `NOT-REPRODUCIBLE` (exit 0 only for REPRODUCIBLE) is written
    to `build/dist-reproducibility/<manifest sha256>.json`, bound to the exact `BUILD-MANIFEST.json`
    digest, with the second build's packages and log kept beside it.
  - **Measured** (lane B dev VM, 2 cores, 8192 MB, alone), final evidence on the final code, tree
    `383286cd` dirty digest `c95a6bdd4a004fb0bfde1cb2b9ea38ae24215e83d48973df5374e357bc273a3d`
    (23:00-23:12 UTC): `./uv build` (0 errors, 0 warnings) →
    `dist/linux-x86_64/umbravox-v0.7.0-linux-x86_64-strict.tar.gz`
    sha256 `feec8077301e14f632fd8202fe45a066e351c3be92ef6dd67617b71c8ffbb54d` (7,313,996 bytes),
    `BUILD-MANIFEST.json` sha256 `b33e1445c67257aa4ae8aaae0a8f66ed0f5ffe4d6c7262e7fa773f0c54e88766`
    (run `0ce818aa0f8efaae2f744310b4ce49cd`);
    `./uv dist reproducible` (rc 0): 413 modules compiled in the fresh directory (0 warnings, no
    "Up to date" line), every smoke check PASS on the extracted second archive, **the same sha256
    `feec8077…`, REPRODUCIBLE**, record `build/dist-reproducibility/b33e1445….json` (second build
    run `f60a30832f252d25c28a6bdbf81a39c5`; its packages and `cabal-build-repro.log` kept beside it);
    `./uv release secure-mvp` (rc 1): `dist/ b33e1445…` consumed, candidate listed, BLOCKED with the
    six open gates. Evidence: `build/test-tmp/goose/b1/final/` (local, not committed).
    Earlier the same day, on the preceding tree: one more run of the check (413 modules, equal
    digest, record `b5c371ed…`) and a first run with the same digest that ended in a host-side
    defect (the kept copy's directory was not created), fixed and covered by `TestKeepSecondBuild`.
    The package digest was `feec8077…` in every first build.
  - `./uv release secure-mvp` (`cmd_release.go`) now consumes `dist/`: it refuses a missing or stale
    `dist/`, a missing or foreign reproducibility record and a NOT-REPRODUCIBLE one; with both it
    prints the candidate (manifest digest, commit, dirty flag, package digests) and the open gates,
    and exits 1 (`BLOCKED`). Measured: rc=1 with `dist/ b5c371ed…` consumed and listed
    (`build/test-tmp/goose/release.log`). It never signs, tags, releases or publishes; `dist/` stays
    `UNSIGNED-DEVELOPMENT-NOT-PRODUCTION`.
  - Limits, stated in every record: the second build runs in the same VM image and dependency store
    as the first; the independent-machine build (UAT-32), the installed AT/UAT runs on the exact
    bytes, the full test/check/verify gates on the exact tree, the independent review and the
    owner's authorization (T08) remain open (owner items).
  - Host Go tests of `tools/pkg/dist`: registry, archive, stage, manifest, finalize/verify, the
    reproducibility record (positive control, fault controls: one run token, missing package,
    REPRODUCIBLE with an unequal target, foreign record), `CleanBuildLog` (cold log accepted; "Up to
    date", missing components, nothing compiled refused), the second-build guest step (clean run;
    existing directory, failing cabal, full cache disk refused; directory always removed), the
    strict step (pass, warning fails, error keeps the status). `go test ./pkg/...` passed.
  - Docs: `doc/BUILD-PATHS.md` (both commands), `doc/RELEASES.md` (candidate gate, reproducibility
    lane status), `AGENTS.md` (quick reference), `scripts/release-reproducibility-check.sh` (points
    at the new command; the independent build stays BLOCKED).
  - Also: `scripts/agent-pipeline/vmwait.sh` anchored its `pgrep -f` pattern to the command name
    (`^goose run …`): unanchored, it matched the wrapper shells that had launched the main
    checkout's S08 run and outlived it, so the wait never returned (that run had crashed at 22:03
    with a provider "Stream decode error"; its two `bash -c` wrappers stayed). `lib.sh:waitfor` has
    the same pattern.
  - Tree state: lane B's tree was dirty (uncommitted) during these runs; the manifests record the
    dirty digest. Nothing was committed (the brief forbids it).

## Next (lane B, in order)

1. B1 and B2 are done (`build/test-tmp/goose/DONE.md`); no package is open. Nothing was committed (the brief
   forbids it): the lead reviews and commits the worktree's changes (`git status` in the worktree).
2. For the survey / the lead (outside B2's edit scope), from the complete `./uv verify` of 2026-12-19:
   Spec.Ed25519 (TIMEOUT in the gate in the lane B VM, F*-side time), the red modules Spec.SHA256KAT,
   Spec.Ed25519KAT, Spec.ChaCha20KAT, Spec.MessageFormat, Spec.SHA256.Refinement; Spec.VRF (never finished);
   and the complete `./uv verify`, which cannot finish inside the wrapper's 120-minute VM bound with a cold
   cache (Impl.AES256GCM.GCM alone is about an hour cold).
3. After the lanes end (not lane B's while lane A runs): MVP-09 test network.

## Lines for the shared docs (to fold in)

- HANDOFF.md section 2 (State): "2026-12-19, lane B — F* SHA512 stall found and repaired: with `--log_queries`
  the query Z3 never answered was the wildcard case of `initial_schedule_prefix_index` under
  `--split_queries always`; the region runs with `--split_queries no` (no statement or assumption changed).
  Gate: PASS alone (373 s, 201 queries) and in the complete run; Spec.SHA512KAT PASS. Complete `./uv verify`
  (first with the KAT modules in the gate): cut by the 120-minute VM bound at module 36 of 56 — 29 PASS,
  5 FAIL (SHA256KAT, Ed25519KAT, ChaCha20KAT, MessageFormat: `be16_roundtrip` not found, SHA256.Refinement),
  1 TIMEOUT (Spec.Ed25519, which passed alone in 266 s on 2026-12-16; F*-side time in the lane B VM), 20 not
  run. Open: see lane B's Next."
- HANDOFF.md section 3: remove items 0-1 (the Spec.SHA512 TIMEOUT and its diagnostic) from "Immediately
  next"; add the Spec.Ed25519 gate TIMEOUT, Spec.MessageFormat, Spec.SHA256.Refinement, Spec.VRF and "the
  complete `./uv verify` cannot finish inside its 120-minute VM bound" to the F* gate findings.
- TODO.txt ("F* gate findings"): "[x] Spec.SHA512 TIMEOUT: cause found with `--log_queries` (the wildcard case
  of `initial_schedule_prefix_index` under `--split_queries always`; the note 'query 1 of
  schedule_low_words_spec' was off by one declaration); fixed 2026-12-19 by `--split_queries no` in that
  region; gate PASS 373 s, 201 queries. [ ] Spec.Ed25519 TIMEOUT at 3600 s in the gate (2026-12-19, lane B
  VM; 266 s alone on 2026-12-16; F*-side time, not Z3 search, not `--split_queries`). [ ] Spec.MessageFormat
  (Error 72, `be16_roundtrip` not found), Spec.SHA256.Refinement (Error 19 at line 150). [ ] Spec.VRF never
  finished. [ ] complete `./uv verify` within its VM bound. The KATs SHA256/Ed25519/ChaCha20 stay open."
- CHANGELOG.txt (UNRELEASED): "F*: Spec.SHA512 verifies in the gate again (the 3600 s stall was the wildcard
  case of `initial_schedule_prefix_index` under `--split_queries always`; that region runs without query
  splitting; no statement or assumption changed)."
- MVP-IMPLEMENTATION-STATUS.md ("Implemented in this candidate"): "Spec.SHA512 passes the F* gate alone (373 s,
  201 queries, none failed) and in the complete `./uv verify` run. The complete run is not green and did not
  finish inside its 120-minute VM bound: 29 PASS, 5 FAIL, 1 TIMEOUT of 35 reported modules (2026-12-19)."
- HANDOFF.md section 2 (State): "2026-12-18, lane B — UVS-BUILD-01 (c) done: `./uv dist
  reproducible` builds the same tree a second time in a fresh build directory in the dev VM and
  compares every `dist/` package digest (record bound to the manifest digest); measured REPRODUCIBLE
  for `umbravox-v0.7.0-linux-x86_64-strict.tar.gz` sha256 `feec8077…` (413 modules compiled again).
  `./uv release secure-mvp` consumes `dist/` and its record and refuses without them; it stays
  BLOCKED (exit 1) with the open gates listed: independent-machine build, installed AT/UAT on the
  exact bytes, full gates on the exact tree, independent review, owner authorization (T08)."
- HANDOFF.md section 3: remove "(c) UVS-BUILD-01 reproducibility check of `dist/` (two builds, equal
  digests) and `./uv release secure-mvp` consuming `dist/`" from "Immediately next"; under "Release
  packaging" note that `./uv release secure-mvp` now consumes `dist/` and is BLOCKED by its open gates.
- CHANGELOG.txt (UNRELEASED): "`./uv dist reproducible`: reproducibility check of `dist/` (second,
  clean build in a fresh directory, digest comparison, record per manifest digest);
  `./uv release secure-mvp` consumes `dist/` and the record (fail-closed, BLOCKED while the
  independent build, installed runs, full gates, review and owner authorization are open);
  `vmwait.sh` waits on the real `goose run` process only."
- TODO.txt (UVS-BUILD-01): "[x] reproducibility check of dist/ (dev VM, measured REPRODUCIBLE
  2026-12-18); [x] `./uv release secure-mvp` consumes dist/; [ ] independent-machine build (UAT-32,
  owner/reviewer); [ ] installed AT/UAT on the exact dist/ bytes."
- MVP-IMPLEMENTATION-STATUS.md ("Implemented in this candidate"): `./uv dist reproducible`,
  `./uv release secure-mvp` consuming `dist/`.
