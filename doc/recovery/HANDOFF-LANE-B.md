# Handoff, lane B (parallel worktree `build/worktrees/lane-b`, branch `lane-b`)

Lane B of the agent pipeline (`doc/recovery/AGENT-PIPELINE.md`). Lane B does not edit the shared docs
(`HANDOFF.md`, `CHANGELOG.txt`, `TODO.txt`, the status register, the threat model, `QUICKSTART.md`);
every lane B commit updates this file instead, and its entries are folded into the shared docs when the
lanes end.

## State

- 2026-12-19 06:16–07:15 UTC, **B4 PIE and full RELRO (review R11, owner decision REV-D4): done — both package
  executables are full RELRO (GNU_RELRO and BIND_NOW) with a non-executable stack, measured three ways (guest
  `readelf` before archiving, guest `readelf` on the extracted package, host read of the archive's ELF), recorded
  in `HARDENING.txt`, `stage.json` and `BUILD-MANIFEST.json`, and refused when absent or contradicted. PIE is
  not linkable with the pinned GHC for these statically linked executables: the documented exception, with the
  evidence in `doc/RELEASES.md` "Package hardening". `UmbraVox.cabal` was edited (the brief allows it for B4):
  link flags only. Nothing committed (the brief forbids it).**
  - **Finding (three VM probes, `build/test-tmp/goose/b4/probe{,2,3}.sh`, logs `probe*-vm-exec.log`).** The dev VM's
    toolchain: GHC 9.14.1 (`ghc-9.14.1-with-packages`), gcc wrapper 15.2.0 (links PIE by default; no
    `NIX_HARDENING_ENABLE`), binutils 2.46 (GHC links with `-fuse-ld=gold`), glibc 2.42-61. The driver knows
    `-pie`, `-no-pie`, `-fPIC`, `-fPIE`; its default link passes `-no-pie` and compiles `-fno-PIC`; with `-fPIC`
    the native-code object is position-independent (only `PC32`/`PLT32`/`64` relocations; without it 19
    `R_X86_64_32S`). The PIE link fails on GHC's shipped static libraries, which the two executables link (no
    `libHS*` entry in their `NEEDED` lists): `objdump -r` over the whole archives counts `R_X86_64_32`/`32S`
    relocations — `libHSghc-internal-9.1401.0-7f87.a` 114,430, `libHSbase-4.22.0.0-9f07.a` 17,407,
    `libHSunix-2.8.8.0-fc96.a` 5,844, `libHSrts-1.0.3.a` 2,499, `libHStemplate-haskell-2.24.0.0-e5a3.a` 1,579,
    `libHSinteger-gmp-1.1-e91c.a` 153. `ld.gold`: "requires unsupported dynamic reloc 11; recompile with -fPIC"
    (11 is `R_X86_64_32S`); `ld.bfd` (`-optl-fuse-ld=bfd`): "relocation R_X86_64_32S against
    `.data.the_ghc_hs_iface' can not be used when making a PIE object; recompile with -fPIE"
    (`libHSghc-internal-…a(RtsIface.o)`), then 406 further errors, the first in `libHSrts-1.0.3.a`. A statically
    linked PIE needs a toolchain whose static libraries are PIC, i.e. a change of the pinned dev VM image. The
    dynamic way works: `ghc -dynamic -fPIC -pie` links a PIE against GHC's 98 shipped `.so` and the store's
    `libHSnetwork-3.2.8.0-…-ghc9.14.1.so` (30 `NEEDED`, ran); UmbraVox's only dependency outside GHC's boot
    libraries is `network`. Not adopted in B4: it changes the package's linking model (the library compiled twice,
    about 30 more bundled Haskell `.so`, ISA scan of new objects, B5 licences). Recorded as the route to lift the
    exception; an owner/lead decision.
  - **Link flags (`UmbraVox.cabal`).** Common stanza `hardened-link` (`ghc-options: -optl-Wl,-z,relro
    -optl-Wl,-z,now`), imported by `executable umbravox` and `executable umbravox-headless`. `-optl` flags reach
    the link step only: no object changes, `vm-init`'s cc-options sync is not involved, `./uv check isa-baseline`
    is unchanged (OK, 505 objects, 10 executables). Before: `EXEC`, partial RELRO (GNU_RELRO without BIND_NOW);
    now: `FLAGS BIND_NOW` and `FLAGS_1 NOW`, GNU_RELRO covering `.got`/`.got.plt` (umbravox `0x98fc70+0x1390` →
    `0x991000` with `.got` `0x990768` and `.got.plt` `0x990780+0x880`; headless `0x7dfe10+0x11f0` → `0x7e1000`
    with `.got.plt` `0x7e07c0+0x838`).
  - **Dist smoke (`scripts/dist-package-linux.sh`).** Judge `hardening FILE` (`readelf`: PIE when the type is
    "DYN (Position-Independent Executable"; RELRO full only with `GNU_RELRO` and `BIND_NOW`/`FLAGS* NOW`; NX when
    `GNU_STACK` carries no `E`); requirement `require_hardened` (full RELRO and NX stack, else FAIL; PIE
    recorded). Section 2b, before the archive: five gcc-built controls (`-no-pie`; `-z norelro -z now`;
    `-z relro -z now`; `-pie -z relro -z now`; `-z execstack`) with asserted verdicts and refusal controls, then
    both executables required; the package's `HARDENING.txt` is generated from
    `packaging/linux-x86_64/HARDENING.txt` with the measured lines. Section 6: measured again on the extracted
    executables, equal to the packaged state, and `HARDENING.txt` must state it. Section 7: `stage.json` gains
    `hardening`, keyed by member name (`libexec/<exe>`: `pie`, `relro`, `nx`). 14 smoke checks (was 11). The two
    `{ … } > file` groups became the functions `bundled_libraries()` and `stage_record()`: the complexity gate's
    awk reads a group closer as the end of the last function defined and reported `require_hardened() (125 lines)`.
  - **Host (`tools/pkg/dist`).** `InspectArchive` returns the hardening read from the ELF of each executable
    member: `PT_GNU_RELRO`, `BIND_NOW` from the `PT_DYNAMIC` array (`DT_BIND_NOW`, `DT_FLAGS & DF_BIND_NOW`,
    `DT_FLAGS_1 & DF_1_NOW`; not a section header, which a stripped file need not keep), `PT_GNU_STACK` without
    `PF_X`, PIE = `ET_DYN` with `PT_INTERP` (an `ET_DYN` without an interpreter is refused). `CheckArchive`
    requires full RELRO and NX of both; `ValidateHardening` refuses a stage record or a manifest record that lacks
    or contradicts the measurement; `ValidateStage` and `Verify` (hence `./uv check dist` and `./uv release
    secure-mvp`) call it; `BUILD-MANIFEST.json` carries `hardening` per target; the reproducibility comparison
    includes it (`sameHardening`). Tests: a synthetic ELF per state (`hardenedELF`, `sharedObject`),
    `CheckArchive` fault controls (no program headers, no RELRO, partial RELRO, executable stack, shared object,
    the headless executable without RELRO), `TestInspectArchive` (PIE accepted and recorded; a record refused
    when nil, empty, claiming PIE, claiming partial RELRO, claiming no NX, lacking one executable, naming a
    foreign member), stage and manifest fault cases, `CompareArtifacts` unequal on a hardening difference.
    `go test ./pkg/...` passes (`b4/go-test-final.log`); `gofmt -l` and `go vet` clean.
  - **Ran (lane B VM, 2 cores, 8192 MB, after `vmwait.sh`).** Run 1 (06:40–06:46 UTC, `b4/inner-build.sh`,
    `build.log`, `build-vm-exec.log`, `devbuild.log`, `cabal-build-strict.log`): `devbuild.sh` rc 0 (no error or
    warning line); the strict step `cabal build all --enable-tests --builddir=dist-newstyle/mvp-profile
    --constraint='UmbraVox +mvp-profile'` rc 0, 0 errors, 0 warnings (the executables relinked, "Library
    changed"); packaging alone PKG rc 0, 14/14 `dist: PASS`; `readelf` of the built strict executables before
    strip: full RELRO. Run 2 (06:49–06:50, `b4/inner-pkg2.sh`, `pkg2.log`): after the stage.json key fix 14/14,
    and the standard-profile executables (`dist-newstyle/build`) are full RELRO too. Run 3 (07:03–07:04,
    `b4/inner-pkg3.sh`, `pkg3.log`): the refactored script, `bash -n` OK, 14/14, PKG rc 0. All three staged
    `umbravox-v0.7.0-linux-x86_64-strict.tar.gz` with sha256
    `ecb4eee5f8e0549d4858ce12a0b72df8ce263d87fad2299268c0a4af1a1553d8` (7,361,591 bytes; the pre-B4 archive was
    `3d189df8…`, 7,327,098 bytes); the package's `HARDENING.txt` states `PIE: no RELRO: full NX stack: yes` for
    both executables; `BUNDLED-LIBRARIES.txt` 22 lines as before. Host copy of run 3's stage: `b4/stage-host3/`.
  - **Host validation (temporary Go tests, deleted after the run; `ValidateStage` → `Finalize` → `Verify`).** On
    run 3's stage (`b4/host-validate-run3.log`): accepted, 14 smoke checks, hardening `{libexec/umbravox: pie=false
    relro=full nx=true, libexec/umbravox-headless: the same}`, `BUILD-MANIFEST.json` carrying it; the same manifest
    with `pie=true` refused ("the hardening record's entry for libexec/umbravox … differs from the archive's
    ELF"). The worktree's pre-B4 `dist/` archive refused (`b4/host-refuse-pre-b4.log`): "entry …/libexec/umbravox:
    partial RELRO, want full (GNU_RELRO segment and BIND_NOW; owner decision REV-D4)". Host scratch harness of the
    judge on gcc-built controls and on the old package (`b4/scratch/`, not a gate): `-no-pie` → partial; `-z
    norelro` → none; `-z now` → full; `-pie -z now` → PIE, full; `-z execstack` → NX no; the three bad ones
    refused; the old package `pie=no relro=partial nx=yes` refused.
  - **Gates.** `./uv check isa-baseline`: OK (505 objects, 10 executables), rc 0 (`b4/check-isa.log`; 18 leftover
    objects of removed sources and 1 delisted source in `dist-newstyle/build`, not linked, as before). `./uv check
    complexity` on the final tree: passed, rc 0 (`b4/check-complexity2.log`; its shell warning names the same three
    long functions in other scripts, none of B4; the only "Warning" lines of the VM log are cabal's offline
    "No remote package servers"). `./uv check dist` on the worktree's `dist/`: rc 1, "stale: built with target
    registry `b0b6aa87…`, current registry is `51fe7f56…`" (fail-closed as designed; `b4/check-dist-stale.log`).
    Not run (no Haskell source, suite or shard change; the brief limits the full gates): full `./uv build`,
    `./uv test`, `./uv test secure-mvp-strict`, `./uv check` as a whole.
  - **Docs.** `doc/RELEASES.md` "Package hardening (owner decision REV-D4, review R11)": what is enforced, the
    exception and its evidence, the dynamic-way route and its cost, the residual (the launcher's interpreter; ASLR
    of the two executables open). `doc/BUILD-PATHS.md`: the dist tree with `HARDENING.txt`, the hardening read
    before archiving, the host validation, the manifest and the reproducibility record.
    `packaging/linux-x86_64/INSTALL.txt` one sentence; `packaging/linux-x86_64/HARDENING.txt` (new template);
    `packaging/targets.json` (smoke string; revision `2026-12-19.1`, registry sha256 `51fe7f56…`).
  - **Owner items.** (1) Review the PIE exception with the release (REV-D4) on the recorded evidence. (2) Decide
    whether to take the dynamic way (PIE) with its recorded cost, a toolchain with PIC static libraries, or keep
    the exception. (3) The compiled launcher (B3) stays the residual of the interpreter's own start. (4) The lead's
    full `./uv build` regenerates `dist/` and its reproducibility record.
- 2026-12-19 05:40–06:05 UTC, **B3 review fix (one blocking finding, two not blocking): done — the dist smoke's
  "libraries resolve inside the package" check is fail-closed again and controlled; the `LD_*` leak check covers
  the moved package; the R10 control asserts the `LD_LIBRARY_PATH` its pass line names; `INSTALL.txt` states the
  interpreter residual. Nothing committed (the brief forbids it).**
  - **Blocking finding 1 (`scripts/dist-package-linux.sh`).** The space-safe parser of the bundled loader's
    `--list` output (`sed -n 's/^[^=]*=> \(.*\) (0x[0-9a-f]*)$/\1/p'`) emitted only lines ending in ` (0x…)`;
    `name => not found` — a library the bundled loader cannot find — was dropped silently and the check passed
    with "libraries resolve inside the package only" (the old `awk '{print $3}'` yielded `not` and failed).
    Reproduced on the host with a synthetic listing: the old pipeline gave `[]`. Fix: a judge
    `unresolved LISTING ROOT` refuses every `=>` line that does not end in ` (0x…)` before it judges the paths;
    a control on synthetic listings proves that it refuses `=> not found` and a library outside the package and
    accepts one under `lib/` (new `dist: PASS control: the library check refuses a '=> not found' line and a
    library outside the package`; 11 smoke checks now, was 10).
  - **Finding 2 (leak check vacuous for the moved package).** The `LD_*` leak check grepped the launcher's stderr
    for `$P/`; through `$L/to-moved` the package lives under `$R`, so it could not fire there. It greps `$WORK/`
    now: both trees lie under it, and the interpreter's own start-up lines name the system's store, never `$WORK`.
  - **Finding 3 (pass line without assertion; docs).** The R10 control's pass line named `LD_LIBRARY_PATH`, which
    the control did not assert. A first attempt (`grep -q ldpath` on the control's stderr) FAILED in the VM
    (run 1, `dist: FAIL control: LD_LIBRARY_PATH not honoured by the direct run`): the control passes
    `--library-path`, which overrides `LD_LIBRARY_PATH` (ld.so(8)), so the variable is not visible in that run.
    Now a second direct run without `--library-path`, `LD_LIBRARY_PATH="$P/lib"`, must list every library under
    `lib/` (the judge refuses a listing that does not: found in the system, or `not found`). `INSTALL.txt` states
    the interpreter residual in one sentence (the package report's line claiming it was documented there was
    wrong before); "(the bundled loader printed nothing)" in the B3 entry corrected; the B3 entry's clock
    corrected (it read 05:35, written at 05:31).
  - **Ran (lane B VM, 2 cores, 8192 MB, after `vmwait.sh`).** The packaging and smoke alone
    (`./uv exec -- bash -c "... bash scripts/dist-package-linux.sh f1f1… 1797655550 v0.7.0
    dist-newstyle/mvp-profile /tmp/b3fix-stage ..."`, `build/test-tmp/goose/fix/inner.sh`) three times:
    run 1 (`fix/pkg-alone-run1.log`) failed on my own too-strict `ldpath` grep (finding 3), PKG rc=1, the seven
    checks before it PASS; run 2 (`fix/pkg-alone-run2.log`) and run 3 on the final script (`fix/pkg-alone.log`;
    script sha256 `37654421…`) PKG rc=0, in-VM status 0, 11/11 `dist: PASS`, staged archive sha256
    `55019fedef95c55990b9ba67258c48f1fc8812c6848e496fd5e243ac05469f0b` in both (only the script comment differs
    between them), its `INSTALL.txt` carrying the new sentence. Host probe of the judge on synthetic listings
    (`fix/probe-judge.sh`, `fix/probe-judge.log`): `not found` rejected, outside rejected (also a sibling
    directory with the package root as prefix), inside under a path with spaces accepted, vDSO-only accepted,
    mixed rejected. `./uv check complexity`: passed (420 Haskell files, max 8; the same three long functions in
    other scripts warned; 0 error and warning lines in `build/vm-output/vm-exec.log`;
    `fix/check-complexity.log`).
  - Not run (no Haskell, Go, cabal or shard change; the brief limits the full gates): `devbuild.sh`, suites,
    `./uv build`, `./uv test`, `./uv check` as a whole. The worktree's `dist/` (archive `3d189df8…`) is stale
    against the tree after this fix; the lead's full `./uv build` regenerates it.
- 2026-12-19 05:31 UTC, **B3 Launcher (owner decision REV-D4; review R09, R10): done — the package launchers find
  the package through their real location, symbolic links followed, and remove every `LD_*` variable before the
  bundled loader starts; the dist smoke tests it (measured).** (The entry first carried 05:35, written ahead of
  the clock; corrected to the file's write time, 05:31.)
  - **Launcher.** New reviewed template `packaging/linux-x86_64/launcher.sh` (`scripts/dist-package-linux.sh`
    fills `@VERSION@`, `@TARGET@`, `@EXE@`; the heredoc in the script is gone). POSIX sh plus `readlink`, the only
    external command, started after the clearing. In order: (1) every `LD_*` variable is unset (`for entry in
    $(set)` with globbing off; pattern `LD_=*|LD_<identifier>=*`), so nothing the launcher starts gets one, the
    bundled loader included; (2) the launcher's own symlink chain is followed with `readlink` (at most 40 hops,
    absolute and relative targets); (3) the package root is the physical parent of the launcher's directory,
    `cd -P` + `pwd -P`: dash, bash and busybox sh strip a `..` after a symbolic link to a directory *lexically*
    (`cd link/..` leaves the package), which the old launcher shared — a linked `bin/` directory gave exit 127
    besides the linked launcher of R09; (4) the exec is unchanged (`--inhibit-cache --library-path "$here/lib"
    --argv0 "$0" libexec/<exe>`), the rest of the environment passed on. `dirname` is a parameter expansion now,
    so no external command's output is captured before the clearing.
  - **Found by the tests while writing them.** With `LD_SHOW_AUXV=1` in the environment the external `dirname`
    printed the auxv block into the captured `$(dirname …)` and the launcher broke ("File name too long"); the
    order above and the builtin fix it. `umbravox-headless` has no `--version` (it refuses unknown options with
    its usage line and exit 64): the headless launcher is probed that way.
  - **Residual, written into the template and `packaging/linux-x86_64/INSTALL.txt`.** The launcher is a
    `#!/bin/sh` script, so the system's loader starts its interpreter with the user's environment before the
    script runs: `LD_TRACE_LOADED_OBJECTS=1` stops every script on the system, and `LD_DEBUG`, `LD_SHOW_AUXV`,
    `LD_PRELOAD` print their lines for the interpreter's own start-up. The launcher controls what the bundled
    loader and UmbraVOX receive, nothing before. A compiled launcher would close it (owner decision; not in
    REV-D4).
  - **Dist smoke** (`scripts/dist-package-linux.sh` section 6, now extracting under `ex tract/`): the existing
    "libraries resolve inside the package" check split the loader's `--list` lines on whitespace (`awk '{print
    $3}'`) and failed under the space; it parses `=> path (address)` now. New: R09 — both launchers through an
    absolute link, a relative link, a chain of two, a link to `bin/` itself, a moved copy of the package under
    `relo cated/moved pkg`, a link into it, and a relative path from inside the package. R10 — a control in which
    the bundled loader run directly honours `LD_PRELOAD`, `LD_DEBUG`, `LD_TRACE_LOADED_OBJECTS` and
    `LD_LIBRARY_PATH` (preload warning, `find library=` lines, `=>` listing), so the launcher checks cannot pass
    vacuously; through the launchers with `LD_PRELOAD, LD_LIBRARY_PATH, LD_AUDIT, LD_DEBUG, LD_BIND_NOW,
    LD_VERBOSE, LD_WARN, LD_, LD_MULTI` set the version line is intact and no stderr line names the package
    (the bundled loader printed no debug line; the interpreter's own start-up lines, which name the system's
    store, are not judged); and the shipped launcher file in a test package whose loader is a
    script that reports its arguments, every `LD_*` it sees and the environment it keeps: fixed options, program
    and arguments exact, `UMBRAVOX_KEEP=yes HOME=…` passed on, no `LD_*` at all — under the full set including
    `LD_SHOW_AUXV`, `LD_DEBUG_OUTPUT`, `LD_PROFILE*`, `LD_ORIGIN_PATH`, `LD_POINTER_GUARD`. stage.json and
    BUILD-MANIFEST.json list the checks.
  - **Host.** `tools/pkg/dist/archive.go`: `CheckArchive` also requires every `bin/` member to be an executable
    `#!/bin/sh` script (fault controls in `dist_test.go`: not executable, not sh, empty, an extra non-script
    under bin/). `go test ./pkg/...` passes.
  - **Host scratch harness** (shell only, `build/test-tmp/goose/b3/scratch/t/`, not a gate): the new launcher
    under dash, bash and busybox sh, five invocation forms each (direct, absolute link, chain, relative link,
    linked `bin/` directory) — all reach the fake loader with no `LD_*` and `UMBRAVOX_KEEP=yes`. The old launcher
    from `dist/`: direct, it hands `LD_DEBUG, LD_LIBRARY_PATH, LD_PRELOAD` on; all four link forms exit 127.
    R09 and R10 reproduced, then fixed.
  - **`./uv build`** (lane B VM, 05:16–05:26 UTC): 0 errors and 0 warnings in `cabal-build.log` and
    `cabal-build-strict.log`; every smoke check PASS in the VM (`build/test-tmp/goose/b3/build2.log`,
    `build/vm-output/vm-exec.log`); `dist/linux-x86_64/umbravox-v0.7.0-linux-x86_64-strict.tar.gz` sha256
    `3d189df82aac7253c4eaacff40a63fd9f0a7450c53bdebdb478a209509b19d21` (7,327,098 bytes), run
    `52132fbfd8b11ae51c84c95ff770d0dd`, commit `94684a59` dirty digest `3be0279a…`; `./uv check dist` rc 0.
    UNSIGNED-DEVELOPMENT-NOT-PRODUCTION. `./uv check complexity`: passed (420 Haskell files, max 8; gocyclo
    over tools/: nothing over 8; its shell warning names three long functions in other scripts, none of B3).
  - **For the lead.** The first `./uv build` of this run was killed by the goose tool's 300-second bound
    mid-compile and left zero-byte `TUI/IdentityPayload.{o,dyn_o}` beside valid `.hi` files in
    `dist-newstyle/mvp-profile` on the lane B cache disk; the next build's strict step failed in `ld.gold`
    ("file is empty"). The four files were removed in the VM and the build re-run (green above). Nothing else
    was touched. The lane B cache disk is otherwise as B1 left it.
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

1. B1, B2, B3 and B4 are done, and the review fix of B3 (2026-12-19 05:40–06:05, above) is in the worktree
   too; the next package is B5 (package provenance, R08/R12). Nothing was committed (the brief forbids it): the
   lead reviews and commits the worktree's changes (`git status` in the worktree; B4 edited `UmbraVox.cabal`,
   link flags only). The lead's full `./uv build` regenerates the worktree's `dist/` (stale: registry revision
   `2026-12-19.1`; the smoke has 14 checks now) and its reproducibility record.
2. For the owner / the lead (from B4): the PIE exception is documented with its evidence (`doc/RELEASES.md`
   "Package hardening"); the decision whether to take GHC's dynamic way (the library compiled twice, about 30 more
   bundled Haskell `.so`, ISA scan and licence list to extend), a toolchain with PIC static libraries, or keep the
   exception at the release review (REV-D4) is theirs. The compiled launcher (B3 residual) stays an owner question.
3. For the survey / the lead (outside B2's edit scope), from the complete `./uv verify` of 2026-12-19:
   Spec.Ed25519 (TIMEOUT in the gate in the lane B VM, F*-side time), the red modules Spec.SHA256KAT,
   Spec.Ed25519KAT, Spec.ChaCha20KAT, Spec.MessageFormat, Spec.SHA256.Refinement; Spec.VRF (never finished);
   and the complete `./uv verify`, which cannot finish inside the wrapper's 120-minute VM bound with a cold
   cache (Impl.AES256GCM.GCM alone is about an hour cold).
4. After the lanes end (not lane B's while lane A runs): MVP-09 test network.

## Lines for the shared docs (to fold in)

- HANDOFF.md section 2 (State): "2026-12-19, lane B — package hardening (REV-D4, review R11): both package
  executables are full RELRO (BIND_NOW; linked in `UmbraVox.cabal` with `-z relro -z now`) with a
  non-executable stack; measured three ways (guest readelf before archiving, guest readelf on the extracted
  package, host read of the archive's ELF by tools/pkg/dist) with gcc-built controls, recorded in the package's
  HARDENING.txt, stage.json and BUILD-MANIFEST.json, and refused when absent or contradicted (`./uv check dist`,
  `./uv release secure-mvp`, the reproducibility comparison); the pre-change package is refused. PIE is not
  linkable with the pinned GHC 9.14.1 for the statically linked executables (its static libraries are
  position-dependent; ld.gold and ld.bfd refuse them): the documented exception with its evidence in
  doc/RELEASES.md 'Package hardening'; GHC's dynamic way is the route (owner/lead decision). 14 smoke checks."
- HANDOFF.md section 3: under "Release packaging" (B4 done): remove R11 from the open items; keep R08/R12 (B5);
  add the owner question "PIE: GHC's dynamic way (cost recorded in doc/RELEASES.md), a toolchain with PIC static
  libraries, or keep the documented exception at the release review (REV-D4)".
- CHANGELOG.txt (UNRELEASED): "Package hardening (REV-D4, review R11): the Linux package's two executables are
  linked with full RELRO (`-z relro -z now`, BIND_NOW) and have a non-executable stack. The dist smoke reads the
  state with readelf on gcc-built controls and on both executables, records it in the package's HARDENING.txt and
  in stage.json, and measures the extracted package again; the host reads it from the archive's ELF (program
  headers and PT_DYNAMIC) and refuses a package, a stage record or a manifest that lacks or contradicts it. PIE
  is not linked: a documented exception with its evidence (doc/RELEASES.md, 'Package hardening')."
- TODO.txt (REV-D4, R11): "[x] R11: full RELRO and non-executable stack of both package executables, measured
  three ways and refused when absent (2026-12-19, lane B). [ ] Owner: PIE — GHC's dynamic way (cost recorded in
  doc/RELEASES.md 'Package hardening'), a toolchain with PIC static libraries, or keep the documented exception
  at the release review."
- MVP-IMPLEMENTATION-STATUS.md ("Implemented in this candidate"): "The Linux package's executables are full RELRO
  (BIND_NOW) with a non-executable stack, measured in the dist smoke (gcc-built controls), recorded in
  HARDENING.txt, stage.json and BUILD-MANIFEST.json, and verified by the host from the archive's ELF; a package
  without them is refused. PIE: documented exception (the pinned GHC's static libraries are not
  position-independent)."
- MVP-00-THREAT-MODEL.md (row, hardening of the shipped executables, R11): "GOT/PLT overwrite and an executable
  stack in a shipped executable | full RELRO (BIND_NOW) and a non-executable stack linked in UmbraVox.cabal;
  measured in the dist smoke on gcc-built controls and both executables, read by the host from the archive's ELF,
  refused otherwise; recorded in HARDENING.txt, stage.json, BUILD-MANIFEST.json | dist smoke and host archive
  check, every build | Mitigated: GOT overwrite (full RELRO), stack execution (NX). Open: PIE/ASLR of the two
  executables — not linkable with the pinned GHC (static libraries not position-independent); documented
  exception reviewed with the release (owner decision REV-D4); the launcher's own interpreter start (compiled
  launcher: owner decision)."
- QUICKSTART.md (install): "The two executables are built with full RELRO and a non-executable stack; they are not
  position-independent (PIE), a documented exception — see HARDENING.txt in the package (owner decision REV-D4)."
- HANDOFF.md section 2 (State): "2026-12-19, lane B — package launchers (REV-D4, review R09/R10): the launchers
  find the package through their real location (symbolic links followed, a linked bin directory included) and
  remove every LD_* variable before the bundled loader starts; the dist smoke tests links, a moved package, paths
  with spaces and the environment, with a control showing the loader honours LD_* without the launcher.
  Residual: a #!/bin/sh launcher cannot control its interpreter's own start (LD_TRACE_LOADED_OBJECTS stops
  every script); a compiled launcher is an owner decision. Review fix of 2026-12-19: the dist smoke's
  "libraries resolve inside the package" check failed open for a `=> not found` line after it was made safe
  for paths with spaces; it is fail-closed again and a control on synthetic listings proves it (11 smoke
  checks)."
- HANDOFF.md section 3: under "Release packaging" (B3 done): remove R09/R10 from the open items; keep R11 (B4)
  and R08/R12 (B5); add the compiled-launcher residual as an owner question.
- CHANGELOG.txt (UNRELEASED): "Package launchers (REV-D4, review R09/R10): they resolve their real location
  through symbolic links (also a linked bin directory) and remove every LD_* variable (LD_PRELOAD,
  LD_LIBRARY_PATH, LD_AUDIT, LD_DEBUG, ...) before starting the bundled loader; the rest of the environment is
  passed on. The dist smoke checks links, a moved package, a path with spaces and the loader environment, with
  a control, and fails closed on a library the bundled loader cannot find; the archive check requires executable
  #!/bin/sh launchers; INSTALL.txt describes it, the interpreter residual included."
- TODO.txt (REV-D4): "[x] R09/R10 launcher: symlink resolution and LD_* clearing, dist smoke checks with a
  control (2026-12-19, lane B). [ ] Owner: a compiled (static) launcher to close the interpreter's own start
  (LD_TRACE_LOADED_OBJECTS stops every #!/bin/sh script; LD_DEBUG/LD_SHOW_AUXV print for the interpreter)."
- MVP-IMPLEMENTATION-STATUS.md ("Implemented in this candidate"): "Package launchers resolve symbolic links
  and clear every LD_* variable before the bundled loader starts (REV-D4); smoke-tested in the dist build:
  absolute, relative and chained links, a linked bin directory, a moved package under a path with spaces, and
  LD_PRELOAD/LD_LIBRARY_PATH/LD_AUDIT/LD_DEBUG have no effect (control without the launcher)."
- MVP-00-THREAT-MODEL.md (row, S2 family): "Loader environment (R10): LD_PRELOAD, LD_LIBRARY_PATH, LD_AUDIT or
  another LD_* variable in the user's environment reaching the bundled loader before UmbraVOX starts | the
  launcher removes every LD_* variable before exec; the dist smoke proves the bundled loader receives none
  (control without the launcher) | dist smoke (launcher checks, every build) | Mitigated for the bundled loader
  and the program; residual: the launcher's own interpreter is started by the system's loader with the user's
  environment (a compiled launcher would close it; owner decision); control of the user's environment remains
  a compromise of that account."
- QUICKSTART.md (install): "You may symlink bin/umbravox (or bin/umbravox-headless) into a directory on your
  PATH and move the extracted package; the launchers follow links and ignore LD_PRELOAD and other LD_* variables."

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
