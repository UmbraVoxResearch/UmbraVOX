#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Fault control of the gated build step (tools/pkg/buildgate/step.sh), in the
# dev VM: `./uv check warning-gate` runs it, or by hand
#   ./uv exec -- bash scripts/dev/warning-gate-control.sh [SHAPE...]
# A real GHC warning (an unused import) is injected into a real module of this
# VM's copy of the tree, app/codegen/Main.hs (the codegen executable's Main:
# small, and the module ./uv build compiles first; the shape lib uses a
# library module).  The copy is this run's
# own (the source disk is read-only and copied to tmpfs); the host checkout
# is never touched.  Every build shape ./uv uses must then fail on the gate
# and name the module; each shape gets its own injection, because a build
# prints only the modules it recompiled and a module one shape compiled is up
# to date for the next.  Each red shape is then run a second time on the
# unchanged tree and must be red again (the step drops warned modules from the
# cache).  With the module restored, the build must pass again
# and its log must hold no warning.
#   codegen    ./uv build's start: the gated build of codegen, then cabal run codegen
#   v0         observation only: does `cabal run -v0 codegen` show a warning it compiles?
#   dev        ./uv test <suite>, ./uv verify, ./uv check: the gated build of all
#   lib        the same build with the warning in a library module (UmbraVox.Version)
#   gen-drift  ./uv check generated-drift: the gated build, then cabal run -v0 codegen -- --check
#   shards     ./uv test: scripts/test-shards.sh (its build is the gated step)
#   strict     ./uv test secure-mvp-strict: the gated build in dist-newstyle/mvp-profile
#              (opt-in: that build directory must already be built, a cold one is a full build)
# Default: codegen v0 dev lib gen-drift shards.  Every shape's output is kept in
# /output/warning-gate/ (build/vm-output/warning-gate/ on the host).  Exit 0
# only when every requested shape behaved and the clean builds passed; the
# last line is the verdict, WARNING-GATE-CONTROL PASS or FAIL.
set -uo pipefail

[ -d /work/umbravox ] || { echo "runs only in the dev VM: ./uv check warning-gate"; exit 2; }
cd /work/umbravox || exit 2

O=/output/warning-gate
mkdir -p "$O"
STEP=tools/pkg/buildgate/step.sh
MAIN=app/codegen/Main.hs
LIBMODULE=src/UmbraVox/Version.hs
restore() { cp "$backup" "$MODULE"; }
# use_module PATH: the module the next injections go into.  The module in use
# is restored first, so that no backup ever holds an injected import.
MODULE=
use_module() {
  [ -z "$MODULE" ] || restore
  MODULE=$1
  backup=$O/${1##*/}.orig
  cp "$MODULE" "$backup" || exit 2
}
use_module "$MAIN"
trap restore EXIT

fails=0
say() { echo "WG $*"; }

# Each injection is a distinct unused import (WGFault<N>_<run token>), so that
# the module is out of date again whatever an earlier shape compiled, and
# whatever a killed earlier run of this control left compiled on the cache
# disk: a build prints only the modules it recompiled.
tok=$(date +%s)

# inject N: the original module plus the unused import number N of this run.
inject() {
  local n=$1
  restore
  awk -v n="$n" -v tok="$tok" '{ print } /^module / { m = 1 } m && /(^| )where$/ && !done { print "import qualified Data.Char as WGFault" n "_" tok "  -- warning-gate fault " n; done = 1 }' "$backup" > "$MODULE"
  if [ "$(grep -c "warning-gate fault $n\$" "$MODULE")" -ne 1 ]; then
    say "inject $n FAIL: the unused import was not inserted after the module header of $MODULE"
    return 1
  fi
}

# gate_reported LOG: the step's report is in LOG and names the module.
gate_reported() {
  grep -q "compiler warning(s) in the modules this build compiled" "$1" &&
    grep -q "^[0-9]*: $MODULE:[0-9]*:[0-9]*: warning: \[" "$1"
}

# expect_gate NAME WANT_RC SCRIPT: injects, runs SCRIPT (the guest command of
# one ./uv build shape, under the VM's own bash -o pipefail -c) with its output
# kept in $O/NAME.log, and passes only when it exits WANT_RC, the gate
# reports the warning and the command after the gate did not run (NOT_RAN, a
# grep pattern its output would hold).
expect_gate() {
  local name=$1 want=$2 not_ran=$3 script=$4 log=$O/$1.log rc=0
  inject "$injections" || { fails=$((fails + 1)); return; }
  injections=$((injections + 1))
  bash -o pipefail -c "$script" > "$log" 2>&1 || rc=$?
  if [ "$rc" -ne "$want" ]; then
    say "$name FAIL: exit $rc, want $want (the gate's status): the build shape did not stop at the gate, see $log"
    fails=$((fails + 1))
  elif ! gate_reported "$log"; then
    say "$name FAIL: exit $want but the gate's report does not name $MODULE: see $log"
    fails=$((fails + 1))
  elif [ -n "$not_ran" ] && grep -q "$not_ran" "$log"; then
    say "$name FAIL: the command after the gate ran ($not_ran): see $log"
    fails=$((fails + 1))
  else
    say "$name PASS: exit $rc; $(grep -m1 -o "$MODULE:[0-9]*:[0-9]*: warning: \[[A-Za-z0-9-]*\] \[-W[a-z-]*\]" "$log")"
    expect_again "$name" "$want" "$script"
  fi
}

# expect_again NAME WANT_RC SCRIPT: the same command once more, nothing changed.
# The warned module must not be up to date in the cache: it is red again.
expect_again() {
  local name=$1 want=$2 script=$3 log=$O/$1-again.log rc=0
  timeout 900 bash -o pipefail -c "$script" > "$log" 2>&1 || rc=$?
  if [ "$rc" -eq "$want" ] && gate_reported "$log"; then
    say "$name PASS again: exit $rc on the unchanged tree, the warning is reported again"
  else
    say "$name FAIL again: exit $rc, want $want: a second run of a warned tree did not fail on the gate, see $log"
    fails=$((fails + 1))
  fi
}

# A tree that does not build cleanly cannot show anything about the gate.
first=$O/clean-first.log
if bash "$STEP" "$first" all --enable-tests > "$O/clean-first.out" 2>&1; then
  say "clean build PASS before the injections ($first)"
else
  say "clean build FAIL before the injections: the tree does not build cleanly, the control cannot run; see $O/clean-first.out"
  echo "WARNING-GATE-CONTROL FAIL"
  exit 1
fi

shapes=${*:-"codegen v0 dev lib gen-drift shards"}
injections=1
for shape in $shapes; do
  case $shape in
    codegen)
      # Exactly ./uv build's start (codegenStepCmd in cmd_buildtest.go).
      expect_gate codegen 1 "UmbraVox Code Generator" "set -euo pipefail
bash $STEP /output/cabal-build-codegen.log codegen --enable-tests
cabal run codegen" ;;
    v0)
      # Observation: cabal run compiles what is out of date at -v0.
      inject "$injections" || { fails=$((fails + 1)); continue; }
      injections=$((injections + 1))
      rc=0
      cabal run -v0 codegen -- --check > "$O/v0.log" 2>&1 || rc=$?
      visible=$(grep -c 'warning: \[' "$O/v0.log" || true)
      say "v0 INFO: \`cabal run -v0 codegen\` on the injected module exited $rc; GHC warning lines visible in its output: $visible (a gated build runs before every cabal run of ./uv, so none needs to be)" ;;
    dev)
      expect_gate dev 1 "" "bash $STEP /output/cabal-build.log all --enable-tests" ;;
    lib)
      # The common case: a library module, kept in the package's own cache.
      use_module "$LIBMODULE"
      expect_gate lib 1 "" "bash $STEP /output/cabal-build.log all --enable-tests"
      use_module "$MAIN" ;;
    gen-drift)
      # Exactly ./uv check generated-drift (generatedDriftCmd in cmd_check.go).
      expect_gate gen-drift 1 "UmbraVox CryptoGen drift check" "bash $STEP /output/cabal-build.log all --enable-tests && cabal run -v0 codegen -- --check" ;;
    shards)
      # Exactly ./uv test: scripts/test-shards.sh; its build step fails with
      # exit 3 before any shard is listed or run.  Bounded: a gate that missed
      # the warning would start the shards, and the timeout ends that.
      inject "$injections" || { fails=$((fails + 1)); continue; }
      injections=$((injections + 1))
      rc=0
      timeout 300 bash scripts/test-shards.sh wg-nonce > "$O/shards.log" 2>&1 || rc=$?
      if [ "$rc" -eq 3 ] && gate_reported "$O/shards.log" && ! grep -q "SHARD-BUILD ok" "$O/shards.log"; then
        say "shards PASS: exit 3 (SHARD-BUILD failed), the gate named the warning, no shard ran"
        expect_again shards 3 "timeout 300 bash scripts/test-shards.sh wg-nonce"
      else
        say "shards FAIL: exit $rc, want 3 before any shard (SHARD-BUILD failed + the gate's report): see $O/shards.log"
        fails=$((fails + 1))
      fi ;;
    strict)
      if [ ! -d dist-newstyle/mvp-profile/build ]; then
        say "strict FAIL: dist-newstyle/mvp-profile is not built; a cold strict build is a full build (run ./uv build first, then this shape)"
        fails=$((fails + 1))
        continue
      fi
      expect_gate strict 1 "" "bash $STEP /output/cabal-build-strict.log all --enable-tests --builddir=dist-newstyle/mvp-profile '--constraint=UmbraVox +mvp-profile'"
      strict_ran=1 ;;
    *)
      say "$shape FAIL: unknown shape"
      fails=$((fails + 1)) ;;
  esac
done

# The module as it was must build again, with nothing to warn about in the log.
restore
if bash "$STEP" /output/cabal-build.log all --enable-tests > "$O/clean-final.out" 2>&1 &&
   [ "$(grep -c 'warning: \[' /output/cabal-build.log || true)" -eq 0 ]; then
  say "clean build PASS after restoring $MODULE (build/vm-output/cabal-build.log holds no warning)"
else
  say "clean build FAIL after restoring $MODULE: see $O/clean-final.out and build/vm-output/cabal-build.log"
  fails=$((fails + 1))
fi
if [ "${strict_ran:-0}" -eq 1 ]; then
  if bash "$STEP" /output/cabal-build-strict.log all --enable-tests --builddir=dist-newstyle/mvp-profile '--constraint=UmbraVox +mvp-profile' > "$O/clean-strict.out" 2>&1 &&
     [ "$(grep -c 'warning: \[' /output/cabal-build-strict.log || true)" -eq 0 ]; then
    say "clean strict build PASS after restoring $MODULE (build/vm-output/cabal-build-strict.log holds no warning)"
  else
    say "clean strict build FAIL after restoring $MODULE: see $O/clean-strict.out"
    fails=$((fails + 1))
  fi
fi

if [ "$fails" -eq 0 ]; then
  echo "WARNING-GATE-CONTROL PASS ($shapes)"
  exit 0
fi
say "$fails failure(s)"
echo "WARNING-GATE-CONTROL FAIL ($shapes)"
exit 1
