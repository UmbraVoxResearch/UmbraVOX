#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# The one gated Haskell build step of ./uv: the zero-warning rule (M40.71b).
#
#   bash tools/pkg/buildgate/step.sh LOG CABAL-BUILD-ARGUMENTS...
#   bash tools/pkg/buildgate/step.sh /output/cabal-build.log all --enable-tests
#
# Runs `cabal build` with exactly the given arguments (the caller is in the
# project root, as every cabal call of a guest command is) and keeps the whole
# output in LOG; the last 40 lines of LOG are printed.  Exit status:
#   cabal's own, when the build fails (its error blocks are printed too);
#   1, when any module this build compiled drew a GHC warning (the warning
#      blocks are printed);
#   0, otherwise.
# A missing, empty or unreadable log is a failure too.
# An incremental build prints only the modules it recompiled, which is where a
# new warning appears; so after a warning the warned modules are dropped from
# the build cache and the next run is red again.  Limits: a build killed before
# this script reads its log, or a warned module compiled by a cabal call outside
# this step (by hand, ./uv coverage), stays cached and silent until it changes
# or ./uv clean.  A build that compiles nothing has nothing to warn about, so a
# caller whose own command compiles (cabal run, cabal test) runs this step
# first and that command then compiles nothing.  The step reads no environment
# variable and takes no override: tools/cmd/umbravox-vm (through
# buildgate.Step), scripts/test-shards.sh, scripts/dev/suites.sh and the fault
# control scripts/dev/warning-gate-control.sh all run this file.  Its fault
# control is `./uv check warning-gate`.
set -euo pipefail

if [ "$#" -lt 2 ]; then
  echo "usage: $0 LOG CABAL-BUILD-ARGUMENTS..." >&2
  exit 2
fi
log=$1
shift

# forget_warned: a build prints a warning only when it compiles the module, so
# a warned module left in the build cache would pass the next run.  Delete the
# objects and interface files of every module the log names (by module file
# name: deleting one too many only recompiles it) and cabal's per-package
# up-to-date record, so that the next build compiles them and warns again.
forget_warned() {
  local dir=dist-newstyle arg src base
  for arg in "$@"; do
    case $arg in --builddir=*) dir=${arg#--builddir=} ;; esac
  done
  [ -d "$dir/build" ] || return 0
  sed -nE 's/^([^ :]+)\.l?hs:.*warning: \[.*/\1/p' "$log" | sort -u | while IFS= read -r src; do
    base=${src##*/}
    find "$dir/build" -type f \( -name "$base.o" -o -name "$base.hi" -o -name "$base.dyn_o" \
      -o -name "$base.dyn_hi" -o -name "$base.p_o" -o -name "$base.p_hi" \) -delete
  done
  find "$dir/build" -type f -path '*/cache/build' -delete
}

build_rc=0
cabal build "$@" > "$log" 2>&1 || build_rc=$?
# No log, no verdict: a log that is not a file with the build's output in it
# (cabal always says at least "Up to date") is a failure, never a pass.
if [ ! -f "$log" ] || [ ! -r "$log" ] || [ ! -s "$log" ]; then
  echo "=== no readable build output in $log (cabal exit $build_rc): the gate fails closed ==="
  exit $((build_rc != 0 ? build_rc : 1))
fi
tail -n 40 "$log"
# grep -c exits 1 for no match; any other failure to read the log is red.
grep_rc=0
warn=$(grep -c 'warning: \[' "$log") || grep_rc=$?
if [ "$grep_rc" -gt 1 ]; then
  echo "=== cannot search $log for warnings (grep exit $grep_rc): the gate fails closed ==="
  exit 1
fi
# Also after a failed build: the modules compiled before the error are cached.
if [ "$warn" -ne 0 ]; then
  forget_warned "$@"
fi
if [ "$build_rc" -ne 0 ]; then
  echo "=== cabal build failed (exit $build_rc); error blocks of $log follow ==="
  awk '/(^|[^A-Za-z])error[:]|[Ee]rror: \[|^cabal: / { n = 30 } n > 0 { print FNR ": " $0; n-- }' "$log"
  exit "$build_rc"
fi
if [ "$warn" -ne 0 ]; then
  echo "=== $warn compiler warning(s) in the modules this build compiled (zero-warning rule, M40.71b); blocks of $log follow ==="
  awk '/warning: \[/ { n = 12 } n > 0 { print FNR ": " $0; n-- }' "$log"
  exit 1
fi
