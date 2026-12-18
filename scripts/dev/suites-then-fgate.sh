#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Build (warnings counted), named test suites, then the F* gate on each module ($@), alone.
cd /work/umbravox || exit 2
O=/output/fgate-many; rm -rf "$O"; mkdir -p "$O"
cabal build all --enable-tests > "$O/build.log" 2>&1; brc=$?
echo "FG build rc=$brc warnings=$(grep -c 'warning: \[' "$O/build.log")"
grep -nE "rror:|warning: \[" -A8 "$O/build.log" | head -40
# A failed build leaves the previous binary in place: never run suites on it.
[ "$brc" -eq 0 ] || { echo "FG build failed: no suites run"; exit 3; }
bin=$(cabal list-bin umbravox-test) || exit 4
mods=()
for a in "$@"; do case "$a" in suite:*) ;; *) mods+=("$a");; esac; done
for a in "$@"; do
  case "$a" in suite:*) S=${a#suite:};; *) continue;; esac
  "$bin" "$S" > "$O/suite-$S.log" 2>&1; rc=$?
  echo "SUITE $S rc=$rc $(grep -aE 'passed|FAIL' "$O/suite-$S.log" | tail -2 | tr '\n' ' ')"
  grep -a "FAIL" "$O/suite-$S.log" | head -8
done
worst=0
for M in "${mods[@]}"; do
  s=$(date +%s)
  cabal run -v0 fstar-verify -- "$M" > "$O/$M.gate.log" 2>&1; rc=$?
  [ $rc -ne 0 ] && worst=$rc
  L=test/evidence/formal-proofs/fstar/_output/fstar-verify-${M//./_}.log
  cp "$L" "$O/" 2>/dev/null
  echo "FG $M rc=$rc secs=$(( $(date +%s)-s )) ok=$(grep -ac 'Query-stats.*succeeded' "$L") failed=$(grep -ac 'Query-stats.*failed' "$L") $(grep -E '^\[(PASS|FAIL|TIMEOUT)\]' "$O/$M.gate.log" | head -1)"
  grep -aE "^\* Error" -A3 "$L" 2>/dev/null | head -12
done
exit $worst
