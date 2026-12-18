#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# One build (warnings counted), then the gate's own runner on each module ($@), alone.
cd /work/umbravox || exit 2
O=/output/fgate-many; rm -rf "$O"; mkdir -p "$O"
cabal build all --enable-tests > "$O/build.log" 2>&1; echo "FG build rc=$? warnings=$(grep -c 'warning: \[' "$O/build.log")"
worst=0
for M in "$@"; do
  s=$(date +%s)
  cabal run -v0 fstar-verify -- "$M" > "$O/$M.gate.log" 2>&1; rc=$?
  [ $rc -ne 0 ] && worst=$rc
  L=test/evidence/formal-proofs/fstar/_output/fstar-verify-${M//./_}.log
  cp "$L" "$O/" 2>/dev/null
  echo "FG $M rc=$rc secs=$(( $(date +%s)-s )) ok=$(grep -ac 'Query-stats.*succeeded' "$L") failed=$(grep -ac 'Query-stats.*failed' "$L") $(grep -E '^\[(PASS|FAIL|TIMEOUT)\]' "$O/$M.gate.log" | head -1)"
  grep -aE "^\* Error" -A3 "$L" 2>/dev/null | head -12
done
exit $worst
