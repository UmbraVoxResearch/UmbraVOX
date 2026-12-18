#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# The gate's own runner on one module ($1), after a build with warnings counted.
cd /work/umbravox || exit 2
M=$1; O=/output/fgate-$M; rm -rf "$O"; mkdir -p "$O"
cabal build all --enable-tests > "$O/build.log" 2>&1; echo "FG build rc=$? warnings=$(grep -c 'warning: \[' "$O/build.log")"
s=$(date +%s)
cabal run -v0 fstar-verify -- "$M" > "$O/fgate.log" 2>&1; rc=$?
echo "FG $M rc=$rc secs=$(( $(date +%s)-s ))"
grep -E "^\[(PASS|FAIL|TIMEOUT)\]|MVP modules|Post-MVP" "$O/fgate.log" | head -10
cp test/evidence/formal-proofs/fstar/_output/fstar-verify-${M//./_}.log "$O/" 2>/dev/null
grep -aE "^\* Error" -A3 "$O"/fstar-verify-*.log 2>/dev/null | head -30
grep -ac "Query-stats.*succeeded" "$O"/fstar-verify-*.log; grep -ac "Query-stats.*failed" "$O"/fstar-verify-*.log
exit $rc
