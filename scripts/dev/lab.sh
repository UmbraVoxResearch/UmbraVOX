#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# On the host: package of HEAD, then test-network scenarios one after the other (list: ./uv vm testnet).
# Needs a clean tree. Logs: build/test-tmp/lab/; screens: build/vm-output/testnet/SCENARIO/.
cd "$(dirname "$(readlink -f "$0")")/../.." || exit 2
[ $# -gt 0 ] || { echo "usage: lab.sh SCENARIO ..." >&2; exit 2; }
O=build/test-tmp/lab; mkdir -p "$O"; bad=0
UMBRAVOX_VM_MEM_MB=${UMBRAVOX_VM_MEM_MB:-11264} UMBRAVOX_VM_CORES=${UMBRAVOX_VM_CORES:-3} ./uv build > "$O/build.log" 2>&1
[ "$(tr -d '\r\n ' < build/vm-output/vm-exec-status)" = 0 ] || { echo "build failed: $O/build.log"; exit 1; }
for s in "$@"; do
  ./uv vm testnet "$s" > "$O/$s.log" 2>&1; rc=$?; [ $rc = 0 ] || bad=1
  echo "SCENARIO $s rc=$rc passed=$(grep -ac 'passed:' "$O/$s.log") failed=$(grep -ac '^ *failed ' "$O/$s.log")"
  grep -a '^ *failed ' "$O/$s.log"
done
exit $bad
