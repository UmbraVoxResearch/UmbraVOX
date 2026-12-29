#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# On the host: the six quick checks one after the other (they share the checkout lock). --build adds ./uv build.
cd "$(dirname "$(readlink -f "$0")")/../.." || exit 2
export UMBRAVOX_VM_MEM_MB=${UMBRAVOX_VM_MEM_MB:-11264} UMBRAVOX_VM_CORES=${UMBRAVOX_VM_CORES:-3}
O=build/test-tmp/fast-checks; mkdir -p "$O"; bad=0
for c in format lint license provenance mvp-reachability complexity; do
  ./uv check "$c" > "$O/$c.log" 2>&1; rc=$?; echo "$c rc=$rc"; [ $rc = 0 ] || bad=1
done
if [ "${1-}" = --build ]; then
  ./uv build > "$O/build.log" 2>&1; rc=$?
  hits=$(grep -aEc 'error:|Failed to build|\[-W' build/vm-output/vm-exec.log)
  status=$(tr -d '\r\n ' < build/vm-output/vm-exec-status)
  echo "build rc=$rc status=$status errors=$hits"
  [ "$rc:$status:$hits" = 0:0:0 ] || bad=1
fi
exit $bad
