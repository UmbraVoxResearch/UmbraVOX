#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# On the host: run exact suites (names in test/Main.hs) in one VM job and show the failures.
# Logs: build/vm-output/suite-NAME.log, suites-build.log.
cd "$(dirname "$(readlink -f "$0")")/../.." || exit 2
[ $# -gt 0 ] || { echo "usage: run-suites.sh SUITE ..." >&2; exit 2; }
export UMBRAVOX_VM_MEM_MB=${UMBRAVOX_VM_MEM_MB:-11264} UMBRAVOX_VM_CORES=${UMBRAVOX_VM_CORES:-3}
mkdir -p build/test-tmp; touch build/test-tmp/run-suites.start
./uv exec -- bash scripts/dev/suites.sh "$@" > build/test-tmp/run-suites.log 2>&1
grep -a "holds this checkout lock" build/test-tmp/run-suites.log && { echo "nothing was run"; exit 2; }
# A log older than this run belongs to another one.
[ build/vm-output/vm-exec.log -nt build/test-tmp/run-suites.start ] || { echo "no result: build/test-tmp/run-suites.log"; exit 2; }
rows=$(grep -a '^SUITE' build/vm-output/vm-exec.log | tr -d '\r')
passed=$(grep -c ' rc=0 ' <<< "$rows")
echo "passed $passed of $#"
grep -v ' rc=0 ' <<< "$rows"
grep -aE -A12 "error:|error |\[-W" build/vm-output/suites-build.log | head -120
for s in "$@"; do grep -a -A7 "FAIL" "build/vm-output/suite-$s.log" 2>/dev/null | head -30; done
[ "$passed" = $# ]
