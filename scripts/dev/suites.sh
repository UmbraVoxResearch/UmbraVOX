#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Run several exact suites, one after the other, in one VM job; report each.
# The build is the gated step of ./uv (tools/pkg/buildgate/step.sh): a GHC
# warning in any module it compiled fails the run (exit 3) like an error does
# (zero-warning rule, M40.71b); the full log is /output/suites-build.log.
cd /work/umbravox || exit 2
bash tools/pkg/buildgate/step.sh /output/suites-build.log umbravox-test --enable-tests || { echo "SUITES-BUILD failed"; exit 3; }
bin=$(cabal list-bin umbravox-test) || exit 4
fail=0
for s in "$@"; do
  start=$(date +%s)
  "$bin" "$s" > "/output/suite-$s.log" 2>&1
  rc=$?
  echo "SUITE $s rc=$rc secs=$(( $(date +%s) - start ))"
  [ "$rc" -ne 0 ] && fail=1
done
exit "$fail"
