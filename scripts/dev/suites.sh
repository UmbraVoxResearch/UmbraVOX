#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Run several exact suites, one after the other, in one VM job; report each.
cd /work/umbravox || exit 2
cabal build umbravox-test --enable-tests > /output/suites-build.log 2>&1 || { tail -40 /output/suites-build.log; exit 3; }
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
