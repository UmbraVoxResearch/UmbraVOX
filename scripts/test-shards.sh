#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Run the required test group as shards (test/shards.txt; owner decision
# 2026-12-16): each shard is its own test process under its own deadline, so
# a suite that hangs or leaves a thread behind cannot stall another shard.
# Runs inside the dev VM; ./uv test calls it and reads the SHARD-RESULT lines
# from the log.  Exit 0 only if every shard passed.
# Usage: test-shards.sh <nonce>  (./uv test passes a fresh one and counts only
# the results that follow "SHARD-RUN <nonce>").
# The build is the gated step of ./uv (tools/pkg/buildgate/step.sh): its full
# log is /output/cabal-build.log on the host's build/vm-output, and a GHC
# warning in any module it compiled fails the build like an error does
# (zero-warning rule, M40.71b).  "SHARD-BUILD failed" with exit 3 covers both;
# no shard runs.
set -u
echo "SHARD-RUN ${1:?nonce}"
cd /work/umbravox 2>/dev/null || cd "$(dirname "$0")/.." || exit 2

start=$(date +%s)
bash tools/pkg/buildgate/step.sh /output/cabal-build.log all --enable-tests || { echo "SHARD-BUILD failed"; exit 3; }
echo "SHARD-BUILD ok secs=$(( $(date +%s) - start ))"
bin=$(cabal list-bin umbravox-test) || { echo "SHARD-BUILD no test binary"; exit 3; }

# The binary checks that the shards cover the required group exactly once.
"$bin" check-shards || exit 4
mapfile -t list < <("$bin" list-shards | awk '$1 == "SHARD-LIST" { print $2, $3, $4 }')
[ "${#list[@]}" -gt 0 ] || { echo "SHARD-LIST empty"; exit 4; }

fail=0
for entry in "${list[@]}"; do
    read -r name scope limit <<< "$entry"
    echo
    echo "[shard] $name scope=$scope deadline=${limit}s start=$(date +%T)"
    s=$(date +%s)
    timeout --kill-after=30 "$limit" "$bin" "shard:$name" 2>&1
    rc=$?
    echo "SHARD-RESULT $name scope=$scope rc=$rc secs=$(( $(date +%s) - s )) limit=$limit"
    [ "$rc" -eq 0 ] || fail=1
done
exit "$fail"
