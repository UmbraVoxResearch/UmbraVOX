#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# The Haskell side writes a transcript of a session it ran; the independent Go
# implementation verifies it.  Runs inside the VM only:
#   ./uv exec -- bash scripts/dev/pq-cross-check.sh
# Fails if the transcript is missing or empty, has no session, or the check fails.
set -euo pipefail
export GOTOOLCHAIN=local GOPROXY=off GOSUMDB=off GOWORK=off GOFLAGS=
cd "$(dirname "$0")/../.."
root=$PWD
. scripts/require-vm.sh
require_vm pq-cross-check

work="$root/build/test-tmp/pq-cross"
rm -rf "$work"
mkdir -p "$work/gocache" "$work/gotmp" "$work/gomod"
export GOCACHE="$work/gocache" GOTMPDIR="$work/gotmp" GOMODCACHE="$work/gomod"
out="$work/transcript.json"

bash tools/pkg/buildgate/step.sh "$work/build.log" umbravox-test --enable-tests
bin=$(cabal list-bin umbravox-test)
"$bin" pq-export "$out"
test -s "$out" || { echo "pq-cross-check: no transcript" >&2; exit 1; }
( cd tools && go build -o "$work/pqratchet-vectors" ./cmd/pqratchet-vectors )
result=$("$work/pqratchet-vectors" check "$out")
echo "$result"
[[ "$result" =~ ^ok:\ [1-9][0-9]*\ sessions$ ]] || { echo "pq-cross-check: nothing was checked" >&2; exit 1; }
