#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Lane B: run before every ./uv command. Returns when the host has room for this lane's VM (a goose run
# named in the main checkout's build/test-tmp/goose/vm-wait-for may hold a larger VM); on first use it
# copies the main checkout's warm cabal cache under the main checkout's ./uv lock.
W=$(cd "$(dirname "$(readlink -f "$0")")/../.." && pwd) || exit 2
M=$(dirname "$(cd "$W" && git rev-parse --path-format=absolute --git-common-dir)")
f=$M/build/test-tmp/goose/vm-wait-for
# The pattern is anchored to the command name: unanchored, it also matched the wrapper shells
# that launched the run and outlived it (measured 2026-12-18: a run that crashed left two
# bash -c shells holding its command line, and this wait never returned).
while [ -s "$f" ] && pgrep -f "^$(cat "$f")" >/dev/null; do sleep 60; done
if [ "$W" != "$M" ] && [ ! -e "$W/build/vm/build-cache.qcow2" ] && [ -e "$M/build/vm/build-cache.qcow2" ]; then
  flock "$M" cp --sparse=always "$M/build/vm/build-cache.qcow2" "$W/build/vm/build-cache.qcow2.part" \
    && mv "$W/build/vm/build-cache.qcow2.part" "$W/build/vm/build-cache.qcow2"
fi
exit 0
