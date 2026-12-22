#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Run one VM job (e.g. vmslot.sh ./uv exec -- ...) in one of the host's two VM slots; wait while both are
# taken. The slots are shared by every worktree of the repository, so three lanes never start a third VM
# (host: 5 vCPUs, 23 GB). The lock is held by the job and its children and is freed when they end, also
# when they are killed. Waiting jobs take turns in order of arrival: only the holder of the "turn" lock
# looks for a free slot, the others wait for that lock. The exit code is the job's; as always it is not
# the build's result (AGENTS.md).
[ $# -gt 0 ] || { echo "usage: vmslot.sh <command> [args]" >&2; exit 2; }
common=$(git rev-parse --path-format=absolute --git-common-dir) || exit 2
d=$(dirname "$common")/build/worktrees/.vm-slots
mkdir -p "$d" || exit 2
exec 8>>"$d/turn" || exit 2
flock 8 || exit 2
while :; do
  for n in 1 2; do
    exec 9>>"$d/slot$n" || exit 2
    if flock -n 9; then
      echo "$(date +%F' '%T) pid=$$ $PWD: $*" > "$d/slot$n.owner"
      exec 8>&-
      "$@"; exit $?
    fi
  done
  sleep 5
done
