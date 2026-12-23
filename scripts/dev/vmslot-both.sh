#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Run one job that needs the whole host (a test-network scenario of several VMs) holding BOTH VM slots of
# vmslot.sh. It waits in line on the turn lock like any job, takes whichever slot frees first and then waits
# for the other at most HOLD seconds. If the second slot stays busy it gives up the first slot and the turn,
# so queued single jobs can use the free slot, and tries again after PAUSE seconds: a slot is never idle for
# longer than HOLD. Locks are held by this shell and its children and are freed when they end, also when
# they are killed. Never stops another job.
[ $# -gt 0 ] || { echo "usage: vmslot-both.sh <command> [args]" >&2; exit 2; }
HOLD=300
PAUSE=60
common=$(git rev-parse --path-format=absolute --git-common-dir) || exit 2
d=$(dirname "$common")/build/worktrees/.vm-slots
mkdir -p "$d" || exit 2
while :; do
  exec 8>>"$d/turn" 9>>"$d/slot1" 7>>"$d/slot2" || exit 2
  flock 8 || exit 2
  other=
  until [ -n "$other" ]; do
    if flock -n 9; then other=7
    elif flock -n 7; then other=9
    else sleep 5
    fi
  done
  if flock -w "$HOLD" "$other"; then
    break
  fi
  exec 9>&- 7>&- 8>&-
  sleep "$PAUSE"
done
for n in 1 2; do
  echo "$(date +%F' '%T) pid=$$ $PWD (both slots): $*" > "$d/slot$n.owner"
done
exec 8>&-
"$@"
