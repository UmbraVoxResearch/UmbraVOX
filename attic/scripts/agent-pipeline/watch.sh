#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Watchdog for the lead agent: runs in the background and EXITS with a reason when a lane needs
# attention, so the lead is woken only then. Usage: watch.sh [A] [B]  (the lanes that should run).
# Reasons: a driver not running, BLOCKED.md, no file written for $STALL minutes (goose logs, gate logs,
# VM logs), or a stopped (T) process of the pipeline: the 2026-12-18 stall was a stopped shell.
M=$(cd "$(dirname "$(readlink -f "$0")")/../.." && pwd) || exit 2
STALL=${STALL:-90}; lanes=${*:-A B}
dir() { [ "$1" = A ] && echo "$M" || echo "$M/build/worktrees/lane-b"; }
drv() { [ "$1" = A ] && echo driver.sh || echo driver-b.sh; }
# sleep is restarted when killed from outside (2026-12-19 18:2x: a stray kill ended the watchdog)
while :; do sleep 300 || sleep 300 || true
  for l in $lanes; do d=$(dir $l); g=$d/build/test-tmp/goose
    pgrep -f "^bash scripts/agent-pipeline/$(drv $l)" >/dev/null || { echo "lane $l: driver not running"; exit 1; }
    [ -e "$g/BLOCKED.md" ] && { echo "lane $l BLOCKED: $(head -3 "$g/BLOCKED.md" | tr '\n' ' ')"; exit 1; }
    [ -n "$(find "$g" "$d/build/vm-output" -type f -mmin -"$STALL" 2>/dev/null | head -1)" ] \
      || { echo "lane $l: nothing written for $STALL min"; exit 1; }
  done
  s=$(ps -eo pid=,stat=,args= | awk '$2 ~ /^T/' | grep -E 'goose|agent-pipeline|qemu|umbravox' | cut -c1-120)
  [ -n "$s" ] && { echo "stopped processes: $s"; exit 1; }
done
