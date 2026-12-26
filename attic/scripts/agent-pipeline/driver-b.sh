#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Lane B (worktree build/worktrees/lane-b, branch lane-b): implement -> review -> local commit on lane-b,
# rebase onto main between packages. Never pushes: lane A's driver cherry-picks lane-b into main before
# its full gates. Usage: driver-b.sh [max-packages]
M=$(cd "$(dirname "$(readlink -f "$0")")/../.." && pwd) || exit 2
W=$M/build/worktrees/lane-b
if [ ! -d "$W" ]; then cd "$M" && git worktree add -q -b lane-b "$W" main || exit 2
  mkdir -p "$W/build/vm" "$W/build/tools/bin"; ln -s "$M/build/vm/image" "$W/build/vm/image"
  cp -a "$M/build/tools/bin/genext2fs" "$W/build/tools/bin/"; fi
cd "$W" || exit 2
P=scripts/agent-pipeline; G=build/test-tmp/goose; mkdir -p $G
ident=(-c user.name=cyanitol -c user.email=gitnoreply@cyanitol.com)
for i in $(seq 1 "${1:-20}"); do
  [ -e "$G/BLOCKED.md" ] && { echo "lane B BLOCKED: $(head -3 $G/BLOCKED.md)"; exit 1; }
  # done only with nothing left to review and commit (2026-12-19: B7 sat uncommitted behind DONE.md)
  [ -e "$G/DONE.md" ] && [ -z "$(git status --porcelain)" ] && { echo "lane B list done"; exit 0; }
  if [ -z "$(git status --porcelain)" ]; then
    git "${ident[@]}" rebase -q main || { git rebase --abort; echo "lane-b does not rebase onto main" > $G/BLOCKED.md; exit 1; }
    { cat $P/RULES.md $P/RULES-lane-b.md; } \
      | sed 's/UMBRAVOX_VM_MEM_MB=11264 UMBRAVOX_VM_CORES=3/UMBRAVOX_VM_MEM_MB=8192 UMBRAVOX_VM_CORES=2/g' > $G/RULES.md
  fi
  . "$M/$P/lib.sh"   # the main checkout's copy: a pipeline fix reaches lane B without a rebase
  # a dirty tree without a report is an unfinished package: the implement run continues it
  if clean || [ ! -e "$G/pkg-report.md" ]; then
    big impl impl-brief-b.md; blocked; [ -e "$G/DONE.md" ] && clean && { log "lane B list done"; exit 0; }
    clean && stop "impl made no change"
    [ -e "$G/pkg-report.md" ] || stop "impl ended without pkg-report.md; the unfinished change stays in the tree"
  fi
  review; commit
done
