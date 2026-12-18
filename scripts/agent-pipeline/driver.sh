#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Lane A (main checkout). Per package: implement with fast checks only (devbuild, affected suites,
# complexity) -> review -> local commit. Every $BATCH commits: lane B's commits are cherry-picked, the
# FULL gates run once (gates.sh) and the batch is pushed only if they pass. Usage: driver.sh [max-packages]
cd "$(dirname "$(readlink -f "$0")")/../.." || exit 2
P=scripts/agent-pipeline; G=build/test-tmp/goose; BATCH=${BATCH:-3}; LANEB=lane-b
mkdir -p $G; cp $P/RULES.md $G/RULES.md; . $P/lib.sh
ident=(-c user.name=cyanitol -c user.email=gitnoreply@cyanitol.com)
ahead() { git rev-list --count origin/main..HEAD; }
integrate() { git rev-parse -q --verify "$LANEB" >/dev/null || return 0; local picks
  picks=$(git rev-list --reverse --cherry-pick --right-only --no-merges "main...$LANEB")
  [ -z "$picks" ] && return 0
  if git "${ident[@]}" cherry-pick $picks >/dev/null 2>&1; then log "integrated $LANEB: $(echo $picks | wc -w) commits"
  else git cherry-pick --abort; log "$LANEB does not apply on main; it is left for lane B to rebase"; fi; }
push() { local ssh="ssh -i ${UV_PUSH_KEY:-$HOME/.ssh/uvr_umbravox} -o IdentitiesOnly=yes"
  GIT_SSH_COMMAND="$ssh" git push -q origin main && GIT_SSH_COMMAND="$ssh" git fetch -q origin \
    && [ "$(ahead)" = 0 ] || stop "push failed or incomplete (never force)"
  log "pushed batch: $(git log --oneline -1)"; }
fullgates() { integrate; [ "$(ahead)" = 0 ] && return 0
  for a in 1 2 3; do log "full gates attempt $a on $(ahead) commits"
    $P/gates.sh && { log "full gates PASS"; push; return 0; }
    log "full gates $(cat $G/gates-result.txt)"; big fix fix-brief.md; blocked
    clean && stop "full gates failing and the fix changed nothing: $(cat $G/gates-result.txt)"
    review; commit; done
  stop "full gates still failing after 3 fix attempts: $(cat $G/gates-result.txt)"; }
waitfor "$PWD"; rm -f $G/vm-wait-for
for i in $(seq 1 "${1:-40}"); do
  blocked
  # a dirty tree without a report is an unfinished package: the implement run continues it
  if clean || [ ! -e $G/pkg-report.md ]; then big impl impl-brief.md; blocked
    clean && { log "impl made no change; full gates on what is left, then stop"; fullgates; exit 1; }
    [ -e $G/pkg-report.md ] || stop "impl ended without pkg-report.md; the unfinished change stays in the tree"; fi
  review; commit
  [ "$(ahead)" -ge "$BATCH" ] && fullgates
done
fullgates
