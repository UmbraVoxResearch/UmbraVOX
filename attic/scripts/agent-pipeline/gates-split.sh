#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# The full gates on one commit, split over two VMs: gates-split.sh <commit>
#
# Group N (gates.sh --group N of that commit) runs in its own checkout, build/worktrees/split-N, which is
# created when missing and keeps its build cache between runs. Each group takes one of the two host-wide
# VM slots (scripts/dev/vmslot.sh); with one slot free they run one after the other. Do not run this
# script under vmslot.sh. No process holds a slot while it waits for another.
#
# Result: build/test-tmp/goose/gates-split-result.txt of the checkout this script is in, and the exit
# status. PASS only when both groups ran every step of this run on this commit and passed; anything
# missing, stale, killed, timed out (GATES_SPLIT_TIMEOUT_S per group, default 6 h with the wait for the
# slot) or unreadable is FAIL. Stopping the script (INT, TERM, HUP, also KILL) stops the groups' VMs.
set -u -o pipefail
self=$(readlink -f "$0")

# Kill every process of session $1 (each group is one session): TERM, after 10 s KILL.
kill_session() {
  local i p sig=TERM
  for i in $(seq 1 150); do
    p=$(ps -eo pid=,sid=,stat= | awk -v s="$1" '$2==s && $3!~/^Z/{print $1}')
    [ -n "$p" ] || return 0
    [ "$i" -le 50 ] || sig=KILL
    kill -$sig $p 2>/dev/null
    sleep 0.2
  done
  return 1
}

case "${1-}" in
  --kill-session) kill_session "$2"; exit ;;
  --supervise) # a group's session leader: ends the session when the script is gone or time is up
    parent=$2 limit=$3; shift 3
    "$@" & job=$!
    while kill -0 $job 2>/dev/null; do
      if ! kill -0 "$parent" 2>/dev/null || [ $SECONDS -ge "$limit" ]; then
        echo "gates-split: stopping this group (script gone, or ${limit}s passed)"
        setsid -f bash "$self" --kill-session $$; sleep 60; exit 1
      fi
      sleep 1
    done
    wait $job; exit ;;
esac

[ $# -eq 1 ] || { echo "usage: gates-split.sh <commit>" >&2; exit 2; }
R=$(cd "$(dirname "$self")/../.." && pwd) || exit 2
OUT=$R/build/test-tmp/goose; RES=$OUT/gates-split-result.txt
RUN=$(date +%Y%m%d-%H%M%S)-$$
limit=${GATES_SPLIT_TIMEOUT_S:-21600}
commit=unresolved
sids=()
result() { printf '%s\n' "$@" > "$RES.tmp" && mv "$RES.tmp" "$RES"; }
die() { result "FAIL commit=$commit run=$RUN" "$*"; echo "gates-split: FAIL: $*" >&2; exit 1; }
stop_groups() { local s; for s in "${sids[@]}"; do kill_session "$s" || echo "gates-split: session $s survived" >&2; done; }
mkdir -p "$OUT" || exit 2
# from here on, nothing an earlier run wrote can be read as this run's verdict
result "FAIL commit=$commit run=$RUN" "not finished" || exit 2
trap 'trap "" INT TERM HUP; stop_groups; die "stopped"' INT TERM HUP

for f in /proc/$$/fd/*; do
  case "$(readlink "$f")" in */.vm-slots/slot*) die "started under vmslot.sh: the groups take their own slots" ;; esac
done
commit=$(git -C "$R" rev-parse --verify -q "$1^{commit}") || { commit=unresolved; die "no such commit: $1"; }
common=$(git -C "$R" rev-parse --path-format=absolute --git-common-dir) || die "not a git checkout"
MAIN=$(dirname "$common")
mkdir -p "$MAIN/build/worktrees" || die "cannot create build/worktrees"
exec 8>>"$MAIN/build/worktrees/.gates-split.lock" || die "cannot open the lock"
flock -n 8 || die "another gates-split run holds the lock"
[ -e "$MAIN/build/vm/image" ] && [ -x "$MAIN/build/tools/bin/genext2fs" ] || die "no dev image or genext2fs in $MAIN/build"

pristine() { local s; [ "$(git -C "$1" rev-parse HEAD)" = "$commit" ] && s=$(git -C "$1" status --porcelain) && [ -z "$s" ]; }

# Put split-N on the commit, under its ./uv lock so that no file moves under a running ./uv command.
prepare() {
  local wt=$MAIN/build/worktrees/split-$1
  [ -e "$wt/.git" ] || git -C "$MAIN" worktree add -q --detach "$wt" "$commit" || die "cannot create $wt"
  mkdir -p "$wt/build/vm" "$wt/build/tools/bin" "$wt/build/test-tmp/goose" || die "cannot create $wt/build"
  [ -e "$wt/build/vm/image" ] || ln -s "$MAIN/build/vm/image" "$wt/build/vm/image" || die "cannot link the image"
  [ -e "$wt/build/tools/bin/genext2fs" ] || cp -a "$MAIN/build/tools/bin/genext2fs" "$wt/build/tools/bin/" || die "cannot copy genext2fs"
  ( flock -n 7 || { echo "$wt: a ./uv command is running there" >&2; exit 1; }
    s=$(git -C "$wt" status --porcelain) && [ -z "$s" ] || { echo "$wt is dirty:" >&2; echo "$s" >&2; exit 1; }
    git -C "$wt" checkout -q --detach "$commit" ) 7< "$wt" || die "cannot put $wt on the commit"
  pristine "$wt" || die "$wt is not clean at the commit"
  grep -q -- '--group' "$wt/scripts/agent-pipeline/gates.sh" || die "the commit's gates.sh has no --group"
  echo "FAIL not-started group=$1 run=$RUN" > "$wt/build/test-tmp/goose/gates-result.txt" || die "cannot write in $wt"
}
prepare 1; prepare 2

for n in 1 2; do
  wt=$MAIN/build/worktrees/split-$n
  ( cd "$wt" && GATES_RUN=$RUN exec setsid bash "$self" --supervise $$ "$limit" \
      bash "$R/scripts/dev/vmslot.sh" bash "$wt/scripts/agent-pipeline/gates.sh" --group $n
  ) > "$wt/build/test-tmp/goose/gates-run.log" 2>&1 8>&- &
  sids+=($!)
  echo "gates-split: group $n started in $wt (run $RUN)"
done

# Why group $1 (exit status $2) does not count as passed; nothing when it does.
judge() {
  local wt=$MAIN/build/worktrees/split-$1 steps=sbom,check line
  [ "$1" != 1 ] || steps=build,test,strict,check
  [ "$2" -eq 0 ] || echo "group $1 ended with status $2"
  line=$(cat "$wt/build/test-tmp/goose/gates-result.txt") || { echo "group $1 has no readable result"; return; }
  [[ $line == "PASS group=$1 run=$RUN commit=$commit steps=$steps "* && $line != *$'\n'* ]] ||
    echo "group $1 result: $line (excerpts: $wt/build/test-tmp/goose/gates-fail.txt, gates-run.log)"
  pristine "$wt" || echo "group $1: $wt is no longer clean at the commit"
}

why=
for n in 1 2; do
  wait "${sids[n - 1]}"; rc=$?
  kill_session "${sids[n - 1]}" || why+="group $n left a process that cannot be stopped"$'\n'
  r=$(judge $n $rc)
  echo "gates-split: group $n ${r:-passed}"
  why+=${r:+$r$'\n'}
done
[ -z "$why" ] || die "${why%$'\n'}"
result "PASS commit=$commit run=$RUN $(date +%F' '%T)" || exit 1
echo "gates-split: PASS commit=$commit"
