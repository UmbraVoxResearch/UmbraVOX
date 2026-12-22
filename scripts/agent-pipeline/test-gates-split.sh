#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Verdict tests of gates.sh and gates-split.sh without a VM: a throwaway repository under build/test-tmp
# holds the real scripts (and vmslot.sh) and a fake ./uv whose steps print what the real ones print.
# FAKE_RED/FAKE_KILL/FAKE_SLOW/FAKE_MOVE=<step> make that step fail, kill its gates.sh, hang, or move
# the checkout's HEAD; the steps are build, test, strict, sbom, check1, check2 and check (no group).
set -u
unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE GIT_COMMON_DIR
export LC_ALL=C
R=$(cd "$(dirname "$(readlink -f "$0")")/../.." && pwd) || exit 2
mkdir -p "$R/build/test-tmp" || exit 2
T=$(mktemp -d "$R/build/test-tmp/gates-split-test.XXXXXX") || exit 2
F=$T/repo; export FAKE_LOG=$T/steps.log FAKE_PIDS=$T/pids
mkdir -p "$F/scripts/agent-pipeline" "$F/scripts/dev" "$F/build/vm/image" "$F/build/tools/bin" || exit 2
git -C "$F" init -q || exit 2
[ "$(git -C "$F" rev-parse --show-toplevel)" = "$F" ] || { echo "fixture is not its own repository"; exit 2; }
g() { git -C "$F" -c user.name=t -c user.email=t@invalid "$@"; }
cp "$R"/scripts/agent-pipeline/gates.sh "$R"/scripts/agent-pipeline/gates-split.sh "$F/scripts/agent-pipeline/"
cp "$R/scripts/dev/vmslot.sh" "$F/scripts/dev/"
printf 'build/\ndist/\n' > "$F/.gitignore"
printf '#!/bin/sh\n' > "$F/build/tools/bin/genext2fs"; chmod +x "$F/build/tools/bin/genext2fs"
cat > "$F/uv" <<'UV'
#!/usr/bin/env bash
cd "$(dirname "$0")" || exit 2
case "$*" in
  build) step=build ;; test) step=test ;; "test secure-mvp-strict") step=strict ;;
  sbom) step=sbom ;; check) step=check ;; "check --group "[12]) step=check$3 ;; *) echo "FAIL unknown: $*"; exit 2 ;;
esac
mkdir -p build/vm-output dist
: > build/vm-output/cabal-build.log; : > build/vm-output/cabal-build-strict.log; : > build/vm-output/vm-exec.log
echo "$step start $(date +%s%N)" >> "$FAKE_LOG"
sleep 1
[ "${FAKE_SLOW-}" != "$step" ] || { sleep 300 & echo "$$ $! $PPID" >> "$FAKE_PIDS"; wait; }
[ "${FAKE_KILL-}" != "$step" ] || { kill -9 $PPID; exit 0; }
[ "${FAKE_MOVE-}" != "$step" ] || git -c user.name=t -c user.email=t@invalid commit -q --allow-empty -m moved
[ "${FAKE_RED-}" != "$step" ] || { echo "[UV] FAIL $step"; exit 1; }
case $step in
  build) echo '{}' > dist/BUILD-MANIFEST.json ;;
  test) echo "required group: every shard passed" ;;
  strict) echo "All tests passed" > build/vm-output/vm-exec.log ;;
esac
echo "$step end $(date +%s%N)" >> "$FAKE_LOG"
UV
chmod +x "$F/uv"
g add -A && g commit -qm fixture || exit 2
good=$(g rev-parse HEAD)
RES=$F/build/test-tmp/goose/gates-split-result.txt
fails=0
check() { local what=$1; shift; if "$@"; then echo "ok   $what"; else echo "FAIL $what"; fails=$((fails + 1)); fi; }
split() { : > "$FAKE_LOG"; (cd "$F" && env "$@" bash scripts/agent-pipeline/gates-split.sh "${commit:-$good}") > "$T/out.log" 2>&1; rc=$?; }
passes() { [ $rc -eq 0 ] && grep -q "^PASS commit=${commit:-$good} " "$RES"; }
fails_with() { [ $rc -ne 0 ] && head -1 "$RES" | grep -q '^FAIL ' && ! grep -q '^PASS' "$RES" && grep -qE "$1" "$RES"; }
ran() { grep -c "^$1 end" "$FAKE_LOG"; }
# Do the two groups' steps overlap in time?  Group 2 is sbom and check2.
overlap() { awk '$1=="sbom"||$1=="check2"{if(!a)a=$3; b=$3; next} {if(!c)c=$3; d=$3} END{exit !(a<d && c<b)}' "$FAKE_LOG"; }
# Did step $1 run before step $2 ended?
before() { awk -v x="$1" -v y="$2" '$1==x && $2=="end"{s=1} $1==y && $2=="start"{exit !s}' "$FAKE_LOG"; }
slots=$F/build/worktrees/.vm-slots; mkdir -p "$slots"

split; check "all pass" passes
check "every step ran once" [ "$(ran build) $(ran test) $(ran strict) $(ran sbom) $(ran check1) $(ran check2)" = "1 1 1 1 1 1" ]
check "the SBOM is generated before group 2's check" before sbom check2
check "both groups ran at once" overlap

split FAKE_RED=test;   check "red step in group 1" fails_with "group 1 result: FAIL test "
check "group 2 still ran" [ "$(ran check2)" = 1 ]
split FAKE_RED=check1; check "red check in group 1" fails_with "group 1 result: FAIL check "
split FAKE_RED=check2; check "red step in group 2" fails_with "group 2 result: FAIL check "
split FAKE_RED=sbom;   check "SBOM generation failed" fails_with "group 2 result: FAIL sbom "
check "no check without an SBOM" [ "$(ran check2)" = 0 ]
split FAKE_KILL=strict; check "killed step" fails_with "group 1 result: FAIL unfinished"
split FAKE_MOVE=check2; check "HEAD moved during a step" fails_with "group 2 result: FAIL tree-changed"

# an old PASS file, then groups that never get a slot
split; check "pass before the stale case" passes
exec 6>>"$slots/slot1" 7>>"$slots/slot2"; flock -n 6 && flock -n 7 || exit 2
echo "PASS group=1 run=old commit=$good steps=build,test,strict,check " > "$F/build/worktrees/split-1/build/test-tmp/goose/gates-result.txt"
split GATES_SPLIT_TIMEOUT_S=3 6>&- 7>&-
check "never started, old PASS files present" fails_with "group 1 result: FAIL not-started"
check "no step ran" [ ! -s "$FAKE_LOG" ]
exec 7>&-
split 6>&-; check "one free slot: pass" passes
check "one free slot: one group after the other" eval '! overlap'
exec 6>&-

echo junk > "$F/build/worktrees/split-2/junk"
split; check "dirty checkout refused" fails_with "cannot put .*split-2"
rm "$F/build/worktrees/split-2/junk"
commit=0000000 split; check "unknown commit" fails_with "no such commit"
: > "$FAKE_LOG"; (cd "$F" && bash scripts/dev/vmslot.sh bash scripts/agent-pipeline/gates-split.sh "$good") > "$T/out.log" 2>&1; rc=$?
check "refused under vmslot" fails_with "under vmslot"

# gates.sh of a commit that lies: exit 0 with no result, or a PASS for another commit
lie() { printf '#!/usr/bin/env bash\n# --group\ncd "$(dirname "$0")/../.."\n%s\nexit 0\n' "$1" > "$F/scripts/agent-pipeline/gates.sh"
  g commit -qam lie; commit=$(g rev-parse HEAD); cp "$R/scripts/agent-pipeline/gates.sh" "$T/gates.real"; }
lie ':';  split; check "exit 0 without a result" fails_with "FAIL not-started"
lie 'echo "PASS group=$2 run=$GATES_RUN commit='"$good"' steps=build,test,strict,check tree=x" > build/test-tmp/goose/gates-result.txt'
split; check "PASS for another commit" fails_with "group 1 result: PASS"
cp "$T/gates.real" "$F/scripts/agent-pipeline/gates.sh"; g commit -qam real; good=$(g rev-parse HEAD); unset commit

# stopping the script leaves no process of either group
alive() { local p; for p in $(cat "$FAKE_PIDS"); do ps -o stat= -p "$p" | grep -qv '^Z' && return 0; done; return 1; }
for sig in TERM KILL; do
  : > "$FAKE_PIDS"; : > "$FAKE_LOG"
  (cd "$F" && FAKE_SLOW=test exec bash scripts/agent-pipeline/gates-split.sh "$good") > "$T/out.log" 2>&1 & sp=$!
  for i in $(seq 1 100); do [ -s "$FAKE_PIDS" ] && break; sleep 0.2; done
  check "$sig: a step is running" alive
  kill -$sig $sp; wait $sp 2>/dev/null
  for i in $(seq 1 100); do alive || break; sleep 0.2; done
  check "$sig: no process left" eval '! alive'
  check "$sig: result is FAIL" eval 'head -1 "$RES" | grep -q "^FAIL "'
  for n in 1 2; do check "$sig: slot $n is free" flock -w 20 "$slots/slot$n" true; done
done

# gates.sh without arguments: everything in one checkout
full() { : > "$FAKE_LOG"; (cd "$F" && env "$@" bash scripts/agent-pipeline/gates.sh) > "$T/out.log" 2>&1; rc=$?; }
full; check "gates.sh alone passes" eval '[ $rc -eq 0 ] && grep -q "^PASS tree=" "$F/build/test-tmp/goose/gates-result.txt"'
check "gates.sh alone runs the whole check" [ "$(ran build) $(ran test) $(ran strict) $(ran sbom) $(ran check)" = "1 1 1 1 1" ]
check "gates.sh alone generates the SBOM before the check" before sbom check
full FAKE_RED=sbom; check "gates.sh alone: SBOM generation failed" eval '[ $rc -ne 0 ] && grep -q "^FAIL sbom " "$F/build/test-tmp/goose/gates-result.txt"'
full FAKE_RED=check; check "gates.sh alone: red check" eval '[ $rc -ne 0 ] && grep -q "^FAIL check " "$F/build/test-tmp/goose/gates-result.txt"'

if [ $fails -eq 0 ]; then rm -rf "$T"; echo "gates-split tests: PASS"; else echo "gates-split tests: $fails FAILED (fixture kept: $T)"; exit 1; fi
