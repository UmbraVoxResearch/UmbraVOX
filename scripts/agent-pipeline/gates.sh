#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Full gates on the exact tree, no LLM. Writes gates-result.txt (PASS/FAIL) and gates-fail.txt (excerpts).
#   gates.sh             every gate, in this checkout
#   gates.sh --group 1   build, test, strict, ./uv check --group 1   (gates-split.sh runs both groups,
#   gates.sh --group 2   ./uv sbom, ./uv check --group 2              each in its own frozen checkout)
# ./uv sbom runs before every check that includes the sbom gate (no argument and group 2).
# A group runs only on a clean tree, and its result names the group, the run (GATES_RUN), the commit and
# the steps that passed.
cd "$(dirname "$(readlink -f "$0")")/../.." || exit 2
group=
case "$#:${1-}:${2-}" in
  0::) ;;
  2:--group:[12]) group=$2 ;;
  *) echo "usage: gates.sh [--group 1|2]" >&2; exit 2 ;;
esac
G=build/test-tmp/goose; mkdir -p $G || exit 2
if [ "$group" = 2 ]; then export UMBRAVOX_VM_MEM_MB=8192 UMBRAVOX_VM_CORES=2
else export UMBRAVOX_VM_MEM_MB=11264 UMBRAVOX_VM_CORES=3; fi
commit=$(git rev-parse HEAD) || exit 2
tree="${commit:0:8}+$( { git diff HEAD; git ls-files --others --exclude-standard | xargs -r cat; } | sha256sum | cut -c1-12)"
id=""; [ -z "$group" ] || id=" group=$group run=${GATES_RUN:-none} commit=$commit"
: > $G/gates-fail.txt
echo "FAIL unfinished$id tree=$tree" > $G/gates-result.txt || exit 2
fail() { echo "FAIL $1$id tree=$tree" > $G/gates-result.txt; { echo "== gate $1 failed"; cat; } >> $G/gates-fail.txt; exit 1; }
step() { local n=$1; shift; "$@" > $G/gate-$n.log 2>&1; local rc=$?; cp build/vm-output/vm-exec.log $G/gate-$n-vm.log 2>/dev/null; return $rc; }
passed=; ok() { passed=${passed:+$passed,}$1; }
pristine() { local s; [ "$(git rev-parse HEAD)" = "$commit" ] && s=$(git status --porcelain) && [ -z "$s" ]; }
pat="error:|Failed to build|Not in scope|Couldn't match|implicit declaration|undefined reference|cc' failed|warning: \["

gate_build() {
  step build ./uv build; rc=$?
  hits=$(grep -nE "$pat" build/vm-output/cabal-build.log build/vm-output/cabal-build-strict.log $G/gate-build-vm.log 2>/dev/null | head -40)
  { [ $rc -eq 0 ] && [ -z "$hits" ] && [ -s dist/BUILD-MANIFEST.json ]; } || { { echo "rc=$rc"; echo "$hits"; strings $G/gate-build.log | grep -aE "dist|FAIL|error" | tail -20; } | fail build; exit 1; }
  ok build
}
gate_test() {
  step test ./uv test; rc=$?
  strings $G/gate-test.log | grep -aq "required group: every shard passed" && [ $rc -eq 0 ] || { { echo "rc=$rc"; strings $G/gate-test.log | sed -n '/^SHARD/,$p' | head -30; strings $G/gate-test-vm.log | grep -aE "FAIL|Exception|timed out" | head -40; } | fail test; exit 1; }
  ok test
}
gate_strict() {
  step strict ./uv test secure-mvp-strict; rc=$?
  strings $G/gate-strict-vm.log | grep -aq "^All tests passed" && [ $rc -eq 0 ] || { { echo "rc=$rc"; strings $G/gate-strict-vm.log | grep -aE "FAIL|Exception" | head -40; } | fail strict; exit 1; }
  ok strict
}
gate_sbom() {
  step sbom ./uv sbom; rc=$?
  [ $rc -eq 0 ] || { { echo "rc=$rc"; strings $G/gate-sbom.log | tail -20; } | fail sbom; exit 1; }
  ok sbom
}
gate_check() {
  step check ./uv check ${group:+--group $group}; rc=$?
  # VM boot noise (systemd "FAILED", boot loader "video mode") is not a gate result; red [UV] lines are.
  noise="video mode|Failed to start|\[0;1;31mFAILED|^FAILED$"
  fails=$(strings $G/gate-check.log | tail -300 | grep -aE "\bFAIL" | grep -avE "$noise")
  [ $rc -eq 0 ] && [ -z "$fails" ] || { { echo "rc=$rc"; strings $G/gate-check.log | grep -a -F -A5 "[0;31m[UV]" | grep -avE "$noise|^--$" | head -40; echo "$fails" | head -5; } | fail check; exit 1; }
  ok check
}

[ -z "$group" ] || pristine || { git status --porcelain | head -20 | fail dirty-tree; exit 1; }
if [ "$group" != 2 ]; then gate_build; gate_test; gate_strict; fi
if [ "$group" != 1 ]; then gate_sbom; fi
gate_check
if [ -n "$group" ]; then
  pristine || { { git rev-parse HEAD; git status --porcelain | head -20; } | fail tree-changed; exit 1; }
  echo "PASS$id steps=$passed tree=$tree $(date +%F' '%T)" > $G/gates-result.txt
else
  echo "PASS tree=$tree $(date +%F' '%T)" > $G/gates-result.txt
fi
