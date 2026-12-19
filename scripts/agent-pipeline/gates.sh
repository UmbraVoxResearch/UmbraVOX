#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Full gates on the exact tree, no LLM. Writes gates-result.txt (PASS/FAIL) and gates-fail.txt (excerpts).
cd "$(dirname "$(readlink -f "$0")")/../.." || exit 2
G=build/test-tmp/goose; export UMBRAVOX_VM_MEM_MB=11264 UMBRAVOX_VM_CORES=3
: > $G/gates-fail.txt; tree="$(git rev-parse --short HEAD)+$( { git diff HEAD; git ls-files --others --exclude-standard | xargs -r cat; } | sha256sum | cut -c1-12)"
fail() { echo "FAIL $1 tree=$tree" > $G/gates-result.txt; { echo "== gate $1 failed"; cat; } >> $G/gates-fail.txt; exit 1; }
step() { local n=$1; shift; "$@" > $G/gate-$n.log 2>&1; local rc=$?; cp build/vm-output/vm-exec.log $G/gate-$n-vm.log 2>/dev/null; return $rc; }
pat="error:|Failed to build|Not in scope|Couldn't match|implicit declaration|undefined reference|cc' failed|warning: \["
step build ./uv build; rc=$?
hits=$(grep -nE "$pat" build/vm-output/cabal-build.log build/vm-output/cabal-build-strict.log $G/gate-build-vm.log 2>/dev/null | head -40)
{ [ $rc -eq 0 ] && [ -z "$hits" ] && [ -s dist/BUILD-MANIFEST.json ]; } || { { echo "rc=$rc"; echo "$hits"; strings $G/gate-build.log | grep -aE "dist|FAIL|error" | tail -20; } | fail build; exit 1; }
step test ./uv test; rc=$?
strings $G/gate-test.log | grep -aq "required group: every shard passed" && [ $rc -eq 0 ] || { { echo "rc=$rc"; strings $G/gate-test.log | sed -n '/^SHARD/,$p' | head -30; strings $G/gate-test-vm.log | grep -aE "FAIL|Exception|timed out" | head -40; } | fail test; exit 1; }
step strict ./uv test secure-mvp-strict; rc=$?
strings $G/gate-strict-vm.log | grep -aq "^All tests passed" && [ $rc -eq 0 ] || { { echo "rc=$rc"; strings $G/gate-strict-vm.log | grep -aE "FAIL|Exception" | head -40; } | fail strict; exit 1; }
step check ./uv check; rc=$?
# VM boot noise (systemd "FAILED", boot loader "video mode") is not a gate result; red [UV] lines are.
noise="video mode|Failed to start|\[0;1;31mFAILED|^FAILED$"
fails=$(strings $G/gate-check.log | tail -300 | grep -aE "\bFAIL" | grep -avE "$noise")
[ $rc -eq 0 ] && [ -z "$fails" ] || { { echo "rc=$rc"; strings $G/gate-check.log | grep -a -F -A5 "[0;31m[UV]" | grep -avE "$noise|^--$" | head -40; echo "$fails" | head -5; } | fail check; exit 1; }
echo "PASS tree=$tree $(date +%F' '%T)" > $G/gates-result.txt
