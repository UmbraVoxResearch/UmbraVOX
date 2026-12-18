#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Development build only (fast compile-error iteration); full log in /output.
cd /work/umbravox || exit 2
cabal build all --enable-tests > /output/devbuild.log 2>&1; rc=$?
grep -nE "error|warning: \[" /output/devbuild.log | head -60
awk '/error: \[|warning: \[/ { n = 14 } n > 0 { print FNR ": " $0; n-- }' /output/devbuild.log | head -300 > /output/devbuild-errors.txt
echo "DEVBUILD rc=$rc"
exit $rc
