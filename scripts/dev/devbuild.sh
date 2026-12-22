#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Development build only (fast compile-error iteration); full log in /output.
cd /work/umbravox || exit 2
# The gated step of ./uv: this script shares the build cache with ./uv test, so
# it must not leave a warned module compiled there and silent.
bash tools/pkg/buildgate/step.sh /output/devbuild.log all --enable-tests > /dev/null 2>&1; rc=$?
grep -nE "error|warning: \[" /output/devbuild.log | head -60
awk '/error: \[|warning: \[/ { n = 14 } n > 0 { print FNR ": " $0; n-- }' /output/devbuild.log | head -300 > /output/devbuild-errors.txt
echo "DEVBUILD rc=$rc"
exit $rc
