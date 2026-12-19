#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# The dev-VM reproducibility check of dist/ is `./uv dist reproducible` (UVS-BUILD-01):
# a second build of the same tree in a fresh build directory, every package digest
# compared. The independent clean candidate build this legacy lane named (another
# machine, a fresh environment) is still not implemented and stays BLOCKED.
set -euo pipefail
printf '%s\n' 'BLOCKED: independent clean candidate builds and digest comparison not implemented; the dev-VM check of dist/ is ./uv dist reproducible.' >&2
exit 1
