#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Single authoritative implementation; missing required checks block release.
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
cd "$ROOT"
exec ./uv check pre-release
