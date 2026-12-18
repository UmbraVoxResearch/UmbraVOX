#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Shared F* driver for M36B.10 development runs inside the dev VM.
# Usage: source fstar-lib.sh; fst <file.fst> [extra flags...]
set -u
D=/work/umbravox/test/evidence/formal-proofs/fstar
mkdir -p /cache/fstar-cache/_cache /cache/fstar-cache/_output
if [ ! -e "$D/_cache" ]; then ln -s /cache/fstar-cache/_cache "$D/_cache"; fi
if [ ! -e "$D/_output" ]; then ln -s /cache/fstar-cache/_output "$D/_output"; fi
ULIB="$(dirname "$(dirname "$(readlink -f "$(command -v fstar.exe)")")")/lib/fstar/ulib"
FSTAR_FLAGS=(--cache_checked_modules --already_cached Prims,FStar --include "$D" --include "$ULIB" --include /work/umbravox/.t09-scratch
             --odir "$D/_output" --cache_dir "$D/_cache" --z3rlimit 2000 --admit_smt_queries false)
fst() {
  local f="$1"; shift
  echo "=== $f $(date +%T)"
  cd "$D" || return 1
  local start end
  start=$(date +%s)
  fstar.exe "${FSTAR_FLAGS[@]}" "$@" "$f" > "/output/t09-$(basename "$f").txt" 2>&1
  local rc=$?
  end=$(date +%s)
  tail -${TAILN:-25} "/output/t09-$(basename "$f").txt"
  echo "--- $f exit=$rc seconds=$((end-start))"
}
