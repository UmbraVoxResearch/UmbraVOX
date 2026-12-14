#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# check-external-evidence.sh -- the external proof evidence: the Coq build,
# the primality certificate, F* admits and the differential vectors.
#
# Fail-closed (UVX-SEC-001 finding D6): every check that cannot run is a
# failure; there is no SKIP.  It compiles (coqc, runghc), so it runs only in
# the dev VM, through `./uv evidence --fast`; on the host it refuses.
set -Eeuo pipefail

# The VM source disk carries no .git, so the root is found from this file.
root="$(cd "$(dirname "${BASH_SOURCE[0]}")/../../.." && pwd)"
cd "$root"

PASS=0
FAIL=0
pass() { echo "  $1: PASS${2:+ ($2)}"; PASS=$((PASS + 1)); }
fail() { echo "  $1: FAIL ($2)"; FAIL=$((FAIL + 1)); }

echo "=== External Evidence Check ==="

if [ "$root" != "/work/umbravox" ]; then
  echo "  REFUSED: this check compiles (coqc, runghc) and runs only in the dev VM."
  echo "  Run: ./uv evidence --fast"
  exit 1
fi

echo "[1/4] Checking Coq external proofs..."
coq_dir=test/evidence/formal-proofs/coq
if [ ! -f "$coq_dir/Makefile" ] || [ ! -f "$coq_dir/_CoqProject" ]; then
  fail "Coq proofs" "$coq_dir/Makefile or _CoqProject missing"
elif ! command -v coqc >/dev/null 2>&1; then
  fail "Coq proofs" "coqc not found"
else
  vfiles=$(grep -c '\.v$' "$coq_dir/_CoqProject" || true)
  make -C "$coq_dir" clean >/dev/null
  if make -C "$coq_dir"; then
    built=0
    missing=""
    while IFS= read -r v; do
      if [ -f "$coq_dir/${v%.v}.vo" ]; then
        built=$((built + 1))
      else
        missing="$missing ${v}"
      fi
    done < <(grep '\.v$' "$coq_dir/_CoqProject")
    if [ "$vfiles" -gt 0 ] && [ "$built" -eq "$vfiles" ]; then
      pass "Coq proofs" "$built of $vfiles files checked by coqc"
    else
      fail "Coq proofs" "$built of $vfiles files produced a .vo; missing:${missing:- none listed}"
    fi
  else
    fail "Coq proofs" "make exited non-zero"
  fi
fi

echo "[2/4] Checking primality certificate..."
cert_src=scripts/primality-certificate.hs
if [ ! -f "$cert_src" ]; then
  fail "Primality certificate" "$cert_src missing"
elif ! command -v runghc >/dev/null 2>&1; then
  fail "Primality certificate" "runghc not found"
else
  cert_out=$(timeout 600 runghc "$cert_src" 2>&1) && cert_rc=0 || cert_rc=$?
  # Both constants, p = 2^255-19 and L, must be certified.
  certified=$(printf '%s\n' "$cert_out" | grep -c 'PRIME_CERTIFICATE.*result=PRIME' || true)
  if [ "$cert_rc" -ne 0 ]; then
    fail "Primality certificate" "runghc exited $cert_rc (124 is the 600 s timeout)"
  elif [ "$certified" -ne 2 ]; then
    fail "Primality certificate" "$certified of 2 constants certified PRIME"
  else
    pass "Primality certificate" "2 of 2 constants"
  fi
fi

echo "[3/4] Checking F* admits..."
fstar_dir=test/evidence/formal-proofs/fstar
fst_count=$(find "$fstar_dir" \( -name '*.fst' -o -name '*.fsti' \) -type f 2>/dev/null | wc -l)
if [ ! -d "$fstar_dir" ] || [ "$fst_count" -eq 0 ]; then
  fail "F* admits" "no F* sources in $fstar_dir"
else
  current=$(grep -RIn '^assume val' "$fstar_dir" | wc -l)
  echo "  Current assume val count: $current (ledger: check-assumption-ledger.sh)"
  # Comments (nested (* *), // to end of line) and string literals are
  # removed first; any `admit` token left in the code counts, whatever else
  # is on its line.  `admit_smt_queries` is a different token.
  admit_lines=$(find "$fstar_dir" \( -name '*.fst' -o -name '*.fsti' \) -type f -print0 |
    sort -z | xargs -0 awk '
      FNR == 1 { depth = 0 }
      {
        line = $0; code = ""; i = 1; n = length(line); instr = 0
        while (i <= n) {
          c = substr(line, i, 1); c2 = substr(line, i, 2)
          if (instr) {
            if (c == "\\") { i += 2; continue }
            if (c == "\"") instr = 0
            i++; continue
          }
          if (depth > 0) {
            if (c2 == "(*") { depth++; i += 2; continue }
            if (c2 == "*)") { depth--; i += 2; continue }
            i++; continue
          }
          if (c2 == "(*" && substr(line, i, 3) != "(*)") { depth++; i += 2; continue }
          if (c2 == "//") break
          if (c == "\"") { instr = 1; i++; continue }
          code = code c; i++
        }
        if (code ~ /(^|[^A-Za-z0-9_])admit([^A-Za-z0-9_]|$)/) print FILENAME ":" FNR ": " $0
      }')
  admits=$(printf '%s' "$admit_lines" | grep -c . || true)
  if [ "$admits" -gt 0 ]; then
    printf '%s\n' "$admit_lines" | sed 's/^/    /'
    fail "F* admits" "$admits found outside comments"
  else
    pass "F* admits" "0 outside comments"
  fi
fi

echo "[4/4] Checking differential test vectors exist..."
vector_count=$(find test/vectors/rfc -maxdepth 1 -name '*.json' -type f 2>/dev/null | wc -l)
if [ "$vector_count" -ge 5 ]; then
  pass "Differential vectors" "$vector_count files"
else
  fail "Differential vectors" "need >= 5, found $vector_count"
fi

echo ""
echo "Results: $PASS passed, $FAIL failed"
if [ "$FAIL" -ne 0 ] || [ "$PASS" -ne 4 ]; then
  exit 1
fi
exit 0
