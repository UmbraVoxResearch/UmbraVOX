#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Proof hygiene audit.  Read-only (awk, grep, sed): it runs on the host as part
# of `./uv evidence --fast`.  Only code counts: comments are removed by
# strip-comments.awk first (UVX-SEC-001 finding D6), so a word in a comment is
# never a finding and a word in code is never missed.  A check that cannot be
# performed is a failure.  Exits 1 on any finding.
#
#   1. F* admit (any `admit` token) and the SMT-admitting options
#      (--admit_smt_queries true, --lax) in code.
#   2. `Lemma (True)`: on a `val`, only a placeholder or stub may state
#      nothing; on an `assume val` it assumes nothing and must be a ledger
#      entry (ASSUMPTIONS.md), where it is classified.
#   3. In-body `assume (` needs an `AUDIT NOTE:` naming its ledger entry in
#      the three lines before it, and that entry must exist in ASSUMPTIONS.md.
#   4. Coq `Admitted` in code of the files of _CoqProject.
set -euo pipefail

# The VM source disk carries no .git, so the root is found from this file.
root="$(cd "$(dirname "${BASH_SOURCE[0]}")/../../.." && pwd)"
cd "$root"

HERE="test/evidence/formal-proofs"
FSTAR_DIR="$HERE/fstar"
COQ_DIR="$HERE/coq"
ASSUMPTIONS="$HERE/ASSUMPTIONS.md"
STRIP="$HERE/strip-comments.awk"
TOTAL=0

echo "=== Proof Hygiene Check ==="
echo ""

for f in "$ASSUMPTIONS" "$STRIP" "$COQ_DIR/_CoqProject"; do
  [ -f "$f" ] || { echo "RESULT: FAIL — $f missing (the check cannot be performed)"; exit 1; }
done
mapfile -t fst_files < <(find "$FSTAR_DIR" \( -name '*.fst' -o -name '*.fsti' \) -type f | sort)
[ "${#fst_files[@]}" -gt 0 ] || { echo "RESULT: FAIL — no F* sources in $FSTAR_DIR"; exit 1; }
fst_code=$(awk -v fstar=1 -f "$STRIP" "${fst_files[@]}")
nlines=$(printf '%s\n' "$fst_code" | wc -l)
[ "$nlines" -gt 0 ] || { echo "RESULT: FAIL — the F* scan produced nothing"; exit 1; }

report() { # label, findings (one per line, may be empty)
  local n=0
  if [ -n "$2" ]; then
    n=$(printf '%s\n' "$2" | wc -l)
    printf '%s\n' "$2" | sed 's/^/  FAIL: /'
    echo "  TOTAL: $n issue(s)"
  else
    echo "  PASS (0 issues)"
  fi
  TOTAL=$((TOTAL + n))
  echo ""
}

echo "[1/4] F* admit and SMT-admitting options in code ..."
report admit "$(printf '%s\n' "$fst_code" | awk -F'\t' '
  $3 ~ /(^|[^A-Za-z0-9_.])admit([^A-Za-z0-9_]|$)/ || $3 ~ /Prims\.admit/ ||
  $3 ~ /--admit_smt_queries[[:space:]]+true/ || $3 ~ /--lax([^A-Za-z0-9_]|$)/ {
    print $1 ":" $2 ": " $3 }')"

echo "[2/4] Lemma (True) ..."
ledger_decls=$(awk -F'|' '$2 ~ /^[[:space:]]*(~~)?[A-Z]+[0-9]*-[0-9]+[a-z]?(~~)?[[:space:]]*$/ {
  m = $3; d = $4; gsub(/[[:space:]`~]/, "", m); gsub(/[[:space:]`~]/, "", d); print m " " d }' "$ASSUMPTIONS")
findings2=""
# For every code line holding `Lemma (True)`, the declaration it belongs to is
# the nearest `val` or `assume val` at or above it in the same file.
while IFS=$'\t' read -r file lineno kind name; do
  mod=${file##*/}; mod=${mod%.fst}; mod=${mod%.fsti}
  case "$kind" in
    assume)
      if ! printf '%s\n' "$ledger_decls" | grep -qxF "$mod $name"; then
        findings2+="$file:$lineno: assume val $name states Lemma (True) and is not in ASSUMPTIONS.md"$'\n'
      fi ;;
    val)
      if ! printf '%s' "$name" | grep -iq 'placeholder\|stub'; then
        findings2+="$file:$lineno: val $name proves only Lemma (True)"$'\n'
      fi ;;
    *)
      findings2+="$file:$lineno: Lemma (True) with no val or assume val above it"$'\n' ;;
  esac
done < <(printf '%s\n' "$fst_code" | awk -F'\t' '
  $1 != f { f = $1; kind = ""; name = "" }
  $3 ~ /^[[:space:]]*assume[[:space:]]+val[[:space:]]/ { kind = "assume"; d = $3; sub(/^[[:space:]]*assume[[:space:]]+val[[:space:]]+/, "", d); match(d, /^[A-Za-z_][A-Za-z0-9_]*/); name = substr(d, 1, RLENGTH) }
  $3 ~ /^val[[:space:]]/ { kind = "val"; d = $3; sub(/^val[[:space:]]+/, "", d); match(d, /^[A-Za-z_][A-Za-z0-9_]*/); name = substr(d, 1, RLENGTH) }
  $3 ~ /^(let|type|noeq|unfold|inline_for_extraction|private|irreducible)[[:space:]]/ && $3 !~ /Lemma/ { kind = ""; name = "" }
  $3 ~ /Lemma[[:space:]]*\([[:space:]]*True[[:space:]]*\)/ { print $1 "\t" $2 "\t" (kind == "" ? "none" : kind) "\t" name }')
report lemma-true "${findings2%$'\n'}"

echo "[3/4] In-body assume ( with an AUDIT NOTE naming a ledger entry ..."
inbody_ids=$(awk -F'|' '$2 ~ /^[[:space:]]*[A-Z]+-B[0-9]+[[:space:]]*$/ { id = $2; gsub(/[[:space:]]/, "", id); print id }' "$ASSUMPTIONS")
findings3=""
while IFS=$'\t' read -r file lineno code; do
  note=$(sed -n "$((lineno > 3 ? lineno - 3 : 1)),$((lineno - 1))p" "$file" | grep -o 'AUDIT NOTE:.*' || true)
  id=$(printf '%s' "$note" | grep -oE '[A-Z]+-B[0-9]+' | head -1 || true)
  if [ -z "$note" ]; then
    findings3+="$file:$lineno: no AUDIT NOTE: $code"$'\n'
  elif [ -z "$id" ] || ! printf '%s\n' "$inbody_ids" | grep -qxF "$id"; then
    findings3+="$file:$lineno: AUDIT NOTE names no ledger entry of ASSUMPTIONS.md (${id:-none})"$'\n'
  fi
done < <(printf '%s\n' "$fst_code" | awk -F'\t' '
  $3 ~ /(^|[^A-Za-z0-9_])assume[[:space:]]*\(/ && $3 !~ /assume[[:space:]]+(val|type)/ { print }')
report assume "${findings3%$'\n'}"

echo "[4/4] Coq Admitted in project files ..."
mapfile -t coq_files < <(grep -E '^[^-#[:space:]][^[:space:]]*\.v[[:space:]]*$' "$COQ_DIR/_CoqProject" | sed 's/[[:space:]]*$//')
findings4=""
if [ "${#coq_files[@]}" -eq 0 ]; then
  findings4="$COQ_DIR/_CoqProject lists no .v file"
else
  coq_paths=()
  for v in "${coq_files[@]}"; do
    if [ -f "$COQ_DIR/$v" ]; then coq_paths+=("$COQ_DIR/$v"); else findings4+="$COQ_DIR/$v listed in _CoqProject is missing"$'\n'; fi
  done
  if [ "${#coq_paths[@]}" -gt 0 ]; then
    findings4+=$(awk -f "$STRIP" "${coq_paths[@]}" | awk -F'\t' '
      $3 ~ /(^|[^A-Za-z0-9_])(Admitted|admit)([^A-Za-z0-9_]|$)/ { print $1 ":" $2 ": " $3 }')
  fi
fi
report coq "${findings4%$'\n'}"

echo "=== Summary ==="
echo "Total issues found: $TOTAL"
if [ "$TOTAL" -gt 0 ]; then
  echo "RESULT: FAIL"
  exit 1
fi
echo "RESULT: PASS"
