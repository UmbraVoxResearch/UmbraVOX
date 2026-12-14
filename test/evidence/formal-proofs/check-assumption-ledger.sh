#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# check-assumption-ledger.sh — verify ASSUMPTIONS.md stays in sync with the
# F* and Coq sources.  Read-only (grep, awk, sed): it runs on the host as part
# of `./uv evidence --fast` and fails closed: a check that cannot be performed
# is a failure, and only code counts (comments are removed by
# strip-comments.awk, UVX-SEC-001 finding D6).
set -euo pipefail

# The VM source disk carries no .git, so the root is found from this file.
root="$(cd "$(dirname "${BASH_SOURCE[0]}")/../../.." && pwd)"
cd "$root"

HERE="test/evidence/formal-proofs"
FSTAR_DIR="$HERE/fstar"
ASSUMPTIONS="$HERE/ASSUMPTIONS.md"
COQ_DIR="$HERE/coq"
COQ_PROJECT="$COQ_DIR/_CoqProject"
STRIP="$HERE/strip-comments.awk"

FAIL=0
fail() { echo "  FAIL — $*"; FAIL=1; }

echo "=== Assumption Ledger Consistency Check ==="
echo ""

for f in "$ASSUMPTIONS" "$STRIP" "$COQ_PROJECT"; do
    [ -f "$f" ] || { echo "RESULT: FAIL — $f missing (the check cannot be performed)"; exit 1; }
done
mapfile -t fst_files < <(find "$FSTAR_DIR" \( -name '*.fst' -o -name '*.fsti' \) -type f | sort)
[ "${#fst_files[@]}" -gt 0 ] || { echo "RESULT: FAIL — no F* sources in $FSTAR_DIR"; exit 1; }

# F* code without comments: FILE<TAB>LINE<TAB>CODE.
fst_code=$(awk -v fstar=1 -f "$STRIP" "${fst_files[@]}")

# Declarations in F* code: "Module name" per `assume val`.
fst_assumes=$(printf '%s\n' "$fst_code" | awk -F'\t' '
    $3 ~ /^[[:space:]]*assume[[:space:]]+val[[:space:]]+[A-Za-z_]/ {
        m = $1; sub(/.*\//, "", m); sub(/\.fsti?$/, "", m)
        d = $3; sub(/^[[:space:]]*assume[[:space:]]+val[[:space:]]+/, "", d)
        match(d, /^[A-Za-z_][A-Za-z0-9_'"'"']*/); print m " " substr(d, 1, RLENGTH)
    }')

# Ledger rows, active or struck through (discharged entries whose `assume val`
# stub is kept for compilation): "Module name ACTIVE|DISCHARGED".
ledger_rows=$(awk -F'|' '
    $2 ~ /^[[:space:]]*(~~)?[A-Z]+[0-9]*-[0-9]+[a-z]?(~~)?[[:space:]]*$/ {
        id = $2; m = $3; d = $4
        state = (id ~ /~~/) ? "DISCHARGED" : "ACTIVE"
        gsub(/[[:space:]`~]/, "", m); gsub(/[[:space:]`~]/, "", d)
        print m " " d " " state
    }' "$ASSUMPTIONS")

echo "[1/6] Every assume val in F* code is in ASSUMPTIONS.md (module and name)..."
n=0; missing=0; stubs=0
while read -r mod name; do
    [ -n "$mod" ] || continue
    n=$((n+1))
    state=$(printf '%s\n' "$ledger_rows" | awk -v m="$mod" -v d="$name" '$1 == m && $2 == d { print $3; exit }')
    if [ -z "$state" ]; then
        echo "  MISSING from ASSUMPTIONS.md: $mod.$name"; missing=$((missing+1))
    elif [ "$state" = DISCHARGED ]; then
        stubs=$((stubs+1))
    fi
done <<< "$fst_assumes"
if [ "$n" -eq 0 ]; then
    fail "no assume val found: the scan did not work"
elif [ "$missing" -eq 0 ]; then
    echo "  PASS — $n assume val, all declared ($stubs are discharged entries kept as stubs)"
else
    fail "$missing of $n assume val missing from ASSUMPTIONS.md"
fi
echo ""

echo "[2/6] Every active ASSUMPTIONS.md entry exists as assume val in F* code..."
stale=0
while read -r mod name state; do
    [ "$state" = ACTIVE ] || continue
    if ! printf '%s\n' "$fst_assumes" | grep -qxF "$mod $name"; then
        echo "  STALE in ASSUMPTIONS.md: $mod.$name"; stale=$((stale+1))
    fi
done <<< "$ledger_rows"
if [ "$stale" -eq 0 ]; then echo "  PASS"; else fail "$stale stale entries"; fi
echo ""

echo "[3/6] EXTERNALLY_VERIFIED entries name evidence files that exist..."
check3_ok=true
while IFS='|' read -r _ _id _file _decl _cat _indep _dep _reason evidence _discharge status _; do
    status_clean=$(echo "$status" | sed 's/^[[:space:]]*//;s/[[:space:]]*$//')
    case "$status_clean" in
        EXTERNALLY_VERIFIED*)
            evidence_clean=$(echo "$evidence" | sed 's/^[[:space:]]*//;s/[[:space:]]*$//')
            if [ -z "$evidence_clean" ]; then
                echo "  EXTERNALLY_VERIFIED row missing evidence reference"
                check3_ok=false
                continue
            fi
            for token in $evidence_clean; do
                if echo "$token" | grep -qE '/|\.hs$|\.v$|\.py$|\.txt$|\.json$'; then
                    path_candidate=$(echo "$token" | sed 's/[,;)]*$//')
                    if [ ! -e "$path_candidate" ]; then
                        echo "  MISSING evidence file: $path_candidate"
                        check3_ok=false
                    fi
                fi
            done
            ;;
    esac
done < <(grep -E '^\|[[:space:]]*[A-Z]+-[0-9]+' "$ASSUMPTIONS")
if [ "$check3_ok" = true ]; then echo "  PASS"; else fail "missing evidence files"; fi
echo ""

echo "[4/6] Coq: no Admitted; every Axiom and Parameter is in the ledger's Coq table..."
mapfile -t coq_files < <(grep -E '^[^-#[:space:]][^[:space:]]*\.v[[:space:]]*$' "$COQ_PROJECT" | sed 's/[[:space:]]*$//')
if [ "${#coq_files[@]}" -eq 0 ]; then
    fail "no .v file listed in $COQ_PROJECT"
else
    coq_paths=()
    for v in "${coq_files[@]}"; do
        if [ -f "$COQ_DIR/$v" ]; then coq_paths+=("$COQ_DIR/$v"); else fail "$COQ_DIR/$v listed in _CoqProject is missing"; fi
    done
    coq_code=$(awk -f "$STRIP" "${coq_paths[@]}")
    admitted=$(printf '%s\n' "$coq_code" | awk -F'\t' '$3 ~ /(^|[^A-Za-z0-9_])(Admitted|admit)([^A-Za-z0-9_]|$)/ { print "    " $1 ":" $2 ": " $3 }')
    if [ -n "$admitted" ]; then
        echo "  Admitted or admit in Coq code:"; echo "$admitted"; fail "Coq proof gaps"
    fi
    # Declarations: "file name" for Axiom, Parameter(s), Conjecture, Hypothesis
    # outside a Section is not distinguished: every one must be declared.
    coq_axioms=$(printf '%s\n' "$coq_code" | awk -F'\t' '
        $3 ~ /^[[:space:]]*(Axiom|Axioms|Parameter|Parameters|Conjecture)[[:space:]]+[A-Za-z_]/ {
            f = $1; sub(/.*\//, "", f)
            d = $3; sub(/^[[:space:]]*[A-Za-z]+[[:space:]]+/, "", d)
            match(d, /^[A-Za-z_][A-Za-z0-9_'"'"']*/); print f " " substr(d, 1, RLENGTH) " " $2
        }')
    declared=$(awk -F'|' '$2 ~ /\.v[[:space:]]*$/ {
        f = $2; d = $3; gsub(/[[:space:]`]/, "", f); gsub(/[[:space:]`]/, "", d); print f " " d }' "$ASSUMPTIONS")
    nax=0; undeclared=0
    while read -r f name lineno; do
        [ -n "$f" ] || continue
        nax=$((nax+1))
        if ! printf '%s\n' "$declared" | grep -qxF "$f $name"; then
            echo "  UNDECLARED Coq axiom: $f:$lineno $name"; undeclared=$((undeclared+1))
        fi
    done <<< "$coq_axioms"
    if [ "$undeclared" -ne 0 ]; then fail "$undeclared undeclared Coq axioms or parameters"; fi
    if [ -z "$admitted" ] && [ "$undeclared" -eq 0 ]; then
        echo "  PASS — ${#coq_paths[@]} files, 0 Admitted, $nax declared axioms and parameters"
    fi
fi
echo ""

echo "[5/6] Every assumption has a category..."
check5_ok=true
while IFS='|' read -r _ id _file _decl cat _rest; do
    cat_clean=$(echo "$cat" | sed 's/^[[:space:]]*//;s/[[:space:]]*$//')
    id_clean=$(echo "$id" | sed 's/^[[:space:]]*//;s/[[:space:]]*$//')
    if [ -z "$cat_clean" ]; then echo "  $id_clean: empty Category column"; check5_ok=false; fi
done < <(grep -E '^\|[[:space:]]*[A-Z]+-[0-9]+' "$ASSUMPTIONS")
if [ "$check5_ok" = true ]; then echo "  PASS"; else fail "assumptions missing category"; fi
echo ""

echo "[6/6] Every assumption has a status..."
check6_ok=true
while IFS='|' read -r _ id _file _decl _cat _indep _dep _reason _evidence _discharge status _; do
    status_clean=$(echo "$status" | sed 's/^[[:space:]]*//;s/[[:space:]]*$//')
    id_clean=$(echo "$id" | sed 's/^[[:space:]]*//;s/[[:space:]]*$//')
    if [ -z "$status_clean" ]; then echo "  $id_clean: empty Status column"; check6_ok=false; fi
done < <(grep -E '^\|[[:space:]]*[A-Z]+-[0-9]+' "$ASSUMPTIONS")
if [ "$check6_ok" = true ]; then echo "  PASS"; else fail "assumptions missing status"; fi
echo ""

if [ "$FAIL" -ne 0 ]; then
    echo "RESULT: FAIL — ledger is out of sync"
    exit 1
fi
echo "RESULT: PASS — ledger is consistent"
