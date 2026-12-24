#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
#
# check-reference-crypto.sh — no hidden reference crypto (L22-16, UAT-27).
#
# usage: check-reference-crypto.sh --control-lib libHSUmbraVox.a [--control-exe EXE] EXE...
#
# Run inside the dev VM, on executables that still have their symbol tables
# (scripts/dist-package-linux.sh runs it before strip).  Fails when an EXE
# holds
#   * a symbol of a Haskell reference module: the modules that
#     tools/cmd/umbravox-vm/check_mvp_reach.go excludes, and the SHA-512 and
#     Keccak references, which are reached only through those;
#   * a symbol defined by a test-oracle C source of csrc/PROVENANCE.tsv
#     (compiled here to read its symbols, so the list follows the registry),
#     or one of liboqs (OQS_).
# Controls, in the same run, fail if a search finds nothing: every listed
# Haskell module in the library archive of the same build, every oracle object
# in the objects compiled here, and both kinds in --control-exe if given.
# An unreadable or empty symbol table is a failure.
set -euo pipefail
export LC_ALL=C

die() { echo "reference-crypto: FAIL $*" >&2; exit 1; }

lib= ctlexe=
while [ $# -gt 0 ]; do
  case $1 in
    --control-lib) [ $# -ge 2 ] || die "usage"; lib=$2; shift 2 ;;
    --control-exe) [ $# -ge 2 ] || die "usage"; ctlexe=$2; shift 2 ;;
    *) break ;;
  esac
done
[ $# -ge 1 ] || die "usage: no executable given"
[ -n "$lib" ] && [ -f "$lib" ] || die "no library archive for the control: '$lib'"

root=$(cd "$(dirname "$0")/.." && pwd)
work=$(mktemp -d /tmp/refcrypto.XXXXXX)
trap 'rm -rf "$work"' EXIT

# symbols FILE OUT: the defined symbols of FILE as "type name" lines.
symbols() {
  nm --defined-only "$1" > "$work/nm.raw" 2> "$work/nm.err" \
    || die "cannot read the symbol table of $1: $(head -2 "$work/nm.err" | tr '\n' ' ')"
  awk 'NF == 3 { print $2, $3 }' "$work/nm.raw" > "$2"
  [ -s "$2" ] || die "the symbol table of $1 is empty (stripped binary?)"
}

# 1. Haskell reference modules.
modules=$( { sed -n 's/^\t"\(UmbraVox\.Crypto\.[A-Za-z0-9.]*\)":.*/\1/p' "$root/tools/cmd/umbravox-vm/check_mvp_reach.go"
             echo UmbraVox.Crypto.SHA512; echo UmbraVox.Crypto.Keccak; } | sort -u)
[ "$(echo "$modules" | wc -l)" -ge 10 ] || die "the module list of check_mvp_reach.go could not be read"
# GHC's z-encoding of a module name.
zenc() { printf '%s' "$1" | sed 's/z/zz/g; s/Z/ZZ/g; s/\./zi/g'; }
alternatives=$(for m in $modules; do zenc "$m"; echo; done | paste -sd'|')
hs_re="^[A-Za-z] UmbraVox[A-Za-z0-9]*_($alternatives)_"

# 2. Test-oracle C: compile each registered source and take what it defines.
sources=$(awk -F'\t' '$1 !~ /^#/ && $3 == "test-oracle" { print $1 }' "$root/csrc/PROVENANCE.tsv")
[ -n "$sources" ] || die "no test-oracle row read from csrc/PROVENANCE.tsv"
inc=()
for d in csrc csrc/hacl csrc/krml csrc/fiat contrib/oracles/src/monocypher/src \
         contrib/oracles/src/monocypher/src/optional contrib/oracles/src/pqclean/common \
         contrib/oracles/src/pqclean/crypto_kem/ml-kem-768/clean; do
  inc+=("-I$root/$d")
done
: > "$work/oracle.syms"
n=0
objects=()
for s in $sources; do
  n=$((n+1))
  o="$work/oracle$n.o"
  gcc -std=gnu11 -D_DEFAULT_SOURCE=1 -w -O0 "${inc[@]}" -c "$root/$s" -o "$o" || die "cannot compile the oracle source $s"
  objects+=("$o")
  nm --defined-only "$o" > "$work/nm.raw" || die "cannot read the symbols of $s"
  # Global functions and data; of the local ones only fiat-crypto's, which are
  # static (any other local name could be anyone's).  A translation unit may
  # be empty (the ladder's include list owns csrc/fiat).
  awk 'NF == 3 && ($2 ~ /^[TDRBW]$/ || $3 ~ /^fiat_/) { print $3 }' "$work/nm.raw" >> "$work/oracle.syms"
done
sort -u -o "$work/oracle.syms" "$work/oracle.syms"
[ -s "$work/oracle.syms" ] || die "the oracle sources define no symbol"

# hits SYMS: the reference and oracle symbols in a "type name" listing.
hits() {
  grep -E "$hs_re" "$1" || true
  awk 'NR == FNR { bad[$1] = 1; next } ($2 in bad) || $2 ~ /^OQS_/ { print }' "$work/oracle.syms" "$1"
}

# 3. Controls.
symbols "$lib" "$work/lib.syms"
for m in $modules; do
  grep -qE "^[A-Za-z] UmbraVox[A-Za-z0-9]*_$(zenc "$m")_" "$work/lib.syms" \
    || die "control: no symbol of $m in $lib: the pattern no longer matches, or the module is gone"
done
for o in "${objects[@]}"; do
  nm --defined-only "$o" | awk 'NF == 3 { print $2, $3 }' > "$work/obj.syms"
  if [ -s "$work/obj.syms" ]; then
    [ -n "$(hits "$work/obj.syms")" ] || die "control: an oracle object is not found by the search: $o"
  fi
done
printf 'T OQS_control\n' > "$work/oqs.syms"
[ -n "$(hits "$work/oqs.syms")" ] || die "control: an OQS_ symbol is not found"
if [ -n "$ctlexe" ]; then
  symbols "$ctlexe" "$work/ctl.syms"
  hits "$work/ctl.syms" > "$work/ctl.hits"
  grep -qE "$hs_re" "$work/ctl.hits" || die "control: no reference module found in $ctlexe"
  grep -qvE "$hs_re" "$work/ctl.hits" || die "control: no oracle C found in $ctlexe"
fi

# 4. The executables.
bad=0
for x in "$@"; do
  symbols "$x" "$work/exe.syms"
  grep -qE '^[A-Za-z] UmbraVox[A-Za-z0-9]*_UmbraVoxzi' "$work/exe.syms" \
    || die "$x holds no UmbraVox Haskell symbol: not a product executable, or the encoding changed"
  hits "$work/exe.syms" > "$work/exe.hits"
  if [ -s "$work/exe.hits" ]; then
    echo "reference-crypto: FAIL $x holds reference or test-oracle code ($(wc -l < "$work/exe.hits") symbols):" >&2
    grep -oE "UmbraVox[A-Za-z0-9]*_($alternatives)_" "$work/exe.hits" | sort | uniq -c >&2 || true
    grep -vE "$hs_re" "$work/exe.hits" | head -10 >&2 || true
    bad=1
  fi
done
[ "$bad" -eq 0 ] || exit 1
echo "reference-crypto: OK $# executable(s) hold none of $(echo "$modules" | wc -l) reference modules and $(wc -l < "$work/oracle.syms") oracle symbols (controls found: every module in the library archive, every oracle object$([ -n "$ctlexe" ] && echo ", both kinds in $(basename "$ctlexe")"))"
