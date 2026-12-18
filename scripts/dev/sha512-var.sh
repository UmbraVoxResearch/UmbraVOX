#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Diagnostic (not the gate): check only Spec.SHA512.schedule_low_words_spec
# (--admit_except; "full:<v>" checks the whole module, 3600 s) in each variant file under build/test-tmp/sha512-var/,
# 600 s each, with the gate's Z3 (no soft bound).
cd /work/umbravox || exit 2
src=test/evidence/formal-proofs/fstar
u=$(dirname $(readlink -f $(command -v fstar.exe)))/../lib/fstar/ulib
O=/output/sha512-var; rm -rf "$O"; mkdir -p "$O"
for a in "$@"; do
  case "$a" in full:*) v=${a#full:}; adm=(); lim=3600;; *) v=$a; adm=(--admit_except 'Spec.SHA512.schedule_low_words_spec'); lim=600;; esac
  d=/tmp/var-$v; rm -rf $d; mkdir -p $d; cp $src/*.fst $src/*.fsti $d/ 2>/dev/null
  cp build/test-tmp/sha512-var/$v.fst $d/Spec.SHA512.fst
  s=$(date +%s)
  (cd $d && timeout $lim fstar.exe --include "$u" --include . --odir /tmp/o-$v --cache_dir /tmp/c-$v \
     --query_stats "${adm[@]}" Spec.SHA512.fst) > "$O/$v.log" 2>&1
  rc=$?
  echo "VAR $v rc=$rc secs=$(( $(date +%s)-s )) ok=$(grep -ac 'Query-stats.*succeeded' $O/$v.log) failed=$(grep -ac 'Query-stats.*failed' $O/$v.log) $(grep -a 'Verified module' $O/$v.log)"
  grep -a "Query-stats" "$O/$v.log" | sed -E 's/\t/ /g' | cut -c1-170 | head -10
  grep -aE "^\* Error" -A2 "$O/$v.log" | head -6
done
