#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Survey (not a gate): each module ($@) with a 120 s soft Z3 bound per query,
# so every slow declaration shows as a failure; SURVEY_SECS bounds each module.
cd /work/umbravox/test/evidence/formal-proofs/fstar || exit 2
O=/output/survey-many; rm -rf "$O"; mkdir -p "$O"
u=$(dirname $(readlink -f $(command -v fstar.exe)))/../lib/fstar/ulib
for M in "$@"; do
  s=$(date +%s)
  timeout ${SURVEY_SECS:-1500} fstar.exe --include "$u" --include . --odir /tmp/o --cache_dir /tmp/c \
    --z3cliopt -t:120000 --query_stats --timing $M.fst > "$O/$M.log" 2>&1
  rc=$?
  L="$O/$M.log"
  echo "SURVEY $M rc=$rc secs=$(( $(date +%s)-s )) ok=$(grep -ac 'Query-stats.*succeeded' $L) failed=$(grep -ac 'Query-stats.*failed' $L) $(grep -a 'Verified module: '$M'$' $L)"
  grep -aE "Query-stats.*failed" "$L" | sed -E 's/\t/ /g' | cut -c1-170 | head -12
  grep -aE "^\* Error" -A2 "$L" | head -20 | cut -c1-200
  grep -a "$M\..*profiled.*process_one_decl" "$L" | awk '{n=$(NF-1); if (n+0>20000) print}' | cut -c1-120
done
