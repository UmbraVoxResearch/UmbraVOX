#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Two-way line between moderator and participant of one run, one file per message, all kept.
#   study-talk.sh RUNDIR say WHO TEXT     WHO = moderator | participant (who speaks)
#   study-talk.sh RUNDIR hear WHO [SEC]   next unheard message for WHO; waits up to SEC (default 540)
set -u
dir=$1/talk; mkdir -p "$dir"
case $2 in
say) n=$(printf %04d $(( $(find "$dir" -name '*.txt' | wc -l) + 1 )))
     printf '%s\n' "$4" > "$dir/.$n-$3"; mv "$dir/.$n-$3" "$dir/$n-$3.txt"; echo "sent $n $(date -u +%H:%M:%S)" ;;
hear) other=moderator; [ "$3" = moderator ] && other=participant
      end=$(( $(date +%s) + ${4:-540} ))
      while [ "$(date +%s)" -lt "$end" ]; do
          for f in "$dir"/*-"$other".txt; do
              [ -f "$f" ] && [ ! -e "$f.heard" ] && { : > "$f.heard"; cat "$f"; exit 0; }
          done; sleep 1
      done; echo "(nothing yet: run hear again)"; exit 1 ;;
*) exit 2 ;;
esac
