#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Ask the running study lab (./uv vm testnet study) to do one thing on one
# client and print the answer. It sends only the actions listed below; the
# lab runs no command of the caller's. Exit 0: done; 1: refused or failed;
# 2: wrong use; 3: the lab is not running.
#
#   study.sh p1|q1|q2 screen
#   study.sh p1|q1|q2 type TEXT          literal text, no Enter
#   study.sh p1|q1|q2 key NAME...        enter esc tab shift-tab up down left right
#                                        f1..f10 ctrl-a..ctrl-z backspace delete
#                                        home end pgup pgdn space
#   study.sh p1|q1|q2 paste TEXT         bracketed paste
#   study.sh p1|q1|q2 paste-file home/NAME | shared/NAME
#   study.sh p1|q1|q2 paste-clipboard    what the app last copied
#   study.sh p1|q1|q2 clipboard
#   study.sh p1|q1|q2 click COL ROW      as numbered by screen
#   study.sh p1|q1|q2 wait SECONDS       until the screen changes
#   study.sh p1|q1|q2 relaunch           quit the app and start it again
#   study.sh p1|q1|q2 resize COLS ROWS
#   study.sh p1|q1|q2 ls home|shared
#   study.sh p1|q1|q2 cat FOLDER/NAME
# Moderator only:
#   study.sh CLIENT put FOLDER/NAME TEXT
#   study.sh CLIENT copy FOLDER/NAME TOCLIENT     into TOCLIENT's home
#   study.sh q1|q2 persona NAME          another partner identity
#   study.sh q1|q2 net up|down
#   study.sh lab cut|uncut               direct path between p1 and q1
#   study.sh lab stop                    end the run
set -u
root=$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd) || exit 2
dir=${STUDY_RPC_DIR:-$root/build/vm-output/testnet/study/rpc}

die() { echo "study.sh: $2" >&2; exit "$1"; }
running() {
    [ -f "$dir/alive" ] && [ $(( $(date +%s) - $(stat -c %Y "$dir/alive") )) -le 10 ]
}

[ $# -ge 2 ] || die 2 "use: study.sh CLIENT ACTION [ARGS] (see the script's header)"
client=$1
shift
case $client in p1|q1|q2|lab) ;; *) die 2 "unknown client '$client' (p1, q1, q2, lab)" ;; esac
case $client:$1 in
    lab:cut|lab:uncut|lab:stop) ;;
    lab:*) die 2 "unknown lab action '$1' (cut, uncut, stop)" ;;
    *:screen|*:type|*:key|*:paste|*:paste-file|*:paste-clipboard|*:clipboard) ;;
    *:click|*:wait|*:relaunch|*:resize|*:ls|*:cat|*:put|*:copy|*:persona|*:net) ;;
    *) die 2 "unknown action '$1'" ;;
esac
running || die 3 "the study lab is not running (no heartbeat in $dir)"
if [ "$client:$1" = lab:stop ]; then
    : > "$dir/stop" || die 1 "cannot write the stop file"
    echo "stopping"
    exit 0
fi
q=$dir/$client
id=$(date +%s%N)-$$
printf '%s\0' "$@" > "$q/$id.tmp" && mv "$q/$id.tmp" "$q/$id.req" || die 1 "cannot write the request"
end=$(( $(date +%s) + ${STUDY_TIMEOUT:-900} ))
while [ ! -f "$q/$id.resp" ]; do
    running || die 3 "the study lab stopped before it answered"
    [ "$(date +%s)" -lt "$end" ] || die 1 "no answer in time"
    sleep 0.2
done
status=$(head -n 1 "$q/$id.resp")
tail -n +2 "$q/$id.resp"
rm -f "$q/$id.resp"
[ "$status" = OK ]
