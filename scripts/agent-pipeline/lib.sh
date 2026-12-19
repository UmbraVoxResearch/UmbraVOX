# SPDX-License-Identifier: Apache-2.0
# Shared functions of the goose lane drivers (doc/recovery/AGENT-PIPELINE.md). Sourced with G and P set,
# from the lane's checkout root. Models: z.ai GLM-5.4 implements, fixes and reviews; GLM-5.3-flash commits.
log() { echo "driver $(date +%F' '%T): $*"; }
# A run that ends on a provider error (z.ai stream/network error, rate limit, 5xx) is started again,
# up to 4 tries 2 min apart; the briefs continue an unfinished change found in the tree.
provider_err='Network error|Please resend your message|Stream decode error|rate limit|status(: | code )(429|5[0-9][0-9])'
run() { local t try; for try in 1 2 3 4; do t=$(date +%m%d-%H%M%S); log "goose $1 ($3, $4) try $try"
  GOOSE_THINKING_EFFORT=$4 goose run --provider $2 --model $3 -i "$P/$5" --name "uv-$1-$t" \
    --max-turns "${6:-400}" > "$G/log-$1-$t.txt" 2>&1
  tail -c 4000 "$G/log-$1-$t.txt" | grep -qE "$provider_err" || return 0
  log "goose $1 ended on a provider error; retry in 2 min"; sleep 120; done
  stop "goose $1 failed on provider errors 4 times ($G/log-$1-$t.txt)"; }
big()   { run "$1" zai_coding_plan glm-5.4 high "$2"; }
small() { run "$1" zai_coding_plan glm-5.3-flash low "$2" 80; }
blocked() { [ -e "$G/BLOCKED.md" ] && { log "BLOCKED: $(head -3 "$G/BLOCKED.md" | tr '\n' ' ')"; exit 1; }; }
clean() { [ -z "$(git status --porcelain)" ]; }
stop() { echo "$1" > "$G/BLOCKED.md"; blocked; }
# Wait for a goose run started outside the driver (pattern in build/test-tmp/goose/vm-wait-for of the
# main checkout), e.g. one begun with an older brief. Anchored: a crashed run leaves wrapper shells
# holding its command line (2026-12-18).
waitfor() { local f="$1/build/test-tmp/goose/vm-wait-for"
  while [ -s "$f" ] && pgrep -f "^$(cat "$f")" >/dev/null; do sleep 60; done; }
# Every fix is reviewed: up to 3 reviews with 2 fixes between them (2026-12-19: the old loop stopped
# after a second fix that was never reviewed).
review() { for r in 1 2 3; do rm -f "$G/review.md"; run review zai_coding_plan glm-5.4 medium review-brief.md 120; blocked
  head -1 "$G/review.md" 2>/dev/null | grep -q "^BLOCKING: none" && { log "review clean"; return 0; }
  log "review: $(head -1 "$G/review.md" 2>/dev/null)"; [ $r = 3 ] && break
  rm -f "$G/gates-fail.txt"; big fix fix-brief.md; blocked; done
  stop "review still blocking after 2 fixes (3 reviews)"; }
commit() { local before; before=$(git rev-parse HEAD); small commit commit-brief.md
  [ "$(git rev-parse HEAD)" != "$before" ] && clean \
    || stop "local commit incomplete: HEAD $(git rev-parse --short HEAD), $(git status --porcelain | wc -l) files dirty"
  log "committed: $(git log --oneline -1)"; }
adopt_report() { [ -e "$G/pkg-report.md" ] && return 0; local r
  r=$(ls -t "$G"/*-report.md 2>/dev/null | grep -v -e '/report-' -e 'phase0' | head -1)
  [ -n "$r" ] && cp "$r" "$G/pkg-report.md"; return 0; }
