# SPDX-License-Identifier: Apache-2.0
# Shared functions of the goose lane drivers (doc/recovery/AGENT-PIPELINE.md). Sourced with G and P set,
# from the lane's checkout root. Models: z.ai GLM-5.4 implements, fixes and reviews; GLM-5.3-flash commits.
log() { echo "driver $(date +%F' '%T): $*"; }
run() { local t; t=$(date +%m%d-%H%M%S); log "goose $1 ($3, $4)"
  GOOSE_THINKING_EFFORT=$4 goose run --provider $2 --model $3 -i "$P/$5" --name "uv-$1-$t" \
    --max-turns "${6:-400}" > "$G/log-$1-$t.txt" 2>&1; }
big()   { run "$1" zai_coding_plan glm-5.4 high "$2"; }
small() { run "$1" zai_coding_plan glm-5.3-flash low "$2" 80; }
blocked() { [ -e "$G/BLOCKED.md" ] && { log "BLOCKED: $(head -3 "$G/BLOCKED.md" | tr '\n' ' ')"; exit 1; }; }
clean() { [ -z "$(git status --porcelain)" ]; }
stop() { echo "$1" > "$G/BLOCKED.md"; blocked; }
# Wait for a goose run started outside the driver (pattern in build/test-tmp/goose/vm-wait-for of the
# main checkout), e.g. one begun with an older brief.
waitfor() { local f="$1/build/test-tmp/goose/vm-wait-for"
  while [ -s "$f" ] && pgrep -f "$(cat "$f")" >/dev/null; do sleep 60; done; }
review() { for r in 1 2; do rm -f "$G/review.md"; run review zai_coding_plan glm-5.4 medium review-brief.md 120; blocked
  head -1 "$G/review.md" 2>/dev/null | grep -q "^BLOCKING: none" && { log "review clean"; return 0; }
  log "review: $(head -1 "$G/review.md" 2>/dev/null)"; rm -f "$G/gates-fail.txt"; big fix fix-brief.md; blocked; done
  stop "review still blocking after 2 rounds"; }
commit() { local before; before=$(git rev-parse HEAD); small commit commit-brief.md
  [ "$(git rev-parse HEAD)" != "$before" ] && clean \
    || stop "local commit incomplete: HEAD $(git rev-parse --short HEAD), $(git status --porcelain | wc -l) files dirty"
  log "committed: $(git log --oneline -1)"; }
adopt_report() { [ -e "$G/pkg-report.md" ] && return 0; local r
  r=$(ls -t "$G"/*-report.md 2>/dev/null | grep -v -e '/report-' -e 'phase0' | head -1)
  [ -n "$r" ] && cp "$r" "$G/pkg-report.md"; return 0; }
