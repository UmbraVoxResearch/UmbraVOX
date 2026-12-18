# goose task: review the uncommitted change (read-only)
Do not edit any file except build/test-tmp/goose/review.md. Do not run ./uv. Read
build/test-tmp/goose/RULES.md and build/test-tmp/goose/pkg-report.md, then review `git diff HEAD` and the
untracked files of `git status` for: correctness bugs, security/authorization bypasses (fail-open
paths, a stranger or pending contact reaching a session, secrets in logs), tests that were weakened or
do not test what they claim, RULES.md violations, docs claiming results not in the reports.
Write review.md: first line exactly `BLOCKING: none` or `BLOCKING: <n>`, then each finding with
file:line, why, and the fix. Only real defects are blocking; style is not. Then stop.
