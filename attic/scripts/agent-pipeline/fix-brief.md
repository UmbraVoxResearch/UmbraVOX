# goose task: fix failing checks or review findings (no full gates, no commit)
Read and obey build/test-tmp/goose/RULES.md (do NOT run full build/test/check; do NOT commit).
Failures: build/test-tmp/goose/gates-fail.txt (if present: the full gates of the unpushed batch,
`git log origin/main..HEAD` plus any uncommitted change) and BLOCKING findings in
build/test-tmp/goose/review.md (if present). Find the root cause and fix it in the working tree;
never weaken or skip a test. Re-run only the affected suites (or devbuild) with one blocking wait.
Append what you fixed and the suites you ran to build/test-tmp/goose/pkg-report.md (create it if
missing). If you cannot fix it, write build/test-tmp/goose/BLOCKED.md with the reason. Then stop.
