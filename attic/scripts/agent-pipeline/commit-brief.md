# goose task: commit the checked change locally (do NOT push)
Read only the "Commit and push" section of build/test-tmp/goose/RULES.md and follow steps 1-4 and 6.
Do NOT push (step 5): the driver pushes a batch of commits only after the full gates pass on it.
The package's own checks passed (pkg-report.md) and review.md has `BLOCKING: none`.
Stage the files of `git status` that belong to the change (never build/, dist/, .t09-scratch/).
Message: from build/test-tmp/goose/pkg-report.md (or the newest *-report.md): prefix, a subject line,
a short body, the checks run on this tree (devbuild, the named suites with pass counts, complexity),
the line "Full gates: run on the batch before push", wire values open for T01/T03, and
Finding/Vulnerability/Fix/Verified blocks for security fixes. Then append the commit id to
pkg-report.md, rename pkg-report.md to report-<commit>.md, delete review.md, and stop.
