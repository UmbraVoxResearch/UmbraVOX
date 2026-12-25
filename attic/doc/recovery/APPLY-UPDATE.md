# Apply owner-approved recovery update

Full archive rooted at `.` without .git; cumulative overlay includes all recovery changes from original supplied base `a696488480dc8f8df4edf1f44aedf2f912937540`; incremental overlay applies ONLY to prior `UmbraVOX-usable-MVP-full-repo`/cumulative version with no conflicting changes. Verify SHA-256 sidecar, ensure clean checkout and compare base or reconcile newer changes. No intentional original source deletions. Preserve .git and local secrets/build artifacts; prefer overlay. Use GNU tar on Linux.

```bash
cd /path/to/UmbraVOX
git status --short
git rev-parse HEAD
git switch -c recovery/approved-mvp
tar -xzf /path/to/UmbraVOX-approved-MVP-cumulative-overlay.tar.gz -C .
git diff --stat
git diff --check
git add -A
git diff --cached --check
git commit -m "Adopt approved decentralized group MVP and full charter continuation"
git push -u origin recovery/approved-mvp
```

If already on prior recovery branch, apply incremental overlay instead; review diff before commit. Do not blindly overwrite differing local work. No production tag. Read doc/SECURE-MVP.md and hand doc/recovery/agent-prompt.md to agent. Begin actual VM validation. No release authorization inferred from owner product decisions.
