# Step 5, draft: one writer for each chat, limits against a hostile contact, "More privacy"

**Not compiled, not tested, not reviewed by the lead.** Nothing of it is in the program.

| File | Content |
|---|---|
| [DESIGN.md](DESIGN.md) | what it should do, what it cannot do, the computed load |
| [NOTES.md](NOTES.md) | the author's notes: who writes to a connection, which line breaks which test, choices, what is missing |
| `more-privacy.patch` | the code (about 1900 new lines, 40 files), against the commit that added this folder |
| [../MODIFIED-APP-REVIEW.md](../MODIFIED-APP-REVIEW.md) | the expert review whose faults P1 to P4, P6 and S1 to S6 it answers |

## Continue

1. `git apply --check doc/recovery/step-5/more-privacy.patch`, then without `--check`. On a later commit use `git apply --3way`.
2. `bash scripts/dev/run-suites.sh modified-app pacing tui-delivery tui-send-failure tui-actions contacts-manage keep-session
   identity-store hardening-tcp helping reach-mode`; correct what does not compile; `bash scripts/dev/fast-checks.sh`.
3. Review the whole difference: this is the path of every message. Break each line named in NOTES.md once and see its test fail.
4. Bring it in line with the decisions: joining within limits (D25-105 and L22-40; `PaceJoin.joinPermit`); **remove** the hidden
   online status (D25-107: `App/Presence.hs`, `obHidden`, the "?" mark in `Render.hs`, `unknownWaitingLine`). The reaction to a flood is
   still open (HANDOFF.md, section 4); the draft drops the oldest lines (`HistoryLimit.dropOldest`).
5. Close what the notes leave open: local addresses in presence records and cards; names resolved by a proxy; refusing to join when the
   helper's allowance does not carry it.
6. Commit as `fix(...)` with Finding/Vulnerability/Fix/Verified, delete this folder, update HANDOFF.md and the threat model.
