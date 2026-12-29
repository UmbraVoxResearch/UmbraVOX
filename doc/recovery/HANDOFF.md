# Handoff: current state and how to continue

For whoever continues the work, starting from a fresh clone. Every commit that changes the state (a result, a decision,
a finding, a job started or finished) updates sections 2 to 4. This page is a map, not evidence. Earlier states:
[2026-12-29](../../attic/doc/recovery/HANDOFF-2026-12-29.md) (every result since the last candidate, in detail) and
[2026-12-25](../../attic/doc/recovery/HANDOFF-2026-12-25.md).

Last updated: 2026-12-29. **Development is paused by the owner on this date.** Discussions and decisions go on; new
decisions are recorded in [OWNER-DECISIONS.md](OWNER-DECISIONS.md) and section 4. Application work starts again when the owner says so.

## 0. Start from a clean clone

1. `git clone git@github.com:UmbraVoxResearch/UmbraVOX.git`, work in that one directory on `main`: no worktrees, no branches.
2. The host needs qemu with KVM, bash, Go 1.26, qemu-img, genext2fs, tar and curl. Nothing is compiled on the host but the
   Go tool behind `./uv`, and nothing is written outside the directory (scratch in `build/test-tmp/`).
3. `./uv vm build-image` once: about 60 minutes and 82 GB free. It downloads the builder and makes the development VM.
4. `./uv build` makes the packages in `dist/`; `bash scripts/dev/run-suites.sh simple-start` shows that tests run.
5. Read, in this order: [AGENTS.md](../../AGENTS.md) (binding rules), [OWNER-DECISIONS.md](OWNER-DECISIONS.md),
   [SIMPLE-START.md](SIMPLE-START.md) (what is being built, section 7 has the order), [AGENT-PIPELINE.md](AGENT-PIPELINE.md)
   (how), [UAT-REGISTER.md](UAT-REGISTER.md) (what must be shown before the release), then sections 1 to 5 here.

Files under `build/` named in older records are local to the computer of that time. Nothing in them is needed to continue.

## 1. Lines not to cross

- Owner decisions are the owner's: never change one. Usability questions go to the owner with a table (what it is, for,
  against) and a recommendation; other technical ones are reviewed by experts, decided by the lead, recorded as L22-xx (next: L22-41)
  and reported.
- The independent review (AT-12, WP-15, MVP-11, charter stage 5) cannot be done by an AI. Signing, tagging and publishing
  are the owner's.
- Fail closed: a skip, crash, timeout or missing input is never a pass. Never relax a gate, raise the F* bound (3600 s) or
  change the RTS options to pass. Report every check as passed, failed or not run.
- A wrapper's exit code is not a result: read `build/vm-output/vm-exec.log` and `vm-exec-status`.
- No production crypto from the Haskell references. One AES-GCM code path, no AES-NI, cpuid or AVX. Generated and
  extracted C is never edited by hand. F* specifications change only with the owner's approval and an expert review.
- Commits: identity `cyanitol <gitnoreply@cyanitol.com>`, prefix feat/fix/proof/test/docs/infra/chore, no attribution line, explicit
  paths, the staged list checked in a separate step, security fixes with Finding/Vulnerability/Fix/Verified. Push to `main`, then
  compare `git rev-parse HEAD` with `git ls-remote origin main`. Never commit while `./uv build` runs.
- Nobody's provider, address, name or passphrase goes into the repository. Other people's processes and files on a shared
  computer are left alone.

## 2. State

**Finish line (D22-46):** a release candidate with all features built, every check and installed-program test passed, the
reviewer packages prepared, everything pushed.

**Last fully gated commit: 36d8bcdc** (2026-12-25). It is older than the simple start. `main` has had parts of the checks since:

| Check | Last passed on | State now |
|---|---|---|
| Affected suites, six fast checks, Go tests | every commit | passed on the present commit; the package build is **not run** on it (section 3) |
| Full `./uv test` (13 shards), strict profile | the code of f9cc3c49 (2026-12-29) | **not run** since |
| Full `./uv verify` | 36d8bcdc | not run; `Spec.PQRatchet`, `Spec.PQRatchetKAT`, `Spec.DoubleRatchet` passed on their own on facdae6e |
| Lab, 15 scenarios | f9cc3c49 to a73effcd, on different commits | `uat-relay` passed on 03cd0d37; `nat` and `two-helpers`: section 3; the others not run since |
| Lab `all-servers-gone` (8 to 9 hours) | **never completed** | stopped on purpose twice, without a failure so far |
| `./uv vm distro`, `oracle-assurance`, `./uv dist reproducible`, `./uv release secure-mvp` | 36d8bcdc | not run |
| Real terminals, a real Tor, real routers, a phone's camera | never | not run |

**The plan's steps** ([SIMPLE-START.md](SIMPLE-START.md) section 7):

| Step | State |
|---|---|
| 1 simple start with one relay | built; the owner has not tried it yet |
| 2 everybody helps ([STEP-2.md](STEP-2.md)) | parts A to F built; G (opening the router's port) waits for a trial on real routers ([LINE-TRIALS.md](LINE-TRIALS.md)) |
| 3 SOCKS5 proxy, continuous post-quantum renewal ([PQ-RATCHET.md](PQ-RATCHET.md)) | built (Q1 to Q4, Q6); Q5, Q7, Q8 open |
| 4 two relays in a row ([TWO-RELAYS.md](TWO-RELAYS.md)) | built. Left out: refusing a target that failed three times, PUBLISH through two relays |
| 5 always-on delay, "More privacy" | **drafted, not compiled**: [step-5/](step-5/README.md) |
| 6 remaining screens | title sign, star in the list, texts of an interrupted chat are in; the rest in section 4 |

## 3. Results of the present commit

Commit d406f164 of 2026-12-29; later commits up to the pause change only documents:

| Check | Result |
|---|---|
| Suites `app-startup`, `composer`, `simple-start`, `tui-screens`, `relay-pick`, `own-relay` | passed on the committed code |
| Suites `cover`, `tui-redraw` | passed before the last change (`App/PasteField.hs`) |
| `keep-session`, `ux-contract`, `tui-delivery`, `tui-actions`, `tui-input`, `tui-render`, `card-live`, `relay-pick`, `reach-mode` and five `tui-sim-*` suites | passed earlier the same day, before the last corrections of tests and `App/PasteField.hs` |
| Six fast checks, Go tests | passed on the committed code; three document files changed after them |
| `./uv build` (the package) | **not finished:** stopped on purpose on a very busy computer. The program and the tests compiled without warnings for the suites. Run it first when work starts again |
| Lab `two-helpers`, `nat` | **not run yet on it.** On 03cd0d37 both went through two relays and then failed in the harness (95 passed, 2 failed; 189 passed, 1 failed): a counter looked where no packet of a client behind NAT passes, and `c1` had another chat open than the one written to. Both corrected |

Fixed on the way: an entry code with three helpers of one network, of which two are kept, never said that none can be reached.

## 4. Next, in order

**Decided on 2026-12-29:** joining the steady traffic within limits (D25-105), a stalled renewal after the MVP (D25-106), no hidden
online status (D25-107), with the conditions of L22-40. Background: [MODIFIED-APP-REVIEW.md](MODIFIED-APP-REVIEW.md).

**Open questions to the owner**, left open on purpose on 2026-12-29. Do not build either before an answer.

| Question | Choices | For and against |
|---|---|---|
| **A flood of messages** from an accepted contact | **Slow down, then hold** (recommended by the reviewer and the lead): a burst at once, then a few frames a second; at the limit our app asks the sender's app to hold and goes on reading. An honest app keeps its texts and says "NAME's app says it takes no more messages for now. Yours are waiting." Texts under way are taken up to a margin (about 64); beyond it the chat closes and stays held, also across reconnects, until Show more, End Chat or Block | nothing is lost with an honest app, the connection and the steady pace go on; one more control message; Show more tells the sender that the user acted |
| | **Keep the newest lines**, with a note (in the draft) | simple, tells the sender nothing; unread older lines can disappear |
| **The pace of "More privacy"** | measure first; one frame each 5 s is 8.6 MB a day one way for a chat and 34 MB counted at each helper, each 10 s half | |

Never stop reading a connection to slow a sender: our own keepalive would then end it after 45 s, confirmations and renewal pieces
behind the texts would be held up, and texts under way would end as "delivery unknown".

**Work, in this order:**

0. `bash scripts/dev/fast-checks.sh --build`, then `bash scripts/dev/lab.sh two-helpers nat`; write the results into section 3.
1. **Faults a contact with a modified app can use now** (review P1 to P4, checked in the code; the fixes are part of the step 5
   draft, because its one writer for each chat removes the first):
   P1 a contact that sends and never reads makes the next Enter freeze the whole program; P2 one thread for every ping; P3
   nothing limits what an accepted contact makes us hold; P4 repeated notices rewrite the store each time. **Do this first.**
   P6 (a relay notice may name an address in the local network): see the draft's notes.
2. **Step 5** from [step-5/](step-5/README.md): merge the draft, compile, suites (`pacing`, `tui-delivery`, `tui-send-failure`, `tui-actions`,
   `contacts-manage`, `keep-session`, `reach-mode`), review, commit. Then the screen "More privacy" (D25-73), and measure. Say "steady" only of a
   direction that was measured.
3. **Rest of step 6:** "End Chat" (D25-103); "Ask me first" off for several people with 10 people and 7 days (D25-67, D25-102);
   messages that wait until the contact is back; nearby and hotspot without the Internet; a connection layer that states
   speed, message size and limits (D25-90); removal of settings and screens the simple start replaced (Add Contact, Share My Card);
   help. A first-start line that the identity lives in one file, two message types reserved for a later mailbox
   ([feature review](FEATURE-REVIEW-2026-12-28.md)).
4. **Renewal:** Q5 (heal, size and mutation tests), Q7 (two silent hours, frame sizes at the relay), Q8 (adversarial review).
5. **Reviews with fixes (D25-51 to D25-53):** adversarial review of everything since 36d8bcdc; UI/UX review of every screen and
   task, also in real terminals (Xvfb with xdotool) and on the bare console, in a test image not yet written.
6. `all-servers-gone`, once steps 5 and 6 are in.
7. **Candidate:** `bash scripts/agent-pipeline/gates.sh`, every lab scenario, `./uv vm distro`, `./uv verify`, `./uv check oracle-assurance`,
   `./uv dist reproducible`, `./uv release secure-mvp`, all on one commit; a full build from a clean clone; the table of UAT-REGISTER.md.

**For the owner:** try the first version; scan a QR code with a phone; the trials of LINE-TRIALS.md; run the first helper
([RUN-A-HELPER.md](../RUN-A-HELPER.md)); look over L22-08 onward; an independent build with the same digest (UAT-32); a new builder seed;
the outside reviews; approve, sign, publish; a study with people. Suggested condition for the release: three helpers under
different operators.

**After the MVP:** trial on Android and Windows (D25-23), moving run-time code out of `UmbraVox.TUI`, offline delivery with history and
export, introductions, restarting a chat whose renewal is stalled (D25-106), a phone app with Bluetooth, groups, files ([POST-MVP.md](POST-MVP.md)).

**Known and open, small:** [TODO.txt](../TODO.txt), and: the page can say "cannot be reached" for up to half an hour after several
restarts; helpers come back 10 to 60 minutes after a restart; a helper takes a changed list only at its next start; the
headless program does not help; Lock and Quit's bound of 3 s is not timed by a test; `Spec.SessionState` never described the
stored format; the ordinary random draw is still used for ephemerals of the relay, Noise and stealth layers, the bridge
ratchet and group sender keys; the helper's child process has no sandbox (A133). **Unexplained:** the guest VM died four times during a full
`./uv test`, in shard `tui-tools`, under high load; each counted as a failed run.

## 5. Recipes

| Task | Command (from the repository root) |
|---|---|
| Suites (names in `test/Main.hs`) | `bash scripts/dev/run-suites.sh SUITE ...` |
| Six quick checks; with a build | `bash scripts/dev/fast-checks.sh`; `... --build` |
| Go tools: format, vet, tests | `bash scripts/dev/go-tests.sh`. No `./uv` command runs them: before every commit that touches `tools/`, a text the lab waits for, or the user guide |
| Lab scenarios on the package of HEAD | `bash scripts/dev/lab.sh two-helpers nat` (commit first; about 30 to 60 minutes for each) |
| Full gates | `bash scripts/agent-pipeline/gates.sh`; verdict in `build/test-tmp/goose/gates-result.txt` |
| Any command in the VM | `./uv exec -- "one quoted string"`; output for the host goes to `/output/` = `build/vm-output/` |

One VM job at a time: `./uv` also locks the checkout for the checks. The size of the guest is set with `UMBRAVOX_VM_MEM_MB` and
`UMBRAVOX_VM_CORES`. Do not change the tree while a job copies it.

**The F\* gate on named modules** (F* stops at the first failing declaration of a module):

```bash
cd /work/umbravox && cabal run -v0 fstar-verify -- Spec.X Impl.Y > /output/fgate.log 2>&1
# full F* log of a module: test/evidence/formal-proofs/fstar/_output/fstar-verify-<Mod_Name>.log
```

**After changing an F\* module that an extraction hashes:** `./uv exec -- bash scripts/fstar-extract.sh`, then `... --check`; copy
`csrc/extracted/MANIFEST.txt` back (only the source hash changes when the C is identical); `./uv check extracted-drift`.
`./uv check assurance` compares commit times: run it again after committing a crypto change.

**The renewal against its independent check program:** `./uv exec -- bash scripts/dev/pq-cross-check.sh`. The recorded values of
`Spec.PQRatchetKAT` are written by `fstar-eval --write-pq-kat`.

## 6. Pitfalls

- Lines at most 120 characters, also in tests; complexity at most 8 for Haskell and Go; any GHC warning fails the build.
- A complexity failure can be a compile failure: read its log.
- After a failed test build the former `umbravox-test` still exists: read the build line before any suite line.
- `cabal build -v0` hides warnings.
- The test VM has no network but loopback. The app then does not count a failed try against a helper; a test that needs it sets
  `cfgNetworkAssumed`. The app gives each helper of a code five minutes; tests move the clock.
- Tests wait for an event with a limit, never a fixed time. Look at the load of the computer before reading a timing failure.
- Clients behind a NAT of the lab sit in their own network namespace: count their packets at the NAT's outside
  (`testnet.OutsidePort`). Chats come back by themselves, so a scenario must open the chat it writes in.
- Stopping `umbravox-vm` with `kill` leaves its QEMU running; find it by the overlay path of this checkout.
- A host deadline that ends a VM is "not run" for what it cut off, never a pass.
