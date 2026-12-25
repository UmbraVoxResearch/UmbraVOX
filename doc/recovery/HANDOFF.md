# Handoff — current state and how to continue (living document)

> **Owner amendment 2026-12-18 — MVP-S01–S12 and MVP-BUILD-01:** The first production MVP is Linux x86-64 terminal, live one-to-one text, locally generated identity, accepted/pinned contacts with separate optional independent verification, unified signed card/QR/link and explicit requests, reciprocal discovery, opt-in LAN/DHT, automatic permitted direct/relay, simple settings, replaceable signed bootstrap and no central registry. Normal product builds must generate validated distributables for every supported target in repository-root `dist/`, without automatically publishing. The later decisions supersede conflicting earlier first-MVP UX/authorization instructions; D06-C, prior technical/assurance rules, deferred scope and all original charter goals remain.  [Binding execution plan](FINISH-PRODUCTION-MVP.md). Existing technical/historical content below is retained; it is not evidence of new implementation.

**Keep this file current.** Any agent that changes the state of the work
(a commit, a decision, a job started or finished, a finding) updates the
"State" and "Next" sections in the same commit. Another agent must be
able to continue from a clean checkout with this file alone, plus the
documents it points to. It is a map, not evidence: evidence lives in
`doc/recovery/MVP-IMPLEMENTATION-STATUS.md`, `doc/TODO.txt`,
`doc/assurance-matrix.md` and the commit messages.

Last updated: 2026-12-25 02:55 (first usability session found gaps; 7f4af713 is NOT the candidate any more).

## 0. Read first, in this order

1. `AGENTS.md`: build rules (everything through `./uv`, never on the host;
   one VM job per checkout; a second job runs in a second worktree).
2. `doc/SECURE-MVP.md` and `doc/recovery/OWNER-DECISIONS.md`: what is
   approved. The decisions of 2026-12-15 are D06-C, S1/S2, T13, T14, T15,
   "M36E.2a, process dumpability, VM scheduling" and "F* gate scope"; of
   2026-12-16, "Test shards, suite scope and DNS bootstrap".
3. `doc/TODO.txt`, the open items of the first 360 lines (MVP work).
4. `doc/recovery/MVP-09-ACCEPTANCE-REGISTER.md` (AT-01 to AT-16) and
   `doc/recovery/EXECUTION-AND-ACCEPTANCE.md` (acceptance matrix).
5. This file, section 3, for the next actions.
6. `doc/recovery/AGENT-PIPELINE.md`: how the work is run since 2026-12-18
   (goose lanes A and B, fast checks per package, full gates per batch before
   push, `scripts/agent-pipeline/`, helpers in `scripts/dev/`).

## 1. Lines not to cross

- Owner decisions are the owner's: never change one. New questions until the release candidate: several expert
  agents review, the lead decides, records them apart from the owner's (L22-xx) and reports them (D22-37).
- The independent review (AT-12, WP-15, MVP-11, charter stage 5) cannot be
  done by an AI.
- Fail closed: a skip, crash, timeout or missing input is never a pass;
  never relax a gate, raise the F* per-module bound (3600 s) or change the
  RTS options to pass.
- A wrapper's exit code is not a result: read
  `build/vm-output/vm-exec.log` and `vm-exec-status`. Report every check as
  passed, failed (with its lines) or not run. Never write "verified" for
  something that was not run.
- No production crypto from the Haskell references (they are oracles;
  `./uv check mvp-reachability` enforces it). T09: one AES-GCM code path, no
  AES-NI/cpuid/AVX.
- Never hand-edit generated or extracted C: fix CryptoGen or the F* source
  and regenerate.
- Commits: identity `cyanitol <gitnoreply@cyanitol.com>`, prefix
  feat/fix/proof/test/docs/infra/chore, no Co-Authored-By, explicit paths
  only (check `git diff --cached --name-only` before committing), security
  fixes carry Finding/Vulnerability/Fix/Verified. Push to `main` with the
  repository's deploy key, then confirm `git rev-parse HEAD origin/main`.
- Nothing is written outside the project directory (scratch in
  `build/test-tmp/` or an excluded scratch directory).

## 2. State (existing baseline, with 2026-12-18 amendment)

**Latest owner direction:** MVP-S01–S12 and MVP-BUILD-01 approved (2026-12-18). New work UVS-00–11, UVS-BUILD-01 and UAT-01–33 OPEN except as stated below. Static WF-01..10 documented in FINISH-PRODUCTION-MVP.md. Preserve all previous results as historical candidate evidence; current required gates must re-run on exact candidate.

**Update 2026-12-24 00:15 (goes before the entries below where they differ):**

- `origin/main` = 12414a4d, full gates passed 2026-12-23 23:33. It holds the whole batch of the next entry.
- Test network on the package of 12414a4d (sha256 `fde663fc...2dd7`, clean tree): `uat` 154 of 154 steps, `manual` 64 of
  64. A105 is confirmed fixed on the installed app. `uat-relay` passed all
  95 steps on its first run. Steps for identity reset, pasting and a capture of the relay's
  link were added since: `uat-relay` passed 110 of 110 on 01561f9c; on 84d67edd `uat` passed 327 of 327 and
  the new `uat-crash` 89 of 89.
- **Owner, 2026-12-24: no new features, so merge, test and push, then ONE lane.** Lanes A, C, D, E and F finish the job
  they have, deliver and stop; B has stopped. Everything is combined on `lead`, gated once and pushed. After that one lane
  does, in this order: `uat-power` (red without the save fix, then green), the installed-app steps of group 3 in
  UAT-CLOSEOUT.md, the full `./uv verify`, the reviewer documents, then the candidate runs.
- No claim is without a test any more (UAT-18 3-, UAT-21 2+, UAT-26 3- closed). UAT-01 7- is done: a reseed that failed could be forgotten (A106), fixed.
- `manifest` passed all 77 steps, `nat` all 90 and `dht` all 122 on 9cc0bceb. Lane E's tests (2026-12-24)
  closed 26 of the 48 partly covered claims; `uat-power` and the new steps and cases 18 more; 3 are left, sorted in [UAT-CLOSEOUT.md](UAT-CLOSEOUT.md), most of them
  needing a suite case. Lane E's suite tests found no product fault. All lanes are finished and
  combined; **62203d82 passed the full gates 2026-12-24 14:30 and is on `main`**. The single lane works now: `uat-power` is done;
  45542030 holds new installed-app steps for group 3. On it (package `9d97bcfb...2c37`, the same digest from two
  checkouts): manual 88, lan 49, uat 338, uat-relay 118, nat 176 and dht 155, all passed; `manifest` 91 of 92.
- **Product fault found by `manifest`:** a starting node that does not answer the first maintenance round is evicted and
  never tried again, so an app started without network stays "Joining" until it is restarted. Fixed: the
  starting nodes go in again when no dialable node is left, and "Joined" needs an answer (`dht-service`, `privacy-dialog`, red
  first; strict suites green). `manifest`: 92 of 92 on c30ff5dd.
  Four of the last 8 claims are closed by suite cases.
- **Second product fault, from the review of UAT-14 5-:** the Find Nearby consent was one switch for every network, against
  D02-B: after a start or unlock the app announced itself on any network, a VPN too. Decided as L22-17 and fixed in
  714a1308 (affected suites and strict pass). UAT-02 1+ and 23 2+ went back to PARTLY; the last installed-app
  steps passed on da4af668 (`manual` 98, `nat` 190, `journeys` 128), so only the 3 claims of this fault were left (closed below). **The complete `./uv verify` passed 2026-12-24 on
  45542030: 56 of 56 modules, one run, one tree** (no proof or csrc file changed since); the reviewer documents say so.
- **All work is in `main` (owner, 2026-12-24 evening): "All further completion work should be in main."** No lane or
  `wip/` branches any more; every finished change is committed and pushed to `main`, and the full gates run on `main`.
  So `main` can be ahead of its last full gate run: **last fully gated commit 7f4af713** (2026-12-25 01:35:
  13 of 13 shards, strict, check and sbom passed). **It was the first candidate and is
  not the final one** (next entry). For the next one, in this order, on exactly one
  commit: all 11 scenarios, `./uv vm distro`, `./uv dist reproducible`, `./uv release secure-mvp`, the agent usability
  run ([UX-STUDY-LAB.md](UX-STUDY-LAB.md)), then "Candidate commit" in doc/review 01 to 08. Any product change makes
  a new candidate, and all of this runs again.
- **Results on 7f4af713** (package `57cfd5fc...e1a6`, the same digest from three checkouts): `uat` 338, `journeys` 128,
  `nearby` 159, `manifest` 92, `dht` 155, `uat-relay` 130, `manual` 98, `lan` 49 and the Debian check passed. `nat` 173 of
  174: a product fault (the status stays "Waiting for their app to confirm" when another chat is selected). `uat-crash`
  and `uat-power` stopped at an outdated text of the test. The fix is on `main` (2026-12-25): the status line
  names whom it waits for ("Waiting for <id> to confirm") and is replaced when that person's app confirms, whichever
  chat is selected. With it 9 affected suites, the strict build, `nat` 190, `uat-power` 99 and `uat-crash` 89 passed.
- **Agent usability run, session 1 (mouse first), started 2026-12-25 02:30.** Findings so far: conversations are listed by
  network address and messages come from "Peer" although the contact's name is stored; the side panel's Rename lasts for
  one run; the first main screen says "Listener already running on 7853"; an incoming request shows no name
  (L22-22, threat A110, contract point CR4 back to PARTLY). In work in `build/worktrees/fix`: first `names.patch` (display
  only), then L22-22 (new payload UVDN). Session material: [usability-run/](usability-run/) and
  `scripts/dev/study-talk.sh`; the talk, screens and sheet of the session are in `lead/build/test-tmp/ur/run1/`.
  At 03:22: A1 to A4, B1a to B1c and B2 ended. The participant found the wrong safety number read out for Dana and left
  Dana unverified; but a chat made through Find Nearby and the request from Alex showed no name either.
- **Names fix, 2026-12-25 03:22:** written (10 files, uncommitted in `build/worktrees/fix`), reviewed once, its 11 suites
  running. Not on `main` until they pass; then the app test harness is adapted to the shown names.
- **`nearby` passed all 159 steps on the installed app, 59bd74e0** (package `7a10b110...ff07`; run 1 stopped at a
  fault of the test itself). The last 3 PARTLY claims are closed: COVERED 141, PARTLY 0, MISSING 0, HUMAN 7, NOT
  APPLICABLE 1. 861a4c1c was to be the release candidate.
- **861a4c1c is NOT the candidate: the app misses points of the binding UX contract** (REV-D1: sections 3 and 4 of
  REVIEW-2026-12-18-v0.7.0.md). The 149 claims never listed the contract point by point, so "all covered" did not show
  it. An audit by reading the code (2026-12-24) found about 20 gaps: Quit asks only for unconfirmed messages, not for a
  draft or a live chat, and does not warn that messages are not saved (noted as open 2026-12-19, then lost); controls
  with only the mouse or only the keyboard; Help without Getting Started and Troubleshooting; F3 without My Identity and
  Edit Display Name; Ctrl+Q and Ctrl+L dead in some dialogs; at 80x24 the panel cuts the fingerprint's last group.
  One coding agent closes them (folder `build/worktrees/fix`, base 861a4c1c, patches `contract-p1..p3.patch` in its
  `build/test-tmp/agents/`). **Parts 1 and 2 are on `main`** (2026-12-24: quit question, keys, help, identity menu,
  diagnostics, small terminals; suite `ux-contract`; 32 affected suites and the strict build passed; `manual` 98, `uat`
  338 and `uat-relay` 118 on the installed app of 212e3263). **Parts 4 and 3 are on `main` too**: L22-18, L22-19, L22-21
  (threat A109), the three faults of the lab trial, the guides; suites `two-sided-accept`, `ascii-first-start`; strict
  build passed; on the installed app `journeys` 127, `uat` 336, `nearby` 158, and `uat-relay` 130
  with its new step (acceptance lost in a cut link, repaired by Send again). **The contract is complete**: its 174
  points are in UAT-REGISTER.md (section REV-D1), none PARTLY or MISSING; the last tests are in `ux-contract` with
  Test.TUI.EntryPoints (every contact action from a dialog opened before a lock, removal or block). Full
  gates passed on it. Ctrl+C at the start prompts was not tried at a real terminal. Decided after expert
  agent review: L22-18 (one question at the first start), L22-19 (ASCII
  display), L22-20, and L22-21, a product fault: the accepting side can write although its acceptance never arrived.
  REV-11 "qualified distro" has its first passed run (below).
- Installed-app tool for the agent usability run (`./uv vm testnet study`, `scripts/dev/study.sh`): on `main`,
  tried in VMs 2026-12-24 (first start, card, request, chat, resize, link cut, restart, partner identities). Fixed: the
  lab took the participant's first start itself; the partner identity switch stopped at its first line. Plan
  and control map for the new menus: [UX-STUDY-LAB.md](UX-STUDY-LAB.md). The trial found three small app faults, given to the coding agent: the status line
  keeps "pending until accepted" after the acceptance; the request notice shows an ID that Contact Requests does not
  show; it names the Privacy panel instead of Contact Requests.
- **The package runs on an unmodified Debian 13** (`./uv vm distro`, REV-11), 2026-12-24, all 6 steps, 69 s: package of
  0a853317 (sha256 `678517f4...9955`), Debian 13.8, kernel 6.12.122, glibc 2.41, no network, CPU with SSE4.2 and without
  AES-NI and AVX. Only the package's own files were mapped and only `~/.umbravox` was written. Three faults of the check
  itself were fixed first (overlay format, GRUB without a display adapter, systemd-firstboot's questions); the run used
  the fixed tool on the package built before the fix. To be repeated on the candidate.
- All scenarios ran on the installed app of 861a4c1c, 2026-12-24 (package `558959f0...6af7`): `manual` 98, `lan` 49,
  `uat` 338, `journeys` 128, `dht` 155, `uat-relay` 118, `uat-crash` 89, `uat-power` 99, `manifest` 92, `nat` 190, all
  passed; `nearby` 110 of 111 (next entry). They found no product fault and do not count for the new candidate.
- `nearby` failed once at step 111 on 861a4c1c (110 passed): a fault of the test. The app puts what it heard on the
  screen every 5 s; the test looked once, too early. So step h "does not list the outside announcement" proved little
  in the run of 159 either; it now waits first. **Run again on 9415d8bb: 159 of 159** (package `7d89a274...f626`).
- On the new candidate, in this order:
  package, all scenarios (`manual`, `lan`, `nearby`, `nat`, `dht`, `journeys`, `manifest`, `uat`, `uat-relay`,
  `uat-crash`, `uat-power`), full gates, `./uv dist reproducible`, `./uv release secure-mvp`, the agent usability run
  (D22-44). A fault makes a new candidate. Results are recorded in a commit after it, which changes documents only.
  Open, by choice: a privacy setting that turns Find Nearby off keeps the remembered networks.
- Branch cleanup:
  All old branches, the stash and the lane folders were compared with `main` line by line before their removal: what
  was not in it was an earlier version of merged work, or the throwaway red commit 1105e68e.
- Pushed on the owner's request, 2026-12-24 05:00, WITHOUT the full gates: branch `wip/2026-12-24-lead` (the combined
  commits after 12414a4d) and snapshots of unfinished work, `wip/2026-12-24-lane-a` (proofs), `-lane-c` (durable
  saves), `-lane-d` (`uat-power` disk), `-lane-e` (acceptance claims), `-lane-f` (fingerprint copy, package check).
  The snapshots are not reviewed: do not merge them. Superseded: all of it is on `main` in 62203d82.
- Found by reading: the identity store syncs its file but not the directory after the rename, so a change reported as
  saved can be gone after a power cut within seconds. Fixed (L22-13, A107):
  the directory sync is part of the save. **`uat-power` 2026-12-24: 99 of 99 on 22df129a (package `eb0808ef...2ceb`);
  red without the save fix (throwaway commit 1105e68e, local only: 66 of 67, the accepted contact was gone), all
  controls passed in both runs.** Open, no key involved: `App/SharedFile.hs` exports and `config init` are not synced.
- Lane E: slow typing in a very long message is a cost that grows as the square of the text (`nub` over the cursor
  stops, and each unmatched `[` read to the end of the line). Combined
  here. Per key at the end of 4095 characters, in the default rich text mode: 519 to 34 ms, and 2186 to 29 ms when they
  are all `[`; plain mode 161 to 17 ms. 200,000 texts laid out as before. Complexity, build and TUI suites pass.
- Lane A: three of the four known-answer statements of the X25519 proof files were false: RFC 7748 values copied to the
  wrong places (L22-12). The third entry of `test/vectors/rfc/x25519-rfc7748.json` had the same fault. The product's
  X25519 is not affected: its own tests use other copies of the vectors. X25519, MLKEM768 and Ed25519 now pass the gate.
  `Spec.VRF` fails on a type error; it also is not RFC 9381 although it says so (sign, stubs, cofactor). The type error is
  fixed and the comments corrected; following the RFC is after the MVP (T14, M36B.11a). It passes now, as do Keccak
  Permutation and SHA3 and eleven Impl modules. `Spec.Keccak.Sponge`, `Impl.AES256GCM.GCM`
  and `Api` pass too: every repaired module has passed alone (on the lane's base, not on this tree), with 30 assumptions
  instead of 34. Left: the full `./uv verify` in the single lane (8192 MB, 2 cores, through vmslot.sh, about 2.5 to
  3.5 h), then the stale reviewer documents listed in lane A's `fstar-report.md` and in the matrix entry of today.

**Update 2026-12-23 21:45 (goes before the entries below where they differ):**

- Batch over 217944f0 (whether it passed the full gates is in the commit after it or in the gate record): pastes are
  text on every screen (A104); an identity reset writes the new identity, moves `cfgLockGeneration`, then removes every
  session and zeroes its ratchet keys, and work that needs the identity reads the generation first (`epochIdentity`,
  A101); the identity store keeps its own passphrase copy and refuses writes once released or replaced (A105).
- Full gates of e4abddf5: FAIL, by one gate: `assurance` (the matrix was older than the change in
  `Crypto/SecureBytes.hs`). Every other gate and all 13 shards passed. The matrix now records the change. A commit under
  the crypto paths updates `doc/assurance-matrix.md` in the same batch; `./uv check assurance` runs without a VM and
  reads commits, so run it after committing and before the full gates.
- First `uat` run (217944f0): 147 passed, 1 failed: after lock, unlock and a saved change the right passphrase was
  refused. That is A105. Six checks did not pass or did not run because of it. `uat-relay` and `manual` were not run.
  On the next pushed commit: rebuild the package, then `uat`, `uat-relay` (both slots) and `manual`.
- Open, small: a handshake that runs at the moment of a lock or reset may compute with wiped identity keys (its session
  is refused; not tested at that moment); ratchets of waiting requests are dropped, not zeroed; Import Identity Key
  (development builds) does not move the generation; typing into a very long message looks slow (some 8000 keys did not
  finish in 600 s in a test): to be measured after this batch.
- Proofs (lane A): eight modules pass the gate, Coq builds. `Spec.X25519` and `Spec.MLKEM768` had never passed the gate
  before; MLKEM768 had never type-checked. `Spec.Ed25519` runs again with its new preconditions. Then VRF (L22-11 (1)
  applies: the false assumption goes), Keccak, the Impl jobs and a whole `./uv verify`.

**Update 2026-12-23 18:30 (goes before the entries below where they differ):**

- `origin/main` = 217944f0, full gates passed 2026-12-23 18:08. It holds the whole batch of the next entry.
- Next batch on `lead`: pastes are text on every screen (lane E), identity reset closes everything first (lane B
  `identity-reset`, tests running).
- Lane D runs `uat`, `uat-relay` and `manual` for the first time on the package of 217944f0 (report: its
  `uat-run-report.md`). Lane A repairs `Spec.X25519` and `Spec.MLKEM768`; the Coq files build.

**Update 2026-12-23 16:51 (goes before the entries below where they differ):**

- Batch over 80f77d35: UAT register and the `uat`/`uat-relay` scenarios (never run yet), message wrapping (A102),
  lost updates (A101), delivery status and padding (A99, bundle version 4), 21 suites that no gate ran, the test
  network's findable steps. Whether it passed the full gates is in the commit that follows it or in the gate record.
- Test network on 684d0884 with the later `testnet-p3`: manual 64, lan 21, nat 79, dht 99, journeys 107 steps, all
  passed. A record is published only with three bootstrap or findable nodes in different networks (D22-06, D22-08):
  a release needs at least three starting nodes that somebody runs (owner).
- Also in the batch: size and time limits for peers, whole pastes (A103). Next packages, both needed for the release
  candidate: lane B `identity-reset`; lane E `paste-everywhere` (outside the message box a paste is still read as keys).
- F* gate still not green. Passed after L22-11: SHA256.Refinement, ChaChaPoly, DoubleRatchet, SessionState, WireFormat,
  PQWrapper, StealthAddress, Ed25519Extended. `Spec.X25519` and `Spec.MLKEM768` had never passed (the latter never
  type-checked); both are being repaired. Then VRF, Ed25519, Coq, Keccak (3), Impl, one whole `./uv verify`.

**Update 2026-12-23 14:05:**

- `origin/main` = 80f77d35, full gates passed 2026-12-23 14:00 (13 shards, strict, check, sbom). It holds the bootstrap
  list and relay screen, the findable-node dialog, the `/file` path fix (A97), the DHT race fix (A100) and six repaired
  F* modules.
- **F* proof gate: not green.** `Spec.VRF` failed on an assumption that is false. Two audits of all 46 `assume val`:
  at least 13 false with a counterexample, two more by counting, two that contradict each other; several ledger entries
  say PROVED for a Coq result that states less. Decision L22-11. The ledger on main is still the wrong one until
  `fstar-assumptions.patch` (lane A) is combined; then VERIFIED-C, assurance-matrix, REVIEWER-GUIDE and
  VERSION-ASSURANCE follow. `Impl.AES256GCM.*` and `Impl.SHA256.*` reach no `assume` (dependencies traced by grep).
- `Spec.X25519` failed on `normalize_term` of the prime; repaired, waiting for its run with `Spec.Ed25519`. `Spec.X3DH`
  passed. Still to run: Keccak (3), MLKEM768, Impl, then one whole `./uv verify`.
- Lanes: B second search for lost updates (`lost-update-p2`; among them a DHT node that could stay up after Go offline
  or relay-only); C `uat-p1` to `p3`; D `testnet-p3` (dht scenario, then journeys); E message wrapping, padding and
  delivery status (DELIVERY-STATUS.md, A99). None of these is combined yet.
- When reading gate logs, check their times: a log of the previous run stays until its step starts again.

**Update 2026-12-23 11:25 (goes before the entries below where they differ):**

- `origin/main` = 3dc0221b (full gates passed 2026-12-23 07:21) until the batch of this entry is pushed; a push means
  that the full gates passed on it. The batch: user guide, `doc/review/` packages, findable node, file sending and
  the old Browse dialog removed (A97, still open on 3dc0221b), clean-tree rule for `dist reproducible` and `release`,
  status bar warnings, Bootstrap Peers and Relays (A6 part 5, A98).
- **Finding, open:** the conversation pane shows one row per message and cuts the rest (about 58 columns at 80x24).
  Lane E fixes it (patch `chat-wrap.patch`).
- **Finding, open:** the client shows no delivery status (UAT-12), and a relay or observer sees the exact length of
  every message. Design decided: `DELIVERY-STATUS.md`, L22-09, L22-10. Lane E builds it after the wrapping
  (`delivery.patch`, threat row A99). New wire values for T01/T03.
- **Full gates on 2cc7236c: FAIL** (12:05). All 13 shards, check and sbom passed; the strict run failed on dandelion
  "the node that answered counts". Cause: `RoutingTable.insertNode` read and wrote the buckets in two steps, so a
  node could be lost (also in the DHT replay window and record store). Lane B: `lost-update-p1.patch`, then a search of
  all of `src/` for the pattern (`lost-update-p2`). The batch is pushed only after a new full pass.
- **Test network on the package of 684d0884:** manual 64 of 64, lan 21 of 21, nat 79 of 79 steps passed; dht 39 of 40.
  Its last step assumed that ordinary clients are passed on in the DHT, but findable is off by default (D22-06):
  harness corrected in `testnet-p3.patch` (lane D), rerun queued, then journeys. All scenarios must run again on the
  release candidate.
- **For the owner, before a release:** a record is published through the DHT only when three nodes of three different
  networks are known (D22-08). With findable off by default and an empty public list (D22-43), remote contacts
  without a relay need at least three starting nodes in different networks that somebody runs.
- **Proof gate, not passed:** five red modules have a written repair, not yet run (one cause: a wrong RFC 8032 test 2
  signature in `Spec.Ed25519KAT`, corrected to the RFC value); `Spec.Ed25519` reaches the 3600 s bound at
  `pow_mod_equiv` with no failed query; several Spec and all Impl modules were not reached by any run on this tree
  (lane A; patches `fstar-p1`, `fstar-p2`). No bound may be raised.
- **Acceptance map** (lane C): `UAT-REGISTER.md`, 147 claims, 78 covered by a named check, 50 partly, 11 missing,
  7 need people, 1 not applicable; none has a result yet. Lane C writes scenarios `uat` and `uat-relay` and more
  strict suites (`uat-p1` to `uat-p3`).
- Next, in order: push the batch; combine lanes E, C, A; gates and push; full `./uv verify`; package, all scenarios,
  `./uv dist reproducible`; agent usability run (D22-44); `./uv release secure-mvp`; fill in the candidate commit in
  `doc/review/`. Signing, seed publication and release stay with the owner.
- Each lane is a checkout `build/worktrees/lane-a` to `lane-e`; reports and patches are in its
  `build/test-tmp/agents/` (not in git).

**Update 2026-12-23 07:30 (goes before the entries below where they differ):**

- `origin/main` = 6ddb33b7, full gates passed 2026-12-23 05:16 (13 shards, strict, check, sbom). Both release blockers
  of the entry of 23:50 are fixed there.
- On `lead`, reviewed, NOT gated: self-announcement part 1, Find Nearby (A90, A91), Privacy and Connectivity with
  Network Diagnostics, B12 parts 1 and 2, A10 part 2. Lint, format, license and Go tests passed on dd2c28f2.
- **Security finding, fixed on `lead` only:** a contact's name or message could send terminal control codes (A96);
  `origin/main` still has it, so nothing may be released before this batch is pushed.
- In work: lane A the findable node (D22-06, L22-08); lane B the bootstrap import screen (P5); lane C the user guide
  and the reviewer packages (`doc/USER-GUIDE.md`, `doc/review/`); lane D the test network scenarios on this client.
- When lanes A and B are combined: wire their rows into `TUI/Privacy.hs` `privacyCommand` and
  `TUI/Dialog.hs` `privacyOverlayLines`.
- Next: full gates and push of the batch; remove the old Browse dialog; full `./uv verify` (not complete since
  e0134687); installed UATs; `./uv dist reproducible`; agent usability run; `./uv release secure-mvp`.

**Update 2026-12-23 04:45 (goes before the entries below where they differ):**

- This batch: IPv6 /64 limits, N3 (route order, cache, decoys), one draft per conversation (threat A94), relay-only
  dials only our own relay entry (A95). If it is on `origin/main`, its full gates passed.
- Both release blockers of the entry below are fixed by it. A92 and A93 are lane A's, A90 and A91 lane C's.
- In work: lane A N3 corrections, then the findable node (D22-06); lane B corrections F2 to F7 of the import
  screen; lane C Find Nearby corrections, then the Privacy and Connectivity dialog; lane D A10 part 2.

**Update 2026-12-23 01:50 (goes before the entries below where they differ):**

- `origin/main` = 86f4f82d: full gates passed 2026-12-23 00:58, all 13 shards, strict, check, sbom. It holds the batch
  of the entry of 23:50.
- Branch `lead` is ahead by the IPv6 /64 limits, N3 (route order and cache, decoys) and L22-05 to L22-07. Reviewed,
  lint, format, license and Go tests passed; NOT built as one tree by the lead and NOT gated. It waits for the next
  batch, because the gates need both VMs.
- Open finding, on `main` too (lane B, P5 review F1): in relay-only, `connectToContactPrivate` accepts a contact's
  relay by its key and dials the host the contact named, so a contact can learn our address. Fix: dial our own entry
  for that key. Release blocker until fixed and tested.
- Open finding, not on `main` (lane B, F2): the bootstrap expiry watcher can start discovery again after offline.
- Still blocking: the shared draft and the background change of the selected conversation (lane D). N3 added new
  `selectLast` calls in `RuntimeNetwork.hs`; the fix must cover them when it is combined.
- Lane A: two N3 corrections, then the opt-in findable node (D22-06). Lane B: the import screen is written
  (`A6-part5-report.md`), corrections in work. Lane C: Find Nearby is written (`A8-report.md`), corrections F1 to F8
  in work, then the Privacy and Connectivity dialog.

**Update 2026-12-22 23:50 (goes before the entries below where they differ):**

- `origin/main` = 00c4a13d (full gates passed) until the batch of this entry is pushed; a push means that the full
  gates passed on it. The batch: invitations removed (D22-27), display name kept (D22-41), composer only with a
  live session and Private Notes as one unsaved row (A9 done), publication through the user's relay (A5 part 9,
  L22-03, L22-04), Update addresses and the QR view, save and copy (A7 part 4b), relays exchanged on acceptance,
  bootstrap lists in the identity store (A6 part 4, payload version 9).
- Blocking before a release, in work in lane D (report `lane-d/build/test-tmp/agents/A10-report.md`): one draft per
  conversation, and no background event may change the selected conversation; until then text typed for one
  contact can be sent to another. Then A10 (80x24, clicks in Settings).
- Lane A: relay limits per IPv6 /64 (`addressKey` does not strip `tcp:`), then N3 (cache, route order, decoys).
  Lane B: P5, the bootstrap import screen; restart discovery on removal; the lists' relays as a derived set that is
  never copied into the setting. Lane C: A8 with Find Nearby and nearby requests, then the privacy dialog.
- T01/T03, values to review: `UVBOOT` v1 with labels `UmbraVOX-bootstrap-v1` and `UmbraVOX-bootstrap-signer-v1`
  (3000 bytes, 16 peers, 8 relays, 400 days, 10 min clock difference); store payload 9 (4 lists, 16 typed entries, 64
  nodes per start); relay frames PUBLISH 0x03 and PUBLISHED 0x84.
- The test network's `SaveRelays` step after pairing by card is no longer needed. No scenario has run on the
  current client.

**Update 2026-12-22 19:00 (goes before the entry of 18:00 where they differ):**

- Full gates on 0c7d52ff: SBOM and `./uv check` passed; `./uv build` FAILED at the stage record (the second
  line of `--version` in the list of passed checks). Fixed in `scripts/dist-package-linux.sh`; test and strict
  did not run. The next full gates run on the commit of this entry; a push to `main` means that they passed.
- Lane A: A5 part 8 complete, all four packages reviewed and combined here. Next, a fresh agent: publishing
  through the user's relay (handover at the end of `lane-a/build/test-tmp/agents/A5-part8-report.md`), then N3.
- `scripts/dev/vmslot.sh` now serves waiting jobs in order of arrival. Never pause a waiting job with SIGSTOP:
  detached jobs end, and the caller sees rc=147.
- Snapshots of the unfinished lanes: branches `wip/2026-12-22-lane-*` on origin (not reviewed, do not merge).

**Update 2026-12-22 18:00 (goes before the entry of 15:00 where they differ):**

- On `lead` and in the full gates (the push of this commit to `main` means that they passed): refused
  connections, signed bootstrap lists (A6 part 3), dated cards (A7 part 4a), the review mark (A9 package 1).
- Lane A: A5 part 8 (arrival check, named nodes, own network), three packages reviewed; package 4 (a stopped
  DHT transport must never dial again; `rtConnected` bounded) in work. The harness text "network too small"
  changes to "need 3 other networks" when it is combined. Next: publishing through the relay, then N3.
- Lane B: relay notice after accepting a request, then A6 part 4 (storage, payload version 9). Next: P5.
- Lane C: removal of invitations (D22-27). Next: A7 part 4b (`HANDOFF-LANE-C.md`).
- Lane D: first start with an optional display name (D22-41), then composer and Private Notes.
- Reports and patches: `build/test-tmp/agents/` of each lane's worktree.

**Current state (2026-12-22 15:00, lead; replaces the wrap-up below where they differ):**
- `origin/main` = 57ee0983, full gates passed (13:44): everything up to D22-25, B14 parts 1 to 3, A6 parts 1
  and 2, A7 parts 2 and 3, A5 part 7 (N2).
- On `lead`, not gated yet: decisions D22-26 to D22-48 and the lead's own L22-01, L22-02 (new questions are now
  decided by the lead after a review by several expert agents, D22-37); the test network pairs by contact cards
  with 3-network layouts (all Go tests green again, no scenario run yet); B14 part 4: no Go function over
  complexity 8, and `./uv check complexity` now fails on Go findings.
- In work: lane A A5 part 8 (Dandelion arrival check, D22-07, own fail-safe places D22-26), named nodes
  (D22-28), own network excluded from the stem (L22-01), then the relay publish path, N3 and client
  self-announcement; lane B refused connections closed at once, A6 part 3 (signed manifest), relay notice
  after a card request is accepted (two NAT contacts cannot reconnect today), A6 part 4 (store v9, D22-38),
  then part 5 (modal); lane C A7 part 4a (dated cards, `Share My Card` in F3 only) in its fix round, then
  invitation removal (D22-27), 4b (QR, save, copy), A8 with Find Nearby; lane D the review mark (L22-02)
  and A9, then A10. Coding agents: Sonnet 5.6, low effort.
- After the features: B12 (early `./uv verify`, `./uv check oracle-assurance`), test-network runs, installed
  UATs, `./uv dist reproducible`, the agent usability run (approved, D22-44), installed-client guide, review
  packages. The lead stops at the release candidate (D22-46).
- Right after the MVP: one relay connection per user (D22-16), PIE compiler rebuild (D22-04); listed in
  `POST-MVP.md`.

**Wrap-up 2026-12-19 22:30 UTC (owner: approaching limits; pipeline stopped, nothing running):**
- Lane A (main checkout): review queue (`REVIEW-2026-12-18-v0.7.0.md` section 5) A1-A4 done; A5 parts
  1-4 done and on main (card reach record, card requests through a relay, learned address, Dandelion++
  publication). A5 part 5 (N1 relay announcements in the DHT) is unfinished on branch
  `wip/lane-a-a5-part5` (42b81a98: package report and last review in `doc/recovery/wip/`; mid fix round,
  not reviewed clean, not gated). A6-A10 open.
- Lane B (worktree `build/worktrees/lane-b`, branch `lane-b`): B1-B10 done and on main. B11 (warning gate
  for the builds of `./uv test`, `check`, `verify`) is unfinished on branch `wip/lane-b-b11` (c648cbb3);
  B12 (early full `./uv verify` and `./uv check oracle-assurance`) not started. Lane B's state entries
  and the CHANGELOG/TODO/status lines not yet folded into the shared docs: `HANDOFF-LANE-B.md`.
- Test network (B9, `MVP-09-ACCEPTANCE-REGISTER.md`, built clients): manual 56/57, dht 67/68, nat 66/67,
  lan 18/21, journeys 77/80. Every failing step is screen layout (the card is not readable on the
  rendered screen; the `[mDNS]` tag is cut): queue items A7 and A10. B10: the runs install `dist/`.
- Queue gaps found by the B7 review: A8 requests from nearby users (the third request option); A7 the
  key-change warning on every dial path.
- Pipeline lessons (`AGENT-PIPELINE.md`, `scripts/agent-pipeline/RULES.md`): every fix is reviewed (3
  reviews, 2 fixes); z.ai quota exhaustion is waited out; no /tmp and no pattern kills in goose runs;
  Go test caches named from the repository root.

**Full gates of the 4-commit batch (2026-12-19 02:20–02:58; run by the
driver on 2d3214f0..41815adc; the fix is in the main checkout,
uncommitted):**

- **Result.** `./uv build` passed; `./uv test` every shard passed (13:
  11 mvp, 2 post-mvp); `./uv test secure-mvp-strict` ended "All tests
  passed"; `./uv check` FAILED on two gates, lint and assurance (log
  `build/test-tmp/goose/gate-check.log`, `gates-fail.txt`; the `FAILED`
  and `error:` lines there are GRUB and systemd boot text).
- **Lint (lines > 120 chars).** 15 lines in five src and five test files
  (eleven from 2d3214f0/41815adc, four from a752d418, so origin/main
  is red on this gate as well). Wrapped with no change of any value:
  string gaps inside the literals, import and argument lists over lines
  (`App/Options.hs`, `App/Switches.hs`, `TUI/Actions/Session.hs`,
  `TUI/RuntimeRelay.hs`, `TUI/Render.hs`; tests `App/Switches.hs`,
  `Hardening/TCP.hs`, `TUI/Render.hs`, `Chat/Contacts.hs`,
  `Network/ReachMode.hs`). The gate's own host command
  (`grep -Pcn ".{121,}" --include=*.hs -r src` and `test`) matches
  nothing now.
- **Assurance (stale matrix).** Commit 36deb106 (2026-12-18, handshake
  v3) changed `Crypto/Signal/X3DH.hs`, `PQXDH.hs`, `KeyStore.hs` and
  `SecureFd.hs` without `doc/assurance-matrix.md`; its own `./uv check`
  ran on the tree before the commit, which this gate cannot see (section
  5, "Host-side checks"). origin/main is red on this gate as well. The
  matrix now carries the revision of 2026-12-18 (P7 prekey-signature
  labels and bundle version 3; the identity store's data directory from
  the options; no primitive, proof or level change) and names two open
  items: `Spec.X3DH`/`Spec.PQXDH` state the prekey signature over the
  prekey alone (no label), and no test refuses a version 3 bundle whose
  prekey signature is unlabelled.
- **The assurance gate turns green only once the matrix edit is
  committed** (it compares commit times): the lead commits this fix, then
  `./uv check` runs again on the committed tree before the push.
- **Run on this tree (fix task, 2026-12-19 03:05–03:13):** host side
  with a separately built probe (`check lint`, `format`, `license`):
  lint, format and license passed; `check assurance` still stale in the
  main checkout (uncommitted), and passed in a scratch clone under
  `build/test-tmp/goose/` with this fix committed. One VM job
  (`UMBRAVOX_VM_MEM_MB=11264 UMBRAVOX_VM_CORES=3 ./uv exec -- bash
  scripts/dev/suites.sh options privacy-switches tui-render chat-contacts
  reach-mode hardening-tcp tui-handshake-edge relay-runtime
  tui-sim-dialogs`): in-VM status 0, every suite rc=0, 345 PASS 0 FAIL
  (options 12, privacy-switches 32, tui-render 67, chat-contacts 18,
  reach-mode 27, hardening-tcp 66, tui-handshake-edge 13, relay-runtime
  31, tui-sim-dialogs 79); the build recompiled the ten changed modules,
  0 error and 0 warning lines (logs `build/test-tmp/goose/fix-suites.log`,
  `fix-suites-summary.txt`). Not run by the fix task: the strict build
  dir, `./uv check` as a whole (the driver's next full gates).
- **Record corrected after the review (2026-12-19 03:23, one blocking
  finding, no code consequence).** The uncommitted draft of the lint
  bullet above read 14 lines (9 batch, 5 a752d418); the gate's own list
  is 15 lines in 10
  files (src 1 each in `App/Options.hs`, `App/Switches.hs`,
  `TUI/Actions/Session.hs`, `TUI/RuntimeRelay.hs`, `TUI/Render.hs`; tests
  `App/Switches.hs` 5, `Hardening/TCP.hs` 2, `TUI/Render.hs` 1,
  `Chat/Contacts.hs` 1, `Network/ReachMode.hs` 1), and `git blame` at
  41815adc gives 11 to the batch (10 from 2d3214f0, 1 from 41815adc) and
  4 to a752d418. Corrected in this file, `doc/CHANGELOG.txt` and
  `build/test-tmp/goose/pkg-report.md`; re-counted on the host
  (`git grep -nP '.{121,}' 41815adc -- 'src/**/*.hs' 'test/**/*.hs'`:
  15; the same grep on the working tree: 0). No source file changed in
  that round, so no suite was run again. The review's non-blocking note
  (complexity gate not run on the reformatted tree) is closed:
  `UMBRAVOX_VM_MEM_MB=11264 UMBRAVOX_VM_CORES=3 ./uv check complexity`
  (03:29–03:30) passed in the dev VM, "Checked 420 Haskell files (max
  complexity 8)", in-VM status 0, 0 GHC error or warning lines in
  `vm-exec.log` (copy `build/test-tmp/goose/r2-complexity-vm-exec.log`;
  console `r2-complexity.log`).
- **Finding while re-counting (not from this batch; nothing changed).**
  The lint gate counts characters under a UTF-8 locale and bytes under
  `LC_ALL=C`. 42 lines of `src/` and `test/` exceed 120 bytes but not 120
  characters (non-ASCII text; `Crypto/Export.hs` 2, tests
  `Crypto/Differential/` Fuzz 9, Primitives 22, FiatVsCryptogen 3,
  Negative 6); every one is on origin/main unchanged (46 byte-long lines
  there before the batch). The gate's list of the batch tree (15, not
  57) shows it ran with a UTF-8 locale; a host with `LC_ALL=C` would turn
  it red on origin/main. Left as is; for the lead to decide (a fixed
  locale in `checkLint`, or wrapping those 42 lines).

**Live relay: a connection is closed only by its own thread (goose fix task,
2026-12-19; in the main checkout, uncommitted when written; TODO list E;
LIVE-RELAY.md "Server rules"):**

- **The failure.** The batch's `./uv test secure-mvp-strict` (2026-12-19,
  on e8c3a131) failed on live-relay "20 immediate joins, each acknowledged
  in order": 18 of 20 rounds (`build/test-tmp/goose/gates-fail.txt`,
  `gate-strict.clean.txt`). Round 2: the parked side's reserve got
  RelayProtocolError after 27 ms and the relay counted "first message
  unreadable" twice; round 16: the client read end of stream before the
  Noise message 2 ("message 2: no frame") while the relay completed its
  handshake and then read end of stream. The same family as the open
  finding of 2026-12-18 (TODO list E).
- **Cause (read, with the network library's source: in network-3.2.8.0 a
  `Socket` is `Socket (IORef CInt)`; `close` runs `closeFdWith`, which
  wakes a thread blocked in `threadWaitRead` with EBADF).** The relay
  closed a connection from a thread other than its reader: the join's
  `finally` closed the parked side, `pumpFrom` the joiner's, `takeSlot` a
  replaced reservation, the expiry thread and the watchdog both. A reader
  that the IO manager had already woken (data or FIN ready), and a sender
  between its `withFdSocket` and `send(2)`, still use the descriptor
  number they captured; once the close freed it and the next round's
  connect or accept reused it, the stale thread read or wrote the new
  connection's bytes (a stolen handshake frame gives the relay "first
  message unreadable" and the client "no frame"). This is the hazard D5
  found for UDP (`Transport/UDP.hs`: the receive loop is the socket's
  only closer), as list E suspected on 2026-12-18. Ruled out before:
  short reads, shared crypto buffers, the waits and timeouts.
- **Fix.** A connection is read and closed by one thread, its session
  thread (`Server.hs` `session`: `owning ch act = act `finally`
  closeChannel ch`); every other thread that ends a connection calls the
  new `shutdownChannel` (`shutdown(SHUT_RDWR)`: a blocked reader gets the
  end of the stream, a blocked send fails; the socket stays open until its
  owner closes it): `takeSlot` on a replaced reservation, `parkedWait`'s
  expiry, `pumpFrom` on the joiner's side, the join's `finally` and the
  watchdog. `closeChannel` takes the channel's send lock, so a send in
  progress from another thread has ended before the socket goes.
  `TransportHandle` gets `thShutdown` (default `thClose`: no behaviour
  change for the ten other instances, seven in `src/`, three in tests);
  `TCPTransport` and `Socks5Transport` override it with
  `shutdown ShutdownBoth`, `InterceptTransport` delegates, `RelayCircuit`
  calls `shutdownChannel`; `anyShutdown` is exported. `shutdownChannel`
  takes no lock on purpose: the watchdog must end a send blocked on a full
  send buffer. The remaining window, a `shutdown` whose descriptor read
  precedes the owner's close and whose system call follows it, has no
  scheduling point in between (unlike the reader's, which had the IO
  manager's wake-up in it).
- **Tests.** New `testShutdownWakesReader` (live-relay): a real TCP pair
  with the protocol's channels; from another thread `shutdownChannel` wakes
  a reader blocked in `recvMsg` with the end of the stream, that reader's
  next send fails, the peer sees the end of the stream, the socket is
  still open, and the owner's `closeChannel` then closes it. The race
  itself is not reproduced deterministically (it needs a descriptor reuse
  between a wake-up and a system call); the test pins the contract the fix
  rests on. No test was weakened or removed; no wire or stored value
  changed.
- **Run (one VM job, after two compile-only iterations of the new test;
  `build/test-tmp/goose/fix-lr1-logs/`).** `devbuild.sh` rc=0, 0 error and
  0 warning lines (runs 1 and 2 stopped at type errors in the new test:
  an `Either String Channel` matched as `Channel`, an ambiguous `try`).
  `suites.sh` with 16 suites: every rc=0, 622 PASS 0 FAIL (live-relay 44
  including the 5 new, relay-runtime 41, reach-mode 27, card-reach 46,
  presence-sync 11, transport-class 18, transport 17, hardening-tcp 76,
  socks5-live 2, transport-edge 127, fuzz-connection 10, hardening-fault
  6, crypto-integrity 11, tui-sim-dialogs 80, mvp-scope 74,
  privacy-switches 32). 40 runs of `umbravox-test live-relay`: all rc=0,
  "All tests passed", 0 FAIL, 8-9 s each. `cabal run check-complexity`:
  "Checked 428 Haskell files (max complexity 8)". The strict-profile
  build of `umbravox-test` (`dist-newstyle/mvp-profile`): rc=0, 0 error
  and 0 warning lines; 10 runs there of
  `suites:card-reach,live-relay,relay-runtime,reach-mode,presence-sync`:
  168 PASS 0 FAIL, "All tests passed" each. Host side: `./uv check lint`,
  `format` and `license` passed. Not run: `./uv build`, `./uv test`,
  `secure-mvp-strict` as a whole, `./uv check` as a whole (the driver's
  full gates on the batch close the finding).
- **Left open.** Where a transport that keeps `thShutdown = thClose` is
  read by one thread and closed by another, the same hazard applies
  (IPC, Loopback, UDP and the four bridge transports; for the owner to
  weigh). `cancelReservation` still closes: both of its callers run in
  the reader's thread (after a `timeout` ended its `awaitCircuit`, or with
  no awaiter at all).

**S08 simple settings (lane A; implemented 2026-12-18, committed locally
2026-12-19, not pushed):**

- **MVP-S08 built (UVS-04/08, WF-10, UAT-02/16/24).** The named stops
  (Glare, Daylight, Twilight, Dusk, Penumbra) are replaced by two settings
  in the encrypted identity store (`App/Switches.hs`): `requests` = none
  (default) or card, `relay_only` = off (default) or on. The internal
  `ReachMode` is derived (`reachModeOf` in `App/Config.hs`): relay-only on
  → Penumbra; else card → Twilight; else Dusk. Nothing reaches Glare or
  Daylight: a contact's knock is required in every setting and a typed
  address that is not a contact is refused in every setting.
- **Migration.** A stored `reach` value is read once, while neither new key
  is present: penumbra → relay-only on, requests none; twilight → requests
  card; dusk → none; daylight, glare → none, with a notice that requests
  from anyone are no longer offered; unknown → the default, with a notice.
  The two keys are then written and `reach` is not read again; no
  discovery switch is turned on. A stored relay-only without a relay stays
  on and says so in the status line (M5); `--relay-only` or
  `relay_only = on` without a relay stops the start.
- **Options.** Config keys `requests = none|card`, `relay_only = on|off`;
  switches `--requests none|card`, `--relay-only on|off` for this run only.
  `reach = ...` and `--reach` are refused with the new names.
- **UI.** Settings > Security > `c` opens the Privacy panel: `1` Requests,
  `2` Relay-only (refused without a relay). The status bar shows
  `REQUESTS: NONE` or `REQUESTS: CARD`, and `RELAY ONLY` when on. A
  narrower setting keeps its side effects: pending requests close,
  sessions that are not with contacts close, relay-only closes direct
  sessions and reconnects those contacts by relay.
- **Tests.** `test/Test/Network/ReachMode.hs`, `App/MVPScope.hs`,
  `App/MVPGate.hs`, `App/Options.hs`, `App/Switches.hs`,
  `Hardening/TCP.hs`, `TUI/Render.hs`, `TUI/Sim/Dialogs.hs` adapted to the
  two settings. hardening-tcp 21/21 now asserts the stronger property that
  a stranger's knock never opens (testTrustOnFirstUse,
  testKeyChangeRefused: "Refused a connection without a contact's knock").
- **Run on this tree (lane A per-package checks only):** `./uv exec -- bash
  scripts/dev/devbuild.sh` 198 modules, 0 errors, 0 warnings;
  `./uv exec -- bash scripts/dev/suites.sh ...` rc=0 for reach-mode,
  hardening-tcp, privacy-switches, tui-sim-dialogs,
  tui-sim-settings-edge, tui-render, tui-input, app-startup, mvp-gate,
  mvp-scope, options, identity-startup, identity-pin, identity-store,
  relay-runtime, live-relay, knock, contact-card (logs
  `build/test-tmp/goose/s08-suites.log`, `s08-suites2.log`, `s08-suites3.log`);
  `./uv check complexity` passed (417 files, max 8). NOT run by lane A
  (the driver runs them per batch): `./uv build`, `./uv test`,
  `./uv test secure-mvp-strict`, `./uv check`.
- **Open for T01/T03 review before wire freeze:** store keys `requests`
  (byte 0 = none, 1 = card) and `relay_only` (0 = off, 1 = on); the `reach`
  key (codes 1–5) is read once for the migration and no longer written;
  log event `settings.privacy` (requests, relay_only, closed) replaces
  `settings.reach`; chat API `GetStatus` fields `requests` and `relayOnly`
  replace `reachMode`. No protocol wire value changed.
- **Owner items:** independent review of MVP-S08; the T01/T03 review record.

**A2 strict surface allowlist (lane A; implemented 2026-12-19, in the
main checkout, committed by the driver, not pushed):**

- **One capability table (`App/Capabilities.hs`).** `Capability` names
  what the strict profile refuses: identity export/import, chat
  export/import, the Signal bridge, storage settings, plugin settings,
  DNS SRV discovery, groups, the rendezvous service, `--ephemeral`.
  `capabilityAllowed` is compile-time (profile, build flavour, the
  group/rendezvous gate); `requireCapability` gives the refusal text.
- **Rendering and dispatch read it (R02).** The menu is one list of label
  and command per tab (`menuTabEntries`, `TUI/Types.hs`, with
  `commandCapability`); `commandForMenuItem` and `runRuntimeCommand` use
  that list and the dispatcher refuses a command again before it runs, so
  a shortcut, a click or a stale index cannot reach it. Help, About, the
  Preferences tabs (Simple, Discovery, Security, Advanced in strict; no
  Storage or Plugins tab), the Discovery tab's DNS SRV row, the keys
  dialog's action row and the Ctrl+G text come from the same predicates.
- **CLI and configuration (R04, R13).** `App/Cli.hs` (library, so the CLI
  is testable): `--ephemeral` and `--enable-plugin` are refused when
  parsed in strict; the option keys `rendezvous` and
  `rendezvous_namespace` need the rendezvous capability and are refused
  from the file and as switches; the usage text lists only offered keys.
  `umbravox-headless --help` and `-h` print the usage on stdout and exit
  0 before anything is read.
- **Wording (R07).** `profile` is the release profile (strict or
  development), `build` the compile flavour (standard or chaste-only):
  `--version` keeps `umbravox <version> profile=<p> build=<b>` (the
  package smoke test greps it); About and the Advanced tab say "Release
  profile"; the start prints "Profile:" and, in strict, "Storage:
  messages are live only and not saved".
- **Kept, for the lead to confirm:** the runtime log (`debug_log`) stays
  offered in strict (MVP-09-ACCEPTANCE-REGISTER says it is available);
  the QUICKSTART row that said the strict build writes none is corrected.
- **Tests** (`App/MVPScope.hs`, suite mvp-scope, run in both profiles):
  capability table, menu entries agree, identity export/import refused
  (dispatcher and keys dialog), keys dialog action row, bridge refused,
  storage and plugin settings refused (registry, preference and DB flags
  unchanged, no prompt), settings tabs, Help and About claims, DNS SRV
  refused, CLI flags, option keys, headless help, profile wording: 74
  checks in the development build, all pass in the strict build dir too
  (`suites:mvp-scope,build-profile,mvp-gate,options`). Found on the way:
  `settingsTabAt` sent an index past the end to the first tab (now the
  last tab), and `TUI/Sim/Invitation.hs` expected the status a752d418
  replaced ("Invitation applied"; that suite is outside the required
  group) – both fixed.
- **Run on this tree (lane A per-package checks only):** devbuild 0
  errors 0 warnings (development and strict build dir); `./uv exec --
  bash scripts/dev/suites.sh ...` rc=0 for mvp-scope, mvp-gate, options,
  build-profile, tui-types, tui-render, tui-input, tui-sim-dialogs,
  tui-sim-menu, tui-sim-settings-edge, tui-sim-shortcuts,
  tui-sim-invitation, tui-sim-workflows, tui-sim-runtime, app-startup,
  identity-startup; the complexity gate passed (420 files, max 8;
  `./uv check complexity` and the same check inside the job; logs
  `build/test-tmp/goose/a2-check2.log`, `a2-complexity2.log`). NOT run by
  lane A (the driver runs them per batch): `./uv build`, `./uv test`,
  `./uv test secure-mvp-strict`, `./uv check`.
- **Open for T01/T03 review:** no wire or stored value changed. New
  user-visible refusals: `--ephemeral: a run without disk writes
  (--ephemeral) is a development-build option; ...`; `--enable-plugin x:
  Plugin settings are not available in the strict profile`; the
  rendezvous keys' `... follows the first MVP in release R3.1 ...`; the
  status-line refusals of the menu commands. `--version` line format
  unchanged.
- **Owner items:** independent review of A2; REV-02/REV-03 on the
  installed strict package; confirm the runtime log stays in strict.

**A3 Lock, unlock and quit (lane A; implemented 2026-12-19, in the main
checkout, uncommitted when written; WF-09, UAT-23, review R06 and the UX
contract "Lock / Reset / Exit"):**

- **The lock is its own state beside Go offline** (`cfgLocked`,
  `cfgLockGeneration`, `App/Config.hs`). Go offline keeps its meaning and
  its tests: the network off, the identity unlocked.
- **One teardown and one secret release (`App/Shutdown.hs`, new).**
  `shutdownNetworking` stops the listener, the DHT node, presence, mDNS,
  the relay runtime (reconcile loop, parking workers, our relay for
  contacts), the direct dials in flight, the sessions and the pending
  requests; `releaseSecrets` zeroes the identity's private keys, the store
  with its passphrase (`IdentityStore.identityStoreRelease`, new), every
  session's ratchet keys, and drops the knock cache, the contacts, the
  relay offers and decoys, the responder queues and the groups. Lock,
  Quit (`TUI/Actions.hs`) and the headless exit (`Runtime/Headless.hs`)
  run both; idempotent. The helpers the TUI had moved there and are
  re-exported (`takeSessions`, `closeTaken`, `closeRequestsWhere`,
  `abortDirectDials`, `stopRelayRuntime`, `stopMDNSRuntime`,
  `stopPresenceRuntime`).
- **Lock generation.** Set first, bumped per lock. Every direct dial
  (`withDirectDial`), listener callback (`tuiCallbacks`), relay join
  (`joinViaRelays`, `acceptRelayed`) and contact dial thread reads it at
  its start; `refuseStale` closes the transport, logs
  `session.refused reason=lock` and throws `StaleWork` where the work
  would register; dial threads of an older generation show nothing
  (`emitStatusIfCurrent`), `RuntimeEvent` drops statuses while locked,
  `getOrCreateIdentity` never generates while locked. A handshake, dial or
  circuit in flight at the lock therefore registers nothing later, also
  after the unlock.
- **Locked screen and unlock (`TUI/RuntimeLock.hs`, new).** Reach: Ctrl+L
  (`KeyCtrlL`; `\x0C` had no binding), F3 > Identity > Lock (item 4),
  Privacy panel x, Help. `lockApp` clears the screen state (input,
  drafts, dialogs, menus, selection, invitation and card text) and shows
  a box without [X] with Unlock and Quit only (`renderLockedScreen`,
  `lockScreenLines`); the keys q/Ctrl+Q/Ctrl+D quit, Enter/u open the
  passphrase prompt (`DlgPassphrase`, zero echo, buffer cleared on Enter
  and Esc). `tryUnlock` goes through `reopenIdentityStore` (the store's
  own unlock path, never a creation): a wrong passphrase changes nothing
  and keeps the prompt; the right one installs the same identity and
  contacts, re-reads the stored settings and switches
  (`applyStartupPrivacy`, as the start does) and restarts only what they
  allow (`RuntimeReach.resumeNetworking`, shared with Go online; offline
  kept, nothing that was off is turned on). The dispatcher refuses every
  command but Quit and Lock while locked; `unlessOffline` refuses too. A
  development build without an identity store refuses to lock.
- **Reset (R06).** F3 > Regenerate Key asks for the passphrase first
  (checked on a separate store handle that is released again), then the
  irreversible confirmation; `resetIdentityKey` writes the new identity to
  the store (`identityStoreReplaceIdentity`, new; contacts, DHT secret,
  settings and blocked list stay), ends every session and moves the
  listener, the relays and the DHT node to it. A store write failure
  changes nothing.
- **Status wording (R06).** The status bar says `IDENTITY STORED ON THIS
  DEVICE` or `IDENTITY NOT STORED` and `MESSAGES SAVED` or `MESSAGES NOT
  SAVED` (auto-save with an open database) instead of
  EPHEMERAL/PERSISTENT; the locked screen's status bar says LOCKED.
- **Tests** (suite `lock-workflow`, `Test/App/LockWorkflow.hs`, shard
  client, also in `secureMVPSuites`): `testLockClosesEverything` (real
  TCP on loopback: after the lock the port refuses, the peer's session
  ended, the request, the dial, the relay worker and the DHT flag are
  gone, identity, store, contacts and knock cache released, draft
  cleared, one generation for two locks), `testLateCallbackRefused`
  (the old listener's callbacks throw `StaleWork`, register nothing and
  show nothing, before and after the unlock), `testWrongThenRightPassphrase`,
  `testOfflineStaysOffline`, `testQuitRunsTeardown`,
  `testRuntimeLogHasNoSecrets`, `testCommandsRefusedWhileLocked`,
  `testLockReachable`, `testLockWithoutUsableStore` (strict-aware).
  Changed because the task changes what they encoded: `tui-sim-invitation`
  `testMenuEntry` (nine Identity entries; Create Invitation item 8),
  `tui-render` status bar tests (the two storage words).
- **Docs:** doc/QUICKSTART.md "Lock, unlock and quit" (+ the Privacy panel
  list); threat model row A62; CHANGELOG, TODO (UVS-02, UVS-08),
  MVP-IMPLEMENTATION-STATUS "A3"; REVIEW-2026-12-18-v0.7.0.md A3 `[x]`.
- **Run on this tree (lane A per-package checks only):**
  `./uv exec -- bash scripts/dev/devbuild.sh` rc=0, 0 errors, 0 warnings
  (build/test-tmp/goose/a3-devbuild14.log and a3-devbuild15.log on the
  final tree); `./uv exec -- bash scripts/dev/suites.sh` on 34 affected
  suites (lock-workflow, identity-startup, identity-store, identity-pin,
  app-startup, privacy-switches, mvp-gate, mvp-scope, build-profile,
  options, runtime-log, tui-types, tui-render, tui-input, tui-actions,
  tui-handshake, tui-paths, reach-mode, relay-runtime, live-relay,
  hardening-tcp, tui-handshake-edge, transport-edge, fuzz-connection,
  hardening-fault, dos-mitigation, integration, ephemeral-integration,
  hardening-recovery, chat-session, chat-api, audit-key-lifecycle,
  audit-boundary, regression): 33 rc=0 at once (1318 PASS lines);
  lock-workflow failed once on its own setup (the dialing test state
  had no endpoint for the listening one, so the dial was an
  unauthenticated address): fixed in the test only, rerun alone rc=0,
  12 PASS 0 FAIL (build/test-tmp/goose/a3-suites-34-vm-exec.log,
  a3-suite-lock-workflow.log); `./uv check complexity`: 423 Haskell
  files, max complexity 8 (a3-complexity.log).
  NOT run by lane A (the driver runs them per batch): `./uv build`,
  `./uv test`, `./uv test secure-mvp-strict`, `./uv check`.
- **Open for T01/T03 review:** no wire value changed. Stored format
  unchanged: `identityStoreReplaceIdentity` rewrites the identity in the
  same envelope. New log events: `lock` (count, drained, result),
  `network.shutdown` (listener, dht, mdns, relay, dials, sessions,
  requests — field values redacted unless the key is in the safe list),
  `secrets.released`, `session.refused reason=lock`, `connect.card.ignored`
  / `connect.contact.ignored reason=lock`, `identity.unlock result=ok|refused`
  (`mode=offline`), `identity.reset result=ok|refused|failed`, `app.quit`.
- **Left for "Immediately next":** the exit warning "live messages are not
  saved" (UX contract "Exit warns ..."; Quit is immediate as before), a
  throttle of wrong passphrases at unlock (T15 residual), the four-section
  UX (A7+).
- **Owner items:** independent review of the lock (memory clearing is best
  effort: heap copies, swap, core dumps, scrollback are outside our
  control); the usability study of the locked screen.

**A4 Passphrase policy (lane A; implemented 2026-12-19, in the main
checkout, uncommitted when written; REV-D2, review R05, REV-08):**

- **The policy (`UmbraVox/Identity/Passphrase.hs`, new).** A new store
  refuses a passphrase below an estimated 60 bits (`minPassphraseBits`),
  below 12 characters, a common password (a small list,
  case-insensitive, trailing digits ignored) or a whole string of one
  repeated byte or one consecutive sequence. The estimate is the cheaper
  of a random-character model (class sizes rounded down to tenths of a
  bit: letters 4.7, digits 3.3, symbols 5, a byte ≥ 0x80 7, a separator
  2; the third of a run of equal bytes and the fourth of a sequence
  count as one bit) and a phrase model (a run of three or more letter
  bytes is one dictionary word of 11 bits — an ASCII letter or any byte
  ≥ 0x80, so a word in every script is one word whatever its encoding
  (review B1, below); two letters 9.4; one 4.7). It is a
  heuristic floor against the obvious choices, not a measure: a
  sentence from a book passes it. Examples: "x", "P@ssw0rd", four
  words, one long word and all digits are refused; six random words,
  16 letters and digits, or 20 random characters with symbols pass.
  `generateStorePassphrase`: eight words of the BIP39 list from the
  project's CSPRNG (88 bits).
- **Routes (`App/Startup.hs`).** The prompt is `PassphrasePrompt`
  (`IO (Maybe PassphraseEntry)`: a typed entry, `GeneratePassphrase` for
  an empty entry, nothing). `chooseNewPassphrase`: a weak entry is
  refused with the reason and the remedy and asked again; an empty entry
  gives the generated passphrase, shown once ("write it down, a terminal
  keeps a scrollback") and typed back with no echo to confirm
  (`confirmGenerated`; a mismatch shows it again); a typed passphrase is
  read twice (`confirmTyped`); three refusals or mismatches give
  nothing (strict: fail closed). `createStore` applies the same rule to
  the passphrase-file route before anything is written (the start
  stops with the file remedy). An existing store's passphrase is never
  judged again. `Runtime/Headless.hs` and `app/umbravox/Main.hs` take
  the new prompt type; the prompt texts the testnet driver waits for
  are unchanged ("Identity store passphrase", "Enter the same passphrase
  again").
- **Wrong passphrase without reset (REV-08).** At the start
  `unlockInteractive` asks again after a wrong or empty entry (three in
  all, "Wrong passphrase: nothing was changed. Enter it again (entry n
  of 3)"); a passphrase file, a headless node or a third wrong entry
  stops with `wrongPassphraseFatal`: nothing was changed, there is no
  reset, the identity cannot be recovered without the passphrase, do
  not delete the store file. The locked screen's refusal
  (`TUI/RuntimeLock.hs` `unlockRefused`) says "still locked, nothing
  changed; enter it again (a wrong passphrase never resets the
  identity)"; an unreadable store says so separately. A new identity is
  generated only when no store file exists.
- **Tests (suite `identity-startup`):** `testPassphrasePolicy`,
  `testGeneratedPassphrase` (twenty generated phrases pass, eight words
  each), `testChooseNewPassphrase` (weak entry refused and asked again,
  the said lines never hold the entry, three weak entries give nothing,
  a differing confirmation starts over, the generated passphrase shown
  once and typed back, three wrong confirmations give nothing),
  `testWeakPassphraseFileRefused` (no store written),
  `testWrongPassphraseRetry` (an empty entry and a wrong one asked
  again, the store bytes unchanged, the unlocked identity is the
  store's, three wrong entries stop the start after three prompts).
  Changed because the task refuses what they held: the fixtures of
  `identity-startup` ("correct horse battery staple", four words) and
  `startup` ("d4 process restart passphrase") are six and eight words
  now.
- **Found on the way (both in the strict build dir only; fixed in the
  tests, no product change).** `lock-workflow` `testLockReachable` took
  the Identity menu's item 4 as Lock; since A2 the strict menu has no
  export or import, so item 4 is Verify there (the entry is now looked
  up by command). `app-startup` `testProcessRestartStoreIdentity`
  expected two restored histories; the strict profile saves nothing and
  restores nothing (expected counts are 0 there now). Both passed only
  in the development build before.
- **Review of A4, B1 — fixed 2026-12-19 (same working tree, still
  uncommitted).** The review found the dictionary-word rule ASCII-only:
  to the estimate a non-ASCII letter was a 7-bit "symbol", so one accent
  let four words pass at the prompt ("mon chèvre est beau": 66 bits; the
  prompt's `C8.pack` keeps U+00E8 as byte 0xE8) and any non-ASCII word of
  twelve bytes passed from a passphrase file ("пароль": "84 bits", every
  byte ≥ 0x80). Fix in `Passphrase.hs`: a letter byte of the phrase model
  (`isLetterByte`) is an ASCII letter or any byte ≥ 0x80, so a word in
  every script is one run of one word whatever its encoding (UTF-8 from a
  file, the prompt's one truncated byte per character); the random model
  counts the second byte of such a run as a pattern. The change only
  lowers estimates. Tests added to `testPassphrasePolicy`: the accented
  four-word phrase in both encodings → `WeakLowBits 50`; the Cyrillic
  word → `WeakLowBits 11`; six accented words pass (76); and, since the
  earlier four-word case was masked by the common list (review N1), four
  words outside it ("cinder canvas otter ladder") → `WeakLowBits 50`.
  Run on this tree (one VM job, `build/test-tmp/goose/b1-check.sh` passed
  inline to `./uv exec`; console `b1-check.log`, copies
  `b1-vm-exec.log`, `b1-suite-identity-startup.log`, `b1-strict-suites.log`,
  `b1-complexity.log`): `bash scripts/dev/devbuild.sh` rc=0, 0 error and
  0 warning lines; `bash scripts/dev/suites.sh identity-startup
  app-startup lock-workflow` rc=0 (31, 73 and 12 PASS, 0 FAIL); the
  strict build dir (`+mvp-profile`): `Passphrase.hs` and the test module
  compiled with 0 warnings, `suites:identity-startup,app-startup,lock-workflow,mvp-gate,build-profile`
  131 PASS, 0 FAIL, "Test suite umbravox-test: PASS"; `cabal run
  check-complexity`: "Checked 424 Haskell files (max complexity 8)". NOT
  run (the driver runs them per batch): `./uv build`, `./uv test`,
  `./uv test secure-mvp-strict`, `./uv check`.
- **Run on the tree before the B1 fix (lane A per-package checks only;
  one VM job,
  `build/test-tmp/goose/a4-check2.sh` passed inline to `./uv exec`;
  logs `a4-check3.log`, `a4-check3-vm-exec.log`, copies
  `a4-strict-suites.log`, `a4-complexity.log`):** `bash
  scripts/dev/devbuild.sh` rc=0, 0 error and 0 warning lines; `bash
  scripts/dev/suites.sh identity-startup app-startup lock-workflow` rc=0
  (27, 73 and 12 PASS, 0 FAIL); the strict build of the test suite in
  `dist-newstyle/mvp-profile` with `+mvp-profile` 0 warnings, then
  `suites:identity-startup,app-startup,lock-workflow,mvp-gate,build-profile`
  there: 127 PASS, 0 FAIL, "Test suite umbravox-test: PASS";
  `cabal run check-complexity`: "Checked 424 Haskell files (max
  complexity 8)". The gate's own host greps on the changed files (tabs,
  lines over 120, trailing whitespace, SPDX header) match nothing.
  NOT run by lane A (the driver runs them per batch): `./uv build`,
  `./uv test`, `./uv test secure-mvp-strict`, `./uv check`.
- **Open for T01/T03 review:** no wire value or stored format changed.
  Policy values for the owner's confirmation: the floor (60 bits
  estimated), the minimum length (12), the generated passphrase (8 BIP39
  words, 88 bits), the per-word assumption (11 bits; a word is a run of
  letter bytes in any script, review B1) and the refusal of
  a passphrase file's weak passphrase for a new store.
- **Residual (threat model A02b, A33, A63):** T15 unchanged (one
  HKDF-SHA256 per guess; a passphrase that passes is guessable offline
  at hash speed); the estimate is a heuristic; the generated passphrase
  is shown on the terminal once (scrollback); no throttle on wrong
  passphrases; `packaging/linux-x86_64/INSTALL.txt` (lane B) still says
  only "choose a long random passphrase".
- **Owner items:** independent review of the policy and its numbers
  (the review of 2026-12-19 found B1, fixed above; its non-blocking
  items N2–N7 are open for the lead: the remedy text names shapes the
  estimate does not guarantee — "Abc1Def2Ghi3Jkl4" is refused —, the
  unlock prompt offers a generated passphrase, the phrase is shown again
  after a mistyped confirmation while the docs say "once", the MVP-07
  entry of MVP-IMPLEMENTATION-STATUS names the removed
  `confirmNewPassphrase`, the assessment copies of a typed entry are not
  zeroed, and the three-mismatch typed path is untested); REV-08 on the
  installed strict package. The new rule above (a word in any script is
  one word) is recorded for the owner with the other policy values.

**A5 Card reach record, part 1 (lane A; implemented 2026-12-19, in the main
checkout, uncommitted when written; review R03, WF-06; REV-05/REV-07 in
part; CONTACT-CARD.md section 3):**

- **The gap (review R03).** A card carries up to four addresses, fixed when
  it was made; a card made without one (`advertised_endpoint` unset), or an
  owner who moved, could not start a request ("The contact card has no
  address to connect to"). A5 is too large for one run; this is its first
  part, the rendezvous record of a card on the DHT. The rest is first in
  "Immediately next" and in the queue entry (section 5 of the review).
- **The record (`UmbraVox/Network/CardReach.hs`, new).** The owner stores
  their advertised addresses under a slot every holder of the card can
  compute: `capability = HKDF-SHA256(salt = X_owner, IKM = token, info =
  "UmbraVOX-card-reach-v1", 32)`, used exactly as a pairwise presence
  capability of presence v2 (`Network/DHT/Presence.hs`: encrypted record,
  epoch-rotating opaque slot key, the owner's Ed25519 signature inside,
  which the reader checks against the card's key; `publishPresence`,
  `resolvePresence`). No new wire format; the derivation label differs from
  the card knock's, so a knock key is never a lookup key. **A new
  derivation label: a T01/T03 value open for review before wire freeze.**
  A holder shares the slot's signing key, so a holder can overwrite the
  slot; the reader refuses any record but the owner's at the pin, so that
  costs availability only.
- **The owner (`TUI/RuntimeNetwork.hs`).** `cardReachInputs` allows a
  publication only with every consent: online, store open and not locked,
  relay-only off, requests set to card (a holder would be refused
  otherwise), a card made (its token), an address advertised. Direct
  addresses only: no relay is offered to card holders yet (the relay path
  is the next part). `publishCardReachRound` runs in every presence
  announce round of the DHT node the user runs (`presenceAnnounceHook`),
  so it happens only while Internet discovery is on; events
  `presence.card.announce`, `presence.card.not_stored` (no DHT peer
  known), `presence.card.failed`. A refusal stores nothing and logs
  nothing (it is a setting, not an event).
- **The holder (`dialCard`).** Before the card's own addresses, the record
  is looked up under the card's slot on the user's DHT node (`cardReachHints`,
  bounded at 10 s, event `connect.card.reach`), only with Internet
  discovery on and never in relay-only. Every address, whatever its source,
  goes through the handshake pinned to the card's keys. A pending card
  contact with no address is requested the same way (`requestPendingContact`
  no longer says "ask for a card with one"). Statuses state what is off
  (guidance that never suggests a weaker setting): with discovery off and
  no address in the card, "The contact card has no address to connect to,
  and Internet discovery is off (a card's owner publishes a current address
  there)"; with discovery on and nothing found, "No current address was
  found for this contact card under Internet discovery (its owner publishes
  one only with Internet discovery on and requests set to card), and the
  card carries no address"; in relay-only, "Relay-only sends no card
  request: it takes no direct path, and a card's owner publishes no address
  to it" (replaced by part 2, next entry: relay-only now sends a card
  request through a configured relay). `TUI/ContactCard.hs`: the card
  prompt says that the advertised address is published under the card
  while requests are CARD and Internet discovery is on, and that a new
  card ends that for the old one.
- **Tests.** New suite `card-reach` (`test/Test/Network/CardReach.hs`;
  `coreSuites`, `coreNetworkSuites`, `secureMVPSuites`, shard `network`):
  the capability (32 bytes, deterministic, another for another token or
  owner, never the knock key, nothing for a short token or key); publish
  and resolve over a real DHT service node (Noise IK over TCP); a wrong
  pin, another token, a forged record in the slot and a private pairwise
  record give nothing while the owner's own record opens; each consent
  refused by name (`cardReachInputs`); one publication round storing a
  record with the consents and nothing without. `hardening-tcp`
  `testCardRequestViaReachRecord`: Bob's card is made without an address
  and his listener's address is published under the card's slot from his
  DHT node; Alice (a DHT node knowing the same service node) gets "No
  current address was found" and sends nothing before the publication,
  Carol (Internet discovery off) gets "Internet discovery is off" and
  sends nothing, and after it Alice's request arrives as a request on
  Bob's side with a pending session and "Request sent #" on hers.
- **Run on this tree (per-package checks; the full gates are the
  driver's).** `UMBRAVOX_VM_MEM_MB=11264 UMBRAVOX_VM_CORES=3 ./uv exec --
  bash scripts/dev/devbuild.sh`: rc=0, 0 error and 0 warning lines in
  `build/vm-output/devbuild.log` and `devbuild-errors.txt` (five earlier
  runs were red and a sixth had one warning: `SendRPC` is exported by
  `Network/DHT/Lookup`, not `Network/DHT`; `dhtSendRPC` was not imported
  in `RuntimeNetwork.hs`; an unannotated `try` in `cardReachHints`; two
  missing imports and three type errors in the new test; a shadowed `e`
  in the test). `./uv exec -- bash
  scripts/dev/suites.sh card-reach hardening-tcp presence-sync reach-mode
  relay-runtime contact-card privacy-switches tui-sim-settings-edge
  tui-sim-dialogs`: in-VM status 0 after one rerun; every suite rc=0:
  card-reach 18 PASS (the first run failed its own lookup because the test
  built the card with the Ed25519 key in the X25519 field, so it looked up
  another slot; fixed in the test, no product change), hardening-tcp 70
  PASS (the new test among them), presence-sync, reach-mode, relay-runtime,
  contact-card, privacy-switches, tui-sim-settings-edge, tui-sim-dialogs
  all "All tests passed" (logs `build/test-tmp/goose/a5-logs/`, console
  `a5-check.log`, `a5-check2.log`). `./uv check complexity`: "Checked 426
  Haskell files (max complexity 8)", VM_RESULT=PASS (console
  `a5-complexity.log`, `a5-complexity-vm-exec.log`). Not run by this task:
  `./uv build`, `./uv test`, `secure-mvp-strict`, `./uv check` as a whole,
  the strict build dir, UAT-13/15/16/18/19 on an installed package.
- **Open (A5 remainder, in order).** The relay path of a card request: a
  card slot parked at the owner's relays, a circuit accepted with the card
  knock and taken as a request, relay-only first contact (T04 values open;
  WF-06 "relay-only first contact can fail") — done the same day, part 2
  (next entry). WF-08: a learned address for
  the record (self-announcement, dial-back) so an owner without an
  advertised endpoint is found too. Dandelion++ publication, N1 relay
  announcements, N2 distinct-network count, N3 cached and decoy lookups
  (NODE-EXCHANGE.md sections 4 and 5). T01/T03 review of the label; the
  independent review; REV-05/REV-07 on the installed package. The
  N2 status "not published: network too small" would replace the
  `presence.card.not_stored` log line.

**A5 Card requests through a relay, part 2 (lane A; implemented
2026-12-19, in the main checkout, uncommitted when written; review R03,
WF-06 "relay-only first contact can fail"; T04; CONTACT-CARD.md section 3
"The card's slot", LIVE-RELAY.md "The card's slot"):**

- **The gap.** Part 1 gave a card's record addresses a holder can dial;
  behind NAT or in relay-only there is none, and relay-only refused a card
  request outright. This part is the relay path; A5 stays `[ ]` in the
  queue (WF-08 and Dandelion++/N1-N3 remain).
- **The card's slot (`TUI/RuntimeRelay.hs`).** `ParkSlot` (a contact's
  slot or the card's), `cardParkInputs` (requests set to card and a card
  made), `reconcile` parks it at each relay the user configured by the same
  worker (fresh key), counted in the F9 padding (`paddedSlotCount
  (contacts + 1)`: a card with no contact parks the padded 16; at a
  contact's relay a decoy takes its place, so the count is the same). The
  slot capability is the card reach capability; the rid is `deriveRid`
  with it. **T04 value open: the rid derivation reused with the card
  capability.** Offline, locked and direct only park nothing, as for
  contacts; relay-only parks it (configured relays only). A new card
  nudges the parking (`TUI/ContactCard.hs`).
- **Accepting (`acceptCardRelayed`).** The responder handshake under the
  current card's knock alone (a circuit of a replaced card meets no entry:
  refused before a byte is sent), then `Network/Listener.hs
  `inboundDecision`, now exported and read from the request setting instead
  of the reach mode (relay-only with requests card takes a card request
  through a relay; the direct listener takes none there, before the
  handshake), and the listener's registration (`registerRequestInbound`,
  `registerInboundPeer`) through `tuiCallbacks`, which moved from
  RuntimeNetwork to RuntimeRelay (re-exported). Blocked key refused,
  contact a session, else a request (16 pending, one per key), else
  refused; nothing registers across a lock (generation read first).
- **The holder (`dialCard` → `cardDirect`, then `cardViaRelays`;
  `joinCardViaRelays`, `joinSlot` shared with `joinViaRelays`).** The
  record's addresses, the card's addresses, then the relays: those the
  record names (Fast only) and those the user configured; relay-only joins
  only its own and takes no direct path (relay-only first contact: two
  users meet at a relay both configured); direct only joins none. The
  card reach record carries the owner's configured relays as `ViaRelay`
  hints (`CardReach.hs` `publishCardReach` takes hints; `cardReachInputs`:
  an address or a relay, none in direct only). `TUI/Requests.hs`
  `requestTakenBy` takes the request setting: a card request stays when
  relay-only is turned on if it came through a relay; a direct one closes
  (`RuntimeReach.enterRelayOnly`). Statuses: "Request sent #N with a
  contact card to X via relay host:port: pending until accepted ...";
  relay-only without a relay: "... add one (Settings, F2: Discovery, 7) or
  turn relay-only off (Privacy panel, F5, 2)"; no relay connected: "No
  relay connected for a request to X: its owner waits at the relays it
  configured, so share one ..., or try again later" (reasons in the log
  `connect.card.relay.failed`).
- **Residual (threat model A66).** Every card holder can compute the slot,
  so one can park in it (newest reservation wins) and keep the owner's
  reservation from being joined: denial of service against that owner's
  card reach by someone the owner gave the card, never impersonation.
  A67: the slot escapes no limit (the relay's, the 30 s handshake bound,
  the request limits, the lock generation).
- **Tests.** `relay-runtime` `testCardSlot` (new, relay on 19451): a card
  without an address and requests none parks nothing; requests card parks
  the padded 16 with no contact, at the configured relay (named in the
  relay hints); a stranger with the slot's capability and a random knock
  is refused, no request; a relay-only holder without a relay gets the
  status; relay-only on both sides: the request arrives by card, out of
  the session list, the holder's row pending with the card's token;
  blocking closes it and the key gets none again; accepting makes the
  holder's row accepted through the circuit; parked again after the joins.
  `card-reach`: the record names the relays, relays alone are a record,
  an empty record is refused, a relay with no address publishes, direct
  only names none. `tui-sim-dialogs`
  `testRelayOnlyKeepsRelayedCardRequests` (new).
- **Run on this tree (per-package checks; the full gates are the
  driver's).** `UMBRAVOX_VM_MEM_MB=11264 UMBRAVOX_VM_CORES=3 ./uv exec --
  bash scripts/dev/devbuild.sh`: rc=0, 0 error and 0 warning lines
  (`build/vm-output/devbuild-errors.txt` empty; six earlier runs were red:
  a `go` applied to too few arguments, a `timeout`/`Either` mismatch in
  `acceptCardRelayed` (rewritten as an empty knock entry), an unused
  `sessionPeer` and three unused imports, `closeRequestsWhere` imported
  from the wrong module, a literal `\n` before a new test, a nested
  `Either` and a `LoopbackTransport`/`AnyTransport` mix in the tests).
  `./uv exec -- bash scripts/dev/suites.sh card-reach relay-runtime
  reach-mode live-relay contact-card privacy-switches lock-workflow
  tui-sim-dialogs tui-sim-settings-edge presence-sync hardening-tcp`:
  in-VM status 0 on both runs (before and after the relay-only request
  rule of `enterRelayOnly` was added); every suite rc=0: card-reach 24
  PASS, relay-runtime 41 PASS, reach-mode 27, live-relay 38, contact-card
  4, privacy-switches 32, lock-workflow 12, tui-sim-dialogs 80,
  tui-sim-settings-edge 36, presence-sync 11, hardening-tcp 70, 0 FAIL,
  each "All tests passed" (logs `build/test-tmp/goose/a5p2-logs/`, console
  `a5p2-suites.log`, `a5p2-suites2.log`). `./uv check complexity`:
  "Checked 426 Haskell files (max complexity 8)", VM_RESULT=PASS, twice
  (`a5p2-complexity.log`, `a5p2-complexity2.log`). Not run by this task:
  `./uv build`, `./uv test`, `secure-mvp-strict`, `./uv check` as a whole,
  the strict build dir, UAT-13/15/16/18/19 on an installed package.
- **Review of A5 part 2, B1 — fixed 2026-12-19 (same working tree, still
  uncommitted).** The review found the dialogs test of the relay-only
  request rule unable to fail: both of its requests were made by card, so
  `map prByCard left == [True]` only said "one request remains", and an
  inverted rule (the direct one kept, the relayed one closed) passed it.
  Fix in `test/Test/TUI/Sim/Dialogs.hs` only: the assertion names the
  request that stayed (`map prAddress left == ["relayed-request"]`), keeps
  `length left == 1` explicit and still checks the card flag. No product
  change (`RuntimeReach.enterRelayOnly` is right). **Mutation check:** with
  the rule inverted in `RuntimeReach.hs` (keep the direct one) the suite
  fails, `got: (2,1,["direct-request"],[True],True,0)`, i.e. the old
  assertion would have passed (`a5b1-mutation2.log`,
  `a5b1-mutation-suite-tui-sim-dialogs.log`; `a5b1-mutation.log` is a
  first attempt whose mutated line had a parenthesis unbalanced, a parse
  error); the file was restored byte-identical (sha256 and the diff
  against HEAD compared) before the final run. Found on the way: the same
  change had 12 lines over 120 columns in `Dialogs.hs`, `CardReach.hs`
  and `RelayRuntime.hs` (none in HEAD), which `./uv check lint` refuses
  (the gate's own grep); wrapped, no token changed. Review N7: the two
  "UAT-13/15/16/19" of the part-1 and part-2 entries read 18/19 as the
  rest does. Run on this tree (one VM job,
  `build/test-tmp/goose/a5b1-check.sh` inline to `./uv exec`; console
  `a5b1-check2.log`, copies in `a5b1-logs/`; `a5b1-check.log` is the same
  job before the wrapping): `devbuild.sh` rc=0, 0 error and 0 warning
  lines (the three test modules recompiled); `suites.sh` with the 11
  suites of part 2: every rc=0, 0 FAIL, tui-sim-dialogs 80 PASS,
  privacy-switches 32, reach-mode 27, lock-workflow 12, relay-runtime 41,
  card-reach 24, contact-card 4, tui-sim-settings-edge 36, live-relay 38,
  presence-sync 11, hardening-tcp 70; `cabal run check-complexity`:
  "Checked 426 Haskell files (max complexity 8)". Not run: `./uv build`,
  `./uv test`, `secure-mvp-strict`, `./uv check` as a whole (the
  driver's). Left for the lead, non-blocking: N2 (relays chosen at the
  start of a dial: relay-only switched on meanwhile joins record-named
  relays), N3 (status for a record of relays only in direct only), N4 (one
  status not generation-guarded), N5 (`cardRelayFailed` text for offline
  and a refused handshake), N6 (LIVE-RELAY.md "verified contacts with a
  capability").
- **Open (A5 remainder, in order).** WF-08: a learned address for the
  record (self-announcement, dial-back) — the learned address is built
  (part 3, below); the DHT self-announcement with dial-back is the owner's
  decision. Dandelion++ publication, N1 relay
  announcements, N2 distinct-network count, N3 cached and decoy lookups.
  T01/T03 review of the label; **T04 review of the card slot rid**; the
  independent review; REV-05/REV-07 on the installed package.

**A5 Dandelion++ publication of presence records, part 4 (lane A;
implemented 2026-12-19, in the main checkout, uncommitted when written;
owner decision 2026-12-17; NODE-EXCHANGE.md section 4 "Built"):**

- **The gap.** The node that stores a presence record saw the address of
  the publisher: the publisher sent `Store` to the closest nodes itself.
  `Network/Dandelion.hs` had the stem/fluff coin, the epoch and the
  jitter, and nothing used them for publication (DHT-NETWORK-PLAN 4.2).
- **Design (NODE-EXCHANGE.md section 4).** The publisher sends its record
  in the new DHT request `StemStore` (type byte 0x0C: NodeId(32),
  len(4)+key, len(4)+value, hops(1); at most 10 hops) to one stem
  successor of the epoch. Every 10 minutes a node draws two distinct
  dialable nodes of its routing table at random; each incoming stem
  neighbour is mapped to one of the two for the epoch (never back to the
  sender), and each of the node's own records goes to either of the two,
  chosen per record (review B2, 2026-12-19: Dandelion++ chooses per
  transaction; the design's "one fixed successor" is an open owner item),
  the other when that one does not acknowledge. A node that receives a `StemStore` forwards
  it to the mapped successor or fluffs it: with probability 0.1, at 10
  hops, with no dialable node or when its fail-safe list is full, it
  keeps the record and stores it at the closest nodes with the normal
  `Store`. Each hop waits 50-500 ms (the existing `stemJitter`; fifth
  review, B1, 2026-12-19: `forwardStep` drew it and discarded it, it is
  waited now); a
  relayed request is acknowledged at once and the forwarding runs on in
  the background. With no dialable node, or when neither successor
  acknowledges, the publisher fluffs directly (kept here and stored at
  the closest nodes: that path shows those nodes this node's address);
  `presence.announce` logs `stemmed_total` and `direct_total`.
- **Fail-safe.** Every node that stems or forwards a record keeps it with
  a timer of 8-14 s (at most 256 records) that starts when the successor
  it sent the record to acknowledged it (`Stem.hs` `stemNow`, the stem's
  clock: the wall clock, a fixed one in tests); a successor that does not
  acknowledge makes the node fluff once and nothing is registered (third
  review, B2: the timer used to start at the send, and ended while a gone
  successor still held it). When the timer ends and this very record is
  not under its key (the local store, then a lookup), that node stores it
  itself and at the closest nodes (`Service.hs` `stemLoop`, every second;
  each due record on its own). A stem node that drops records therefore
  cannot hide a user. The fail-safes of one record owner settle oldest
  record first, and a refused record is not reported as stored nor sent
  on (review B1, 2026-12-19; third review N5). The lookup leaves from the
  node's own address and converges on the closest nodes, the storers
  ("Residual" below).
- **What a relay does not do.** It relays only a presence v2 record under
  its own slot key, well signed and fresh (the `Store` checks; the replay
  window is not written at a relay that forwards, so the node's own
  fail-safe store of the same record is not refused later; one that
  fluffs keeps the record and writes it), never a record under a key of
  its own slot (`dhSelfKeys`, fourth review, B1, 2026-12-19: a stem path
  can come back to the publisher; refused, nothing consumed, the
  transport acknowledges it so the previous hop keeps its fail-safe), only
  from a transport-authenticated sender (Noise IK: a `StemStore` whose
  sender has no authenticated key is refused), at most 10 hops, and within
  its budget
  (`admitRelay`): 120 records per sender per 60 s at every hop (a round
  is one record per contact, a second apart; 1024 senders remembered).
  One budget: the hop count is the sender's claim and selects nothing
  (third review, B1, 2026-12-19: the second build keyed it on the wire
  hop count, so a sender that wrote 0 got 120 where an honest relay at
  hop 1 got 10; review B2: the first build's one budget of 10 refused the
  eleventh record of every round at hop 0). The stem rotation and the
  mapping draw run under one lock (`ssLock`; third review N1). In
  `DHT/Transport.hs` a `StemStore` counts against the per-connection store
  cap and is acknowledged with `Pong`, also when refused; a raw value is
  never kept. The
  first hop sees the publisher's address (it is the transport peer); the
  `Store` the storers receive comes from the node that fluffed (the
  fail-safe lookup is another matter: "Residual" below).
- **Code.** `Network/DHT/Stem.hs` (new: the stem graph, fail-safes, relay
  limit, counts), `DHT/Types.hs` (`StemStore`, `maxStemHops`),
  `DHT/RPC.hs` (the codec), `DHT.hs` (`publishOwn`, `relayStem`,
  `routeRecord`, `forwardStep`, `fluffRecord`, `runDueFailSafes`; `Store`
  and `StemStore` share `checkedPresence`/`keepRecord`; the epoch rotates
  in `maintain`), `DHT/Transport.hs` (`messageSender`, `isStoreMessage`),
  `DHT/Service.hs` (`ownSender` is the stem sender; `stemLoop`),
  `Network/Dandelion.hs` (exports `coinFlip`, `stemJitter`; the legacy API
  unchanged), `TUI/RuntimeNetwork.hs` (the counts in `presence.announce`),
  `TUI/Dialog.hs` (the Privacy panel's DHT line no longer says "until
  Dandelion++"). `publishPresence` goes through `publishOwn`.
- **Residual (threat model A69).** The epoch's successor sees the
  publisher's address (one hop). **The fail-safe lookup shows the storers
  the stem (review of A5 part 4, B1, 2026-12-19).** A node that does not
  hold the record sends `FindValue` for its key from its own address, and
  the iterative lookup converges on the closest nodes, which are the ones
  the fluff stored at: 8-14 s after every publication the publisher, and
  8-14 s after each relay every relay node, is seen by the storers by
  address, and the lookups can be timed against the store. The stem hides
  the publisher from the storers for the `Store` only. With one dialable
  node that node is the first hop and the storer. With no dialable node,
  when the fail-safe list is full (256: a path an authenticated peer can
  force), when a successor acknowledges but refuses the record (a relay
  over its forwarding budget) or drops it, when both successors are
  silent, or at a fail-safe, the record is stored from the node's own
  address (availability is chosen over the stem: a record is never dropped
  for lack of a successor). `stemmed_total` counts the records handed to a
  stem successor, refused and dropped ones included, `direct_total` those
  stored without one (review B2). Lookups still go
  straight to the closest nodes (N3). No promise against a global
  observer. N1 (relay announcement), N2 (distinct networks, relay else
  "not published: network too small") and N3 (cached and decoy lookups)
  are not built. **A stem path can come back to the publisher** (fourth
  review, B1, 2026-12-19): the successor of a sender is never that
  sender, but with two successors and few dialable nodes the path is a
  walk over the same nodes (three nodes that all know each other: back at
  hop 2 every time); the publisher refuses its own record and the
  fail-safes of the path then store it, each from its own address, so in
  a network that small the stem hides nothing for the `Store` either (an
  owner item, NODE-EXCHANGE.md section 4).
- **T01/T03 open before the wire freeze:** the `StemStore` type byte and
  layout; the parameters (epoch 600 s, 2 successors, fluff probability
  0.1, 10 hops, fail-safe window 8-14 s from the acknowledgement, 256
  fail-safes, one budget of 120 records per sender per 60 s at every hop,
  1024 senders remembered) with their consequence: a sender's surplus is
  refused, acknowledged as taken, and kept by the sender's own fail-safe
  from its own address; the wire hop count selects nothing.
- **Tests.** Suite `dandelion` is an MVP suite now (`test/shards.txt`
  `[network]`, `test/Main.hs` `secureMVPSuites`; it was in
  `post-mvp-net`): the 6 existing tests of `Network/Dandelion.hs` and 14
  new ones on in-process `DHTState` networks with a recording sender:
  `testStemCodec` (round trip, the type byte, trailing bytes, a truncated
  and an oversize message, a hop count past the limit refused, at the
  limit decoded), `testStemGraph` (the first call picks an epoch; two
  distinct dialable successors; a neighbour's fixed within the epoch and
  cleared at the next; never the sender; each successor first for own
  records over a round; one dialable node gives one successor, none
  none), `testRelayRefusals` (an unauthenticated stem, a raw value, a
  record under another key, a hop count past the limit: nothing kept,
  nothing forwarded; one budget at every hop through the relay: the last
  slot admitted at hop 3, then a claim of hop 0 and one of hop 3 both
  refused, admitted again after the window; each sender its own),
  `testRelayHopLimit`
  (fluffed at the limit, kept here, the fan-out is a `Store`),
  `testForwardStep` (hop 3 forwarded as 4 after the jitter, the fail-safe
  registered at the acknowledgement and due in the window from it; a
  silent successor gets nothing more, the node fluffs and no fail-safe is
  left), `testForwardStepWaitsJitter` (fifth review B1: a sender stamping
  each message with the monotonic clock; the `StemStore` reaches the
  successor no sooner than 50 ms after the call began and the call
  returns no sooner, within a second of the longest draw),
  `testRelaySlowSuccessor` (third review B2, at a relay: the send
  to a gone successor waits past the fail-safe window and the stem loop's
  tick runs in the wait; no `FindValue`, one `StemStore` with hop 1 then
  one `Store` fan-out, no fail-safe left), `testPublisherPaths`
  (no dialable node: one `Store`, counted direct, no fail-safe; stemmed:
  one `StemStore` of hop 0 to the successor and a fail-safe due in the
  window from the acknowledgement; the second successor asked when the
  first is silent; neither: two `StemStore`s, then two `Store`s, counted
  direct, no fail-safe left; a first successor gone past the window with
  the stem loop's tick running in the wait: no `Store` and no
  `FindValue` from the publisher, counted stemmed, the timer due in the
  window from the acknowledgement), `testFailSafe` (nothing before the
  timer; a dropped record stored by the timer: looked up, then stored at
  the closest node; a record found under its key or kept here is left
  alone; a record the replay window refuses is not sent on),
  `testFailSafeOrder` (review B1: two records of one owner under
  two keys, the newer one's timer first: nothing settles at its deadline,
  then both are kept, the older first, and the `Store` of each leaves in
  that order), `testPublisherRound` (reviews B2 and B1: eleven records a
  second apart through one successor are all relayed with hop 1, F admits
  all eleven from R, S holds all eleven, R keeps nothing, and P counts
  eleven stemmed; forty through two successors go one each, both carrying
  some), `testStemGraph` also draws the mapping of one sender from
  sixteen concurrent relays once,
  `testFluffNodeStoresNotPublisher` (renamed from
  `testStorerDoesNotSeePublisher` on review, B1; P sends one `StemStore`
  to R only, R forwards to F with hop 1, F stores at S with a `Store`; S
  holds the published record; before the fail-safe S got one message, F's
  `Store`, none from P; R kept nothing; P's fail-safe sends one
  `FindValue` for the key under P's sender ID, which the storer sees, and
  stores nothing), `testOwnRecordReturning` (fourth review B1: three
  nodes that all know each other, P's coin set to fluff; the path P to X
  to Y back to P; P keeps nothing and sends nothing but its hop-0
  `StemStore`; P, X and Y each hold a fail-safe; Y's budget untouched at
  P; Y's fail-safe stores the record with `Store`s carrying Y's sender to
  P and X; P's and X's fail-safes then store nothing),
  `testDirectPublicationRefusals` (fourth review N1: a full replay window
  still sends the record to the peer and keeps nothing, counted; a record
  refused as a replay is `Left RecordReplay`, nothing sent, not counted).
  `dht-transport` `testServerPolicy`: a `StemStore` is
  acknowledged with `Pong` and its raw value is not kept.
- **Checks (lane A; per-package only, in the VM).** `devbuild.sh` rc=0 with an empty `devbuild-errors.txt` (`a5p4-devbuild10.log`); suites rc=0 (`a5p4-suites4.log`, `a5p4-suites5.log`): `dandelion` 14/14, `dht`, `dht-record`, `dht-transport`, `dht-service`, `node-exchange`, `dht-adversarial`, `presence-sync`, `card-reach`, `dos-mitigation`, `hardening-tcp`, `tui-sim-dialogs`, `reach-mode`, `lock-workflow`, `relay-runtime`, `tui-sim-settings-edge`, `mvp-scope`, `build-profile`, `privacy-switches`, `dht-dns-bootstrap`, `tui-sim-contacts`, `network-protocol`, `presence`, `mdns`, `tui-handshake`, `chat-contacts`, `identity-startup`; the suites' build log has 0 warnings (`a5p4-suites-build.log`); `cabal run check-complexity`: "Checked 428 Haskell files (max complexity 8)" (`a5p4-complexity-run2.log`). Not run: `./uv build`, `./uv test`, `secure-mvp-strict`, `./uv check` as a whole, UAT on an installed package.
  Logs in `build/test-tmp/goose/a5p4-*`.
- **Owner items.** The independent review; UAT-13/15/16/18/19 on the
  installed package; the test-network `dht` scenario with a dropping stem
  node (MVP-09, lane B); the T01/T03 review of `StemStore`; **how the
  fail-safe checks** (review B1, asked 2026-12-19, before the wire
  freeze): as built (the storers see the lookup of every node of the
  stem, the publisher first), a check relayed through the node's stem
  successor (a new request, a T01/T03 value), a longer randomised window,
  or no check at the publisher (a direct store on timeout, which hides
  nothing); NODE-EXCHANGE.md section 4 "Open (owner decision)"; **own
  records to either successor per record and the one budget** (reviews B1
  and B2 of the second and third, asked 2026-12-19): confirm the
  per-record choice where the design says one fixed successor, and the
  budget of 120 records per sender per 60 s at every hop with the
  consequence that a sender's surplus is kept by its own fail-safe;
  **the full sender table** (1024 identities keep it full and every new
  sender's records are then refused and stored from its own address, an
  anonymity denial of service: refuse new senders as built, or evict the
  one whose window is oldest; third review N2) (NODE-EXCHANGE.md section
  4, the second "Open (owner decision)").
- **Left (A5 remainder).** N1 (relay announcement in the DHT), N2
  (distinct networks), N3 (cached and decoy lookups).
- **Review of A5 part 4, B1 — fixed 2026-12-19 (same working tree, still
  uncommitted).** The review found the residual claim untrue: the
  fail-safe check is a lookup from the node's own address
  (`DHT.hs` `settle`), it converges on the closest nodes, which are the
  storers, and so 8-14 s after every publication the publisher, and after
  each relay every relay node, is seen by the storers by address, while
  A69, this entry, CHANGELOG, STATUS and NODE-EXCHANGE section 4 said the
  storers do not see the publisher. The design is the owner's
  (NODE-EXCHANGE section 4 "Fail-safe" names the lookup), so nothing in
  the product changes. Fix: (a) every claim above says what happens (the
  `Store` the storers receive is the fluffing node's; the lookup shows
  them the stem; the stem hides the publisher for the `Store` only), and
  how the check is made is an owner item (the options above, also
  NODE-EXCHANGE section 4); the module comments of `DHT.hs`
  `runDueFailSafes` and `Stem.hs` say the same; (b) the test is scoped to
  what it shows: `testStorerDoesNotSeePublisher` is
  `testFluffNodeStoresNotPublisher`, it asserts that before the
  fail-safe S got one message, F's `Store`, and none from P, and that
  P's fail-safe sends one `FindValue` for the key under P's sender ID
  (which the storer sees) and stores nothing; NODE-EXCHANGE section 6's
  acceptance line "does not see the publisher's address" is recorded
  there as not met as written until the owner decides. No test weakened
  or removed; the suite still has 14 tests. Checks of the fix (in the
  VM): `devbuild.sh` rc=0, `devbuild-errors.txt` empty
  (`fix-a5p4-b1-devbuild.log`); suite `dandelion` rc=0, 14/14, "All tests
  passed." (`fix-a5p4-b1-suite-dandelion.log`; the wrapper log of the one
  VM job is `fix-a5p4-b1-run.log`); `cabal run check-complexity` rc=0,
  "Checked 428 Haskell files (max complexity 8)"
  (`fix-a5p4-b1-complexity.log`). Not run: `./uv build`, `./uv test`,
  `secure-mvp-strict`, `./uv check` as a whole (the driver's full gates).
  Left as the review's non-blocking N2-N4 (not changed here): a full
  fail-safe list makes the publisher store directly; the fail-safe window
  is shorter than the stem's worst case (a slow path is stored directly
  and still counted as stemmed); every forwarded relay hashes the whole
  routing table before the acknowledgement.
- **Review of A5 part 4, B1 and B2 — fixed 2026-12-19 (same working tree,
  still uncommitted; its second budget, keyed on the wire hop count, was
  removed by the third review, next entry).** Two blocking findings, one root: the fail-safe
  timers were independent per record while the replay window is keyed by
  record owner, and the relay budget was one count of 10 per sender per
  60 s for the publisher's first hop as for a relay. **B1:** two records
  of one owner whose newer one's timer ended first settled newest first;
  the replay window then refused the older one at every node that had
  kept the newer one, and `settle` reported it stored. In presence v2 the
  record owner is the slot's signing key (`Presence.hs` `deriveSlotKeys`:
  one per contact capability and epoch), so the records of one round have
  different owners; two records of one owner are two records of one slot
  (a re-publication within the fail-safe window, or a relayed replay),
  where the newer record supersedes the older under the same key. The fix
  holds for both readings: `Stem.hs` `dueFailSafes` keeps a due record in
  the list while its owner has a record still waiting with an older
  timestamp, and settles what is due oldest record first (a value that is
  not a record waits for nothing); `DHT.hs` `settle` returns whether
  `keepRecord` kept the record (`fluffKeeping`), so `runDueFailSafes`
  counts the kept ones; a record held locally no longer triggers the
  lookup (the review's N3). Test `testFailSafeOrder`: two records of one
  owner under two keys (`signRecord` with one seed), the newer added with
  a `now` 7 s smaller; at the newer one's deadline nothing settles and
  nothing is kept; when both are due both are kept, the older first, and
  the log is lookup, `Store`, lookup, `Store` in that order; before the
  fix the newer settled first, the older was refused and the test's "both
  kept" failed. **B2:** a round is one record per contact, a second apart,
  all from one sender ID to the successor fixed for the epoch; the relay
  budget refused the eleventh and every later record of a round at hop 0,
  the transport answered `Pong`, the publisher tried no other successor
  and counted the record stemmed. Fix: `admitRelay` takes the hop count
  and applies `publishBudget` (120: twice what a round can bring in a
  window, a record a second) at hop 0 and `relayBudget` (10) at hops 1-10
  (the relay-forwarding limit is recorded as a T01/T03 parameter with its
  consequence, above and in NODE-EXCHANGE section 4); `ownFirst` and the
  epoch's own successor are gone, `ownOrder` asks either successor first
  with equal probability per record (Dandelion++'s per-transaction
  choice). Tests: `testPublisherRound` (eleven records through one
  successor: R relays all eleven to F with hop 1, P counts eleven stemmed;
  forty through two successors: one `StemStore` each, both successors
  carry some); `testRelayRefusals` tests the relay budget at hop 1 and
  the publisher budget at hop 0 (`admitRelay` directly); `testStemGraph`
  tests `ownOrder` instead of the fixed own successor (that behaviour is
  removed; the test encoded it). The `wire` helper records atomically
  (eleven concurrent forwards wrote one log). Documents: the residual
  lists and the "say which happened" sentence (CHANGELOG, A69, NODE-EXCHANGE
  section 4, this entry) now say that `stemmed_total` counts refused and
  dropped records too, which the fail-safe stores from the node's own
  address, and name the full fail-safe list and the refused relay among
  the direct paths (the earlier review's N4). Nothing weakened or
  removed; the suite has 16 tests. Checks of the fix (in the VM, one job,
  `fix-a5p4-b1b2.sh`): `devbuild.sh` rc=0, the build log's error and
  warning grep empty, `devbuild-errors.txt` 0 bytes
  (`fix-a5p4-b1b2-devbuild.log`, `-devbuild-grep.txt`,
  `-devbuild-errors.txt`); suites rc=0: `dandelion` 16/16 "All tests
  passed.", `dht`, `dht-transport`, `dht-service`, `presence-sync`
  (`fix-a5p4-b1b2-suite-*.log`; the suites' build log has no error or
  warning line, `-suites-grep.txt`); `cabal run check-complexity` rc=0,
  "Checked 428 Haskell files (max complexity 8)"
  (`fix-a5p4-b1b2-complexity.log`); the wrapper: "Guest command completed
  successfully", `FIXB1B2 overall rc=0`, `rc=0` (`fix-a5p4-b1b2-run.log`).
  Not run: `./uv build`, `./uv test`, `secure-mvp-strict`, `./uv check`
  as a whole (the driver's full gates).
  Left as non-blocking: the fail-safe window is shorter than the stem's
  worst case (a slow path is stored directly and still counted as
  stemmed); every forwarded relay hashes the whole routing table before
  the acknowledgement; a successor that left the table stays in the
  epoch's pair (up to 600 s of dialling a dead node before the direct
  path); records of one owner can reach shared storers out of timestamp
  order through the stem (fewer than k replicas there; the 1 s spacing
  assumed in-order delivery).
- **Review of A5 part 4, B1 and B2 of the third review — fixed
  2026-12-19 (same working tree, still uncommitted).** **B1:** the
  admission budget was selected by the wire hop count, which the sender
  claims: `admitRelay` applied `publishBudget` (120) at hop 0 and
  `relayBudget` (10) at hops 1-10, so a sender that wrote 0 got 120
  records per 60 s where an honest relay at hop 1 got 10, and the relay
  of a round was refused from its eleventh record on (acknowledged as
  taken, stored from the relay's address by its own fail-safe 8-14 s
  later); the tests encoded it (`testRelayRefusals` g-l asserted the two
  budgets; `testPublisherRound` only that R sent eleven and nothing
  failed). Fix: one per-sender budget (`publishBudget`) at every hop,
  `admitRelay` no longer takes the hop count, `relayBudget` removed, and
  its parameter lists swept (Stem.hs header, NODE-EXCHANGE section 4,
  CHANGELOG, A69, this entry, MVP-IMPLEMENTATION-STATUS). **B2:** the
  fail-safe timer started when the record was sent, before any successor
  acknowledged: a gone or slow successor holds the send for the
  transport's connect and exchange timeouts (about 13-26 s with the
  retry), past the 8-14 s window, so `settle` found nothing under the
  key, stored the record from the publisher's own address while the stem
  send was still in flight, and the record was then counted `stemmed`;
  the same at a relay (a direct store, then a second fan-out when the
  send returned without an acknowledgement). Fix: the fail-safe is
  registered when a successor acknowledges, with the time of the
  acknowledgement (`Stem.hs` `stemNow` and the stem's clock, the wall
  clock unless a test sets another; `trySuccessors` returns the ack time
  at the publisher, `forwardStep` registers after the ack at a relay); a
  node whose successor does not acknowledge fluffs once and registers
  nothing; a full list before the send means no stem, a full list at the
  acknowledgement means the record is stored here as well (fail closed).
  Also, as the lead directed: **N1** the stem rotation and the mapping
  draw run under one lock (`ssLock`) and the lookup-or-insert is one
  `atomicModifyIORef'` (`mappedIndex`); **N2** (`testRelaySlowSuccessor`)
  a logging sender that returns Nothing and runs the stem loop's tick in
  the wait: one `StemStore` with hop 1, then one `Store` fan-out, no
  fail-safe left; **N3** `fluffRecord` is the fan-out only and
  `fluffKeeping`/`fluffHere` call it only for a record the replay window
  kept (`testFailSafe` asserts it); **N4** stale text (PresenceSync's
  header on the DHT leg, the `testStemGraph` header, `dht-transport`'s
  "nothing relayed" is shown with a stem sender that is asked for
  nothing); **N5** the full sender table (1024 identities keep it full:
  every new sender's records are refused and stored from its own address,
  an anonymity denial of service) is named in A69's residual,
  NODE-EXCHANGE section 4 and the owner items; **N6** `runDueFailSafes`
  settles each due record on its own (one that throws counts as not kept,
  the others still run). The review's N3 (the Privacy panel's DHT line
  promised more than A69 holds) is reworded: the storers still see a
  check from this address, and with no other node known the record goes
  from this address. Tests: `testPublisherRound` asserts that F admitted
  all eleven from R and S holds all eleven; `testRelayRefusals` asserts
  the one budget through the relay (a claim of hop 0 refused no later
  than one of hop 3) and on the sender table; `testPublisherPaths` gains
  a first successor gone past the window (no `Store`, no `FindValue`,
  counted stemmed, the timer due in the window from the acknowledgement)
  and "no fail-safe left" when neither acknowledges; `testForwardStep`
  asserts the fail-safe at the acknowledgement and none without one;
  `testStemGraph` draws one sender's mapping from sixteen concurrent
  relays once. Nothing weakened or removed; the suite has 17 tests.
  Mutation check: with the two defects put back (the budget keyed on the
  hop count; the fail-safe registered before the send) the suite fails
  (`mut-r3-suite-dandelion.log`); the sources were restored byte for byte
  (`mut-final/sha256.txt`). Checks of the fix (in the VM, one job,
  `fix-a5p4-r3.sh`): `devbuild.sh` rc=0, the build log's error and
  warning grep empty, `devbuild-errors.txt` 0 bytes
  (`fix-a5p4-r3-devbuild.log`, `-devbuild-grep.txt`,
  `-devbuild-errors.txt`); suites rc=0: `dandelion` 17/17 "All tests
  passed.", `dht`, `dht-record`, `dht-transport`, `dht-service`,
  `node-exchange`, `dht-adversarial`, `presence-sync`, `card-reach`,
  `dht-dns-bootstrap`, `tui-sim-dialogs`, `reach-mode`, `relay-runtime`,
  `hardening-tcp`, `network-protocol`, `dos-mitigation`
  (`fix-a5p4-r3-suite-*.log`; the suites' build log has no error or
  warning line, `-suites-grep.txt`); `cabal run check-complexity` rc=0
  (`fix-a5p4-r3-complexity.log`); the wrapper log is
  `fix-a5p4-r3-run.log`. Not run: `./uv build`, `./uv test`,
  `secure-mvp-strict`, `./uv check` as a whole (the driver's full gates).
  Left as non-blocking: a successor that left the table stays in the
  epoch's pair (up to 600 s of dialling a dead node before the direct
  path: the fail-safe no longer fires in that wait, the send itself still
  takes the transport's timeouts); every forwarded relay hashes the whole
  routing table before the acknowledgement; records of one owner can
  reach shared storers out of timestamp order through the stem.

- **Review of A5 part 4, B1 of the fourth review — fixed 2026-12-19 (same
  working tree, still uncommitted).** **B1:** a stem path could come back
  to the publisher. `successorFor` excludes the previous hop only; with
  two successors and few dialable nodes the path is a random walk over
  the same nodes (three nodes that all know each other: P to R to F back
  to P at hop 2, every time). The publisher accepted its own record
  (`relayStem`: a valid record of its own slot, the sender authenticated,
  the budget admitting), `routeRecord` drew the coin, and with it set to
  fluff `fluffHere` kept the record and fanned `Store`s out to the closest
  nodes from the publisher's address while `publishOwn` had counted it
  stemmed, which contradicted "the `Store` the storers receive comes from
  the node that fluffed, not from the publisher"; with the other outcome
  it forwarded its own record on and registered a fail-safe as a relay of
  it. Fix: `relayStem` refuses a `StemStore` under a key of the node's own
  slot (`dhSelfKeys`; `announcePresence` registers it before
  `publishOwn`) before anything else: `StemRefused`, nothing kept, nothing
  relayed, nothing fanned out, the sender's budget untouched; the
  transport acknowledges it, so the previous hop registers its fail-safe
  and the record reaches the DHT through it. No wire or stored value
  changed. The loop is named in the residual lists (A69, CHANGELOG,
  NODE-EXCHANGE section 4, this entry, STATUS) and is an owner item
  (NODE-EXCHANGE section 4 "Open (owner decision)": confirm, or name
  another handling; the record carries no path state). Also fixed, the
  same review's non-blocking findings: **N1** since the third review the
  direct path fanned out only for a record the publisher's own replay
  window kept, so a publisher whose window was full (512 owners, never
  evicted) kept nothing, sent nothing and got `Right 0`, which
  `publishPresenceRound` counts as announced (the record existed
  nowhere): `keepRecordE` returns the window's error (`keepRecord` is it
  as a yes), `fluffKeeping` returns `Either RecordError (Bool, Int)` and
  still sends the record to the peers unless the refusal is
  `RecordReplay` (a newer record of its owner is kept here: nothing sent,
  `Left RecordReplay`), `withoutStem` counts `direct_total` only for a
  record kept or sent, `publishOwn` returns the `Either` and
  `publishPresence` passes it on (`PresenceSync` already reads a `Left`
  as a failed DHT leg). A relay that fluffs is unchanged: a record its
  window refuses is not sent on there, the previous hop's fail-safe
  covers it. **N2** three assertions did not test what they said:
  `testForwardStep` e (the silent successor's sender logged nothing, so
  the count was always 1; now a logging sender and the exact log: hop 3,
  hop 1, the fluff's one `Store`), `testRelayRefusals` f (read before a
  wrong forward would have left after the jitter; now 600 ms later, and
  the two admitted records of the budget part each left once with the
  next hop count), `testFailSafe` h (a lookup answered "not found" left
  the count at 0 too; now a log of its own stays empty). **N3** stale
  text: the suite counts (HANDOFF said 10 new and listed 11; CHANGELOG
  said 10), `announcePresence`'s "the policy is not acted on yet", and
  "the replay window is not written at a relay" (true for a relay that
  forwards; one that fluffs keeps the record and writes it; A69,
  NODE-EXCHANGE section 4, this entry, STATUS, CHANGELOG). **N4** (the
  replay window of 512 owners never evicted, after which a node refuses
  every record until it restarts) is pre-existing and outside this diff:
  named here as context, not changed. Tests: `testOwnRecordReturning`
  (new: P, R, F all know each other, P's coin set to fluff; the path is
  hop 0 from P, hop 1 to the other relay, hop 2 back to P; P keeps
  nothing and its one message is the hop-0 `StemStore`; no `Store`
  before the fail-safes; P, X and Y each hold one fail-safe; Y's budget
  untouched at P; Y's fail-safe keeps the record and the `Store`s P and X
  receive carry Y's sender; P's and X's fail-safes then find it and store
  nothing), `testDirectPublicationRefusals` (new: a full window: one
  `Store` to the peer, nothing kept, counted direct; the same second
  again: `Left RecordReplay`, nothing sent, counted once). The `i`
  assertion of `testFailSafe` reads `Left RecordReplay` where it read
  `(False, 0)` for the same fact (the type of `fluffKeeping` changed).
  Nothing weakened or removed; the suite has 19 tests. Mutation check
  (`mut-r4.py apply`, `mut-r4.sh`, `mut-r4-run.log`,
  `r4-logs/mut-r4-suite-dandelion.log`): with the refusal removed and the
  fan-out again for a kept record only, the suite is **16/19**, failing
  exactly the new assertions: "P refused its own record: nothing kept",
  "nothing fanned out or forwarded from P", "no Store before the
  fail-safes", "the refusal consumed none of Y's budget at P", "Y's
  fail-safe kept the record", "the Store's P and X receive carry Y's
  sender" (B1); "a full window: the record still goes to the peer", "one
  Store, under the slot key, to the peer", "the same second again:
  refused as a replay, not announced", "counted once", and
  `testFailSafe`'s "a record the replay window refuses: not kept, no
  peer asked" (N1). The sources were restored byte for byte
  (`mut-r4/tree-before.sha256`). Checks of the fix (in the VM):
  `devbuild.sh` rc=0, `DHT.hs`, `PresenceSync.hs` and
  `Test.Network.Dandelion` recompiled, the error and warning grep on
  `devbuild.log` 0 matches, `devbuild-errors.txt` 0 bytes; suites rc=0:
  `dandelion` 19/19 "All tests passed.", `dht`, `dht-record`,
  `dht-transport`, `dht-service`, `node-exchange`, `dht-adversarial`,
  `presence-sync`, `card-reach`, `dht-dns-bootstrap`, `tui-sim-dialogs`,
  `reach-mode`, `relay-runtime`, `hardening-tcp`, `network-protocol`,
  `dos-mitigation` (the suites' build log has no error or warning line);
  `cabal run check-complexity` rc=0, "Checked 428 Haskell files (max
  complexity 8)". The first job (`fix-a5p4-r4.sh`, `fix-a5p4-r4-run.log`)
  was cut by the launching shell's five-minute timeout after devbuild and
  the suites had passed, with the complexity step under way; that step
  ran again on its own (`complexity-r4.sh`,
  `fix-a5p4-r4-complexity-run.log`, rc=0). Logs in
  `build/test-tmp/goose/r4-logs/fix-a5p4-r4-*`. Not run: `./uv build`,
  `./uv test`, `secure-mvp-strict`, `./uv check` as a whole (the driver's
  full gates).
  Left as non-blocking: a successor that left the table stays in the
  epoch's pair; every forwarded relay hashes the whole routing table
  before the acknowledgement; records of one owner can reach shared
  storers out of timestamp order through the stem; the replay window
  never evicts (N4 above); after a restart the node does not know the
  slot keys of the epoch before (a record of its own from before the
  restart, still within its TTL and in flight in a stem, could be
  relayed by it for the seconds a path holds it).
- **Review of A5 part 4, B1 of the fifth review — fixed 2026-12-19 (same
  working tree, still uncommitted; lead direction 2, 17:25 UTC).** **B1:**
  the hop jitter was drawn and never waited. `stemJitter` returns the
  delay in microseconds and does not sleep (the legacy router does
  `stemJitter` then `threadDelay`), and `forwardStep` read
  `_ <- stemJitter`: every relayed `StemStore` left at once, its 50-500
  ms draw dropped, while this entry, the CHANGELOG, NODE-EXCHANGE section
  4, `Stem.hs`'s fail-safe window comment and the package report all
  said each hop waits. The tests did not catch it: `testForwardStep`
  calls `forwardStep` synchronously and reads the log after it returns,
  which holds with and without the wait. Fix: `forwardStep` waits the
  draw before the send (`stemJitter >>= threadDelay`; `threadDelay`
  imported), the comment of `Stem.hs` (`failSafeMinSeconds`: a stem hop
  waits 50-500 ms, at most 10 of them, each round trip bounded) is true
  now and unchanged. No wire or stored value changed; the in-process
  waits that depend on a forward (`testOwnRecordReturning` and
  `testPublisherRound` `within 80` = 4 s, `testRelaySlowSuccessor`
  `within 20` = 1 s for one hop) still fit. Tests: `testForwardStepWaitsJitter`
  (new: a sender that stamps each message with the monotonic clock; the
  one `StemStore`, with the next hop count, reaches the successor no
  sooner than 50 ms after the call began, the call returns no sooner
  than that and not a second past the longest draw (500 ms), and the
  fail-safe is registered at the acknowledgement); `testRelayHopLimit`
  reads "no `StemStore` leaves" past the longest jitter (`pastJitter`;
  it read as soon as the `Store` appeared, which says nothing about a
  forward still waiting); `testRelayRefusals` compares its two forwarded
  records by hop count (`sortOn stemHops`), not by order: the assertion
  "the two admitted records left once each, nothing of the refused ones"
  is the same, but each forward draws its own jitter now, so which
  leaves first is drawn (with the fixed order the suite passed two runs
  and failed the third).
  Nothing weakened or removed; the suite has 20 tests (14 new).
  Mutation check, in the same VM job on the VM's own copy of the source
  (`fix-a5p4-r5.sh`: the import and the line put back to `_ <-
  stemJitter` after the checks on the fixed tree; the host tree is not
  touched, `r5-logs/tree-final.sha256`): the suite is **19/20**, failing
  exactly "it reached the successor after 0 ms: not before the shortest
  jitter" and "forwardStep returned after 0 ms: no sooner than the
  shortest jitter, within a second of the longest"
  (`r5-logs/final/mut-r5-suite-dandelion.log`). Checks of the fix (in the
  VM, `UMBRAVOX_VM_MEM_MB=11264 UMBRAVOX_VM_CORES=3`, one job,
  `fix-a5p4-r5-run4-final.log`): `devbuild.sh` rc=0, `DHT.hs` and
  `Test.Network.Dandelion` recompiled (run 1,
  `fix-a5p4-r5-run-killed-at-5min.log`), the error and warning grep on
  `devbuild.log` 0 matches, `devbuild-errors.txt` 0 bytes; suites rc=0:
  `dandelion` 20/20 "All tests passed." (the new test measured 351 ms),
  `dht`, `dht-record`, `dht-transport`, `dht-service`, `node-exchange`,
  `dht-adversarial`, `presence-sync`, `card-reach`, `dht-dns-bootstrap`,
  `tui-sim-dialogs`, `reach-mode`, `relay-runtime`, `hardening-tcp`,
  `network-protocol`, `dos-mitigation` (the suites' build log has no
  error or warning line); `cabal run check-complexity` rc=0, "Checked 428
  Haskell files (max complexity 8)". Earlier jobs on the way: the first
  was cut by the launching shell's five-minute timeout with the
  complexity step under way (devbuild and the suites had passed); the
  second passed everything and its mutation showed the "returned after"
  assertion held on the old code (it compared the return with the send,
  not with the jitter: vacuous), so it compares with the shortest jitter
  now; the third failed `testRelayRefusals`' fixed order (above). Logs in
  `build/test-tmp/goose/r5-logs/` (`run1-killed-at-5min/`,
  `run2-pre-c-fix/`, `run3-fail/`, `final/`). Not run: `./uv build`,
  `./uv test`, `secure-mvp-strict`, `./uv check` as a whole (the driver's
  full gates), `./uv check lint` (lint by hand on the two edited `.hs`
  files: no tab, no line over 120, no trailing space).
  Not changed, the review's non-blocking findings (lead direction 2:
  items in TODO.txt, not in this package): N1 the comment at the full
  fail-safe list says "counted stemmed" where `withoutStem` counts
  `direct_total` (the behaviour is the conservative one); N2 the own-key
  refusal returns before `checkedPresence`, so a probe `StemStore` under
  the node's own slot key costs no Ed25519 verify (a peer holding a slot
  key can time the `Pong`); N3 the fluff's `Store`s and the fail-safe
  lookup use two metrics (`deriveNodeId key` vs `NodeId key`), so a
  lookup that misses makes `settle` store from the node's own address,
  the publisher included (pre-existing; for the MVP-09 testnet); N4 due
  fail-safes settle one after the other behind the transport's timeouts
  (liveness); N5 `dhSelfKeys` never drops a slot key; N6 a stale "17/17"
  in REVIEW-2026-12-18-v0.7.0.md. Observation for T01/T03 (not changed):
  with the jitter waited a stem path of n hops takes up to 0.5 n s
  before the fluff stores the record, against the fail-safe's shortest
  window of 8 s.

**A5 A learned address for the card reach record, part 3 (lane A;
implemented 2026-12-19, in the main checkout, uncommitted when written;
review R03, WF-08; CONTACT-CARD.md section 3):**

- **The gap (WF-08).** A card made without an address could name one in its
  reach record only when the owner advertised an endpoint ("no advertised
  endpoint and no relay" otherwise): a user who does not know their own
  address had nothing to publish. The self-announcement of a client's DHT
  listen address with a dial-back check is the owner's decision (TODO,
  NODE-EXCHANGE.md) and is not built; this part learns the address for the
  record only.
- **Design (CONTACT-CARD.md section 3, "A learned address").** Observe: a
  new DHT request `ObservedAddr` (type byte 0x0A) answered by
  `ObservedAddrReply` (0x0B: NodeId + len(1) + family(1) || raw(4|16)) with
  the source address of the request's TCP connection
  (`DHT.Transport.serveDHTConnectionObserved`, `observedAddrOf`;
  `DHT.handleMessageObserved`; a transport that knows no address answers
  nothing). Refuse: `UmbraVox/Network/AddressLearn.hs` (new) takes only
  global unicast addresses (`publicObservedHost`: loopback unless
  allow_loopback, private, CGNAT, link-local, documentation, multicast and
  reserved IPv4 refused; IPv6 `::`, `::1`, v4-mapped, fc00::/7, fe80::/10,
  2001:db8::/32, ff00::/8 refused). Verify: a self-probe —
  `Protocol.Handshake.handshakeProbe` dials IP:listenPort as a holder
  would (the card's knock, pinned to the user's own fingerprint) through
  the responder's key confirmation (msg4); only the user's own listener
  completes it (`Network.Listener.inboundDecision` returns
  `CompleteAndClose` for its own X25519 key: nothing registered, event
  `listener.own_probe`; the same in `RuntimeRelay.acceptCardRelayed`).
  Publish: `TUI.RuntimeNetwork.learnCardReachAddress`, first in
  `presenceAnnounceHook` (every 15 minutes; round bounded at 45 s, probe
  at 20 s), keeps the address in `cfgLearnedEndpoint`, forgotten when the
  listener restarts or the DHT stops; `cardReachInputs` names it when
  nothing is advertised (an advertised endpoint wins); the refusal text is
  now "no address to publish and no relay". The consents are part 1's
  (online, unlocked, relay-only off, requests card, a card made), plus
  nothing advertised.
- **Rejected.** A peer dial-back with TCP-level evidence (a lying peer can
  dial the true address after naming a false one; a port-scan vector);
  msg2 alone (a replayable bundle); two agreeing peers (Sybil); a fresh
  probe identity with a probe knock kind (more invasive). The user's own
  identity in the probe exposes nothing beyond what a card holder has:
  identity to address is what presence and the record publish.
- **Residual (threat model A68).** The probe comes from the user's own
  host: a host firewall or a NAT may admit what the Internet cannot reach
  (a holder falls back to the card's addresses and the relays); behind NAT
  without a port forward the probe normally fails and nothing is
  published; the learned address is not used for the pairwise presence of
  contacts (open); whether Internet discovery with a card should open the
  listener is the owner's decision (`inboundPathOpen` unchanged).
- **Open for T01/T03.** The type bytes 0x0A and 0x0B and the reply layout
  (NodeId(32) + len(1) + family(1) + raw(4|16)).
- **Tests.** `card-reach` (46 PASS): `testObservedCodec` (round trips,
  five malformed or oversize inputs, the reply through
  `handleMessageObserved`, `observedAddrOf`/`observedAddrHost`, an IPv6
  host rendered and parsed back), `testLearnPolicy` (the refused ranges,
  loopback only where allowed, the reply's sender and shape, one round
  with a fake peer and a fake probe: the order asked, the fallback after a
  refused answer or a failed probe, the reasons), `testDHTLeg` b2 (the
  real service node answers 127.0.0.1), `testInputs` (a learned address
  is named, an advertised one wins, the new refusal text).
  `hardening-tcp` (76 PASS): `testLearnedAddressPublished` (the
  application's round refuses the loopback observation; with loopback
  allowed the round learns the listener's address through the real probe;
  nothing is registered on the listener; a closed port and a listener
  without the card knock fail the probe; another identity at the address
  fails the pin; the record names the learned address and a card request
  whose card has no address arrives through it).
- **Run (one VM job each; `build/test-tmp/goose/a5p3-*`).** `devbuild.sh`
  rc=0, 0 error and 0 warning lines (`a5p3-devbuild11.log`,
  `a5p3-devbuild11-errors.txt`; runs 1 to 10 are the iterations: names out
  of scope after refactoring (`ikX25519Public`, `tAddr`, `dhSelfId`,
  `cardReachInputs`), partial `head`/`!!`, an unused import, a shadowed
  `round`, test type errors, two string gaps without their closing
  backslash, and an IPv6 host rendered with four digits per group, now
  `showHex`). `suites.sh` with 28 suites (`a5p3-suites.log`): every rc=0
  but `card-reach` then (three assertions on the IPv6 rendering and an
  expected byte string, fixed) and `end-to-end` (soak group) rc=1, "bob:
  ratchet refused: NoSendingChain" — pre-existing: that soak test has the
  responder send first, which 890ef8a6 (2026-12-17) refuses, and the test
  last changed 2026-12-04; it is in no required shard; left for the soak
  lane. After the fix (`a5p3-suites3.log`): card-reach, dht-transport, dht
  and hardening-tcp rc=0. `cabal run check-complexity`: "Checked 427
  Haskell files (max complexity 8)" (`a5p3-complexity-run.log`). Not run:
  `./uv build`, `./uv test`, `secure-mvp-strict`, `./uv check` as a whole,
  UAT on an installed package.
- **Owner items.** The DHT listen-address self-announcement with
  dial-back; whether Internet discovery with a card should open the
  listener; a peer dial-back for external reachability evidence; the
  learned address for the pairwise presence of contacts; the independent
  review; UAT-13/17 on the installed package.
- **Left (A5 remainder).** Dandelion++ publication (built the same day:
  section 2, "A5 Dandelion++ publication of presence records, part 4")
  and N1–N3 (UAT-13/15/16/18/19 on the installed package).

**A5 Relay announcements in the DHT, part 5 (N1; lane A; implemented
2026-12-19, review fixed 2026-12-22, uncommitted when written; owner decision
2026-12-17; NODE-EXCHANGE.md section 5 "N1 built"):**

- **The gap.** A public relay was reachable only through its printed
  entry; nothing let a user find one (N1 of NODE-EXCHANGE.md section 5).
- **Design.** Off by default: `relay_announce = on` (switch
  `--relay-announce`), warned about at the start of `umbravox relay`; it
  needs `relay_host` (the default `<host>` is refused) and `dht_bootstrap`
  nodes and takes `relay_dht_port` (default 7854), else the start is
  refused (fail closed). The relay then runs a DHT node of its own (a
  fresh key per boot: its relay key is never used in two protocols) and
  publishes its entry every 900 s as a `SignedRecord` in the new namespace
  `uv-relay-announce-v1` under the key of its owner,
  `SHA-256("UmbraVOX-DHT-RelayAnnounce-v1" || owner)`, so only the
  announcer writes its slot; TTL 3600 s. The owner key is Ed25519 of a
  seed derived from the relay's X25519 secret (HKDF-SHA256, salt
  `UmbraVOX_RelayAnnounceKey_v1`, info `ed25519`): no conversion
  primitive, no second key file. Payload `version(1) || port(2) ||
  hostLen(1) || host || relayKey(32)`; the host is strictly bounded (ASCII
  letters, digits, `.`, `-`, `:`, 1..253, a letter or digit first and
  last, no `..`), so a listing carries no markup. Stored with a plain
  `Store` at the closest nodes (`fluffKeeping`; a public relay announces
  its own address, so no stem); `Store` and `StemStore` keep a record of
  either namespace only under its own slot, fresh, signed, payload that
  decodes (`checkedRecord`). Listed through the new DHT messages
  `ListRelays` (0x0D) and `ListRelaysReply` (0x0E: count(1) + [len(2) +
  raw]; at most 8 records, 2048 bytes each, 3000 together; more does not
  decode): a node keeps at most 32 announcements (newest first, one per
  slot) and answers once per requester per 60 s (as `SampleNodes`; a
  refused request gets an empty list). A client asks 3 random dialable
  nodes of its own table, keeps only a reply that names the node asked,
  checks every record itself and shows at most 8. **The client never uses
  a listed relay**: Settings > Discovery > 6 opens the Announced relays
  dialog (the warning; `a`/Enter puts the selected entry into the existing
  relays prompt, whose confirmed list is `CmdSetRelays` = the only way a
  relay is configured; `r` lists again); offline, relay-only and
  discovery off say so instead of listing. The relay is authenticated
  where it matters, by the Noise IK handshake against the key of the entry
  the user added.
- **Code.** `Network/DHT/RelayAnnounce.hs` (new), `DHT/Types.hs`
  (`ListRelays`, `ListRelaysReply`), `DHT/RPC.hs` (codec, bounds),
  `DHT/Transport.hs` (`messageSender`), `DHT.hs` (`dhRelayAnnounces`,
  `checkedRecord` for both namespaces, the `ListRelays` dispatch,
  `publishRelayAnnounce`, `listAnnouncedRelays`), `Runtime/RelayNode.hs`
  (`rnAnnounce`, `rnDHTPort`, `rnBootstrap`, `parseRelayArgsWith`,
  `startRelayAnnounceNode`, `announceRound`, the warning),
  `App/Options.hs` (`relay_announce`, `relay_dht_port`; the relay role's
  file), `app/umbravox/Main.hs` (`splitFileSwitches` routes
  `--relay-announce`, `--relay-dht-port`, `--dht-bootstrap` to the options
  parser; `relayDefaults`), `App/Config.hs` + `App/Startup.hs`
  (`cfgAnnouncedRelays`, `cfgAnnouncedRelaySel`), `TUI/Types.hs`
  (`DlgAnnouncedRelays`, `CmdOpenAnnouncedRelays`), `TUI/RuntimeCommand.hs`,
  `TUI/RuntimeNetwork.hs` (`listAnnouncedRelays`, under a bound, only
  with Internet discovery on, nothing after a lock), `TUI/Dialog.hs`
  (Discovery row 6, `announcedRelaysOverlayLines`), `TUI/Input.hs` (keys,
  mouse, `promptRelaysWith`), `TUI/Render.hs`; `UmbraVox.cabal` (the two
  modules).
- **Residual (threat model A70).** A record under a key that is not its
  own slot is kept nowhere (`checkedRecord`), but anyone may announce
  under a slot of its own and Sybil announcements are expected: the user's
  approval is the mitigation for use, not for finding (32 identities that
  re-store a fresh record each fill every index and listing, crowding
  honest announcements out of discovery; an owner item, below); a record
  may name a real relay's key at a wrong host (fails at the handshake,
  confusion only); the listing is the view of three nodes; nothing
  provably binds the owner key to the relay key.
- **Tests.** New suite `relay-announce` (network shard, MVP and core
  lists): the entry codec and its bounds, the keys, the record (fresh,
  expired, another key, tampered, forged, another namespace, bad entry or
  secret), the `ListRelays` codec (bounds, malformed), the index (32 kept,
  newest first, replaced, expired gone, the limiter), a leg over a real
  service node (published and kept under its slot, listed by another
  client, a second listing within the interval empty, nothing under
  another key, a raw `ListRelays` answered), and the client
  (`testClientNeverUses`: offline, relay-only and discovery off say so;
  over two real service nodes the dialog lists the relay, nothing is
  configured, Enter opens the relays prompt with the entry, confirming it
  adds it). `relay-runtime` (`testRelayNode`: the announcement refuses the
  start without a host, then without a bootstrap node; the defaults are
  off) and `options` (`testRelayAnnounceOffByDefault`;
  `testInitEverythingOff`) extended.
- **Review fixes (2026-12-22, lane A worktree `build/worktrees/lane-a`).**
  The dialog's List again button now lists again (it only reset the
  selection). The dialog's mouse handler takes the scroll offset into
  account and its page and wheel scrolling count the wrapped lines: on an
  80x24 terminal the buttons could not be clicked, a click on an entry of
  a scrolled dialog took another line and the page keys did not reach the
  end. The index drops only the stale entries, atomically, and serves the
  newest first. The tampered-payload test tampers a payload byte; the
  operator warning names the DHT service; the round's wording tells a full
  replay window from no peer; an IPv6 literal is shown bracketed; the
  residual is reworded and the crowd-out recorded as an owner item.
- **Lead review fixes (2026-12-22).** The dialog lists again unless the
  last listing succeeded (a refusal stayed on screen after the setting it
  named was turned on). The answers of the peers asked are taken in turn,
  so one peer cannot fill the 8 shown. Up/Down keep the selected entry
  drawn; the test for it showed that Up/Down never moved the selection
  (the length of the `Either` was taken, 1 for any listing), fixed.
- **Runs (2026-12-22; `build/test-tmp/agents/` of the lane-a worktree).**
  On the final tree: `devbuild.sh` rc=0, 0 errors and 0 warnings
  (`a5r2-final-devbuild.log`); `suites.sh` with 13 suites in one run, every
  rc=0 (relay-announce, relay-runtime, dht, dht-transport, dht-service,
  dht-adversarial, node-exchange, tui-input, tui-render, tui-actions,
  lock-workflow, mvp-scope, check-shards; `a5r2-final-suites.log`,
  relay-announce 60 PASS); `./uv check complexity` 430 files, max 8, passed
  (`a5r2-final-complexity.log`). Before the lead review fixes, not rerun
  since: 22 suites all rc=0 (the 13 and options, mvp-gate, dht-record,
  dandelion, presence-sync, card-reach, live-relay, reach-mode,
  runtime-log; `a5-suites-final.log`).
  Not run: `./uv build`, `./uv test`, `secure-mvp-strict`, `./uv check`
  as a whole, UAT on an installed package.
- **Owner items.** T01/T03 review of the new wire values before the wire
  freeze (the namespace `uv-relay-announce-v1`, the labels
  `UmbraVOX_RelayAnnounceKey_v1` and `UmbraVOX-DHT-RelayAnnounce-v1`, the
  payload layout, type bytes 0x0D/0x0E, TTL 3600 s, limits 32/8/3000,
  the config keys `relay_announce` and `relay_dht_port`); where the list
  lives in the final UX (A6's Bootstrap Peers and Relays modal); whether
  the answering limiter's interval should be shorter than the SampleNodes
  one; the crowd-out of honest announcements (32 Sybil identities that
  re-store a fresh record each fill every index and listing; one entry per
  announcing address, or a larger served sample; TODO UVS-05); the
  independent review; UAT-13/15/16/18/19 on the installed package.
- **Left (A5 remainder).** N2 distinct networks and N3 cached and decoy
  lookups (UAT-13/15/16/18/19 on the installed package).

**2026-12-18, first implementation step (this commit):**

- **UVS-BUILD-01 (started; UAT-31/33 partial).** `./uv build` now ends with a
  strict-profile build, packaging per `packaging/targets.json` (required:
  `linux-x86_64`, builder `dev-vm-linux-x86_64`; research targets listed,
  not built) by `scripts/dist-package-linux.sh` in the dev VM, a smoke test
  of the extracted archive in an empty environment, host validation
  (`tools/pkg/dist`: run token, exact target set, archive structure, ELF),
  and an atomic `dist/` with `BUILD-MANIFEST.json` and `SHA256SUMS`. A
  failed build leaves no `dist/` (measured: the first packaging attempt
  failed its smoke test and wrote none). `./uv check dist` verifies `dist/`
  against the checkout (also in `./uv check`); a tampered `SHA256SUMS` is
  refused (measured). Status of every package:
  `UNSIGNED-DEVELOPMENT-NOT-PRODUCTION`. Open for UVS-BUILD-01: the
  packaging stage is not yet reproducible-checked (two builds, same
  digest), the installed-package AT/UAT runs do not yet consume `dist/`,
  `./uv release secure-mvp` does not yet take its input from `dist/`, and
  the builder is the dev VM (owner qualification of the build VM for
  candidates is open, T08).
- **UVS-02/04 (partial): relationship state.** Store payload version 8
  (flags byte: verified, accepted; per-contact card token). Migration from
  1–7: verified → accepted+verified, unverified → pending (decided by the
  plan's "stored ≠ accepted"; recorded for owner/T01 review); presence
  capabilities stored by versions 1–7 are dropped (plan §8), so migrated
  accepted contacts publish nothing until the next acceptance notice
  re-issues them (direct contact knocks still work: knock entries accept
  the empty salt). Only accepted
  contacts knock, are accepted inbound, publish/look up presence, park at
  relays, get relay notices, or can be verified. Glare no longer
  auto-accepts (requests instead). New control payload `0xFF "UVRA" 0x01
  cap(32)` (acceptance notice, carries the capability the sender issues)
  promotes the peer's pending row and exchanges capabilities: **a new wire
  value, open for T01/T03 review before wire freeze**. Fixed and covered by
  regression tests (hardening-tcp, identity-store): WF-01 (pending card
  contact sends its card request), WF-02 (same-key invitation merge), WF-03
  (pending row publishes nothing), WF-04 (pending row refused inbound, not
  in knock entries; Glare bypass removed). Open: WF-05..10, card-scoped
  rendezvous, S08 simple settings (named stops still present), lock
  workflow, request rotation/expiry of card tokens, UAT runs.

Previous state follows.


Done today (see `MVP-IMPLEMENTATION-STATUS.md` for evidence):

- **Crypto assurance:** every HACL* runtime primitive has a non-HACL*
  oracle (`oracle-symmetric`, `oracle-x25519`, `oracle-ed25519`,
  `oracle-mlkem-pqclean`). Upstream Wycheproof passes on the runtime
  (`wycheproof-upstream`), as does NIST ACVP ML-KEM-768 (80/80,
  `vectors-mlkem-acvp`). No shipped code calls a Haskell reference.
- **M36E.2a (3afac92d):** `csrc/fiat/curve25519_64.c` is fiat-crypto
  v0.1.6 byte for byte, pinned and checked by `./uv check provenance`;
  `oracle-x25519` 44/44 over it.
- **AT-10 (strict client):**
  - The 25 tooling subcommands are refused.
  - `umbravox-headless` refuses unsupported options.
  - Core-file limits are 0 in the strict profile.
  - The process is non-dumpable (6fc9e2d7): `secure-mvp-strict` passes, and
    the out-of-process probe shows root-owned `/proc/<pid>` and an
    unreadable environ for the strict node, while the dev control is
    readable. The shim's review is on the owner list.
  - A disk-write audit found that only `identity.store` (0600) is written.
- **F\*:** `Spec.SHA256` passes the gate (179 s); against it the four
  `Impl.SHA256.*` modules pass (1207 s); extraction and extracted-drift pass.
- **Full runs, alone (owner order), 16 GB and 4 cores:**
  - `./uv build`: clean.
  - `./uv check`: every gate passed.
  - `./uv test`: **no result**. Run 1 was ended by the 45 min deadline at
    suite 106 of 160, without stalls. Its one failure, stale expectations in
    `tools-fstar-verify`, is fixed (139b45ad).
  - Run 2 was the same command with a 150 min host deadline. It ended after
    9009 s, in the recovery group. In it, 11 suites passed the 600 s bound
    one after another, and `transport` and `hardening-tcp` aborted with
    "Connection refused". This is **D5, reproduced with no second VM**.
  - Logs of both runs: `build/test-tmp/full/` and `build/test-tmp/full2/`
    (not committed; local).
- **Owner decision, F\* gate scope:** post-MVP modules (`Spec.VRF`) stay in
  the gate and are reported, but do not count for the MVP.
  Implementation is open.
- **D5, third defect, fixed (this commit):** `thClose` and the UDP tests
  closed a socket while its receive loop still read it. The descriptor
  number is reused by the next socket, whose datagrams the old loop can
  take. The receive loop is now the socket's only closer.
  - Seen as: `udp-transport` stalled after the 24 suites before it (two
    group runs, never alone).
  - The bisection (five chosen lists in one process) found no stall, but
    every run printed the race's uncaught server-send failures.
  - Verified in the VM: `udp-transport` 25 times in one process, 8/8 each,
    no uncaught exception; a mixed list passed. The race depends on
    timing, so there is no deterministic fault control.
  - **D5 CLOSED 2026-12-16:** `./uv test required` three times in a row,
    alone (02:49-03:30 UTC): 13, 12 and 13 min, every suite passed, no
    timeout, no uncaught exception (logs `build/test-tmp/req1..3/`).
- **Owner decisions 2026-12-16** (`OWNER-DECISIONS.md` "Test shards, suite
  scope and DNS bootstrap"):
  - `./uv test` runs the required group as shards;
  - 18 suites are post-MVP: run and reported, not counted for the MVP;
  - DHT bootstrap from a plain DNS TXT record, in the MVP, with the eclipse
    risk accepted; our own minimal resolver; the domain is configured only.

- **`./uv test` is green (2026-12-16 02:25 UTC):** the required group as
  13 shards, every shard passed, about 12 min, 0 warnings (16 GB, 4 cores,
  alone; logs `build/test-tmp/shards3/`). The two runs before it found two
  more hangs and test defects, fixed:
  - `m11-high-proto` PL-018(b) waited on a loopback pair that was never
    closed (loopback `thClose` was a no-op); the close now ends the peer's
    read, and PL-018 bounds each wait at 10 s;
  - `dht-transport` read a 200 ms timeout as "no response"; it now asserts
    the server's close.
- **PcapVerify fixed (this commit):** the entropy and nonce checks read
  the capture themselves and measure bits per byte over TCP/UDP payload
  only (the old measure counted tcpdump's 16-bit groups with headers, so
  plaintext passed). Green in the dev VM; `./uv build` clean; complexity
  gate passed.
- **`./uv check` on 6de8c947 (2026-12-16 02:48 UTC): every gate passed**
  (lint, format, license, complexity, ISA baseline with 467 objects and 10
  executables, generated headers and drift, extracted drift, provenance,
  workflows, MVP reachability, assurance, SBOM); oracle assurance "PASS
  WITH ACCEPTED DEVIATIONS" (12 documented deviations, never passes; the
  D1 warning).
- **Committed with it:** shards (`test/shards.txt`, deadlines from the
  measured times), DHT bootstrap from DNS TXT
  (`UMBRAVOX_DHT_BOOTSTRAP_DNS`, suite `dht-dns-bootstrap`), the F\* gate
  scope (`postMVPModules = [Spec.VRF]`, MVP and post-MVP counts in the
  summary) and the harness diagnostics (`suites:a,b,c`, stuck-thread
  report).

In progress:

- **`Spec.Ed25519` passes the F\* gate (2026-12-16 09:19-09:25 UTC, run
  alone):** `[PASS]`, 416 queries, none failed, 280 s; build 0 warnings,
  `tools-fstar-verify` 44/44 (log `build/test-tmp/fgate-ed2/`). It had
  never passed. Repairs found with the survey (`.t09-scratch/ed-survey.sh`,
  120 s soft Z3 bound per query; `survey-loop.sh <n>`), the map
  (`map-round.sh`, a scratch copy admitting named declarations), details
  in TODO M36E.0. `encode_decode_round_trip` and
  `on_curve_ext_implies_on_curve_affine` had no real proof and now have
  one. No statement changed, no assumption added.
- **`Spec.StealthAddress` passes the gate alone** (09:34 UTC, 29 queries,
  none failed, 53 s; `scripts/dev/fgate-mod.sh <Module>` runs a build and
  the gate on one module). `Spec.VRF` (post-MVP) is not run yet.
- **`Spec.Ed25519KAT`** (new, the six RFC 8032 KAT lemmas moved unchanged,
  Seq exposed, listed in `seqExposingModules`): not passed. Diagnostic
  (`.t09-scratch/kat-diag.sh`): `ed25519_kat1_pubkey` still in the
  normaliser after 10 min; it evaluates SHA-512, so it waits on the
  `Spec.SHA256KAT` item. Note: interrupting `./uv exec` with SIGINT left
  its QEMU running; it had to be terminated by PID.
- **SHA-2 KATs: cause found and repaired** (committed 2026-12-16):
  `UInt32/64.rotate_right` (and ChaCha20's `rotate_left`) do not reduce in
  the F* normaliser. The specs now rotate with shifts and an or (FIPS 180-4
  3.2, RFC 8439 2.1), proved equal to the ulib rotations, opaque to Z3.
  Re-extracted: the C is unchanged, only the MANIFEST source hashes.
- **Every other red F\* module repaired, survey only** (TODO "F* gate
  findings", 2026-12-16 list): Spec.SHA256, SHA512, HMAC, HKDF, Poly1305,
  ChaCha20, ChaChaPoly and Ed25519Extended pass the F\* survey
  (`scripts/dev/survey-many.sh <modules>`: 120 s soft Z3 bound per query; a
  diagnostic, **not the gate**). No statement changed, no assumption added.
  The KATs of SHA-512, HMAC, HKDF, ChaCha20 and Poly1305 moved to `*KAT`
  modules (Seq exposed), not yet run.
- **F\* gate on the repaired modules:** PASS Spec.SHA256, the four
  Impl.SHA256 modules, Spec.HMAC, HKDF, Poly1305, ChaCha20, ChaChaPoly and
  Ed25519Extended (each alone, none failed; TODO "F* gate findings").
  **TIMEOUT Spec.SHA512** at 3600 s: the val of `schedule_low_words_spec`
  (its well-formedness query) never returns. Diagnostic
  (`scripts/dev/sha512-var.sh`, variants in `build/test-tmp/sha512-var/`):
  the declaration alone passes in 16-18 s in every variant, but the whole
  module with `#restart-solver` before it (v3) times out again at 3600 s at
  the same place, so Z3 session state is ruled out (TODO "F* gate
  findings"). Pitfall: `UMBRAVOX_EXEC_TIMEOUT_MIN`
  above 360 is ignored and the job ends at the 30-minute default; a survey
  summary line can hide a cancelled query (read the failed Query-stats).
- **MVP-09 test network: code written, nothing run in a VM** (owner
  decision 2026-12-16: separate VMs without sudo, and a DNS server image that
  serves only the VMs; design and status `doc/recovery/TESTNET.md`):
  `nix/vm-testnet.nix` (flake `testnet-image`), the `testnet-image` build
  target in `nix/vm-builder.nix`, `./uv vm build-testnet-image`,
  `./uv vm testnet net-smoke` (`cmd_testnet.go`, `tools/pkg/testnet`: Go
  unit tests pass). The published seed refuses the new target: a seed has to
  be built from this tree first.
- **Test network scenarios `dht` (AT-13) and `lan` (AT-05) written**
  (committed, Go tests pass, not run in a VM): bootstrap node entry stable
  across a restart, DNS TXT bootstrap, churn reached only through DHT
  presence; mDNS both ways, no mDNS packet counted after turning it off
  (nftables counter on the network VM, positive control first), eviction;
  helpers shared with `manual`. The `dht` scenario needs the uncommitted
  bootstrap-node change below.
- **Committed and verified (2026-12-16, worktree dev VM, build 0
  warnings; suites tui-render, hardening-tcp 11/11, dht-adversarial 6/6,
  dht-service 4/4, identity-store, dht-dns-bootstrap 11/11, presence-sync
  all passed):** three findings with their fixes (TODO M45.2): the user's
  own full fingerprint is shown (Render `fullFingerprintLines`); connecting
  to a contact uses its invitation's endpoints through the pinned handshake
  (`connectToContact`, hardening-tcp `testTUIContactInvitationEndpoints`
  with the refused-identity case); a node with
  `UMBRAVOX_DHT_BOOTSTRAP_NODE=1` keeps its DHT key in `identity.store`
  (payload version 3) and shows its entry. Plus
  `testEclipseResistedByHonestPath` (AT-13). Register rows AT-06 and AT-13
  updated.
- **Presence findings fixed 2026-12-16 (TODO M45.2):** presence records were
  plaintext under a fixed key; presence v2 encrypts them under hourly slot
  keys (`doc/recovery/PRESENCE-V2.md`); the false "stem-routes" comments are
  corrected. Verified: the seven DHT/presence suites and a 0-warning build.
- The worktree `wt2` held leftovers of 2026-12-15 (an earlier copy of the
  T13/M36E.1/T14 work that main has since committed); they are saved in
  `build/test-tmp/wt2-leftovers-0141ba00/` and the worktree was reset to main.
- Pitfall: stop a VM job only with `scripts/dev/stopvm.sh` (by command
  name and checkout path); `pgrep -f <pattern>` matches the calling shell.

**A5 One network's share of the announcement index, part 6 (lane A;
2026-12-22; owner decision 2026-12-22; NODE-EXCHANGE.md section 5):**

- **The gap.** One machine with 32 identities could fill a node's index of
  32 relay announcements; a `StemStore` also admitted announcements, whose
  sender is not the relay.
- **Fix.** Indexed only from a `Store` with an observed address, at most 2
  per network (IPv4 /24, IPv6 /48, mapped and 6to4 as /24;
  `Network/DHT/Netgroup.hs`), full index: the oldest of the most
  represented network goes, own entry exempt, served one per network
  first; `StemStore` refuses the namespace. No new wire value. T01/T03:
  the prefix lengths and the quota. Residual: threat model A70.
- **Owner answers of 2026-12-22 (told by the lead; OWNER-DECISIONS.md is the
  owner's):** N2's relay fallback is built (a new LiveRelay publish frame,
  T01/T03; a relay without a DHT node refuses, the client defers); too few
  networks or silent successors: relay, else defer, and the publisher never
  stores its own presence or card reach record from its own address (not
  with silent successors, a full fail-safe list, or from its fail-safe;
  UAT-18, with a status that says so); the Dandelion arrival check is in
  the MVP (several nodes, starting at the OTHER first-hop node, the reply
  carries the record, a missing one is sent again by the other path, then
  the relay, then deferred; limits at every hop; only the last node looks
  up); client self-announcement is in the MVP as a separate opt-in setting
  (off, warned about IP tracking, never relay-only, the reachability check
  dials only the observed source address).
  Further (D22-05 to D22-10, OWNER-DECISIONS.md on lane-b, reaches this
  branch at the next rebase): a stem needs 3 distinct networks (/24, /48,
  T01/T03); 2 decoys per real lookup plus background decoy lookups at
  random times while Internet discovery is on; contacts and cards are
  tried at known addresses, then a DHT lookup, then relays.
- **Runs (2026-12-22; lane-a, `build/test-tmp/agents/a5p6-*`).**
  `devbuild.sh` rc=0, 0 errors and 0 warnings; `suites.sh` in one run, all
  rc=0: relay-announce (80 PASS), relay-runtime, dht, dht-record,
  dht-transport, dht-service, dht-adversarial, node-exchange, dandelion,
  presence-sync, card-reach, mvp-scope, check-shards; `./uv check
  complexity` 431 files, max 8, passed. Not run: `./uv build`, `./uv test`,
  `secure-mvp-strict`, `./uv check` as a whole, UAT on an installed package.

**Stopped DHT transport and bounded addresses (lane A; 2026-12-22; review F1, F2):**
`closeDHTTransport` is final (`dtClosed`), waiting checks and forwards end
(`stopChecks`); addresses kept only for table nodes plus 32 pending. Red first:
`dht-transport` (two tests), `lock-workflow` `testLockStopsDialing`.

**Own network excluded from the stem (lane A; 2026-12-22; L22-01):** `Stem.hs`
`stemCandidates` (one filter), own networks from connection sources,
advertised and learned addresses; only answered nodes count (bootstrap seeds
counted before answering: fixed); maintenance asks silent nodes while too few;
status "not published: need 3 other networks" (the testnet harness, where it
matches the old text, needs the new one; not present in this tree). Tests
`Test/Network/StemOwnNet.hs` in `dandelion`; `StemNet` nodes greet each other.

**Host-named DHT nodes count for their connected network (lane A; 2026-12-22; D22-28):**
`thPeerAddress` (TCP), a hook in `DHT/Transport.hs`, the map beside the routing
table; test `dht-transport` `testNameNetworks` (new; no red run: new interface).

**A5 arrival check through the stem, part 8 (lane A; 2026-12-22; D22-07):**

- **The gap.** The publisher's fail-safe looked its record up from its own
  address (storers saw it), and only a publisher sent a `StemStore` with hop 0.
- **Fix.** `DHT/StemCheck.hs` (new): `StemCheck`/`StemCheckReply` (0x0F, 0x10,
  T01/T03), polled, asked through the successor that did not take the record;
  one more sending, then "not confirmed"; own checks in 128 places (D22-26).
  Relays' fail-safes are unchanged. Hop counts start random and rise with
  probability 0.1 (both frames). NODE-EXCHANGE section 4 and A69.
- **Tests.** Suite `stem-check` (new, 9); `dandelion` changed where it encoded
  the publisher's lookup, hop 0 or the shared fail-safe list
  (`testFluffNodeStoresNotPublisher`, `testPublisherPaths`,
  `testOwnRecordReturning`, gate tests of the full list and the own
  fail-safe).

**A5 N2 gate and successor choice, part 7 (lane A; 2026-12-22; D22-08):**

- **The gap.** The publisher stored its own presence or card reach record
  from its own address whenever no node was dialable, neither successor
  acknowledged, the fail-safe list was full, or its fail-safe did not find
  the record; and two successors could be one machine's identities.
- **Fix.** Published only as a `StemStore`, only with dialable nodes of 3
  networks (`Netgroup.hs`; a host-name node counts for none), successors of
  two different networks; otherwise held back (`Stem.hs` `PublishHold`),
  shown in the status line and the Privacy panel, tried again at the next
  maintenance round that sees 3 networks. The fail-safe of an own record
  stores nothing. A later record counts for a fail-safe only if validly
  signed (lead review F1); an unconfirmed record buys one early round per
  announce period (F2). No exemption for tests or private ranges. No new wire or
  stored value (T01/T03: the minimum, 3).
- **Tests.** `test/Test/Network/DandelionGate.hs`: the 12 assertions of its gate tests
  failed on the old code, and 6 of the review tests (F1, F2) on the code
  before those fixes. Suites that publish now use three service nodes
  (`Test/Network/StemNet.hs`, at 127.0.1.1, 127.0.2.1, 127.0.3.1).
- **Broken and not yet laid out:** testnet `dht` (AT-13) and `journeys` (its
  DHT journey and pairing): each publisher must know nodes of 3 networks
  other than through itself.
- **Open for the lead:** the rendezvous leg still publishes from the own
  address (opt-in, not in the MVP profile); host-name bootstrap nodes count
  for no network; silent successors are kept for the epoch; an authenticated
  peer can fill the 256 fail-safes and so hold publication back.
- **Runs (2026-12-22; lane-a, `build/test-tmp/agents/a5p7-*`).**
  `devbuild.sh` rc=0, error file empty; `suites.sh` in one run, 23 suites
  all rc=0 (rerun on the final tree after the lead review): dandelion (30/30), dht, dht-record, dht-transport, dht-service,
  dht-adversarial, node-exchange, presence-sync, card-reach, relay-announce,
  relay-runtime, hardening-tcp, tui-render, tui-input, tui-actions,
  tui-types, privacy-switches, lock-workflow, options, mvp-gate, mvp-scope,
  check-shards, tui-sim; `./uv check complexity` 436 files, max 8, passed. Not run: `./uv build`,
  `./uv test`, `secure-mvp-strict`, `./uv check` as a whole, testnet, UAT on
  an installed package.

## 3. Next, in order

**How the work is run (2026-12-22):** the WIP branches are restored. goose and its drivers are not
used (z.ai usage exhausted). The method is `doc/recovery/AGENT-PIPELINE.md` "Current worker": three lanes
in worktrees, VM jobs through `scripts/dev/vmslot.sh`. Lane A does N2, N3, then A9; lane B A6, B14, B12
(B11 and B13 done); lane C A7, then A8.

**Immediately next (2026-12-19; N1 line 2026-12-22):** (a) the remainder of A5, the next `[ ]`
of the review queue, section 5, in this order: the relay publish frame (the N2
gate and successor choice are built, section 2, "part 7"), then the
Dandelion arrival check, then N3 cached and decoy lookups, then client
self-announcement (section 2, "part 6", for the owner's answers of
2026-12-22; UAT-13/15/16/18/19 on the installed package); the announcement
limit (part 6) is built and reviewed;
N1 relay announcement is built (A5 part 5, section 2, "A5 Relay
announcements in the DHT, part 5 (N1)"; 2026-12-22: restored in the lane A
worktree, reviewed and on main since its full gates passed; its wire values are T01/T03 open); Dandelion++ publication is
built (A5 part 4, section 2, "A5 Dandelion++ publication of presence
records, part 4"; its reviews are fixed, B1 of the first (how the fail-safe
checks, whose lookup shows the storers the stem, is an owner item), B1
and B2 of the second (fail-safes settle oldest first; own records go to
either successor per record, an owner item) and B1 and B2 of the third
(one admission budget at every hop; the fail-safe starts at the
acknowledgement; section 2, "Review of A5 part 4, B1 and B2 of the third
review — fixed") and B1 of the fourth (a stem path that comes back to the
publisher is refused by it, nothing kept, fanned out or consumed; the
loop in a small network is an owner item; section 2, "Review of A5 part
4, B1 of the fourth review — fixed") and B1 of the fifth (each hop waits
its 50-500 ms jitter before the forward, which a new test measures;
section 2, "Review of A5 part 4, B1 of the fifth review — fixed")), the
learned address
for the card reach record is built (A5 part 3, section 2, "A5 A learned
address for the card reach record, part 3"), and WF-08's DHT
self-announcement with dial-back is the owner's decision; T04 review of the
card slot rid is an owner item (section 2, "A5 Card requests through a relay,
part 2"); the relay path of a card request and relay-only first contact
are built (A5 part 2, see below); after it
the queue in order (A6, A7, ...), then the exit warning "live messages are
not saved" left by A3 (section 2, "A3 Lock");
(b)
UVS-BUILD-01 reproducibility check of `dist/` (two builds, equal digests) and
`./uv release secure-mvp` consuming `dist/`; (c) UVS-05 LAN/DHT N2–N3 and
WF-08 (the card-scoped rendezvous record, WF-06, the learned address
for it, Dandelion++ publication and N1 relay announcement are built: section 2, "A5 Card reach
record", "A5 A learned address for the card reach record, part 3", "A5 Dandelion++ publication of presence records, part 4" and "A5 Relay announcements in the DHT, part 5 (N1)"); (d) WF-05 relay quota (measured CGNAT
case), WF-07 signed bootstrap invitations; (e) T01/T03 review record for the
UVRA payload, store v8, the S08 settings keys, the card reach label
(`UmbraVOX-card-reach-v1`) and the relay announcement values (namespace,
labels, payload, 0x0D/0x0E; A5 part 5). A5 part 1 (the card reach record: the owner's
advertised addresses under the card's slot on the DHT, published only under
the owner's consents; a holder finds them before the card's own addresses)
is in the main checkout, uncommitted when written (2026-12-19): section 2,
"A5 Card reach record (part 1)"; A5 part 3 (the learned address, WF-08:
the owner's DHT node asks up to three peers what address they see it at,
a global unicast answer is verified by a probe of the user's own listener
pinned to the user's own identity, and the record names it when nothing
is advertised) is in the main checkout, uncommitted when written
(2026-12-19): section 2, "A5 A learned address for the card reach record,
part 3"; A5 part 4 (Dandelion++ publication: the publisher's record goes
through a stem of DHT nodes before it is stored, with the fail-safe timer;
the `StemStore` request, 0x0C, is a T01/T03 value open) is in the main
checkout, uncommitted when written (2026-12-19): section 2, "A5
Dandelion++ publication of presence records, part 4" (the blocking
findings of its reviews are fixed in the same working tree,
2026-12-19: section 2, "Review of A5 part 4, B1 — fixed", "Review of
A5 part 4, B1 and B2 — fixed", "Review of A5 part 4, B1 and B2 of the
third review — fixed", "Review of A5 part 4, B1 of the fourth review
— fixed" and "Review of A5 part 4, B1 of the fifth review — fixed"); A5
part 2 (the relay path of a card
request: the card's slot parked at the owner's configured relays, a
circuit accepted under the card's knock then the listener's own decision,
the holder joining the relays the record names and its own; relay-only
first contact; T04: the rid derivation reused with the card capability is
open) is in the main checkout, uncommitted when written (2026-12-19):
section 2, "A5 Card requests through a relay, part 2"; the blocking
finding B1 of its review (the dialogs test did not name the request that
stayed) and the over-long test lines of the same change are fixed in the
same working tree (2026-12-19; section 2, "Review of A5 part 2, B1 —
fixed"); the driver commits them and their full gates run with the batch.
S08 (simple settings
replacing the named stops; UVS-04/08, WF-10, UAT-02/16/24) is committed
locally in the main checkout (2026-12-19, not pushed): section 2, "S08
simple settings"; its full gates run with the batch before push. A2
(strict surface allowlist; R02/R04/R07/R13, REV-02/REV-03) is in the main
checkout, committed by the driver (2026-12-19, not pushed): section 2, "A2
strict surface allowlist"; its full gates run with the batch before push.
A3 (Lock, unlock and quit; WF-09, UAT-23, R06) is in the main checkout,
uncommitted when written (2026-12-19): section 2, "A3 Lock, unlock and quit";
A4 (passphrase policy; REV-D2, R05, REV-08) is in the main checkout,
uncommitted when written (2026-12-19): section 2, "A4 Passphrase policy";
the blocking finding B1 of its review (non-ASCII words counted as random
bytes) is fixed in the same working tree (2026-12-19; section 2, "Review
of A4, B1"); the driver commits them and their full gates run with the batch.
Review of v0.7.0 and the work queue: doc/recovery/REVIEW-2026-12-18-v0.7.0.md.
The batch's full gates (2026-12-19 02:20–02:58): build, `./uv test` (13
shards) and `secure-mvp-strict` passed; `./uv check` failed on lint and
assurance, both fixed uncommitted in the main checkout (section 2, "Full
gates of the 4-commit batch"). The lead commits that fix (the assurance
gate compares commit times) and `./uv check` runs again on the committed
tree before the push. The live-relay finding of TODO list E ("20 immediate
joins", which failed the next batch's `secure-mvp-strict` on 2026-12-19)
is fixed uncommitted in the main checkout (section 2, "Live relay: a
connection is closed only by its own thread"); the full gates of the
batch close it.

**How it is worked (2026-12-18):** goose lanes per `doc/recovery/AGENT-PIPELINE.md`.
Lane A (main checkout) takes the review queue's section 5 in order (A1 S08,
A2, A3 lock, A4 passphrase policy and A5 parts 1 to 4 done; the remainder
of A5, N1–N3, next) and, when it is empty, the items
above in order except (b). The step-1 work is `a752d418`; S08 and A2 are in the main checkout
(2026-12-19, not pushed).
Lane B (parallel worktree, branch lane-b): doc/recovery/HANDOFF-LANE-B.md. It owns
(b) and items 0–1 below (F* SHA512 and the F* gate); item 2 (test network) waits
until the lanes end.

**New execution precedence:** 1) reconcile approved decision and source baseline; establish actual trusted VM and prior unresolved evidence. 2) Start UVS-01 crypto/runner and UVS-BUILD-01 independently; implement shared contact state, requests, authorization, discovery/routing and bootstrap in UVS-02..08 with reviewed T01/T03/T04 gates. 3) Add UAT-01..33, execute complete installed AT/UAT and proof tests on exact dist/ artifacts, finish UVS-09..11. 4) Obtain real independent review and exact owner approval; retain R3.1+ roadmap. Do not repeat planning. Previous next-action list below remains applicable where not superseded; resolve open proof/testnet/oracle/release issues rather than discarding them.


0. **SHA512 stall, next diagnostic:** the whole module with
   `--log_queries`; at the stall, see which process spins (fstar.exe or
   z3) and replay the logged query alone in z3. A fix goes through the gate
   alone, then the 7 KAT modules.
1. **The gate on the repaired modules, each alone:**
   `scripts/dev/fgate-many.sh Spec.SHA256 Impl.SHA256.Core Impl.SHA256.SpecAux
   Impl.SHA256.Low Impl.SHA256.Api Spec.SHA512 Spec.HMAC Spec.HKDF
   Spec.Poly1305 Spec.ChaCha20 Spec.ChaChaPoly Spec.Ed25519Extended`, then the
   7 KAT modules (`Spec.SHA256KAT`, `Spec.SHA512KAT`, `Spec.Ed25519KAT`,
   `Spec.HMACKAT`, `Spec.HKDFKAT`, `Spec.ChaCha20KAT`, `Spec.Poly1305KAT`).
   A failure goes back to the survey. Then a complete `./uv verify`.
2. **MVP-09 test network** (`doc/recovery/TESTNET.md`), in order:
   `./uv vm build-seed` (the new seed knows `testnet-image`; the preflight
   checks the disk space); `./uv vm build-testnet-image`;
   `./uv vm testnet net-smoke` until it passes; then the terminal-driven
   scenarios `manual` (AT-06), `lan` (AT-05), `dht` (AT-13, DNS TXT
   bootstrap), `nat` (AT-07), `journeys` (AT-16), and the register rows.
   The seed publication stays the owner's.
3. **Release packaging** (`./uv release secure-mvp`, blocked by design until
   its gates pass). Then the installed-package AT-10 probe and AT-11 (two
   reproducible builds, a signed manifest, SBOM and NOTICE).
4. **Smaller items:**
   - the installed-client guide (MVP-07, with the T15 passphrase text);
   - the warning check for the builds of `./uv test`, `check` and `verify`.

5. **T04 live relay (open, awaiting the owner):** kept in the MVP by S1/S2,
   no code exists. Security analysis, top three, long-term architecture and
   Private mode: `doc/recovery/T04-RELAY-OPTIONS.md`. Decided 2026-12-16
   (`OWNER-DECISIONS.md` "T04 connectivity"): Fast mode kept, UPnP added
   (with conditions). Open: the MVP relay option, Private mode's contents
   (asked: contact-scoped relay plus Dandelion++, no Tor; the analysis
   proposes relay-only with no DHT publication), MVP/after split.
   **Package 1 chosen** (section 9); relay modes agreed (section 13: same
   program; contacts relaying as a client setting, public relaying as a
   headless mode without the identity store). MVP: encrypted presence with
   rotating keys, relay core, contacts relaying, public relay mode,
   Fast/Private; MVP2: port mapping incl. UPnP and UDP hole punching
   (`POST-MVP.md`; Dandelion++ publication was brought into the MVP by the
   owner on 2026-12-17 and built 2026-12-19, A5 part 4). Work list: TODO M45.3. Item 1 done in code:
   presence v2 (`doc/recovery/PRESENCE-V2.md`, `Network/DHT/Presence.hs`;
   encrypted records, hourly slot keys, storers keep only slot-bound presence
   records); independent review open. Item 2 done in code: the relay core
   (`doc/recovery/LIVE-RELAY.md`, `Network/LiveRelay/`; live-relay 30/30),
   and item 3 (relaying for contacts, `TUI/RuntimeRelay.hs`, relay-runtime
   12/12; `UMBRAVOX_RELAYS`, `UMBRAVOX_RELAY_FOR_CONTACTS`) and item 4
   (`umbravox relay --key-file PATH`, `Runtime/RelayNode.hs`). Two relay
   ordering races found and fixed (LIVE-RELAY.md "Server rules"). Next: the
   Settings controls (3b, done: Settings > Discovery 7/8) and item 5A
   (Fast/Private, done: `TUI/RuntimeReach.hs`, suite `reach-mode`, LIVE-RELAY.md
   "Fast and Private"; the four details decided 2026-12-17, OWNER-DECISIONS.md
   "Private mode details") and 5B (2026-12-17: invitations v3 carry up to 4
   relays, a relay notice runs in every pinned session, contacts' relays
   are kept in the identity store, payload v4; `SESSION-CONTROL.md`).
   With 5B, a **security finding** was fixed: the responder's Double Ratchet
   encrypted under a zero sending chain until its first received message.
   The fix is the owner's choice of 2026-12-17, the WireGuard rule
   (`OWNER-DECISIONS.md` "Ratchet start"; suite `ratchet-start`).
   `relay-runtime` failed about one run in ten after 5A: a relayed
   handshake stalled for its 30 s bound. A temporary in-memory trace (since
   removed) showed Alice stopping after receiving the whole bundle; the
   cause is a CSPRNG liveness flaw (`Crypto/Random.hs`, finding
   2026-12-17: a concurrent draw put a second state in, and the holder's
   put-back waited for another draw). Fixed; recorded in TODO and the
   CHANGELOG. The `live-relay` suite gained 40 relayed PQXDH handshakes.
   The testnet `nat` scenario (AT-07) is written (`TESTNET.md`), not run:
   it needs the test-network image (item 2 above). A contact change now
   nudges the relay runtime to park at once (it waited up to 60 s), and a
   relayed inbound session is selected like a direct one. Full `./uv test`
   of 890ef8a6: 12 of 13 shards passed; `recovery` failed because
   `hardening-recovery` let the responder send first (the refusal works);
   the test now reads the session start first and the shard's five suites
   pass. Full `./uv test` of b84de654: all 13 shards passed (162 suites).
   AT-06 decided 2026-12-17 (`OWNER-DECISIONS.md` "Unverified contacts and
   typed addresses"): design `UNVERIFIED-CONTACTS.md`, work items W1–W9.
   Expert review done (three AI reviews: protocol, usable security, threat
   model), recorded in that doc with three checked findings in today's code:
   no inbound handshake time limit (T1), Selective's key-change check never
   fires (T3), the Ed25519 half of an identity is not bound by the handshake
   (P1). T1 fixed: the inbound handshake is bounded at 15 s
   (`inboundHandshakeTimeoutUs`, test `testSilentPeersReleased`; VM run: build
   0 warnings, hardening-tcp 12/12 three times, reach-mode, relay-runtime,
   live-relay, app-startup, hardening-recovery, ratchet-start passed). A second
   review (discovery attached to the profiles, the owner's "Ambivalent" for
   a modified profile) found the strict TUI can reach Swing/Promiscuous and
   that mode switches silently turn mDNS on. The first is fixed (the strict
   build selects only Selective and Chaste; `./uv test secure-mvp-strict`
   passes, after fixing a reach-mode expectation that failed in the strict
   build since 23daf4bd). A third review (fewer modes, "3 modes + custom")
   is recorded, and a fourth (privacy slider, strict build vs toggle,
   PEX/DHT, opt-in checked at every start), which corrected a claim (the MVP
   gate does run at TUI start-up; it is not run again after a change) and
   found that no release tool builds the strict profile. Next: the owner's
   slider decision, then W1–W9 as amended.
   Owner decisions 2026-12-17 (`OWNER-DECISIONS.md`): the simple design is the
   base (one slider Selective / Chaste (default) / Private, one first-run DHT
   question, every release strict, no custom mode in the MVP), and the
   handshake identity binding is fixed: the key-confirmation transcript covers
   the bundle, bundle version 2 (`SESSION-CONTROL.md`). PEX decided
   2026-12-17: node exchange (DHT nodes only, never contacts) with
   Dandelion++ for presence publication, both in the MVP
   (`OWNER-DECISIONS.md` "Node exchange and Dandelion++", design
   `NODE-EXCHANGE.md`). All remaining details decided the same day
   (`OWNER-DECISIONS.md` "Discovery, handshake and settings details": N1 opt-in
   relay announcement, N2 relay else wait, N3 staged lookup privacy, P2
   certificate in the handshake, P7 signature labels, L1 LAN switch in the MVP,
   S1 all settings in the encrypted store, S2 config files only, no
   environment variables). First slider step done (2026-12-17): Chaste and
   Selective accept exactly the identity-store contacts (Selective refuses
   other keys until requests exist), Chaste is the default in every build,
   a mode no longer changes mDNS or storage, the legacy trust table and
   source-port TOFU are removed (TODO, CHANGELOG). Verified: build 0
   warnings; hardening-tcp 13/13 three times (new
   testUnknownPeerRefusedByDefault), reach-mode, tui-render, app-startup,
   m11-final, m11-high-smfsia, tui-sim-dialogs, mvp-scope, mvp-gate,
   relay-runtime, hardening-recovery, ratchet-start, tui-handshake,
   identity-startup passed; `./uv test secure-mvp-strict` passed. Step 2
   done the same day: one `ReachMode = Promiscuous | Selective | Chaste |
   Private` replaces ConnectionMode and Fast/Private (`TUI/RuntimeReach.hs`;
   Settings > Security > c; `UMBRAVOX_REACH=selective|chaste|private`; a
   stricter stop closes non-contact sessions). Verified: build 0 warnings;
   reach-mode (twice), hardening-tcp 13/13, tui-render, tui-sim-dialogs,
   tui-sim-settings-edge, mvp-scope, mvp-gate, relay-runtime, live-relay,
   app-startup, chat-api, m11-high-km3, hardening-recovery, ratchet-start,
   tui-handshake passed; secure-mvp-strict passed (its serial log lost some
   mDNS lines to the VM shutdown messages; the suite's own line reports the
   pass). Step 3 done the same day: the first-run DHT question
   (`App/Consent.hs`, asked before the network starts, only with an identity
   store; only y/yes is yes; no terminal is no and is not kept), kept as the
   store setting `dht.consent` (identity store payload v5 holds a bounded,
   canonical settings block, S1), rewritten by the Settings DHT toggle, shown
   as DHT ON/OFF in the status bar. Verified: build 0 warnings; identity-store,
   dht-consent (twice), tui-render, app-startup, tui-sim-settings-edge,
   tui-sim-dialogs, mvp-gate, dht 39/39, reach-mode, identity-startup passed;
   secure-mvp-strict passed (654 PASS lines). Owner decisions later the
   same day (`OWNER-DECISIONS.md` "Slider names, defaults and switches"):
   names Daylight (dev) / Twilight / Dusk (default) / Penumbra, Umbra
   deferred; no startup decisions, so the first-run question of step 3 goes
   again (its store settings block stays); DHT and LAN off by default,
   capped by the stop, no prompts; a Privacy panel (key + status bar click)
   plus the menus, one record per setting. Expert privacy and security
   reviews 2026-12-17; owner 2026-12-18 "Fix all issues in this MVP"
   (`OWNER-DECISIONS.md` "Slider review findings"; TODO lists A-F). Step 3b
   done 2026-12-18: rename, no startup question, stop/DHT/LAN in the store
   (`App/Switches.hs`), a stop change turns DHT and LAN off, status bar
   `STOP · DHT · LAN`, review fixes M2/M4/M6. Verified: build 0 warnings;
   privacy-switches (twice), reach-mode, tui-sim-settings-edge,
   tui-sim-dialogs, mvp-scope, tui-render, hardening-tcp 13/13,
   identity-store, app-startup, relay-runtime passed; secure-mvp-strict
   passed (657 PASS lines). List A (H1, M1, M3, L1, L3, L6) done
   2026-12-18: build 0 warnings; privacy-switches, reach-mode (twice),
   identity-store, tui-sim-settings-edge, tui-sim-dialogs, mdns,
   hardening-tcp 13/13, relay-runtime, live-relay, app-startup, mvp-gate,
   chat-api 31/31, identity-startup passed; secure-mvp-strict passed (662
   PASS lines). List B (M5/F6 relays in the store, F2 Penumbra joins only
   configured relays, F3/F4/L2 listener only with an inbound path and IN in
   the status bar, F8 relay nudge, plus a listener close/reopen race the
   strict gate found) done 2026-12-18: build 0 warnings;
   tui-sim-settings-edge, app-startup, privacy-switches, reach-mode (3
   times), tui-sim-dialogs, mdns, hardening-tcp 13/13, tui-render,
   relay-runtime, live-relay, chat-api 31/31 passed; secure-mvp-strict
   passed (667 PASS lines). List C (start-up privacy sequence as
   `TUI/StartupPrivacy.hs` with tests; no storage question at start) done
   2026-12-18: build 0 warnings; privacy-switches, app-startup (twice),
   reach-mode, identity-startup, tui-sim-settings-edge, mvp-gate, mvp-scope
   passed; secure-mvp-strict passed (672 PASS lines). Testnet scenarios
   (`./uv testnet`) are not rerun since the listener became gated: clients
   that are dialled directly must set UMBRAVOX_ADVERTISED_ENDPOINT, as the
   current scenarios do. List D (Privacy panel F5 / status-bar click /
   Settings > Security > c; stops selected directly, Twilight hidden until
   W5; path setting direct first or direct only; Go offline; invitation and
   DHT texts) done 2026-12-18: build 0 warnings; privacy-switches,
   reach-mode (twice), tui-render, tui-sim-dialogs, tui-sim-settings-edge,
   relay-runtime, live-relay, hardening-tcp 13/13, mvp-scope, mvp-gate,
   app-startup, chat-api 31/31, mdns passed; secure-mvp-strict passed (677
   PASS lines). List E (store payload version 6 padded to 4 KiB, one-byte
   setting values, relay reservations padded with decoys to 16) and L5
   (threat model A47) done 2026-12-18: build 0 warnings; identity-store,
   privacy-switches, relay-runtime, reach-mode, app-startup,
   identity-startup, tui-sim-settings-edge, tui-sim-dialogs, chat-api 31/31,
   mvp-gate, hardening-tcp 13/13 passed; secure-mvp-strict passed (684 PASS
   lines). live-relay FAILED twice in about 57 runs (one test, "20
   immediate joins"): open finding in TODO list E (the relay closes a
   reservation after the handshake; cause not found; next step there).
   List F built 2026-12-18 (handshake version 3, design and section 8
   of doc/recovery/HANDSHAKE-V3.md): Protocol/Knock.hs; Handshake.hs v3
   (knock first message, bundle encrypted under ee, identity + P2
   certificate encrypted, transcript over all three); P7 labels, bundle
   version 3; App/KnockKeys.hs (keys per contact, pruned, cfgKnock);
   listener (knock unless Daylight; a failed handshake closes the
   connection; status "Refused a connection without a contact's knock");
   relay accept (that contact only), relay join and contact dial knock; a
   typed address that is one contact's endpoint knocks as it
   (knockTargetAt), any other reaches only Daylight; Noise IK message 2
   carries its tag (relay/DHT). New suite `knock` (15 tests, shard
   protocol). Threat model A48-A51. Verified in the VM: build 0
   warnings; 26 touched suites and 25 more (list in the commit) passed.
   H1 completed 2026-12-18 (in-flight direct dials abort on Penumbra and
   Go offline; reach-mode passed 3 runs). Owner 2026-12-18: knock key
   option A with R1-R8 and A-1 to A-8, built now (design
   doc/recovery/HANDSHAKE-V3.md); S2 amended: config files and command
   switches, never environment variables. List F verified 2026-12-18:
   full ./uv test failed only live-relay "one connection parked" (fixed:
   the relay put the reservation in its table after RESERVED; now Pending
   first); secure-mvp-strict passed (0 FAIL lines).
   S2 built 2026-12-18 (App/Options.hs; owner-decision record
   "Configuration amendment", QUICKSTART "Configuration file and
   switches"): no UMBRAVOX_* environment variable read by the application;
   DATA/config or --config, switches win, strict reading, unsafe file
   refused; ConfigFile.hs and the hash pin removed; config init --role;
   relay reads relay_*; tests and testnet migrated (testnet not run);
   threat model A52; suite options. Verified (s2b): build, then options,
   app-startup, identity-startup, privacy-switches, reach-mode,
   tui-sim-settings-edge, tui-sim-dialogs, keystore, runtime-log,
   peer-manager 9/9, m11-high-smfsia 20/20, mvp-gate, relay-runtime, knock,
   hardening-tcp 13/13, dht-dns-bootstrap 11/11, live-relay passed;
   live-relay repeated 19 more times: 18 passed, 1 failed ("20 immediate
   joins", the open finding: the client refused message 2 while the relay
   completed; TODO list E has the evidence; the client now counts its
   handshake failure reasons; 40 more runs with them all passed (s2c),
   with live-relay, noise 4/4, relay-runtime, options, m11-protocol 12/12,
   dht-transport 6/6). ./uv check 2026-12-18: lint, format, license,
   ISA baseline, generated headers, generated and extracted drift,
   provenance, workflows, MVP reachability, assurance, SBOM passed; oracle
   assurance OK with the accepted UVX-SEC-001 deviations; complexity FAILED
   (9 functions over 8: three from list F and the relay fix, six from
   earlier commits that never ran the gate in the VM). Fixed by splitting
   them into top-level helpers (no behaviour change); ./uv check complexity
   then passed (411 files), and the build (0 warnings) and 15 touched suites
   plus 10 live-relay runs passed. On that final tree: full ./uv test
   passed (all 13 shards, 0 FAIL lines, 0 warnings) and secure-mvp-strict
   passed (711 PASS, 0 FAIL); go test ./pkg/testnet passed in the VM.
   Not run: ./uv verify (no F* change), the testnet scenarios.
   Owner 2026-12-18 (after the push of 36deb106): AT-06 conflicts with the
   knock; decided B, contact cards; Daylight (requests) and a new stop Glare
   (strangers accepted, y/N warning) in every build; SECURE-MVP amended.
   Design doc/recovery/CONTACT-CARD.md, TODO "Contact cards, Daylight and
   Glare" (eight steps). First part built 2026-12-18 (steps 1, 3, 4 and
   the card format of 2; TODO lists exactly what): build 0 warnings; the
   14 touched suites passed (identity-store, contact-card, knock,
   privacy-switches, mvp-gate, mvp-scope, tui-sim-dialogs, reach-mode,
   hardening-tcp 13/13, relay-runtime, tui-handshake-edge, app-startup,
   tui-sim-settings-edge, live-relay); full ./uv test passed (13 shards,
   0 FAIL, 0 warnings); secure-mvp-strict passed (725 PASS, 0 FAIL);
   ./uv check complexity passed (413 files).
   Second part 2026-12-18 (step 5 and 2's UI, TODO lists exactly what):
   requests (TUI/Requests.hs, Listener inboundDecision, Privacy panel r),
   the card (Privacy panel k; the connect prompt takes umbravox://card#),
   all five stops in the panel. Results: build 0 warnings; 11 touched
   suites passed, hardening-tcp 16/16 three times, live-relay passed;
   secure-mvp-strict passed (725 PASS, 0 FAIL); ./uv check complexity
   passed (415 files); lint, format, license passed. Full ./uv test FAILED:
   12 of 13 shards passed, the network shard failed on one line, the open
   live-relay finding ("20 immediate joins", round 12; its new evidence is
   in TODO). Known gap: an accepted request or a card contact went to the
   store only, not the in-memory list, so Verify said "No matching
   contact" until a restart; fixed in the next commit.
   Third part 2026-12-18 (step 6, 7 in part, the fix): build 0 warnings;
   touched suites passed, hardening-tcp 18/18 three times; full ./uv test
   passed (13 shards, 0 FAIL, 4296 PASS, 0 warnings); secure-mvp-strict
   passed (725 PASS, 0 FAIL); ./uv check complexity passed (416 files);
   lint, format, license passed. Not run: ./uv verify (no F* change), the
   rest of ./uv check, the testnet scenarios.
   Fourth part 2026-12-18 (Add contact with a card, the request-limit
   test, docs): build 0 warnings; touched suites passed (hardening-tcp
   18/18 twice, tui-sim-dialogs with testRequestLimit); full ./uv test:
   12 of 13 shards passed, network failed: socks5-live aborted with
   "Connection refused" (the test waited a fixed 200 ms for microsocks to
   bind; it now waits until the port accepts, at most 10 s); after the
   fix the network shard's 19 suites passed and socks5-live 8 times.
   secure-mvp-strict passed (725 PASS, 0 FAIL); complexity passed (416
   files); lint, format, license passed.
   PEX removal 2026-12-18 (NODE-EXCHANGE.md section 2; TODO lists what):
   build 0 warnings; the 21 touched suites passed; full ./uv test passed
   (13/13 shards, 4239 PASS, 0 FAIL, 0 warnings); secure-mvp-strict
   passed (724 PASS, 0 FAIL: the removed PEX gate check is the one fewer);
   complexity passed (414 files); lint, format, license passed.
   Node exchange 2026-12-18 (NODE-EXCHANGE.md section 3 "Built"; threat
   model A58): node-exchange 8/8 three times with dht, dht-record,
   dht-transport, dht-service, dht-adversarial, dandelion, presence-sync;
   full ./uv test passed (13/13 shards, 4259 PASS, 0 FAIL, 0 warnings);
   secure-mvp-strict passed (744 PASS, 0 FAIL); complexity passed (416
   files); lint, format, license passed. Open owner decision: self-announcement of a client's
   DHT address (TODO; without it only bootstrap-listed nodes are dialable).
   Finding: the complexity gate never counts guards (TODO; owner decision
   needed). Next, in order: the live-relay finding (TODO list E has the
   reason seen 2026-12-18 and the next diagnostics: ss -tan at a failure,
   SO_REUSEADDR off the connecting socket); a Glare session's peer offered
   as a contact or blocked; (6) the self-announcement decision, relay
   announcement (N1); (7) Dandelion++ with N2/N3; (8) L1 LAN
   switch; (10) release on the strict profile, retire the chaste-only
   build.

Owner only (list them, never do them):

- the independent review: AT-12, WP-15, MVP-11, stage 5 of the AES-256-GCM
  and SHA-256 chains, and `csrc/process_dumpable.c`; the two fixes of
  2026-12-17 (ratchet start, CSPRNG filling; `doc/assurance-matrix.md`);
- review of each ledger entry T10.1–T10.9 and T13 (`ASSUMPTIONS.md`);
- seed publication; issue #1 and the liboqs upstream report.

After the MVP (owner S1/S2, T14, T15, D06-C): live groups (AT-14), the
rendezvous service, VRF (its proofs are reported in the gate but not
counted), scrypt, and our own extraction of every primitive (M36E.BF).

## 4. How to run things (recipes)

Every command runs in a VM through `./uv`. Size the guest explicitly:

```bash
UMBRAVOX_VM_MEM_MB=8192 UMBRAVOX_VM_CORES=2 ./uv build      # fails on any GHC warning
UMBRAVOX_VM_MEM_MB=8192 UMBRAVOX_VM_CORES=2 ./uv test       # full suite
UMBRAVOX_VM_MEM_MB=8192 UMBRAVOX_VM_CORES=2 ./uv test secure-mvp-strict
UMBRAVOX_VM_MEM_MB=8192 UMBRAVOX_VM_CORES=2 ./uv check      # all gates
```

**Several exact suites in one VM job.** Write this to an excluded scratch
file and run it with `./uv exec -- bash <file> <suite> ...`. An unknown
suite name exits 1 with "Unknown suite": check the names in `test/Main.hs`.

```bash
cd /work/umbravox || exit 2
cabal build umbravox-test --enable-tests > /output/suites-build.log 2>&1 || exit 3
bin=$(cabal list-bin umbravox-test); fail=0
for s in "$@"; do "$bin" "$s" > "/output/suite-$s.log" 2>&1; r=$?
  echo "SUITE $s rc=$r"; [ $r -ne 0 ] && fail=1; done; exit $fail
```

**The F\* gate on named modules** (the gate's own runner; F* stops at the
first failing declaration of a module):

```bash
cd /work/umbravox && cabal run -v0 fstar-verify -- Spec.X Impl.Y > /output/fgate.log 2>&1
# full F* log of a module: test/evidence/formal-proofs/fstar/_output/fstar-verify-<Mod_Name>.log
```

**Per-declaration diagnostic (not a gate)**, to find a failing or slow
declaration: in `test/evidence/formal-proofs/fstar`, run `fstar.exe
--cache_checked_modules --already_cached Prims,FStar --include <ulib>
--include . --odir /tmp/o --cache_dir /tmp/c --z3rlimit 2000
--admit_smt_queries false --query_stats --timing <Mod>.fst` under a
`timeout`. `<ulib>` is `$(dirname $(readlink -f $(command -v
fstar.exe)))/../lib/fstar/ulib`.

**Spec.SHA256KAT diagnostic (not a gate).** Write to an excluded scratch
directory one module per piece, each holding one top-level `let _ =
assert_norm (...)` against a value computed independently (open
`FStar.Seq` and `Spec.SHA256`):

- `UInt32.rotate_right 0x12345678ul 7ul == 0xf02468acul`;
- `ssig0 0x12345678ul == 0xe7fce6eeul`;
- `Seq.length (pad abc) = 64`;
- `Seq.index (schedule blk) 63 == 0x12b1edebul`;
- round 0 of the initial state, word 4, `== 0xfa2a4622ul`;
- `Seq.index (compress init_hash blk) 0 == 0xba7816bful`.

Here `blk` is the padded "abc" block as a 64-byte literal. Run each with
the gate's flags for Seq-exposing modules, under `timeout 300`:
`--already_cached Prims --expose_interfaces <ulib>/FStar.Seq.Base.fst`,
with `--include` for ulib, the F* directory and the scratch directory,
plus `--query_stats --timing`. Then record which module times out.

**A full run of the required group with timing**, when `./uv test`'s
45 min deadline is too short: through `./uv exec` with
`UMBRAVOX_EXEC_TIMEOUT_MIN=150`, a script that runs `cabal build all
--enable-tests` and then `cabal test umbravox-test
--test-options='required'`, timing each. This is the same command; only
the host deadline differs, and it must be reported as such.

**Out-of-process dumpability probe (AT-10).** Build the strict
(`--builddir=dist-newstyle/mvp-profile --constraint='UmbraVox
+mvp-profile'`) and the development `umbravox-headless`, and copy both to
`/var/tmp`. Run each with `setpriv --reuid=65534 --regid=65534
--clear-groups env -i ... timeout 30 <bin> --timeout 6 --port <p> &`, with
`UMBRAVOX_DATA` and `UMBRAVOX_STORE_PASSPHRASE_FILE` in a directory owned by
`nobody`. Find the node by executable path (`readlink /proc/<p>/exe` for
each pid of `pgrep -u 65534`), and check:

- `stat -c %U /proc/<node>/mem`: root for strict;
- whether `setpriv ... cat /proc/<node>/environ` succeeds: it must fail for
  strict and succeed for development.

**After changing an F\* module that an extraction hashes:**

1. Run `./uv exec -- bash scripts/fstar-extract.sh` and `... --check`.
2. Copy `csrc/extracted/MANIFEST.txt` back. Only the source hash changes
   when the C is identical.
3. Run `./uv check extracted-drift`.

**A full build that shows every warning**: `cabal build all --enable-tests
--builddir=dist-newstyle/<fresh>`, then remove that directory (an
incremental build shows only the recompiled modules).

**Host-side checks** (allowed on the host: the Go tool and its tests).
Build the probe with `GOTOOLCHAIN=local GOPROXY=off GOFLAGS=` and the
module and build caches under `build/go/`, then run `<probe> check lint |
license | format | provenance | assurance | workflows | mvp-reachability`.
`assurance` compares commit times: a commit that touches crypto sources
must also touch `doc/assurance-matrix.md`. It cannot see an uncommitted
change: 36deb106 passed `./uv check` on the tree before its commit and was
red on this gate once committed (found 2026-12-19 by the batch's full
gates). After committing a crypto change, run `check assurance` again on
the committed tree.

**Second worktree** (AGENTS.md "Two VM jobs at once"):
`build/worktrees/lane-b` (branch `lane-b`), lane B of
`doc/recovery/AGENT-PIPELINE.md`; its commits reach main by cherry-pick,
never by copying files. Its logs are in its own `build/vm-output/`. Never
rebuild `build/vm/image` while either worktree has a VM job. (The earlier
`build/worktrees/wt2` was removed 2026-12-18 after review: its uncommitted
work was already in `ce151054` and `f2ccac3f` or superseded.)

## 5. Pitfalls met (so the next agent does not repeat them)

- `cabal build -v0` hides warnings: never use it as warning evidence.
- A failed `cabal build all --enable-tests` keeps the previous
  `umbravox-test` binary, and `cabal list-bin` still finds it: suites run
  after a failed build test the old code (2026-12-17: hardening-tcp
  "12/12 passed" on the old binary, while the new test made it 13). Read
  `FG build rc=0` before any suite line; `scripts/dev/suites-then-fgate.sh`
  now stops when the build fails.
- Stopping a VM job with `kill` on `umbravox-vm` leaves its QEMU running
  (orphaned, still holding the build cache): find it by the source-disk
  name, which carries the job's PID, and stop it too. A second job started
  meanwhile is refused by the checkout lock ("another stateful command
  holds this checkout lock") and writes `done.txt` at once: read the
  wrapper log, not only `done.txt`.
- A race that a tracing `hPutStrLn stderr` hides (unbuffered stderr slows
  every event): keep trace lines in memory and print them on failure.
- A suite that times out beside a second VM may pass alone; record both,
  and treat the full run as the result. The owner wants the full run alone.
- `$!` of `timeout cmd &` is the `timeout` process, and `$!` of a shell
  *function* run with `&` is a subshell, whose child is the wrapper, not
  the program. Find the program by `readlink /proc/<pid>/exe`. A probe
  that looked at the `timeout` process reported the strict node dumpable
  (2026-12-15).
- A host deadline that ends a VM is "not run" for the suites it cut off,
  never a pass; report how far the run got.
- The old handoff (`HANDOFF-2026-12-14.md`) is history; this file
  supersedes it.
