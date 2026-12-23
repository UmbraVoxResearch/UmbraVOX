# Handoff, lane B (parallel worktree `build/worktrees/lane-b`, branch `lane-b`)

Lane B of the agent pipeline (`doc/recovery/AGENT-PIPELINE.md`). Lane B does not edit the shared docs
(`HANDOFF.md`, `CHANGELOG.txt`, `TODO.txt`, the status register, the threat model, `QUICKSTART.md`);
every lane B commit updates this file instead, and its entries are folded into the shared docs when the
lanes end.

## State

- 2026-12-22, **A6 P2 and a listener fix done (uncommitted; the lead reviews), two commits.** (1) a failed
  `accept` no longer stops a listener; (2) `doc/URI-FORMAT.md`, `Identity/Link.hs`, suite `uri-link`.
  Report: `build/test-tmp/agents/A6-part2-report.md`. Next: lead review, then P3 (waits for a message).
- 2026-12-22, **B13 follow-up (uncommitted; the lead reviews): the `sbom` gate fails closed.** It only
  verifies: `build/sbom.cdx.json` missing, unreadable, older than 7 days or different (timestamp apart)
  from the SBOM of the checkout is a failure; before, a missing file was a warning. `gates.sh` (no argument
  and `--group 2`) runs `./uv sbom` as its own step first; `./uv` without arguments generates it too.
  `./uv sbom` now fails on an unreadable input (before: a warning and a shorter SBOM). Run: host Go tests
  and vet rc 0; `test-gates-split.sh` 37 of 37; `./uv check sbom` red without the file, `./uv sbom` then
  `check sbom` passed (47 components); `./uv check lint`, `license`, `format` passed. No VM job.
- 2026-12-22, **B13 done (uncommitted; the lead reviews): split and frozen full gates.** `./uv check`
  takes every gate from one table (`tools/cmd/umbravox-vm/check_gates.go`); without arguments it runs the
  same 16 gates in the same order (generated-drift report-only there), `--group 1` is isa-baseline and dist
  (they read what a build left), `--group 2` the other 14. `scripts/agent-pipeline/gates-split.sh <commit>`
  runs `gates.sh --group 1` (build, test, strict, check group 1) and `--group 2` in the checkouts
  `build/worktrees/split-1` and `split-2`, one VM slot each; `gates.sh` without arguments still does
  everything in one checkout. Run: host Go tests and vet (`./pkg/...`, `./cmd/umbravox-vm/`) rc 0;
  `scripts/agent-pipeline/test-gates-split.sh` (fake `./uv`, no VM) 32 of 32; `./uv check lint`, `license`,
  `format` passed; in the VM `./uv build` rc 0 and `./uv check --group 1` rc 0 (isa-baseline 150 s,
  extracted-drift 199 s, dist OK; extracted-drift was in group 1 then and moved to group 2 afterwards,
  checked by the Go tests only). An earlier build in the same run failed because `eee97e77` was committed
  on `lane-b` during it. Not run: the split gates themselves (the lead's), `./uv test`, group 2. Report
  `build/test-tmp/agents/B13-report.md`.
- 2026-12-22, **B11 done (uncommitted; the lead reviews).** The builds of `./uv test` (shards, a suite,
  `all`, `secure-mvp-strict`), `./uv check` (complexity, generated-drift) and `./uv verify`, and also
  `./uv build`, `./uv`, `./uv evidence --full` and `./uv dist reproducible`, go through one step,
  `tools/pkg/buildgate/step.sh`, which fails on any GHC warning. `./uv build` now builds `codegen` through
  it before `cabal run codegen` (before, a warning that first compile printed did not reach the check).
  After a warning the step drops the warned modules and cabal's up-to-date record from the build cache,
  so a second run is red again; a missing, empty or unsearchable log is red. New gate
  `./uv check warning-gate` (also part of `./uv check`; one more VM job). `scripts/dev/devbuild.sh` uses
  the step too, so it now fails on a warning. Run: host Go tests, vet, gofmt over `./pkg/...` and
  `./cmd/umbravox-vm/` rc 0; `./uv check lint` and `license` passed; in the VM `devbuild.sh` rc 0,
  suites `sha256` and `gcm` rc 0, `./uv check complexity` passed (428 Haskell files),
  `./uv check warning-gate` PASS (shapes codegen, v0 observation, dev, lib, gen-drift, shards; each red
  shape red twice; clean build after restoring), and the opt-in shape `strict` PASS (run before the `lib`
  shape was added to the script; its own code did not change after). One earlier control run was red
  because the new `lib` shape left an injected import in `Main.hs` (fixed; rerun above). Not run:
  `./uv build`, `./uv test`, `./uv verify`, full `./uv check`. Logs: `build/test-tmp/agents/`, report
  `build/test-tmp/agents/B11-report.md`. Limits (also in `doc/BUILD-PATHS.md`): a module compiled and
  left cached by a job killed before the step reads its log, by a cabal call outside the step
  (`./uv coverage`, `./uv fuzz`, the `scripts/dev` F* helpers) or by an older `./uv` stays silent until it
  changes or `./uv clean`.

- 2026-12-19 18:33–21:15 UTC, **B10 done (uncommitted in the working tree; the lead commits and
  reviews).** The test network consumes `dist/`: the harness verifies it as `./uv check dist` does
  (`tools/pkg/dist/install.go`: `OpenVerified`, `Stage`) before any VM starts and refuses a missing, stale
  or tampered `dist/` (no fallback to `build/runtime`; refusals on record: no manifest; "stale: the working
  tree changed since this build"); every client VM installs the package from the package disk with the
  documented command (`tools/pkg/testnet/topology.go`: digest against `SHA256SUMS`, `tar -xzf` under
  `/opt/umbravox`, the launcher's `--version`, `INSTALL.json`) and the harness compares digest and version
  line with the manifest (step "installed the verified package"; `installed-package.json`). New: the
  scenario `at-10` (`tools/pkg/testnet/at10.go`, `tools/cmd/umbravox-vm/cmd_testnet_at10.go`),
  `tools/pkg/testnet/package.go`; `nix/vm-testnet.nix` adds `gnutar` and `gzip` (the image was rebuilt
  18:59–19:18 UTC); `tui.go`: `Term.IdentityMenu(label)` by the client's profile (the strict Identity menu
  has two items fewer; the `manual` run 1 opened "Remove contact"). Runs on the final tree (`./uv build`
  20:47–20:50 UTC, cabal logs clean, `./uv check dist` rc 0, package sha256 `6b0e115a…`, run
  `0f3e6692…` of `a4ed9eaa` dirty): `at-10` 11 of 11 (rc 0), `net-smoke` 21 of 21 (rc 0), `manual` 58 of
  59, `lan` 20 of 23, `dht` 70 of 71, `nat` 69 of 70, `journeys` 80 of 83 — the same product findings as
  B9 (lane A's A7/A10, the mDNS eviction), recorded "waits for A<n>", never a pass. Results:
  `TESTNET.md` (B10 status, "Findings (B10)", open items), the register ("Installed-package runs"; rows
  AT-05/06/07/10/13/16). Evidence: `build/test-tmp/goose/b10/` (logs, `evidence-*`); report
  `build/test-tmp/goose/pkg-report.md`. `dist/` is stale since the results were written (expected: the
  next `./uv build` makes it current). Host checks: Go tests, vet, gofmt, `./uv check
  lint/format/license`.
- 2026-12-19 17:18–18:20 UTC, **B9 review fix (blocking findings 1 and 2 of the review of 17:18 UTC, its
  non-blocking findings 3–6, and one more silent-pass check found while finishing it) — done in the working
  tree; nothing committed.** Final runs on the final code: `lan` run 8 **18 of 21**, `journeys` run 4
  **77 of 80**, `manual` run 7 **56 of 57** (`dht` 1 and `nat` 1 unchanged: 67 of 68, 66 of 67); every
  functional step passes, the failing checks are the same product findings (A7/A10, the mDNS eviction).
  The first fix run (17:18–17:36) was cut off by the provider's usage limit before it could write its
  report; the second (18:06–18:20) verified its tree and finished it.
  - **Finding 1 (fail-open refusal):** `expectCtlFails` took `Ctl`'s own error (the script never ran: a
    timeout, a stuck share, a VM that ended) and any non-zero status as a passed refusal. Now
    `testnet.RefusedCtl` (`run.go`): a control script that must fail is the expected refusal only when
    it ran and failed as intended (the output shows the refusal's own text; exit 0, 126, 127, a signal
    or another failure is not one), and a script that did not run fails the step. J4's "a2 cannot resolve
    the test zone" requires ldns `drill`'s "error sending query". Tests: `TestRefusedCtl`,
    `TestExpectCtlFailsFailsClosed`.
  - **Finding 2 (the counters were late):** J1's and `lan`'s "sends/announces nothing" counters were
    installed after the launches, so the start-up burst they exist to catch was outside them. Now the
    counted clients are not started at boot (`tnCountedClient`: `StartApp` off), the counter goes up on
    the client's bridge port first, then `app_start` and the launch: J1 counts a1's IPv4 TCP/UDP from its
    first byte to 30 s after a2's launch, `lan`'s pre-opt-in quiet counts a2's mDNS from its first byte.
    Test: `TestEgressCountersPrecedeTheLaunch`.
  - **Non-blocking:** `TestEvictionWindowCoversPeerEviction` measured the 25 s pre-opt-in quiet instead of
    the 40 s opt-out quiet (anchored on the step's text now); `Screen.Raw`'s comment said 4 MiB for the
    256 MB cap; the register's `manual` row and TESTNET.md's scenario row under-reported the refusal steps
    and said "still to add"; the evidence paths pointed at a directory the next `./uv` command rotates.
  - **Found by the second run:** `manual`'s "a2's status line shows no session with the other identity"
    passed silently (its `r.step` was inside the error branch only), so the summary said 55 of 56 for
    what were 57 steps. A passing check is a recorded step now; `TestScenarioChecksAreRecordedSteps`
    refuses a step recorded only on failure in every scenario (checked by mutation: the old code fails it
    on both parts). Not changed: `net-smoke`'s "write the DNS record" is likewise recorded only on
    failure (B8's reviewed code; the next steps verify the record).
  - **Runs (each `vmwait.sh` then `UMBRAVOX_VM_MEM_MB=8192 UMBRAVOX_VM_CORES=2 ./uv vm testnet <s>`, one
    VM job at a time; logs `…/b9/`, outputs copied to `…/b9/evidence-<scenario>-<run>/` because
    `build/vm-output/` rotates):** `journeys` run 4, 17:24–17:29 (`testnet-journeys-4.log`): J1–J4 pass,
    J1 with the early counter; fails the tag (twice) and the card check. `lan` run 8, 17:29–17:33
    (`testnet-lan-8.log`): 18 of 21; the counter 0 before the opt-in, 5 at the control, 5 after the
    opt-out; fails the tag (twice) and the eviction (a1 still lists a2 about 105 s after a2's opt-out).
    `manual` run 7, 18:12–18:13 (`testnet-manual-7.log`): 56 of 57, the refusal steps recorded; fails the
    card check. `./uv check complexity` 17:35 and 18:14–18:15 (`…/b9/fix-check-complexity*.log`,
    `…/fix2-check-complexity*.log`): VM exec status 0, "Checked 427 Haskell files (max complexity 8)",
    generated C no branches, the known shell warning. Host Go (RULES form): `gofmt -l` clean, `go vet`
    ok, `go build ./...` ok, `go test ./pkg/...` ok.
  - **Docs:** `doc/recovery/MVP-09-ACCEPTANCE-REGISTER.md` (AT-05/06/16 rows; "Test-network scenarios":
    the final runs, the rotation of the output directory and the evidence copies, the two review defects);
  `doc/recovery/TESTNET.md` (status table, evidence copies, the two review fixes and the recorded-step
  fix in the harness list, the scenario rows with the refusal steps and the J1 count, finding 3 with run
  8). No lane A document edited.
- 2026-12-19 14:40–17:20 UTC, **B9: the MVP-09 test-network scenarios `manual` (AT-06), `lan` (AT-05),
  `dht` (AT-13), `nat` (AT-07) and the new `journeys` (AT-16) run end to end in VMs on built clients —
  done; no row is a pass of its gate: five checks fail on product behaviour (lane A's), the rest passes.**
  Nothing committed (the brief forbids it). Worktree `build/worktrees/lane-b` on `7b6cec86` (B8); the tree
  was clean at the start. Results (logs `build/test-tmp/goose/b9/testnet-*.log`, outputs
  `build/vm-output/testnet/<scenario>/`; the table with each failing step is in
  `doc/recovery/MVP-09-ACCEPTANCE-REGISTER.md`, "Test-network scenarios"):
  `manual` 55 of 56, `dht` 67 of 68, `nat` 66 of 67 (each: the card-readability check fails → waits for
  A7/A10); `lan` 16 of 19 (the `[mDNS]` tag is cut, twice → A10; **a1 does not drop a2 after the eviction
  time — a product finding**); `journeys` 75 of 78 (J1 first-launch egress 0 packets in 30 s, J2 LAN
  opt-in/discovery/opt-out, J3 DHT opt-in and opt-out each remembered across a restart, J4 DNS server
  stopped and no DHT/LAN/rendezvous: request, acceptance, both verifications, text both ways — all pass;
  the tag cut twice and the card check fail). Ten earlier runs of the day failed on harness or image
  defects, each fixed and named in TESTNET.md (18 runs in all).
  - **Product findings for lane A** (TESTNET.md "Findings"; none fixed here, the harness never turns one
    into a pass): (1) the contact card is not readable on the rendered screen (its text, the URI
    included, is the box title of the prompt; A7/A10); (2) the Browse list's `[mDNS]` tag is cut by the
    80-column overlay (A10); (3) **new, not in A6–A10: a silent mDNS peer is not evicted after
    `mdnsPeerEvictionSeconds` (30 s)** — `MDNS.hs` prunes the list only in `updatePeerList`, when another
    peer's announcement arrives; `prunePeers` is called by the tests only; `lan` runs 6 and 7: a1 still
    listed a2 108 s after a2's last announcement while the bridge counter saw no mDNS packet from a2
    (the ttyS1 runs 4 and 5 had passed the step on a half-drawn screen; the harness now reads the list
    after the redraw, `TestBrowseListReadAfterSettle`); (4) a typed character in a prompt redraws the
    whole screen, about 9.6 KB (the prompt's buffer is in the chrome token; UX/performance); (5) by code
    reading, a card-only accepted contact behind NAT has no relay fallback in Fast mode (cards carry no
    relays; no relay notice on the request session) — with A6; the `nat` scenario pairs by invitation.
  - **Why `./uv build` ran** (the package required it: `build/runtime` was the lead's 05:23 build, and
    the scenarios need the current application): 14:49–14:57, `…/b9/build.log`: the VM build passed
    (`VM_RESULT=PASS`, inner cabal logs clean, "Runtime bundle saved to build/runtime/") and the host
    dist step **refused by design**: "dist: the source changed during the build (commit 7b6cec86 →
    7b6cec86); dist/ not written (no current dist/; build FAILED)", rc 1 — tools/ was edited while it
    ran. Not a tree defect; B9 needs no `dist/` (B10 does, and the lead's full build regenerates it).
  - **Image rebuilt twice** (`nix/vm-testnet.nix`; `…/b9/testnet-image-2.log` 15:43–15:59,
    `…/b9/testnet-image-3.log` 16:29–16:45, each "Build succeeded", about 16 min, warm scratch): the
    `virtio_console` module (the client's terminal is `/dev/hvc0`, no longer `ttyS1`), then
    `serial-getty@hvc0` disabled (systemd-getty-generator started it on the console and its `login`
    took the tty from the client a second after its start: SIGHUP, exit 129) and
    `services.timesyncd.enable = false` (it resolved the NTP pool names through the test DNS: 40 UDP/53
    queries in 30 s, counted as the client's first-launch egress). `manual`/`dht`/`nat` ran on the
    second image, `lan` (runs 6, 7) and `journeys` (run 3) on the final one.
  - **Harness changes** (`tools/` only; each has its test in `tools/pkg/testnet/testnet_test.go`):
    `qemu.go` — the client's terminal is a virtio console (`virtio-serial-pci` + `virtconsole`,
    chardev `server=on,wait=on`; the 16550 UART delivered one byte per read, 9.5 KB/s, so a 24-character
    fingerprint took half a minute); `run.go` — every terminal is dialled in `start()` before the guest
    boots, arrival timing per read (`terminal.timing`), a wait's timeout reports the status line;
    `topology.go` — the client role waits for `/dev/hvc0`, stops the getty, and sets the terminal size
    on the open tty inside the client's session (`setsid --ctty sh -c 'stty rows R cols C && exec "$@"'`;
    a serial tty's size is lost when its last descriptor closes); `tui.go` — `Type` settles after a lone
    Esc (the TUI reads it as a sequence start when another byte waits), `Settle`, `Prompt` waits for the
    value to be consumed, `ClickAt`, `PanelRequests` (three spaces: `panelSetting` pads to 12);
    `vt.go` — raw cap 256 MB (a run typing cards exceeded 4 MB), `StatusLine`; `counters.go` (new) —
    `ChainRuleCounts`, the per-port breakdown of the first-launch count; `cmd_testnet.go` —
    `identity_store` in the client configuration (a development build keeps an ephemeral identity
    without it), `browseShows` closes an open dialog, checks the full tag and reads after the redraw,
    `card()` closes the panel, `tnSay` clicks the composer to focus it (Tab from the chat pane opened
    "Reset identity"), `dumpScreens` keeps `app-exit`, `terminal.timing`, per-port diagnostics, and the
    new `journeys` scenario (J1–J4).
  - **Checks run:** host Go (`gofmt -l` clean, `go vet ./pkg/testnet/ ./cmd/umbravox-vm/`, `go build
    ./...`, `go test ./pkg/... ./cmd/...`: all ok, 17:00 UTC); `./uv check complexity` (17:04–17:08, VM
    exec status 0: "Checked 427 Haskell files (max complexity 8)", generated C no branches; the shell
    warning is the known one) — `…/b9/check-complexity.log`. No Haskell, cabal or shard change, so no
    `devbuild.sh` and no suite. Not run (forbidden by the brief): `./uv test`, `./uv test
    secure-mvp-strict`, `./uv check` (full), verify.
  - **Docs:** `doc/recovery/TESTNET.md` (status of B9, the image and harness as they are now, the
    scenario table with results, "Findings", the open items); `doc/recovery/MVP-09-ACCEPTANCE-REGISTER.md`
    ("Test-network scenarios" with log paths and the "waits for" of each; the AT-05/06/07/13/16 rows no
    longer say "written, not yet run"). No lane A document edited.
- 2026-12-19 13:07–14:30 UTC, **B8: MVP-09 test network, stage 1 — done: the test-network image is built in
  this worktree and `./uv vm testnet net-smoke` passes in VMs (17 of 17 steps, 75 s, on the final tree).**
  Nothing committed (the brief forbids it). Worktree `build/worktrees/lane-b` on `8b61e2dd`; the tree was
  clean at the start (no unfinished run to continue).
  - Own resources checked first (RULES Lane B): `build/vm/builder-image`, `nix-cache.qcow2` and
    `testnet-image` did not exist here (nothing symlinked into the main checkout except the shared, never
    replaced `build/vm/image`); `./uv vm info`: 83 GB free; disk preflights: 83 GB free / 71 GB needed (seed),
    77 GB free / 29 GB needed (image, warm scratch), 83 GB / 82 GB (`./uv check complexity`).
  - `./uv vm build-seed` (13:17–13:46, one blocking call, `build/test-tmp/goose/b8/build-seed.log`): the
    published seed `seed-2026.12.05` was downloaded into this worktree (SHA-256 checked against the sidecar
    and the pin `bdb114e8…`) and built its successor from this tree inside the builder VM: restricted
    network (`[BUILDER] Network: proxy`; `UMBRAVOX_BUILDER_UNRESTRICTED` never set), 833 paths from
    cache.nixos.org, `nix build .#vm-image` 24 min, "Build succeeded", scratch 4.6 GB (4.7 GB once warm — the Next item's
    figure). The seed is recorded
    `local` here (`build/vm/builder-image/version`); it was not packed, pushed or published.
  - `./uv vm build-testnet-image` (13:46–14:02, `…/b8/build-testnet-image.log`): 498 paths from the cache,
    `nix build .#testnet-image` 13 min, "Build succeeded"; `build/vm/testnet-image/nixos.img` 1.4 GB
    apparent, 824 MB on disk. `nix/vm-testnet.nix` needed no change.
  - `./uv vm testnet net-smoke`, five runs (`…/b8/testnet-net-smoke-{1..5}.log`; outputs under
    `build/vm-output/testnet/net-smoke/`): run 1 **14 of 17** — no NAT LAN reached the WAN. Cause, read in
    `net/role.log`: the NAT routers' nftables filter named its chain `fwd`, a keyword of nft's grammar, so
    `nft -f -` failed ("syntax error, unexpected fwd") and the router had no filter. (Everything else
    passed in run 1: both NATs' addresses and routes, the DNS server on the public LAN and the WAN, the TXT
    record, REFUSED for a foreign name, NXDOMAIN in the zone.) Run 2, with the chain name quoted: **14 of
    17** ("unexpected quoted string") — nft takes neither a keyword nor a quoted name. Run 3 and run 4 (the
    final harness code): **17 of 17**, 77 s each; `dns.log` shows b1's query arriving from `203.0.113.102` (its
    NAT's outside address: masquerade works); every VM `role-exit` 0, powered off on its own. After two
    more tool edits the harness does not execute (`./uv vm info` lists the test-network image; `./uv vm
    clean-image --testnet`), run 5 (14:24–14:26, `…/b8/testnet-net-smoke-5.log`) on the final tree:
    **17 of 17**, 75 s, every VM `role-exit` 0.
  - **Fixes** (`tools/` only): `tools/pkg/testnet/topology.go` — the chains are `wan-nat` and `lan-filter`;
    the client role's last line (`cp` of an optional log) no longer decides its exit status (every client
    wrote `role-exit` 1 on a clean stop of run 1). `tools/cmd/umbravox-vm/cmd_testnet.go` — after the
    stop the harness deletes the overlays, disks and sockets (TESTNET.md said so; they were left in
    `build/vm/tmp/tn/`) and copies each VM's `role.sh` into its output directory. `tools/pkg/disk/
    source.go` + `tools/cmd/umbravox-vm/cmd_image.go` — **worktree finding**: a git worktree's `.git` is a
    pointer file to the main checkout, which the builder guest does not have, and nix would fail to open the
    flake as a Git tree; `createBuilderSourceDisk` now removes that pointer from the export
    (`disk.PlainFlakeTree`, "nix reads the tree as a path flake" in both build logs); a real `.git`
    directory (the main checkout) is kept, so the main checkout's image builds are unchanged.  Also in
    `cmd_image.go`: `./uv vm info` lists the test-network image and its footprint, and `./uv vm
    clean-image --testnet` removes it (lane B never runs that command here; the flag is for the main
    checkout).
  - **Tests:** `tools/pkg/disk/flake_test.go` (new: the pointer is removed, a tree without `.git` is left
    alone, a repository directory stays); `tools/pkg/testnet/testnet_test.go` (`TestNetworkScript` now also
    requires every `chain` of the network script to be a plain identifier that is not one of nft's keywords
    and the two exact chain definitions; `TestClientScript` requires the tolerating final copy). The chain
    check fails on the script of run 1 (`fwd` is a keyword) and on the quoted form of run 2.
  - **Checks run:** host Go tests of tools/ (`go test ./pkg/...` per RULES: all ok), `go vet` and `gofmt`
    clean on the changed packages, `gocyclo` on the changed files (no new function over 8; `go test
    ./cmd/umbravox-vm/` passed once on the host as a compile check of the package `./uv` builds — outside
    the RULES' `./pkg/...` form, named here); `./uv check complexity` (14:16–14:20, VM exec status 0:
    "Checked 427 Haskell files (max complexity 8)", generated C no branches; the shell warning is the
    known one) — `…/b8/check-complexity.log`. No Haskell, cabal or shard change, so no `devbuild.sh` and
    no suite. Not run (forbidden by the brief): `./uv build`, `./uv test`, `./uv check` (full), verify.
  - **Docs:** `doc/recovery/TESTNET.md` — status of what ran, the harness's cleanup, the open items
    (the installed-package run is B10; `Logrotate configuration check` fails at boot in the image, the
    roles do not depend on it; the nft chain-name rule). No lane A document edited.
  - **Lead review of the uncommitted change** (14:28 UTC, `build/test-tmp/goose/review.md`): **BLOCKING:
    none**, five non-blocking findings, reported to the lead. Applied here at the commit step, this file
    only (the B7 precedent): finding 5's wording slips — five runs; runs 3 and 4 "the final harness code"
    (as TESTNET.md already reads); the scratch figure labelled (4.6 GB after the seed build, 4.7 GB once
    warm — the Next item quotes the warm state). Open for the lead, not applied (they touch the reviewed
    tree): (1) TESTNET.md's nft rule is wider than what the script and `checkNFTChains` check (the table
    names `nat`/`filter` are nft words; the `nftKeywords` list is not complete); (2) a client's
    `role-exit` 0 no longer says much — cite the step table or `/output/app-exit` in B9's scenarios;
    (3) the `PlainFlakeTree` comment should say a path flake also carries untracked and ignored files of
    the export, and "including .git for flake eval" at `cmd_image.go:447`, `:1180`, `:1196` is stale;
    (4) the output copy of `role.sh` is guest-writable, not a protected record. The brief deletes
    `review.md`; this bullet is the record.
  - **Observed, not changed:** the builder VM ran with 4 vCPU (the floor of `vm-defs/builder.yaml` overrides
    `UMBRAVOX_VM_CORES=2`) and 8 GB; the harness's own 5 VMs (512 MB + 4 × 768 MB, 1 vCPU each) take no
    VM size variables. The VMs of a test-network run have no `-accel` fallback: KVM only, as designed.
  - No wire value, no stored format. Nothing under `src/`, `app/`, `test/`, `nix/`, `scripts/`.
- 2026-12-19 11:20–11:55 UTC, **B7 third review fix, under the lead's direction for B7 of 11:20 UTC (the
  third review of the two uncommitted B7 files, `build/test-tmp/goose/review.md`: 2 blocking and 1 other
  finding): all three fixed — documentation only, no source file changed, nothing committed. It
  supersedes the request-policy statements of the two entries below (`requests = card` pre-set by the
  lab, "no first-run step asks"): the protocol no longer pre-sets the request scope.**
  - Blocking 1 (the protocol was written against the current build): `doc/recovery/UX-STUDY.md` is now
    written against the target UX contract as the candidate behaves once queue items A5-A10 are in the
    build (section 1: "How the tasks are written"; the "state of the work when written" paragraph is
    deleted). The first-run scoped consent is the participant's own act in A1 (card goal, success
    criterion, a recorded comprehension item on what "requests from card holders" means, a rule for a
    decline: a separate recorded step, or the dependent tasks N with the reason); the lab pre-sets
    nothing the candidate asks the user for, and what remains lab setup (the advertised endpoints, the
    relay) is stated as the lab's route (4.4, M6, M12); B6 is the Contact Identity Changed path on
    every dial path (the connection and the impostor's request under Dana's name; 4.3, 5.3, B6, M6,
    M11); C1 states the contract's two behaviours below 80x24 and no longer quotes the current warning;
    C3 takes the exit warning as present; B3 takes the Internet opt-in as the participant's act; the
    rounds table requires A5-A10 in every round's build (8); sections 10-12 say that REV-04 binds the
    first run; section 11 keeps the earlier code readings as a dated history note only.
  - Blocking 2 (no queue items named, no precondition, a missing feature non-blocking for C): 4.3 has a
    "Queue items (review section 5)" column and the precondition sentence (run only when the candidate
    implements them; a missing feature is a blocking finding, not a skipped task); the same per task in
    M7 (facilitator's corner of every card), in M11 (a per-task table: queue items, present, runnable)
    and in 7.5; D1-D3 name A10. 4.5 makes a not-runnable task blocking for A, B and C alike; 5.5's
    Critical row names it, its Major row loses "a diagnostic task not runnable", and the pass rule
    requires no N in C6 and C1 as well; 5.1's N names an absent queue item.
  - The other (C6's "a yes is a Critical miss" was in no severity definition): the belief is in 5.5's
    Critical row, and section 12 item 4 asks whether it becomes a seventh 100 % item.
  - Also in `HANDOFF-LANE-B.md`: the two lines that repeated the removed statements (Next item 2 and
    the HANDOFF.md section 2 line) now say that REV-04 binds the first run and that the protocol is
    written against the target contract.
  - **Ran:** nothing in a VM (documentation only: no build, no suite; the brief forbids the full gates).
    Host, read-only: every queue item named in the protocol is one of the review's section 5 (A5-A10,
    A3, WF-05/WF-07); the contract text of each modal and flow used was read in the review's section 3;
    prose lines at most 120 characters (table rows excepted), no trailing whitespace, no tab, in both
    files.
  - Nothing committed (the brief forbids it). No edit under `src/`, `app/`, `test/`, `tools/`,
    `scripts/`, the lane A documents or `OWNER-DECISIONS.md`. No wire value, no stored format.
- 2026-12-19 10:56–11:03 UTC, **B7 second review fix (the second review of the two uncommitted B7 files,
  `build/test-tmp/goose/review.md`: 1 blocking and 3 other findings): all four fixed — documentation
  only, no source file changed, nothing committed.**
  - Blocking (D3 of `doc/recovery/UX-STUDY.md` read as a reduced task set for a screen-reader
    participant, which 5.3, 5.5 and 6.3 made either unsatisfiable or untested): D3 now has a P4c
    participant run every task the others run (A1-A4, B1-B6, C6, C1; 5.2, 5.3 and 5.5 count that
    participant unchanged), names A1-A4, B1 and B5 as the tasks whose spoken output the moderator
    transcribes, and makes what the reader cannot read or the participant cannot operate F or N with a
    finding, never skipped; whether a reduced set should exist is the owner's open question (section 12,
    item 4).
  - The three others: Jo's station takes the participant's request of B2 and needs `requests = card`
    (4.4); the card of `from-dana.txt` does not expire — a new card revokes the old one (M6, A2;
    `CONTACT-CARD.md` section 3); `build/test-tmp/goose/DONE.md` states the real git state (B1-B4 on
    `origin/main`; `94e99e97`, `3bb7d77f`, `814ccbee` on `lane-b` only).
  - **Ran:** nothing in a VM (documentation only: no build, no suite; no gate of the repository reads
    these files; the brief forbids the full gates). Host, read-only: the facts above read in the tree
    (`CONTACT-CARD.md` section 3; `doc/QUICKSTART.md`, `requests`; `git ls-remote origin refs/heads/main`
    read `65d0bee8`); every relative link resolves; no prose line added over 120 characters (the one
    longer line of this file, :227, is in HEAD's B5 entry); no trailing whitespace, no tab, in both files.
  - Nothing committed (the brief forbids it). No edit under `src/`, `app/`, `test/`, `tools/`,
    `scripts/`, the lane A documents or `OWNER-DECISIONS.md`. No wire value, no stored format.
- 2026-12-19 10:34–10:48 UTC, **B7 review fix (lane B's review of the two uncommitted B7 files,
  `build/test-tmp/goose/review.md`: 2 blocking and 8 other findings): all ten fixed in the two worktree
  files — documentation only, no source file changed.**
  - Blocking 1 (the "Next" item 1 below named a worktree state that was not true): it now states where the
    work is — B1-B4 with the review fix of B3 are on `origin/main` (`65d0bee8` and earlier); `94e99e97`
    (pipeline rule), `3bb7d77f` (B5 with its two review fixes) and `814ccbee` (B6) are on `lane-b` only;
    only B7's two files are uncommitted (`git status`; `git ls-remote origin refs/heads/main` read
    `65d0bee8`). The list of B4-B6 changes and "all documentation, no gate applies to it" are gone.
  - Blocking 2 (`doc/recovery/UX-STUDY.md` never established the incoming request policy, and the build's
    default refuses exactly the requests its tasks depend on): the protocol now states the default
    (`requests = none`), the lab's `requests = card` in each station's `DATA/config` (run-only: read at
    every start and unlock, never stored; the file's owner and permission check), the stations that need
    it, what A1 then shows, and that no first-run step asks for it (A9 open) — in 4.3 (the A1, A3, B1,
    B4, B6 rows), 4.4, A1, M6, M11, M12, M14 and sections 10-12.
  - The eight others: C1 quotes the contract's two behaviours below 80x24 (4.3, C1); B5's card forecloses
    quitting and a quit makes the Lock item N (B5); B6 reproduces the identity-change path (the impostor
    at Dana's address after Dana stops), scores "not verified, nothing deleted, refuses the candidate",
    makes acceptance of a plain same-named request a Major finding and a path the build cannot present
    `not exercised`, never a pass (4.3, 4.4, 5.3, B6, M6, M11, M15); the route preconditions of A2-A4
    and the lab relay of B3 (4.3, 4.4, B3, M11, M12); the session length (115 at the limits, about 100 in
    practice; 3.3); the mode quota before alternation (6.3); the end time of the B7 entry (10:27, when its
    last file was written) and of the pkg-report; the two missing rows of M10.
  - **Ran:** nothing in a VM (documentation only: no build, no suite; the brief forbids the full gates).
    Host, read-only: every fact the revision states was read in the tree (UX-STUDY.md section 11 lists
    the files); the git state above; prose lines at most 120 characters, no trailing whitespace, no tab,
    in both files.
  - Nothing committed (the brief forbids it). No edit under `src/`, `app/`, `test/`, `tools/`, `scripts/`,
    the lane A documents or `OWNER-DECISIONS.md`. No wire value, no stored format.
- 2026-12-19 10:10–10:27 UTC, **B7 usability study protocol and materials (review queue A12; owner decision
  REV-D1): done — documentation only, one new file, no source file changed.**
  New `doc/recovery/UX-STUDY.md` (about 950 lines): the protocol of the moderated study that REV-D1 makes a
  release gate; the study itself is the owner's. Contents: authority and scope (REV-D1 and the review's
  paragraph quoted word for word; what the study does and does not measure; the build under test: a
  development build for formative rounds, the exact `dist/` candidate for the release-gate round; every
  package UNSIGNED-DEVELOPMENT-NOT-PRODUCTION); terms; method (one participant at a time, think-aloud,
  the input mode between participants — mouse-first or keyboard-only — with a parity rule; a session of
  about 100 minutes, hard limit 120, stop rules; the hint ladder H0-H4; the partner station and the
  out-of-band channel; recording; synthetic identities and data protection); build qualification before
  every round (the build's identity from `dist/SHA256SUMS` and `dist/BUILD-MANIFEST.json`, the control map
  from the build's own Help, the contract items each task needs, the lab, the verdict: a core or safety
  task not runnable makes the round not passable); measures with the review's two numbers made operational
  (90 % core completion per task and for the chain A1-A4 without an endpoint typed, with the arithmetic at
  n = 8; 100 % on six safety items, each with an observed outcome and a comprehension question; severity
  scale; the verdict of a round; deviations); participants (the first-time rule, the four profiles P1-P4
  with their screener criteria, quotas of at least 8 with at least 4 per mode, returning participants,
  recruitment and accessibility, the synthetic roster); tasks A1-A4 (core: create, add from a card, accept,
  chat), B1-B6 (safety: verified vs request, Nearby without Internet, relay-only, block and decline, lock
  and the locked screen, identity change), C1-C8 (diagnostic: share, resize, no route, quit, reset, notes,
  bootstrap invitation, alias) and D1-D3 (monochrome, large print, screen reader), each with its card,
  success criteria, comprehension question and time limit; a traceability table (contract, flows, REV,
  UAT); rounds (pilot, formative, release gate) and what a pass does and does not authorize; the materials
  M1-M15 (screener, information sheet, consent form, pre-session questionnaire, facilitator script, partner
  station script, cards, observation sheet, SEQ, SUS and mental-model questions, control map, build
  qualification checklist, lab checklist, findings log, round report, synthetic identity roster);
  limitations; the checks made for the page; owner items; the record.
  - The numbers are proposals for the owner to confirm (REV-D1: "the owner confirms the numbers with the
    study protocol"). Nothing in the page is a result; no study was run, no participant was recruited.
  - **Ran:** nothing in a VM (documentation only: no build, no suite; the brief forbids the full gates).
    Host, read-only: both quoted passages compared with the sources (match word for word); every relative
    link resolves; every backticked path of the tree exists; the REV and UAT numbers used exist; prose
    lines at most 120 characters; no trailing whitespace, no tab.
  - Nothing committed (the brief forbids it). No edit under `src/`, `test/`, `UmbraVox.cabal`, `tools/`,
    `scripts/` or the lane A documents.
  - `build/test-tmp/goose/DONE.md` written: B1-B7 are all done; lane B's package list is complete.
- 2026-12-19 09:33–10:10 UTC, **B6 T01/T03 review record for the UVRA payload and identity store v8 (review
  queue A11; HANDOFF section 3, item (e), its part for the UVRA payload and store v8): done — documentation
  only, no source file changed.
  New `doc/recovery/T01-T03-REVIEW-UVRA-STORE-V8.md` (699 lines) for the independent reviewers and the
  owner's T01/T03 decision; it decides nothing.** Contents: the exact bytes of the acceptance notice
  (`FF 55 56 52 41 01 || cap(32)`, 38 bytes, inside a ratchet frame) and of store payload v8 (envelope,
  body, contact layout, status byte, bounds); the direction convention of the capability (stored: the one the
  peer issued us, under which we publish; derived: the one we issued the peer, under which we look it up);
  the runtime call graph (producers: `Requests.acceptRequest`, `Session.addSessionFor` at every pinned
  session start, `receiveAcceptNotice`; consumer: `recvLoopTUI` → `receiveAcceptNotice` with every refusal
  and its log reason by order of check); what authenticates the pinned fingerprint on each side (handshake
  v3, `sessionPeer`, the card); the argument for substitution, reflection, cross-contact and in-session
  replay, downgrade, mixed epochs, freshness, deniability; reconciliation after an interruption (two store
  writes on the requesting side); versioning (no negotiation; nothing released; the store exists only in
  development builds since 2026-12-04, v0.6.3 of 2026-05-26 predates it); the store operations and guards,
  the authorization points that read accepted contacts only, lock and failure atomicity; the migration
  table v1–v8 with the evidence that the verified bit had one writer since the store's first commit
  (`git grep` at `83a7bc59`, `adf73048`, `a752d418`, `3bb7d77f`); the standards mapping with the runtime
  code of each primitive; threat rows A47/A59/A60 and the tests behind them; what no test covers today
  (malformed/refused branches on the network, blocked sender, idempotence and replacement branches,
  dropped first notice, installed runs); 19 numbered questions (T01: encoding, binding by session,
  reconciliation rule, two writes, self rows, versioning, the `Invitation` label and the `scCapability`
  comment, Ed25519 seed as HKDF IKM, direction convention; store: the migration's trust reading, Reset
  keeping accepted rows with stale capabilities, status byte, card token lifetime, envelope version;
  T03: one capability for three domains, no relationship-level rotation, authenticated ownership, privacy
  residual); six observations (SESSION-CONTROL.md corrected here; the `scCapability` comment and
  `decodeStorePayloadV7` name; an old binary reads a v8 store as "malformed payload", not "unsupported";
  CONTACT-CARD.md sections 4/6 still say "unverified contact" for a pending row; A60's untested branches;
  the relationship events' `session_id`/`saved` fields are `[redacted]` by the log's safe list); and a
  register of the other T01/T03 values open (S08 settings keys, card reach label, card, handshake v3,
  UVSS/UVRL, presence v2, relay rid, B5's package records).
  - `doc/recovery/SESSION-CONTROL.md` (lane B's area): the acceptance notice is now in the control payload
    table (bytes, senders, effect); the relay notice's and the acceptance rule's "verified contact" is
    "accepted contact" (since MVP-S06, store v8); a pointer to the record.
  - **Ran (lane B VM, 2 cores, 8192 MB, after `vmwait.sh`; tree `3bb7d77f` + these docs).**
    `UMBRAVOX_VM_MEM_MB=8192 UMBRAVOX_VM_CORES=2 ./uv exec -- bash scripts/dev/suites.sh identity-pin
    identity-store hardening-tcp`: in-VM status 0, `VM_RESULT=PASS`; `identity-pin` rc 0 (37 PASS, 0 FAIL),
    `identity-store` rc 0 (65 PASS, 0 FAIL), `hardening-tcp` rc 0 (98 s; 70 PASS, 0 FAIL), each "All tests
    passed."; the test build log has no error or warning line. The console log's one `FAILED` is the VM's
    own "Logrotate configuration check" unit at boot. Logs `build/test-tmp/goose/b6-suites.log`,
    `b6-suite-identity-pin.log`, `b6-suite-identity-store.log`, `b6-suite-hardening-tcp.log`,
    `b6-vm-exec.log` (local). Not run: `devbuild.sh` (no Haskell change), `./uv check complexity` (no code),
    `./uv build`, `./uv test`, `./uv test secure-mvp-strict`, `./uv check` (the driver's). Host Go tests: not
    applicable (nothing under `tools/` changed).
  - Nothing committed (the brief forbids it). No `src/`, `test/` or `UmbraVox.cabal` edit was needed.
- 2026-12-19 07:26–08:35 UTC, **B5 package provenance (review R08, R12): done — every Linux package carries its
  provenance under `share/doc/umbravox/` (`BUILD-INFO.json`, `sbom.cdx.json`, `THIRD-PARTY-NOTICES.txt`,
  `licenses/` with 19 texts), bound to its build (status, version, target, profile, source commit, tree, dirty
  flag and digest, commit time, target registry, toolchain) and to the bytes beside it (the SHA-256 of the SBOM,
  the notices and every text); the dist smoke writes them in the guest, reads them back on the extracted package
  with the host's code and refuses three tampered copies by name; the host reads the same members from the
  archive and refuses a package that names another source, target, profile, version or registry, or whose
  digests do not match; `stage.json` and `BUILD-MANIFEST.json` carry the provenance record, compared by the
  reproducibility check. The dist smoke has 16 checks (was 14). The packages stay
  UNSIGNED-DEVELOPMENT-NOT-PRODUCTION. Nothing committed (the brief forbids it).**
  - **Design.** The guest's packaging step builds `umbravox-vm` in the VM (offline: `GOPROXY=off GOSUMDB=off
    GOWORK=off GOFLAGS= GOTOOLCHAIN=local`, fails when the digest of `go.mod`/`go.sum` changed), runs the hidden
    subcommand `umbravox-vm provenance generate` (`tools/cmd/umbravox-vm/cmd_provenance.go`), which writes
    `share/doc/umbravox/` under the work directory from `tools/pkg/dist`: `WriteProvenance` judges what it wrote
    as the host judges the archive (`PackageProvenance.Validate`), so nothing short of a complete provenance is
    written. The SBOM (`PackageSBOM`, CycloneDX 1.5, deterministic: timestamp = SOURCE_DATE_EPOCH = commit
    time, components sorted) has three groups: the Haskell closure from the build's `plan.json` (25 packages of
    the strict profile), the C components of `csrc/PROVENANCE.tsv` with role `runtime`/`link-probe` (20 since the
    review fix below: the extracted C, its two hand-written adapters and krmllib by file hash, the CryptoGen
    stubs, HACL* and mlkem-native one each; the `own` rows, our other hand-written C, are not components), and
    the bundled shared libraries from the library list (17 files, 11 nix packages) — 62 components (60 in the
    runs below, before the fix); any component without a license entry is an error
    (`nixLicenses`, keyed by the package name of the store path). The license texts are vendored in
    `packaging/licenses/` (20 texts; the VM's nix store has no license files), `SOURCES.txt` records each with
    its SHA-256 and origin (krmllib and fiat from the tree, the rest downloaded; recorded in `SOURCES.txt`),
    `TestLicenseBundleIntegrity` checks the table against the directory. No run token in the package: the token
    of a staged package is in `stage.json` only.
  - **`scripts/dist-package-linux.sh`.** Usage is now `RUN_TOKEN SOURCE_DATE_EPOCH VERSION BUILDDIR STAGE_DIR
    --commit C --tree T --dirty 0|1 --dirty-digest D --commit-time N --registry-revision R --registry-sha256 S`
    (validated: 40-hex commit and tree, dirty 0|1, a 64-hex digest only when dirty, commit time = EPOCH,
    registry revision `[A-Za-z0-9._-]+`, 64-hex registry digest; a violation exits 2 before any work directory
    is made). The library list is `sha256  name  store path` (the digest of the packaged bytes), which
    `BUNDLED-LIBRARIES.txt` now carries; two store paths for one library name are refused on the deduplicated
    list (ldd lists the loader itself with `=>` on this glibc). Section 4b writes the provenance; section 6
    runs `provenance verify` on the extracted package after three refusal controls (a record that names another
    commit, a copy without `licenses/LGPL-2.1.txt`, a copy with an altered `sbom.cdx.json`), then measures the
    SBOM digest, the notices digest and the number of texts; section 7 puts them into `stage.json` as
    `provenance`. `packaging/targets.json`: revision `2026-12-19.2`, registry sha256 `d22bd75d…`, smoke string
    extended.
  - **Host (`tools/pkg/dist`).** New: `buildinfo.go` (`BuildInfo`, `PackageProvenance.Validate`: `checkRecord`,
    `checkFiles`, `checkTexts`, `checkBinding`; `ReadPackageDir`; `WriteProvenance`), `sbom.go` (moved from
    `cmd_sbom.go`'s package SBOM: `PackageSBOM`, `ValidatePackageSBOM`, `Notices`, `HaskellComponents`,
    `BundledComponents`, `ParseStorePath`, `ParseBundledLibraries`), `licenses.go` (the table, `WriteLicenseBundle`),
    `provenance.go` (`ReadProvenance` of an archive). `InspectPackage` reads the members from the archive
    (`readProvenanceMember`) and returns the provenance with the binding (version, target, profile, source,
    registry); `ValidateStage`, `Finalize` and `Verify` refuse a stage or manifest record that lacks or
    contradicts the measurement (`ValidateProvenanceRecord`); `CompareArtifacts` compares it; `PackagingStep`
    passes the identity as validated arguments and quotes each for the guest shell (`shellArg`: an empty word
    becomes `''`). `ParseStorePath` was wrong for real store paths (anchored at `$`, hex-only hash): fixed to the
    nix base32 hash with a subpath, which had hidden a swallowed error in the tests (`testComponents` panics now).
  - **Tests.** `provenance_test.go` (new, 12 tests, on the real library list of the B4 package): `TestParseStorePath`,
    `TestParseBundledLibraries`, `TestBundledComponents` (11 packages), `TestHaskellComponents` (the closure of a
    plan without test-only libraries and without UmbraVox; refusals), `TestPackageSBOM` (deterministic, sorted,
    CycloneDX 1.5, tool and application metadata), `TestValidatePackageSBOM` (struct-based faults), `TestNotices`,
    `TestLicenseBundleIntegrity` (SOURCES.txt digests, every table entry has its texts, `WriteLicenseBundle`
    names unique), `TestRepositoryCComponents` (20 since the review fix below; the count derived from the
    registry rows by the test's own origin table; no `unverified-`; since the second review fix below: the
    package URL, version and one recorded license of `hacl-star` and `mlkem-native`, no package URL on any other
    C component), `TestCComponentsRefuseLinkedOriginWithoutRule`
    (new, review fix), `TestCComponentsVendoredLibraries` (new, second review fix: a synthetic registry with
    linked `hacl`, `mlkem-native` and `fiat` rows, the records of all three vendored libraries),
    `TestRepositoryPackageProvenance` (two runs in reversed order, the same record),
    `TestWriteProvenanceRefuses`.
    `TestInspectPackage` (archive with the members; refusals: a record naming another source, a missing member
    (since the review fix below the required `INSTALL.txt`, before it the last entry, a listed text), a broken
    digest, an unlisted text, a pre-B5 archive; since the second review fix: a binding that expects another
    registry path), `TestInspectPackageRecordFaults` (new, second review fix: a full archive whose record has a
    source commit that is not an object name, another registry path or none, refused by the cause's name, with
    and without a binding), `TestPackagingStep` (quoting; refusals), stage,
    manifest and reproducibility fault cases for the record.
  - **Ran (lane B VM, 2 cores, 8192 MB, after `vmwait.sh`).** Run 1 (`b5/pkg1.log`, 08:09): FAILED by its own
    check, `dist: FAIL two bundled libraries have one name: ld-linux-x86-64.so.2` (the duplicate check on the raw
    list; fixed as above). Run 2 (`b5/pkg2.log`, 08:10–08:14): PKG1 rc 0 (70 s), PKG2 rc 0 (69 s), both archives
    `f734405d…`, 16/16 PASS. Run 3, the final tree (`b5/pkg3.log`, `b5/pkg3-vm-exec.log`, 08:23–08:28): `bash -n`
    rc 0; the five argument controls (bad commit, dirty without digest, commit time ≠ EPOCH, missing options, no
    options) each rc 2 and no work directory left; `go.mod`+`go.sum` digest `41bd9b8c…` before and after the
    tool build; PKG1 rc 0 (72 s), PKG2 rc 0 (70 s); both archives sha256
    `b06d7131c77912ee1ab2d598afb1bd21ced05a8c6926c7bc41d1b6fd9030d9a2` (7,408,069 bytes) and both `stage.json`
    `988be1e5…`: byte-identical; 16 `dist: PASS` per run, 0 FAIL; SBOM `93fb430a…`, notices `d709519b…`, 19
    texts, timestamp 2026-12-19T07:24:06Z, toolchain GHC 9.14.1, cabal 3.16.1.0, gcc 15.2.0, glibc
    `…-glibc-2.42-61`, VM system `nixos-system-umbravox-vm-26.05pre-git`. Section 8 of the run compared every
    bundled library with its store file: each packaged file is byte for byte the store file after
    `patchelf --remove-rpath`; the six glibc files (no run-path entry) are byte-identical to the store. Run 4
    (`b5/lib.log`, 08:28–08:29, `b5/inner-lib.sh`): patchelf 0.15.2 on libz, libdw, libsqlite3 — the same
    size, and every differing byte (104, 108, 98) inside the `.dynamic` section (file offsets: libz
    117776–118216 in `.dynamic` at 117744+560; libdw 729192–729633 in 729032+688; libsqlite3 1660408–1660817
    in 1660360+544), `.text` and `.rodata` unchanged. Host copies of run 3: `b5/stage-host3/`, `b5/stage-host4/`.
    Probe before the package was written (`b5/probe1.sh`, run as `./uv exec -- bash -c` at 07:28–07:30, `b5/probe1.log`), the
    measurement `doc/LICENSING.md` 3.8, `packaging/licenses/SOURCES.txt` and `README.txt` cite ("measured 2026-12-19"):
    under none of the eleven bundled libraries' store paths is a file named `*licen*`, `COPYING*`, `copyright*` or
    `AUTHORS*` (to depth 3, and nothing under `share/doc`, `share/licenses`, `share/info`, `nix-support` except zstd's
    `share/doc/zstd/zstd_manual.html`); the same probe read GHC's global package db, the strict build's `plan.json`
    (the GHC boot libraries and `network` only), and the strict executable's `ldd` (the bundled set).
  - **Host validation (temporary Go test, deleted after the run).** Run 2's stage (`b5/host-validate-run1.log`)
    and run 3's stage (`b5/host-validate-run2.log`): `ValidateStage` OK (sha256, 16 smoke checks, the provenance
    record); the second run the same archive and record; refused by name: a clean source against a package of a
    dirty tree, another dirty digest, another commit, another commit time, another version, another registry
    revision; `Finalize` → `Verify` OK with the manifest's artifact record carrying `provenance`; the pre-B5
    package (`b4/stage-host3`) refused: "required member share/doc/umbravox/BUILD-INFO.json missing";
    `InspectArchive` OK.
  - **Gates.** `cd tools && … go test -count=1 ./pkg/...`: all ok (`b5/go-test-1.log`, `b5/go-test-final.log`);
    `gofmt -l pkg cmd` empty, `go vet ./pkg/dist/ ./cmd/umbravox-vm/` clean. `./uv check complexity`: passed,
    rc 0 (`b5/check-complexity.log`: "Checked 424 Haskell files (max complexity 8)"; its shell warning names the
    same three long functions in other scripts as before — `fstar-eval-vectors.sh`, `check-isa-baseline.sh`,
    `release-package-platform.sh` — none of B5). `./uv check license`: passed, rc 0 (`b5/check-license.log`).
    gocyclo on the B5 files with the host's binary (a measurement, not a gate): the highest function of
    the B5 files is `checkRecord` (22; `checkSelf` was split into `checkRecord`, `checkFiles`, `checkTexts`),
    `ValidatePackageSBOM` 13 after a split; the repository's existing functions reach 66
    (`check_provenance.go:provenanceProblems`).
    `go -C tools run ./cmd/umbravox-vm check dist` on the host, once: rc 1, "stale: built with target registry
    `b0b6aa87…`, current registry is `d22bd75d…`" (fail-closed as designed: the worktree's `dist/` predates B5).
    Not run (no Haskell, suite or shard change; the brief limits the full gates): full `./uv build`, `./uv test`,
    `./uv test secure-mvp-strict`, `./uv check` as a whole, `devbuild.sh`.
  - **Docs.** `doc/BUILD-PATHS.md` (the dist tree with the four members, their generation, the smoke's checks,
    the host validation, the manifest and reproducibility record); `doc/SBOM.md` (network row, SQLite row, the
    bundled-library table 3.1b, new 5b "The package SBOM", section 6 corrected); `doc/LICENSING.md` (matrix
    rows, HACL* MIT OR Apache-2.0 used under MIT, 3.1 and 3.5–3.7 rewritten or new, 3.8 the LGPL libraries with
    the measurement above, section 4 checklist mapped to the shipped files and tests, section 5 the license
    directory); `doc/RELEASES.md` (new "Package provenance (review R08, R12)": what ships, how it is made and
    checked, what stays open); `packaging/licenses/README.txt`, `SOURCES.txt`.
  - **Review fix, 08:46–08:58 UTC (the read-only review of this tree, `build/test-tmp/goose/review.md`, finding 1
    BLOCKING; logs `build/test-tmp/goose/fix/b5-review/`).** The reader moved from `cmd_sbom.go` had lost
    HEAD's `case "adapter"`: `csrc/extracted/aesgcm.c` and `sha256.c`, the hand-written adapters of the runtime
    AES-256-GCM/SHA-256 path, were silently dropped from `build/sbom.cdx.json` and from every package SBOM, and
    `TestRepositoryCComponents` derived its expectation with the same switch, so its count still matched. Fixed
    in `tools/pkg/dist/sbom.go` (`CComponents`): `"adapter"` restored, as at HEAD (components
    `umbravox-adapter-aesgcm` and `umbravox-adapter-sha256`, Apache-2.0, the file's SHA-256); `case "own"` is
    documented as the one origin of a linked row that is deliberately not a component; `default` returns
    `linked row of origin %q has no component rule`, so a linked `pqclean` or `monocypher` row (test oracles
    today) stops the SBOM instead of vanishing. `TestRepositoryCComponents` now derives the expectation from
    its own three origin tables (per file, per library, `own`), fails on a linked origin outside them, keeps the
    count (20), requires the names of the two extracted files, the two adapters and `cryptogen-aes256`, and
    checks the hash and the license of the four AES-GCM/SHA-256 runtime files; new
    `TestCComponentsRefuseLinkedOriginWithoutRule` (linked `pqclean`/`monocypher` refused in `CComponents` and
    `ProvenanceComponents`; oracle, unused and `own` rows give no component and no error). Two mutations run by
    hand and caught (adapter removed: the error names `PROVENANCE.tsv:42`; adapter removed and `default` a
    no-op: 18 components against 20 and the refusal test fails). The non-blocking notes taken: 5 (the
    `TestCheckArchive` case "missing member" now drops the required `INSTALL.txt` instead of the last entry, a
    listed text, so its label is true; the listed-text refusal stays its own case) and 6 (the script's
    library-list comment says what is checked where: no separate presence check, an empty digest refused by
    `ParseBundledLibraries`). Not taken, open: 2 (the host does not hash the
    archive's `lib/*` against the SBOM components), 3 (`Notices` hardcodes "strict profile"), 4 (sqlite
    `blessing` as a CycloneDX `license.id`). Docs: `doc/SBOM.md` 5b, `doc/LICENSING.md` 4, `doc/BUILD-PATHS.md`,
    `doc/RELEASES.md`, `packaging/licenses/README.txt`. **Ran:** host, sanctioned form, `cd tools && … go
    test -count=1 ./pkg/...` all ok (`go-test-final.log`), `go vet ./pkg/dist/ ./cmd/umbravox-vm/` clean,
    `gofmt -l pkg cmd` empty, `bash -n scripts/dist-package-linux.sh` rc 0; lane B VM after `vmwait.sh`
    (2 cores, 8192 MB): `./uv check complexity` passed, rc 0 (`check-complexity.log`: "Checked 424 Haskell
    files (max complexity 8)", the same three shell warnings as before, none of B5) and `./uv check license`
    passed, rc 0 (`check-license.log`). Not run: the dist smoke in the VM (the lead's full `./uv build` runs
    it on the regenerated packages); no Haskell source changed. **Consequence:** the `dist/` of run 3 above is
    stale against this tree: its package SBOM has 60 components (digest `93fb430a…`); a package built from this
    tree has 62 and another SBOM digest, so its `BUILD-INFO.json`, `stage.json` provenance record and
    `BUILD-MANIFEST.json` differ until the lead regenerates `dist/`; `build/sbom.cdx.json` likewise at the next
    `./uv sbom`.
  - **Review fix 2, 09:05–09:25 UTC (the second read-only review of this tree, `build/test-tmp/goose/review.md`,
    finding 1 BLOCKING; logs `build/test-tmp/goose/fix/b5-review2/`).** The reader moved from `cmd_sbom.go` had
    also dropped the package URLs of the vendored libraries: HEAD's `scanProvenance` gave `hacl-star`
    `pkg:github/hacl-star/hacl-star@504c298`, `mlkem-native`
    `pkg:github/pq-code-package/mlkem-native@d2cae2be…` and `fiat-crypto` `pkg:github/mit-plv/fiat-crypto@9d068246…`,
    `CComponents` set none, so `build/sbom.cdx.json` and every package SBOM lost them and `doc/SBOM.md` 3/5
    said what was no longer true; `TestRepositoryCComponents` checked hash and license only. The same move had
    also changed mlkem-native's record from the single `Apache-2.0` ("the option UmbraVOX uses", as its own
    comment still said) to the three alternatives in the CycloneDX `licenses` array. Fixed in
    `tools/pkg/dist/sbom.go` (`CComponents`: the three PURLs restored as literals beside their sources, the
    comment says why a vendored library has one and a file of our own making has none; the stale
    `doc/THIRD_PARTY_LICENSES.md` reference now points at `doc/LICENSING.md`) and `tools/pkg/dist/licenses.go`
    (mlkem-native recorded under `Apache-2.0` alone again, as at HEAD and as the notices say UmbraVOX uses it;
    the alternatives stay in its note and the upstream LICENSE file with the three texts still ships; texts
    and their digests unchanged, so the license bundle is the same 19 files). Tests: `TestRepositoryCComponents`
    requires the PURL, the version and the one recorded license of `hacl-star` and `mlkem-native` and that no
    other C component carries a PURL; new `TestCComponentsVendoredLibraries` (synthetic registry with linked
    `hacl`, `mlkem-native` and `fiat` rows: one component each, whatever the number of files, with the PURL,
    the license and its texts, no file hash; `ProvenanceComponents` gives the same components — the only
    place `fiat-crypto`'s record is reached, the repository's fiat row being a test oracle); the two share
    `vendoredRecords`/`checkVendoredRecord`, and the four-file check moved into `checkFileComponent`
    (`TestRepositoryCComponents` 27, was 29). Mutations run by hand, each caught by name (file restored byte
    for byte, `cmp` against a kept copy; `fix/b5-review2/mutations.log`): the three PURLs removed → `purl "",
    want …` in both tests; mlkem-native back to three identifiers → `license Apache-2.0 OR ISC OR MIT (3
    choices), want Apache-2.0 alone`. Non-blocking notes of the same review taken: 2 (`checkBinding` compares
    `registry.path` too, and `checkRecord` refuses a record without one; new `TestInspectPackageRecordFaults`
    on a full archive — the old "broken record" case was an archive of the provenance members alone, refused
    for a missing executable whatever the record said, and is replaced by cases that name the cause; the
    unused `provenanceEntries` helper is gone; mutations: the comparison removed → `registry path: accepted`,
    the record check removed → `no registry path … <nil>`), 3 (`WriteProvenance`'s comment says the members are
    written before they are judged and that the caller must not package a refused directory), 4
    (`hackageLicense`'s comment no longer says "as before": the former table of `cmd_sbom.go` knew fourteen
    Hackage packages that the shared table does not, none in today's freeze file), 6 (the probe row above).
    Not taken, for owner item 2 (review note 5): the alternatives of gmp, elfutils, zstd, krmllib and
    monocypher are one `licenses` entry each; mlkem-native now follows the "chosen license alone" form.
    Docs: `doc/SBOM.md` 5b (the package URLs, the tests, mlkem-native's record), `doc/LICENSING.md` 4 (the
    same and the registry path binding). **Ran:** host, sanctioned form, `cd tools && … go test -count=1
    ./pkg/...` all ok (`fix/b5-review2/go-test-final.log`), `go vet ./pkg/dist/ ./cmd/umbravox-vm/` clean,
    `gofmt -l pkg cmd` empty; lane B VM after `vmwait.sh` (2 cores, 8192 MB): `./uv check complexity` passed,
    rc 0 (`fix/b5-review2/check-complexity.log`: "Checked 424 Haskell files (max complexity 8)", the same
    three shell warnings, none of B5; its `FAILED`/`error:` lines are GRUB and the logrotate boot unit) and
    `./uv check license` passed, rc 0 (`fix/b5-review2/check-license.log`). gocyclo on the host as a
    measurement: `CComponents` 20 (unchanged), `checkBinding` 12, `checkVendoredRecord` 14
    (`fix/b5-review2/gocyclo.log`). Not run: the dist smoke in the VM (the lead's full `./uv build` runs it on
    the regenerated packages); no Haskell source changed. **Consequence:** the package SBOM differs from
    the staged packages' in the PURLs of two components and in mlkem-native's license entry as well as in the
    62 components, so what the first review fix said of `dist/` stands (regenerate; SBOM digest and
    provenance record change); `build/sbom.cdx.json` regains the two PURLs at the next `./uv sbom`. One rule
    slip, for the record: `python3 -` with an empty here-document was typed once by accident while editing the
    report (no effect); the edit was made with the editing tool.
  - **Owner items.** (1) Legal review of the license bundle and of the LGPL-2.1 §6 / LGPL-3.0 §4 notice
    practice for the bundled libraries (the per-file notices of the FSF-owned works, elfutils and numactl are in
    their sources, not reproduced in the package). (2) The license statements follow nixpkgs' metadata at the
    pinned revision where it differs from upstream (xz/liblzma 0BSD; GMP LGPL-3.0 OR GPL-2.0; elfutils
    GPL-2.0-only OR LGPL-3.0-or-later; sqlite "blessing"): to confirm. Where a component offers alternatives
    (GMP, elfutils, zstd, krmllib, monocypher) the SBOM lists them as one `licenses` entry each and the notices
    say UmbraVOX distributes under the first named; a CycloneDX array does not say whether its entries are
    alternatives or cumulative, so the form — an `expression` ("A OR B") or the chosen license alone with the
    alternatives in the notice, which is mlkem-native's, as at HEAD — is for that review to choose (review of
    2026-12-19 09:05, note 5). (3) HACL* is MIT OR Apache-2.0; we
    state MIT (every vendored file carries the MIT notice) and ship the MIT text. (4) New stored formats, open
    for T01/T03 review before a wire freeze: `BUILD-INFO.json`, the `provenance` record of `stage.json` and
    `BUILD-MANIFEST.json`, the package SBOM `sbom.cdx.json`, the three-column `BUNDLED-LIBRARIES.txt`.
    (5) `./uv check complexity`'s Go part cannot fail: `gocyclo` exits 1 when it lists functions and the
    output is read only on a zero exit (`cmd_check.go`); the shell function-length part warns only.
    (6) The VM runs used a synthetic dirty digest (`1111…`) for a tree that is in fact dirty; the lead's
    full `./uv build` measures the real one and regenerates `dist/` and its reproducibility record.
    (7) Two rule slips of this run, for the record: a scratch file was written to `/tmp` for a moment
    (removed at once), and `python3 --version` was typed once by accident (no effect); the `check dist` run
    above compiled the wrapper's package on the host once.
- 2026-12-19 06:16–07:15 UTC, **B4 PIE and full RELRO (review R11, owner decision REV-D4): done — both package
  executables are full RELRO (GNU_RELRO and BIND_NOW) with a non-executable stack, measured three ways (guest
  `readelf` before archiving, guest `readelf` on the extracted package, host read of the archive's ELF), recorded
  in `HARDENING.txt`, `stage.json` and `BUILD-MANIFEST.json`, and refused when absent or contradicted. PIE is
  not linkable with the pinned GHC for these statically linked executables: the documented exception, with the
  evidence in `doc/RELEASES.md` "Package hardening". `UmbraVox.cabal` was edited (the brief allows it for B4):
  link flags only. Nothing committed (the brief forbids it).**
  - **Finding (three VM probes, `build/test-tmp/goose/b4/probe{,2,3}.sh`, logs `probe*-vm-exec.log`).** The dev VM's
    toolchain: GHC 9.14.1 (`ghc-9.14.1-with-packages`), gcc wrapper 15.2.0 (links PIE by default; no
    `NIX_HARDENING_ENABLE`), binutils 2.46 (GHC links with `-fuse-ld=gold`), glibc 2.42-61. The driver knows
    `-pie`, `-no-pie`, `-fPIC`, `-fPIE`; its default link passes `-no-pie` and compiles `-fno-PIC`; with `-fPIC`
    the native-code object is position-independent (only `PC32`/`PLT32`/`64` relocations; without it 19
    `R_X86_64_32S`). The PIE link fails on GHC's shipped static libraries, which the two executables link (no
    `libHS*` entry in their `NEEDED` lists): `objdump -r` over the whole archives counts `R_X86_64_32`/`32S`
    relocations — `libHSghc-internal-9.1401.0-7f87.a` 114,430, `libHSbase-4.22.0.0-9f07.a` 17,407,
    `libHSunix-2.8.8.0-fc96.a` 5,844, `libHSrts-1.0.3.a` 2,499, `libHStemplate-haskell-2.24.0.0-e5a3.a` 1,579,
    `libHSinteger-gmp-1.1-e91c.a` 153. `ld.gold`: "requires unsupported dynamic reloc 11; recompile with -fPIC"
    (11 is `R_X86_64_32S`); `ld.bfd` (`-optl-fuse-ld=bfd`): "relocation R_X86_64_32S against
    `.data.the_ghc_hs_iface' can not be used when making a PIE object; recompile with -fPIE"
    (`libHSghc-internal-…a(RtsIface.o)`), then 406 further errors, the first in `libHSrts-1.0.3.a`. A statically
    linked PIE needs a toolchain whose static libraries are PIC, i.e. a change of the pinned dev VM image. The
    dynamic way works: `ghc -dynamic -fPIC -pie` links a PIE against GHC's 98 shipped `.so` and the store's
    `libHSnetwork-3.2.8.0-…-ghc9.14.1.so` (30 `NEEDED`, ran); UmbraVox's only dependency outside GHC's boot
    libraries is `network`. Not adopted in B4: it changes the package's linking model (the library compiled twice,
    about 30 more bundled Haskell `.so`, ISA scan of new objects, B5 licences). Recorded as the route to lift the
    exception; an owner/lead decision.
  - **Link flags (`UmbraVox.cabal`).** Common stanza `hardened-link` (`ghc-options: -optl-Wl,-z,relro
    -optl-Wl,-z,now`), imported by `executable umbravox` and `executable umbravox-headless`. `-optl` flags reach
    the link step only: no object changes, `vm-init`'s cc-options sync is not involved, `./uv check isa-baseline`
    is unchanged (OK, 505 objects, 10 executables). Before: `EXEC`, partial RELRO (GNU_RELRO without BIND_NOW);
    now: `FLAGS BIND_NOW` and `FLAGS_1 NOW`, GNU_RELRO covering `.got`/`.got.plt` (umbravox `0x98fc70+0x1390` →
    `0x991000` with `.got` `0x990768` and `.got.plt` `0x990780+0x880`; headless `0x7dfe10+0x11f0` → `0x7e1000`
    with `.got.plt` `0x7e07c0+0x838`).
  - **Dist smoke (`scripts/dist-package-linux.sh`).** Judge `hardening FILE` (`readelf`: PIE when the type is
    "DYN (Position-Independent Executable"; RELRO full only with `GNU_RELRO` and `BIND_NOW`/`FLAGS* NOW`; NX when
    `GNU_STACK` carries no `E`); requirement `require_hardened` (full RELRO and NX stack, else FAIL; PIE
    recorded). Section 2b, before the archive: five gcc-built controls (`-no-pie`; `-z norelro -z now`;
    `-z relro -z now`; `-pie -z relro -z now`; `-z execstack`) with asserted verdicts and refusal controls, then
    both executables required; the package's `HARDENING.txt` is generated from
    `packaging/linux-x86_64/HARDENING.txt` with the measured lines. Section 6: measured again on the extracted
    executables, equal to the packaged state, and `HARDENING.txt` must state it. Section 7: `stage.json` gains
    `hardening`, keyed by member name (`libexec/<exe>`: `pie`, `relro`, `nx`). 14 smoke checks (was 11). The two
    `{ … } > file` groups became the functions `bundled_libraries()` and `stage_record()`: the complexity gate's
    awk reads a group closer as the end of the last function defined and reported `require_hardened() (125 lines)`.
  - **Host (`tools/pkg/dist`).** `InspectArchive` returns the hardening read from the ELF of each executable
    member: `PT_GNU_RELRO`, `BIND_NOW` from the `PT_DYNAMIC` array (`DT_BIND_NOW`, `DT_FLAGS & DF_BIND_NOW`,
    `DT_FLAGS_1 & DF_1_NOW`; not a section header, which a stripped file need not keep), `PT_GNU_STACK` without
    `PF_X`, PIE = `ET_DYN` with `PT_INTERP` (an `ET_DYN` without an interpreter is refused). `CheckArchive`
    requires full RELRO and NX of both; `ValidateHardening` refuses a stage record or a manifest record that lacks
    or contradicts the measurement; `ValidateStage` and `Verify` (hence `./uv check dist` and `./uv release
    secure-mvp`) call it; `BUILD-MANIFEST.json` carries `hardening` per target; the reproducibility comparison
    includes it (`sameHardening`). Tests: a synthetic ELF per state (`hardenedELF`, `sharedObject`),
    `CheckArchive` fault controls (no program headers, no RELRO, partial RELRO, executable stack, shared object,
    the headless executable without RELRO), `TestInspectArchive` (PIE accepted and recorded; a record refused
    when nil, empty, claiming PIE, claiming partial RELRO, claiming no NX, lacking one executable, naming a
    foreign member), stage and manifest fault cases, `CompareArtifacts` unequal on a hardening difference.
    `go test ./pkg/...` passes (`b4/go-test-final.log`); `gofmt -l` and `go vet` clean.
  - **Ran (lane B VM, 2 cores, 8192 MB, after `vmwait.sh`).** Run 1 (06:40–06:46 UTC, `b4/inner-build.sh`,
    `build.log`, `build-vm-exec.log`, `devbuild.log`, `cabal-build-strict.log`): `devbuild.sh` rc 0 (no error or
    warning line); the strict step `cabal build all --enable-tests --builddir=dist-newstyle/mvp-profile
    --constraint='UmbraVox +mvp-profile'` rc 0, 0 errors, 0 warnings (the executables relinked, "Library
    changed"); packaging alone PKG rc 0, 14/14 `dist: PASS`; `readelf` of the built strict executables before
    strip: full RELRO. Run 2 (06:49–06:50, `b4/inner-pkg2.sh`, `pkg2.log`): after the stage.json key fix 14/14,
    and the standard-profile executables (`dist-newstyle/build`) are full RELRO too. Run 3 (07:03–07:04,
    `b4/inner-pkg3.sh`, `pkg3.log`): the refactored script, `bash -n` OK, 14/14, PKG rc 0. All three staged
    `umbravox-v0.7.0-linux-x86_64-strict.tar.gz` with sha256
    `ecb4eee5f8e0549d4858ce12a0b72df8ce263d87fad2299268c0a4af1a1553d8` (7,361,591 bytes; the pre-B4 archive was
    `3d189df8…`, 7,327,098 bytes); the package's `HARDENING.txt` states `PIE: no RELRO: full NX stack: yes` for
    both executables; `BUNDLED-LIBRARIES.txt` 22 lines as before. Host copy of run 3's stage: `b4/stage-host3/`.
  - **Host validation (temporary Go tests, deleted after the run; `ValidateStage` → `Finalize` → `Verify`).** On
    run 3's stage (`b4/host-validate-run3.log`): accepted, 14 smoke checks, hardening `{libexec/umbravox: pie=false
    relro=full nx=true, libexec/umbravox-headless: the same}`, `BUILD-MANIFEST.json` carrying it; the same manifest
    with `pie=true` refused ("the hardening record's entry for libexec/umbravox … differs from the archive's
    ELF"). The worktree's pre-B4 `dist/` archive refused (`b4/host-refuse-pre-b4.log`): "entry …/libexec/umbravox:
    partial RELRO, want full (GNU_RELRO segment and BIND_NOW; owner decision REV-D4)". Host scratch harness of the
    judge on gcc-built controls and on the old package (`b4/scratch/`, not a gate): `-no-pie` → partial; `-z
    norelro` → none; `-z now` → full; `-pie -z now` → PIE, full; `-z execstack` → NX no; the three bad ones
    refused; the old package `pie=no relro=partial nx=yes` refused.
  - **Gates.** `./uv check isa-baseline`: OK (505 objects, 10 executables), rc 0 (`b4/check-isa.log`; 18 leftover
    objects of removed sources and 1 delisted source in `dist-newstyle/build`, not linked, as before). `./uv check
    complexity` on the final tree: passed, rc 0 (`b4/check-complexity2.log`; its shell warning names the same three
    long functions in other scripts, none of B4; the only "Warning" lines of the VM log are cabal's offline
    "No remote package servers"). `./uv check dist` on the worktree's `dist/`: rc 1, "stale: built with target
    registry `b0b6aa87…`, current registry is `51fe7f56…`" (fail-closed as designed; `b4/check-dist-stale.log`).
    Not run (no Haskell source, suite or shard change; the brief limits the full gates): full `./uv build`,
    `./uv test`, `./uv test secure-mvp-strict`, `./uv check` as a whole.
  - **Docs.** `doc/RELEASES.md` "Package hardening (owner decision REV-D4, review R11)": what is enforced, the
    exception and its evidence, the dynamic-way route and its cost, the residual (the launcher's interpreter; ASLR
    of the two executables open). `doc/BUILD-PATHS.md`: the dist tree with `HARDENING.txt`, the hardening read
    before archiving, the host validation, the manifest and the reproducibility record.
    `packaging/linux-x86_64/INSTALL.txt` one sentence; `packaging/linux-x86_64/HARDENING.txt` (new template);
    `packaging/targets.json` (smoke string; revision `2026-12-19.1`, registry sha256 `51fe7f56…`).
  - **Owner items.** (1) Review the PIE exception with the release (REV-D4) on the recorded evidence. (2) Decide
    whether to take the dynamic way (PIE) with its recorded cost, a toolchain with PIC static libraries, or keep
    the exception. (3) The compiled launcher (B3) stays the residual of the interpreter's own start. (4) The lead's
    full `./uv build` regenerates `dist/` and its reproducibility record.
- 2026-12-19 05:40–06:05 UTC, **B3 review fix (one blocking finding, two not blocking): done — the dist smoke's
  "libraries resolve inside the package" check is fail-closed again and controlled; the `LD_*` leak check covers
  the moved package; the R10 control asserts the `LD_LIBRARY_PATH` its pass line names; `INSTALL.txt` states the
  interpreter residual. Nothing committed (the brief forbids it).**
  - **Blocking finding 1 (`scripts/dist-package-linux.sh`).** The space-safe parser of the bundled loader's
    `--list` output (`sed -n 's/^[^=]*=> \(.*\) (0x[0-9a-f]*)$/\1/p'`) emitted only lines ending in ` (0x…)`;
    `name => not found` — a library the bundled loader cannot find — was dropped silently and the check passed
    with "libraries resolve inside the package only" (the old `awk '{print $3}'` yielded `not` and failed).
    Reproduced on the host with a synthetic listing: the old pipeline gave `[]`. Fix: a judge
    `unresolved LISTING ROOT` refuses every `=>` line that does not end in ` (0x…)` before it judges the paths;
    a control on synthetic listings proves that it refuses `=> not found` and a library outside the package and
    accepts one under `lib/` (new `dist: PASS control: the library check refuses a '=> not found' line and a
    library outside the package`; 11 smoke checks now, was 10).
  - **Finding 2 (leak check vacuous for the moved package).** The `LD_*` leak check grepped the launcher's stderr
    for `$P/`; through `$L/to-moved` the package lives under `$R`, so it could not fire there. It greps `$WORK/`
    now: both trees lie under it, and the interpreter's own start-up lines name the system's store, never `$WORK`.
  - **Finding 3 (pass line without assertion; docs).** The R10 control's pass line named `LD_LIBRARY_PATH`, which
    the control did not assert. A first attempt (`grep -q ldpath` on the control's stderr) FAILED in the VM
    (run 1, `dist: FAIL control: LD_LIBRARY_PATH not honoured by the direct run`): the control passes
    `--library-path`, which overrides `LD_LIBRARY_PATH` (ld.so(8)), so the variable is not visible in that run.
    Now a second direct run without `--library-path`, `LD_LIBRARY_PATH="$P/lib"`, must list every library under
    `lib/` (the judge refuses a listing that does not: found in the system, or `not found`). `INSTALL.txt` states
    the interpreter residual in one sentence (the package report's line claiming it was documented there was
    wrong before); "(the bundled loader printed nothing)" in the B3 entry corrected; the B3 entry's clock
    corrected (it read 05:35, written at 05:31).
  - **Ran (lane B VM, 2 cores, 8192 MB, after `vmwait.sh`).** The packaging and smoke alone
    (`./uv exec -- bash -c "... bash scripts/dist-package-linux.sh f1f1… 1797655550 v0.7.0
    dist-newstyle/mvp-profile /tmp/b3fix-stage ..."`, `build/test-tmp/goose/fix/inner.sh`) three times:
    run 1 (`fix/pkg-alone-run1.log`) failed on my own too-strict `ldpath` grep (finding 3), PKG rc=1, the seven
    checks before it PASS; run 2 (`fix/pkg-alone-run2.log`) and run 3 on the final script (`fix/pkg-alone.log`;
    script sha256 `37654421…`) PKG rc=0, in-VM status 0, 11/11 `dist: PASS`, staged archive sha256
    `55019fedef95c55990b9ba67258c48f1fc8812c6848e496fd5e243ac05469f0b` in both (only the script comment differs
    between them), its `INSTALL.txt` carrying the new sentence. Host probe of the judge on synthetic listings
    (`fix/probe-judge.sh`, `fix/probe-judge.log`): `not found` rejected, outside rejected (also a sibling
    directory with the package root as prefix), inside under a path with spaces accepted, vDSO-only accepted,
    mixed rejected. `./uv check complexity`: passed (420 Haskell files, max 8; the same three long functions in
    other scripts warned; 0 error and warning lines in `build/vm-output/vm-exec.log`;
    `fix/check-complexity.log`).
  - Not run (no Haskell, Go, cabal or shard change; the brief limits the full gates): `devbuild.sh`, suites,
    `./uv build`, `./uv test`, `./uv check` as a whole. The worktree's `dist/` (archive `3d189df8…`) is stale
    against the tree after this fix; the lead's full `./uv build` regenerates it.
- 2026-12-19 05:31 UTC, **B3 Launcher (owner decision REV-D4; review R09, R10): done — the package launchers find
  the package through their real location, symbolic links followed, and remove every `LD_*` variable before the
  bundled loader starts; the dist smoke tests it (measured).** (The entry first carried 05:35, written ahead of
  the clock; corrected to the file's write time, 05:31.)
  - **Launcher.** New reviewed template `packaging/linux-x86_64/launcher.sh` (`scripts/dist-package-linux.sh`
    fills `@VERSION@`, `@TARGET@`, `@EXE@`; the heredoc in the script is gone). POSIX sh plus `readlink`, the only
    external command, started after the clearing. In order: (1) every `LD_*` variable is unset (`for entry in
    $(set)` with globbing off; pattern `LD_=*|LD_<identifier>=*`), so nothing the launcher starts gets one, the
    bundled loader included; (2) the launcher's own symlink chain is followed with `readlink` (at most 40 hops,
    absolute and relative targets); (3) the package root is the physical parent of the launcher's directory,
    `cd -P` + `pwd -P`: dash, bash and busybox sh strip a `..` after a symbolic link to a directory *lexically*
    (`cd link/..` leaves the package), which the old launcher shared — a linked `bin/` directory gave exit 127
    besides the linked launcher of R09; (4) the exec is unchanged (`--inhibit-cache --library-path "$here/lib"
    --argv0 "$0" libexec/<exe>`), the rest of the environment passed on. `dirname` is a parameter expansion now,
    so no external command's output is captured before the clearing.
  - **Found by the tests while writing them.** With `LD_SHOW_AUXV=1` in the environment the external `dirname`
    printed the auxv block into the captured `$(dirname …)` and the launcher broke ("File name too long"); the
    order above and the builtin fix it. `umbravox-headless` has no `--version` (it refuses unknown options with
    its usage line and exit 64): the headless launcher is probed that way.
  - **Residual, written into the template and `packaging/linux-x86_64/INSTALL.txt`.** The launcher is a
    `#!/bin/sh` script, so the system's loader starts its interpreter with the user's environment before the
    script runs: `LD_TRACE_LOADED_OBJECTS=1` stops every script on the system, and `LD_DEBUG`, `LD_SHOW_AUXV`,
    `LD_PRELOAD` print their lines for the interpreter's own start-up. The launcher controls what the bundled
    loader and UmbraVOX receive, nothing before. A compiled launcher would close it (owner decision; not in
    REV-D4).
  - **Dist smoke** (`scripts/dist-package-linux.sh` section 6, now extracting under `ex tract/`): the existing
    "libraries resolve inside the package" check split the loader's `--list` lines on whitespace (`awk '{print
    $3}'`) and failed under the space; it parses `=> path (address)` now. New: R09 — both launchers through an
    absolute link, a relative link, a chain of two, a link to `bin/` itself, a moved copy of the package under
    `relo cated/moved pkg`, a link into it, and a relative path from inside the package. R10 — a control in which
    the bundled loader run directly honours `LD_PRELOAD`, `LD_DEBUG`, `LD_TRACE_LOADED_OBJECTS` and
    `LD_LIBRARY_PATH` (preload warning, `find library=` lines, `=>` listing), so the launcher checks cannot pass
    vacuously; through the launchers with `LD_PRELOAD, LD_LIBRARY_PATH, LD_AUDIT, LD_DEBUG, LD_BIND_NOW,
    LD_VERBOSE, LD_WARN, LD_, LD_MULTI` set the version line is intact and no stderr line names the package
    (the bundled loader printed no debug line; the interpreter's own start-up lines, which name the system's
    store, are not judged); and the shipped launcher file in a test package whose loader is a
    script that reports its arguments, every `LD_*` it sees and the environment it keeps: fixed options, program
    and arguments exact, `UMBRAVOX_KEEP=yes HOME=…` passed on, no `LD_*` at all — under the full set including
    `LD_SHOW_AUXV`, `LD_DEBUG_OUTPUT`, `LD_PROFILE*`, `LD_ORIGIN_PATH`, `LD_POINTER_GUARD`. stage.json and
    BUILD-MANIFEST.json list the checks.
  - **Host.** `tools/pkg/dist/archive.go`: `CheckArchive` also requires every `bin/` member to be an executable
    `#!/bin/sh` script (fault controls in `dist_test.go`: not executable, not sh, empty, an extra non-script
    under bin/). `go test ./pkg/...` passes.
  - **Host scratch harness** (shell only, `build/test-tmp/goose/b3/scratch/t/`, not a gate): the new launcher
    under dash, bash and busybox sh, five invocation forms each (direct, absolute link, chain, relative link,
    linked `bin/` directory) — all reach the fake loader with no `LD_*` and `UMBRAVOX_KEEP=yes`. The old launcher
    from `dist/`: direct, it hands `LD_DEBUG, LD_LIBRARY_PATH, LD_PRELOAD` on; all four link forms exit 127.
    R09 and R10 reproduced, then fixed.
  - **`./uv build`** (lane B VM, 05:16–05:26 UTC): 0 errors and 0 warnings in `cabal-build.log` and
    `cabal-build-strict.log`; every smoke check PASS in the VM (`build/test-tmp/goose/b3/build2.log`,
    `build/vm-output/vm-exec.log`); `dist/linux-x86_64/umbravox-v0.7.0-linux-x86_64-strict.tar.gz` sha256
    `3d189df82aac7253c4eaacff40a63fd9f0a7450c53bdebdb478a209509b19d21` (7,327,098 bytes), run
    `52132fbfd8b11ae51c84c95ff770d0dd`, commit `94684a59` dirty digest `3be0279a…`; `./uv check dist` rc 0.
    UNSIGNED-DEVELOPMENT-NOT-PRODUCTION. `./uv check complexity`: passed (420 Haskell files, max 8; gocyclo
    over tools/: nothing over 8; its shell warning names three long functions in other scripts, none of B3).
  - **For the lead.** The first `./uv build` of this run was killed by the goose tool's 300-second bound
    mid-compile and left zero-byte `TUI/IdentityPayload.{o,dyn_o}` beside valid `.hi` files in
    `dist-newstyle/mvp-profile` on the lane B cache disk; the next build's strict step failed in `ld.gold`
    ("file is empty"). The four files were removed in the VM and the build re-run (green above). Nothing else
    was touched. The lane B cache disk is otherwise as B1 left it.
- 2026-12-19 04:35 UTC, **B2 F* SHA512 stall (HANDOFF section 3 items 0-1): found with `--log_queries`,
  repaired, gate PASS alone and in the complete run (done; the complete run is red for other reasons, below).**
  - **Finding.** `--log_queries` on the whole module with the gate's flags (`.t09-scratch/sha512-logq2.sh`,
    evidence `build/test-tmp/goose/b2/logq2/sha512-logq2/`): F* writes one file `queries-Spec.SHA512.smt2`
    (16.1 MB); 318 of its 319 queries carry a `; STATUS: unsat` trailer. The query without an answer is the
    LAST query of the body of `initial_schedule_prefix_index` (lines 939-978): the wildcard case of the
    16-branch `match t` (`~(t = 0) /\ ... /\ ~(t = 15)`, `t < 16`). It is not the val of
    `schedule_low_words_spec` (the earlier note was off by one declaration). The process that spins is
    `z3-4.13.3` (`/nix/store/f9pqwlwac656m4yw1wamy9gjfbgk88z4-z3-4.13.3`, the Z3 that F* 2026.03.24~dev starts
    itself, not the z3 4.16.0 on PATH), state R for the whole stall while `fstar.exe` waits in `read` on
    its pipe. Replayed alone in that Z3 with its persistent level-1 context (`.t09-scratch/sha512-replay.sh`,
    `build/test-tmp/goose/b2/replay1/`): no result in 240 s at its own rlimit 150000000 (F* 300); at rlimit
    2000000 `unknown` in 3 s (94929 quantifier instantiations). Earlier "the declaration alone passes"
    diagnostics were void: `--admit_except` admitted `initial_schedule_prefix_index` itself, and
    `--admit_smt_queries false` was missing.
  - **Why.** The region of line 860 ran under `--split_queries always`. Variant v5 (the wildcard
    contradiction as a lemma of its own, splitting kept) stalled in that lemma's body; variant v4 (only
    `always` -> `no`) verified the module in 356 s (201 queries, none failed). `Spec.SHA256` has the same
    lemma structure under `--fuel 0 --ifuel 1` without splitting and passes. So the split encoding of that
    query (goal `(or label_1 goal)`) is what z3-4.13.3 does not settle; the context size is not the cause.
  - **Fix.** `Spec.SHA512.fst` line 860: `#push-options "--fuel 0 --ifuel 1 --split_queries no"` plus the
    comment (the only file changed for B2; sha256
    `331accb76fd385daa07f5e85621a60b6c256a97cbe7e25da87e891bb81e357bb`, 1191 lines). No statement changed,
    no admit/assume, no gate flag or bound changed; the file is not in `csrc/extracted/MANIFEST.txt`.
  - **Gate.** `scripts/dev/fgate-many.sh Spec.SHA512`: `FG build rc=0 warnings=0`,
    `FG Spec.SHA512 rc=0 secs=373 ok=201 failed=0 [PASS]` (`build/test-tmp/goose/b2/fgate-sha512/`).
    The 7 KAT modules (`build/test-tmp/goose/b2/fgate-kat/`): PASS Spec.SHA512KAT (35 s), Spec.HMACKAT
    (44 s), Spec.HKDFKAT (50 s), Spec.Poly1305KAT (17 s); FAIL Spec.SHA256KAT (Error 19 at (113,21-113,33):
    subtyping `seq UInt8.t` <: `msg:seq UInt8.t{Seq.length msg < Prims.pow2 61}`, unknown, rlimit 300),
    Spec.Ed25519KAT (Error 19 at (184,2-184,75): assertion failed, unknown, rlimit 600000), Spec.ChaCha20KAT
    (Error 19 at (41,36-41,39): subtyping of a 32-element list literal to
    `key:seq UInt8.t{Seq.length key = key_size}`). Outside B2's edit scope (`Spec.SHA512*.fst` only): open.
  - **Complete `./uv verify`** (00:55-02:55 UTC, `build/test-tmp/goose/b2/verify/vm-exec.log`): the wrapper's
    120-minute VM bound ended it ("context deadline exceeded") in module 36 of 56 (Spec.VRF, post-MVP,
    35 min in). 35 modules reported: 29 PASS, 5 FAIL, 1 TIMEOUT; 20 not run (WireFormat, X25519, X3DH, the
    ten `Impl.*`, Keccak x3, MLKEM768). **Spec.SHA512 [PASS] (30/56), Spec.SHA512KAT [PASS] (31/56).**
    Findings outside B2:
    - `[TIMEOUT] Spec.Ed25519` at 3600 s. It passed the gate alone in 266 s on 2026-12-16 (421 queries, 212 s
      of query time). Today in the lane B VM (8192 MB, 2 cores) it also did not finish alone
      (`fgate-many.sh Spec.Ed25519`, the guest ended by `./uv exec`'s 30-minute default while the module
      ran; `build/test-tmp/goose/b2/post-verify/ed25519-alone-cut/`; set `UMBRAVOX_EXEC_TIMEOUT_MIN` for
      longer runs). A scratch copy with `--split_queries no` in all five of its regions reached line 730 of
      3938 in 1200 s with 50 queries totalling 9.4 s (`post-verify/run2/`): the time is F*'s own, not Z3
      search, and not the split option. The shared cache is not the cause either: a seq-exposing KAT run
      writes nothing to `--cache_dir` (0 entries), and Spec.Poly1305 takes 1.9 s with or without that
      directory (`post-verify/run2/cache-poison/`). The one known difference from 2026-12-16 is the VM size
      (the main checkout's guest: 11264 MB, 3 cores). Open.
    - FAIL Spec.MessageFormat (Error 72 at (178,2-178,16): `Identifier not found: be16_roundtrip`, 13 s) and
      FAIL Spec.SHA256.Refinement (Error 19 at (150,66-150,80): subtyping; 7 queries ok, 1 failed, 12 s)
      (`post-verify/run2/fgate-many/`). Neither is in the TODO's F* findings. Open.
  - Not run for B2 (no Haskell, build or tools change): `devbuild.sh`, suites, host Go tests.
- 2026-12-18 22:56 UTC, **B1 UVS-BUILD-01: dist/ reproducibility check and `./uv release secure-mvp`
  consuming dist/ (done, measured).**
  - New `./uv dist reproducible` (`tools/pkg/dist/repro.go`, `guest.go`;
    `tools/cmd/umbravox-vm/cmd_dist.go`): verifies `dist/` against the checkout (as `./uv check dist`),
    then boots the dev VM once and builds the same tree a second time in a FRESH build directory
    (`dist-newstyle/mvp-profile-repro-<token>`: an existing one is refused; 2.5 GB must be free on the
    cache disk), with the same strict step and the same `scripts/dist-package-linux.sh`; the directory
    is removed again whatever the outcome. The host requires the second build's log to show the
    library and both executables built and modules compiled (never "Up to date"), validates the stage
    like a build's, and compares path, size, sha256, version line and toolchain of every package
    with `dist/`. Verdict `REPRODUCIBLE` / `NOT-REPRODUCIBLE` (exit 0 only for REPRODUCIBLE) is written
    to `build/dist-reproducibility/<manifest sha256>.json`, bound to the exact `BUILD-MANIFEST.json`
    digest, with the second build's packages and log kept beside it.
  - **Measured** (lane B dev VM, 2 cores, 8192 MB, alone), final evidence on the final code, tree
    `383286cd` dirty digest `c95a6bdd4a004fb0bfde1cb2b9ea38ae24215e83d48973df5374e357bc273a3d`
    (23:00-23:12 UTC): `./uv build` (0 errors, 0 warnings) →
    `dist/linux-x86_64/umbravox-v0.7.0-linux-x86_64-strict.tar.gz`
    sha256 `feec8077301e14f632fd8202fe45a066e351c3be92ef6dd67617b71c8ffbb54d` (7,313,996 bytes),
    `BUILD-MANIFEST.json` sha256 `b33e1445c67257aa4ae8aaae0a8f66ed0f5ffe4d6c7262e7fa773f0c54e88766`
    (run `0ce818aa0f8efaae2f744310b4ce49cd`);
    `./uv dist reproducible` (rc 0): 413 modules compiled in the fresh directory (0 warnings, no
    "Up to date" line), every smoke check PASS on the extracted second archive, **the same sha256
    `feec8077…`, REPRODUCIBLE**, record `build/dist-reproducibility/b33e1445….json` (second build
    run `f60a30832f252d25c28a6bdbf81a39c5`; its packages and `cabal-build-repro.log` kept beside it);
    `./uv release secure-mvp` (rc 1): `dist/ b33e1445…` consumed, candidate listed, BLOCKED with the
    six open gates. Evidence: `build/test-tmp/goose/b1/final/` (local, not committed).
    Earlier the same day, on the preceding tree: one more run of the check (413 modules, equal
    digest, record `b5c371ed…`) and a first run with the same digest that ended in a host-side
    defect (the kept copy's directory was not created), fixed and covered by `TestKeepSecondBuild`.
    The package digest was `feec8077…` in every first build.
  - `./uv release secure-mvp` (`cmd_release.go`) now consumes `dist/`: it refuses a missing or stale
    `dist/`, a missing or foreign reproducibility record and a NOT-REPRODUCIBLE one; with both it
    prints the candidate (manifest digest, commit, dirty flag, package digests) and the open gates,
    and exits 1 (`BLOCKED`). Measured: rc=1 with `dist/ b5c371ed…` consumed and listed
    (`build/test-tmp/goose/release.log`). It never signs, tags, releases or publishes; `dist/` stays
    `UNSIGNED-DEVELOPMENT-NOT-PRODUCTION`.
  - Limits, stated in every record: the second build runs in the same VM image and dependency store
    as the first; the independent-machine build (UAT-32), the installed AT/UAT runs on the exact
    bytes, the full test/check/verify gates on the exact tree, the independent review and the
    owner's authorization (T08) remain open (owner items).
  - Host Go tests of `tools/pkg/dist`: registry, archive, stage, manifest, finalize/verify, the
    reproducibility record (positive control, fault controls: one run token, missing package,
    REPRODUCIBLE with an unequal target, foreign record), `CleanBuildLog` (cold log accepted; "Up to
    date", missing components, nothing compiled refused), the second-build guest step (clean run;
    existing directory, failing cabal, full cache disk refused; directory always removed), the
    strict step (pass, warning fails, error keeps the status). `go test ./pkg/...` passed.
  - Docs: `doc/BUILD-PATHS.md` (both commands), `doc/RELEASES.md` (candidate gate, reproducibility
    lane status), `AGENTS.md` (quick reference), `scripts/release-reproducibility-check.sh` (points
    at the new command; the independent build stays BLOCKED).
  - Also: `scripts/agent-pipeline/vmwait.sh` anchored its `pgrep -f` pattern to the command name
    (`^goose run …`): unanchored, it matched the wrapper shells that had launched the main
    checkout's S08 run and outlived it, so the wait never returned (that run had crashed at 22:03
    with a provider "Stream decode error"; its two `bash -c` wrappers stayed). `lib.sh:waitfor` has
    the same pattern.
  - Tree state: lane B's tree was dirty (uncommitted) during these runs; the manifests record the
    dirty digest. Nothing was committed (the brief forbids it).

## Next (lane B, in order)

0. 2026-12-22: B13 is done and waits for the lead's review and the first split run; then A6 (moved to
   lane B), then B12.
1. B1–B11 are done (`build/test-tmp/goose/lane-b-done.txt` lists B1-B10; B11 is `4b96b8e8`).
   **B10 is done** (2026-12-19 21:15 UTC, State): the test network consumes `dist/` (verified before any
   VM, installed on every client VM; `at-10` 11 of 11; results in the register, "Installed-package
   runs"). State for the next run: the test-network image (final: virtio console, getty masked,
   timesyncd off, `gnutar`/`gzip`) and the local seed are in this worktree (`build/vm/testnet-image`,
   `build/vm/builder-image`, version `local`); this worktree's `dist/` is stale (the B10 results were
   written after its runs: a scenario run needs `./uv build` first; B11's and B12's commands need no
   `dist/`); the five product findings of B9 (TESTNET.md "Findings") keep their failing checks until
   lane A fixes them (they reproduce on the strict installed package). Two properties of the harness
   that B10 kept (both are source-anchored tests of `tools/pkg/testnet`): a "sends nothing" counter
   goes up before the client starts (`tnCountedClient`, `TestEgressCountersPrecedeTheLaunch`), and a
   control script that must fail is a refusal only when it ran and failed as intended
   (`testnet.RefusedCtl`, `TestExpectCtlFailsFailsClosed`). Open from B8, unchanged: the published seed stays the owner's;
   `Logrotate configuration check` fails at boot in the image (harmless for the roles).
   Where B1-B7 are (2026-12-19 13:00 UTC; `git ls-remote origin
   refs/heads/main` read `74b91fbf`; `git log origin/main..HEAD` and `git status` in the worktree):
   - On `origin/main`, moved there by the lead's driver: B1-B4 with the review fix of B3 — `e0134687` (B1,
     B2), `772c52bd` (B3 and its review fix of 05:40–06:05), `65d0bee8` (B4); the pipeline rule
     `94e99e97` (every review fix is reviewed before a lane stops; an ancestor, hash unchanged); and,
     rebased onto main under new hashes, `1f7f29a4` (B5: `packaging/licenses/`, the Go files under
     `tools/`, the packaging script and its docs, with its two review fixes of 08:46–08:58 and
     09:05–09:25; was `3bb7d77f`) and `6e4a1709` (B6: `doc/recovery/T01-T03-REVIEW-UVRA-STORE-V8.md`,
     the `SESSION-CONTROL.md` correction and this file; was `814ccbee`), with the driver's `74b91fbf`
     (quota-wait infra) on top. The local branch keeps the old hashes until the driver rebases it:
     `git log origin/main..HEAD` still lists `3bb7d77f` and `814ccbee`; lane-b holds nothing that main
     lacks.
   - Committed on `lane-b` by this commit (the pipeline's commit step): the only two entries of
     `git status` before it, B7's `doc/recovery/UX-STUDY.md` (new) and this file (State, Next, lines
     for the shared docs; with the review fixes of 10:34, 10:56 and the one under the lead's direction
     of 11:20, above). Both are documentation. The fourth review (13:00 UTC) found no blocking finding;
     not pushed: the driver pushes the batch only after the full gates pass on it.
   The lead's full `./uv build` regenerates the worktree's `dist/` (stale: registry revision
   `2026-12-19.2`; the smoke has 16 checks now; every package carries `BUILD-INFO.json`, `sbom.cdx.json`,
   `THIRD-PARTY-NOTICES.txt` and `licenses/`; and since the B5 review fixes the package SBOM has 62
   components, not the 60 of the staged packages, with the package URLs of HACL* and mlkem-native and
   mlkem-native under Apache-2.0, so their SBOM digest and provenance record change) and its
   reproducibility record; its `dist/` record then carries the real dirty digest. Open from the B5
   reviews, not blocking (the first review's notes 2, 3, 4; the second's 5): the host does not hash the
   archive's `lib/*` against the SBOM components; `Notices` hardcodes "strict profile";
   sqlite `blessing` is not an SPDX id in `license.id`; the form of the license alternatives in the SBOM
   (owner item 2).
2. For the owner (from B7, `doc/recovery/UX-STUDY.md` section 12): the numbers of the REV-D1 gate (the 90 %
   rule and n — at n = 8 the target admits no failure — and the reading of the 100 % rule: C plus a correct
   comprehension answer, an assisted completion a Major miss); the study itself (who moderates, recruitment
   and compensation, the lab — B3 needs two NATs and a relay, B2 and C2 an isolated LAN, C7 the signed
   invitation of WF-07 — the assistive technology for P4, where the round reports and evidence live, the
   retention period, whether a release-gate round without a screen-reader participant may pass); the review
   of the protocol by the independent UX/accessibility reviewer before the first counted round; the open
   protocol questions (C6 scored or not, and whether its belief — a private key in the card — becomes a
   seventh 100 % item of 5.3; whether A1's request-scope comprehension becomes a 100 % item or stays a
   recorded Major; B2 (b)'s severity, returning sessions for parity, a SUS or SEQ
   target, the hint ladder's timing, a whole or reduced task set for a screen-reader participant — D3
   has the whole set, a reduced one would need 5.3's scope and 5.5 to say how such a participant is
   counted), and the lab's pre-set options (4.4 of the protocol: the advertised endpoints, the lab
   relay). The request scope is not among them: REV-04 binds the first run to ask the scoped consent
   (queue A9), and A1 of the protocol measures that act. The fourth review's non-blocking findings 2-6
   (in `doc/recovery/UX-STUDY.md`: the decline rule of 4.4 attributing a failed step to the participant,
   B3's Internet opt-in against 4.4's route, three N causes missing from 5.1, the 7.5 rows of A2/C6 and
   the missing C8 row, section 11's two present-tense readings) are open for the protocol review; their
   full text is in `build/test-tmp/goose/log-review-1219-125133.txt`. The commit step committed the two
   B7 worktree files on `lane-b` (item 1) and did not push: the driver pushes the batch only after the
   full gates pass on it.
3. For the owner (from B5): the license bundle (`packaging/licenses/`, the package's `licenses/` and
   `THIRD-PARTY-NOTICES.txt`) and the LGPL notice practice of the bundled libraries (`doc/LICENSING.md` 3.8)
   are for the legal review; the nixpkgs-metadata license statements and the HACL* MIT choice are to confirm;
   the new stored formats (`BUILD-INFO.json`, the `provenance` record of `stage.json` and
   `BUILD-MANIFEST.json`, `sbom.cdx.json`, `BUNDLED-LIBRARIES.txt`) are open for T01/T03 review; the Go part
   of `./uv check complexity` cannot fail (owner item 5 of the B5 entry). The signed digest of the manifest
   stays the owner's (the packages are UNSIGNED-DEVELOPMENT-NOT-PRODUCTION).
4. For the owner and the independent reviewers (from B6): the T01/T03 decision on the acceptance notice and
   identity store payload v8 rests on `doc/recovery/T01-T03-REVIEW-UVRA-STORE-V8.md` (19 questions, its
   section 8). The most consequential: question 10 (the migration's trust reading, verified → accepted, rests
   on the verified bit having had one writer; checked in git at four commits), question 11 (Reset keeps every
   accepted row with its capability), question 5 (a row for the user's own identity is not refused), question 7
   (the `Invitation` label of the capability's derivation; the `scCapability` comment), question 14 (an old
   binary reads a v8 store as "malformed payload", not "unsupported") and questions 16–19 (one capability for
   three domains; no relationship-level rotation). The branches no suite tests are in its section 7.4. For the
   lead / lane A: CONTACT-CARD.md sections 4 and 6 still call a pending row an "unverified contact"; the
   relationship events log `session_id` and `saved` as `[redacted]` (observation 6); the S08 settings keys and
   the card reach label stay open T01/T03 items (record section 10).
5. For the owner / the lead (from B4): the PIE exception is documented with its evidence (`doc/RELEASES.md`
   "Package hardening"); the decision whether to take GHC's dynamic way (the library compiled twice, about 30 more
   bundled Haskell `.so`, ISA scan and licence list to extend), a toolchain with PIC static libraries, or keep the
   exception at the release review (REV-D4) is theirs. The compiled launcher (B3 residual) stays an owner question.
6. For the survey / the lead (outside B2's edit scope), from the complete `./uv verify` of 2026-12-19:
   Spec.Ed25519 (TIMEOUT in the gate in the lane B VM, F*-side time), the red modules Spec.SHA256KAT,
   Spec.Ed25519KAT, Spec.ChaCha20KAT, Spec.MessageFormat, Spec.SHA256.Refinement; Spec.VRF (never finished);
   and the complete `./uv verify`, which cannot finish inside the wrapper's 120-minute VM bound with a cold
   cache (Impl.AES256GCM.GCM alone is about an hour cold).
7. MVP-09 test network, stage 1 (B8) is done (State entry of 13:07–14:25 UTC): seed `local`, image built,
   `net-smoke` 17 of 17. Still open from it: `Logrotate configuration check` fails at boot in the image
   (harmless for the roles); the terminal (fixed-size render without a resize event) was exercised by B9 (the client
   renders at the size set on its tty); the published seed stays the owner's (the local seed is never
   published from here). The installed-package runs consume `dist/` in B10.

## Lines for the shared docs (to fold in)

- B13, HANDOFF.md section 2: "2026-12-22, lane B — the full gates can run split over two VMs on a frozen
  commit (`bash scripts/agent-pipeline/gates-split.sh <commit>`); `./uv check --group 1|2`."
- B13, CHANGELOG.txt (UNRELEASED): "infra: `./uv check sbom` fails on a missing or stale SBOM; `./uv sbom`
  fails on an unreadable input; the full gates generate it first."
- B13, CHANGELOG.txt (UNRELEASED): "infra: one gate table for `./uv check`, with two groups;
  `gates-split.sh` runs the full gates of one commit on two VMs, fail closed."
- B13, TODO.txt: "[x] split and frozen full gates (lane B B13); [ ] first split run on a real batch,
  measured times."
- B11, HANDOFF.md section 2: "2026-12-22, lane B — every `./uv` command that builds Haskell for build,
  test, check (complexity, generated-drift) or verify fails on a GHC warning
  (`tools/pkg/buildgate/step.sh`), also on a second run; fault control `./uv check warning-gate`."
- B11, HANDOFF.md section 3: remove "Next" item 4 (the warning gate for the builds of `./uv test`,
  `./uv check` and `./uv verify`).
- B11, CHANGELOG.txt (UNRELEASED): "infra: the zero-warning rule is enforced by one gated build step in
  build, test, check and verify (before: only `./uv build` and the dist builds); warned modules are
  dropped from the build cache; new gate `./uv check warning-gate`; `devbuild.sh` fails on warnings."
- B11, TODO.txt: "[x] warning gate for the builds of `./uv test/check/verify`, with a fault control
  (lane B B11); [ ] `./uv coverage` and `./uv fuzz` compile outside the gate."
- B11, MVP-IMPLEMENTATION-STATUS.md: "Zero GHC warnings is a gate of build, test, check and verify, with
  a fault control in the VM."

- HANDOFF.md section 2 (State): "2026-12-19, lane B — the installed-package runs consume `dist/` (B10):
  `./uv vm testnet <scenario>` verifies `dist/` as `./uv check dist` does before any VM starts (a
  missing, stale or tampered `dist/` refuses the run; no fallback to `build/runtime`) and every client VM
  installs the `dist/` package of its target with the documented command (`linux-x86_64`, strict). New
  scenario `at-10` (the installed-package AT-10 probe): 11 of 11 steps, rc 0. On the final tree:
  `net-smoke` 21 of 21, `manual` 58 of 59, `lan` 20 of 23, `dht` 70 of 71, `nat` 69 of 70, `journeys`
  80 of 83 — the same product findings as B9 (A7/A10, the mDNS eviction), never a pass (the register,
  'Installed-package runs'). Harness fixes found by the runs: `/work` is a tmpfs (0700; the audit walks
  every mount), the strict Identity menu has two items fewer (`IdentityMenu` by profile), the headless
  node's output is block-buffered (the listener is read from /proc/net/tcp). Image: `gnutar`, `gzip`
  added (the main checkout's image needs a rebuild)."
- HANDOFF.md section 3 (item 2, MVP-09 test network): "the installed-package runs consume `dist/`
  (B10, done); what remains: the other registry targets have no package in `dist/`; UAT-15 and UAT-18
  have no scenario (lane A's features); no scenario on the runtime image of `./uv run`; the register
  rows wait for lane A's A7/A10 and the mDNS eviction fix."
- CHANGELOG.txt (UNRELEASED): "test network: every scenario installs the `dist/` package of its target
  from the package disk (digest against SHA256SUMS, `tar -xzf`, the launcher's `--version`) and refuses
  a missing, stale or tampered `dist/` before any VM starts; new scenario `at-10` (the installed-package
  AT-10 probe: tooling refusals, the strict headless node as nobody with core files forbidden and the
  process not dumpable, a disk-write audit of every filesystem of the VM, the launcher's `LD_*`
  hygiene); the Identity menu is addressed by label in the client's profile; the test image ships
  `gnutar` and `gzip`."
- TODO.txt (M45.2): "[x] the installed-package runs consume `dist/` (2026-12-19, lane B B10); [ ] lane
  A: A7/A10 (the card on screen, the `[mDNS]` tag), the mDNS eviction by time (they reproduce on the
  strict installed package); [ ] the other registry targets have no package in `dist/`; [ ] UAT-15 and
  UAT-18 have no scenario; [ ] rebuild the main checkout's test-network image (`gnutar`, `gzip`)."
- MVP-IMPLEMENTATION-STATUS.md ("Implemented in this candidate"): "`./uv vm testnet {net-smoke, at-10,
  manual, lan, dht, nat, journeys}` run in VMs on the installed `dist/` package of every client (strict
  profile; results in MVP-09-ACCEPTANCE-REGISTER.md, 'Installed-package runs'; `at-10` passes on the
  development package, UNSIGNED-DEVELOPMENT-NOT-PRODUCTION; the terminal scenarios keep five failing
  product checks, so no gate passes on them)."
- HANDOFF.md section 2 (State): "2026-12-19, lane B — MVP-09 test-network scenarios run in VMs on built
  clients (development profile of `build/runtime`, not the installed package, which is B10): `manual` 56
  of 57, `dht` 67 of 68, `nat` 66 of 67, `lan` 18 of 21, `journeys` (new: AT-16 first-launch egress counted
  from the client's first byte, LAN, DHT opt-in/opt-out remembered, services down) 77 of 80; every
  functional step passes, the failing checks are product behaviour for lane A: the contact card is
  unreadable on the rendered screen (A7/A10), the Browse
  list's `[mDNS]` tag is cut by the 80-column overlay (A10), a silent mDNS peer is not evicted after the
  30 s eviction time (`MDNS.hs` prunes only on another peer's announcement; `lan`), a typed character in a
  prompt redraws the whole screen, and a card-only accepted contact behind NAT has no relay fallback in
  Fast mode (with A6). The register rows say 'waits for A<n>', never pass. Harness: the client's terminal is
  a virtio console (`/dev/hvc0`), dialled before boot; image: getty masked, timesyncd off."
- HANDOFF.md section 3 (item 2, MVP-09 test network): the terminal-driven scenarios are run on built
  clients (B9); what remains of the item: "the installed-package runs consume `dist/` (B10); the register
  rows wait for lane A's A7/A10 and the mDNS eviction fix."
- CHANGELOG.txt (UNRELEASED): "test network: scenarios `manual`, `lan`, `dht`, `nat` and the new
  `journeys` (AT-16) run in VMs on built clients; the client's terminal is a virtio console dialled before
  boot (`/dev/hvc0`, about 1 MB in 10 s against the UART's 9.5 KB/s); the terminal size is set inside the
  client's session; the harness settles after Esc, typed values and redraws, keeps each client's raw
  stream (256 MB cap), arrival timing, last screen and exit status, and counts first-launch packets per
  port (the counters go up before the client starts, so the count is its whole first launch); a control
  script that must fail is a refusal only when it ran and failed as intended (a script that did not run
  fails the step); every check is a recorded step, passed or failed; the test image masks
  `serial-getty@hvc0` and disables timesyncd."
- TODO.txt (M45.2): "[x] test-network scenarios on built clients (2026-12-19, lane B B9); [ ] lane A: the
  contact card readable on screen (A7/A10), the `[mDNS]` tag cut (A10), mDNS eviction by time
  (`MDNS.hs`: call `prunePeers` on a timer or in `getDiscoveredPeers`; `lan` step 'a1 drops a2 after the
  eviction time'), the per-keystroke redraw, the card-only relay fallback behind NAT (A6); [ ] the
  installed-package runs consume `dist/` (B10)."
- MVP-IMPLEMENTATION-STATUS.md ("Implemented in this candidate"): "`./uv vm testnet {manual,lan,dht,nat,
  journeys}` run in VMs on built clients (results in MVP-09-ACCEPTANCE-REGISTER.md, "Test-network
  scenarios"; no gate passes on them: built clients, and five product checks fail)."
- HANDOFF.md section 2 (State): "2026-12-19, lane B — MVP-09 test network, stage 1 done in the lane B worktree:
  `./uv vm build-seed` (the published seed seed-2026.12.05 built its successor from this tree in the builder VM,
  restricted network; recorded local, never published), `./uv vm build-testnet-image` (1.4 GB apparent, 824 MB
  on disk), `./uv vm testnet net-smoke` 17 of 17 steps in 75 s on the final tree. Two findings fixed: the NAT
  routers' nftables filter named its chain `fwd`, a keyword of nft's grammar (syntax error, no filter, no NAT
  LAN reached the WAN; now `wan-nat` and `lan-filter`, with a test), and a git worktree's `.git` pointer file is
  removed from the builder's export, where nix would fail to open the flake as a Git tree (it reads a path flake;
  a real `.git` directory is kept). Also: the client role's exit status, the harness's cleanup after a run. The
  terminal-driven scenarios (`manual`, `lan`, `dht`, `nat`, `journeys`) are not run (lane B's B9)."
- HANDOFF.md section 3 (item 2, MVP-09 test network): the first three steps are done (`./uv vm build-seed`,
  `./uv vm build-testnet-image`, `./uv vm testnet net-smoke` passing); what remains of the item: "then the
  terminal-driven scenarios `manual` (AT-06), `lan` (AT-05), `dht` (AT-13, DNS TXT bootstrap), `nat` (AT-07),
  `journeys` (AT-16), and the register rows. The seed publication stays the owner's."
- CHANGELOG.txt (UNRELEASED): "test network: `./uv vm testnet net-smoke` passes in VMs (17 of 17 steps: LAN
  reachability, both NATs to the WAN, isolation of the private addresses across NATs, the DNS TXT record on the
  public LAN and through a NAT, REFUSED for a foreign name, NXDOMAIN in the zone, the client resolver). The NAT
  routers' nftables chains are named `wan-nat` and `lan-filter` (`fwd` was a keyword of nft's grammar: the
  filter never loaded). The builder's source export drops a git worktree's `.git` pointer file (nix reads a path
  flake). The client role's exit status no longer depends on an optional log copy; the harness deletes its
  overlays, disks and sockets after a run and keeps each VM's role script in its output directory."
- TODO.txt (M45.2): after the `[~]` line "…nothing has run in a VM yet" replace that clause with: "seed built
  locally, image built and `net-smoke` 17 of 17 in the lane B worktree (2026-12-19); the terminal-driven
  scenarios are not run yet (lane B's B9)".
- MVP-IMPLEMENTATION-STATUS.md ("Implemented in this candidate"): "`./uv vm testnet net-smoke` passes on VMs
  (17 of 17 steps, 75 s): ping within a LAN, both NAT LANs to the WAN through their routers, no route to a
  private address across NATs, the DHT TXT record resolved on the public LAN and through a NAT, a foreign name
  REFUSED, an unknown name NXDOMAIN, the client resolver is the test DNS server (2026-12-19; built clients of
  build/runtime, not the installed package)."
- HANDOFF.md section 2 (State): "2026-12-19, lane B — usability study protocol and materials of owner decision
  REV-D1 (review queue A12): `doc/recovery/UX-STUDY.md`. Moderated, think-aloud sessions with first-time users
  in four profiles (first-time terminal users, proficient P2P users, privacy-sensitive users,
  keyboard/low-vision/screen-reader users), mouse-first and keyboard-only, synthetic identities only. Tasks:
  the core chain (create an identity, add a contact from a card, accept a request, chat), six safety
  distinctions (request vs verified, relay-only, live-only limits, block, lock, identity change), diagnostic
  tasks (share a card, resize, no route, quit, reset, notes, a bootstrap invitation, an alias) and the
  variants (monochrome, large print, screen reader). A build qualification makes a round passable only on a
  build that has the contract items its tasks need; the review's two numbers are made operational (90 % core
  completion per task and for the chain without an endpoint typed; 100 % on the six safety items) for the
  owner to confirm. Materials M1-M15: screener, information sheet, consent form, facilitator and partner
  scripts, observation sheet, questionnaires, control map, build and lab checklists, findings log, round
  report, synthetic identity roster. The protocol is written against the target UX contract as the
  candidate behaves once queue items A5-A10 are in the build; every task names the queue items it depends
  on, no round runs before they are in the build, and a task whose feature is missing is a blocking study
  finding, never a skipped task. The stations start with the lab's configuration file (advertised
  endpoints, the lab relay): the name, the passphrase and the request scope are the participant's own
  acts in the candidate's first run (REV-04; queue A9). Documentation only: no study was run, nothing
  was measured; the study and its results are the owner's."
- HANDOFF.md section 3: owner items to add — confirm the numbers of the REV-D1 gate (90 %, n, the reading of
  the 100 %); appoint the moderator; recruitment and compensation; the lab (B3 needs two NATs and a relay;
  every station starts with the lab's pre-set configuration file, protocol 4.4);
  the assistive technology; the retention period; the review of the protocol by the independent
  UX/accessibility reviewer. "The usability study of the locked screen" (A3's owner items) is task B5 of the
  protocol.
- REVIEW-2026-12-18-v0.7.0.md (queue A12): "[x] done by lane B 2026-12-19: doc/recovery/UX-STUDY.md."
  (lane B does not edit the queue.)
- CHANGELOG.txt (UNRELEASED): "UX study protocol (`doc/recovery/UX-STUDY.md`): the protocol and materials of
  the REV-D1 usability gate — profiles, both input modes, tasks, measures, consent, synthetic identities;
  the study itself is the owner's and has not been run."
- TODO.txt: "[x] A12 (B7) UX study protocol written 2026-12-19 (lane B). [ ] Owner confirms the numbers.
  [ ] UX/accessibility review of the protocol. [ ] Pilot. [ ] Formative rounds (≥ 8 first-time users each,
  both modes) until no critical blocker remains. [ ] Release-gate round on the exact candidate (UAT-27,
  UAT-29, the locked screen of UAT-23)."
- MVP-IMPLEMENTATION-STATUS.md: "Prepared, not run: the usability study protocol of REV-D1
  (`doc/recovery/UX-STUDY.md`); UAT-27 and UAT-29 stay OPEN."
- Threat model, QUICKSTART.md: nothing (no security-relevant change, no user-visible change).
- HANDOFF.md section 2 (State): "2026-12-19, lane B — T01/T03 review record for the acceptance notice (UVRA) and
  identity store payload v8 (review queue A11): `doc/recovery/T01-T03-REVIEW-UVRA-STORE-V8.md`, prepared for the
  independent reviewers and the owner's T01/T03 decisions; it decides nothing. It gives the exact bytes of both
  values, the capability's direction convention (one stored, the peer's to us; one derived, ours to the peer) and
  its three domains, the runtime call graph (producers, consumer, every refusal with its log reason, what
  authenticates the pinned fingerprint on each side), the properties argument (substitution, reflection,
  cross-contact and in-session replay, downgrade, mixed epochs, freshness, deniability), reconciliation after an
  interruption, versioning, the store operations, guards and authorization points, the migration v1–v8 with the
  evidence that the verified bit had one writer, the standards mapping, threat rows A47/A59/A60 with their tests,
  what no test covers today, 19 numbered questions and six observations, and a register of the other open T01/T03
  values. `SESSION-CONTROL.md` now lists the acceptance notice and states the rule as 'accepted contact' (it said
  'verified'). Documentation only: no source file, no wire or stored value changed."
- HANDOFF.md section 3, item (e): the UVRA payload and store v8 part is done (A11, the record above); what stays
  open in that item: the S08 settings keys and the card reach label `UmbraVOX-card-reach-v1` (each registered in
  section 10 of the record and documented where it is built: `App/Switches.hs`; `Network/CardReach.hs` and
  CONTACT-CARD.md section 3). Owner items to add: the independent protocol review of the record and the T01/T03
  decision on both values before any freeze (19 questions); tests for the branches its section 7.4 lists (a
  malformed or refused notice on the network, a blocked sender, the idempotence and replacement branches, a
  dropped first notice).
- REVIEW-2026-12-18-v0.7.0.md (queue A11): "[x] done by lane B 2026-12-19:
  doc/recovery/T01-T03-REVIEW-UVRA-STORE-V8.md." (lane B does not edit the queue.)
- CHANGELOG.txt (UNRELEASED): "Review record for the acceptance notice (UVRA) and identity store payload version 8
  for the independent reviewers (doc/recovery/T01-T03-REVIEW-UVRA-STORE-V8.md): bytes, runtime call graph,
  refusals, migration and version plan, standards mapping, threat rows, tests and the open questions.
  SESSION-CONTROL.md lists the acceptance notice and states the rule as 'accepted contact'. Documentation only; no
  wire or stored value changed."
- TODO.txt (UVS-02, UVS-04; review queue A11): "[x] A11: T01/T03 review record for the UVRA payload and store v8
  (2026-12-19, lane B). [ ] Owner: independent protocol review of the record and the T01/T03 decision on both
  values (19 questions; before any value is frozen); tests for the branches its section 7.4 lists."
- MVP-IMPLEMENTATION-STATUS.md ("Implemented in this candidate"): "Review record for the acceptance notice and
  identity store payload v8 (doc/recovery/T01-T03-REVIEW-UVRA-STORE-V8.md: exact bytes, runtime call graph,
  standards mapping, migration plan, threat rows, tests, questions). T01/T03 review of both values and the
  independent review remain open."
- MVP-00-THREAT-MODEL.md (rows A59, A60): point the status at the record; A60 gains as explicit open items the
  branches of the record's section 7.4 that no test covers.
- QUICKSTART.md: nothing (no user-visible change).

- HANDOFF.md section 2 (State): "2026-12-19, lane B — package provenance (review R08/R12): every Linux package
  carries `share/doc/umbravox/BUILD-INFO.json` (status, version, target, profile, source commit, tree, dirty
  flag and digest, commit time, target registry, toolchain, and the SHA-256 of the SBOM, the notices and every
  license text), `sbom.cdx.json` (CycloneDX 1.5; Haskell closure, C components, bundled libraries), and
  `THIRD-PARTY-NOTICES.txt` with 19 license texts under `licenses/`. Written in the guest by the packaging
  step (`umbravox-vm provenance generate`), read back from the extracted package with the host's code after
  three refusal controls (another commit, a missing text, an altered SBOM; 16 smoke checks), read from the
  archive by tools/pkg/dist, which refuses a package naming another source, target, profile, version or
  registry or with a digest that does not match its bytes; the record (SBOM digest, notices digest, number
  of texts) is in stage.json and BUILD-MANIFEST.json and compared by the reproducibility check; a pre-change
  package is refused by name. Two packaging runs of one tree: byte-identical archives. The C components of
  the SBOM are the extracted C, its two adapters and krmllib by file hash, the CryptoGen stubs, HACL* and
  mlkem-native one each, with the package URL of the commit the tree holds (the second review fix of
  2026-12-19 restored them; mlkem-native is recorded under Apache-2.0, the option UmbraVOX uses); a linked
  registry row of an origin without a component rule is an error, never a
  silent omission (review fix of 2026-12-19). Packages stay UNSIGNED-DEVELOPMENT-NOT-PRODUCTION."
- HANDOFF.md section 3: under "Release packaging": R08/R12 done (B5); keep the owner's signature over
  `BUILD-MANIFEST.json`; add the owner questions "legal review of the license bundle and the LGPL notice
  practice (doc/LICENSING.md 3.8)", "T01/T03 review of BUILD-INFO.json and the provenance record before a wire
  freeze" and "the Go part of `./uv check complexity` cannot fail".
- CHANGELOG.txt (UNRELEASED): "Package provenance (review R08/R12): each Linux package ships BUILD-INFO.json,
  a CycloneDX 1.5 SBOM (sbom.cdx.json), THIRD-PARTY-NOTICES.txt and the third-party license texts, bound to
  the build's source commit, dirty flag, profile, target and registry and to the bytes beside them. The dist
  smoke writes and reads them back with refusal controls; the host reads the same members from the archive
  and refuses an inconsistent or foreign package; stage.json and BUILD-MANIFEST.json carry the provenance
  record. A linked row of csrc/PROVENANCE.tsv whose origin has no component rule stops the SBOM (never a
  silent omission); the extracted C's adapters are components again, and the vendored libraries keep their
  package URL (second review fix). The packages stay
  UNSIGNED-DEVELOPMENT-NOT-PRODUCTION."
- TODO.txt (R08, R12): "[x] R08/R12: SBOM, notices, license texts and a package-bound build record in each
  package, checked in the smoke and by the host (2026-12-19, lane B). [ ] Owner: sign dist/BUILD-MANIFEST.json
  at a release; legal review of the license bundle and the LGPL notice practice; T01/T03 review of the new
  stored formats."
- MVP-IMPLEMENTATION-STATUS.md ("Implemented in this candidate"): "Each Linux package carries its provenance
  (BUILD-INFO.json binding it to the source commit, dirty flag, profile, target and registry; a deterministic
  CycloneDX 1.5 SBOM; third-party notices and license texts), checked in the dist smoke (16 checks) and by
  the host's archive validation, and recorded in stage.json and BUILD-MANIFEST.json."

- HANDOFF.md section 2 (State): "2026-12-19, lane B — package hardening (REV-D4, review R11): both package
  executables are full RELRO (BIND_NOW; linked in `UmbraVox.cabal` with `-z relro -z now`) with a
  non-executable stack; measured three ways (guest readelf before archiving, guest readelf on the extracted
  package, host read of the archive's ELF by tools/pkg/dist) with gcc-built controls, recorded in the package's
  HARDENING.txt, stage.json and BUILD-MANIFEST.json, and refused when absent or contradicted (`./uv check dist`,
  `./uv release secure-mvp`, the reproducibility comparison); the pre-change package is refused. PIE is not
  linkable with the pinned GHC 9.14.1 for the statically linked executables (its static libraries are
  position-dependent; ld.gold and ld.bfd refuse them): the documented exception with its evidence in
  doc/RELEASES.md 'Package hardening'; GHC's dynamic way is the route (owner/lead decision). 14 smoke checks."
- HANDOFF.md section 3: under "Release packaging" (B4 done): remove R11 from the open items; keep R08/R12 (B5);
  add the owner question "PIE: GHC's dynamic way (cost recorded in doc/RELEASES.md), a toolchain with PIC static
  libraries, or keep the documented exception at the release review (REV-D4)".
- CHANGELOG.txt (UNRELEASED): "Package hardening (REV-D4, review R11): the Linux package's two executables are
  linked with full RELRO (`-z relro -z now`, BIND_NOW) and have a non-executable stack. The dist smoke reads the
  state with readelf on gcc-built controls and on both executables, records it in the package's HARDENING.txt and
  in stage.json, and measures the extracted package again; the host reads it from the archive's ELF (program
  headers and PT_DYNAMIC) and refuses a package, a stage record or a manifest that lacks or contradicts it. PIE
  is not linked: a documented exception with its evidence (doc/RELEASES.md, 'Package hardening')."
- TODO.txt (REV-D4, R11): "[x] R11: full RELRO and non-executable stack of both package executables, measured
  three ways and refused when absent (2026-12-19, lane B). [ ] Owner: PIE — GHC's dynamic way (cost recorded in
  doc/RELEASES.md 'Package hardening'), a toolchain with PIC static libraries, or keep the documented exception
  at the release review."
- MVP-IMPLEMENTATION-STATUS.md ("Implemented in this candidate"): "The Linux package's executables are full RELRO
  (BIND_NOW) with a non-executable stack, measured in the dist smoke (gcc-built controls), recorded in
  HARDENING.txt, stage.json and BUILD-MANIFEST.json, and verified by the host from the archive's ELF; a package
  without them is refused. PIE: documented exception (the pinned GHC's static libraries are not
  position-independent)."
- MVP-00-THREAT-MODEL.md (row, hardening of the shipped executables, R11): "GOT/PLT overwrite and an executable
  stack in a shipped executable | full RELRO (BIND_NOW) and a non-executable stack linked in UmbraVox.cabal;
  measured in the dist smoke on gcc-built controls and both executables, read by the host from the archive's ELF,
  refused otherwise; recorded in HARDENING.txt, stage.json, BUILD-MANIFEST.json | dist smoke and host archive
  check, every build | Mitigated: GOT overwrite (full RELRO), stack execution (NX). Open: PIE/ASLR of the two
  executables — not linkable with the pinned GHC (static libraries not position-independent); documented
  exception reviewed with the release (owner decision REV-D4); the launcher's own interpreter start (compiled
  launcher: owner decision)."
- QUICKSTART.md (install): "The two executables are built with full RELRO and a non-executable stack; they are not
  position-independent (PIE), a documented exception — see HARDENING.txt in the package (owner decision REV-D4)."
- HANDOFF.md section 2 (State): "2026-12-19, lane B — package launchers (REV-D4, review R09/R10): the launchers
  find the package through their real location (symbolic links followed, a linked bin directory included) and
  remove every LD_* variable before the bundled loader starts; the dist smoke tests links, a moved package, paths
  with spaces and the environment, with a control showing the loader honours LD_* without the launcher.
  Residual: a #!/bin/sh launcher cannot control its interpreter's own start (LD_TRACE_LOADED_OBJECTS stops
  every script); a compiled launcher is an owner decision. Review fix of 2026-12-19: the dist smoke's
  "libraries resolve inside the package" check failed open for a `=> not found` line after it was made safe
  for paths with spaces; it is fail-closed again and a control on synthetic listings proves it (11 smoke
  checks)."
- HANDOFF.md section 3: under "Release packaging" (B3 done): remove R09/R10 from the open items; keep R11 (B4)
  and R08/R12 (B5); add the compiled-launcher residual as an owner question.
- CHANGELOG.txt (UNRELEASED): "Package launchers (REV-D4, review R09/R10): they resolve their real location
  through symbolic links (also a linked bin directory) and remove every LD_* variable (LD_PRELOAD,
  LD_LIBRARY_PATH, LD_AUDIT, LD_DEBUG, ...) before starting the bundled loader; the rest of the environment is
  passed on. The dist smoke checks links, a moved package, a path with spaces and the loader environment, with
  a control, and fails closed on a library the bundled loader cannot find; the archive check requires executable
  #!/bin/sh launchers; INSTALL.txt describes it, the interpreter residual included."
- TODO.txt (REV-D4): "[x] R09/R10 launcher: symlink resolution and LD_* clearing, dist smoke checks with a
  control (2026-12-19, lane B). [ ] Owner: a compiled (static) launcher to close the interpreter's own start
  (LD_TRACE_LOADED_OBJECTS stops every #!/bin/sh script; LD_DEBUG/LD_SHOW_AUXV print for the interpreter)."
- MVP-IMPLEMENTATION-STATUS.md ("Implemented in this candidate"): "Package launchers resolve symbolic links
  and clear every LD_* variable before the bundled loader starts (REV-D4); smoke-tested in the dist build:
  absolute, relative and chained links, a linked bin directory, a moved package under a path with spaces, and
  LD_PRELOAD/LD_LIBRARY_PATH/LD_AUDIT/LD_DEBUG have no effect (control without the launcher)."
- MVP-00-THREAT-MODEL.md (row, S2 family): "Loader environment (R10): LD_PRELOAD, LD_LIBRARY_PATH, LD_AUDIT or
  another LD_* variable in the user's environment reaching the bundled loader before UmbraVOX starts | the
  launcher removes every LD_* variable before exec; the dist smoke proves the bundled loader receives none
  (control without the launcher) | dist smoke (launcher checks, every build) | Mitigated for the bundled loader
  and the program; residual: the launcher's own interpreter is started by the system's loader with the user's
  environment (a compiled launcher would close it; owner decision); control of the user's environment remains
  a compromise of that account."
- QUICKSTART.md (install): "You may symlink bin/umbravox (or bin/umbravox-headless) into a directory on your
  PATH and move the extracted package; the launchers follow links and ignore LD_PRELOAD and other LD_* variables."

- HANDOFF.md section 2 (State): "2026-12-19, lane B — F* SHA512 stall found and repaired: with `--log_queries`
  the query Z3 never answered was the wildcard case of `initial_schedule_prefix_index` under
  `--split_queries always`; the region runs with `--split_queries no` (no statement or assumption changed).
  Gate: PASS alone (373 s, 201 queries) and in the complete run; Spec.SHA512KAT PASS. Complete `./uv verify`
  (first with the KAT modules in the gate): cut by the 120-minute VM bound at module 36 of 56 — 29 PASS,
  5 FAIL (SHA256KAT, Ed25519KAT, ChaCha20KAT, MessageFormat: `be16_roundtrip` not found, SHA256.Refinement),
  1 TIMEOUT (Spec.Ed25519, which passed alone in 266 s on 2026-12-16; F*-side time in the lane B VM), 20 not
  run. Open: see lane B's Next."
- HANDOFF.md section 3: remove items 0-1 (the Spec.SHA512 TIMEOUT and its diagnostic) from "Immediately
  next"; add the Spec.Ed25519 gate TIMEOUT, Spec.MessageFormat, Spec.SHA256.Refinement, Spec.VRF and "the
  complete `./uv verify` cannot finish inside its 120-minute VM bound" to the F* gate findings.
- TODO.txt ("F* gate findings"): "[x] Spec.SHA512 TIMEOUT: cause found with `--log_queries` (the wildcard case
  of `initial_schedule_prefix_index` under `--split_queries always`; the note 'query 1 of
  schedule_low_words_spec' was off by one declaration); fixed 2026-12-19 by `--split_queries no` in that
  region; gate PASS 373 s, 201 queries. [ ] Spec.Ed25519 TIMEOUT at 3600 s in the gate (2026-12-19, lane B
  VM; 266 s alone on 2026-12-16; F*-side time, not Z3 search, not `--split_queries`). [ ] Spec.MessageFormat
  (Error 72, `be16_roundtrip` not found), Spec.SHA256.Refinement (Error 19 at line 150). [ ] Spec.VRF never
  finished. [ ] complete `./uv verify` within its VM bound. The KATs SHA256/Ed25519/ChaCha20 stay open."
- CHANGELOG.txt (UNRELEASED): "F*: Spec.SHA512 verifies in the gate again (the 3600 s stall was the wildcard
  case of `initial_schedule_prefix_index` under `--split_queries always`; that region runs without query
  splitting; no statement or assumption changed)."
- MVP-IMPLEMENTATION-STATUS.md ("Implemented in this candidate"): "Spec.SHA512 passes the F* gate alone (373 s,
  201 queries, none failed) and in the complete `./uv verify` run. The complete run is not green and did not
  finish inside its 120-minute VM bound: 29 PASS, 5 FAIL, 1 TIMEOUT of 35 reported modules (2026-12-19)."
- HANDOFF.md section 2 (State): "2026-12-18, lane B — UVS-BUILD-01 (c) done: `./uv dist
  reproducible` builds the same tree a second time in a fresh build directory in the dev VM and
  compares every `dist/` package digest (record bound to the manifest digest); measured REPRODUCIBLE
  for `umbravox-v0.7.0-linux-x86_64-strict.tar.gz` sha256 `feec8077…` (413 modules compiled again).
  `./uv release secure-mvp` consumes `dist/` and its record and refuses without them; it stays
  BLOCKED (exit 1) with the open gates listed: independent-machine build, installed AT/UAT on the
  exact bytes, full gates on the exact tree, independent review, owner authorization (T08)."
- HANDOFF.md section 3: remove "(c) UVS-BUILD-01 reproducibility check of `dist/` (two builds, equal
  digests) and `./uv release secure-mvp` consuming `dist/`" from "Immediately next"; under "Release
  packaging" note that `./uv release secure-mvp` now consumes `dist/` and is BLOCKED by its open gates.
- CHANGELOG.txt (UNRELEASED): "`./uv dist reproducible`: reproducibility check of `dist/` (second,
  clean build in a fresh directory, digest comparison, record per manifest digest);
  `./uv release secure-mvp` consumes `dist/` and the record (fail-closed, BLOCKED while the
  independent build, installed runs, full gates, review and owner authorization are open);
  `vmwait.sh` waits on the real `goose run` process only."
- TODO.txt (UVS-BUILD-01): "[x] reproducibility check of dist/ (dev VM, measured REPRODUCIBLE
  2026-12-18); [x] `./uv release secure-mvp` consumes dist/; [ ] independent-machine build (UAT-32,
  owner/reviewer); [ ] installed AT/UAT on the exact dist/ bytes."
- MVP-IMPLEMENTATION-STATUS.md ("Implemented in this candidate"): `./uv dist reproducible`,
  `./uv release secure-mvp` consuming `dist/`.

### 2026-12-22 — A6 part 1: relay quota for clients behind one address (WF-05), uncommitted

Run on 16eb2780 plus this change (8192 MB, 2 cores): the new `live-relay` test on the unchanged relay
failed as expected (2 clients behind one address: 32 parked, 0 joins; 3 clients: the third parks 0);
with the change devbuild, suites `live-relay relay-runtime relay-announce reach-mode card-reach
identity-warning mvp-scope check-shards` (all rc=0, no warning) and `./uv check complexity` pass.
Full gates not run. Next: lead review, then A6 P2 (link codec and standard), P3, P4 (store note first),
P5.

Lines for the shared docs (lane A):
- CHANGELOG: "Live relay: a second, surplus pool (512, 224 per address) for parked and joined
  connections lets many clients behind one address use one relay (WF-05); an IPv6 address counts by
  its /64; the relay keeps its limits within the process's descriptors; a refused park is retried after
  2 s doubling to 60 s, jittered."
- TODO (A6): "[x] WF-05 relay quota; [ ] signed bootstrap invitations and modal; [ ] a listener out of
  descriptors can stop accepting (`Network/Transport.hs` `forkAccept`; read, not reproduced); [ ] after
  the MVP: one relay connection per user."
- Threat model (relay quota row): "Finding: 32 connections per address let two clients behind one NAT
  exhaust a relay's quota. Vulnerability: denial of relay service to every user behind that address.
  Fix: surplus pool for parked or joined connections; base pool 1024/32 unchanged, so filling it still
  takes 32 addresses. Verified: `live-relay`. Residual: a host at the same address can use up that
  address's places or keep its handshake places busy (10 s each)."
- MVP-IMPLEMENTATION-STATUS: "WF-05 relay quota fixed (`live-relay`, `relay-runtime`)."

### 2026-12-22 — listener fix and A6 part 2 (link codec), uncommitted

Devbuild 0 errors, 0 warnings; 20 suites rc=0 (`p2-suites-vmexec.log`); `./uv check complexity` passed.
Full gates not run.

Lines for the shared docs (lane A):
- CHANGELOG: "A passing accept failure (no descriptors, aborted connection) no longer stops the chat
  listener, relay, DHT node or API server; closing a listener ends its accept at once."
- CHANGELOG: "UmbraVOX links have one written standard (doc/URI-FORMAT.md) and one strict base64url codec;
  cards and invitations keep their hex form until the card moves to it."
- TODO (A6): "[x] a listener out of descriptors no longer stops accepting; [x] link standard and codec;
  [ ] a refused inbound connection is closed inside the accept loop (gracefulClose, up to 5 s each);
  [ ] card and invite links through the codec (D22-03)."
- Threat model: "Finding: a failed accept(2) ended its thread silently and 'accept' waited for ever.
  Vulnerability: a remote peer causing EMFILE/ENFILE/ECONNABORTED could stop a listener or relay until
  restart. Fix: retry with 10 ms to 1 s backoff; a closed or unusable socket ends 'accept' with an error.
  Verified: suite `transport` (injected failures; red before the fix). Residual: refusals closed inside
  the chat accept loop can delay it up to 5 s each."
- MVP-IMPLEMENTATION-STATUS: "A6 P2 link codec and standard (`uri-link`); listener accept fix
  (`transport`)."

## Text kept from the earlier handoff (already folded into the shared documents)


## Refused connections and A6 part 3 (2026-12-22, lines for lane A's documents)

- CHANGELOG, fix: one connection refused over the DHT node's inbound limit no longer stops the node from
  accepting; refused connections (chat, relay, DHT) are closed without waiting for the peer.
- CHANGELOG, feature: signed bootstrap lists (format v1), `umbravox bootstrap keygen|sign`. No import yet.
- Threat model: a bootstrap signer key holder can propose peers and relays to users who trust that key (eclipse
  risk); a valid signature is not trust. A host name in a list must be classed again after resolution (P4).
- T01/T03 new values: `UVBOOT` v1, namespace `umbravox`, labels `UmbraVOX-bootstrap-v1` and
  `UmbraVOX-bootstrap-signer-v1`, limits 3000 bytes, 16 peers, 8 relays, lifetime 400 days, skew 10 min.

## Relay notice on acceptance, and A6 P4 (2026-12-22)

- CHANGELOG, fix: contacts made by a card now exchange their relays on acceptance, so they can reconnect.
- CHANGELOG, change: identity store payload version 9 (bootstrap lists and typed entries). Older builds refuse a
  converted store; version 8 opens and is written as 9 at the next save. Reset Identity clears the section.
- CHANGELOG, change: a failed DNS bootstrap lookup is fatal only when there is no other bootstrap node.
- Test network: the `SaveRelays` / `shareRelays` step after pairing by card is no longer needed.
- T01/T03: payload version 9; at most 4 signer lists, 16 typed entries, 64 bootstrap nodes per start.
- CHANGELOG, fix (part of P4): a saved bootstrap list or typed entry that the present rules refuse is removed
  when the store opens, with one status line; it no longer makes the whole identity store unreadable.

## A6 part 5: Bootstrap Peers and Relays (2026-12-23, lines for the shared documents)

- CHANGELOG, feature: F2 > Bootstrap Peers and Relays: import a bootstrap list link with a preview, ticks per peer
  and relay, add one node or relay by hand, remove with confirmation, expiry warnings.
- CHANGELOG, change: ticked relays of imported lists in date are used (parking, dialling, publication through a
  relay, relay notices) and never written into the `relays` setting; removal, unticking and expiry end their use.
- CHANGELOG, change: one reading of addresses for lists and cards. A card address written as IPv4-compatible IPv6
  (::a.b.c.d) is now refused.
- Test network: the SaveRelays / shareRelays step is removed.
- Threat model A86: removal and unticking restart discovery at once, expiry within one 60 s step; lists' relays
  are now used. A80: import goes through a preview. Residual: a relay session already open stays open.
- QUICKSTART: F2 > Bootstrap Peers and Relays is where a list link is pasted.
- Suites bootstrap-effect, tui-bootstrap.

## A6 part 5 review fixes (2026-12-23)

F1 (patch `A6-F1.patch`, also wrong on main at 59593048):

- Finding: relay-only filtered a contact's relays by key, then dialled the entry the contact gave.
- Vulnerability: a contact naming the key of a relay we use, at its own address, saw our address before the
  relay handshake failed, which relay-only promises not to do.
- Fix: the entry dialled is our own (configured, with A6 part 5 also ticked) for that key.
- Verified: reach-mode `testPenumbraDialsOurEntry`, red on the old code, green with the fix.
- Threat model row: A-P5 | A contact names our relay's key at its own address to learn our address |
  relay-only dials only our own entry for a key, never a host or port somebody else gave | mitigated.

F2 to F6 (A6 part 5):

- F2: the expiry watcher starts nothing after a stop, lock, offline or relay-only, also between its check and its
  restart. F3: removal says an open chat stays. F4: preview and Add Relay say a name is looked up by the system.
  F5: expiry said for relay-only lists and at unlock, once per list and run. F6: no name lookup on the UI thread.
- Threat row A-P5: an imported list's expiry or removal must not be undone or left running | stop counts as a new
  generation, check and restart under one lock | mitigated; a relay session already open stays open.
- TODO (A6): [x] import screen and use of listed relays.
