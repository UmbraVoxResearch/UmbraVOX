# Integration test network (MVP-09)

> **Owner amendment 2026-12-18 — MVP-S01–S12 and MVP-BUILD-01:** Extend the existing isolated testnet to every UAT-01–33 scenario and exact dist/ artifacts, including independent project-offline, two-NAT first contact, card/relay/pair flows, metadata/consent captures, stale output/failed supported-target packaging. All new scenarios OPEN; existing historical results retained. [Binding execution plan](FINISH-PRODUCTION-MVP.md). Existing technical/historical content below is retained; it is not evidence of new implementation.

Status (2026-12-19, lane B package B9): **the five terminal-driven
scenarios run end to end in VMs, on built clients of `build/runtime/`
(development profile; not the installed strict package, which is B10).**
Every functional step passes; what fails is a product rendering check
(the contact card and the `[mDNS]` tag are cut on an 80-column screen:
lane A's A7/A10) and one product behaviour found by the `lan` scenario (a
silent mDNS peer is not evicted; "Findings" below).  The results, with
their logs, are in `MVP-09-ACCEPTANCE-REGISTER.md`, "Test-network
scenarios".  In short (`build/test-tmp/goose/b9/testnet-*.log` in the
lane-b worktree, outputs under `build/vm-output/testnet/<scenario>/` of
that worktree, which the next `./uv` command rotates into
`build/vm-output-history/run-*/output/testnet/`, pruned to the last 20
runs; copies of the final runs' outputs are under
`build/test-tmp/goose/b9/evidence-*/`):

| Scenario | Run | Steps | Fails |
|---|---|---|---|
| `manual` (AT-06) | `testnet-manual-7.log` | 56 of 57 | the card is not readable on the rendered screen |
| `dht` (AT-13) | `testnet-dht-1.log` | 67 of 68 | the same |
| `nat` (AT-07) | `testnet-nat-1.log` | 66 of 67 | the same |
| `lan` (AT-05) | `testnet-lan-8.log` | 18 of 21 | the `[mDNS]` tag is cut (twice); a1 does not drop a2 after the eviction time |
| `journeys` (AT-16) | `testnet-journeys-4.log` | 77 of 80 | the tag is cut (twice); the card is not readable |

`dht` and `nat` ran on the second image of the day (the virtio console;
the getty stopped by the role script only; timesyncd still on, which they
do not count), `manual` (run 7), `lan` and `journeys` on the final one
(the getty masked, timesyncd off).  The evidence copies:
`evidence-run-1574915206/` holds the outputs of `manual` 6, `dht` 1,
`nat` 1, `lan` 7 and `journeys` 3 (the last runs of the harness before
the review fixes of 17:18 and 18:12 UTC, below); `evidence-lan-8/`,
`evidence-journeys-4/` and `evidence-manual-7/` those of the three
scenarios the review fixes changed and re-ran (each under 4 minutes on
an idle host; the runs of the afternoon took up to 24 minutes beside lane
A's VM).  To get there, the image was rebuilt twice
(`testnet-image-2.log`, `testnet-image-3.log`, 16 min each) and the
harness changed as follows (every change has its test in
`tools/pkg/testnet/testnet_test.go`):

- The client's terminal is a **virtio console** (`/dev/hvc0`:
  `virtio-serial-pci` + `virtconsole`), no longer `ttyS1`.  The emulated
  16550 UART delivered the client's output one byte per read, about
  9.5 KB/s, so a prompt that redraws the whole screen per character took
  half a minute for a 24-character fingerprint (`manual` run 1).  The
  virtio console moves about 1 MB in 10 s.
- The terminal's chardev is `server=on,wait=on` and the harness dials
  every client's terminal before the guest boots, so nothing the client
  prints first (its first prompt comes within a second of the start) is
  dropped (`lan` run 1: the passphrase prompt was never seen).
- The terminal size is set on the open tty inside the client's own
  session (`setsid --ctty sh -c 'stty rows R cols C && exec "$@"'`),
  because a serial tty's window size is lost when its last descriptor
  closes (`lan` run 2: "Terminal size: 0x0").
- The development build keeps an ephemeral identity unless the
  `identity_store` key names the file; the client configuration sets it
  (`/work/data/identity.store`), so a restart unlocks the same identity.
- The TUI reads a lone ESC as a sequence start when another byte already
  waits, and sleeps 250 ms when idle: the harness settles after an Esc,
  after a typed value and after a redraw (`Term.Settle`), clicks the
  composer to focus it before typing (`tnSay`), and a negative Browse
  check reads the list only after the redraw is complete (the ttyS1 runs
  passed "a1 drops a2 after the eviction time" on a half-drawn screen).
- A prompt's value is typed and then waited for: the client redraws about
  9.6 KB per typed character (the prompt's buffer is in the chrome
  token, `Render.hs` `renderUnlocked`), a product observation for lane A.
- The raw stream cap is 256 MB (a run typing cards exceeded 4 MB before
  the first card); a wait that times out reports the status line; each
  client's `app-exit` status and `terminal.timing` (ms and bytes per
  read) are kept with its outputs.
- Image: `serial-getty@hvc0` is masked (systemd-getty-generator started
  it on the console and its `login` took the tty from the client about a
  second after its start: SIGHUP, exit 129, `manual` run 2) and
  `services.timesyncd.enable = false` (it resolved the NTP pool names
  through the test DNS: 40 UDP/53 queries in 30 s, counted as the
  client's first-launch egress in `journeys` runs 1 and 2).
- Packet counters: a per-port breakdown of the first-launch egress count
  (`ChainRuleCounts`) and the net VM's DNS log (`dnsmasq --log-queries`)
  made both diagnosable.
- Review fix (17:18 UTC, blocking findings 1 and 2 of the B9 review):
  a "sends nothing" or "announces nothing" step counts the client's whole
  first launch.  The counter goes up on the client's bridge port before
  the harness starts the client (`tnCountedClient`: not started at boot;
  `app_start` through the control channel, then the launch), so J1's count
  is a1's from its first byte — the start before and after the
  passphrase, the main screen, and 30 s after a2's launch — and the `lan`
  scenario's pre-opt-in quiet counts a2's from its first byte.  Before,
  both counters were installed after the launches, and the start-up burst
  they exist to catch was outside them (`lan` runs 6 and 7, `journeys`
  run 3: 0 packets, measured late).  The counters' rules are `ip protocol
  tcp` and `ip protocol udp`: IPv4, the family of the clients' static
  addresses and of the `advertised_endpoint` each client listens on.
  `TestEgressCountersPrecedeTheLaunch`.
- Review fix (the same review): `expectCtlFails` is fail-closed.  A
  control script that must fail is the expected refusal only when it ran
  and failed as intended (`testnet.RefusedCtl`: the output must show the
  refusal's own text; exit 0, 126, 127, a signal or another failure is
  not one), and a script that did not run (`Ctl`'s error: a timeout, a
  stuck share, a VM that ended) fails the step.  Before, such a script was
  recorded as a passed refusal (J4's "a2 cannot resolve the test zone").
  The J4 step now requires ldns `drill`'s "error sending query".
  `TestRefusedCtl`, `TestExpectCtlFailsFailsClosed`.  Also corrected:
  `TestEvictionWindowCoversPeerEviction` measured the 25 s pre-opt-in
  quiet instead of the 40 s opt-out quiet (it anchors on the step's text
  now), and `Screen.Raw`'s comment said 4 MiB for the 256 MB cap.
- Review fix (18:12 UTC, the same review's finding on the `manual` row):
  a passing check is a recorded step.  `manual`'s "a2's status line shows
  no session with the other identity" was recorded only when it failed, so
  the summary and the register under-reported what had run (55 of 56 in
  run 6).  Run 7 on the final tree, with the step recorded: 56 of 57 (the
  card-readability check fails).  `TestScenarioChecksAreRecordedSteps`
  refuses a step recorded only on failure in every scenario.

Status (2026-12-19, lane B worktree `build/worktrees/lane-b`): **the
image is built and `net-smoke` passes in a VM** (17 of 17 steps, 75 s,
`./uv vm testnet net-smoke` of 14:24–14:26 UTC on the final tree; outputs
and the role scripts under `build/vm-output/testnet/net-smoke/<vm>/`).
What ran, in order:

- `./uv vm build-seed` (13:17–13:46 UTC): the published seed
  `seed-2026.12.05` (downloaded into the worktree, SHA-256 checked against
  the sidecar and the pin) built its successor from this tree inside the
  builder VM (restricted network, `proxy`; 833 paths from cache.nixos.org;
  `nix build .#vm-image` 24 min).  The new seed is recorded `local` in that
  worktree (`build/vm/builder-image/version`); it was not packed, pushed or
  published (the owner's).
- `./uv vm build-testnet-image` (13:46–14:02 UTC; warm scratch: 498 paths
  from the cache, `nix build .#testnet-image` 13 min): `build/vm/
  testnet-image/nixos.img`, 1.4 GB apparent, 824 MB on disk.  `nix/
  vm-testnet.nix` needed no change.
- `./uv vm testnet net-smoke`: run 1 was 14 of 17: no NAT LAN reached the
  WAN.  Cause: the NAT routers' nftables filter named its chain `fwd`, a
  keyword of nft's grammar, so `nft -f` failed with a syntax error and the
  router had no filter at all (the DNS server, the public LAN, the zone and
  the refusal of foreign names passed already).  Fixed in
  `tools/pkg/testnet/topology.go`: the chains are `wan-nat` and
  `lan-filter` (a quoted name is refused by nft as well, run 2), and the
  test refuses a chain that is not a plain identifier or that is a keyword.
  Also: the client role's exit status no longer depends on an optional log
  copy (every client wrote `role-exit` 1 on a clean stop of run 1), the
  harness now deletes the overlays, disks and sockets after the run as this
  document says, and copies each VM's `role.sh` into its output directory.
  Run 3 and run 4 (the final harness code): 17 of 17.  After two more tool edits
  that the harness does not execute (`./uv vm info` lists the test-network
  image; `./uv vm clean-image --testnet`), run 5 on the final tree:
  17 of 17, 75 s (the run named above).
- Worktree finding: a git worktree's `.git` is a pointer file to the main
  checkout, which the builder guest does not have, and nix would fail to
  open the flake as a Git tree.  `createBuilderSourceDisk` now removes that
  pointer from the export (`disk.PlainFlakeTree`), so nix reads the tree as
  a path flake; a real `.git` directory (the main checkout) is kept.

Observed, open: `Logrotate configuration check` fails at boot in the image
(`[FAILED]` on the console; the roles do not depend on it).  The builder VM
ran with 4 vCPU (the floor of `vm-defs/builder.yaml`) and 8 GB.

Status (2026-12-17): the image definition (`nix/vm-testnet.nix`), the
build command (`./uv vm build-testnet-image`) and the harness with the
scenarios `net-smoke`, `manual` (AT-06), `lan` (AT-05), `dht` (AT-13) and
`nat` (AT-07, written 2026-12-17) are written.  The
Go unit tests of the harness pass (`tools/pkg/testnet`).  The image has not been built and
nothing has run in a VM yet.  The published builder seed
(`seed-2026.12.05`) refuses the new build target, so the image needs a seed
built from this tree first (`./uv vm build-seed`, recorded as local).
Publishing that seed is the owner's.  Owner decision:
`OWNER-DECISIONS.md`, "MVP-09 integration test network".

## Purpose

The integration rows of the acceptance register
(`MVP-09-ACCEPTANCE-REGISTER.md`) need several real clients on separate
networks:

- AT-05: LAN discovery;
- AT-06: manual endpoint, with the services absent;
- AT-07: clients behind NAT;
- AT-13: a decentralized DHT of several nodes, bootstrapped from the DNS
  TXT record;
- AT-16: the journey matrix.

The unit and in-process suites cover the protocol layers.  This network
covers the built (later installed) client, its real network stack and its
terminal.

## Constraints

- **No root on the host**, and no host network exposure: no TAP devices,
  no bridges, no host multicast and no port forwarding (owner, 2026-12-16).
- Everything under the project directory (`build/vm/tmp/testnet/`,
  `build/vm-output/testnet/`).
- Everything through `./uv`, one VM job per checkout.  A test-network run
  is one job, made of several VMs.
- The clients' resources are small: the host has 5 vCPUs and 23 GB.  Each
  client VM gets 1 vCPU and 512–768 MB; the network VM gets 1 vCPU and
  512 MB.

## Topology

```
 client VM a1 ──┐                         ┌── client VM b1   (behind NAT B)
 client VM a2 ──┤ LAN A                   │ LAN B
                │     ┌─────────────┐     │
                └─────┤ network VM  ├─────┘
                      │  bridges     │
                      │  NAT B, NAT C├───── LAN C ── client VM c1 (behind NAT C)
                      │  WAN segment │
                      │  DNS server  │
                      └─────────────┘
```

- Each client VM has one virtio NIC.  Its backend is a QEMU `stream`
  netdev on a unix socket (`build/vm/tmp/testnet/<vm>.sock`).  The network
  VM listens on every socket, one NIC per client.
- Inside the network VM (root in the guest, never on the host):
  - one Linux bridge per LAN.  A bridge forwards multicast, so mDNS works
    on a LAN segment as on a switch (AT-05);
  - the NAT routers, each a network namespace with nftables masquerade
    between its LAN and a WAN bridge.  Two clients behind different NATs
    reach each other only through the NATs' WAN addresses (AT-07);
  - the DNS server (dnsmasq, authoritative only):
    - it answers the test zone `umbravox.test` (RFC 6761 reserves `.test`)
      and refuses every other name;
    - it listens only on the test networks;
    - it serves the `_umbravox-dht.umbravox.test` TXT record that the
      harness writes for the run (owner decision: DHT bootstrap from a
      plain TXT record);
    - it can also be stopped, or serve a malformed or empty record, for the
      negative cases.
- Addresses are static, from the per-VM configuration; no DHCP.  Each
  client's `/etc/resolv.conf` names the test DNS server.

## Image

One image, `testnet-image` (`nix/vm-testnet.nix`, flake package
`testnet-image`, built by the builder VM: `./uv vm build-testnet-image`).
It is the DNS server image the owner asked for, and its client role runs
the client.

- Base tier plus `iproute2`, `nftables`, `dnsmasq`, `ldns` (`drill`),
  `iputils`, `procps` and `util-linux`.
- No network service runs by default.
- At boot a service mounts the per-VM configuration disk (`/dev/vdb`,
  ext2, read-only, made by the harness).  It runs the role script from
  that disk: `network` or `client`.
- In the client role:
  - the application disk (`/dev/vdc`, the same layout as the runtime
    image's) is mounted at `/app`;
  - the client runs on a **virtio console**, `/dev/hvc0`
    (`virtio_console` is a kernel module of the image), through
    `setsid --ctty` with the terminal size set on the open tty inside the
    client's session;
  - the first serial port stays the console log;
  - no getty runs on the client's console (`serial-getty@hvc0` is
    disabled in the image and stopped by the role script) and timesyncd
    is off (the image has no route to the Internet; the test DNS server
    saw its pool queries as the client's first-launch egress).
- The per-VM output share (9p, `/output`) receives:
  - the client's data directory and event log;
  - the role script's log;
  - a result file.
- The image is separate from the runtime image (`./uv run`), which stays
  unchanged.

## Harness

`./uv vm testnet <scenario>` (Go, `tools/cmd/umbravox-vm/cmd_testnet.go`):

1. Checks the test-network image and the client bundle.  The bundle is
   `build/runtime/` until release packaging exists, then the installed
   package.
2. For each VM, creates:
   - a qcow2 overlay of the image;
   - the configuration disk;
   - the output directory;
   - the socket paths.
3. Starts the network VM, waits for its ready line on the console, then
   starts the clients.
4. Drives each client's terminal over its socket (the virtio console is
   a QEMU `socket` chardev with `server=on,wait=on`; the harness dials it
   before the guest boots): it sends keystrokes and reads the screen.
   Assertions read the screen text with escape sequences removed, and
   the raw stream where a dialog shows its text in a box title (the
   contact card's URI).
5. Applies a hard deadline to each step and to the whole run.  A step that
   does not happen fails, and a VM that dies fails the run.  The summary
   reports every step as passed, failed or not run, and anything but
   passed fails (fail-closed, AGENTS.md).  A `check` is a step that does
   not stop the scenario; its failure still fails the run.
6. Shuts every VM down, deletes the overlays, configuration and application
   disks and sockets, and keeps the outputs under
   `build/vm-output/testnet/<scenario>/`, which the next `./uv` command
   rotates into `build/vm-output-history/` (copy what must survive): each
   VM's console log, role script and log, addresses, control scripts with
   their output and status, the DNS log and configuration, the client's
   event log, its last screen, the raw terminal stream with its arrival
   timing, and its exit status.

## Scenarios (first set)

| Scenario | Rows | What it shows |
|----------|------|---------------|
| `net-smoke` | (harness) | LANs, NAT and DNS work: ping within a LAN, no direct route across NATs, the TXT record resolves, a foreign name is refused |
| `manual` | AT-06 | two clients on one LAN exchange invitations, verify each other's full fingerprint and connect by fingerprint through the invitation's endpoint, with the DHT and the rendezvous service off; text both ways. Then a1 restarts with a new identity store (another identity at the same address) and a2, which still pins a1's old fingerprint there, dials it: the dial fails, a2's status line shows no session, and the other identity logs that it refused a connection without a contact's knock (the network form of the loopback case in `hardening-tcp`). 2026-12-19: 56 of 57 (the card-readability check fails) |
| `lan` | AT-05 | two clients on LAN a list each other in Browse (`[mDNS]`, the other's address); the network VM counts a2's mDNS packets on its bridge port (nftables, a positive control first; the counter is installed before a2 starts, so the pre-opt-in quiet counts a2's whole first launch); a2 turns mDNS off in Settings, after which no mDNS packet from a2 is counted in 40 s and a1's list must drop a2 after the eviction time. 2026-12-19: 18 of 21 (the `[mDNS]` tag is cut, twice; a1 does not drop a2: a product finding, "Findings"). Still to add: the same count on the strict installed build (B10) |
| `dht` | AT-13 | a bootstrap node `s1` (`dht_bootstrap_node = on`) on LAN a shows its entry, and the same entry after a restart (its key is in the identity store); the harness publishes it in the TXT record; `u1` (LAN d) and `u2` (LAN e) bootstrap from DNS, pair up, then `u1` moves to a new address and restarts (churn): `u2` reaches it by fingerprint only through its DHT presence record, the invitation's address being gone; text both ways. 2026-12-19: 67 of 68 (the card-readability check fails). Still to add: five or more nodes, a node joining late |
| `nat` | AT-07 | `r1` on the routed LAN a runs `umbravox relay` and prints its entry; `b1` behind NAT B and `c1` behind NAT C (no DHT) start with `relays` set to it in their configuration file, after the harness checks that `b1` cannot reach `c1`'s address and both reach `r1`; they pair through invitations, which name the relay (version 3); `b1` reaches `c1` by fingerprint, connected "via relay" (the direct attempt at `c1`'s invitation address fails behind NAT C); text both ways; then `b1` restarts in Penumbra (`reach = penumbra` in its configuration file; earlier Private mode) and reaches `c1` again through the relay it keeps for it. 2026-12-19: 66 of 67 (the card-readability check fails). Still to add: the DHT presence path to the relay (Fast mode with the DHT on) |
| `journeys` | AT-16 | the register's journey matrix on one network, each journey the shortest form of its claim. J1, first launch: every switch is off, nothing leaves the client (per-port IPv4 TCP/UDP counters on a1's bridge port, installed before a1 starts: 0 packets from its first byte to 30 s after a2's launch). J2, LAN: opt-in, discovery both ways, opt-out without a packet. J3, DHT: the opt-in bootstraps from the DNS record; the opt-in and a later opt-out are each remembered across a restart. J4, services down: the DNS server is stopped (the client cannot resolve the zone), no DHT, no LAN, no rendezvous; an invitation's endpoint and the pinned handshake carry the request, the acceptance, both verifications and text both ways. 2026-12-19: 77 of 80 (the `[mDNS]` tag is cut, twice; the card is not readable) |

## Findings (2026-12-19, B9)

Product findings for lane A (none is fixed by the harness; the scenario
steps that show them fail, never pass):

1. **The contact card is not readable on the rendered screen.** The card
   prompt puts the whole card text, the URI included, in the box title
   (`Dialog.hs`), which the overlay cuts; the harness reads the URI from
   the raw stream. Every pairing scenario fails the check "the contact
   card is readable on the rendered screen" (`manual`, `dht`, `nat`,
   `journeys`). A7/A10.
2. **The Browse list's `[mDNS]` tag is cut** by the 80-column overlay
   (`Dialog.hs` `fmtPeer` is 80 characters before the border; shown as
   `[mDNS`). `lan` and `journeys` fail the check for the full tag. A10.
3. **A silent mDNS peer is not evicted after the eviction time.**
   `Defaults.hs` sets `mdnsPeerEvictionSeconds` to 30 s, but the peer
   list is pruned only when another peer's announcement arrives
   (`MDNS.hs` `updatePeerList`; `prunePeers` is called by the tests only).
   On a LAN where the only other peer stops announcing, it stays in
   Browse: `lan` runs 6 and 7, a1 still listed a2 108 s after a2's last
   announcement, while the bridge counter saw no mDNS packet from a2; in
   run 8 (17:31–17:33 UTC) the counter stayed at 5 packets from a2's
   opt-out through the 40 s quiet and a1's Browse still listed a2 at the
   end of the 60 s poll, about 105 s after the opt-out (`lan/a1/
   terminal.raw`, `umbravox.log`; a copy of run 8's outputs under
   `build/test-tmp/goose/b9/evidence-lan-8/`). New lane A item (not in
   A6–A10).
   The ttyS1 runs 4 and 5 passed this step on a half-drawn screen; the
   harness now reads the list after the redraw.
4. **A typed character in a prompt redraws the whole screen** (about
   9.6 KB; the prompt's buffer is in the chrome token, `Render.hs`
   `renderUnlocked`). A performance/UX observation for lane A.
5. **A card-only accepted contact behind NAT has no relay fallback in
   Fast mode** (by code reading: cards carry no relays and the request
   session brings no relay notice); the `nat` scenario pairs by
   invitation (version 3, which names the relay). With A6 (relay quota
   and signed bootstrap) this needs a scenario step of its own.

Test-network findings, fixed in the harness or the image: the getty on
the client's console (exit 129), timesyncd's pool queries counted as
egress, the UART's throughput, the dropped first output, the terminal
size, the ESC/keystroke merging, the 4 MB raw cap (Status above).

## Open items

- ~~Driving the terminal over the serial line needs the client to render to
  a fixed-size terminal without a resize event.~~ Checked 2026-12-19: the
  client renders to the size set on its tty (132x40 for the scenarios);
  no resize event is sent.
- The product findings of the day (Findings above) are lane A's: the card
  readability and the cut `[mDNS]` tag (A7/A10), the mDNS eviction by time
  (new), the per-keystroke redraw, the card-only relay fallback behind NAT
  (with A6). The scenarios keep their failing checks until they are fixed.
- The first-launch egress count (J1) is taken on the test image, whose
  own services are now silent (timesyncd off). On the installed package's
  runtime image the OS's services are part of the measurement: B10 must
  count them apart, or the count is not the client's.
- The DHT TXT record names bootstrap nodes' keys.  A bootstrap node keeps
  its key in its identity store and prints its entry at launch (owner
  decision 2026-12-16); the `dht` scenario starts it first, reads the entry
  from its terminal, then writes the record and reloads dnsmasq.
- The installed-package run: the harness still runs the built clients of
  `build/runtime/` and says so at the start of every run; consuming the
  `dist/` package instead (AT-10/AT-11) is lane B's package B10.
- `Logrotate configuration check` fails at boot in the image (2026-12-19,
  console `[FAILED]`); the roles do not depend on it, and it is left as it
  is until someone reads `systemctl status logrotate-checkconf` in the VM.
- The chain and table names of the nftables rules in the role scripts must
  be plain identifiers that are not words of nft's grammar (`fwd` was one,
  2026-12-19); `tools/pkg/testnet` checks the network script.

