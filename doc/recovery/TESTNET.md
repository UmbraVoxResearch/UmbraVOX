# Integration test network (MVP-09)

> **Owner amendment 2026-12-18 — MVP-S01–S12 and MVP-BUILD-01:** Extend the existing isolated testnet to every UAT-01–33 scenario and exact dist/ artifacts, including independent project-offline, two-NAT first contact, card/relay/pair flows, metadata/consent captures, stale output/failed supported-target packaging. All new scenarios OPEN; existing historical results retained. [Binding execution plan](FINISH-PRODUCTION-MVP.md). Existing technical/historical content below is retained; it is not evidence of new implementation.

Status (2026-12-22, lane D): **the harness follows the A7 screens and the
N2 rule; no scenario has been run since.**  The run results below are of
the earlier harness (invitations, F3 menu items) against the earlier
client and say nothing about the current one.  What changed is under
"Harness" and the scenario table; what the client cannot do by itself is
under "Findings (2026-12-22)".

Status (2026-12-19, lane B package B10): **every scenario installs the
`dist/` package of its target (the strict profile) and the run refuses a
missing, stale or tampered `dist/` before any VM starts.**  The design is
under "Image", "Harness" and the `at-10` row of the scenario table.  The
final runs were on the final tree, with the `dist/` of `./uv build` of
20:47–20:50 UTC (`./uv check dist` rc 0: package
`umbravox-v0.7.0-linux-x86_64-strict.tar.gz`, sha256
`6b0e115affcd9c36d8b8951083190713e301156efcd4ee41c2c96c446a5f7077`,
version line `umbravox v0.7.0 profile=strict build=standard`, run
`0f3e669241a36a2ff63dc09cee4a0862` of `a4ed9eaa`, dirty; the record is
`installed-package.json` in each run's output directory).  Logs under
`build/test-tmp/goose/b10/` of the lane-b worktree, copies of the outputs
under `build/test-tmp/goose/b10/evidence-<scenario>-<n>/`
(`build/vm-output/testnet/<scenario>/` is rotated by the next `./uv`
command):

| Scenario | Run | Steps | Fails |
|---|---|---|---|
| `net-smoke` | `testnet-net-smoke-2.log` | 21 of 21 | none (rc 0) |
| `at-10` | `testnet-at-10-9.log` (`evidence-at-10-9/`) | 11 of 11 | none (rc 0): the installed strict package passes the AT-10 probe |
| `manual` | `testnet-manual-2.log` | 58 of 59 | the card is not readable on the rendered screen |
| `lan` | `testnet-lan-2.log` | 20 of 23 | the `[mDNS]` tag is cut (twice); a1 does not drop a2 after the eviction time |
| `dht` | `testnet-dht-2.log` | 70 of 71 | the card |
| `nat` | `testnet-nat-2.log` | 69 of 70 | the card |
| `journeys` | `testnet-journeys-2.log` | 80 of 83 | the tag (twice); the card |

Every functional step passes on the strict installed package as it did on
the development build (B9); the failing checks are the same product
findings, unchanged (lane A's).  The register says "waits for A<n>", never
pass ("Installed-package runs" in `MVP-09-ACCEPTANCE-REGISTER.md`).
Three steps more per client than in B9: the package install per client VM
and the two recorded steps of the harness.  What the runs found in the
harness and the image is under "Findings (B10)".  Refusals on record
(before `dist/` existed, and after a tracked edit without a rebuild):
`./uv check dist` rc 1 "dist: no current build manifest"; `./uv vm testnet
net-smoke` rc 1 "no installed package to run: ..."; `dht`, `nat` and
`journeys` runs 1 rc 1 "stale: the working tree changed since this
build", no VM started.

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
  - the package disk (`/dev/vdc`, ext2, read-only, made by the harness
    from the verified bytes of `dist/`: the build's `SHA256SUMS`, every
    package at its `dist/` path, `INSTALL.json`) is mounted at `/app`;
  - the role script installs the package with the documented command
    (`packaging/linux-x86_64/INSTALL.txt`; `gnutar` and `gzip` are in
    the image for it): the archive's SHA-256 must equal the digest the
    harness verified and its line in `SHA256SUMS`
    (`sha256sum --check --strict`), then `tar -C /opt/umbravox -xzf`
    unpacks it into `/opt/umbravox/<package name>`, whose launcher must
    run (`bin/umbravox --version`).  The digest the VM computed, the
    version line it read and `INSTALL.json` go to the output share
    (`installed-sha256.txt`, `installed-version.txt`); the harness
    compares the first two with the build's manifest and records the
    step per client.  A failed install ends the role (no client runs);
  - the client runs on a **virtio console**, `/dev/hvc0`
    (`virtio_console` is a kernel module of the image), through
    `setsid --ctty` with the terminal size set on the open tty inside
    the client's session, from the installed package's launcher
    (`/opt/umbravox/<package name>/bin/umbravox --data /work/data`) as
    root for the terminal scenarios; the `at-10` probes run the
    installed programs themselves (the headless node as `nobody`);
  - the first serial port stays the console log;
  - no getty runs on the client's console (`serial-getty@hvc0` is
    disabled in the image and stopped by the role script) and timesyncd
    is off (the image has no route to the Internet; the test DNS server
    saw its pool queries as the client's first-launch egress).
- The per-VM output share (9p, `/output`) receives:
  - the client's data directory and event log;
  - the role script's log;
  - the installed package's digest and version line;
  - a result file.
- The image is separate from the runtime image (`./uv run`), which stays
  unchanged.

## Harness

`./uv vm testnet <scenario>` (Go, `tools/cmd/umbravox-vm/cmd_testnet.go`):

1. Verifies `dist/` of this checkout with the code of `./uv check dist`
   (`tools/pkg/dist.OpenVerified`: the registry's binding, the source
   commit and the dirty digest, the sums, the package of the required
   target) and refuses before any VM starts when `dist/` is missing,
   stale (the tree changed since the build) or tampered: "no installed
   package to run: ...".  There is no fallback to `build/runtime/`.  The
   verified bytes (the manifest, `SHA256SUMS`, every package,
   `INSTALL.json`) are staged for the package disk, and the run's record
   of the package (`installed-package.json` in the output directory)
   names the artifact, its digest, the version line, the manifest digest
   and the source commit.
2. For each VM, creates:
   - a qcow2 overlay of the image;
   - the configuration disk;
   - for a client, the package disk from the staged bytes;
   - the output directory;
   - the socket paths.
3. Starts the network VM, waits for its ready line on the console, then
   starts the clients.  A client is ready when its role script has
   installed the package (a role that ends before, or a VM that dies,
   fails the run with the role log's last lines); the harness then
   records "installed the verified package" per client: the digest the
   VM computed and the version line it read equal the build's manifest's.
4. Drives each client's terminal over its socket (the virtio console is
   a QEMU `socket` chardev with `server=on,wait=on`; the harness dials it
   before the guest boots): it sends keystrokes and reads the screen.
   Assertions read the screen text with escape sequences removed.  The
   contact screens are button dialogs: the harness presses Tab until the
   wanted button is drawn `*[ Label ]*` and only then Enter
   (`Term.Press`), and reads a dialog's text from the inside of its box
   (`ModalBody`).  `TestContactScreensMatchSource`,
   `TestMenuItemsMatchSource` and `TestNetworkTextsMatchSource` fail when
   a title, button, menu position or status text it uses changes.
   Pairing is by contact card: the other side's link from Share My
   Contact (all pages joined), Add Contact, the preview, Send Request,
   Contact Requests, View, Accept, then on both sides Manage Contacts,
   View, Verify; the harness compares both full fingerprints and the two
   safety numbers before Mark Verified.  A chat is opened from New
   Conversation after the dialing client restarted.
5. Applies a hard deadline to each step and to the whole run.  A step that
   does not happen fails, and a VM that dies fails the run.  The summary
   reports every step as passed, failed or not run, and anything but
   passed fails (fail-closed, AGENTS.md).  A `check` is a step that does
   not stop the scenario; its failure still fails the run.
6. Shuts every VM down, deletes the overlays, configuration and package
   disks and sockets, and keeps the outputs under
   `build/vm-output/testnet/<scenario>/`, which the next `./uv` command
   rotates into `build/vm-output-history/` (copy what must survive): each
   VM's console log, role script and log, addresses, control scripts with
   their output and status, the DNS log and configuration, the installed
   package's digest, version line and `INSTALL.json`, the run's
   `installed-package.json`, the client's event log, its last screen, the
   raw terminal stream with its arrival timing, and its exit status.

## Scenarios (first set)

| Scenario | Rows | What it shows |
|----------|------|---------------|
| `net-smoke` | (harness) | LANs, NAT and DNS work: ping within a LAN, no direct route across NATs, the TXT record resolves, a foreign name is refused |
| `manual` | AT-06 | two clients on one LAN pair by contact card, verify each other (safety number and full fingerprints), and a2, restarted, opens the chat from New Conversation through the address in a1's card, with the DHT and the rendezvous service off; text both ways. Then a1 restarts with a new identity store (another identity at the same address) and a2, restarted, which still pins a1's old fingerprint, opens its chat with a1: the dial fails, a2's status line shows no session, and the other identity logs that it refused a connection without a contact's knock. Not run since the change |
| `lan` | AT-05 | two clients on LAN a list each other in Browse (`[mDNS]`, the other's address); the network VM counts a2's mDNS packets on its bridge port (nftables, a positive control first; the counter is installed before a2 starts, so the pre-opt-in quiet counts a2's whole first launch); a2 turns mDNS off in Settings, after which no mDNS packet from a2 is counted in 40 s and a1's list must drop a2 after the eviction time. 2026-12-19: 18 of 21 on built clients (B9), 20 of 23 on the installed strict package (B10; the same three: the `[mDNS]` tag is cut, twice; a1 does not drop a2: a product finding, "Findings") |
| `dht` | AT-13 | DHT nodes on four LANs: `s1` (bootstrap, LAN a: same entry after a restart, published in the TXT record), `u1` (d), `u2` (e) and `s2` (f). A record is published only with DHT nodes in 3 networks besides the publisher's (N2): `u1`, with only `s1` there, holds its card record back and its Privacy panel shows "not published: need 3 other networks"; once `s2` and `u2` run it publishes and the line goes. `u1` and `u2` pair by card, then `u1` moves to a new address and restarts (churn): `u2`, restarted, reaches it only through its DHT presence record, the card's address being gone; text both ways. 5 VMs, 3.5 GB of guest memory, 5 vCPUs. Not run since the change. Still to add: a node joining late |
| `nat` | AT-07 | `r1` on the routed LAN a runs `umbravox relay` and prints its entry; `b1` behind NAT B and `c1` behind NAT C (no DHT) start with `relays` set to it, after the harness checks that `b1` cannot reach `c1`'s address and both reach `r1`; they pair by card (the request goes through the relay). A card names no relay and accepting a card request sends none, so both then confirm their relays setting again (F2, Discovery, 7), which sends the open contact the relay notice. `b1` restarts and reaches `c1` "via relay"; text both ways; then restarts with `relay_only = on` and reaches `c1` again. Not run since the change. Still to add: the DHT presence path to the relay |
| `journeys` | AT-16 | J1, first launch: nothing leaves the client (per-port IPv4 TCP/UDP counters on a1's bridge port, installed before a1 starts). J2, LAN: opt-in, discovery both ways, opt-out without a packet. J3, DHT: with `s1` (LAN d), `s2` (f) and `s3` (g), a1 allows card requests, makes its card, opts in (bootstrap from the DNS record) and its card record is published; opt-in and a later opt-out are each remembered across a restart. J4, services down: the DNS server is stopped, no DHT, no LAN, no rendezvous; a card's endpoint and the pinned handshake carry the request, the acceptance, both verifications and text both ways. 6 VMs, 4.25 GB of guest memory, 6 vCPUs on the 5-vCPU host (oversubscribed by one). Not run since the change |
| `at-10` | AT-10 | the installed-package probe on one client (`a1` on LAN a; no client started at boot; `tools/pkg/testnet/at10.go`), each check a recorded step run through the control channel: the strict `umbravox` refuses its 25 tooling subcommands, `release-bridge build`, `release-bridge` alone and an unknown command with exit 64 and the strict profile's message (`--help` and `--version` run: the positive controls); `umbravox-headless` refuses seven malformed command lines with exit 64 (`--help` prints its usage, exit 0); the strict headless node starts as `nobody` from the installed launcher, with an empty environment (`HOME` only) and a 0600 passphrase file named in `DATA/config`, and listens; its core-file limits are 0 and 0; it is not dumpable (`/proc/<pid>/mem` is root's and its environment is unreadable to `nobody`; a plain `nobody` process is the control); its first launch changed only `DATA` and `DATA/identity.store` on every filesystem of the VM but the kernel's pseudo-filesystems (`/proc`, `/sys`, `/dev`, `/run`) and the 9p output share (`find <every other mount> -xdev -newer <marker>`; `/work`, `DATA`'s filesystem, is a tmpfs of its own, which `find / -xdev` does not enter; `/nix`, the journal (counted) and the VM's own session accounting are excluded by name; the audited set must hold `/work` and is printed; a file the probe writes under `/var/tmp` must be listed: the control); it ends with status 0 after its timeout and wrote no runtime log (`debug_log` off); the launcher through a symbolic link with `LD_PRELOAD`, `LD_LIBRARY_PATH`, `LD_AUDIT` and `LD_DEBUG` set reports the installed version and no `LD_DEBUG` line names the package (the bundled loader run directly honours `LD_DEBUG`: the control) |
| `study` | none (agent usability run, D22-11/D22-44) | not a pass/fail scenario of the candidate: `p1` (the participant, first start), `q1` (Dana), `q2` (Sam and other identities) and the relay `r1` on LAN a; after setup it serves `scripts/dev/study.sh` (screen, keys, paste, click, file hand-over) until `study.sh lab stop` or 3 hours; session logs in `build/vm-output/testnet/study/<client>/session.log` |

## Findings (2026-12-22, lane D; by reading the source, not run)

1. **Two card contacts behind NAT cannot reconnect without a user step.**
   A card names no relay; the relay notice is sent when a session with an
   accepted contact starts (`Actions/Session.hs`) or the relay setting is
   saved (`RuntimeRelay.hs`), and the request session is neither: it
   starts before the acceptance, and accepting sends only the acceptance
   notice.  After a restart neither side knows where the other waits.  The
   `nat` scenario confirms the relays setting on both sides.
2. **The N2 gate counts the publisher's own network.**  `Stem.hs`
   `enoughNetworks` counts every dialable node's /24, only the node itself
   excluded, so a second node on the publisher's LAN is one of the three.
   The scenarios are laid out for three networks besides the publisher's.
3. **The card link in pages is not selectable as one text** (rows inside a
   dialog, several pages); a user can copy it only piece by piece.  The
   harness joins the pages.  Copy and save are A7 part 4.

Of the B9 findings below, 1 (the card in a box title) is gone with Share My
Contact and 5 is finding 1 above.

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

## Findings (2026-12-19, B10)

Harness and image facts the installed-package runs found, each fixed and
re-run (the run that found it is kept under `build/test-tmp/goose/b10/
evidence-at-10-<n>/`; `TestAT10Scripts` asserts the probe's scripts):

1. **`/work` is a tmpfs of its own** (`nix/vm-base.nix`: `mode=0700`,
   root only; the test image imports it through `nix/tiers/base.nix`).
   `nobody` could not reach its home under it (at-10 run 4: the strict
   node found no passphrase and failed closed), so the probe opens the
   path (`chmod 755 /work /work/at10 /work/at10/home`) and checks the
   precondition as `nobody`.  And `find / -xdev` never enters it: the
   disk-write audit of the root filesystem alone listed nothing of `DATA`
   (run 7).  The audit now walks every mount of the VM but the kernel's
   pseudo-filesystems (`/proc`, `/sys`, `/dev`, `/run`) and the 9p shares,
   requires `/work` in that set and prints it (`/ (ext4) /nix/store
   (ext4) /work (tmpfs) /cfg (ext2) /app (ext4)`); a mount of a type the
   script does not know is audited, never skipped.
2. **The VM's own session accounting is written during the probe**: the
   root autologin on tty1 (`lastlog2`) and `systemd-update-utmp` (`wtmp`,
   about 15 s after boot; run 6).  The audit excludes those files by exact
   name and shows them (`last`, `lastlog2`), as it does the journal; none
   is writable by `nobody`.  The autologin on tty1 is not needed by the
   roles (the clients are driven on hvc0): owner item.
3. **The strict Identity menu has two items fewer than the development
   build** (`menuTabEntries` leaves out the key export and import items:
   `CapIdentityExport` is not allowed in the strict profile), so the
   harness opened "Remove contact" at the development index of "Add
   contact" (`manual` run 1: 15 of 16).  `Term.IdentityMenu` takes the
   item's label and uses the index of the client's profile (`Term.Strict`,
   from the installed package's profile); `TestMenuItemsMatchSource` reads
   both lists from `Types.hs` and fails when one moves.
4. **The headless node's standard output is block-buffered in a file**:
   its "listening" line appeared in the log only at its exit (run 5: the
   node was found at its exit, 42 s late).  The probe reads the listener
   from `/proc/net/tcp{,6}` (port 7854, state `0A`) and finds the process
   by its executable (the package's loader) and its exact command-line
   argument.
5. **The control channel runs each script as a new shell**: the probe's
   scripts create their scratch (`/run/at10`, tmpfs) first (run 1).
6. **`gnutar` and `gzip` were missing from the image** for the documented
   install command (`packaging/linux-x86_64/INSTALL.txt`); added in
   `nix/vm-testnet.nix` and the image rebuilt (`build/test-tmp/goose/b10/
   testnet-image-1.log`, 18:59–19:18 UTC, 13 derivations).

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
  own services are now silent (timesyncd off), with the installed
  package since B10.  It is not taken on the runtime image of `./uv run`
  (whose own services are part of the measurement there): a count on
  that image would have to count the OS's services apart.
- The DHT TXT record names bootstrap nodes' keys.  A bootstrap node keeps
  its key in its identity store and prints its entry at launch (owner
  decision 2026-12-16); the `dht` scenario starts it first, reads the entry
  from its terminal, then writes the record and reloads dnsmasq.
- The installed-package run (B10): every scenario installs the `dist/`
  package of its target (the strict profile) and the run refuses a
  missing, stale or tampered `dist/`; the terminal scenarios therefore
  run the strict client, whose product findings above are unchanged
  until lane A fixes them.  Still open: the other targets of the
  registry have no package in `dist/` (the harness runs
  `linux-x86_64`, `dist.InstallTarget`); a scenario on the runtime
  image of `./uv run` is not written; UAT-15 (card rotate/revoke) and
  UAT-18 (Dandelion++) have no scenario (lane A's features); the
  test-network image of the main checkout must be rebuilt for the
  install command (`gnutar`, `gzip`); `dist/` is stale after any
  tracked edit that follows the build (the results in this document
  were written after the runs).
- `Logrotate configuration check` fails at boot in the image (2026-12-19,
  console `[FAILED]`); the roles do not depend on it, and it is left as it
  is until someone reads `systemctl status logrotate-checkconf` in the VM.
- The chain and table names of the nftables rules in the role scripts must
  be plain identifiers that are not words of nft's grammar (`fwd` was one,
  2026-12-19); `tools/pkg/testnet` checks the network script.

