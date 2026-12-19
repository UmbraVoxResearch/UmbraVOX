# Integration test network (MVP-09)

> **Owner amendment 2026-12-18 — MVP-S01–S12 and MVP-BUILD-01:** Extend the existing isolated testnet to every UAT-01–33 scenario and exact dist/ artifacts, including independent project-offline, two-NAT first contact, card/relay/pair flows, metadata/consent captures, stale output/failed supported-target packaging. All new scenarios OPEN; existing historical results retained. [Binding execution plan](FINISH-PRODUCTION-MVP.md). Existing technical/historical content below is retained; it is not evidence of new implementation.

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

Not run: the terminal-driven scenarios `manual`, `lan`, `dht`, `nat` and
`journeys` (the next package; their scripts are unchanged by this work).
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
  - the client runs on a second serial port, `ttyS1`, through
    `setsid --ctty` with a fixed terminal size;
  - the first serial port stays the console log.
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
4. Drives each client's terminal over its serial socket (`ttyS1` is a
   QEMU `socket` chardev): it sends keystrokes and reads the screen.
   Assertions read:
   - the event log (`transport.*` and `dht.*` events), first;
   - the screen text with escape sequences removed, second.
5. Applies a hard deadline to each step and to the whole run.  A step that
   does not happen fails, and a VM that dies fails the run.  The summary
   reports every step as passed, failed or not run, and anything but
   passed fails (fail-closed, AGENTS.md).
6. Shuts every VM down, deletes the overlays, configuration and application
   disks and sockets, and keeps the outputs under
   `build/vm-output/testnet/<scenario>/` (each VM's console log, role
   script and log, addresses, control scripts with their output and
   status, the DNS log and configuration, the client's event log).

## Scenarios (first set)

| Scenario | Rows | What it shows |
|----------|------|---------------|
| `net-smoke` | (harness) | LANs, NAT and DNS work: ping within a LAN, no direct route across NATs, the TXT record resolves, a foreign name is refused |
| `manual` | AT-06 | written: two clients on one LAN exchange invitations, verify each other's full fingerprint and connect by fingerprint through the invitation's endpoint, with the DHT and the rendezvous service off; text both ways. Still to add: a different identity at a pinned endpoint is refused (covered on loopback by `hardening-tcp`) |
| `lan` | AT-05 | written: two clients on LAN a list each other in Browse (`[mDNS]`, the other's address); the network VM counts a2's mDNS packets on its bridge port (nftables, a positive control first); a2 turns mDNS off in Settings, after which no mDNS packet from a2 is counted in 40 s and a1's list drops a2 after the eviction time. Still to add: a client whose discovery was never on sends nothing from launch (the strict build) |
| `dht` | AT-13 | written: a bootstrap node `s1` (`dht_bootstrap_node = on`) on LAN a shows its entry, and the same entry after a restart (its key is in the identity store); the harness publishes it in the TXT record; `u1` (LAN d) and `u2` (LAN e) bootstrap from DNS, pair up, then `u1` moves to a new address and restarts (churn): `u2` reaches it by fingerprint only through its DHT presence record, the invitation's address being gone; text both ways. Still to add: five or more nodes, a node joining late |
| `nat` | AT-07 | written: `r1` on the routed LAN a runs `umbravox relay` and prints its entry; `b1` behind NAT B and `c1` behind NAT C (no DHT) start with `relays` set to it in their configuration file, after the harness checks that `b1` cannot reach `c1`'s address and both reach `r1`; they pair through invitations, which name the relay (version 3); `b1` reaches `c1` by fingerprint, connected "via relay" (the direct attempt at `c1`'s invitation address fails behind NAT C); text both ways; then `b1` restarts in Penumbra (`reach = penumbra` in its configuration file; earlier Private mode) and reaches `c1` again through the relay it keeps for it. Still to add: the DHT presence path to the relay (Fast mode with the DHT on) |
| `journeys` | AT-16 | the register's journey matrix on the same network |

## Open items

- Driving the terminal over the serial line needs the client to render to
  a fixed-size terminal without a resize event.  This is to be checked on
  the first run.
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
