# Integration test network (MVP-09)

The test network installs the package from `dist/` on virtual machines, connects them through a virtual
network and drives the program through its terminal. A run refuses a missing, outdated or changed `dist/`
before any machine starts. `./uv vm testnet` without a name lists the scenarios.

Results for the first release are in [UAT-REGISTER.md](UAT-REGISTER.md) and [HANDOFF.md](HANDOFF.md). The run
history and findings up to 2026-12-22 are in
[the attic](../../attic/doc/recovery/TESTNET-2026-12-25.md).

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
| `helper` | STEP-1 F | `h1` on the routed LAN a runs the commands of [RUN-A-HELPER.md](../RUN-A-HELPER.md) on the installed package and prints an entry code; `b1` and `c1` behind two NATs know only that code, invite, chat both ways; `h1`'s machine restarts, the helper is started again and the chat goes on. The test image is NixOS, so the unit goes to `/run/systemd/system` and is started, not enabled: start at boot is not covered here |
| `address-change` | STEP-1 F | as `helper`; during the chat `b1` moves to another network and both are connected again |
| `one-helper` | STEP-1 F | as `helper`; the only helper is stopped for four minutes, both say they reconnect, and the chat goes on when it is back |
| `study` | none (agent usability run, D22-11/D22-44) | not a pass/fail scenario of the candidate: `p1` (the participant, first start), `q1` (Dana), `q2` (Sam and other identities) and the relay `r1` on LAN a; after setup it serves `scripts/dev/study.sh` (screen, keys, paste, click, file hand-over) until `study.sh lab stop` or 3 hours; session logs in `build/vm-output/testnet/study/<client>/session.log` |
