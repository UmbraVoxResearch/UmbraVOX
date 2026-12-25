# MVP-09 Acceptance Register (AT-01–AT-16)

> **Owner amendment 2026-12-18 — MVP-S01–S12 and MVP-BUILD-01:** Existing coverage is historical candidate evidence. AT-03 now requires accepted/pinned chat and separate OOB verification. The added UAT-01–33 register in FINISH-PRODUCTION-MVP.md §§11/15 is entirely OPEN; bind exact dist/ artifacts and actual candidate logs. No prior requirement waived or counted as passed without candidate evidence. [Binding execution plan](../../../doc/recovery/FINISH-PRODUCTION-MVP.md). Existing technical/historical content below is retained; it is not evidence of new implementation.

Status: **DRAFT — candidate not yet bound.** This register maps each
acceptance gate in `EXECUTION-AND-ACCEPTANCE.md` to the test suites that
currently exercise its protocol-level positive and negative cases, and
records what still requires installed artifacts (Dev/Runtime VM images).

Rules (from the execution document, unchanged):

- "Test exact installed artifacts, not just loopback mocks." Rows that
  only cite in-process suites are therefore **not** passing gates; they
  are evidence that the protocol-level half of the gate is exercised.
- "Required gate unavailable = BLOCKED/FAIL, never PASS." Every
  installed-artifact column is BLOCKED until `build/vm/image` and the
  runtime image exist and the gate harness (`./uv test secure-mvp`,
  `./uv vm smoke-release`, `release secure-mvp`) runs against them.
- "Independent review cannot be simulated by AI." AT-12 is BLOCKED by
  construction until a human reviewer closes the scope.
- Suite names below are the `Suite "..."` identifiers in `test/Main.hs`.
  All rows were compiled **without** a compiler check: the Dev VM image
  was being rebuilt while this register was written. Counts and pass
  status are intentionally omitted; the candidate-bound version of this
  file must be regenerated from the actual run log (`build/vm-output/
  vm-exec.log`) with the candidate hash recorded.

## Coverage matrix

| Gate | In-process suites exercising positive / negative cases | Requires installed artifacts | Gaps to close before candidate binding |
|---|---|---|---|
| AT-01 runner/candidate binding | `mvp-gate` (fail-closed gate logic), `build-profile` (profile allowlist) | VM exec command, verdict parsing, copy/mount failure, promotion lock | Write the gate harness: exact command, verdict-file parsing, negative fixture set (missing/bad/oversize/duplicate/stale/foreign), run against a real VM boot |
| AT-02 crypto/proof chains | `vectors-*` (8 suites), `differential-*` (10 suites incl. libsignal/SC oracles), `wycheproof`, `equivalence`, `crypto-integrity`, `codegen`, `fuzz`, `fuzz-inputs`, `audit-ct`, `mcdc` | `./uv verify` (F*; post-MVP modules, verified and reported but not counted for the MVP by owner decision 2026-12-15 "F* gate scope": `Spec.VRF`; listed in `postMVPModules` of `UmbraVox.Tools.FStarVerify`, and the gate prints MVP and post-MVP counts apart), Coq build, link-probe/reference reachability, generated-headers and constant-time-branch gates under `./uv check` | D06-C (superseding D06-B for the MVP): our own extraction chains AES-256-GCM and SHA-256 are in place (reviews open), the other primitives run HACL* or mlkem-native with independent oracles, all twelve our own after the MVP; the F* gate is not green (TODO "F* gate findings"); proof/reviewer inventory must be produced by the real toolchain run |
| AT-03 verified peers communicate | `x3dh`, `pqxdh`, `pqxdh-edge`, `signal-session`, `signal-compat`, `signal-wire-compat`, `double-ratchet`, `chat-session`, `chat-wire`, `chat-wire-edge`, `identity-pin`, `safety-number`, `tui-handshake`, `tui-handshake-edge`, `m11-high-auth`, `m11-high-proto` | Two installed LAN clients | None at protocol level beyond the compiler check; installed LAN journey unwritten |
| AT-04 ratchet out-of-order/reconnect | `double-ratchet`, `sender-keys-edge`, `ratchet-persist`, `m11-high-fs`, `m11-high-smfsia`, `hardening-recovery` | Restart/reconnect against installed peers | Memory-pressure case not identified in any suite |
| AT-05 LAN discovery | `mdns`, `peer-manager`, `dos-mitigation`, `hardening-tcp`, `transport-edge`, `fuzz-connection` | Two installed LAN clients, real mDNS interface, discovery disabled journey | Spoofed/duplicate/flood mDNS packet cases exist in `mdns`; confirm flood cap and expiry assertions when the suite compiles. Test network `lan` run 2026-12-19 on built clients: 18 of 21 (the mDNS counter installed before the client's start); finding: a silent peer is not evicted after the eviction time ("Test-network scenarios" below); on the installed strict package (B10): 20 of 23, the same three ("Installed-package runs" below) |
| AT-06 manual endpoint, services absent | `transport`, `transport-edge`, `hardening-tcp`, `socks5-live`, `identity-pin` | Installed manual-connect journey with discovery and services disabled | Private-address scope test (RFC 1918 rejection) lives in `chat-api`. 2026-12-16: connecting to a verified contact by fingerprint uses its invitation's endpoints through the pinned handshake (finding: it did not), `hardening-tcp` `testTUIContactInvitationEndpoints` with the negative case (another identity at the endpoint is refused, no session); test network scenario `manual` run 2026-12-19 on built clients: 56 of 57, with the network form of the negative case: another identity at the pinned address, a2's dial fails, no session, the other identity logs the refusal ("Test-network scenarios" below); on the installed strict package (B10): 58 of 59 ("Installed-package runs" below). Open: a typed host:port connect is unpinned (decision with AT-06) |
| AT-07 private rendezvous service | `rendezvous`, `rendezvous-client`, `identity-pin` | Two NATed clients, self-hosted service, relay fallback, outage journey. Test network `nat` run 2026-12-19 on built clients: 66 of 67, on the installed strict package (B10): 69 of 70 ("Installed-package runs" below) | Service outage / plaintext / open-proxy cases are in `rendezvous`; quota exhaustion and invite revocation need explicit test IDs |
| AT-08 identity/contacts persistence | `identity-store`, `identity-startup`, `keystore`, `storage-encryption`, `secure-bytes`, `chat-contacts` | Installed restart journey, disk-full/crash, concurrent process | Concurrent-process and symlink/permission cases not asserted in `identity-store`; add before binding |
| AT-09 live text, truthful delivery | `chat-message`, `chat-outbound-queue`, `unicode`, `tui-sim-chat`, `tui-sim-message-flow`, `chat-wire-edge`, `m11-high-proto` | Installed bidirectional Unicode chat with ACK drop/duplicate injection | Terminal-injection case present in `unicode`; confirm idle and queue-cap assertions |
| AT-10 strict installed profile | `build-profile`, `mvp-gate`, `plugin-registry`, `ephemeral-integration`, `regression`, `mvp-scope` (tooling commands, headless options, core-dump policy) | Installed strict profile; reachability probes for excluded surfaces; disk-write audit | Built strict executables probed and audited (section "AT-10 measurements" below); the installed-package probe `./uv vm testnet at-10` runs on the `dist/` package in the test network (B10, 2026-12-19: 11 of 11 steps, "Installed-package runs" below; the package is UNSIGNED-DEVELOPMENT-NOT-PRODUCTION: the release packaging and the independent review remain open); the strict profile is non-dumpable (`PR_SET_DUMPABLE` 0, owner decision 2026-12-15, 6fc9e2d7; shim review open on the owner list) |
| AT-11 reproducible release | `tools-complexity`, `tools-fetch-references`, `vector-integrity` | Two clean builds, signed manifest/SBOM/NOTICE, deployment | Entirely BLOCKED on images and release tooling; `release secure-mvp` is fail-closed until then |
| AT-12 independent review | — | Human reviewer | BLOCKED (cannot be simulated) |
| AT-13 decentralized DHT | `dht`, `dht-record`, `dht-transport`, `dht-service`, `dandelion`, `peer-manager`, `dos-mitigation` | Independent multi-node network with project/private service disabled, churn/rejoin, cross-network chat | Protocol-level: forged NodeId (sender-binding drop), undialable/mismatched bootstrap keys, raw/expired/replayed Store rejection, per-connection frame and store caps, non-DHT payload termination, misconfigured identity refusal. `dht-adversarial` (6/6, 2026-12-16): Sybil flood, store cap, an 8-node ring, and one lying neighbour among two does not eclipse the target (`testEclipseResistedByHonestPath`). A bootstrap node keeps its key and shows its entry (owner decision 2026-12-16; `identity-store`, `dht-service`). Test network scenario `dht` (DNS TXT bootstrap, churn reached only through DHT presence) run 2026-12-19 on built clients: 67 of 68, on the installed strict package (B10): 70 of 71 ("Installed-package runs" below). Open finding (2026-12-16): presence records are signed, not encrypted: storers see the owner's identity key with the endpoints |
| AT-14 groups | `protocol-group`, `group-session`, `sender-keys`, `sender-keys-edge`, `chat-groups`, `tui-sim-contacts` | ≥ 3 installed verified clients on direct and relayed networks | Protocol-level: canonical roster, epoch/prev-hash binding, unverified-contact rejection. **Missing:** explicit epoch-fork/replay and removed-member-access test IDs in `chat-groups` |
| AT-15 crypto/FFI inventory | `crypto-integrity`, `codegen`, `vector-integrity`, `equivalence` | Candidate-wide inventory incl. storage/service/composed algorithms | Inventory generation is manual; BLOCKED on D06-B completion and reviewer sign-off |
| AT-16 journey matrix | `mvp-gate`, `build-profile`, `tui-sim-*`, `app-startup` | Installed manual/LAN/DHT-only/private-only/both/opt-in/services-down journeys | Journey harness written and run 2026-12-19 on built clients (`journeys`, 77 of 80: J1 first-launch egress counted from the client's first byte, J2 LAN, J3 DHT opt-in/opt-out remembered, J4 services down all pass; "Test-network scenarios" below); the same assertions on the installed strict package (B10): 80 of 83, the same three failures ("Installed-package runs" below) |

## Test-network scenarios (2026-12-19, lane B package B9, built clients)

What ran: `./uv vm testnet <scenario>` in the lane-b worktree
(`build/worktrees/lane-b`, branch `lane-b`), clients of `build/runtime/`
built by `./uv build` of 2026-12-19 14:49–14:57 UTC (**development
profile, not the installed strict package**: no row below is a pass of its
gate; the installed-package runs are B10). The image is the worktree's
`testnet-image` (`nix/vm-testnet.nix`): `dht` and `nat` (and `manual`
runs 1–6) ran on its second build (virtio console; timesyncd still on,
which they do not count), `manual` (final run 7), `lan` and `journeys` on
the final one (getty masked, timesyncd off). Each run's log is under
`build/test-tmp/goose/b9/`; its outputs were written under
`build/vm-output/testnet/<scenario>/` of that worktree, which the next
`./uv` command rotates into `build/vm-output-history/run-*/output/testnet/`
(pruned to the last 20 runs), so copies of the final runs' outputs are
kept under `build/test-tmp/goose/b9/evidence-run-1574915206/` (`dht`,
`nat` and the earlier `manual` 6, `lan` 7, `journeys` 3),
`evidence-lan-8/`, `evidence-journeys-4/` and `evidence-manual-7/`
(console and role logs, the DNS log with queries, per-client screen, raw
terminal stream, arrival timing, event log, exit status, the control
scripts and their outputs). The review of B9 (2026-12-19) found two
blocking harness defects, fixed before the final runs below: a control
script that never ran (a timeout, a VM that ended) was recorded as a
passed refusal (`expectCtlFails`; now `testnet.RefusedCtl` needs the
refusal's own text, and a script that did not run fails the step), and
the "sends nothing" counters were installed after the launches (now
before the client's start). Rules: a `check` fails the run without
stopping the scenario; anything but passed fails; the wrapper's exit
status is 1 on every run below.

| Scenario | Gate | Log | Steps | Result |
|---|---|---|---|---|
| `manual` | AT-06 | `testnet-manual-7.log` | 56 of 57 | functional: pass (pairing by invitation, both verifications, connect by fingerprint through the invitation's endpoint with DHT and rendezvous off, text both ways; then a1 restarts as another identity at the same address and a2's pinned dial by the old fingerprint fails: no session for a2, the other identity logs that it refused a connection without a contact's knock). Fails: the card is not readable on the rendered screen. **waits for A7/A10** |
| `dht` | AT-13 | `testnet-dht-1.log` | 67 of 68 | functional: pass (bootstrap entry kept across a restart, DNS TXT bootstrap, pairing, churn: reach by fingerprint only through the DHT presence record, text both ways). Fails: the card check. **waits for A7/A10** |
| `nat` | AT-07 | `testnet-nat-1.log` | 66 of 67 | functional: pass (two NATs, relay-only reach "via relay", Penumbra after a restart). Fails: the card check. **waits for A7/A10**; the card-only relay fallback behind NAT is open with A6 |
| `lan` | AT-05 | `testnet-lan-8.log` (`-6`, `-7`: the same failures, counted late) | 18 of 21 | opt-in default (no mDNS before consent, counted from a2's first byte), discovery both ways, control, opt-out without a packet: pass. Fails: the `[mDNS]` tag is cut (twice, **A10**); a1 does not drop a2 after the eviction time (**product finding: a silent peer is not evicted; lane A, new**). **waits for A10 and the eviction fix** |
| `journeys` | AT-16 | `testnet-journeys-4.log` | 77 of 80 | J1 first launch sends nothing (per-port IPv4 TCP/UDP counters installed before a1's start: 0 packets from its first byte to 30 s after a2's launch), J2 LAN opt-in/discovery/opt-out, J3 DHT opt-in bootstraps from DNS and the opt-in and opt-out are each remembered across a restart, J4 with the DNS server stopped and no DHT/LAN/rendezvous: request, acceptance, both verifications, text both ways: pass. Fails: the tag is cut (twice, **A10**) and the card is not readable (**A7/A10**). **waits for A7/A10** |

The findings and the harness/image changes are in `TESTNET.md`
("Status (2026-12-19, lane B package B9)" and "Findings"). Earlier runs
of the day (`-1`, `-2`, ...) failed on harness or image defects, each
named there; the runs in the table are the final ones (`manual` 6, `lan`
7 and `journeys` 3 were re-run after the review fix; `dht` 1 and `nat` 1
did not change). A step of a scenario is recorded passed or failed; a
check that passes silently is refused by
`tools/pkg/testnet`'s `TestScenarioChecksAreRecordedSteps`.

## Installed-package runs (2026-12-19, lane B package B10, the `dist/` package)

What ran: `./uv vm testnet <scenario>` in the lane-b worktree on the final
tree of B10, every client VM installing the `dist/` package of its target
(`linux-x86_64`, the strict profile) from the package disk with the
documented command, after the harness verified `dist/` as `./uv check
dist` does (`dist.OpenVerified`: a missing, stale or tampered `dist/`
refuses the run before any VM starts, and there is no fallback to
`build/runtime`).  The package of every run below:
`umbravox-v0.7.0-linux-x86_64-strict.tar.gz`, sha256
`6b0e115affcd9c36d8b8951083190713e301156efcd4ee41c2c96c446a5f7077`,
version line `umbravox v0.7.0 profile=strict build=standard`, run
`0f3e669241a36a2ff63dc09cee4a0862` of `a4ed9eaa` (dirty: the tree of B10),
UNSIGNED-DEVELOPMENT-NOT-PRODUCTION, recorded in `installed-package.json`
of each run; it is a development build, not a release.  Logs under
`build/test-tmp/goose/b10/`, copies of the outputs under
`build/test-tmp/goose/b10/evidence-<scenario>-<n>/` (the run numbers of
the table).  Rules as in B9: a `check` fails the run without stopping the
scenario; anything but passed fails; the wrapper's exit status is 1 on
every run with a failing step.

| Scenario | Gate | Log | Steps | Result |
|---|---|---|---|---|
| `net-smoke` | (harness) | `testnet-net-smoke-2.log` | 21 of 21 | pass (rc 0): the LANs, the NATs, the DNS server, and the package install on both client VMs |
| `at-10` | AT-10 | `testnet-at-10-9.log` | 11 of 11 | **pass on the installed strict package (rc 0)**: the 25 tooling subcommands, `release-bridge build`, `release-bridge` alone and an unknown command refused with exit 64 and the strict profile's message (`--help`, `--version`: the controls); `umbravox-headless` refuses seven malformed command lines (`--help` prints its usage); the strict headless node starts as `nobody` from the installed launcher with an empty environment, a 0600 passphrase file named in `DATA/config`, and listens; core limits 0 and 0; not dumpable (`/proc/<pid>/mem` is root's, its environment unreadable to `nobody`; a plain `nobody` process is the control); its first launch changed only `DATA` and `DATA/identity.store` on every filesystem of the VM but the pseudo-filesystems and the output share (a file under `/var/tmp` is seen: the control); exit 0 after its timeout, no runtime log; the launcher through a symbolic link gives the bundled loader no `LD_*` variable (the direct loader run honours `LD_DEBUG`: the control). The package is a development build: the release packaging and the independent review of the gate remain open |
| `manual` | AT-06 | `testnet-manual-2.log` | 58 of 59 | functional: pass, as in B9, on the strict client (the negative case included). Fails: the card is not readable on the rendered screen. **waits for A7/A10** |
| `lan` | AT-05 | `testnet-lan-2.log` | 20 of 23 | functional: pass (opt-in default counted from a2's first byte, discovery both ways, the control, opt-out without a packet). Fails: the `[mDNS]` tag is cut (twice, **A10**); a1 does not drop a2 after the eviction time (**product finding: a silent peer is not evicted; lane A**). **waits for A10 and the eviction fix** |
| `dht` | AT-13 | `testnet-dht-2.log` | 70 of 71 | functional: pass (bootstrap entry kept across a restart, DNS TXT bootstrap, pairing, churn by fingerprint through the DHT presence record, text both ways). Fails: the card check. **waits for A7/A10** |
| `nat` | AT-07 | `testnet-nat-2.log` | 69 of 70 | functional: pass (two NATs; `umbravox relay` runs on the strict package, it is not a tooling command; relay-only reach "via relay"; `relay_only = on` after a restart). Fails: the card check. **waits for A7/A10**; the card-only relay fallback behind NAT is open with A6 |
| `journeys` | AT-16 | `testnet-journeys-2.log` | 80 of 83 | J1 first-launch egress counted with the installed package, J2 LAN opt-in/discovery/opt-out, J3 DHT opt-in and opt-out remembered across restarts, J4 services down: pass, as in B9, on the strict client. Fails: the tag is cut (twice, **A10**) and the card is not readable (**A7/A10**). **waits for A7/A10** |

Coverage of the installed-package UAT rows: UAT-13 (two remote peers
discover after churn) is `dht`'s churn step (by fingerprint through the
DHT presence record; the pairing is by invitation, not by card: open with
A7/A10); UAT-19 (two NATed clients through an authorized relay) is `nat`
(the relay is started by the harness, not authorized through a quota and
a signed bootstrap: open with A6); UAT-16 (settings and routes
independently authorized; relay-only suppresses direct, LAN and DHT) is
`journeys` J1–J3 and `nat`'s relay-only restart (what each journey
claims; no separate assertion of the suppression).  **UAT-15 (card
rotate/revoke) and UAT-18 (Dandelion++) have no scenario**: lane A's
features (A7, A9); not run, not passed.

The earlier runs of B10 (`at-10` 1–8, `net-smoke` 1, `manual` 1, `lan` 1,
`dht`/`nat`/`journeys` 1) failed on the harness and image facts in
`TESTNET.md` ("Findings (B10)") or were refused because `dist/` was stale
after a tracked edit; `manual` 1 (15 of 16) and `lan` 1 (20 of 23) ran
before the Identity-menu fix of the harness.

## AT-10 measurements on the built strict executables (2026-12-15, dev VM)

Measured on `dist-newstyle/mvp-profile` (cabal flag `mvp-profile`), not on an
installed package: release packaging is blocked by design until its gates
pass, so the installed-package probe stays open.

- **CLI surface.** The strict `umbravox` refused its 25 development and
  release tooling subcommands, `release-bridge build` and an unknown command
  (27 of 27, exit 64; it had dispatched all of them before, commit
  b739fff5). The strict `umbravox-headless` refuses unknown or malformed
  options, unknown scenarios and `--peers` (commit 97313805).
- **Disk writes.** A first launch (store creation) and a second launch
  (unlock) of the strict headless node, passphrase from a 0600 file, runtime
  logging at its default: the only path the node created or changed anywhere
  in the VM was `DATA/identity.store` (mode 0600; data directory then given by `UMBRAVOX_DATA`, now `--data`) and its
  directory. The system journal also changed, written by the VM's own
  services (the node's output went to a file). Script:
  `find / -newer <marker>` over every filesystem except /proc, /sys, /dev,
  /run, /nix and the 9p shares.
- **Logs.** Runtime logging (the `debug_log` option, an environment
  variable until S2 of 2026-12-18; setting `debugLogging`)
  is off by default and off in ephemeral mode; when an operator enables it,
  it appends operational metadata (event names and fields, payload fields
  redacted) to a 0600 file. It is available in the strict profile; the
  operator who enables it accepts that metadata on disk.
- **Swap.** Long-lived key material is held in `SecureBytes` buffers,
  which are `mlock`ed and marked `MADV_DONTDUMP`, best effort: a failure
  (for example `RLIMIT_MEMLOCK`) is ignored silently. The copies made by
  `toByteString`/`withSecureKey` and the intermediates of crypto calls live
  on the GHC heap, which is neither locked nor zeroed, so on a host with
  unencrypted swap they can be paged out; hibernation writes all memory.
  The client warns about active swap only in ephemeral mode (`SwapCheck`).
  Mitigation for users: encrypted swap or none, no hibernation. The
  measuring VM had no swap device.
- **Core dumps.** Finding: the VM's core limit was unlimited and
  `core_pattern` pipes to systemd-coredump, so a crash would have written
  the process memory, keys included, to disk. Fix: the strict profile sets
  the soft and hard core-file limits to 0 at startup
  (`UmbraVox.App.CoreDump`, both executables, before any key is loaded).
  Measured: the running strict node's `/proc/<pid>/limits` shows 0 and 0;
  a SIGABRT left no core (systemd-coredump store 0 before, 0 after) while
  the development binary, the positive control, left one (0 before, 1
  after). Before the fix, only the `SecureBytes` buffers were excluded
  from a dump (`MADV_DONTDUMP`), not the GHC heap copies. Remaining:
  `prctl(PR_SET_DUMPABLE, 0)` (also refuses ptrace by the same user) is
  applied since 2026-12-15 (6fc9e2d7, hand-written shim
  `csrc/process_dumpable.c`, its review open on the owner list). Measured:
  `./uv test secure-mvp-strict` asserts `PR_GET_DUMPABLE` = 0 in the strict
  build; out of process, the strict `umbravox-headless` run as `nobody` has
  `/proc/<pid>/mem` owned by root and a second `nobody` process cannot read
  its `/proc/<pid>/environ`, while the development build, the control, is
  readable. A user with root can always read process memory.

## DHT transport and service evidence added this session (uncompiled)

The following were added to close the transport gap in DHT-NET (M24.4.4,
M24.4.1, M24.4.7). They are listed here so the candidate-bound register can
cite concrete test IDs once they pass under `./uv test secure-mvp`.

| Module | Suite | Cases |
|---|---|---|
| `UmbraVox.Network.DHT.Transport` | `dht-transport` | payload codec round-trip for every message type; chat-tagged/truncated/empty payload rejected; frame round-trip; oversized/zero length and end-of-stream rejected; empty/oversized send refused; identity binding (short secret, derived NodeId, missing/substituted key, mismatched NodeId); pooled session reused; undialable nodes never connect; stale session evicted and retried once; spoofed sender dropped and nothing recorded; store cap closes connection; non-DHT payload gets no response; misconfigured identity refused before handshake |
| `UmbraVox.Network.DHT.Service` | `dht-service` | host:port and bracketed IPv6 parsing (bare IPv6, zero/oversized/non-numeric port, empty host rejected); bootstrap spec round-trip (short/missing/non-hex/empty key rejected); fail-closed start on unparseable bootstrap list and unbindable port; identity/state binding; node spec; idempotent stop; port reuse; **real TCP loopback** Ping/Pong through Noise IK with the client's handshake key recorded |

Security-relevant decisions recorded for reviewers:

1. DHT traffic uses a dedicated TCP port (`defaultDHTPort = 7854`), separate
   from the chat listener, so a DHT client can never be handed to the chat
   handshake. This resolves the ambiguity in DHT-NET §4.3 ("existing
   Noise IK handshake") given that the chat listener performs PQXDH.
2. Bootstrap entries must carry the static key (`host:port#keyhex`); bare
   addresses are rejected because Noise IK cannot dial without the key and
   a placeholder would be an unreachable, unauthenticated entry.
3. The per-boot DHT identity is a fresh X25519 keypair whose hash *is* the
   NodeId. This preserves the M27.2.2 unlinkability goal while keeping the
   §1.7 binding; `deriveEphemeralNodeId` (salted hash of the identity key)
   is **not** usable with Noise IK and remains only on the legacy Presence
   path.
4. One request frame yields exactly one response frame. A request the DHT
   layer answers with `Nothing` (accepted Store, or policy drop) is
   acknowledged with a generic `Pong`, so the initiator never waits out its
   timeout and never learns whether a store was accepted.
5. Any undecryptable, non-DHT, or malformed frame terminates the
   connection; per-connection caps are 256 frames and 10 Stores.

## Builder VM resource override (tooling)

The image build was killed by the host OOM killer on 2026-12-04: the builder
VM is sized at 75% of `MemTotal` (18 GiB on a 23 GiB host) with no override,
and the host was swap-thrashing. `vmctl.ResolveResources` now honours
`UMBRAVOX_VM_MEM_MB` and `UMBRAVOX_VM_CORES` (floors still apply; covered by
`TestResolveResources_Env*` in `tools/pkg/vmctl`, run on the host under the
bootstrap-only Go test exception). The image build was restarted with
`UMBRAVOX_VM_MEM_MB=12288`. The restricted-network path (host netproxy
allowlist for `cache.nixos.org` and `github.com`, see
`nix/vm-builder.nix`) still needs a verification run **without**
`UMBRAVOX_BUILDER_UNRESTRICTED=1` before it can be relied upon.
