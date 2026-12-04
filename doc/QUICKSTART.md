# UmbraVOX Quickstart — recovery branch

**Research software; not a secure release.** The current executable does not implement the approved usable MVP. Read [SECURE-MVP.md](SECURE-MVP.md), [owner decisions](recovery/OWNER-DECISIONS.md), [product design](recovery/USABLE-MVP.md) and [work orders](recovery/EXECUTION-AND-ACCEPTANCE.md). Do not exchange sensitive data, expose the research listener to the Internet, or publish a production tag.

## Developer setup

Use a dedicated clean Linux checkout and the required Go 1.26 toolchain, Bash, flock, Git, tar, QEMU/KVM (`/dev/kvm` accessible), qemu-img and required disk tooling (including genext2fs where legacy path requires it). Seed acquisition may require curl/network; verify trusted seed provenance before executing. No host Nix, GHC or Cabal for application build/test. Do not run concurrent VM jobs in one checkout; wrapper lock is cooperative. See AGENTS.md and VM development docs for historical details; recovery baseline overrides older host-Nix and release instructions.

```bash
./uv help
./uv vm build-image
./uv exec -- 'true'
./uv exec -- 'false | cat'  # MUST return nonzero
./uv build
./uv test
./uv check
```

Use fresh guest evidence; retain exit status and logs. If seed, VM or toolchain unavailable, record BLOCKED rather than claiming tests passed. `./uv verify` is an additional research proof gate; proof logs do not prove the application secure. `./uv dev` is the VM development shell. `./uv test --list` lists available suites; named suites can be invoked through `./uv test NAME`. `./uv clean` removes build outputs; `./uv clean --all` is build-only, preserves user data. Protect logs and never enter real secrets in research sessions. Do not use host-direct flags or legacy flake/Nix commands as release evidence.

## Known intentionally blocked commands

`./uv test ephemeral`, `./uv test e2e`, `./uv test deferred`, `./uv check pre-release`, and `./uv release linux` are blocked until replacement gates and release packaging exist. Never override or remove the block to obtain green results. `./uv test secure-mvp` and `./uv release secure-mvp` are proposed names, not implemented commands. The fast aggregate `./uv` and current `./uv test` are development gates only, not production authorization.

## Planned user workflow (not implemented/verified)

The owner-approved MVP must provide an installed-client guide with first launch, identity creation/unlock (if durable mode selected), discoverability consent, find/add/invite, out-of-band full identity verification, authenticated chat and delivery indicators, reconnect, lock/exit and remove/reset contact. LAN and independent DHT discovery plus optional private rendezvous/live relay and protected durable identities are required. Ship documented self-hostable/project-opt-in service deployment with actual cross-network evidence and no mandatory project dependency. Group create/invite/verify/join/leave/remove/rekey and live delivery are required. Never treat discovered endpoints as verified contacts. No offline delivery, history or media in MVP. See the user journey and threat boundaries in recovery/USABLE-MVP.md. Install/update/uninstall and operator instructions become release requirements under MVP-10; do not invent commands for nonexistent runtime features.

## Release posture

Linux x86-64 is the approved first target. All twelve charter extraction chains required before first production release. Additional platform lanes and remaining full-charter goals continue afterward under recovery/POST-MVP.md. Do not publish sensitive-use binaries until all selected gates pass, exact artifacts are independently reviewed and owner authorizes release. Historical research materials remain under doc/ and attic/.
