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

## Identity store passphrase (read before creating one)

In the strict MVP profile the identity and contacts live in an encrypted
store (`$UMBRAVOX_DATA/identity.store`, or `UMBRAVOX_IDENTITY_STORE`),
unlocked by a passphrase typed with no echo or read from a mode-0600 file
named by `UMBRAVOX_STORE_PASSPHRASE_FILE`.

**Known weakness (owner decision T15, 2026-12-15; threat model A02b):** the
store key is one HKDF-SHA256 of the passphrase. There is no slow key
stretching until scrypt arrives after the MVP (TODO M36E.BF.17), so anyone
who copies the store file can test passphrases offline at hash speed. The
store is only as strong as the passphrase: use at least six random diceware
words or 20 random characters, never a reused or memorable phrase. The
passphrase cannot be recovered; losing it loses the identity. The client
prints this guidance before it creates a new store, and asks for a new
store's passphrase twice: if the two entries differ it asks again, and after
three mismatches it creates nothing and stops. A passphrase file is read
once, so check its content before the first launch.

| Variable | Meaning |
|----------|---------|
| `UMBRAVOX_IDENTITY_STORE=path` | Store location (strict profile default: `$UMBRAVOX_DATA/identity.store`). |
| `UMBRAVOX_STORE_PASSPHRASE_FILE=path` | Mode-0600 file with the passphrase, for headless use; never an environment variable. |

## Opt-in network participation (development builds, M40.50)

Nothing below is enabled unless the user sets it; a bootstrap list is data,
not a trust root, and no setting is remembered yet (the settings dialog is
follow-up work).

| Variable | Meaning |
|----------|---------|
| `UMBRAVOX_DHT=1` | Start DHT participation (Noise IK node) with the app. The TUI discovery toggle starts/stops it at runtime. |
| `UMBRAVOX_DHT_BOOTSTRAP=host:port#keyhex,…` | Bootstrap nodes seeded into the routing table. Untrusted until the handshake authenticates them. |
| `UMBRAVOX_DHT_BOOTSTRAP_DNS=<domain>` | Also take bootstrap nodes from the TXT records of `_umbravox-dht.<domain>`, one `umbravox-dht=host:port#keyhex` entry per record (at most 16). Unset: nothing is queried. The record is not signed: the key in each entry stops impersonation of a listed node, but a spoofed DNS answer can point the node at other nodes, and the query tells your resolver you run UmbraVOX. A configured lookup that fails stops the DHT start. |
| `UMBRAVOX_DHT_BOOTSTRAP_NODE=1` | Run this node as a bootstrap node for others: its DHT key is kept in the encrypted identity store (a separate random key, not derived from your identity), so its entry stays the same across restarts, and it prints and logs that entry (`host:port#keyhex`, host from the first advertised endpoint) for you to publish. Such a node is recognisable across restarts; without this variable a node makes a new DHT key at every start. Needs the identity store. |
| `UMBRAVOX_ADVERTISED_ENDPOINT=host:port,…` | Reachable endpoints published in presence records and invitations. Nothing is advertised while unset. The chat listener opens only when something tells others where to reach you: an advertised endpoint, or LAN (mDNS) on; never in Penumbra. The status bar shows it (`IN ON` / `IN OFF`). |
| `UMBRAVOX_RELAYS=host:port#keyhex,…` | Relays you use to stay reachable behind NAT: the client keeps a waiting connection there for each verified contact whose invitation you imported, and your encrypted presence tells those contacts to reach you through it. The relay sees your address and when you talk with whom, never the content; the key in the entry authenticates it. At most 4. None while unset. Also Settings > Discovery > 7, which keeps them in your encrypted identity store; the variable is for this run only. In Penumbra the last relay cannot be removed, and only relays you configured are joined, never one only a contact names. |
| `umbravox relay --key-file PATH [--port N] [--host HOST]` | Public relay mode, for a server: relays for anyone who configured its entry, printed at start (`host:port#key`). Headless; it never opens your identity store, contacts or chats. Its key file is created mode 0600 and refused if others can read it. It carries strangers' traffic and sees their addresses and timing, never content. |
| `UMBRAVOX_REACH=penumbra\|dusk\|twilight` | The privacy slider, strictest first. Penumbra: contacts through relays only; nothing published to or looked up in the DHT, no mDNS, no peer exchange, no direct connection in or out, invitations without your address; it needs a relay (`UMBRAVOX_RELAYS` or a stored one): `UMBRAVOX_REACH=penumbra` without one stops the start, and a stored Penumbra without one stays Penumbra and says so; your relay sees your address and whom you talk to, your contacts do not (they reach you only through relays you configured). Until the identity-hiding handshake (step 4), a relay also learns your identity key. Dusk (default): only your contacts can connect; direct paths first, then relays. Twilight: as Dusk, plus contact requests (not built yet: others are refused). Daylight (anyone) exists only in development builds. Nothing is asked at start; DHT and LAN (mDNS) stay off until you turn them on (Settings > Discovery > 6 and 1); changing the stop turns both off, and Penumbra refuses them. The stop and both switches are kept in your encrypted identity store; the status bar shows them (`DUSK · DHT OFF · LAN OFF · IN OFF`). Also the Privacy panel (F5, a click on the status bar, or Settings > Security > c): a stop by its number (Twilight is offered once contact requests exist), DHT (d), LAN (l), the path (p: direct first with relays as backup, or direct only; kept in the store) and Go offline (o: every session and the listener closed, nothing connects, for this run). A malformed `UMBRAVOX_RELAYS` entry also stops the start. |
| `UMBRAVOX_RELAY_FOR_CONTACTS=<port>` | Relay for your verified contacts on this TCP port (only they may wait at it; anyone they gave the slot to can join them there). Offered to them in your encrypted presence with your first advertised host; it needs an advertised endpoint. It carries their traffic and sees their addresses, never content. Off while unset. Also Settings > Discovery > 8, for the session. |
| `UMBRAVOX_RENDEZVOUS=host:port` | Opt-in private rendezvous service (self-hosted or project-operated). Not part of the first MVP profile (S2, 2026-12-15); returns in R3.1. |
| `UMBRAVOX_RENDEZVOUS_NAMESPACE=name` | Record namespace expected from that service (default `rendezvous`). |

Presence is invitation-scoped: a contact can find you only after importing
the invitation v2 you sent them (`umbravox://invite#…`), and you can find
them by typing their full fingerprint into the connect prompt. The
handshake verifies the responder against that fingerprint before anything
is sent; an address never authenticates anything by itself.

## Release posture

Linux x86-64 is the approved first target. The extraction chains of owner decision D06-C (own code for AES-256-GCM and SHA-256; portable mlkem-native for ML-KEM-768; portable HACL* for the rest; each third-party one with independent oracles) are required before first production release; all twelve become our own afterwards. Additional platform lanes and remaining full-charter goals continue afterward under recovery/POST-MVP.md. Do not publish sensitive-use binaries until all selected gates pass, exact artifacts are independently reviewed and owner authorizes release. Historical research materials remain under doc/ and attic/.
