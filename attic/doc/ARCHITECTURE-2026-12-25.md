# UmbraVOX Active Architecture

> **Owner amendment 2026-12-18 — MVP-S01–S12 and MVP-BUILD-01:** The first production MVP is Linux x86-64 terminal, live one-to-one text, locally generated identity, accepted/pinned contacts with separate optional independent verification, unified signed card/QR/link and explicit requests, reciprocal discovery, opt-in LAN/DHT, automatic permitted direct/relay, simple settings, replaceable signed bootstrap and no central registry. Normal product builds must generate validated distributables for every supported target in repository-root `dist/`, without automatically publishing. The later decisions supersede conflicting earlier first-MVP UX/authorization instructions; D06-C, prior technical/assurance rules, deferred scope and all original charter goals remain.  [Binding execution plan](../../doc/recovery/FINISH-PRODUCTION-MVP.md). Existing technical/historical content below is retained; it is not evidence of new implementation.

## Runtime Stack

```text
TUI (interactive surface)
  -> Runtime.Headless (terminal-independent runtime core)
  -> Chat session and contact flows
  -> Signal protocol state
  -> PQ wrapper
  -> Noise_IK transport
  -> TCP sockets
  -> Temporary sqlite3-backed persistence
```

## UI/Runtime Separation

- `UmbraVox.Runtime.Headless` owns runtime bootstrap and non-interactive
  execution paths.
- `UmbraVox.TUI.*` owns rendering, input handling, and menu/dialog interaction.
- Shared behavior (network, chat flow, identity/session plumbing) remains below
  the UI boundary so integration tests and VM orchestration can run without a
  terminal UI.

This boundary is intentional: feature behavior should be implemented in shared
runtime/application layers, while TUI code stays focused on presentation.

## Responsive Grid Architecture (TUI)

The active TUI uses a responsive grid layout strategy:

- Wide viewports present multi-pane composition for concurrent context (contacts,
  conversation, and status).
- Reduced viewports rebalance panes into compact/stacked layouts while
  preserving keyboard navigation.
- Modal overlays and menu flows remain consistent across breakpoints.

Responsive behavior is UI-only. Runtime, wire behavior, and assurance boundaries
are unchanged by layout mode.

## VM-First Development Model

All standard `./uv` commands (`build`, `test`, `verify`, `check`, etc.)
route through an isolated NixOS QEMU VM by default.  The host only needs
orchestration tools (QEMU, git, `./uv`) provided by `shell-minimal.nix`.
The full development toolchain (GHC 9.14, Cabal, F*, Z3, Coq, AFL++, etc.)
lives inside the VM image built from `nix/vm-image.nix`.

Host-local compile bypass is disabled. See `doc/VM-DEVELOPMENT.md` for
details.

## Release Orchestration

- Build and release orchestration uses `./uv` (a Go binary) plus shell scripts
  as a bridge layer.
- That bridge exists to keep release and readiness commands runnable while the
  long-term Haskell entrypoints are introduced.
- The migration target is phased: first mirror the current shell behavior in
  Haskell, then route wrappers through Haskell entrypoints, and only then
  retire shell-specific logic after logs, exit codes, and coverage match.
- Current docs and TODOs should be read as bridge mode, not as a completed
  Haskell orchestration migration.

## Active Modules

- `App/` -- application configuration, startup, and runtime support:
  - `App.Config` -- `AppConfig` with plugin registry, storage handles, ephemeral mode.
  - `App.Options` -- launch options: the strict configuration file (`DATA/config` or `--config`) and command switches, never environment variables (S2, 2026-12-18; replaced `App.ConfigFile` and its hash pin).
  - `App.Startup` -- identity resolution, persistence preference, disk-write guards.
  - `App.SwapCheck` -- Linux swap detection for ephemeral mode warnings.
  - `App.RuntimeLog` -- redacted runtime logging (15 sensitive fields filtered).
  - `App.Capabilities` -- the one capability table of the strict surface: what the active profile refuses (identity export/import, chat export/import, bridge, storage and plugin settings, DNS SRV, groups, rendezvous, `--ephemeral`); read by rendering and by dispatch (A2, 2026-12-19).
  - `App.Cli` -- the command line: `--data`, `--config`, `--no-config`, the option switches; refuses a flag the profile refuses when parsed; the usage and version lines.
  - `App.KnockKeys` -- the knock entries of the store's accepted contacts and the responder's knock policy: a contact's knock is required in every setting since MVP-S08 (handshake version 3, doc/recovery/HANDSHAKE-V3.md).
- `Identity/` -- the encrypted identity store and contact pins:
  - `Identity.Store` -- identity keys, contacts, DHT node secret, settings, blocked keys and the contact-card token (payload version 7).
  - `Identity.Pin` -- fingerprints and invitations.
  - `Identity.Card` -- contact cards: signed, strict, `umbravox://card#<base64url>` (doc/recovery/CONTACT-CARD.md).
- `Crypto/` and `Crypto/Signal/` implement the messaging cryptography:
  - `Crypto.SecureBytes` -- pinned, zeroed, mlock'd key buffers with C FFI.
  - `Crypto.StealthAddress` -- stealth addressing for unlinkable recipient IDs.
  - `Crypto.KeyStore` -- encrypted identity key persistence.
  - `Crypto.VRF` -- ECVRF-ED25519-SHA512 after RFC 9381; not in the MVP, and `Spec.VRF` is no proof of it.
  - `Crypto.PQWrapper` -- ML-KEM-768 + AES-256-GCM outer encryption layer.
  - `Crypto.Signal.Session` -- persistent session state serialization.
- `Network/` implements transport and discovery:
  - `Network.Transport` -- TCP transport with TLS-style framing.
  - `Network.Transport.UDP` -- UDP with sequence-number reliability.
  - `Network.Noise` -- Noise_IK authenticated key exchange.
  - `Network.MDNS` -- mDNS LAN peer discovery.
  - `Network.PeerManager` -- peer scoring and banning.
  - `Network.Dandelion` -- Dandelion++ stem/fluff privacy routing.
  - `Network.Discovery` -- unified discovery manager (mDNS, DNS SRV, the peers option, DHT; the chat-peer PEX was removed 2026-12-18, NODE-EXCHANGE.md).
  - `Network.DHT` -- Kademlia-style DHT network (6 modules):
    - `DHT.Types` -- NodeId, DHTNode, DHTMessage, DHTConfig.
    - `DHT.RoutingTable` -- k-bucket routing table with XOR distance.
    - `DHT.Store` -- distributed key-value store.
    - `DHT.Lookup` -- iterative node/value lookup.
    - `DHT.RPC` -- DHT message serialization and dispatch.
    - `DHT` (top-level) -- DHT node lifecycle and API.
  - `Network.Gossip` -- gossip protocol for presence and state sync.
  - `Network.Sync` -- state synchronization primitives.
  - `Network.Presence` -- online presence tracking.
  - `Network.RateLimit` -- per-IP rate limiting.
  - `Network.Protocol` -- P2P wire message types (handshake, data, ack, ping/pong).
- `Chat/` implements session and application messaging behavior:
  - `Chat.API` -- JSON-RPC 2.0 server for headless/programmatic access.
- `Protocol/` -- encoding and wire format:
  - `Protocol.Encoding` -- CBOR framing.
  - `Protocol.CBOR` -- CBOR serialization.
  - `Protocol.MessageFormat` -- fixed 1024-byte blocks with PKCS7 padding.
  - `Protocol.WireFormat` -- v1 wire envelope with stealth addressing and route tokens.
  - `Protocol.QRCode` -- QR code generation.
- `Plugin/` -- ephemeral-by-default plugin framework (M17):
  - `Plugin.Types` -- `PluginDef`, `PluginType`, `PluginRegistry`.
  - `Plugin.Registry` -- dependency resolution, enable/disable API, 8 persistence plugins.
- `Bridge/` -- external messaging platform bridges:
  - `Bridge.Signal/` -- Signal-compatible bridge plugin (M19).
  - `Bridge.UmbraClaw/` -- UmbraClaw bridge plugin (M25):
    - `UmbraClaw.Main` -- IPC subprocess entry.
    - `UmbraClaw.Session` -- session management.
- `Storage/` -- pluggable persistence backends:
  - `Storage.Class` -- abstract `StorageHandle` interface (15 function fields).
  - `Storage.InMemory` -- IORef-based in-memory backend (zero disk writes, ephemeral mode).
  - `Storage.Anthony` -- SQLite-backed persistence.
  - `Storage.Encryption` -- app-layer AEAD encryption for at-rest fields.
- `TUI/` provides the terminal application surface (rich text editor, markdown
  rendering, emoji picker).
- `Runtime/Headless` -- terminal-independent runtime for VM/integration testing.
- `Tools/` contains quality-gate helpers including F* verification, release
  orchestration, and VM smoke testing.
- `Economics/` -- token model stubs (deferred).
- `Consensus/` -- Ouroboros Praos adaptation stubs (deferred).
- `Version.hs` -- build version information.

## Codegen Pipeline

The codegen pipeline generates Haskell wrappers, C implementations, and FFI
bridge modules from `.spec` files:

```text
app/codegen/Specs/*.spec
  -> app/codegen/CodeGen.hs
  -> src/UmbraVox/Crypto/Generated/*.hs   (Haskell wrappers)
  -> csrc/generated/*.c                    (C implementations)
  -> src/UmbraVox/Crypto/Generated/FFI/*.hs (FFI bridge)
```

18 `.spec` files cover all supported primitives. Generated C implementations
contain real algorithmic code (NIST constants, round functions, helper macros).
Generated FFI wrappers delegate to C link probes and then to the handwritten
Haskell reference implementations. Differential testing validates parity.

## Encrypted Envelope and Stealth Addressing

The v1 wire format (M23.1.1) replaces cleartext source/destination IDs with
stealth addressing and HKDF-derived route tokens:

- Sender identity is inside the encrypted payload.
- Route tokens are opaque session routing identifiers with channel + identity binding.
- Dandelion++ relays swap tokens without decrypting the inner envelope.
- Envelope AEAD uses ChaCha20-Poly1305 for data messages and HMAC for handshake.

See `attic/doc/ENCRYPTED-ENVELOPE-DESIGN.md` for the full design.

## Differential Testing

Multi-oracle differential testing validates that the active Haskell crypto
implementations produce correct output for all supported primitives:

- 10 primitive suites test against RFC/NIST vectors (SHA-256, SHA-512, SHA-3,
  HMAC, HKDF, X25519, Ed25519, AES-GCM, ChaCha20-Poly1305, Poly1305).
- 4 negative suites verify fail-closed rejection (wrong key, bitflip,
  truncated ciphertext, Ed25519 malleability).
- 8 metamorphic suites check self-consistency properties (AEAD roundtrip,
  sign-verify, commutativity, determinism, avalanche).

These suites are the `differential-oracle` group. All but `differential-kyber`
(red until the trace generator is corrected, M13) are part of the required
test group (`test/shards.txt`).

## Test Architecture

- `test/Main.hs` exposes tiered suite entrypoints.
- `required` is the fast messaging gate.
- `deferred` keeps preserved blockchain/economics/storage suites explicit but separate.
- `soak` is intentionally outside the fast gate.

## Legacy Design Archive

The broader long-term design and hardening documents now live in
`attic/doc-legacy-2026-04-28/`.
