# MVP-00 — Threat Model, Attack Ledger and Candidate-Bound Evidence

> **Owner amendment 2026-12-18 — MVP-S01–S12 and MVP-BUILD-01:** Apply new threats and mitigations in FINISH-PRODUCTION-MVP.md §§4–9/11/15: contact-state confusion, reciprocal capability leakage, card first-contact/relay abuse, manifest signer trust, strict consent/lock/migration, no project dependency and dist/ provenance. New threat rows must be mapped to candidate-bound UAT and independent review; prior attack ledger is retained. [Binding execution plan](FINISH-PRODUCTION-MVP.md). Existing technical/historical content below is retained; it is not evidence of new implementation.

Status: **living document**. Every entry is tied to the work order that owns
it and to the concrete test or gate that produces evidence. Nothing in this
file is assurance by itself; a claim without a passing gate is BLOCKED.

Owner decisions D01–D11 are approved and are not reopened here. Technical
decisions T01–T08 remain OPEN until the measured evidence listed in
`OWNER-DECISIONS.md` exists.

## 1. Scope and trust boundaries

The production MVP is a Linux x86-64 TUI client with:

| Capability | Decision | Trust boundary |
|---|---|---|
| Encrypted persistent identity + accepted/pinned contacts; separate independently verified flag | D03-B, MVP-S01/S05/S06 | Device storage; passphrase; out-of-band fingerprint comparison |
| Live 1:1 text, memory-only (groups after first MVP) | D04-A, S1, MVP-S12 | Session memory; no history at rest |
| LAN discovery (mDNS/DNS-SD) | D01-C+, D02-B | Untrusted LAN; opt-in; source of endpoint hints only |
| Decentralized DHT discovery | D01-C+ | Untrusted peers; authenticated records; opaque lookup keys |
| Private rendezvous (self-hosted or project opt-in, R3.1 after MVP) | D05-B, S2 | Untrusted service; invitation capability; opaque records |
| Live relay fallback | D01-C+ | Authorized relay; opaque ciphertext; no offline mailbox |
| Charter crypto extraction | D06-C (2026-12-15, supersedes D06-B for the MVP) | Build-time gate; own chains for AES-256-GCM, SHA-256 (VRF unreachable, scrypt after the MVP: T14, T15); portable mlkem-native for ML-KEM-768 (T13, correctness tested, not proved); portable HACL* only, with independent oracles, for the rest until own extraction reaches parity after the MVP; no other third-party production crypto |

Non-goals for the MVP (excluded by MVP-03): peer exchange, offline mailbox,
external bridge plugins, message history, portable export, attachments/media,
location/image/file sharing.

## 2. Assets

- Long-term identity keys (Ed25519 + X25519) — compromise impersonates the
  user permanently.
- Passphrase and derived store key — compromise decrypts identity/contacts.
- Contact pins (full fingerprints) — compromise enables silent MITM.
- Session/ratchet state — compromise of memory affects live sessions only;
  no ratchet state is persisted (D04-A).
- Roster update signing keys and SenderKeys chains — compromise of a member
  key affects that member's group sends until rekey/revocation.
- Rendezvous/DHT capability values — disclosure lets an attacker read or
  overwrite one invitation slot.
- Metadata: IP/port, timing, packet sizes. Discovery broadcasts an ephemeral
  per-boot ID, not a stable fingerprint.

## 3. Attack ledger

Each row names the threat, the control, and the evidence that must exist.
"Gate" refers to a command that must pass; "test" refers to a suite in
`./uv test secure-mvp` (or the named suite).

| ID | Threat | Control | Evidence | Status |
|---|---|---|---|---|
| A01 | Identity store ciphertext tampering / truncation | AES-256-GCM with AAD, strict envelope parser, size bounds | `identity-store` (tamper/truncate/oversize) | Implemented, test pending VM |
| A02 | Wrong passphrase oracle | No plaintext marker; GCM tag is the only signal | `identity-store` (wrong passphrase) | Implemented, test pending VM |
| A02b | Offline guessing of the passphrase from a copied store file | **Weak in the MVP (owner decision T15, 2026-12-15):** the wrapping key is one HKDF-SHA256 of the passphrase, with no work factor; a stolen store file can be attacked at HMAC-SHA256 speed. Mitigation in the MVP: passphrase guidance in the create/unlock dialogs and the documentation (TODO M36E.10) and, since 2026-12-19 (REV-D2, A4), the passphrase policy of `UmbraVox/Identity/Passphrase.hs`: a new store refuses an entry below an estimated 60 bits, a common password or an obvious pattern, on the prompt and from the passphrase file; the estimate counts a word in every script as one word (review B1, 2026-12-19: by byte class alone an accented four-word phrase passed at the prompt with 66 bits and a twelve-byte non-ASCII word from a file with "84"); a generated passphrase (eight words of the BIP39 list, 88 bits) is offered instead. **Residual (T15, recorded by REV-D2):** the derivation is unchanged, so a passphrase that passes is still guessable offline at hash speed (about a thousand million guesses per second on one GPU: 60 bits is about thirty years on one device); the estimate is a heuristic floor against the obvious choices, not a measure (a sentence from a book passes it); an existing store's passphrase is never judged again. Closed after the MVP by scrypt with a store migration (M36E.BF.17) | `identity-store` (key derivation is the documented HKDF; policy suite `identity-startup`: estimate, generated passphrase, prompt, file) | **Accepted known weakness for the MVP** |
| A03 | Plaintext secret on disk | Secrets only inside AEAD payload; 0600 file, 0700 dir; atomic write | `identity-store` (noPlaintext, mode) | Implemented, test pending VM |
| A04 | Identity substitution / pin mismatch | Fingerprint = SHA-256(domain ‖ Ed ‖ X); constant-time compare; hard-fail on change | `identity-pin`, `identity-store` | Implemented, test pending VM |
| A05 | Invitation forgery / tamper | Ed25519-signed canonical invitation; strict decoder | `identity-pin` (tamper/bad name/URI) | Implemented, test pending VM |
| A06 | Contact-list poisoning / silent pin replacement | Contacts keyed by fingerprint; duplicates rejected; verification explicit | `chat-contacts` | Implemented, test pending VM |
| A07 | mDNS name harvesting | No display name broadcast; ephemeral HKDF id | `mdns` (no-name, ephemeral id) | Implemented, test pending VM |
| A08 | mDNS parser memory exhaustion / pointer loops | Packet ≤1500, bounded counts, backwards-only pointers, 128-jump budget | `mdns` (compression bounds, malformed) | Implemented, test pending VM |
| A09 | Spoofed/ambiguous DNS-SD announcements | Exactly one PTR/SRV/TXT instance, one `id=` key, port bounds | `mdns` (ambiguous, bad TXT) | Implemented, test pending VM |
| A10 | DHT record forgery | Ed25519-signed canonical record; namespace/TTL/freshness bounds | `dht-record` (bad signature, tamper) | Implemented, test pending VM |
| A11 | DHT replay / stale record | Strictly monotonic timestamps + nonce set, bounded window | `dht-record` (replay window, DHT replay) | Implemented, test pending VM |
| A12 | DHT lookup-key enumeration / fingerprint correlation | Opaque key SHA-256(domain ‖ ns ‖ capability) | `dht-record` (lookup key) | Implemented, test pending VM |
| A13 | Raw/unsigned value stored in DHT | Store RPC accepts only signed, fresh, non-replayed records | `dht-record` (raw rejected), `dht` | Implemented, test pending VM |
| A14 | Group roster forgery / cross-group substitution | Update bound to group id, epoch, prev hash, signer, roster | `protocol-group` (bad sig, cross-group) | Implemented, test pending VM |
| A15 | Group epoch fork / replay | Strict epoch+1, previous-hash equality, fail-closed | `protocol-group` (fork, replay) | Implemented, test pending VM |
| A16 | Unauthorized membership change / owner removal | Role rules; ≥1 owner; self-leave only for Member | `protocol-group` (roles, remove last owner) | Implemented, test pending VM |
| A17 | Member key substitution without re-verification | Roster identity/key consistency check | `protocol-group` (key substitution) | Implemented, test pending VM |
| A18 | SenderKeys distribution cross-group/epoch/roster | Context-bound sender id; plaintext context prefix verified | `group-session` (cross-context, wrong epoch) | Implemented, test pending VM |
| A19 | Removed member sending with old session | Epoch/roster binding + roster authorization at decrypt | `group-session` (removed member) | Implemented, test pending VM |
| A20 | Rendezvous record forgery/namespace confusion | Signed record, namespace must equal service namespace | `rendezvous` (bad signature, wrong namespace) | Implemented, test pending VM |
| A21 | Rendezvous replay | Replay window shared with DHT record layer | `rendezvous` (replay) | Implemented, test pending VM |
| A22 | Rendezvous enumeration / quota exhaustion | Opaque capability key, bounded keys/records, per-source rate limit | `rendezvous` (quota, rate limit, unknown key) | Implemented, test pending VM |
| A23 | Strict-profile feature reachability | Runtime config gate + compile-time plugin gating | `build-profile`, `mvp-gate` | Implemented, test pending VM |
| A24 | Downgrade to unverified trust mode | Strict profile rejects Swing/Promiscuous | `mvp-gate` | Implemented, test pending VM |
| A25 | Interim/unsupported production crypto | D06-C gate: own chains × 5 stages (AES-256-GCM, SHA-256); no reachable VRF (T14); HACL* rows portable-only with a non-HACL* oracle and the T10 ledger entry; ML-KEM-768 on portable mlkem-native with PQClean and Haskell oracles and its ledger entries (T13: functional correctness by testing only, a weaker category stated as such); all 12 own after the MVP | `./uv check`, F*/Coq evidence | **BLOCKED** — mlkem-native is the ML-KEM-768 runtime (2026-12-15, 3fd4c5d6: oracle and Wycheproof suites and the ISA rule pass; clean full ./uv test and the T13.1 entry review open, M36E.8); Ed25519 on the Haskell reference; ChaCha20-Poly1305 off EverCrypt since M36E.3 (portable HACL*); stage 5 open for every chain |
| A26 | Proof/implementation drift | Shared specs, generated C, differential oracles | `differential-oracle`, `./uv check` | Partial; D06-B pending |
| A27 | Build/test outside VM / host store pollution | `./uv` VM-first enforcement; preflight logging | `./uv build`, `./uv test` logs | Enforced |
| A28 | Release without independent review | AT-12 gate; AI cannot simulate review | `./uv release` (BLOCKED) | Enforced fail-closed |
| A29 | Metadata leakage via discovery/services | Ephemeral IDs, opaque keys, no display names | `mdns`, `dht-record`, docs | Partial; T03/T04 open |
| A30 | DoS via unbounded group/roster/message state | 64-member cap, 64 KiB message cap, bounded codecs | `protocol-group`, `group-session` | Implemented, test pending VM |
| A31 | Rendezvous service returns poisoned records | Client re-verifies every record (signature, namespace, freshness); invalid records dropped, not fatal | `rendezvous-client` (verified records, tamper) | Implemented, test pending VM |
| A32 | Unverified or key-substituted contact enters a group | Only verified contacts become members; keys must hash to the pinned fingerprint | `chat-groups` (unverified rejected, key consistency) | Implemented, test pending VM |
| A33 | Passphrase leakage (echo, environment, world-readable file, the generated passphrase shown on the terminal) | No-echo prompt (the locked screen shows dots only), no passphrase env var, 0600 passphrase file only for headless; a generated passphrase is shown once before the store exists so the user can write it down (never written to a file, never on the clipboard) and typed back with no echo; what is said at the prompt never repeats a typed entry (suite `identity-startup` checks the said lines) | startup tests + code review | Implemented; the shown phrase stays in the terminal's scrollback: residual, told to the user |
| A34 | Sybil: DHT node claims a NodeId that is not the hash of its Noise handshake key | NodeId↔key binding enforced on every authenticated message (dropped, nothing recorded); bootstrap entries must carry the key and are undialable without it | `dht-record` (binding), `dht-transport` (undialable nodes), `dht-adversarial` (48-identity Sybil flood) | Implemented, test pending VM |
| A35 | Eclipse by a lying or sole bootstrap neighbour (filtered FIND_NODE replies) | Requires several independent bootstrap entries and the PeerManager source-diversity floor; the failure mode is asserted explicitly | `dht-adversarial` (lying neighbour eclipses; honest path succeeds) | Partially mitigated — diversity floor not yet applied to DHT bootstrap selection (gap 7) |
| A36 | Memory exhaustion via routing-table or value-store flood | 256 buckets × (k entries + k replacements) bound; store cap 10,000 (full store retains nothing); per-connection frame (256) and Store (10) caps; global inbound cap | `dht-adversarial` (5,000-node flood, store cap), `dht-transport` (store cap) | Implemented, test pending VM |
| A37 | Connection abuse on the DHT listener: handshake floods, non-DHT frames, stale sessions | Noise IK must complete before any frame is processed; inbound cap 128; undecryptable/non-DHT frame terminates the connection; lockstep one response per request with timeout; failed sessions evicted | `dht-transport`, `dht-service` (real TCP loopback) | Implemented, test pending VM |
| A38 | Store-acceptance oracle (initiator learns whether a record was kept) | Generic `Pong` acknowledgement identical for accepted, rejected and policy-dropped requests; acceptance visible only through the capability-gated lookup | `dht-transport` (Store acknowledged identically) | Implemented, test pending VM |
| A39 | DHT presence linkability to long-term identity across sessions | Fresh per-boot Noise identity whose hash is the NodeId; long-term identity keys never appear on the DHT wire | `dht-service` (identity generated per start) | Implemented, test pending VM |
| A40 | Compiler-emitted AVX in baseline code: the binary executes instructions the CPU lacks and crashes with SIGILL (availability loss on every x86-64 CPU without AVX; observed on the build host) | Package cc-options fixed at the SSE4.2 baseline; since M36E.3 (2026-12-15) no object contains AVX or executes cpuid (the three per-unit AVX2 files and the EverCrypt dispatch behind its cpuid/XCR0 gate are removed); the Vale AES-GCM assembly is removed (M40.87); `./uv check isa-baseline` scans every built object whose source is in the tree and the linked executables, and fails if VEX or cpuid appears in any object or an executable holds the removed AES-NI AES-GCM, EverCrypt or SIMD-unit code | `isa-baseline` gate (object scan); `hkdf`, `random`, `x3dh`, `chacha20`, `poly1305`, `keccak` suites pass on the AVX-less host (M40.47) | Implemented, verified in VM 2026-12-04; gate extended to the executables and re-run 2026-12-13 (M40.87: 428 objects, 9 executables) |
| A41 | Stale verified code: GHC's mtime-only recompilation check for C sources keeps objects compiled under previous cc-options in the persistent cache, so a reviewed fix is absent from the binary while the build reports success (assurance integrity) | `vm-init` hashes the flag-bearing cabal stanzas and touches `csrc/` when they change (`syncCSourceFlags`, unit-tested); the ISA gate inspects the actual objects, not the sources | M40.46 flags alone had no effect on the cached build; M40.47 rebuild changed 20 AVX-carrying objects to the 4-object allowlist | Implemented, verified in VM 2026-12-04 |
| A42 | Endpoint substitution at connect time: a presence record, invitation hint or DNS answer points the initiator at an attacker who presents a self-consistent PQXDH bundle; the initiator verified the bundle only against itself and would complete a session with the wrong identity while the user believed it was the contact | `handshakeInitiatorPinned` compares the bundle identity fingerprint with the contact pin before anything is sent and aborts on mismatch; `connectToContact` requires a verified contact and always pins | `tui-handshake-edge` (pinned mismatch aborts with the pinned-contact error before any key exchange; correct pin completes both sides); `tui-sim-invitation` (journey) | Implemented M40.50, verified in the dev VM 2026-12-04; the AES-GCM block of the build host was removed in M40.87; the round trip was not re-run on its own under M40.87 |
| A43 | Presence slot disclosure or substitution: the invitation-scoped capability is altered in transit, or a record under the slot is replaced by another owner | Capability is inside the signed invitation body (v2); record owner pinned to the contact's Ed25519 key on resolution; lookup key is `SHA-256(domain ‖ ns ‖ capability)`; nothing derived from a fingerprint is a lookup key | `identity-pin` (tampered/truncated capability rejected), `identity-store` (capability roundtrip, 16-byte rejected), `presence-sync` (owner pin rejects substituted record on both legs; unknown slot unresolved) | Implemented M40.50, verified in the dev VM 2026-12-04 (`identity-pin`, `presence-sync` green); store persistence case no longer blocked by AES-GCM availability (M40.87); not re-run on its own under M40.87 |
| A44 | Production timing side channel via reference primitives: ML-KEM, AES-256 block and Ed25519 point arithmetic exist only as variable-time pure Haskell; the generated FFI bridges for them are link-probe stubs that call the reference | Direct reference calls removed from `Handshake`/`PQXDH`/`Registration` (they go through the generated seam); WARNING pragmas on every reference entry point; D06-B extraction (M36B.9/.10/.12) replaces the stubs; release gate blocks on reference reachability | `./uv check assurance`, MVP-CR-03 call-graph review; gap 8 for the AES-GCM variant: its runtime path is the extracted verified C since M40.87 | OPEN — ML-KEM-768 runs mlkem-native (T13) and Ed25519 runs `Hacl_Ed25519` (M36E.1, 2026-12-15; `./uv check mvp-reachability` fails if a shipped executable imports the Ed25519 or X25519 reference); the AES-256 block function still runs the reference; the Noise handshake hash and safety numbers, which called the Haskell SHA-256/HMAC/HKDF on public data, use the generated bindings since 2026-12-15; `./uv check mvp-reachability` fails if a shipped executable imports the Ed25519, X25519, SHA-256, HMAC, HKDF or ML-KEM reference (the ML-KEM key types moved to `UmbraVox.Crypto.MLKEM.Types`) |
| A45 | Misconfigured network inputs never fail closed: `getAddrInfo` accepted port `"99999"` and bound the wrapped port; `DHT.Service.parseHostPort` rejected every bracketed IPv6 bootstrap node, pushing operators toward plaintext/legacy paths | `Transport.listenOn` raises for ports outside 1..65535 before binding; the bare-IPv6 guard applies to the bracket-stripped host only | `dht-service` (lifecycle: out-of-range port refused; `testHostPort`/`testBootstrapSpec` IPv6) | Implemented M40.52/M40.53, verified in the dev VM 2026-12-04 |
| A46 | A stalled or prompt remote endpoint hangs the Signal bridge indefinitely, or its first message is lost: the WebSocket client read the HTTP upgrade response with a single `recv` and dropped any frame bytes that arrived with it, and had no bound on connect, upgrade or receive; a declared 64-bit frame length was turned into an `Int` without a range check | `connectSignalWSPath` reads only to the end of the headers and keeps the excess in a pending buffer the frame reader drains first; connect, upgrade and both provisioning receives are bounded (`connectTimeoutUs`, `wsHandshakeTimeoutUs`, `provisioningUuidTimeoutUs`, `provisioningMessageTimeoutUs`); lengths above `maxWSFrameBytes` are rejected; ordinary network failures surface as `Left` | `bridge-signal-registration` (loopback provisioning with separate, coalesced and split first-frame delivery, each under a 60 s bound) | Implemented M40.61, verified in the dev VM 2026-12-04: `bridge-signal-registration` 6/6, all three delivery patterns complete inside the bound |
| A47 | Rollback of the identity store: someone with write access to the file puts back an older genuine copy (for example one with the DHT switch on, a wider request setting, a removed contact or older relays); AES-256-GCM authenticates a copy, not that it is the newest (security review 2026-12-17, L5) | None in the MVP: no outside state to compare with (a counter would need a second place the attacker cannot also roll back). The stored settings are applied with the same checks as a fresh choice (relay-only refuses DHT and LAN, an unreadable value gives requests none and relay-only off; a stop an earlier version stored is migrated as the two settings, MVP-S08), so a rollback can only bring back a state the user once chose. The status bar shows the two settings and both switches at start | `privacy-switches` (stored values applied through the same checks; the stop migration, testMigration) | **Accepted known limitation (owner decision 2026-12-18)**; post-MVP option: a monotonic counter kept outside the file (OS keyring or hardware) |
| A48 | Knock replayed to another address (handshake v3, A-2): inside the ±10 minute window, a first message captured on one path and sent to another address of the responder before the original arrives gets a reply | The reply is encrypted to the original initiator's ephemeral key (unreadable to the replayer); a knock is accepted once per process (replay cache, 4096 entries, full means refused) and never from before the process started; outside the window it is refused | `knock` (replayed first message gets no second reply, a knock older than the start refused, window edges) | **Residual (owner decision 2026-12-18, option A)**: the reply confirms that the address is the responder's to whoever captured the knock |
| A49 | Later compromise links recorded knocks (A-3): whoever later learns either identity secret (and the capability, where one is mixed in) can recompute the pair key and link every recorded knock of that pair | Keys are per pair and per salt; nothing in a knock names either side to anyone else | `knock` (pair key against the reference, salt separates keys) | **Residual (owner decision 2026-12-18)**; post-MVP: stateful knock keys that change after use |
| A50 | Quantum adversary links knocks (A-4): the pair key rests on X25519; an adversary that can compute discrete logs and knows both public keys can link knocks made with the empty salt | The capability salt: an initiator that holds the capability the responder issued mixes it in, so linking also needs the capability | `knock` (capability-salted knock opens with that key only) | **Residual (owner decision 2026-12-18)**; post-MVP: a post-quantum pair secret for the knock |
| A51 | Removed contact (A-8): a contact the user removed keeps knocking | Its knock keys are pruned with the contact list; the responder closes without a byte, which looks the same as an offline peer | `knock` (a stranger gets zero bytes) | **Accepted (owner decision 2026-12-18)**: silence is not distinguishable from offline, by design |
| A52 | Configuration tampering (S2): another local user or a process outside the user's account rewrites the launch options (adds a relay or a bootstrap node, turns on the DHT or the debug log, points the store elsewhere), or an environment variable set by a parent process changes them unseen | Options come only from the configuration file and switches, never the environment; a file owned by another user or writable by group or others is refused, and so is an unknown key, a key twice, a malformed line or a bad value (the old file fell back to defaults in silence); `config init` writes mode 0600 and never over a file; the old hash pin, kept in the file it checked, is removed and its key refused | `options` (strict parser, unsafe file, missing named file, config init mode and overwrite, no `UMBRAVOX_` environment read in `src` or `app/umbravox`) | **Mitigated** for other accounts; a process running as the user can still edit the file, as it can the program itself (not addressed by this control) |
| A53 | Contact card leaked or forwarded (CONTACT-CARD.md): anyone holding it can knock on a user with requests set to card | A card yields a request, never a session; the user accepts or blocks; a new card revokes the old token; blocking is by key | `knock` testRevokedCardRefused, testCardKnockCompletes; `contact-card` (signature with domain label, strict decoding); `hardening-tcp` testCardRequestInTwilight (a card holder is a request, a stranger is refused, turning requests off closes it), testRequestBlocked (a blocked key is refused again with the card), testCardRequestAccepted | **Built and tested 2026-12-18** (card knock, requests, block, new card, Add contact with a card); the independent review is open (owner) |
| A54 | A setting that reveals the user's identity keys to anyone who connects, scanners included (Daylight and Glare did) | **Removed by MVP-S08 (2026-12-18):** handshake version 3 requires a contact's or the card's knock in every setting, so no setting, configuration line or switch gives a byte without one; a stored daylight or glare migrates to requests none, with a notice | `knock` (zero bytes without a knock); `hardening-tcp` testTrustOnFirstUse (a typed address that is no contact's is refused with requests none and with requests card), testUnknownPeerRefusedByDefault; `mvp-scope` testConnectionModes (no setting for anyone or nearby) | **Closed 2026-12-18 (MVP-S08)** |
| A55 | Request flooding: many identities or connections fill the request table or memory | 16 pending requests, 8 held messages each, 10 minutes per request, the per-address and connection limits; a separate pool for unknown peers (T1/P3 rest) | `hardening-tcp` testCardRequestAccepted (8 held of 10 sent, the request out of the session list); `tui-sim-dialogs` testRequestLimit (16 wait, the 17th is refused and closed); the one-per-key check is in the listener (requestDecision), not tested on its own | **Open**: limits built and tested 2026-12-18; the separate pool for unknown peers (T1/P3 rest) remains |
| A56 | Glare: any stranger gets a chat session unasked | **Removed by MVP-S08 (2026-12-18):** Glare and Daylight no longer exist; the two settings (requests none/card, relay-only) take a stranger only as a request knocked with the card, answered explicitly, and a stored Glare or Daylight migrates to requests none with a one-time notice | `hardening-tcp` testTrustOnFirstUse (a stranger's typed address is refused with requests none and with requests card: no request, no session), testCardRequestAccepted; `privacy-switches` testMigration (stored daylight and glare -> none, with the notice); `tui-sim-dialogs` testSettingsPrivacyPanel (no stop named, no y/N path); `mvp-scope` testConnectionModes; `mvp-gate` (every combination passes) | **Closed 2026-12-18 (MVP-S08)**; first removed as an auto-accept by MVP-S04 |
| A57 | First contact by card is authenticated only by the card; an attacker holding a forged card is pinned. Trust on first use at a typed address (pinned by the network path) no longer exists: since handshake version 3 a typed address that is no contact's endpoint is refused in every setting (MVP-S08 removed the stops that answered it), and the dialer-side TOFU code path is unreachable with the shipped peers | Marked UNVERIFIED until the fingerprint is compared out of band; another key at a contact's address never answers (its knock cannot be opened), and the library-level pin check refuses a wrong key with a warning, never replaces it | `hardening-tcp` testTrustOnFirstUse (a typed address that is no contact's: refused with requests none and card, no request, no session, nothing pinned), testCardRequestAccepted (the card path: stored PENDING with the token, marked `[?]`, no file, Verify refused while pending, mark gone after the peer accepts and Verify), testKeyChangeRefused (another key at a contact's address: the dial fails, no session, not stored); `tui-handshake-edge` (the explicit pin check against a wrong key) | **Built and tested 2026-12-18**; the independent review is open (owner) |
| A58 | Node exchange used to poison or eclipse a routing table, or to make clients dial chosen addresses | A sample holds at most 16 nodes, one per requester per 60 s (1024 requesters remembered, then refused); a received node enters the table only after it answers a Noise IK ping as the key whose SHA-256 is its ID; a full bucket keeps its live nodes; a loopback node is taken only from a loopback responder; a dialable node replaces an addressless inbound entry, so fresh-key connections cannot fill a bucket. Lookups follow FindNode replies to any address, as in any Kademlia; each round asks 3 peers | `node-exchange` (bad key, silent, impostor, loopback and own entries; the limiter; the bucket preference; three live nodes); `dht-adversarial` | **Built and tested 2026-12-18**; the independent review is open (owner) |
| A59 | A stored but not accepted identity (imported card, invitation, TOFU pin, legacy unverified row) treated as a contact: knocks, inbound acceptance, presence publication under a legacy capability, relay parking (findings WF-03/WF-04) | Store v8 relationship state; every contact path (knock entries and targets, listener, presence, parking, relay notice, verify) reads accepted contacts only; a pending row is refused inbound like a stranger; verify refuses a pending row; v1–7 migrate verified → accepted, unverified → pending | `hardening-tcp` testPendingRowNotAContact, testPendingRowPublishesNothing, testTrustOnFirstUse, testCardRequestInTwilight; `identity-store` (v8 round trip, migration, pending refused for verify/capability, block removes the row) | **Built and tested 2026-12-18**; T01 review of store v8 and the migration, and the independent review, open (owner) |
| A60 | Forged or replayed acceptance notice (UVRA) promotes a pending row or installs an attacker's capability | Accepted only inside an authenticated session whose peer key is pinned to the stored row; promotes only that peer's own pending row; capability exactly 32 bytes; a blocked identity cannot be accepted; a replay inside the session can only re-assert the same peer's capability | `hardening-tcp` testCardRequestAccepted (both sides accepted, capabilities exchanged, neither verified), testAcceptNoticeOnRequestIgnored (a UVRA sent on a card-request session is refused, nothing promoted); `identity-pin` testAcceptNotice (exact 38 bytes; 31/33-byte capability, truncated, extended, tag-only and shifted forms refused; not parsed as relay notice or session start) | **Built 2026-12-18; new wire value open for T01/T03 review before wire freeze**; blocked-identity case covered by the store (`StoreBlockedContact`), not yet by a network test |
| A61 | An excluded capability of the strict profile reached by a secondary route (a dialog shortcut, a mouse button, a menu index stored before an update, a settings key on another tab, a command-line flag, a configuration key): private identity export or import, the Signal bridge, storage or plugin preferences, DNS SRV discovery, groups, the rendezvous service (findings R02, R04 of the v0.7.0 review) | One capability table (`App/Capabilities.hs`, compile-time per profile) is read by rendering and by dispatch: the menus, Help, About and the Preferences tabs list only what it allows, and the dispatcher refuses a command again before it runs; the CLI refuses `--ephemeral` and `--enable-plugin` when parsed and the configuration parser refuses the rendezvous keys from the file and as switches | `mvp-scope` in both profiles: testCapabilityTable, testMenuEntriesAgree, testIdentityExportRefused (dispatcher and keys dialog), testKeysDialogActions, testBridgeRefused, testStorageAndPluginSettingsRefused (registry, preference and DB flags unchanged), testSettingsTabs, testHelpAndAboutClaims, testDNSDiscoveryRefused, testCliFlags, testOptionKeys |
| A62 | A lock (WF-09, UAT-23) or Quit that leaves something running or held: a listener, a DHT node, a relay worker, a dial or handshake in flight that registers after the lock, a session, a pending request, a late callback of a pre-lock thread changing state or showing text after the unlock; the identity keys, the store passphrase or ratchet keys staying in memory; a wrong passphrase unlocking; the unlock turning on what was off (inbound, DHT, LAN, relay); Go offline conflated with the lock; a Reset (regenerated identity) run without re-authentication or not reaching the store; the runtime log holding the passphrase, a key or a message body | **Built 2026-12-19 (A3):** Lock (Ctrl+L, F3 > Lock, Privacy panel x) is its own state beside Go offline: the flag and a lock generation are set first; the one teardown of `App.Shutdown` (listener, DHT, presence, mDNS, relay runtime and parking, dials, sessions, requests) and `releaseSecrets` (identity private keys and the store with its passphrase zeroed where the type allows, every session's ratchet keys, knock cache, contacts, offers, decoys, groups) run for the lock, Quit (TUI) and the headless exit; every dial, handshake and relay circuit reads the generation at its start and is refused where it registers (`refuseStale`: transport closed, `session.refused reason=lock`, no state change, no UI event); the locked screen shows nothing of the conversations and offers Unlock and Quit only; the unlock reopens the store through the store's own unlock path (never a creation), a wrong passphrase changes nothing, the right one re-reads the stored settings and switches and restarts only what they allow, offline kept; the dispatcher refuses every command but Quit and Lock while locked; Reset asks for the passphrase (checked on a separate store handle) and writes the new identity to the store. Residual: memory clearing is best effort (heap copies, swap, core dumps, scrollback outside our control; doc/QUICKSTART.md "Lock, unlock and quit"); a development build without a store refuses to lock | `lock-workflow` (testLockClosesEverything: port refuses, peer session ended, request, dial, worker and DHT gone, identity, store, contacts, keys released, one generation; testLateCallbackRefused: StaleWork before and after the unlock; testWrongThenRightPassphrase; testOfflineStaysOffline; testQuitRunsTeardown; testRuntimeLogHasNoSecrets; testCommandsRefusedWhileLocked; testLockReachable; testLockWithoutUsableStore) |
| A63 | A wrong passphrase handled as if the store were lost: an automatic reset or a new identity generated over an existing store, a message that suggests deleting the store or resetting the identity, or a wrong entry that changes the store | Built 2026-12-19 (A4, REV-D2): at the start a wrong passphrase changes nothing and is asked again (three entries at the prompt); the message states that nothing was changed and that there is no reset; a passphrase file or a headless node stops with the same message; the locked screen says the same and keeps the prompt; a new identity is generated only when no store file exists (`createStore` after `doesFileExist`), and an empty entry on an existing store is a refused entry, never a creation | suite `identity-startup` (`testWrongPassphraseRetry`: the store bytes are unchanged after wrong entries and after a refused start, the unlocked identity is the store's), `lock-workflow` (`testWrongThenRightPassphrase`) | Implemented |
| A64 | A holder of a contact card (it may be forwarded) finds where its owner is: the card reach record (WF-06, review R03; CONTACT-CARD.md section 3) stores the owner's advertised addresses under a slot any holder can compute | An intentional exposure of publishing, under the owner's consents only: Internet discovery on, requests set to card, a card made, an address advertised; never in relay-only, offline or locked (`cardReachInputs`, checked at every round). The slot key rotates every epoch and is opaque to the DHT; a storer learns what it learns of any presence slot. The holder could dial the addresses on the card itself; a new card is another slot. No global card search: the slot needs the token | suite `card-reach` (`testInputs`: each consent refused by name), `hardening-tcp` (`testCardRequestViaReachRecord`: nothing published, no request) | Implemented |
| A65 | A forged, replayed or substituted card reach record makes a holder dial an attacker's address: a forger who holds the card writes its slot, another identity's record sits there, an old card's record is replayed, a private pairwise record is taken for the card's | The record is opened only if it is under the slot of the card's own token (another token is another slot), fresh and well signed by the slot key, and its inner signature verifies under the card's Ed25519 key (the pin); otherwise nothing is dialled and the status says so. The dial is pinned to the card's keys by the handshake in any case (a wrong identity at the address is refused, W8). A holder's forgery only costs availability | suite `card-reach` (`testDHTLeg`: another identity's key, another token, a forged record in the slot and a pairwise record all give nothing; the owner's own record opens) | Implemented |

## 4. Candidate-bound evidence register

Every candidate release must bind the evidence below to the exact candidate
digest. Until the binding exists, the corresponding gate is BLOCKED.

| Evidence | Produced by | Binding |
|---|---|---|
| Clean VM build log | `./uv build` | `build/vm-output/vm-exec.log` + candidate hash |
| Test suite results | `./uv test secure-mvp` | suite exit status + candidate hash |
| Static gates | `./uv check` | gate list + candidate hash |
| F*/Coq proof inventory | `./uv check` (assurance gates) | ASSURANCE-MATRIX.md + candidate hash |
| Differential oracle results | `./uv test differential-oracle` | suite exit status + candidate hash |
| SBOM/manifest/digest | `./uv release` | signed manifest + candidate hash |
| Independent review | external reviewers | AT-12 record + candidate hash |

## 5. Known gaps (honest status)

1. **D06-C extraction is not complete.** No primitive has the full five-stage
   chain (F* pure spec, Low* equivalence/CT, KaRaMeL extraction, CryptoGen
   FFI, independent expert review): AES-256-GCM and SHA-256 have stages 1–4
   without a constant-time proof; VRF and scrypt follow after the MVP (T14,
   T15); ML-KEM-768 is to run
   third-party mlkem-native (T13), whose functional correctness is tested,
   not proved. Until the
   own chains are complete the production release gate is BLOCKED by
   design. Under D06-C, portable HACL* is the MVP runtime for the other
   primitives; every other third-party implementation remains a test oracle
   only.
2. **VM image bootstrap was repaired but is still being validated.** The
   builder tag, genext2fs provisioning, preflight logging and netproxy
   HTTP CONNECT support were fixed. The first Dev image build was lost to
   a host OOM kill (builder VM sized at 75% of host RAM with no override);
   `UMBRAVOX_VM_MEM_MB`/`UMBRAVOX_VM_CORES` were added and the build
   restarted at 12 GiB. The restricted-network path (allowlist proxy)
   still needs a run without `UMBRAVOX_BUILDER_UNRESTRICTED=1`.
3. **TUI/runtime integration (MVP-07) is command-driven.** The encrypted
   identity store, contact repository, group state machine and rendezvous
   protocol are wired end to end: the TUI prompts for the passphrase with
   no echo (`initializePersistentIdentityWith`, strict profile defaults the
   store path), the Identity menu adds/verifies/removes contacts from
   signed invitations with pending-by-default pins and explicit fingerprint
   re-entry, and the Prefs menu creates groups from verified contacts and
   performs invite/remove/rekey transitions.  A dedicated group-roster
   overlay and QR invitation flow remain follow-up UI work.
4. **Adversarial integration AT-01–16 (MVP-09)** is not complete.
   `MVP-09-ACCEPTANCE-REGISTER.md` maps every gate to the in-process
   suites that exercise its protocol-level cases (including the new
   `dht-transport`, `dht-service` and `dht-adversarial` suites) and lists
   the gaps. No gate may be marked passed until the exact installed
   clients/services are exercised; all installed-artifact rows are BLOCKED
   pending the Dev/Runtime images.
5. **Independent review (MVP-11)** cannot be performed by an AI and is
   outstanding by definition.
6. **Static-gate debt cleared, compile verification pending.** The 187
   pre-existing long lines across 57 files were wrapped; `check lint`,
   `check format` and `check license` pass on the host binary. The
   reformatted files and every module added since the last successful
   build have not yet been compiled (`./uv build` requires the Dev image).
7. **DHT bootstrap diversity is not enforced.** Bootstrap entries are
   operator-provided (`host:port#keyhex`); nothing yet requires more than
   one independent entry or applies the PeerManager source-diversity floor
   when choosing which bootstrap nodes to query. A single or colluding
   bootstrap set can eclipse a joining node (A35). The presence announce
   hook from the application into the DHT service loop is also not wired.
8. **Interim AES-256-GCM needed AVX + MOVBE + AES-NI + PCLMULQDQ at
   runtime, and the build host has no AVX/MOVBE.** History, kept because
   the register must not forget it: until M40.86 the C AES-256-GCM was
   the Vale assembly (`aesgcm-x86_64-linux.S`, AVX-encoded AES-NI);
   EverCrypt dispatched to it only when all four cpuid features were
   present and otherwise returned `UnsupportedAlgorithm`. The build host
   is a nested QEMU guest on a Westmere-class vCPU, so `DoubleRatchet`'s
   `GCMFFI.gcmEncrypt` failed here and `double-ratchet`,
   `ratchet-persist`, `security` and their dependents could not pass on
   this machine (measured 2026-12-04, per-suite matrix). This was
   invisible before M40.47 because the SIGILL killed `core` at its
   fourth suite. **Decided (T09, owner, 2026-12-04): the portable
   verified AES-256-GCM (M36B.10) replaces the Vale path; one code
   path, no runtime dispatch.** **Done for AES-256-GCM (M40.87,
   2026-12-13):** the runtime path is UmbraVOX's own implementation,
   F*-verified Low* extracted with KaRaMeL (`csrc/extracted/`); no
   cpuid dispatch, no AES-NI, no AVX. The EverCrypt/Vale AES-GCM files
   are removed from the tree, and `./uv check isa-baseline` fails if an
   executable holds their code. `double-ratchet`, `ratchet-persist` and
   `security` pass on this host; the default group run has no
   `AES-NI not available` line any more (40 FAIL lines of that kind at
   M40.86). The pure-Haskell `UmbraVox.Crypto.GCM` remains a
   differential oracle only and is **not** a production fallback. **What
   of this gap stays OPEN:** the other eleven charter primitives are not
   extracted from our own specifications (D06-C: all of them after the MVP,
   VRF and scrypt included, T14/T15); constant time of the
   extracted C is by construction and review, not a theorem; throughput
   is about 0.10 MB/s on the build host; the krmllib int32 runtime, the
   extraction, the compiler and the hand-written adapter are outside the
   proofs; nothing was independently reviewed. No interim production
   crypto is approved by this entry (evidence: the status register,
   M40.87).

## 6. Decision evidence queue (T01–T09)

| Decision | Evidence required | Current state |
|---|---|---|
| T01 protocol suite | negative/positive vectors, transcript tests | Partial (X3DH/DoubleRatchet/SenderKeys suites) |
| T02 identity unlock KDF | KDF choice, salt/params, memory bounds | HKDF-SHA256 implemented; T02 still OPEN |
| T03 DHT namespace/privacy | lookup-key privacy analysis, bootstrap/Sybil tests | Record layer + opaque keys implemented; T03 OPEN |
| T04 connectivity | two-NAT feasibility, relay decision | Rendezvous protocol implemented; NAT evidence missing |
| T05 group membership | independent review of state machine + SenderKeys composition | State machine + tests implemented; review missing |
| T06 service auth/TLS boundary | operator docs, auth/quotas, TLS termination policy | Rendezvous auth/quotas implemented; TLS boundary OPEN |
| T07 resource budgets | measured memory/CPU/fd budgets under load | Not measured |
| T08 release digest | two clean builds, signed manifest, owner digest | BLOCKED pending above |
| T09 interim AEAD runtime baseline | measured dispatch requirements of the interim AES-256-GCM (Vale: AVX + MOVBE + AES-NI + PCLMULQDQ) and the resulting unrunnable suites on the AVX-less build host; options: (a) declare a Sandy-Bridge-class (2011+) x86-64 baseline, (b) complete portable verified AES-256-GCM (M36B.10), (c) approve a reviewed non-Vale fallback | **DECIDED 2026-12-04 — option (c): own portable verified AES-256-GCM (M36B.10), no dispatch tiers; existing verified implementations are development oracles only** (OWNER-DECISIONS.md, T09). WIRED for AES-256-GCM in M40.87 (2026-12-13): the runtime path is the extracted portable C (no cpuid dispatch, AES-NI or AVX), `double-ratchet`/`ratchet-persist`/`security` pass on the AVX-less build host, the Vale files are removed and the ISA gate checks the executables (gap 8); the other eleven charter primitives are not extracted (D06-B) |
