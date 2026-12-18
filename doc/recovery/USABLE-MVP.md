# Approved usable MVP — product, discovery, identity and group specification

> **Owner amendment 2026-12-18 — MVP-S01–S12 and MVP-BUILD-01:** Sections 2–4 below document the older UI/workflow design. The approved replacement is sections 2–8 of FINISH-PRODUCTION-MVP.md; use explicit relationship consent, accepted/pinned chat with separately marked verification, one signed card/QR/link, no Glare acceptance, simplified settings, reciprocal private discovery and auto permitted routes. Scope and proof gates are preserved. [Binding execution plan](FINISH-PRODUCTION-MVP.md). Existing technical/historical content below is retained; it is not evidence of new implementation.

> **Scope reduction S1/S2 (owner, 2026-12-15, `OWNER-DECISIONS.md`):** the first MVP is one-to-one live text; the group screens and protocol (section 5, item 4 of the journeys) and the private/project rendezvous discovery scope follow after it and are excluded from the MVP profile. This specification stays the target for the release that restores them.

Binding scope: `../SECURE-MVP.md`, `OWNER-DECISIONS.md`. Technical protocol wire details remain review-gated. This is a requirements specification, not a claim of implementation. Both independent DHT and private rendezvous required. All cryptographic production paths meet D06-B. Detailed network/group work orders in `NETWORK-AND-GROUP.md`.

## 1. Source evidence and disposition

| Area | Actual source evidence | Required correction |
|---|---|---|
| LAN discovery | `Network/MDNS.hs:257` builds `_umbravox._tcp.local\nport=...;pubkey=...` and uses 224.0.0.251:5353. This is not DNS-format mDNS/DNS-SD. | Use a reviewed standards-conformant implementation or system service adapter, not custom payload on reserved port. No claim of RFC compliance until interoperability tests. |
| LAN input | `parseAnnouncement` accepts parsed `Int` ports without 1..65535 enforcement; duplicate fields take first, advertised ID length not enforced there; `updatePeerList` has no explicit cap, prunes on arrivals, wall clock used. `parseOptionalName` returns untrusted text. `setsockopt` return ignored, outer catch swallows errors. | Replace or isolate legacy module. Bounded strict decoder, per-interface scope, TTL from monotonic time, active prune, sanitization, visible worker failures, no auto-connect; cap candidates and pending work. |
| Discovery management | `Network/Discovery.hs` mixes env/config/DNS/DHT sources; default static sources enabled. `Runtime/Headless.hs`, `TUI/RuntimeSettings.hs`, `TUI/RuntimeNetwork.hs`, `app/umbravox/Main.hs` call discovery. | Trace and constrain every entrypoint. New allowlisted MVP discovery manager with explicit opt-in DHT; no transitive automatic PEX. Treat DNS and advertisements as untrusted endpoint hints only. |
| Contacts | `Chat/Contacts.hs` is a placeholder (`ContactList` nullary constructor); other app/runtime structures may contain contact state. | Inventory actual models and storage, choose one canonical contact repository. No assumption that stub is the only contact implementation. |
| Persistence | `Storage/Encryption.hs` describes field-level encryption, explicitly not full DB encryption; `Protocol/Handshake.hs` uses custom key wrapping; existing identity export weaknesses remain. | Design minimal versioned protected identity/contact store with reviewed charter-compliant extracted cryptography; never enable old persistence/export blindly. No plaintext secret or contacts on disk. |
| Relay | `Network/Relay.hs` implements offline mailbox behavior, imports reference crypto and DHT. | Not equivalent to live NAT relay. Exclude from MVP; design bounded opaque online forwarding as required by D01-C+. No anonymity claim. |
| Build profile | `BuildProfile.hs` toggles identity persistence, discovery, PEX, logging and other capabilities. | Dedicated allowlist profile, proof of actual reachability; do not use the broad standard profile or turn on all plugins. |

## 2. User journey and TUI requirements

1. Install verified Linux x86-64 client; first launch creates or unlocks durable identity. No advertisement, discovery lookup, relay or routing participation until explicitly enabled. Identity full fingerprint copy/QR; short fingerprint only display. Persistent preference per scope; when locked, do not publish or accept messaging. Provide explicit lock, exit, reset and contact removal.
2. Main navigation: Contacts, Discover, Groups, Invite, Settings. Discover separates LAN, DHT, private and project-service candidates, indicates source/scope, unverified status and age. Never promote a candidate to trusted contact or automatically dial a candidate merely from discovery. Manual invite/address independent of any server. Confirm full expected identity on both peers via separate trusted channel; unknown inbound peer cannot deliver messages. Identity changes hard-fail and require re-verification.
3. Connection manager tries permitted direct endpoints, then allowed live relay fallback. Same mutually authenticated end-to-end handshake and ratchet regardless of path. No relay-triggered downgrade, plaintext fallback, private endpoint disclosure or implicit scope widening. Display connecting, direct/relayed, offline, locked, error, verified, unverified distinctly. Delivery acknowledgment from authenticated intended recipient only, not relay receipt.
4. Group screen supports create/invite/accept/leave, view verified members and authorized administrators, add/remove as permitted, rekey/pending/error states, and send live text. Never represent group roster membership as independently verified personal identity unless verified. Require verified participants before keys/messages; no automatic membership from DHT/rendezvous. Show per-recipient delivery/partial failure, no universal delivered mark until supported. No durable group keys/rosters containing session material or message history in MVP; group membership UX after restart is explicitly defined in T05 (memory-only group instance and new invitation/epoch is acceptable starting design; no silent restoration with old keys).
5. Support Unicode, bounded input, sanitization of terminal control characters, clear disconnect and pending message status, no automatic cross-session replay. Restart retains identity/contact trust only; new sessions and group epochs, no stored messages/session keys. On exit clear buffers/handles best effort, close workers/registrations, no promise of complete runtime/OS erasure. Explain scrollback, clipboard, swap, core dump, backups and hostile endpoint risks.

## 3. Discovery modes and trust boundaries

| Mode | Independent operation | Required behavior |
|---|---|---|
| Manual | No service | Known endpoint/invitation with expected identity; reachable peers work without DHT/service |
| LAN | No service | Standard RFC 6762/6763 mDNS/DNS-SD; bounded decoder or reviewed local system adapter, interface-scoped consent |
| Decentralized | No central service | Peer-operated DHT, configurable multiple bootstrap paths, authenticated routing and owned/fresh records; private invitations and no searchable global identity directory |
| Private | Optional owner-selected rendezvous | Separate namespace/access, private invitation lookup; no public DHT propagation or mandatory project service |
| Project | Explicit opt-in only | Self-hostable protocol and optional operated endpoint; same trust boundary, no auto-registration, no central dependency |
| Hybrid | Explicit combination | Source provenance and scope preserved, no automatic cross-scope publishing, no silent fallback to wider discovery |

DHT routing participation, own presence publication, lookups and relaying are separable consent controls; default OFF. A user opting into one need not expose all. Bootstrap list is data, not a trust root. No single project node, fixed DNS domain or service required. Node loss and service outage are ordinary errors, not security downgrades. Direct communication requires reachability; test independent networks and peer-/self-hosted relay path with project infrastructure disabled. No promises of universal reachability under arbitrary firewalls or anonymity. Private rendezvous server may see connection metadata but must never possess end-to-end keys or act as authority for contacts/group membership. See network/group plan for explicit DHT authentication, presence and anti-abuse requirements.

## 4. Protected identity and contacts

Canonical identity types and immutable pins; no duplicate contact repository. Fix actual startup order and deferred M17.x regression (load/unlock durable identity before runtime activation; no ephemeral fallback when unlock fails). Do not use old export/wrapping or plaintext SQLite fields for secrets or verified contacts. Versioned authenticated envelope, reviewed key source/KDF and bounded params, random salt/nonces with safe lifecycle, domain separation, restrictive file permissions, no symlink races, atomic crash-safe write/rename/fsync, locking, corruption handling and explicit reset. Authenticated contact metadata prevents undetected alteration, not replay of old valid local snapshots; document rollback limitations unless a reviewed anchor is adopted. No silent regeneration or unprotected fallback. Storage KDF and service crypto must satisfy D06-B; if additional primitives necessary, extend charter-compatible pipeline after T02/T06 owner review. No export, history, session persistence or offline mail. Threat model explicitly distinguishes locked at rest vs running unlocked, OS compromise and backup copies. Test separate-process restart, wrong password, modified/truncated/oversized header, disk full, concurrent lock, recovery/reset and no unauthorized writes.

## 5. Group protocol

D10-B is a release blocker. Use reviewed group membership and SenderKeys path consistent with existing charter, not simply enabling old SenderKeys module. See NETWORK-AND-GROUP.md. Bind group ID/epoch/roster/sender to authenticated pairwise channels and key distribution. No keys to removed/unknown members; new epoch on membership change and reconnect per protocol; no replay from old epochs, no silent fork acceptance. No claim of PQ group authentication/PCS or retroactive revocation. Group text shares the same memory-only rule. Any simpler pairwise fan-out alternative requiring charter change must be separately approved; it may be a research integration milestone, not a substitute for reviewed final scope.

## 6. Sources and standards references

- RFC 6762 Multicast DNS: https://www.rfc-editor.org/info/rfc6762/
- RFC 6763 DNS-Based Service Discovery: https://www.rfc-editor.org/info/rfc6763/
- RFC 8445 ICE: https://www.rfc-editor.org/info/rfc8445/
- RFC 8656 TURN: https://www.rfc-editor.org/info/rfc8656/
- Signal PQXDH and Double Ratchet: https://signal.org/docs/specifications/pqxdh/ and https://signal.org/docs/specifications/doubleratchet/

These are design references, not evidence that current source conforms.
