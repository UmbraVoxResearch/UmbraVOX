# T04: live relay and connectivity

Status: **OPEN. Not reviewed.** This package is prepared for an outside reviewer (D22-46, D22-48). It
decides and approves nothing.
Candidate commit: `36d8bcdc61fcbcf3351a16f201e8991aec0bcbfc`; package
`umbravox-v0.7.0-linux-x86_64-strict.tar.gz`, SHA-256
`7fb803d8aa08144892de7c76214e4ff2fd9e5e7d4efdf823967e6188330fdbd3`.

## Scope

The live relay (contact slots, the card's slot, public relay mode, publication of held records, relay
announcements in the DHT), relay-only mode, direct connections, learned addresses, and the limits.

## Questions to answer

1. Is the relay design compatible with the end-to-end protocol and free of a central dependency (T04)?
2. Can a relay, a card holder or a hostile contact learn or do more than the documents say (in particular in
   relay-only)?
3. Are the limits and the rid derivation reused with the card capability acceptable?
4. Is the evidence for two NATed users enough, and what is missing?

## Documents

- `doc/recovery/T04-RELAY-OPTIONS.md`
- `doc/recovery/LIVE-RELAY.md` — protocol, server rules, limits, what a relay learns, open items
- `doc/recovery/NETWORK-AND-GROUP.md`
- `doc/recovery/CONTACT-CARD.md` — section 3, the card's slot
- `doc/recovery/OWNER-DECISIONS.md` — T04, D22-05, D22-16, L22-03, L22-04
- `doc/recovery/MVP-00-THREAT-MODEL.md` — A66, A67, A70, A74, A87, A95

## Source files

- `src/UmbraVox/Network/LiveRelay/Server.hs`
- `src/UmbraVox/Network/LiveRelay/Client.hs`
- `src/UmbraVox/Network/LiveRelay/Protocol.hs`
- `src/UmbraVox/Network/LiveRelay/Places.hs`
- `src/UmbraVox/Network/DHT/RelayAnnounce.hs`
- `src/UmbraVox/Network/Listener.hs`
- `src/UmbraVox/TUI/RuntimeRelay.hs`
- `src/UmbraVox/TUI/RuntimeReach.hs`
- `src/UmbraVox/TUI/RuntimeNetwork.hs`

## Claims and their evidence

A suite name is a test that exists; it is not a statement that it passed for the candidate.

| Claim | Evidence to check |
|---|---|
| A relay forwards ciphertext and stores no messages | `live-relay`, `relay-runtime`; LIVE-RELAY.md |
| Places are limited per source (IPv4 address, IPv6 /64) with a base and a surplus pool | `live-relay`, `dos-mitigation`; WF-05 |
| Relay-only makes no direct connection and dials only the user's own entry for a relay | `reach-mode`, `relay-runtime`; threat A95 |
| Two clients behind separate NATs reach each other through a relay | test network scenario `nat`; results and their date in `doc/recovery/MVP-09-ACCEPTANCE-REGISTER.md` |

## Known limits and open points

- D22-16: one connection per user carrying all reservations is planned after the MVP.
- LIVE-RELAY.md "Open": remaining test-network scenarios and this review. No proof of work on RESERVE.
- LIVE-RELAY.md records that a listener out of descriptors may stop accepting (read from the code, not reproduced).
- Until the identity-hiding step, a relay also learns the identity key (`doc/CONFIGURATION.md`, `relay_only`); check this
  against the current handshake.
- The test-network runs in the register are of earlier builds, not of the candidate.

## How to run the checks

Everything runs in the project VM through `./uv` (see `AGENTS.md`); nothing is built on the host. A wrapper's
exit status is not a result: read `build/vm-output/vm-exec.log` and `build/vm-output/vm-exec-status`. A test that
did not run is not a pass.

```bash
./uv exec -- bash scripts/dev/suites.sh live-relay relay-runtime relay-announce reach-mode dos-mitigation card-reach
./uv vm build-testnet-image
./uv vm testnet nat
```

## Result (to be filled in by the reviewer)

- Reviewer (name, affiliation, qualification):
- Independent of the authors (state how):
- Date:
- Commit reviewed:
- Package or artifact digest reviewed (if any):
- What was read and run:

| Finding no. | Severity | Where (file, function) | Description | Recommendation |
|---|---|---|---|---|
| | | | | |

- Verdict:
- Conditions and residual risks:
- Signature:
