# T01 / T03: protocol, stored formats, labels and limits

Status: **OPEN. Not reviewed.** This package is prepared for an outside reviewer (D22-46, D22-48). It
decides and approves nothing.
Candidate commit: `36d8bcdc61fcbcf3351a16f201e8991aec0bcbfc`; package
`umbravox-v0.7.0-linux-x86_64-strict.tar.gz`, SHA-256
`7fb803d8aa08144892de7c76214e4ff2fd9e5e7d4efdf823967e6188330fdbd3`.

## Scope

Every wire value, stored format, derivation label and protocol limit that the documents mark "open for
T01/T03 review before wire freeze": the handshake (version 3) and the knocks, including the nearby knock; the
contact card (version 2) and links; the session control payloads including the acceptance notice and the
name notice (`UVDN`); identity
store payload versions 8 and 9; presence records, DHT node exchange and Dandelion++ publication (`StemStore`,
address request); lookup decoys; relay publication frames and limits; signed bootstrap lists.

## Questions to answer

1. Is each format unambiguous, bounded, domain separated and versioned, so that it can be frozen (T01)?
2. Do the DHT identity, namespace, privacy, bootstrap and record choices meet T03, and are the residual leaks
   stated truthfully?
3. Are the values and limits in the table below acceptable? Name each one that is not.
4. The questions of section 8 of `doc/recovery/T01-T03-REVIEW-UVRA-STORE-V8.md`.

## Documents

- `doc/recovery/OWNER-DECISIONS.md` — rows T01, T03; D22-05 to D22-10, D22-27 to D22-38; L22-01 to L22-07, L22-22
- `doc/recovery/T01-T03-REVIEW-UVRA-STORE-V8.md` — acceptance notice and store v8, byte exact; section 10 is a register of other values
- `doc/recovery/HANDSHAKE-V3.md`
- `doc/recovery/CONTACT-CARD.md`
- `doc/URI-FORMAT.md`
- `doc/recovery/SESSION-CONTROL.md`
- `doc/recovery/PRESENCE-V2.md`
- `doc/recovery/NODE-EXCHANGE.md`
- `doc/recovery/LIVE-RELAY.md`
- `doc/recovery/HANDOFF.md` — State section: values added since the v8 record
- `doc/recovery/MVP-00-THREAT-MODEL.md` — rows A55 to A95, A110, A111

## Source files

- `src/UmbraVox/Protocol/Handshake.hs`
- `src/UmbraVox/Protocol/Knock.hs`
- `src/UmbraVox/Protocol/ControlPayload.hs`
- `src/UmbraVox/Identity/Card.hs`
- `src/UmbraVox/Identity/CardLease.hs`
- `src/UmbraVox/Identity/Link.hs`
- `src/UmbraVox/Identity/Store.hs`
- `src/UmbraVox/Identity/Bootstrap.hs`
- `src/UmbraVox/Identity/BootstrapStore.hs`
- `src/UmbraVox/Identity/BootstrapTrust.hs`
- `src/UmbraVox/Network/CardReach.hs`
- `src/UmbraVox/Network/AddressLearn.hs`
- `src/UmbraVox/Network/DHT/Presence.hs`
- `src/UmbraVox/Network/DHT/NodeExchange.hs`
- `src/UmbraVox/Network/DHT/Stem.hs`
- `src/UmbraVox/Network/DHT/StemCheck.hs`
- `src/UmbraVox/Network/DHT/Decoy.hs`
- `src/UmbraVox/Network/DHT/Netgroup.hs`
- `src/UmbraVox/Network/LiveRelay/Protocol.hs`
- `src/UmbraVox/Network/LiveRelay/Places.hs`
- `src/UmbraVox/App/Switches.hs`

## Claims and their evidence

A suite name is a test that exists; it is not a statement that it passed for the candidate.

| Claim | Evidence to check |
|---|---|
| Handshake version 3: nothing of the identity is sent before a valid knock | `knock`, `hardening-tcp`, `noise`; HANDSHAKE-V3.md section 8 |
| Nearby requests knock with the announced random ID, only while switched on (label `UmbraVOX-nearby-knock-v1`) | `knock`, `nearby`; HANDSHAKE-V3.md section 3; threat A90 |
| Cards are signed, bounded, expiring and strictly decoded | `contact-card`, `uri-link` |
| Acceptance promotes only a pinned pending contact | `identity-store`, `hardening-tcp`; threat A60 |
| A claimed name is bounded, never identifies, never replaces a stored name and is never logged (`UVDN` v1) | `identity-pin`, `hardening-tcp`, `contacts`; threat A110 |
| Store payload 8 migrates earlier versions; payload 9 adds bootstrap lists (4 lists, 16 typed entries, 64 nodes per start) | `identity-store`, `bootstrap-runtime` |
| `UVBOOT` v1 (labels `UmbraVOX-bootstrap-v1`, `UmbraVOX-bootstrap-signer-v1`; 3000 bytes, 16 peers, 8 relays, 400 days, 10 min clock difference) | `bootstrap-manifest`, `bootstrap-runtime`; threat A80, A86 |
| Bootstrap screen: preview before anything is stored; ticked relays in use only while listed and in date; a listed name is dialled only at a public address | `tui-bootstrap`, `bootstrap-effect`, `reach-mode`; threat A80, A86 |
| Findable node setting, off by default (D22-06) | `self-announce`, `privacy-dialog`; threat A92 |
| Publication goes through a stem of at least 3 networks, own network not counted | `dandelion`, `stem-check`; L22-01 |
| Each lookup goes with 2 decoys; background decoys about every 900 s (60 s to 3600 s) | `lookup-decoys`, `lookup-cache`; D22-09; threat A89 |
| A presence lookup tries every value of the answering round, newest first, and uses the first that opens | `lookup-newest`; threat A111 |
| Relay publication: 64 records per source and 100 in all per 60 s; IPv4 address or IPv6 /48 as source | `live-relay`, `relay-announce`; L22-04 |

## Known limits and open points

- No proof of this Haskell code is cited for these formats. The F* modules under
  `test/evidence/formal-proofs/fstar/` (for example `Spec.WireFormat.fst`, `Spec.Dandelion.fst`, `Spec.NoiseIK.fst`)
  are separate models with no mechanical link to the implementation.
- The v8 record was written at commit `3bb7d77f`; later values are only in HANDOFF.md and the documents above.
  Its section 10 row on the contact card says version 1 was the version at that commit; the code has version 2.
- Its section 7.4 lists branches with no test, section 9 observations.
- HANDOFF.md records open items on publication (successor choice, longer random window) as T01/T03 parameters.

## How to run the checks

Everything runs in the project VM through `./uv` (see `AGENTS.md`); nothing is built on the host. A wrapper's
exit status is not a result: read `build/vm-output/vm-exec.log` and `build/vm-output/vm-exec-status`. A test that
did not run is not a pass.

```bash
./uv check
./uv exec -- bash scripts/dev/suites.sh knock contact-card uri-link identity-store bootstrap-manifest bootstrap-runtime bootstrap-effect tui-bootstrap self-announce hardening-tcp dandelion stem-check lookup-decoys lookup-cache live-relay relay-announce nearby identity-pin contacts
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
