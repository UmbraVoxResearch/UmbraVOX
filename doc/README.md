# UmbraVOX documentation

## For users

- [User guide](USER-GUIDE.md): install, first start, contacts, privacy, troubleshooting
- [Configuration](CONFIGURATION.md): the options file and command switches
- [Run a helper](RUN-A-HELPER.md): a relay of your own on a small server or at home
- [Comparison with other messengers](COMPARISON.md)
- [Changelog](CHANGELOG.txt)
- [Legal notice](LEGAL-NOTICE.md)

## For developers

- [Quickstart](QUICKSTART.md): set up, build, test
- [Architecture](ARCHITECTURE.md): layers and modules
- [VM development](VM-DEVELOPMENT.md): images, disks, logs, problems
- [Build paths](BUILD-PATHS.md): what each `./uv` command does
- [Testing](TESTING.md): suites, gates and the test network
- [Releases](RELEASES.md): packages, hardening, provenance, the release gate
- [SBOM](SBOM.md) and [licensing](LICENSING.md)
- [MC/DC targets](MCDC-TARGETS.md)

## Security and cryptography

- [Threat model](recovery/MVP-00-THREAT-MODEL.md)
- [Verified C](VERIFIED-C.md): which code runs for each primitive
- [Assurance matrix](assurance-matrix.md) and [assurance statement](assurance-roadmap.md)
- [Cryptographic safety](CRYPTO-SAFETY.md): nonces, key separation, limits
- [Cryptographic assumptions](CRYPTO-ASSUMPTIONS.md)
- [Oracle test assurance](UVX-SEC-001-ORACLE-ASSURANCE.md)
- [Packages for outside reviewers](review/README.md)

## Protocols and formats

- [Handshake version 3](recovery/HANDSHAKE-V3.md)
- [Contact cards and requests](recovery/CONTACT-CARD.md)
- [Session start and control payloads](recovery/SESSION-CONTROL.md)
- [Delivery status and padding](recovery/DELIVERY-STATUS.md)
- [Presence records](recovery/PRESENCE-V2.md)
- [Discovery network and Dandelion++](recovery/NODE-EXCHANGE.md)
- [Live relay](recovery/LIVE-RELAY.md)
- [Links (`umbravox://`)](URI-FORMAT.md)

## After the first release

These describe development builds; the release package contains none of it.

- [Chat API](API-REFERENCE.md)
- [Transport providers](transport-providers.md)
- [Plugin authoring](PLUGIN-AUTHORING.md)
- [Plans after the first release](recovery/POST-MVP.md)

## Project records

- [Project charter](PROJECT-CHARTER.md) and [publishing note](PUBLISHING-NOTE.md)
- [Scope of the first release](SECURE-MVP.md) and [decisions](recovery/OWNER-DECISIONS.md)
- [Acceptance register](recovery/UAT-REGISTER.md)
- [Open work](TODO.txt)
- [Working records](recovery/README.md)

Superseded documents are in [attic/](../attic/README.md).
