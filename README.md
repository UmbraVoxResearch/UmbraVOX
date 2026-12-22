# UmbraVOX

> **Owner amendment 2026-12-18 — MVP-S01–S12 and MVP-BUILD-01:** The first production MVP is Linux x86-64 terminal, live one-to-one text, locally generated identity, accepted/pinned contacts with separate optional independent verification, unified signed card/QR/link and explicit requests, reciprocal discovery, opt-in LAN/DHT, automatic permitted direct/relay, simple settings, replaceable signed bootstrap and no central registry. Normal product builds must generate validated distributables for every supported target in repository-root `dist/`, without automatically publishing. The later decisions supersede conflicting earlier first-MVP UX/authorization instructions; D06-C, prior technical/assurance rules, deferred scope and all original charter goals remain.  [Binding execution plan](doc/recovery/FINISH-PRODUCTION-MVP.md). Existing technical/historical content below is retained; it is not evidence of new implementation.

Post-quantum encrypted peer-to-peer messaging.

**UmbraVOX has not been independently verified.**
**No outside experts have checked its security yet.**

[![License](https://img.shields.io/badge/license-Apache--2.0-blue.svg)](LICENSE)

> **Security notice:** UmbraVOX is research software. It has not been
> independently audited and should not be trusted for protecting sensitive
> communications until a serious independent review has been completed.

> **Cryptographic notice:** This software contains cryptographic
> functionality including AES-256, ChaCha20-Poly1305, Ed25519, X25519,
> SHA-2/3, HMAC, HKDF, and ML-KEM-768 (post-quantum). Distribution of
> cryptographic software may be subject to export controls in your
> jurisdiction. Users are responsible for compliance with all applicable
> laws and regulations.

## Finish production MVP

Start with [START-HERE.md](START-HERE.md), then use the [agent execution prompt](doc/recovery/agent-prompt.md). Product and build implementation remain open. Successful normal product builds must produce distributables in `dist/` for all supported platforms; see the [build and release contract](doc/recovery/FINISH-PRODUCTION-MVP.md#15-owner-approved-builddistribution-amendment-mvp-build-01-2026-12-18). No production release authorized.

## Development recovery

The [secure MVP execution baseline](doc/SECURE-MVP.md) governs the current
recovery branch. It does not replace the final charter or establish readiness.
Research preview only; do not deploy for sensitive use.
The owner-approved production MVP requires decentralized DHT and optional private
rendezvous, persistent local identities and accepted/pinned contacts with optional independent verification, direct and group live text
(owner scope reduction 2026-12-15: the first MVP is one-to-one live text without the
private rendezvous service; groups and rendezvous follow after it),
and verified cryptography under owner decision D06-C: our own extracted code for
AES-256-GCM and SHA-256, HACL*'s portable verified C for most other primitives and
mlkem-native's portable C for ML-KEM-768, until our own extraction of each replaces it
after the MVP (VRF and scrypt come then too; the MVP identity store keeps its
HKDF-derived key, a known weakness against offline guessing of weak passphrases).
No other third-party production crypto; discovery
initially off, no mandatory central service. Development continues after MVP; see
[full continuation roadmap](doc/recovery/POST-MVP.md). For implementation scope,
see [product design](doc/recovery/USABLE-MVP.md), [owner choices](doc/recovery/OWNER-DECISIONS.md)
and [work orders](doc/recovery/EXECUTION-AND-ACCEPTANCE.md). These are requirements,
not claims that the present executable implements them.

## Getting Started

```bash
./uv help
```

See [doc/](doc/) for detailed documentation, including:

- [Quickstart](doc/QUICKSTART.md)
- [Architecture](doc/ARCHITECTURE.md)
- [Project Charter](doc/PROJECT-CHARTER.md)
- [Changelog](doc/CHANGELOG.txt)
- [TODO](doc/TODO.txt)

## For AI Agents

See [AGENTS.md](AGENTS.md) for development guidelines and build instructions.

## License

See [LICENSE](LICENSE) for details.
