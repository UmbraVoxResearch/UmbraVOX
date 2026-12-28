# UmbraVOX

Live, end-to-end encrypted messaging between two people, from a terminal,
with post-quantum key exchange and without a central server.

**UmbraVOX has not been independently verified.**
**No outside experts have checked its security yet.**

Do not rely on it for anything that could hurt you if it failed.

[![License](https://img.shields.io/badge/license-Apache--2.0-blue.svg)](LICENSE)

## What it does

- **Live one-to-one text.** Both people must be online. Messages are not
  stored, neither on your disk nor on a server.
- **No account.** Your identity is made on your computer and kept in an
  encrypted file. There is no phone number, e-mail address or registry.
- **Contacts by card.** You share a signed contact card as a QR code, text or
  link. Nobody becomes your contact until you accept them, and you can compare
  a safety number to check who they are.
- **You choose how you are reached.** Discovery on the local network and
  discovery on the Internet (a distributed hash table) are off until you turn
  them on. A relay is used when you set one, or when a contact card you add
  names one.

Not included in this version: groups, files, voice, message history, offline
delivery, and moving an identity to another device.

## Status

Version 0.7.0 is in preparation and has not been released. A build produces
unsigned development packages. The first release is for Linux on x86-64
processors with SSE4.2.

Known limits are listed in the
[user guide](doc/USER-GUIDE.md#17-what-umbravox-does-not-do) and the
[threat model](doc/recovery/MVP-00-THREAT-MODEL.md).

## Use it

The [user guide](doc/USER-GUIDE.md) covers installing a package, the first
start, adding contacts, and troubleshooting.

## Build it

You need Linux with KVM, QEMU, Bash, curl and Go 1.26. Everything else is
compiled inside virtual machines.

```bash
git clone https://github.com/UmbraVoxResearch/UmbraVOX.git
cd UmbraVOX
./uv vm build-image   # once; about an hour and 82 GB of free disk space
./uv build            # writes the package to dist/
./uv test
./uv check
```

See the [developer quickstart](doc/QUICKSTART.md).

## Cryptography

| Purpose | Algorithm | Code that runs |
|---|---|---|
| Key exchange | X25519 and ML-KEM-768 (post-quantum) | HACL*, mlkem-native |
| Signatures | Ed25519 | HACL* |
| Encryption | ChaCha20-Poly1305, AES-256-GCM | HACL*; our own verified code for AES-256-GCM |
| Hashing | SHA-256, SHA-512, HMAC, HKDF | our own verified code for SHA-256; HACL* |

"Verified" means that proofs of correctness and memory safety were checked by
machine for that code. It does not mean that the whole program is secure, and
our own code is not proved to run in constant time. The details are in
[Verified C](doc/VERIFIED-C.md) and the
[assurance matrix](doc/assurance-matrix.md).

This software contains cryptography. Your country may restrict its import, use
or export; see the [legal notice](doc/LEGAL-NOTICE.md).

## Documentation

The [documentation index](doc/README.md) lists everything. Good starting
points are the [architecture](doc/ARCHITECTURE.md), the
[configuration options](doc/CONFIGURATION.md), the
[changelog](doc/CHANGELOG.txt) and the [packages for outside
reviewers](doc/review/README.md).

## License

Apache License 2.0; see [LICENSE](LICENSE) and [NOTICE](NOTICE). Third-party
components are listed in [doc/LICENSING.md](doc/LICENSING.md).
