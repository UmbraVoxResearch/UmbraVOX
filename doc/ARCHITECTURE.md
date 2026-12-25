# Architecture

UmbraVOX is a Haskell program with a small amount of C for cryptography. This
page describes the release build (the `mvp-profile` cabal flag, called
*strict*). Development builds contain more modules; the last section names
them.

## Layers

```text
TUI            screens, menus, dialogs, input
App            settings, start, lock and quit, delivery status, connection rules
Chat           sessions, contacts, message framing
Protocol       handshake, knock, control payloads, encodings, QR codes
Crypto.Signal  X3DH/PQXDH key agreement and the Double Ratchet
Network        Noise transport, listener, discovery, DHT, relay
Crypto, csrc   primitives (verified C behind Haskell bindings)
```

Behaviour lives below the TUI, so that tests and `umbravox-headless` can use
it without a terminal.

## How two people connect

1. Each side has a **contact card**: a signed statement of name, public keys
   and optional addresses (`Identity.Card`, `Identity.Link`).
2. The person who has a card sends a **request**. Its first message carries a
   *knock*, which proves that the sender holds the card or is a contact.
   Without a valid knock the listener closes the connection before it shows
   its identity (`Protocol.Knock`, `App.KnockKeys`).
3. The **handshake** (`Protocol.Handshake`, version 3) combines X25519 and
   ML-KEM-768 and is checked against the pinned identity. An address or a
   discovery result never authenticates anybody.
4. The other person **accepts, declines or blocks** the request. Only after
   acceptance can messages flow; the acceptance travels as a control payload
   inside the session (`Protocol.ControlPayload`, `App.SessionTrust`).
5. Messages go through the Double Ratchet, with padding and delivery
   confirmation (`Chat.Wire`, `App.Delivery`).

Verification of the safety number is a separate, optional step.

## Being found

All of these are off until the user turns them on.

- **Local network:** multicast DNS, allowed once per network
  (`Network.MDNS`, `Network.LocalNet`, `App.LanConsent`).
- **Internet:** a Kademlia-style distributed hash table (`Network.DHT` and
  `Network/DHT/`). Records are encrypted for each contact and kept under
  changing keys (`Network.Presence`). They travel over several nodes before
  they are stored, following Dandelion++.
- **Relay:** forwards encrypted traffic between two clients that cannot reach
  each other directly (`Network/LiveRelay/`, `Runtime.RelayNode`).

Signed lists of starting nodes and relays can be imported
(`Identity.Bootstrap`, `Identity.BootstrapStore`).

## What is stored

Only the **identity store** is written to disk: identity keys, contacts,
blocked identities, settings, relays and starting nodes, encrypted under a key
derived from the passphrase (`Identity.Store`). Messages, sessions and drafts
are kept in memory. Files the user saves on purpose, such as a card's picture,
go to `shared/` in the data directory.

Locking ends every session, stops the network and clears key buffers as far as
the program controls them (`App.Shutdown`, `Crypto.SecureBytes`).

## Release profile

`BuildProfile`, `App.MVPGate` and `App.Capabilities` decide what the strict
build offers. A refused feature is missing from the menus and is also refused
at the command line and in the options file.
`./uv check mvp-reachability` fails if a released program imports an excluded
module.

## Cryptographic code

Each primitive runs one C implementation: our own code extracted from verified
F* (`csrc/extracted/`), HACL* (`csrc/hacl/`) or mlkem-native
(`csrc/mlkem-native/`). [VERIFIED-C.md](VERIFIED-C.md) lists which one runs for
each primitive and what is proved about it. The Haskell versions in `Crypto/`
are references for tests and never run in a release.

The Haskell bindings are generated from `app/codegen/Specs/*.spec` by
`app/codegen/CryptoGen.hs`. Generated and extracted files are never edited by
hand: change the generator or the F* source and regenerate.

## Programs

| Program | Purpose |
|---|---|
| `umbravox` | the terminal client; also `umbravox relay`, `bootstrap` and `config init` |
| `umbravox-headless` | a client without a screen, for tests and automation |

## Build tooling

`./uv` is a Go program (`tools/cmd/umbravox-vm`) that runs every build, test
and proof inside a virtual machine. See [BUILD-PATHS.md](BUILD-PATHS.md) and
[VM-DEVELOPMENT.md](VM-DEVELOPMENT.md).

## Only in development builds

Group chat, the rendezvous service, message storage, the JSON-RPC chat API,
plugins and the Signal and UmbraClaw bridges. They are not reviewed for
release.
