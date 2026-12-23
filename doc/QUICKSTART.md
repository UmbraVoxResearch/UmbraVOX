# UmbraVOX Quickstart — recovery branch

> **Owner amendment 2026-12-18 — MVP-S01–S12 and MVP-BUILD-01:** The first production MVP is Linux x86-64 terminal, live one-to-one text, locally generated identity, accepted/pinned contacts with separate optional independent verification, unified signed card/QR/link and explicit requests, reciprocal discovery, opt-in LAN/DHT, automatic permitted direct/relay, simple settings, replaceable signed bootstrap and no central registry. Normal product builds must generate validated distributables for every supported target in repository-root `dist/`, without automatically publishing. The later decisions supersede conflicting earlier first-MVP UX/authorization instructions; D06-C, prior technical/assurance rules, deferred scope and all original charter goals remain.  [Binding execution plan](recovery/FINISH-PRODUCTION-MVP.md). Existing technical/historical content below is retained; it is not evidence of new implementation.

**UmbraVOX has not been independently verified.**
**No outside experts have checked its security yet.** The client says so on
its start, unlock and lock screens, in Help and About, in `--help`, on the
second line of `--version`, at headless and relay start, and as "No outside
review" in the menu bar. No option hides it.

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

**Distributables (MVP-BUILD-01).** A successful `./uv build` also builds the strict profile and writes `dist/`: `BUILD-MANIFEST.json` (run, source commit and dirty state, target registry, toolchain, per-target digest and smoke checks), `SHA256SUMS` and one package per required target of `packaging/targets.json` (now `linux-x86_64/umbravox-<version>-linux-x86_64-strict.tar.gz`). The package is smoke tested in the VM from its extracted bytes before `dist/` is written; a failed build leaves no `dist/` (an earlier one is moved to `build/dist-previous/`, marked not current). `./uv check dist` checks that `dist/` is the untampered output of a build of the current checkout. These packages are **unsigned development builds, not releases**; nothing is signed or published by a build. Install: `tar -xzf umbravox-<version>-linux-x86_64-strict.tar.gz`, then `umbravox-<version>-linux-x86_64-strict/bin/umbravox --version` (see `share/doc/umbravox/INSTALL.txt` inside the package).

## Known intentionally blocked commands

`./uv test ephemeral`, `./uv test e2e`, `./uv test deferred`, `./uv check pre-release`, and `./uv release linux` are blocked until replacement gates and release packaging exist. Never override or remove the block to obtain green results. `./uv test secure-mvp` and `./uv release secure-mvp` are proposed names, not implemented commands. The fast aggregate `./uv` and current `./uv test` are development gates only, not production authorization.

## Planned user workflow (not implemented/verified)

The owner-approved MVP must provide an installed-client guide with first launch, identity creation/unlock (if durable mode selected), discoverability consent, find/add/invite, out-of-band full identity verification, authenticated chat and delivery indicators, reconnect, lock/exit and remove/reset contact. LAN and independent DHT discovery plus optional private rendezvous/live relay and protected durable identities are required. Ship documented self-hostable/project-opt-in service deployment with actual cross-network evidence and no mandatory project dependency. Group create/invite/verify/join/leave/remove/rekey and live delivery are required. Never treat discovered endpoints as verified contacts. No offline delivery, history or media in MVP. See the user journey and threat boundaries in recovery/USABLE-MVP.md. Install/update/uninstall and operator instructions become release requirements under MVP-10; do not invent commands for nonexistent runtime features.

## Configuration file and switches (owner decision S2, 2026-12-18)

UmbraVOX reads no environment variables. Its launch options come from a
configuration file and from command switches; a switch wins over the file.

- **Data directory:** `--data DIR`, default `~/.umbravox`. For development
  keep it in the project: `umbravox --data .umbravox-data`.
- **Configuration file:** `DATA/config`, or `--config FILE`. A missing
  default file is fine (everything off); a missing file named by `--config`
  stops the start. `--no-config` ignores the file.
- **Format:** one `key = value` per line, `#` starts a comment, on/off
  options take `on` or `off`, an empty value means unset. The file is read
  strictly: an unknown key, a key given twice, a line that is not
  `key = value` or a bad value stops the start (exit 2), and so does a file
  that is not yours or that others can write. The old `config_hash_pin` key
  is refused (it was kept in the file it checked, so it checked nothing).
- **Switches:** every key is also a switch, with dashes: `debug_log` is
  `--debug-log`; an on/off switch alone means on (`--dht`). `umbravox --help`
  lists them. An unknown argument stops the start. The strict build also
  stops the start on `--ephemeral` and `--enable-plugin NAME` (development
  build options: the strict profile keeps its identity store and has no
  plugin settings), naming the flag and the reason; `umbravox --version`
  prints `umbravox <version> profile=<strict|development>
  build=<standard|chaste-only>` (`profile` is the release profile, `build`
  the compile flavour). `umbravox-headless --help` (or `-h`) prints its
  usage and exits 0.
- **A server's file:** `umbravox config init --role bootstrap` or
  `--role relay` (with `--data DIR` or `--config FILE`) writes a file with
  every option present and off, mode 0600, never over an existing one;
  edit it, then start.
- **A relay that publishes (off by default):** `relay_publish = on` (or
  `--relay-publish`; already on with `relay_announce = on`) makes `umbravox
  relay` run a DHT node, with `dht_bootstrap` and `relay_dht_port`, and publish
  records its clients cannot send themselves. The relay is not listed
  (`relay_host` is not needed), but other DHT nodes still see its address, it
  answers them and stores their records, and it publishes only while it knows
  nodes in at least 3 other networks.
- **A public relay in the DHT (N1, off by default):** `relay_announce = on`
  (or `--relay-announce`) makes `umbravox relay` run a DHT node of its own
  and publish its entry (host, port, key) every 15 minutes; it needs
  `relay_host` (a public host name or address; the default `<host>` is
  refused) and `dht_bootstrap` nodes, and takes `relay_dht_port` (default
  7854). The start prints the warning: the relay's address and key are
  then public, anyone can list them, a relay sees who connects and when
  (not content), and the process then also serves DHT requests for other
  nodes and stores their sealed records and relay announcements.
  **Clients** list the announced relays in Settings
  (F2) > Discovery > 6: the list is shown with that warning and nothing is
  used until you add one (`a` puts it into the relays prompt; you confirm
  the list, Discovery > 7, which is the only way a relay is configured;
  `r` or the List again button asks the nodes again); the relay is checked
  by the handshake against the key it names when a
  client connects to it. The list is the view of three of your DHT nodes
  and each answers a listing once a minute; nodes keep an announcement for
  an hour. A node lists at most two relays from one network (address
  range), so relays behind one address share those places. Internet
  discovery must be on to list.

## First start, display name and Private Notes

A new identity is asked for a display name first; leave it empty for a random
one. It is kept encrypted with your identity, is the same after a restart, and
is what your contact card carries (Find Nearby announces no name). Plain ASCII, at most 64
characters; Settings > Display name changes it. Messages can be written only in
a conversation that is connected and whose request was accepted; the top line
of the message box says why it is closed. Private Notes last until you quit or
lock and are never saved.

## Identity store passphrase (read before creating one)

In the strict MVP profile the identity and contacts live in an encrypted
store (`DATA/identity.store`, or the `identity_store` option), unlocked by
a passphrase typed with no echo or read from a mode-0600 file named by the
`passphrase_file` option.

The strict build offers one surface on every route: no identity export or
import (the identity never leaves the store), no chat export or import, no
bridge chats, no storage or plugin preferences, no DNS SRV discovery, no
groups and no rendezvous service. The menus, Help, About and the
Preferences tabs (Simple, Discovery, Security, Advanced) do not list them,
and the key, click, command or flag that would reach one is refused with
the reason in the status line or at the start.

**Known weakness (owner decision T15, 2026-12-15; threat model A02b):** the
store key is one HKDF-SHA256 of the passphrase. There is no slow key
stretching until scrypt arrives after the MVP (TODO M36E.BF.17), so anyone
who copies the store file can test passphrases offline at hash speed. The
store is only as strong as the passphrase: use the generated one, or at
least six random diceware words, or random characters mixed with digits or
symbols (the policy below); never a reused or memorable phrase. The
passphrase cannot be recovered; losing it loses the identity. The client
prints this guidance before it creates a new store.

**Passphrase policy (REV-D2).** A new store refuses a weak passphrase on
every route. The entry must reach an estimated 60 bits: at least six
random words, or 16 or more random characters mixing letters with digits
or symbols (a run of three or more letters counts as one dictionary word,
in every script; a common password or an obvious pattern is refused
whatever its length).
The estimate is a floor against the obvious choices, not a measure: a
sentence from a book passes it and is still weak. Leave the entry empty
and the client generates a passphrase (eight words of its own word list,
88 bits, drawn from the system's random source and shown once); write it
down, because the terminal keeps a scrollback, and type it back to
confirm. A typed passphrase is asked twice; after three refusals or
mismatches nothing is created. A passphrase file must hold a passphrase
that passes the same rule (the start stops otherwise, before the store is
written); it is read once, so check its content before the first launch.
An existing store is never judged again.

**Wrong passphrase.** At the start and on the locked screen a wrong
passphrase changes nothing and is asked again (three entries at the
start); the message never offers a reset, because there is none: without
the passphrase the identity in the store cannot be recovered, and the
store file must not be deleted.

| Option (file key / switch) | Meaning |
|----------|---------|
| `identity_store = path` / `--identity-store` | Store location (strict profile default: `DATA/identity.store`). |
| `passphrase_file = path` / `--passphrase-file` | Mode-0600 file with the passphrase, for headless use; never an environment variable. |

## Opt-in network participation (development builds, M40.50)

Nothing below is enabled unless the user sets it (configuration file or
switch, above); a bootstrap list is data, not a trust root.

| Option (file key; switch `--key-with-dashes`) | Meaning |
|----------|---------|
| `port = N` | The chat listener's TCP port. |
| `peers = host:port,…` | Peers connected to at start (Settings > Discovery > 4 turns the source off). Loopback addresses are refused unless `allow_loopback = on` (tests). |
| `debug_log = on` | Write the runtime log `DATA/umbravox.log` (off by default; event names, no content; available in every profile). |
| `dht = on` | Start DHT participation (Noise IK node) with the app. The TUI discovery toggle starts/stops it at runtime. Your presence and contact card records are published only through other nodes, and only while your node knows nodes in at least 3 different networks other than your own (IPv4 /24, IPv6 /48; only nodes that answered count; a node listed by host name counts for the network its connection really went to, once one was made). Otherwise nothing is published: the status line and the Privacy panel say why ("not published: need 3 other networks", "not published: the first nodes did not answer"), and it is tried again. Contacts then reach you only at addresses or relays they already know. A small private network (one LAN, or one or two bootstrap nodes) is too small. A record held back this way is given to a relay you configured, if it publishes (`relay_publish = on` or `relay_announce = on`); each relay asked sees your address together with the record's key. |
| `dht_bootstrap = host:port#keyhex,…` | Bootstrap nodes seeded into the routing table. Untrusted until the handshake authenticates them. |
| `dht_bootstrap_dns = <domain>` | Also take bootstrap nodes from the TXT records of `_umbravox-dht.<domain>`, one `umbravox-dht=host:port#keyhex` entry per record (at most 16). Unset: nothing is queried. The record is not signed: the key in each entry stops impersonation of a listed node, but a spoofed DNS answer can point the node at other nodes, and the query tells your resolver you run UmbraVOX. A configured lookup that fails stops the DHT start. |
| `dht_bootstrap_node = on` | Run this node as a bootstrap node for others: its DHT key is kept in the encrypted identity store (a separate random key, not derived from your identity), so its entry stays the same across restarts, and it prints and logs that entry (`host:port#keyhex`, host from the first advertised endpoint) for you to publish. Such a node is recognisable across restarts; without this option a node makes a new DHT key at every start. Needs the identity store. |
| `advertised_endpoint = host:port,…` | Reachable endpoints published in presence records and your contact card. Nothing is advertised while unset. The chat listener opens only when something tells others where to reach you: an advertised endpoint, or LAN (mDNS) on; never with relay-only on. The status bar shows it (`IN ON` / `IN OFF`). |
| `relays = host:port#keyhex,…` | Relays you use to stay reachable behind NAT: the client keeps a waiting connection there for each accepted contact that gave you a slot, and, with `requests = card`, for your contact card's slot (a holder then sends a card request through it; CONTACT-CARD.md section 3), and your encrypted presence tells those contacts to reach you through it. The relay sees your address and when you talk with whom, never the content; the key in the entry authenticates it. At most 4. None while unset. Also Settings > Discovery > 7, which keeps them in your encrypted identity store; the option applies to each start that sets it and is not stored. With relay-only on the last relay cannot be removed, and only relays you configured are joined, never one only a contact names. |
| `umbravox relay [--data DIR \| --config FILE] --key-file PATH [--port N] [--host HOST]` | Public relay mode, for a server: relays for anyone who configured its entry, printed at start (`host:port#key`). Headless; it never opens your identity store, contacts or chats. Its key file is created mode 0600 and refused if others can read it. It carries strangers' traffic and sees their addresses and timing, never content. `relay_key_file`, `relay_port` and `relay_host` in its configuration file give the same; the switches win. |
| `requests = none\|card` | Who may send you a contact request, for this run (owner decision MVP-S08, 2026-12-18: the named privacy stops are replaced by two settings; the Privacy panel, F5, 1 changes it and keeps it in your encrypted identity store). `none` (default): only your contacts can connect. `card`: contacts, plus a holder of your contact card (F3 > Share My Card (your own card), or Privacy panel k, shows it; it is valid for 14 days (Lifetime: 1, 7, 14, 30 or 90), renewed each time you open it; "New card" makes a new one and every old copy stops working; Show QR (I inverts), Text, Save (picture and link in `DATA/shared/`, readable only by you) and Copy Link (sent to the terminal's clipboard; not every terminal supports it, and other programs may read it); F4 > Manage Contacts verifies, renames, removes and blocks, F4 > Blocked Contacts unblocks) arrives as a request. A request is not a session: it waits (at most 16, 10 minutes, 8 messages held unseen) until you answer it (F4 > Contact Requests, or r in the Privacy panel: View, then Accept, Decline or Block). Accepting makes the peer an accepted contact (UNVERIFIED until you compare fingerprints) and tells the peer at once; the peer's side becomes accepted when that notice arrives, and the two sides exchange their presence capabilities then (owner decisions MVP-S04/S05, 2026-12-18). Users on your local network can be let in separately, for 10 minutes at a time and never stored (Privacy panel n, or Find Nearby), only while Find Nearby is on: F4 > Find Nearby turns discovery on (off at first; your network sees your address, your listen port, a random ID new at each start, and that you run UmbraVOX; a port other than the default can identify you again), lists the IDs found and sends a request to one. While nearby requests are on, any device on your network can ask, get your identity and know you again; the status line says when one did and sent no request. It ends after 10 minutes (waiting requests keep their own 10 minutes), and with quit, lock, relay-only, offline or Find Nearby off. There is no setting for requests from anyone: apart from the two cases above, a stranger without a contact's or your card's knock is refused before a byte of your identity is sent. A blocked key is refused in every setting. A session whose peer you have not verified shows `[?]` before its name and `[UNVERIFIED]` above the input, and gets no file. **Contacts are pending or accepted.** Only an accepted contact can chat as a contact, knock, be accepted inbound, publish or look up presence, or park at a relay; only an accepted contact can be marked verified (verification stays a separate, optional step). F4 > Add Contact with a card (`umbravox://card#...`) shows the card first and stores nothing (a local-network address in it is used only after Tick); with the new card of someone who is already your contact, Update addresses replaces the stored addresses and nothing else; Save only stores the card's identity **pending** and sends nothing; Send Request sends your request with the card's knock, and the contact becomes accepted when the peer accepts. Connecting to a typed address that is no contact's is refused in every setting (a contact's knock or your card's is always required, handshake version 3); a different key at a contact's address never answers, so nothing is taken from it. Blocking removes the contact. A store written by an earlier version opens with its verified contacts accepted and every other contact pending (send or accept a request again), and without the presence capabilities it stored (accepted contacts exchange new ones in their next session); the store is then written in a format the earlier version cannot open. The options apply to each start that sets them and are not stored. |
| `relay_only = on\|off` | Contacts through relays only, for this run (Privacy panel, F5, 2 changes it and keeps it): nothing published to or looked up in the DHT, no mDNS, no direct connection in or out, your contact card without your address; it needs a relay (`relays` or a stored one): `relay_only = on` without one stops the start, and a stored relay-only without one stays on and says so; your relay sees your address and whom you talk to, your contacts do not (they reach you only through relays you configured). Until the identity-hiding handshake (step 4), a relay also learns your identity key. With relay-only on the last relay cannot be removed, and only relays you configured are joined, never one only a contact names. Nothing is asked at start; DHT and LAN (mDNS) stay off until you turn them on (Settings > Discovery > 5 and 1); relay-only turns both off and refuses them; changing who may send requests changes only that. The two settings and both switches are kept in your encrypted identity store; the status bar shows them (`REQUESTS: NONE · DHT OFF · LAN OFF · IN OFF`, and `RELAY ONLY · …` with relay-only on). Also the Privacy panel (F5, a click on the status bar, or Settings > Security > c): requests (1), relay-only (2), nearby requests (n), requests pending (r), your contact card (k), DHT (d), LAN (l), the path (p: direct first with relays as backup, or direct only; kept in the store), Go offline (o: every session and the listener closed, nothing connects, for this run; the identity stays unlocked) and Lock (x; see "Lock, unlock and quit" below). A malformed `relays` entry also stops the start. A `reach = …` line (the named privacy stops, replaced by the two settings) stops the start; a stop an earlier version stored is migrated once to the two settings (penumbra is relay-only on, dusk none, twilight card; daylight and glare become none with a one-time notice). |
| `relay_for_contacts = <port>` | Relay for your verified contacts on this TCP port (only they may wait at it; anyone they gave the slot to can join them there). Offered to them in your encrypted presence with your first advertised host; it needs an advertised endpoint. It carries their traffic and sees their addresses, never content. Off while unset. Also Settings > Discovery > 8, for the session. |
| `rendezvous = host:port` | Opt-in private rendezvous service (self-hosted or project-operated). Not part of the first MVP profile (S2, 2026-12-15; the strict build refuses the key from the file and as a switch, and lists it nowhere); returns in R3.1. |
| `rendezvous_namespace = name` | Record namespace expected from that service (default `rendezvous`); refused in the strict build like `rendezvous`. |

Presence is per contact: after a contact request is accepted the two sides
exchange presence capabilities, so each can find the other; you can then
reach an accepted contact by typing their full fingerprint into the connect
prompt. The handshake verifies the responder against that fingerprint before
anything is sent; an address never authenticates anything by itself. An old
invitation link (`umbravox://invite#…`) is refused: ask for a contact card.

A contact card with no address on it is no dead end (review R03, 2026-12-19):
while `requests = card` and Internet discovery (the DHT switch) are on, your
`advertised_endpoint` addresses and your configured relays are also
published under the card on the discovery network, and whoever holds the
card finds them when the addresses on the card itself do not answer (they are
tried first, for about 20 s at most before the lookup; nothing is looked up if
one connects, and a key is looked up at most once a minute). While Internet discovery
is on, each lookup is sent with two lookups of random keys, and a few such
random lookups go out about every 15 minutes, so the nodes asked cannot
easily tell which one is yours. A connect that needs a lookup can start up to
4 s later for it. You decide:
nothing is published without requests set to card, a card made, an
advertised address or a relay, and discovery on, and nothing in
relay-only, offline or locked. A new card is another slot.
A holder's status says what is off: "The contact card has no address to
connect to, and Internet discovery is off" means the holder's discovery
switch is off, the card carries no address and no relay is there to try.

You need not know your own address (2026-12-19): with `requests = card`,
a card made, discovery on and no `advertised_endpoint`, the program asks
the discovery network's nodes what address they see you at and checks
that the address is your own listener before publishing it under the
card (every 15 minutes; the listener must be open, which needs LAN on or
an advertised endpoint). Behind a NAT without a port forward this
normally finds nothing, and the record then names your relays; a port
forward with another external port is still named by
`advertised_endpoint`. The check does not prove that the Internet can
reach the address (a firewall that admits only your own connections
lets one through); a holder whose dial fails falls back to the card's
addresses and the relays.

A card request also goes through a relay (2026-12-19): while `requests =
card` and you have a card, the program keeps the card's slot parked at each
relay you configured (`relays`, Settings > Discovery > 7), like a contact's
slot, and a holder whose addresses did not connect joins it with the card's
knock; the holder joins the relays the card's record names and its own.
In relay-only this is the only way a card request reaches you or leaves
you: both sides need a relay they both configured, and a relay-only holder
without one is told so. What reaches you is still only a request, decided
by the same rule as a direct one (blocked keys refused, at most 16 pending,
never an automatic acceptance), and the relay sees only the two addresses
and the traffic's shape. A holder of your card can also park in the card's
slot to keep your requests from arriving; that costs you first contact by
card for as long as they do it, and nothing else.

## Lock, unlock and quit (WF-09)

Lock stops everything and releases what the program holds of your secrets
until you enter the passphrase again. It is the stronger action beside Go
offline: offline only stops the network and keeps the identity unlocked.

Reach it with **Ctrl+L**, **F3 > Identity > Lock**, or **x** in the Privacy
panel. In the strict profile it needs the identity store; a development
build started without `identity_store` refuses to lock (it could not
restore the identity) and says so.

Locking closes every session (contacts and requests alike), every pending
outgoing dial and incoming request, stops the listener, the DHT node, the
LAN announcement, presence publication and the relays (parking and
relaying for contacts), clears the screen (drafts, transcripts shown,
dialog text, the card text) and drops what it can reach of
your secrets in memory: the identity's private keys, the unlocked store
with its passphrase, every session's ratchet keys, the knock and
capability caches and the contact list. Work that was in flight when you
locked (a handshake, a dial, a relay circuit) registers nothing afterwards,
also after you unlock again; one log line without secrets says so.

Text you typed but did not send is kept for each conversation, in memory
only, until you lock or quit, or remove or block the contact.

The locked screen offers **Unlock** (Enter or u) and **Quit** (q) only.
Unlock reopens the store with the passphrase: a wrong passphrase keeps you
locked and changes nothing; the right one restores the same identity and
contacts and restarts only what your stored settings allow (the listener
only with an inbound path, DHT and LAN only if their switches are on;
nothing that was off is turned on). A client that was offline before the
lock is still offline after the unlock (Go online with Privacy panel o).

**Reset** (F3 > Identity > Regenerate Key) asks for the passphrase first
(review R06), then confirms irreversibly: a new identity replaces the old
one in the store (your contacts stay), every session ends, the listener
and the relays move to the new identity.

Quit (Ctrl+Q, the menu bar's Q > Quit, or q on the locked screen; the
headless node at the end of its scenario) runs the same teardown: nothing keeps running
and the in-memory secrets are released. Live messages that were not saved
are gone; the status bar says whether messages are saved
(`MESSAGES SAVED` / `MESSAGES NOT SAVED`) and whether the identity is in a
store (`IDENTITY STORED ON THIS DEVICE` / `IDENTITY NOT STORED`).

**What a lock cannot promise.** Clearing memory is best effort, not a
guarantee: the program zeroes the key buffers it owns, but copies the
runtime made, the Haskell heap, RAM, swap, core dumps and the terminal's
scrollback are outside its control (threat model row A62). To reduce them:
turn swap off or encrypt it (the start warns in ephemeral mode when swap
is active), keep core dumps off (the strict profile sets the core-file
limits to zero and marks the process non-dumpable at start, AT-10; a
development build does not), use a terminal without scrollback and clear
it before you lock, and prefer Quit over Lock when you leave the machine.

## Release posture

Linux x86-64 is the approved first target. The extraction chains of owner decision D06-C (own code for AES-256-GCM and SHA-256; portable mlkem-native for ML-KEM-768; portable HACL* for the rest; each third-party one with independent oracles) are required before first production release; all twelve become our own afterwards. Additional platform lanes and remaining full-charter goals continue afterward under recovery/POST-MVP.md. Do not publish sensitive-use binaries until all selected gates pass, exact artifacts are independently reviewed and owner authorizes release. Historical research materials remain under doc/ and attic/.
