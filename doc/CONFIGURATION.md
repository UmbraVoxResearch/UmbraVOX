# Configuration

UmbraVOX reads no environment variables. Its options come from a file and from
command switches; a switch wins over the file. Most people need neither: the
settings inside the program are kept in the encrypted identity store. The
[user guide](USER-GUIDE.md) explains them.

## Where options come from

- **Data directory:** `--data DIR`, normally `~/.umbravox`.
- **File:** `config` in the data directory, or `--config FILE`. A missing
  default file is fine. A missing file named by `--config` stops the start.
  `--no-config` ignores the file.
- **Switches:** every option is also a switch, with dashes: `debug_log` is
  `--debug-log`. An on/off switch alone means on.

`umbravox --help` lists all options. `umbravox --version` prints the version
and the profile (`strict` for the release package).

## File format

    # a comment
    ascii = on
    port = 7853

One `key = value` per line. On/off options take `on` or `off`; an empty value
means not set. The start stops with an error (exit code 2) when a key is
unknown or given twice, a line or value is malformed, or the file belongs to
someone else or can be written by others.

`umbravox config init --role bootstrap` and `--role relay` write a file with
the options of that role, all off, readable only by you. They never overwrite
a file.

## Options

### General

| Option | Meaning |
|---|---|
| `ascii = on` | Draw with ASCII only and without colour. |
| `port = N` | TCP port of the chat listener (normally 7853). |
| `debug_log = on` | Write `umbravox.log` in the data directory. It records event names and some connection details, but no message text. |
| `identity_store = PATH` | Where the identity store is (normally `identity.store` in the data directory). |
| `passphrase_file = PATH` | Read the passphrase from this file, which only you may read (mode 0600). For starting without typing. |

### Who can reach you

| Option | Meaning |
|---|---|
| `requests = none` or `card` | Who may send you a contact request, for this run. `none`: only your contacts can connect. `card`: also people who have your contact card. |
| `advertised_endpoint = HOST:PORT,...` | Addresses at which others can reach you. They go into your contact card and your presence records. The chat listener opens only when this is set or Find Nearby is on. |
| `peers = HOST:PORT,...` | Addresses to connect to at the start. Only contacts are accepted there. |
| `allow_loopback = on` | Allow this computer's own addresses in `peers`. For tests. |

### Internet discovery

| Option | Meaning |
|---|---|
| `dht = on` | Turn Internet discovery on for this run. |
| `dht_bootstrap = HOST:PORT#KEY,...` | Starting nodes. The key authenticates each one. |
| `dht_bootstrap_dns = DOMAIN` | Also read starting nodes from the TXT records of `_umbravox-dht.DOMAIN`, one `umbravox-dht=HOST:PORT#KEY` each, at most 16. The records are not signed, and your name server learns that you use UmbraVOX. If the lookup fails, discovery does not start. |
| `dht_bootstrap_node = on` | Act as a starting node with a lasting key. The entry to give to others is printed at the start. |

Your records are published only while your node knows nodes in at least three
networks other than your own. Until then the status line and the privacy
screen say why nothing is published.

### Relays

| Option | Meaning |
|---|---|
| `relays = HOST:PORT#KEY,...` | Relays that keep you reachable behind a home router, at most 4. A relay sees your address and when you talk with whom, never the text. |
| `relay_only = on` | Connect through relays only, for this run. It turns off Internet discovery, Find Nearby and direct connections, and needs a relay. |

`requests`, `relay_only` and `relays` apply to the current run and are not
stored. To keep a setting, change it in the program.

`relay_for_contacts` was removed. A file that still holds it starts the app as
before; the line is ignored and the app says so.

### Running a public relay

`umbravox relay --key-file PATH` runs a relay without a screen. It opens no
identity store, contacts or chats.

| Option | Meaning |
|---|---|
| `relay_key_file = PATH` | The relay's key. Created if missing; refused if others can read it. |
| `relay_port = N` | TCP port. |
| `relay_host = HOST` | Public name or address shown in the relay's entry. |
| `relay_helpers = ADDRESS:PORT#KEY,...` | Other relays to name to clients that ask, at most 64. Numeric addresses only; add `#ANNOUNCEKEY` when known. |
| `relay_announce = on` | List the relay publicly on the discovery network. Needs `relay_host` and `dht_bootstrap`. |
| `relay_publish = on` | Publish records for the relay's clients without listing the relay. Needs `dht_bootstrap`. Included in `relay_announce`. |
| `relay_dht_port = N` | Port of the relay's own discovery node (normally 7854). |

With either of the last two switches the relay also serves the discovery
network: it answers other nodes, stores their encrypted records and shows them
its address. The [user guide](USER-GUIDE.md#15-run-a-starting-node-or-a-relay)
explains how to run a relay or a starting node.
[Run a helper](RUN-A-HELPER.md) is the step-by-step guide for a server.

## The passphrase

The identity store is protected by its passphrase alone. In this version the
passphrase becomes a key in one fast step, so somebody who copies the file can
try many passphrases quickly. Use the one the program makes for you (eight
random words), or at least six random words of your own.

A new passphrase must reach an estimated strength of 60 bits. That estimate
catches obvious choices only: a sentence from a book passes it and is still
weak. A lost passphrase cannot be recovered.

## Refused options

The release package refuses `--ephemeral`, `--enable-plugin`, `rendezvous` and
`rendezvous_namespace`; they belong to development builds. Two options of
earlier versions, `config_hash_pin` and `reach`, stop the start with an
explanation.
