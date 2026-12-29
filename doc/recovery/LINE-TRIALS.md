# Three hand trials (standard Debian tools)

"Server" is the rented machine, "home" the computer on the line being tried. Replace helper.example.org.

## How long does a quiet connection survive?

Needs `netcat-openbsd`. Open TCP 7856 on the server for the trial and close it afterwards.

| Step | Where | Command |
|---|---|---|
| 1 | server | `nc -l 7856` |
| 2 | home | `(sleep 300; echo alive-300) \| nc -N helper.example.org 7856` |
| 3 | server | `alive-300` appears: the line keeps a quiet connection that long. Nothing after a minute more: it does not. Ctrl-C. |

Repeat with 60, 120, 300, 600, 1200, 3600 (put the number in both places). Note the longest that works.

## Does the router open a port on request?

**Warning: this opens a port of your home connection to the internet.** Close it with the last command.
Needs `natpmpc` (package `natpmpc`) or `upnpc` (package `miniupnpc`). Listen first: `nc -l 7855`.

| What | NAT-PMP | UPnP (HOME_IP from `hostname -I`) |
|---|---|---|
| open for 10 minutes | `natpmpc -a 7855 7855 tcp 600` | `upnpc -a HOME_IP 7855 7855 TCP 600` |
| see the outside address | `natpmpc` | `upnpc -s` |
| test from the server | `nc -zv OUTSIDE_ADDRESS 7855` | the same |
| **close again** | `natpmpc -a 7855 7855 tcp 0` | `upnpc -d 7855 TCP` |

An error or a time-out means the router does not offer that way. Success here but no connection from the
server usually means carrier NAT.

## From a network that allows only web ports

| Step | Where | Command |
|---|---|---|
| 1 | server, as root (stop anything on 443 first) | `nc -l 443` |
| 2 | that network | `nc -zvw10 helper.example.org 443` |
| 3 | server | `nc -l 7855` (stop the helper first if it runs) |
| 4 | that network | `nc -zvw10 helper.example.org 7855` |

443 works and 7855 does not: a helper on 443 is worth having. This shows only that the port is open, not
that the network lets UmbraVOX's traffic through; try a chat for that.
