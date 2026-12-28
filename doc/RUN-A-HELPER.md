# Run a helper

A helper is a computer that passes encrypted UmbraVOX messages between
people, so that they need not connect to each other directly. The program
calls it a *relay*.

**UmbraVOX has not been independently verified.**
**No outside experts have checked its security yet.**

## What a helper sees

It sees the internet addresses of those who connect to it, who talks with
whom, when, and how much they send. While it is the only helper people use, it
sees all of that for them. It does not see what they write, their names or
their contact lists: messages are encrypted from one person to the other before
they reach it.

## What you need

- A small server with a public address, x86-64 with SSE4.2, 1 GB of memory,
  running Debian 12 or 13. (The commands below were tried on Debian 13.)
- Recommended: a name such as `helper.example.org` that points to it. With a
  name you can change the address later. With a bare address you cannot.
- The package `umbravox-…-linux-x86_64-strict.tar.gz` and its `SHA256SUMS`.

All commands below run as root (log in as root, or run `sudo -i` first),
except where they say "on your computer". Replace `helper.example.org` with
your name or address.

## 1. Copy the package and check it

On your computer:

    scp umbravox-*-linux-x86_64-strict.tar.gz SHA256SUMS root@helper.example.org:

On the server:

    grep "$(sha256sum umbravox-*.tar.gz | cut -d' ' -f1)" SHA256SUMS

This must print exactly one line, ending in the package's file name. If it
prints nothing, stop: the file is not the one the list describes.

## 2. Install

    mkdir -p /opt/umbravox
    N=$(basename umbravox-*.tar.gz .tar.gz)
    tar -C /opt/umbravox -xzf "$N.tar.gz"
    ln -sfn "/opt/umbravox/$N" /opt/umbravox/current
    /opt/umbravox/current/bin/umbravox --version

## 3. A user of its own

The helper runs as a user that nobody can log in as.

    useradd --system --user-group --home-dir /var/lib/umbravox-helper --shell /usr/sbin/nologin umbravox
    install -d -o umbravox -g umbravox -m 700 /var/lib/umbravox-helper

## 4. Settings

```bash
runuser -u umbravox -- sh -c 'umask 077; cat > /var/lib/umbravox-helper/config' <<'END'
relay_key_file = /var/lib/umbravox-helper/relay.key
relay_port = 7855
relay_host = helper.example.org
END
```

## 5. Open the port

The helper needs one TCP port, 7855. Many providers have a firewall in their
web pages: allow TCP 7855 there. If the server itself runs `ufw`:

    ufw allow 7855/tcp

## 6. Start it, now and at every boot

    cp /opt/umbravox/current/share/umbravox/umbravox-helper.service /etc/systemd/system/
    systemctl daemon-reload
    systemctl enable --now umbravox-helper

## 7. Check it

    systemctl status umbravox-helper --no-pager
    journalctl -u umbravox-helper -n 20 --no-pager

The log must show `Relay entry:` and `Public relay running`. Then, on your
computer:

    nc -zv helper.example.org 7855

It must say that the connection succeeded. If not, look at the firewall.

## 8. The key: make a copy

The helper's key was made at the first start. Show it:

    cat /var/lib/umbravox-helper/relay.key

Keep that line somewhere safe and private. Whoever has it can pretend to be
your helper. If you lose it, the helper gets a new key at the next start, and
every entry code and invitation that names the old one stops working.

To put a saved key back (paste the line, then press Enter and Ctrl-D):

    runuser -u umbravox -- sh -c 'umask 077; cat > /var/lib/umbravox-helper/relay.key'
    systemctl restart umbravox-helper

## 9. Pass on the entry code

    runuser -u umbravox -- /opt/umbravox/current/bin/umbravox relay --data /var/lib/umbravox-helper --entry-code

The line that starts with `umbravox://entry#` is the entry code. Send it to
people who trust you. Whoever uses it shows you their internet address.

A code is valid for 90 days. Before it expires, run the same command again
and pass on the new code.

The code is one line of plain text. To put it in a file, for example to print
it on paper, add `> entry-code.txt` to the command; the file then also holds
the notice lines the program prints first.

## When the address changes

- **You gave a name** (`relay_host = helper.example.org`): point the name at
  the new address. Codes and invitations name the helper by that name, so
  nothing has to be passed on. It can take some minutes until people reach it
  again. Nothing on the helper has to change.
- **You gave a bare address:** codes and invitations made before no longer
  work. Put the new address in `relay_host`, restart the service
  (`systemctl restart umbravox-helper`), and pass on a new code (the command
  above). Whoever takes it is moved to the new address, as long as the key is
  the same.

## Update

Copy and check the new package (step 1; delete the old `.tar.gz` first), then:

    N=$(basename umbravox-*.tar.gz .tar.gz)
    tar -C /opt/umbravox -xzf "$N.tar.gz"
    ln -sfn "/opt/umbravox/$N" /opt/umbravox/current
    cp /opt/umbravox/current/share/umbravox/umbravox-helper.service /etc/systemd/system/
    systemctl daemon-reload
    systemctl restart umbravox-helper

The key and settings stay.

## Stop and remove

    systemctl disable --now umbravox-helper
    rm -r /etc/systemd/system/umbravox-helper.service*
    systemctl daemon-reload

To remove everything, **including the key**:

    userdel umbravox
    rm -r /var/lib/umbravox-helper /opt/umbravox

Close the port in the firewall again.

## Port 443, for networks that allow only web traffic

Some networks let only web ports through. A helper can listen on port 443
instead of 7855 (one port, not both). No web server may use 443 on the same
machine. The traffic is not web traffic, so a network that inspects what it
carries can still block it.

Allow the service to use a port below 1024, without running it as root:

    mkdir -p /etc/systemd/system/umbravox-helper.service.d
    printf '[Service]\nAmbientCapabilities=CAP_NET_BIND_SERVICE\nCapabilityBoundingSet=CAP_NET_BIND_SERVICE\n' > /etc/systemd/system/umbravox-helper.service.d/port443.conf
    sed -i 's/^relay_port = .*/relay_port = 443/' /var/lib/umbravox-helper/config
    systemctl daemon-reload
    systemctl restart umbravox-helper

Open TCP 443 in the firewall, and make a new entry code (step 9).

## Name other helpers (optional)

A helper can tell the people who use it about other helpers. Add one line to
`/var/lib/umbravox-helper/config`, with at most 64 entries separated by
commas, then restart the service:

    relay_helpers = 192.0.2.10:7855#KEY,[2001:db8::10]:7855#KEY

`KEY` is the 64 characters after `#` in that helper's `Relay entry:` line.
Addresses must be numbers, not names. Only list helpers whose owner agrees.

## A helper at home

A computer at home can be a helper if your router has a public address:

1. In the router, forward TCP port 7855 to the computer.
2. Use a name that follows your changing address (your router may offer one)
   as `relay_host`.
3. Follow the steps above. Test from outside your home, for example over a
   phone's mobile network.

Many providers give no public address of their own (this is called *carrier
NAT*). A sign: the router's status page shows an internet address starting
with `10.`, `192.168.`, `172.16.` to `172.31.`, or `100.64.` to `100.127.`.
Behind such a connection the computer can take part in chats, but it cannot
be a helper by itself.
