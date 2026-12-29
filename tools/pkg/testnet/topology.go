// SPDX-License-Identifier: Apache-2.0

package testnet

import (
	"fmt"
	"net"
	"slices"
	"sort"
	"strings"
)

// Fixed addresses of the test network (doc/recovery/TESTNET.md). The WAN is
// TEST-NET-3 (RFC 5737); the LANs are private; the zone is under .test
// (RFC 6761). None of them leaves the run: the VMs are joined only by QEMU
// sockets on the host.
const (
	WANPrefix  = "203.0.113"
	WANGateway = WANPrefix + ".1"
	DNSAddr    = WANPrefix + ".53"
	Zone       = "umbravox.test"
	DHTRecord  = "_umbravox-dht." + Zone

	// tnTable is the nftables table (bridge family) of the network VM's
	// counters (CounterScript).
	tnTable = "tn"
)

// nftKeywords are words of nft's grammar that a chain of the role scripts
// or of a counter script must not be named after: a keyword is a syntax
// error there ("fwd" was one, 2026-12-19), and so is a quoted name.
var nftKeywords = map[string]bool{
	"nat": true, "filter": true, "forward": true, "prerouting": true, "postrouting": true,
	"input": true, "output": true, "fwd": true, "masquerade": true, "counter": true,
	"bridge": true,
}

// LAN is one segment. A public LAN is routed to the WAN by the network VM;
// a NAT LAN sits behind its own NAT router (a network namespace in the
// network VM) whose outside address is on the WAN.
type LAN struct {
	Name  string // one lower-case letter or short word: "a", "b"
	Index int    // 1..99: the LAN is 10.77.<Index>.0/24
	NAT   bool
	// Prefix replaces 10.77.<Index> on a routed LAN, for a scenario whose
	// hosts must have addresses that count as public. Nothing leaves the run.
	Prefix string
}

// Subnet returns the first three octets of the LAN.
func (l LAN) Subnet() string {
	if l.Prefix != "" {
		return l.Prefix
	}
	return fmt.Sprintf("10.77.%d", l.Index)
}

// Gateway is the network VM's (or the NAT router's) address on the LAN.
func (l LAN) Gateway() string { return l.Subnet() + ".1" }

// NATOutside is the NAT router's address on the WAN.
func (l LAN) NATOutside() string { return fmt.Sprintf("%s.%d", WANPrefix, 100+l.Index) }

// Client is one client VM on a LAN.
type Client struct {
	Name string // "a1": also the VM's directory and socket name
	LAN  string
	Host int // 10..250: the client's address is <subnet>.<Host>
	// Second names a second LAN the client has a NIC on (empty: one NIC).
	// Its link starts down in the guest; a scenario moves the client by
	// taking one link down and the other up.
	Second string
}

// Topology is the network of one run.
type Topology struct {
	LANs    []LAN
	Clients []Client
}

// Address returns a client's address.
func (t Topology) Address(c Client) string {
	l, _ := t.lan(c.LAN)
	return fmt.Sprintf("%s.%d", l.Subnet(), c.Host)
}

func (t Topology) lan(name string) (LAN, bool) {
	for _, l := range t.LANs {
		if l.Name == name {
			return l, true
		}
	}
	return LAN{}, false
}

// otherLAN reports whether name is a LAN of the topology other than own.
func (t Topology) otherLAN(name, own string) bool {
	_, ok := t.lan(name)
	return ok && name != own
}

// secondNIC is the MAC index of client i's second link.
func secondNIC(i int) int { return 128 + i }

// Client returns the client of that name.
func (t Topology) Client(name string) (Client, bool) {
	for _, c := range t.Clients {
		if c.Name == name {
			return c, true
		}
	}
	return Client{}, false
}

// Validate rejects a topology the scripts cannot build: unknown or duplicate
// names, indexes or addresses out of range, names that are not short
// identifiers (they become interface, namespace and file names).
func (t Topology) Validate() error {
	seen := map[string]bool{}
	if err := t.validateLANs(seen); err != nil {
		return err
	}
	if err := t.validateClients(seen); err != nil {
		return err
	}
	if len(t.Clients) > 24 {
		return fmt.Errorf("at most 24 clients (one NIC each on the network VM)")
	}
	return nil
}

func (t Topology) validateLANs(seen map[string]bool) error {
	idx := map[int]bool{}
	for _, l := range t.LANs {
		if !ident(l.Name, 6) || seen["lan:"+l.Name] {
			return fmt.Errorf("bad or duplicate LAN name %q", l.Name)
		}
		if l.Index < 1 || l.Index > 99 || idx[l.Index] {
			return fmt.Errorf("bad or duplicate LAN index %d", l.Index)
		}
		if !publicPrefix(l) {
			return fmt.Errorf("LAN %s: bad prefix %q", l.Name, l.Prefix)
		}
		seen["lan:"+l.Name], idx[l.Index] = true, true
	}
	return nil
}

// publicPrefix: none, or three octets outside the lab's own ranges on a
// routed LAN.
func publicPrefix(l LAN) bool {
	if l.Prefix == "" {
		return true
	}
	ip := net.ParseIP(l.Prefix + ".1").To4()
	return !l.NAT && ip != nil && !ip.IsPrivate() && ip.IsGlobalUnicast() && l.Prefix != WANPrefix
}

func (t Topology) validateClients(seen map[string]bool) error {
	addrs := map[string]bool{}
	for _, c := range t.Clients {
		if err := t.validateClient(c, seen, addrs); err != nil {
			return err
		}
		if c.Second != "" && !t.otherLAN(c.Second, c.LAN) {
			return fmt.Errorf("client %s: bad second LAN %q", c.Name, c.Second)
		}
		seen["vm:"+c.Name], addrs[t.Address(c)] = true, true
	}
	return nil
}

func (t Topology) validateClient(c Client, seen, addrs map[string]bool) error {
	if !ident(c.Name, 8) || seen["vm:"+c.Name] || c.Name == "net" {
		return fmt.Errorf("bad or duplicate client name %q", c.Name)
	}
	if _, ok := t.lan(c.LAN); !ok {
		return fmt.Errorf("client %s on unknown LAN %q", c.Name, c.LAN)
	}
	if c.Host < 10 || c.Host > 250 || addrs[t.Address(c)] {
		return fmt.Errorf("bad or duplicate address for client %s", c.Name)
	}
	return nil
}

func ident(s string, maxLen int) bool {
	if s == "" || len(s) > maxLen {
		return false
	}
	for _, r := range s {
		if !(isLower(r) || isDigit(r)) {
			return false
		}
	}
	return isLower(rune(s[0]))
}

func isLower(r rune) bool { return r >= 'a' && r <= 'z' }

func isDigit(r rune) bool { return r >= '0' && r <= '9' }

// MAC returns the deterministic MAC address of client i's link: the client
// side and the network VM side differ in the fifth octet, so the two ends of
// one link are distinct.
func MAC(i int, networkSide bool) string {
	side := 0x10
	if networkSide {
		side = 0x20
	}
	return fmt.Sprintf("52:54:00:77:%02x:%02x", side, i)
}

// ShellQuote quotes a string for bash.
func ShellQuote(s string) string {
	return "'" + strings.ReplaceAll(s, "'", `'\''`) + "'"
}

// commonPrelude is shared by both role scripts: logging and the control
// channel. The harness writes /output/ctl/<seq>.sh (renamed into place); the
// guest runs each once, in order, writes <seq>.out and then <seq>.done with
// the exit status. The file "stop" ends the loop and the VM powers off.
const commonPrelude = `set -u
export PATH=/run/current-system/sw/bin:/run/current-system/sw/sbin:$PATH
say() { echo "[$(date +%H:%M:%S)] $*"; }
ctl_loop() {
    mkdir -p /output/ctl
    while [ ! -e /output/ctl/stop ]; do
        for f in $(ls /output/ctl/ 2>/dev/null | grep -E '^[0-9]+\.sh$' | sort -n); do
            b=/output/ctl/${f%.sh}
            [ -e "$b.done" ] && continue
            say "ctl $f"
            bash "/output/ctl/$f" > "$b.out" 2>&1
            echo $? > "$b.done.tmp" && mv "$b.done.tmp" "$b.done"
        done
        sleep 0.2
    done
    say "stop"
}
`

// NetworkScript returns the role script of the network VM: one bridge per
// public LAN in the root namespace (routed to the WAN), one namespace per
// NAT LAN (bridge, masquerade to its outside address), the WAN bridge, and
// dnsmasq answering only the test zone on the WAN and the public LANs.
// A NIC is found by its MAC, so the order of the devices does not matter.
func NetworkScript(t Topology) (string, error) {
	if err := t.Validate(); err != nil {
		return "", err
	}
	var b strings.Builder
	b.WriteString(commonPrelude)
	b.WriteString(`set -x
nic() { for d in /sys/class/net/*; do [ "$(cat "$d/address")" = "$1" ] && { basename "$d"; return 0; }; done; echo "no NIC with MAC $1" >&2; return 1; }
ip link set lo up
sysctl -qw net.ipv4.ip_forward=1
ip link add br-wan type bridge
ip addr add ` + WANGateway + `/24 dev br-wan
ip addr add ` + DNSAddr + `/24 dev br-wan
ip link set br-wan up
`)
	listen := []string{DNSAddr}
	lans := append([]LAN(nil), t.LANs...)
	sort.Slice(lans, func(i, j int) bool { return lans[i].Index < lans[j].Index })
	for _, l := range lans {
		br := "br-" + l.Name
		if !l.NAT {
			fmt.Fprintf(&b, "ip link add %s type bridge\nip addr add %s/24 dev %s\nip link set %s up\n",
				br, l.Gateway(), br, br)
			listen = append(listen, l.Gateway())
			continue
		}
		ns := "nat-" + l.Name
		v := "v" + l.Name
		fmt.Fprintf(&b, `ip netns add %[1]s
ip link add %[2]s type veth peer name %[2]s-wan
ip link set %[2]s netns %[1]s
ip link set %[2]s-wan master br-wan up
ip -n %[1]s link set lo up
ip -n %[1]s addr add %[3]s/24 dev %[2]s
ip -n %[1]s link set %[2]s up
ip -n %[1]s route add default via %[4]s
ip -n %[1]s link add %[5]s type bridge
ip -n %[1]s addr add %[6]s/24 dev %[5]s
ip -n %[1]s link set %[5]s up
ip netns exec %[1]s sysctl -qw net.ipv4.ip_forward=1
ip netns exec %[1]s nft -f - <<'NFT'
table ip nat {
    chain wan-nat { type nat hook postrouting priority 100; oifname "%[2]s" masquerade; }
}
table ip filter {
    # The chain names are plain identifiers that are not words of nft's
    # grammar: a keyword such as "fwd" (the forward statement) is a syntax
    # error there, and a quoted name is refused as well (observed
    # 2026-12-19: an unquoted "fwd" failed and no NAT LAN reached the WAN).
    chain lan-filter { type filter hook forward priority 0; policy drop;
        ct state established,related accept
        iifname "%[5]s" accept
    }
}
NFT
`, ns, v, l.NATOutside(), WANGateway, br, l.Gateway())
	}
	b.WriteString("mkdir -p /run/tn\n")
	for _, l := range lans {
		if l.NAT {
			// What leaves a NAT: a client's own port is in the NAT's namespace, where no counter looks.
			fmt.Fprintf(&b, "echo v%s-wan > /run/tn/nic-%s\n", l.Name, OutsidePort(l.Name))
		}
	}
	for i, c := range t.Clients {
		l, _ := t.lan(c.LAN)
		attachPort(&b, l, MAC(i, true), c.Name)
		if second, ok := t.lan(c.Second); ok {
			attachPort(&b, second, MAC(secondNIC(i), true), c.Name+"-b")
		}
	}
	fmt.Fprintf(&b, `set +x
mkdir -p /run/tn
: > /run/tn/dns.conf
[ -r /output/dns.conf ] && cp /output/dns.conf /run/tn/dns.conf
dns_start() {
    dnsmasq --keep-in-foreground --no-resolv --no-hosts --no-poll --bind-interfaces \
        --port=53 %s --local=/%s/ --conf-file=/run/tn/dns.conf \
        --log-queries --log-facility=/output/dns.log &
    echo $! > /run/tn/dns.pid
}
dns_stop() { [ -r /run/tn/dns.pid ] && kill "$(cat /run/tn/dns.pid)" 2>/dev/null; sleep 0.5; rm -f /run/tn/dns.pid; }
# ctl helper: dns_reload copies /output/dns.conf (written by the harness) and restarts dnsmasq.
dns_reload() { dns_stop; cp /output/dns.conf /run/tn/dns.conf 2>/dev/null || : > /run/tn/dns.conf; dns_start; }
export -f dns_start dns_stop dns_reload say
dns_start
sleep 1
ip -br addr > /output/net-addr.txt 2>&1
for n in $(ip netns list | cut -d' ' -f1); do echo "== $n"; ip -n "$n" -br addr; done >> /output/net-addr.txt 2>&1
echo ready > /output/ready
say "network ready"
ctl_loop
dns_stop
`, listenArgs(listen), Zone)
	return b.String(), nil
}

// attachPort puts the network VM's NIC with that MAC on the LAN's bridge.
// /run/tn/nic-<port> names the port, for control scripts that count its
// traffic (the lan scenario).
func attachPort(b *strings.Builder, l LAN, mac, port string) {
	br := "br-" + l.Name
	fmt.Fprintf(b, "i=$(nic %s) || exit 3\necho \"$i\" > /run/tn/nic-%s\n", mac, port)
	if l.NAT {
		ns := "nat-" + l.Name
		fmt.Fprintf(b, "ip link set \"$i\" netns %s\nip -n %s link set \"$i\" master %s up\n", ns, ns, br)
		return
	}
	fmt.Fprintf(b, "ip link set \"$i\" master %s up\n", br)
}

func listenArgs(addrs []string) string {
	var parts []string
	for _, a := range addrs {
		parts = append(parts, "--listen-address="+a)
	}
	return strings.Join(parts, " ")
}

// ClientOptions are what a client VM runs.
type ClientOptions struct {
	Rows, Cols int               // terminal size of the console
	Config     map[string]string // the client's configuration file (key = value; S2: no environment variables)
	Args       []string          // client arguments
	StartApp   bool              // start the client at boot (otherwise only by ctl)
	Package    Package           // the dist/ package the VM installs and runs (required)
	DiskData   bool              // keep /work/data on the VM's disk (/work is a tmpfs: a reboot empties it)
}

// checkClient returns the LAN of the client when the topology and the package
// can be scripted.
func checkClient(t Topology, c Client, pkg Package) (LAN, error) {
	var none LAN
	if err := t.Validate(); err != nil {
		return none, err
	}
	if err := pkg.validate(); err != nil {
		if pkg == (Package{}) {
			return none, ErrNoPackage
		}
		return none, fmt.Errorf("package: %w", err)
	}
	l, ok := t.lan(c.LAN)
	if !ok {
		return none, fmt.Errorf("unknown LAN %q", c.LAN)
	}
	return l, nil
}

// clientConfig is the shell that writes the client's configuration file.
func clientConfig(config map[string]string) (*strings.Builder, error) {
	var conf strings.Builder
	conf.WriteString("echo 'debug_log = on' > /work/data/config\n")
	keys := make([]string, 0, len(config))
	for k := range config {
		keys = append(keys, k)
	}
	sort.Strings(keys)
	for _, k := range keys {
		if !configKey(k) {
			return nil, fmt.Errorf("bad configuration key %q", k)
		}
		if strings.ContainsAny(config[k], "\n\r") {
			return nil, fmt.Errorf("configuration value of %q has a line break", k)
		}
		fmt.Fprintf(&conf, "echo %s >> /work/data/config\n", ShellQuote(k+" = "+config[k]))
	}
	conf.WriteString("chmod 600 /work/data/config\n")
	return &conf, nil
}

// ClientScript returns the role script of a client VM: its address, default
// route and resolver, the package disk, the installation of the package
// the harness verified in dist/ (pkg_install: the archive's digest
// against the build's SHA256SUMS, unpacked under InstallDir, the
// installed launcher's version line to the output share), and the
// client on its virtio console /dev/hvc0 (a new session with the console
// as its controlling terminal, so the TUI has a real /dev/tty; the kernel
// module is loaded at boot by the image and probed again here, and the
// role fails when the console is missing). The client's data directory is
// /work/data, holding its configuration file (debug_log on, then
// o.Config); its event log is mirrored to /output once a second.
// app_start, app_stop and conf_set (change one key of the configuration,
// or remove it with no value) are exported for control scripts. app_start
// sets the terminal size on the client's own stdin after the tty is
// opened: a serial port's window size lives in its tty, which is released
// when the last descriptor closes, so a stty before the start did not
// reach the client ("Terminal size: 0x0", the lan run of 2026-12-19).
func ClientScript(t Topology, c Client, o ClientOptions) (string, error) {
	l, err := checkClient(t, c, o.Package)
	if err != nil {
		return "", err
	}
	if o.Rows <= 0 || o.Cols <= 0 {
		o.Rows, o.Cols = 40, 132
	}
	conf, err := clientConfig(o.Config)
	if err != nil {
		return "", err
	}
	var args []string
	for _, a := range o.Args {
		args = append(args, ShellQuote(a))
	}
	var b strings.Builder
	b.WriteString(commonPrelude)
	b.WriteString(bootRecord)
	fmt.Fprintf(&b, `set -x
ip link set lo up
%s
ip addr add %s/24 dev "$i"
ip link set "$i" up
ip route add default via %s
rm -f /etc/resolv.conf
echo "nameserver %s" > /etc/resolv.conf
mkdir -p /app
mount -o ro -t ext4 /dev/vdc /app || exit 4
set +x
# pkg_install TARGET FILE SHA256 ROOT installs the package the harness
# verified in dist/ (packaging/linux-x86_64/INSTALL.txt): the package disk
# (/app) carries the build's SHA256SUMS and the archive at TARGET/FILE; the
# archive's digest must be SHA256 and the line SHA256SUMS holds for it;
# then it is unpacked under /opt/umbravox into ROOT, whose launcher must
# run. The digest the VM computed and the installed version line go to
# the output share: the harness compares them with the manifest's.
pkg_install() {
    [ -r /app/SHA256SUMS ] && [ -r "/app/$1/$2" ] || { echo "no package on the package disk: $1/$2" >&2; return 6; }
    got=$(sha256sum "/app/$1/$2" | cut -d' ' -f1) || return 7
    [ "$got" = "$3" ] || { echo "package digest $got, the verified package is $3" >&2; return 7; }
    (cd /app && sha256sum --check --strict --status SHA256SUMS) || { echo "the build's SHA256SUMS does not match the package disk" >&2; return 7; }
    mkdir -p %s
    tar -C %s -xzf "/app/$1/$2" || { echo "unpacking the package failed" >&2; return 8; }
    [ -x "%s/$4/bin/umbravox" ] && [ -x "%s/$4/libexec/umbravox" ] || { echo "the installed package lacks its program" >&2; return 9; }
    "%s/$4/bin/umbravox" --version > /output/installed-version.txt 2>&1 || { echo "the installed launcher failed:" >&2; cat /output/installed-version.txt >&2; return 10; }
    sed -i '2,$d' /output/installed-version.txt
    printf '%%s  %%s\n' "$got" "$1/$2" > /output/installed-sha256.txt
    cp /app/INSTALL.json /output/INSTALL.json
    echo "installed $1/$2 (sha256 $got) as %s/$4: $(cat /output/installed-version.txt)"
}
export HOME=/root TERM=xterm-256color LANG=C.UTF-8
mkdir -p /work/data && chmod 700 /work/data
modprobe virtio_console 2>/dev/null
for i in 1 2 3 4 5 6 7 8 9 10; do [ -e /dev/hvc0 ] && break; sleep 1; done
[ -e /dev/hvc0 ] || { echo "no /dev/hvc0: the virtio console is missing" >&2; exit 5; }
systemctl stop serial-getty@hvc0.service 2>/dev/null || true
pkg_install %s %s %s %s || { rc=$?; echo "TESTNET_INSTALL=FAIL rc=$rc" >&2; exit $rc; }
%sapp_start() {
    ( setsid --ctty --wait sh -c 'stty rows %d cols %d && exec "$@"' umbravox %s %s </dev/hvc0 >/dev/hvc0 2>&1; echo $? > /output/app-exit ) &
    sleep 0.5
    pgrep -f %s | head -1 > /run/app.pid
}
app_stop() { pkill -TERM -f %s; sleep 2; pkill -KILL -f %s; true; }
conf_set() {
    grep -v "^$1 = " /work/data/config > /work/data/config.new || true
    if [ -n "$2" ]; then echo "$1 = $2" >> /work/data/config.new; fi
    mv -f /work/data/config.new /work/data/config && chmod 600 /work/data/config
}
export -f app_start app_stop conf_set say
( while :; do cp -f /work/data/umbravox.log /output/umbravox.log 2>/dev/null; sleep 1; done ) &
ip -br addr > /output/net-addr.txt 2>&1
`, t.pickNIC(c), t.Address(c), l.Gateway(), DNSAddr,
		InstallDir, InstallDir, InstallDir, InstallDir, InstallDir, InstallDir,
		ShellQuote(o.Package.Target), ShellQuote(o.Package.File), ShellQuote(o.Package.SHA256), ShellQuote(o.Package.Root),
		dataDisk(o.DiskData)+conf.String(), o.Rows, o.Cols, ShellQuote(o.Package.Installed()+"/bin/umbravox"), strings.Join(args, " "),
		ShellQuote(o.Package.Installed()+"/bin/umbravox"),
		ShellQuote(o.Package.Installed()+"/bin/umbravox"), ShellQuote(o.Package.Installed()+"/bin/umbravox"))
	if o.StartApp {
		b.WriteString("app_start\n")
	}
	b.WriteString(`echo ready > /output/ready
say "client ready"
ctl_loop
app_stop
cp -f /work/data/umbravox.log /output/umbravox.log 2>/dev/null || true
`)
	return b.String(), nil
}

// pickNIC sets $i to the client's first NIC. With a second one both are
// found by MAC, named in /output/nics (first, second) and the second is
// left down.
func (t Topology) pickNIC(c Client) string {
	if c.Second == "" {
		return `i=$(ls /sys/class/net | grep -v '^lo$' | head -1)`
	}
	n := slices.IndexFunc(t.Clients, func(o Client) bool { return o.Name == c.Name })
	return fmt.Sprintf(`nic() { for d in /sys/class/net/*; do [ "$(cat "$d/address")" = "$1" ] && { basename "$d"; return 0; }; done; return 1; }
i=$(nic %s) || exit 3
j=$(nic %s) || exit 3
ip link set "$j" down
echo "$i $j" > /output/nics`, MAC(n, false), MAC(secondNIC(n), false))
}

// dataDisk mounts a directory of the root file system over the client's
// data directory, so that it is there after a reboot.
func dataDisk(on bool) string {
	if !on {
		return ""
	}
	return "mkdir -p /var/lib/uat-data && chmod 700 /var/lib/uat-data && sync && " +
		"mount --bind /var/lib/uat-data /work/data || exit 11\n"
}

func configKey(s string) bool {
	if s == "" {
		return false
	}
	for i, r := range s {
		if !(r == '_' || isLower(r) || i > 0 && isDigit(r)) {
			return false
		}
	}
	return true
}

// OutsidePort is the counter name of the outside of the NAT of a LAN.
func OutsidePort(lan string) string { return lan + "out" }
