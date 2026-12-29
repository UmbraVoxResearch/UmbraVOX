// SPDX-License-Identifier: Apache-2.0

package testnet

import (
	"fmt"
	"net"
	"os"
	"os/exec"
	"path/filepath"
	"regexp"
	"strconv"
	"strings"
	"sync"
	"testing"
	"time"
)

func TestScreenPositioningAndErase(t *testing.T) {
	s := NewScreen(5, 20)
	s.Write([]byte("\x1b[2J\x1b[H\x1b[1;31mhello\x1b[0m"))
	s.Write([]byte("\x1b[3;5Hworld"))
	s.Write([]byte("\x1b[?25l\x1b[?1000h\x1b]0;title\x07"))
	lines := strings.Split(s.Text(), "\n")
	if lines[0] != "hello" || lines[2] != "    world" {
		t.Fatalf("screen:\n%s", s.Text())
	}
	s.Write([]byte("\x1b[3;7H\x1b[K"))
	if got := strings.Split(s.Text(), "\n")[2]; got != "    wo" {
		t.Fatalf("erase to end of line: %q", got)
	}
	s.Write([]byte("\x1b[2J"))
	if strings.TrimSpace(s.Text()) != "" {
		t.Fatalf("clear: %q", s.Text())
	}
}

func TestScreenUTF8SplitAcrossWrites(t *testing.T) {
	s := NewScreen(2, 10)
	b := []byte("╭─x")
	s.Write(b[:2])
	s.Write(b[2:])
	if got := strings.Split(s.Text(), "\n")[0]; got != "╭─x" {
		t.Fatalf("utf-8 across writes: %q", got)
	}
}

func TestScreenWrapAndScroll(t *testing.T) {
	s := NewScreen(2, 4)
	s.Write([]byte("abcdefgh\r\nij"))
	if s.Text() != "efgh\nij" {
		t.Fatalf("wrap/scroll: %q", s.Text())
	}
}

func TestScreenJoinedBox(t *testing.T) {
	s := NewScreen(4, 12)
	s.Write([]byte("\x1b[1;1H│ umbrav │\x1b[2;1H│ ox://x │"))
	if !strings.Contains(s.Joined(), "umbravox://x") {
		t.Fatalf("joined: %q", s.Joined())
	}
}

func smokeTopo() Topology {
	return Topology{
		LANs:    []LAN{{Name: "a", Index: 1}, {Name: "b", Index: 2, NAT: true}},
		Clients: []Client{{Name: "a1", LAN: "a", Host: 10}, {Name: "b1", LAN: "b", Host: 10}},
	}
}

// nftKeywords moved to topology.go (CounterScript refuses a keyword as a
// chain name too).

func TestTopologyValidate(t *testing.T) {
	if err := smokeTopo().Validate(); err != nil {
		t.Fatal(err)
	}
	bad := []Topology{
		{LANs: []LAN{{Name: "A", Index: 1}}},
		{LANs: []LAN{{Name: "a", Index: 1}, {Name: "b", Index: 1}}},
		{LANs: []LAN{{Name: "a", Index: 1}}, Clients: []Client{{Name: "x", LAN: "z", Host: 10}}},
		{LANs: []LAN{{Name: "a", Index: 1}}, Clients: []Client{{Name: "x", LAN: "a", Host: 1}}},
		{LANs: []LAN{{Name: "a", Index: 1}}, Clients: []Client{{Name: "x", LAN: "a", Host: 10}, {Name: "y", LAN: "a", Host: 10}}},
		{LANs: []LAN{{Name: "a", Index: 1}}, Clients: []Client{{Name: "net", LAN: "a", Host: 10}}},
		{LANs: []LAN{{Name: "a;rm", Index: 1}}},
	}
	for i, b := range bad {
		if b.Validate() == nil {
			t.Errorf("topology %d accepted", i)
		}
	}
}

func TestNetworkScript(t *testing.T) {
	s, err := NetworkScript(smokeTopo())
	if err != nil {
		t.Fatal(err)
	}
	for _, want := range []string{
		"ip link add br-a type bridge", "ip addr add 10.77.1.1/24 dev br-a",
		"ip netns add nat-b", "masquerade", "ip -n nat-b addr add 203.0.113.102/24 dev vb",
		"i=$(nic " + MAC(0, true) + ")", "i=$(nic " + MAC(1, true) + ")",
		"--listen-address=203.0.113.53", "--listen-address=10.77.1.1", "--local=/umbravox.test/",
		"--no-resolv", "echo ready > /output/ready",
	} {
		if !strings.Contains(s, want) {
			t.Errorf("network script lacks %q", want)
		}
	}
	if strings.Contains(s, "--listen-address=10.77.2.1") {
		t.Error("DNS must not listen inside a NAT LAN")
	}
	checkNFTChains(t, s)
}

// checkNFTChains: the NAT router's chains are plain identifiers, since nft
// takes neither a keyword ("fwd" is its forward statement) nor a quoted name
// there (2026-12-19: both were syntax errors and no NAT LAN reached the WAN).
func checkNFTChains(t *testing.T, s string) {
	t.Helper()
	for _, chain := range regexp.MustCompile(`(?m)^[ \t]*chain (\S+)`).FindAllStringSubmatch(s, -1) {
		if !regexp.MustCompile(`^[a-z][a-z0-9-]*$`).MatchString(chain[1]) {
			t.Errorf("nft chain %s is not a plain identifier", chain[1])
		}
		if nftKeywords[chain[1]] {
			t.Errorf("nft chain %s is a keyword of nft's grammar", chain[1])
		}
	}
	for _, want := range []string{
		`chain wan-nat { type nat hook postrouting priority 100; oifname "vb" masquerade; }`,
		`chain lan-filter { type filter hook forward priority 0; policy drop;`,
		"ct state established,related accept\n        iifname \"br-b\" accept",
	} {
		if !strings.Contains(s, want) {
			t.Errorf("network script lacks %q", want)
		}
	}
}

// testPackage is a dist/ package the role script installs.
var testPackage = Package{Target: "linux-x86_64", File: "umbravox-v0.7.0-linux-x86_64-strict.tar.gz", Root: "umbravox-v0.7.0-linux-x86_64-strict", SHA256: strings.Repeat("ab", 32)}

func TestClientScript(t *testing.T) {
	topo := smokeTopo()
	c, _ := topo.Client("b1")
	s, err := ClientScript(topo, c, ClientOptions{Package: testPackage, Config: map[string]string{"relay_host": "it's"}, Args: []string{"--port", "7853"}, StartApp: true})
	if err != nil {
		t.Fatal(err)
	}
	checkClientScriptText(t, s)
	checkClientScriptRefusals(t, topo, c)
	if strings.Contains(s, "UMBRAVOX_") {
		t.Error("client script sets an environment variable")
	}
	// The role's exit status is the role's, not an optional log copy's (a
	// client that never ran the application has no log: role-exit was 1
	// on every clean stop of the first run, 2026-12-19).
	if !strings.HasSuffix(s, "cp -f /work/data/umbravox.log /output/umbravox.log 2>/dev/null || true\n") {
		t.Errorf("client script does not end with the tolerating log copy:\n%q", s[len(s)-120:])
	}
}

func checkClientScriptText(t *testing.T, s string) {
	t.Helper()
	for _, want := range []string{
		"ip addr add 10.77.2.10/24", "ip route add default via 10.77.2.1",
		"nameserver 203.0.113.53", "echo 'relay_host = it'\\''s' >> /work/data/config",
		"echo 'debug_log = on' > /work/data/config", "conf_set() {",
		// The package disk is read-only; the package is installed from it.
		"mount -o ro -t ext4 /dev/vdc /app || exit 4",
		"pkg_install 'linux-x86_64' 'umbravox-v0.7.0-linux-x86_64-strict.tar.gz' '" + strings.Repeat("ab", 32) + "' 'umbravox-v0.7.0-linux-x86_64-strict' || { rc=$?; echo \"TESTNET_INSTALL=FAIL rc=$rc\" >&2; exit $rc; }\n",
		`[ -r /app/SHA256SUMS ] && [ -r "/app/$1/$2" ] ||`,
		`[ "$got" = "$3" ] || {`,
		`(cd /app && sha256sum --check --strict --status SHA256SUMS) ||`,
		`tar -C /opt/umbravox -xzf "/app/$1/$2" ||`,
		`"/opt/umbravox/$4/bin/umbravox" --version > /output/installed-version.txt 2>&1 ||`,
		`printf '%s  %s\n' "$got" "$1/$2" > /output/installed-sha256.txt`,
		"cp /app/INSTALL.json /output/INSTALL.json",
		// The client is the installed launcher, through the package's own
		// loader (the launcher passes --library-path; no LD_LIBRARY_PATH).
		"sh -c 'stty rows 40 cols 132 && exec \"$@\"' umbravox '/opt/umbravox/umbravox-v0.7.0-linux-x86_64-strict/bin/umbravox' '--port' '7853' </dev/hvc0 >/dev/hvc0 2>&1",
		"pgrep -f '/opt/umbravox/umbravox-v0.7.0-linux-x86_64-strict/bin/umbravox' | head -1 > /run/app.pid",
		"pkill -TERM -f '/opt/umbravox/umbravox-v0.7.0-linux-x86_64-strict/bin/umbravox'",
		"\napp_start\n",
		"modprobe virtio_console", "[ -e /dev/hvc0 ] ||", "systemctl stop serial-getty@hvc0.service",
	} {
		if !strings.Contains(s, want) {
			t.Errorf("client script lacks %q", want)
		}
	}
	for _, unwanted := range []string{"LD_LIBRARY_PATH", "/app/bin/umbravox", "build/runtime"} {
		if strings.Contains(s, unwanted) {
			t.Errorf("client script still names %q", unwanted)
		}
	}
}

func checkClientScriptRefusals(t *testing.T, topo Topology, c Client) {
	t.Helper()
	// Without a package there is no client: the role installs the verified
	// dist/ package, never a built bundle.
	if _, err := ClientScript(topo, c, ClientOptions{StartApp: true}); err != ErrNoPackage {
		t.Errorf("a client without a package: %v", err)
	}
	checkUnsafePackages(t, topo, c)
	if _, err := ClientScript(topo, c, ClientOptions{Package: testPackage, Config: map[string]string{"BAD_KEY": "x"}}); err == nil {
		t.Error("bad configuration key accepted")
	}
	if _, err := ClientScript(topo, c, ClientOptions{Package: testPackage, Config: map[string]string{"peers": "a\nb"}}); err == nil {
		t.Error("configuration value with a line break accepted")
	}
}

func checkUnsafePackages(t *testing.T, topo Topology, c Client) {
	t.Helper()
	for name, bad := range map[string]Package{
		"target":   {Target: "../x", File: testPackage.File, Root: testPackage.Root, SHA256: testPackage.SHA256},
		"file":     {Target: testPackage.Target, File: "a b;rm -rf/.tar.gz", Root: testPackage.Root, SHA256: testPackage.SHA256},
		"root":     {Target: testPackage.Target, File: testPackage.File, Root: "/etc", SHA256: testPackage.SHA256},
		"digest":   {Target: testPackage.Target, File: testPackage.File, Root: testPackage.Root, SHA256: "nothex"},
		"traverse": {Target: testPackage.Target, File: testPackage.File, Root: testPackage.Root, SHA256: testPackage.SHA256},
	} {
		if name == "traverse" {
			bad.File = "../../etc/umbravox.tar.gz"
		}
		if _, err := ClientScript(topo, c, ClientOptions{Package: bad}); err == nil {
			t.Errorf("an unsafe package (%s) accepted", name)
		}
	}
}

func TestPackageNames(t *testing.T) {
	p := testPackage
	if p.Path() != "/app/linux-x86_64/umbravox-v0.7.0-linux-x86_64-strict.tar.gz" || p.Installed() != "/opt/umbravox/umbravox-v0.7.0-linux-x86_64-strict" {
		t.Errorf("paths: %s %s", p.Path(), p.Installed())
	}
	for _, bad := range []Package{{}, {Target: "linux-x86_64", File: "x.tar.gz", Root: "x.tar.gz", SHA256: strings.Repeat("ab", 32)}} {
		if err := bad.validate(); err == nil {
			t.Errorf("accepted %+v", bad)
		}
	}
}

// WaitReady fails at once when the role ended before it was ready (its
// status and the last lines of its log), and returns when "ready" appears.
func TestWaitReady(t *testing.T) {
	dir := t.TempDir()
	vm := &VM{Name: "a1", Files: VMFiles{Output: dir}, done: make(chan struct{})}
	defer close(vm.done)
	go func() {
		time.Sleep(300 * time.Millisecond)
		os.WriteFile(filepath.Join(dir, "role.log"), []byte("l1\nl2\nTESTNET_INSTALL=FAIL rc=7\n"), 0o644)
		os.WriteFile(filepath.Join(dir, "role-exit"), []byte("7\n"), 0o644)
	}()
	err := vm.WaitReady(10 * time.Second)
	if err == nil || !strings.Contains(err.Error(), "status 7") || !strings.Contains(err.Error(), "TESTNET_INSTALL=FAIL rc=7") {
		t.Errorf("a role that ended was not reported: %v", err)
	}
	os.WriteFile(filepath.Join(dir, "ready"), nil, 0o644)
	if err := vm.WaitReady(time.Second); err != nil {
		t.Errorf("ready: %v", err)
	}
	vm2 := &VM{Name: "a2", Files: VMFiles{Output: t.TempDir()}, done: make(chan struct{})}
	defer close(vm2.done)
	if err := vm2.WaitReady(50 * time.Millisecond); err == nil || !strings.Contains(err.Error(), "not ready") {
		t.Errorf("a role that never became ready was not reported: %v", err)
	}
}

func TestQEMUArgs(t *testing.T) {
	f := VMFiles{Overlay: "o", Config: "c", App: "a", Output: "out", Console: "con", TUI: "tui", LinkSock: "l"}
	n := strings.Join(NetworkArgs(smokeTopo(), f, Resources{512, 1}, "/s"), " ")
	for _, want := range []string{"stream,id=l0,server=on,addr.type=unix,addr.path=/s/a1.link", "mac=" + MAC(1, true), "-nodefaults"} {
		if !strings.Contains(n, want) {
			t.Errorf("network args lack %q", want)
		}
	}
	if strings.Contains(n, "-nic user") || strings.Contains(n, "tap") {
		t.Error("network VM must not use the host network")
	}
	c := strings.Join(ClientArgs(1, f, Resources{768, 1}), " ")
	for _, want := range []string{"server=off,reconnect-ms=500", "socket,id=tui,path=tui,server=on,wait=on", "-device virtio-serial-pci,id=vser", "-device virtconsole,chardev=tui,name=umbravox-tui", "mac=" + MAC(1, false)} {
		if !strings.Contains(c, want) {
			t.Errorf("client args lack %q", want)
		}
	}
}

func TestReadFingerprintFromPanel(t *testing.T) {
	s := NewScreen(12, 80)
	s.Write([]byte("\x1b[3;1H│ Your fingerprint:                 │ chat"))
	rows := []string{"0000:1111:2222:3333", "4444:5555:6666:7777", "8888:9999:aaaa:bbbb", "cccc:dddd:eeee:ffff"}
	for i, r := range rows {
		s.Write([]byte("\x1b[" + string(rune('4'+i)) + ";1H│        " + r + "        │ text 1234"))
	}
	fp, err := ReadFingerprint(s.Text())
	if err != nil || fp != strings.Join(rows, ":") {
		t.Fatalf("fingerprint %q, %v", fp, err)
	}
	if _, err := ReadFingerprint("nothing here"); err == nil {
		t.Fatal("no panel accepted")
	}
}

// dialogScreen draws a dialog as the client does (Dialog.hs): the top
// border with its title, one bordered row per line and the bottom border,
// with text of another pane beside it.
func dialogScreen(title string, rows []string) string {
	s := NewScreen(len(rows)+4, 100)
	const width = 60
	line := func(r int, text string) {
		_, _ = s.Write([]byte(fmt.Sprintf("\x1b[%d;1H%s", r, text)))
	}
	head := boxTop(title)
	line(2, "aaaa:bbbb  "+head+strings.Repeat("\u2500", width+1-len([]rune(head))-3)+"[X]\u2510")
	for i, r := range rows {
		line(3+i, "cccc:dddd  \u2502"+r+strings.Repeat(" ", width-len([]rune(r)))+"\u2502 1234:5678")
	}
	line(3+len(rows), "           \u2514"+strings.Repeat("\u2500", width)+"\u2518")
	return s.Text()
}

var testFP = "0000:1111:2222:3333:4444:5555:6666:7777:8888:9999:aaaa:bbbb:cccc:dddd:eeee:ffff"

func TestConversationNumber(t *testing.T) {
	screen := dialogScreen("New Conversation", []string{
		" Your accepted contacts:", "", " 1. nx1i6lc4 c8869735 verified, connected", " 2. leisure d633dad5 unverified"})
	for fp, want := range map[string]string{"c8869735": "1", "d633dad5": "2", "d322abc7": ""} {
		if n, ok := ConversationNumber(screen, fp); n != want || ok != (want != "") {
			t.Errorf("%s: row %q, %v", fp, n, ok)
		}
	}
}

func TestModalBodyAndFingerprint(t *testing.T) {
	screen := dialogScreen("Verify Contact", []string{
		" Their fingerprint:", "   " + testFP[:39], "   " + testFP[40:],
		" " + safetyHeader, "   12345 67890 12345 67890 12345", "   11111 22222 33333 44444 55555",
		"   66666 77777", " Not verified.",
	})
	fp, err := ModalFingerprint(screen, "Verify Contact", "Their fingerprint:")
	if err != nil || fp != testFP {
		t.Fatalf("fingerprint %q, %v", fp, err)
	}
	n, err := SafetyNumber(screen)
	if err != nil || n != "123456789012345678901234511111222223333344444555556666677777" {
		t.Fatalf("safety number %q, %v", n, err)
	}
	if _, ok := ModalBody(screen, "Verify"); ok {
		t.Fatal("a title prefix matched another dialog")
	}
	if _, err := ModalFingerprint(screen, "Contact Request", "Fingerprint:"); err == nil {
		t.Fatal("a fingerprint of a dialog that is not open was accepted")
	}
	short := dialogScreen("Verify Contact", []string{" " + safetyHeader, "   12345", " Not verified."})
	if _, err := SafetyNumber(short); err == nil {
		t.Fatal("a short safety number was accepted")
	}
}

func TestLinkPage(t *testing.T) {
	screen := dialogScreen("Share My Card", []string{
		" This is your own contact card.", " Link, part 2 of 9 (join all parts):", " 0123abcd", " 4567ef", "",
		" [ Close ]  [ Next ]",
	})
	part, parts, text, err := LinkPart(screen)
	if err != nil || part != 2 || parts != 9 || text != "0123abcd4567ef" {
		t.Fatalf("page %d of %d %q, %v", part, parts, text, err)
	}
	if _, _, _, err := LinkPart("no dialog"); err == nil {
		t.Fatal("a page was read from no dialog")
	}
}

// fakeDialog is a client end that redraws the dialog with the next button
// selected at every Tab and records every key.
func fakeDialog(t *testing.T, labels []string) (*Term, func() []string) {
	t.Helper()
	here, there := net.Pipe()
	term := &Term{conn: here, Screen: NewScreen(12, 100)}
	var mu sync.Mutex
	var keys []string
	draw := func(sel int) {
		row := ""
		for i, l := range labels {
			if i == sel {
				row += " " + selected(l)
			} else {
				row += " [ " + l + " ]"
			}
		}
		_, _ = term.Screen.Write([]byte("\x1b[2J\x1b[1;1H" + boxTop("Box") + strings.Repeat("\u2500", 60) + "\u2510\x1b[2;1H\u2502" + row + "\x1b[2;69H\u2502"))
	}
	draw(-1)
	go func() {
		buf, sel := make([]byte, 16), -1
		for {
			n, err := there.Read(buf)
			if err != nil {
				return
			}
			mu.Lock()
			keys = append(keys, string(buf[:n]))
			mu.Unlock()
			if string(buf[:n]) == KeyTab {
				sel = (sel + 1) % len(labels)
				draw(sel)
			}
		}
	}()
	t.Cleanup(func() { _ = here.Close(); _ = there.Close() })
	return term, func() []string { mu.Lock(); defer mu.Unlock(); return append([]string(nil), keys...) }
}

// Enter is sent only once the wanted button is drawn selected; a button the
// dialog does not have is an error without an Enter.
func TestPressSelectsBeforeEnter(t *testing.T) {
	term, keys := fakeDialog(t, []string{"Close", "View 1", "Back"})
	if err := term.Press("Box", "View 1"); err != nil {
		t.Fatal(err)
	}
	time.Sleep(100 * time.Millisecond)
	if got := strings.Join(keys(), ""); got != KeyTab+KeyTab+KeyEnter {
		t.Fatalf("keys %q", got)
	}
	term, keys = fakeDialog(t, []string{"Close", "Back"})
	if err := term.Press("Box", "Accept"); err == nil {
		t.Fatal("a button that is not there was pressed")
	}
	if strings.Contains(strings.Join(keys(), ""), KeyEnter) {
		t.Fatal("Enter was sent without the button selected")
	}
}

func TestReadBootstrapEntry(t *testing.T) {
	key := strings.Repeat("0f", 32)
	got, err := ReadBootstrapEntry("  Network: DHT participation enabled\n  Network: DHT bootstrap entry: 10.77.1.10:7854#" + key + "\n")
	if err != nil || got != "10.77.1.10:7854#"+key {
		t.Fatalf("got %q, %v", got, err)
	}
	if _, err := ReadBootstrapEntry("DHT bootstrap entry: <host>:7854#" + key); err == nil {
		t.Fatal("a placeholder host was accepted")
	}
	if _, err := ReadBootstrapEntry("DHT bootstrap entry: 10.77.1.10:7854#" + key[:60]); err == nil {
		t.Fatal("a short key was accepted")
	}
}

// The raw stream must hold a whole scenario: the cap is far above what a
// run that types cards produces (the manual run of 2026-12-19 passed
// 4 MB before its first card).
func TestScreenRawLimit(t *testing.T) {
	if s := NewScreen(5, 20); s.rawLimit < 64<<20 {
		t.Fatalf("raw cap %d is too small for a scenario", s.rawLimit)
	}
}

func TestScreenResetKeepsRaw(t *testing.T) {
	s := NewScreen(5, 20)
	_, _ = s.Write([]byte("F3 Identity"))
	mark := s.RawLen()
	s.Reset()
	if s.Contains("F3 Identity") {
		t.Fatal("Reset left the old screen")
	}
	_, _ = s.Write([]byte("next run"))
	if !s.Contains("next run") || !strings.HasPrefix(s.Text(), "next run") {
		t.Fatalf("after Reset: %q", s.Text())
	}
	if got := s.RawSince(mark); got != "next run" {
		t.Fatalf("RawSince = %q", got)
	}
	if !strings.Contains(s.Raw(), "F3 Identity") {
		t.Fatal("Reset dropped the raw output")
	}
}

func TestFindText(t *testing.T) {
	screen := "top line\n│ [ New ] [ Rename ] │\n│ [ Browse ] [ Verify ] │"
	row, col, ok := FindText(screen, "[ Browse ]")
	if !ok || row != 2 || col != 2 {
		t.Fatalf("FindText = %d, %d, %v", row, col, ok)
	}
	if _, _, ok := FindText(screen, "[ Missing ]"); ok {
		t.Fatal("found a missing text")
	}
}

func TestNetworkScriptNamesClientPorts(t *testing.T) {
	topo := Topology{
		LANs:    []LAN{{Name: "a", Index: 1}, {Name: "b", Index: 2, NAT: true}},
		Clients: []Client{{Name: "a1", LAN: "a", Host: 10}, {Name: "b1", LAN: "b", Host: 10}},
	}
	s, err := NetworkScript(topo)
	if err != nil {
		t.Fatal(err)
	}
	for _, want := range []string{`> /run/tn/nic-a1`, `> /run/tn/nic-b1`} {
		if !strings.Contains(s, want) {
			t.Fatalf("network script lacks %q", want)
		}
	}
	if strings.Index(s, "mkdir -p /run/tn") > strings.Index(s, "/run/tn/nic-a1") {
		t.Fatal("/run/tn is created after the first port name is written")
	}
}

func TestReadRelayEntry(t *testing.T) {
	key := strings.Repeat("a1", 32)
	got, err := ReadRelayEntry("Relay entry: 10.77.1.10:7855#" + key + "\nPublic relay running\n")
	if err != nil || got != "10.77.1.10:7855#"+key {
		t.Fatalf("got %q, %v", got, err)
	}
	for _, bad := range []string{
		"Relay entry: <host>:7855#" + key,
		"Relay entry: 10.77.1.10:7855#" + key[:60],
		"Relay entry: 10.77.1.10:7855#" + key + "ff",
	} {
		if _, err := ReadRelayEntry(bad); err == nil {
			t.Fatalf("accepted %q", bad)
		}
	}
}

// source reads a file of the client's source tree (the package is
// tools/pkg/testnet; the repository root is three levels up).
func source(t *testing.T, rel string) string {
	t.Helper()
	b, err := os.ReadFile(filepath.Join("..", "..", "..", filepath.FromSlash(rel)))
	if err != nil {
		t.Fatal(err)
	}
	return string(b)
}

// The harness reaches menu items by index: the index is the position in the
// tab's list (Types.hs), read from the source so a moved item fails here,
// not in a VM run.  No item of the Contacts menu may need a capability,
// or a profile would leave it out and move the others.
func TestMenuItemsMatchSource(t *testing.T) {
	types := source(t, "src/UmbraVox/TUI/Types.hs")
	list := regexp.MustCompile(`(?s)allMenuEntries MenuContacts =(.*?)\nallMenuEntries MenuQuit`).FindStringSubmatch(types)
	if list == nil {
		t.Fatal("allMenuEntries MenuContacts not found")
	}
	items := regexp.MustCompile(`\("([^"]+)", (Cmd[A-Za-z]+)\)`).FindAllStringSubmatch(list[1], -1)
	caps := regexp.MustCompile(`(?s)commandCapability cmd = case cmd of(.*?)\n    _ -> Nothing`).FindStringSubmatch(types)
	if caps == nil {
		t.Fatal("commandCapability not found")
	}
	pos := map[string]int{}
	for i, m := range items {
		pos[m[1]] = i
		if regexp.MustCompile(`\b` + m[2] + `\b`).MatchString(caps[1]) {
			t.Errorf("%s needs a capability: the Contacts menu indices differ by profile", m[2])
		}
	}
	checkContactsMenu(t, items, pos)
	lacks(t, "src/UmbraVox/TUI/Input.hs", "KeyF4    -> toggleMenu st MenuContacts")
}

// checkContactsMenu compares the harness's indices with the source's items.
func checkContactsMenu(t *testing.T, items [][]string, pos map[string]int) {
	t.Helper()
	commands := map[string]string{"Invite Someone": "CmdInvite", "Connection": "CmdConnection",
		"Add Contact": "CmdAddContact", "Find Nearby": "CmdFindNearby",
		"Contact Requests": "CmdOpenRequests",
		"Manage Contacts":  "CmdManageContacts", "Blocked Contacts": "CmdBlockedContacts",
		"Remove Contact": "CmdRemoveContact", "Reconnect Contacts": "CmdReconnect"}
	if len(contactsMenu) != len(commands) {
		t.Fatalf("the harness opens %d Contacts items, %d are checked", len(contactsMenu), len(commands))
	}
	for label, ix := range contactsMenu {
		if at, ok := pos[label]; !ok || at != ix || items[ix][2] != commands[label] {
			t.Errorf("%s: item %d in Types.hs (found %t), the harness uses %d for %s", label, at, ok, ix, commands[label])
		}
	}
}

// lacks reports every wanted text a source file does not hold.
func lacks(t *testing.T, file string, wants ...string) {
	t.Helper()
	src := source(t, file)
	for _, want := range wants {
		if !strings.Contains(src, want) {
			t.Errorf("%s lacks %q", file, want)
		}
	}
}

// The contact screens the harness drives: the way buttons are drawn and
// selected, every title, button label and line it waits for.
func TestContactScreensMatchSource(t *testing.T) {
	lacks(t, "src/UmbraVox/TUI/Modal.hs",
		`modalLabels m = "Close" : map fst (mdActions m)`,
		`| mdSelected m == Just i = "*[ " ++ label ++ " ]*"`, `| otherwise = "[ " ++ label ++ " ]"`,
		`KeyTab -> select 1`, `KeyEnter -> maybe (pure ()) (activate close m) (mdSelected m)`)
	lacks(t, "src/UmbraVox/TUI/Contacts/View.hs",
		`mdSelected = Nothing, mdClose = pure (), mdEdit = Nothing, mdJoined = [], mdRows = [] }`)
	lacks(t, "src/UmbraVox/TUI/Input.hs", `'\t'   -> pure KeyTab`, `_ -> modalKey st (closeDialog st) m key`)
	lacks(t, "src/UmbraVox/TUI/Dialog.hs", `titleSeg = "\x2500 " ++ borderTitle lay (ovTitle ov) ++ " "`,
		`top = "\x250C" ++ titleSeg`)
	lacks(t, "src/UmbraVox/TUI/Contacts/AddContact.hs",
		`DlgPrompt "Add Contact"`, `"Contact Card"`, `[("Send Request", send)`,
		`, "Fingerprint:" ] ++ map ("  " ++) (fingerprintRows fp)`)
	lacks(t, "src/UmbraVox/TUI/Contacts/Requests.hs",
		`"Contact Requests" body actions`, `header = "Incoming: " ++ show (length requests) ++ "   Outgoing`,
		`("View " ++ show n, entryView st e)`, `"Contact Request" body`, `[ ("Accept", answer (\cfg -> acceptRequestShown cfg (prClaimedName r)))`, `"Claims to be: "`, `"No name sent."`,
		`, "Fingerprint:" ] ++ map ("  " ++)`)
	lacks(t, "src/UmbraVox/TUI/Contacts/Manage.hs",
		`"Manage Contacts" body actions`, `("View " ++ show n, detailView st (contactFingerprint c))`,
		`"Manage Contact" body actions`, `[ ("Verify", verifyView st fp) | accepted ]`, `"Verify Contact" body`,
		`[ ("Mark Verified", markVerified st fp number)`, `, "Their fingerprint:" ] ++`,
		`[ "`+safetyHeader+`" ] ++ renderSafetyNumber number`, `("Contact verified: " ++ shortFingerprint fp)`)
	lacks(t, "src/UmbraVox/Protocol/QRCode.hs", `renderSafetyNumber digits = map formatRow (groups 25 digits)`,
		`groups 5 row`)
	lacks(t, "src/UmbraVox/TUI/IdentityWarning.hs", `fingerprintRows fp = [ take 39 s, drop 40 s ]`)
	lacks(t, "src/UmbraVox/TUI/Contacts/Share.hs", `"Share My Card" body actions`, `"This is your own contact card."`,
		`"Link, part " ++ show (page' + 1) ++ " of " ++ show (length pages)`, `++ " (join all parts):" ]`,
		`pageButtons 1 page' (length pages)`)
	lacks(t, "src/UmbraVox/TUI/Contacts/View.hs", `[ ("Next", go (page + 1))`)
	lacks(t, "src/UmbraVox/TUI/Contacts/NewConversation.hs", `"New Conversation" body actions`,
		`("Chat " ++ show n, openChat st (contactFingerprint c))`)
	// The link the pages hold is the base64url form ReadCardURI accepts.
	lacks(t, "src/UmbraVox/Identity/Card.hs", `contactCardURI c = encodeContactCard c >>= encodeLink LinkCard`)
	lacks(t, "src/UmbraVox/TUI/Types.hs", `("Share My Card", CmdShowContactCard)`, `("`+identityAnchorItem+`", CmdEditDisplayName)`, `("Reset Identity", CmdOpenRegenKey)`)
	lacks(t, "src/UmbraVox/TUI/Contacts/AddContact.hs", `"  [x] " else "  [ ] ") ++ show (n :: Int) ++ " "`,
		`"Untick " else "Tick ") ++ show`)
}

// What the dht, journeys and nat scenarios wait for in the Settings tabs,
// the Privacy panel and the event log.
func TestNetworkTextsMatchSource(t *testing.T) {
	lacks(t, "src/UmbraVox/TUI/Dialog.hs", `"   `+relaysRow+`        "`,
		`[ "               Now: " ++ publishHoldText why`,
		relaysPrompt+`; empty for none."`)
	lacks(t, "src/UmbraVox/Network/DHT/Stem.hs", `publishHoldText HoldNetworks = "not published: need 3 other networks"`,
		"minStemNetworks = 3")
	lacks(t, "src/UmbraVox/TUI/Input.hs", `handleSettingsDlg st KeyRight = shiftSettingsTab st 1`,
		`then promptRelays st`, `"Relays"`,
		`intercalate "," (map renderRelayEntry entries)`)
	lacks(t, "src/UmbraVox/TUI/RuntimeRelay.hs", `" relay(s) configured and applied"`,
		`mapM_ (sendRelayNotice (asConfig st)) peers`)
	lacks(t, "src/UmbraVox/TUI/Actions/Session.hs", `"relay.notice.received"`)
	lacks(t, "src/UmbraVox/App/CardUse.hs", `logEvent cfg "presence.card.announce"`,
		`logEvent cfg "presence.card.not_stored"`)
	lacks(t, "src/UmbraVox/App/RuntimeLog.hs", `renderField (key, value) = key ++ "=" ++ quoteValue`,
		`, "reason"     --`)
}

// The strings the harness waits for in the Privacy panel, Settings and the
// start-up prompts, read from the source they come from.
func TestScreenTextsMatchSource(t *testing.T) {
	checkPanelTexts(t)
	checkInputTexts(t)
	lacks(t, "src/UmbraVox/TUI/RuntimeNetwork.hs", `"Connected #" ++ show sid ++ " to "`,
		`"Connected to " ++ shortFingerprint fp ++ " via "`)
	lacks(t, "src/UmbraVox/App/Connection.hs", `routeMark (Just ViaTwoHelpers) = "[2 helpers]"`,
		`routeMark (Just (ViaOneHelper _)) = "[1 helper]"`, `routeMark Nothing = "[helper]"`)
	lacks(t, "src/UmbraVox/App/RelayRoute.hs", `yourSilent = "Your helper does not answer"`)
	checkStartupTexts(t)
	checkNetworkTexts(t)
}

// The Privacy panel, the rendered chrome and Settings.
func checkPanelTexts(t *testing.T) {
	t.Helper()
	dialog := source(t, "src/UmbraVox/TUI/Dialog.hs")
	for _, want := range []string{
		`panelSetting 1 "Requests:"`, `panelSetting 2 "Relay-only:"`,
		`" [" ++ show i ++ "] " ++ padTo 12 name ++ padTo 5 value ++ text`,
		`" [d] Internet discovery: " ++ onOff dhtOn`, `" [l] Find Nearby: " ++ onOff lanOn`,
		`"   3. Find Nearby:   [" ++ tf (sctxMdns ctx) ++ "]"`,
		`"   1. Listen port:    " ++ show (sctxPort ctx)`,
	} {
		if !strings.Contains(dialog, want) {
			t.Errorf("Dialog.hs/Render.hs lacks %q", want)
		}
	}
	render := source(t, "src/UmbraVox/TUI/Render.hs")
	if !strings.Contains(render, `" Your fingerprint:"`) {
		t.Error("Render.hs lacks the fingerprint header")
	}
	// Term.Prompt waits for the client to consume a typed value: every
	// character changes a row of the dialog, which is written again.
	if !strings.Contains(render, "writePaint (if background then Nothing else drawn)") {
		t.Error("Render.hs: a changed dialog row is no longer written (Term.Prompt's settle)")
	}
	lacks(t, "src/UmbraVox/TUI/Overlay.hs", `settingsOverlayLines st >>= plain "Preferences"`)
	caps := source(t, "src/UmbraVox/App/Capabilities.hs")
	if !strings.Contains(caps, "CapIdentityExport  -> not mvpStrictProfile") {
		t.Error("CapIdentityExport no longer allowed outside the strict profile")
	}
	lacks(t, "src/UmbraVox/TUI/RuntimeSettings.hs",
		`"`+StatusLANOn+`: address visible to your network, with port and a random ID"`, `"`+StatusLANOff+`"`)
	lacks(t, "src/UmbraVox/TUI/RuntimeCommand.hs",
		`"Nodes see your address: `+StatusDHTOn+` port "`, `"`+StatusDHTOff+`"`)
	lacks(t, "src/UmbraVox/TUI/Dialog.hs", `" `+PanelFindable+`" ++ findable`)
	lacks(t, "src/UmbraVox/TUI/Privacy.hs", "('a', CmdToggleFindable)")
	lacks(t, "src/UmbraVox/App/Findable.hs", `"`+FindableListed+` "`)
	lacks(t, "src/UmbraVox/TUI/RuntimeFindable.hs", `"Make this device a findable DHT node?"`, `("Switch on",`,
		`"Findable on: asking nodes to check this device's DHT port"`)
	lacks(t, "src/UmbraVox/TUI/Contacts/Nearby.hs", `"Find Nearby is on. Found: "`, `"Nearby User"`,
		`"At: " ++ safeText 40 (mdnsIP p) ++ " port " ++ show (mdnsPort p)`, `"View " ++ show n`)
}

// Term.Type follows the reader: a lone ESC is a sequence start when another
// byte waits, and the loop sleeps one tick when nothing does.
func checkInputTexts(t *testing.T) {
	t.Helper()
	input := source(t, "src/UmbraVox/TUI/Input.hs")
	for _, want := range []string{
		`'5' -> drainTilde' >> pure KeyF5`, `KeyF5    -> runRuntimeCommand st CmdOpenPrivacy`,
		// tnSay focuses the composer by a click in the chat region.
		"handleChatRegionClick st lay richEnabled row col toolbarRow0 = do\n    writeIORef (asFocus st) ChatPane",
		"KeyEnter -> runRuntimeCommand st CmdShowMyIdentity",
		"uiTickMicros = 250000", "if not ready then pure KeyEscape else do", `'[' -> readCSI; 'O' -> readSS3; ']' -> dropReply oscEnds; _ -> pure KeyEscape`,
	} {
		if !strings.Contains(input, want) {
			t.Errorf("Input.hs lacks %q", want)
		}
	}
}

// The start-up prompts and the lines the program prints.
func checkStartupTexts(t *testing.T) {
	t.Helper()
	panel := source(t, "src/UmbraVox/TUI/RuntimeReach.hs")
	for _, want := range []string{`"REQUESTS: CARD: contacts, plus requests from holders of your contact card (k)"`, `relayOnlyStatus True = "RELAY-ONLY: ON:`} {
		if !strings.Contains(panel, want) {
			t.Errorf("RuntimeReach.hs lacks %q", want)
		}
	}
	startup := source(t, "src/UmbraVox/App/Startup.hs")
	lacks(t, "src/UmbraVox/App/StartFlow.hs", FirstStartText, `| step == StartScreen = 1`, `IAgain -> press BNext flow`,
		UnlockText, `"Type a passphrase: six`, `"Type the passphrase again."`, `ChoosePass -> [BBack, BMake, BOwn, BQuit]`,
		`ChoosePass -> BMake`)
	// The clients name their identity store in the configuration file
	// (tnAppClient) because a development build defaults to none: when
	// that changes the prompt the harness answers (or its absence) moves.
	if !strings.Contains(startup, "| mvpStrictProfile -> Just <$> defaultIdentityStorePath\n            | otherwise -> pure Nothing") {
		t.Error("Startup.hs: identityStorePathFromOptions no longer leaves the store unconfigured outside the strict profile (tnAppClient's identity_store)")
	}
	options := source(t, "src/UmbraVox/App/Options.hs")
	if !strings.Contains(options, `strKey "identity_store" "identity store file"`) {
		t.Error("Options.hs: the identity_store configuration key changed")
	}
	main := source(t, "app/umbravox/Main.hs")
	for _, want := range []string{`"  Network: DHT participation enabled"`, `"  Network: DHT bootstrap entry: "`} {
		if !strings.Contains(main, want) {
			t.Errorf("Main.hs lacks %q", want)
		}
	}
}

// The relay, request and listener lines.
func checkNetworkTexts(t *testing.T) {
	t.Helper()
	relay := source(t, "src/UmbraVox/Runtime/RelayNode.hs")
	if !strings.Contains(relay, `"Relay entry: "`) {
		t.Error("RelayNode.hs lacks the relay entry line")
	}
	network := source(t, "src/UmbraVox/TUI/RuntimeNetwork.hs")
	if !strings.Contains(network, `"Request sent #" ++ show sid ++ " with a contact card to "`) {
		t.Error("RuntimeNetwork.hs lacks the request-sent status")
	}
	lacks(t, "src/UmbraVox/TUI/Requests.hs", `pure (Right (waitingFor (Pin.shortFingerprint fp)))`)
	session := source(t, "src/UmbraVox/TUI/Actions/Session.hs")
	if !strings.Contains(session, `"  [Your request was accepted: you are now contacts \`) {
		t.Error("Session.hs: the acceptance line changed")
	}
	listener := source(t, "src/UmbraVox/Network/Listener.hs")
	for _, want := range []string{
		`requestNotice = "New request: F4, Contact Requests"`,
		`"Refused a connection without a contact's knock"`,
	} {
		if !strings.Contains(listener, want) {
			t.Errorf("Listener.hs lacks %q", want)
		}
	}
}

func TestReadCardURI(t *testing.T) {
	payload := strings.Repeat("Ab0-_cD9", 40)
	got, err := ReadCardURI("┌─ Share ... umbravox://card#" + payload + "   While requests are CARD")
	if err != nil || got.URI != "umbravox://card#"+payload || got.Payload != payload {
		t.Fatalf("got %+q, %v", got, err)
	}
	for _, bad := range []string{
		"no card here",
		"umbravox://card#" + payload[:100], // under the minimum size
		"umbravox://card#" + payload[:221], // a length no bytes have
	} {
		if _, err := ReadCardURI(bad); err == nil {
			t.Fatalf("accepted %q", bad)
		}
	}
}

func TestUntickedAddresses(t *testing.T) {
	screen := dialogScreen("Contact Card", []string{
		" Addresses in it:", "   [ ] 1 10.77.1.10:7853 local network", "   [x] 2 10.77.1.11:7853 local network",
		"   198.51.100.7:7853", "   [ ] 3 192.168.1.2:1 local network",
	})
	if got := strings.Join(UntickedAddresses(screen), ","); got != "1,3" {
		t.Fatalf("unticked %q", got)
	}
}

func TestChainRuleCounts(t *testing.T) {
	out := "table bridge tn {\n\tchain ports {\n\t\tiifname \"a\" ip protocol udp udp dport 53 counter packets 4 bytes 400\n\t\tiifname \"a\" ip protocol tcp counter packets 0 bytes 0\n\t}\n}\n"
	counts, err := ChainRuleCounts(out)
	if err != nil || len(counts) != 2 || counts[0] != 4 || counts[1] != 0 {
		t.Fatalf("ChainRuleCounts = %v, %v", counts, err)
	}
	total, err := ChainCounts(out)
	if err != nil || total != 4 {
		t.Fatalf("ChainCounts = %d, %v", total, err)
	}
	if _, err := ChainRuleCounts("table bridge tn {\n}\n"); err == nil {
		t.Fatal("a chain without counters is accepted")
	}
}

func TestCounterScript(t *testing.T) {
	s, err := CounterScript("pkts", "a1", "ip protocol tcp", "ip protocol udp")
	if err != nil {
		t.Fatal(err)
	}
	for _, want := range []string{
		"nft list table bridge tn >/dev/null 2>&1 || nft add table bridge tn",
		"nft list chain bridge tn pkts >/dev/null 2>&1 || nft add chain bridge tn pkts '{ type filter hook prerouting priority 0; policy accept; }'",
		"nft flush chain bridge tn pkts",
		`nft add rule bridge tn pkts iifname "$(cat /run/tn/nic-a1)" ip protocol tcp counter`,
		`nft add rule bridge tn pkts iifname "$(cat /run/tn/nic-a1)" ip protocol udp counter`,
	} {
		if !strings.Contains(s, want) {
			t.Errorf("counter script lacks %q", want)
		}
	}
	checkCounterRefusals(t)
	checkCounting(t)
}

func checkCounterRefusals(t *testing.T) {
	t.Helper()
	for _, chain := range []string{"fwd", "nat", "bridge", "Pkts", "a;b", "'pkts'", ""} {
		if _, err := CounterScript(chain, "a1", "ip protocol tcp"); err == nil {
			t.Errorf("chain %q accepted", chain)
		}
	}
	for _, client := range []string{"a1;rm", "../x", ""} {
		if _, err := CounterScript("pkts", client, "ip protocol tcp"); err == nil {
			t.Errorf("client %q accepted", client)
		}
	}
	for _, rule := range []string{"ip protocol tcp; drop", "ip protocol tcp\n", `iifname "x"`, ""} {
		if _, err := CounterScript("pkts", "a1", rule); err == nil {
			t.Errorf("rule %q accepted", rule)
		}
	}
	if _, err := CounterScript("pkts", "a1"); err == nil {
		t.Error("a chain without a rule accepted")
	}
}

func checkCounting(t *testing.T) {
	t.Helper()
	c, err := CountScript("pre")
	if err != nil || c != "nft list chain bridge tn pre" {
		t.Fatalf("CountScript = %q, %v", c, err)
	}
	if _, err := CountScript("fwd"); err == nil {
		t.Error("CountScript accepted a keyword")
	}
	out := "table bridge tn {\n\tchain pre {\n\t\ttype filter hook prerouting priority 0; policy accept;\n\t\tiifname \"eth1\" ip protocol tcp counter packets 12 bytes 900\n\t\tiifname \"eth1\" ip protocol udp counter packets 3 bytes 200\n\t}\n}\n"
	if n, err := ChainCounts(out); err != nil || n != 15 {
		t.Fatalf("ChainCounts = %d, %v", n, err)
	}
	if _, err := ChainCounts("nothing"); err == nil {
		t.Error("ChainCounts accepted output without a counter")
	}
}

// A negative nearby check (a peer gone from the list) must read the list
// only after the redraw is complete: a half-drawn dialog lists no one.
func TestNearbyListReadAfterSettle(t *testing.T) {
	src := source(t, "tools/pkg/testnet/modal.go")
	i := strings.Index(src, "func (t *Term) NearbyListing(")
	if i < 0 {
		t.Fatal("NearbyListing not found")
	}
	body := src[i:]
	if end := strings.Index(body[1:], "\nfunc "); end > 0 {
		body = body[:end+1]
	}
	wait := strings.Index(body, `"Find Nearby is on. Found: "`)
	settle := strings.Index(body, "t.Settle(500*time.Millisecond, 10*time.Second)")
	read := strings.Index(body, `ModalBody(t.Screen.Text(), "Find Nearby")`)
	if wait < 0 || settle < 0 || read < 0 || !(wait < settle && settle < read) {
		t.Fatalf("NearbyListing must wait, settle, then read (wait %d, settle %d, read %d)", wait, settle, read)
	}
}

// The LAN scenario gives a silent peer at least twice the product's eviction
// time (Defaults.hs mdnsPeerEvictionSeconds) before it must be gone from the
// Nearby list: the quiet window plus the list poll must cover it with
// margin, or the step would fail for the harness's own timing.
func TestEvictionWindowCoversPeerEviction(t *testing.T) {
	atoi := func(s string) int {
		n, err := strconv.Atoi(s)
		if err != nil {
			t.Fatal(err)
		}
		return n
	}
	def := source(t, "src/UmbraVox/App/Defaults.hs")
	interval := regexp.MustCompile(`mdnsAnnounceIntervalUs = (\d+) \* 1000000`).FindStringSubmatch(def)
	times := regexp.MustCompile(`mdnsPeerEvictionSeconds = (\d+) \* \(mdnsAnnounceIntervalUs`).FindStringSubmatch(def)
	if interval == nil || times == nil {
		t.Fatal("Defaults.hs: the mDNS announce interval or the eviction time changed")
	}
	eviction := atoi(interval[1]) * atoi(times[1])
	src := source(t, "tools/cmd/umbravox-vm/cmd_testnet.go")
	// The opt-out quiet (the LAN switch off), not the 25 s before the
	// opt-in: anchored on the step's own text, a changed 40 s is seen
	// (review of B9: the first mdnsQuiet in the file was taken).
	quiet := regexp.MustCompile(`LAN switch off", r\.mdnsQuiet\("a2", (\d+)\*time\.Second\)\)`).FindStringSubmatch(src)
	gone := regexp.MustCompile(`r\.nearbyShows\("a1", a2addr, false, (\d+)\*time\.Second\)`).FindStringSubmatch(src)
	if quiet == nil || gone == nil {
		t.Fatal("the LAN scenario's opt-out steps changed")
	}
	window := atoi(quiet[1]) + atoi(gone[1]) + 2
	if window < 2*eviction {
		t.Fatalf("the eviction step gives %d s, less than twice the product's %d s", window, eviction)
	}
}

// A control script that must fail is the expected refusal only when it ran
// and failed as intended: exit 0, a script that could not run as a command
// (126, 127, a signal) or a failure of another kind is not one. The
// review of B9 found expectCtlFails taking Ctl's own error (the script never
// ran) and any non-zero status as a passed refusal.
func TestRefusedCtl(t *testing.T) {
	const want = "error sending query"
	refused := "Error: error sending query: Could not send or receive, because of network error\n"
	for _, ok := range []int{1, 125} {
		if err := RefusedCtl(ok, refused, want); err != nil {
			t.Errorf("RefusedCtl(%d, ...) = %v, want the refusal accepted", ok, err)
		}
	}
	for _, c := range []struct {
		rc  int
		out string
	}{
		{0, ";; ->>HEADER<<- opcode: QUERY, status: NOERROR\n"},
		{1, "bash: line 1: drill: command not found\n"},
		{127, "bash: line 1: drill: command not found\n"},
		{126, "bash: drill: Permission denied\n"},
		{137, "Killed\n"},
		{255, refused},
		{1, ""},
		{1, ";; connection timed out; no servers could be reached\n"},
	} {
		err := RefusedCtl(c.rc, c.out, want)
		if err == nil {
			t.Errorf("RefusedCtl(%d, %q) accepted", c.rc, c.out)
			continue
		}
		if !strings.Contains(err.Error(), fmt.Sprintf("exit %d", c.rc)) {
			t.Errorf("RefusedCtl(%d, %q) = %v, want the status in the failure", c.rc, c.out, err)
		}
	}
}

// expectCtlFails must fail the step on Ctl's error (the script did not run)
// before it judges the status, and must judge the status through
// RefusedCtl (which needs the refusal's own text).
func TestExpectCtlFailsFailsClosed(t *testing.T) {
	src := source(t, "tools/cmd/umbravox-vm/cmd_testnet.go")
	i := strings.Index(src, "func (r *tnRun) expectCtlFails(")
	if i < 0 {
		t.Fatal("expectCtlFails not found")
	}
	body := src[i:]
	if end := strings.Index(body[1:], "\nfunc "); end > 0 {
		body = body[:end+1]
	}
	ctl := strings.Index(body, "rc, out, err := vm.Ctl(script, timeout)")
	closed := strings.Index(body, "if err != nil {\n\t\treturn r.step(name, err)\n\t}")
	judge := strings.Index(body, "testnet.RefusedCtl(rc, out, want)")
	if ctl < 0 || closed < ctl || judge < closed {
		t.Fatalf("expectCtlFails must return Ctl's error as the step's failure before judging the status (ctl %d, closed %d, judge %d)", ctl, closed, judge)
	}
	if strings.Contains(body, "err == nil") {
		t.Error("expectCtlFails still treats Ctl's error as a refusal (err == nil && ...)")
	}
	// The one call names the refusal's text.
	if !strings.Contains(src, "@\"+testnet.DNSAddr, drillSendError, 30*time.Second)") {
		t.Error("the J4 drill step no longer requires drill's own failure text")
	}
}

// A "sends nothing" or "announces nothing" step counts the client's whole
// first launch: the counter goes up before the harness starts the client,
// which starts it before the launch (the clients are not started at boot).
// A counter installed after the launch measured only what followed it
// (review of B9: J1's count began after a2's launch).
func TestEgressCountersPrecedeTheLaunch(t *testing.T) {
	src := source(t, "tools/cmd/umbravox-vm/cmd_testnet.go")
	for _, c := range []struct{ scenario, counter string }{
		{"tnJourneys", `packetCounter("a1")+"\n"+portCounters("a1")`},
		{"tnLAN", `mdnsCounter("a2")`},
	} {
		checkCounterBeforeLaunch(t, src, c.scenario, c.counter)
	}
	// The scenarios' clients are not started at boot, or the count would
	// begin after the launch.
	for _, c := range []struct{ scenario, clients string }{{`"lan": {`, "tnCountedClient"}, {`"journeys": {`, "tnJourneyClient"}} {
		checkScenarioClients(t, src, c.scenario, c.clients)
	}
	i := strings.Index(src, "func tnCountedClient(")
	if i < 0 || !strings.Contains(src[i:i+200], "o.StartApp = false") {
		t.Error("tnCountedClient no longer turns StartApp off")
	}
	// tnJourneyClient builds on it for a1 and a2 (s1, the bootstrap node,
	// starts at boot).
	i = strings.Index(src, "func tnJourneyClient(")
	if i < 0 || !strings.Contains(src[i:i+400], "o := tnCountedClient(c)") {
		t.Error("tnJourneyClient no longer starts a1 and a2 through tnCountedClient")
	}
}

func checkCounterBeforeLaunch(t *testing.T, src, scenario, counterText string) {
	t.Helper()
	i := strings.Index(src, "func "+scenario+"(r *tnRun) {\n")
	if i < 0 {
		t.Fatalf("%s not found", scenario)
	}
	body := src[i:]
	if end := strings.Index(body[1:], "\nfunc "); end > 0 {
		body = body[:end+1]
	}
	counter := strings.Index(body, counterText)
	start := strings.Index(body, `"app_start", 0, 30*time.Second)`)
	launch := strings.Index(body, "r.launch(n)")
	if counter < 0 || start < counter || launch < start {
		t.Errorf("%s: the counter must precede the client's start, which must precede its launch (counter %d, start %d, launch %d)", scenario, counter, start, launch)
	}
	if strings.Count(body, `"app_start", 0, 30*time.Second)`) != 1 || strings.Count(body, "r.launch(n)") != 1 {
		t.Errorf("%s: one start loop expected (a counter after a second start would be late again)", scenario)
	}
}

func checkScenarioClients(t *testing.T, src, scenario, clients string) {
	t.Helper()
	i := strings.Index(src, "\t"+scenario+"\n")
	if i < 0 {
		t.Fatalf("scenario %s not found", scenario)
	}
	entry, _, _ := strings.Cut(src[i:], "\n\t},\n")
	if !strings.Contains(entry, "clients:  "+clients+",") {
		t.Errorf("scenario %s no longer runs %s", scenario, clients)
	}
}

// Every check of a scenario is a recorded step, passed or failed: a check
// whose pass is not recorded (r.step called inside the error branch only)
// is missing from the summary and from the count, so the register under-
// reports what ran (the fix of 2026-12-19 for the B9 review found "a2's
// status line shows no session with the other identity" recorded only when
// it failed).
func TestScenarioChecksAreRecordedSteps(t *testing.T) {
	src := source(t, "tools/cmd/umbravox-vm/cmd_testnet.go") + source(t, "tools/cmd/umbravox-vm/cmd_testnet_at10.go") +
		source(t, "tools/cmd/umbravox-vm/cmd_testnet_contacts.go")
	// A step recorded on failure only: r.step(name, err) as the whole
	// body of an `if err != nil {` branch, not followed by the same step
	// recorded on pass. The scenario functions are tnManual, tnLAN,
	// tnDHT, tnNAT, tnJourneys and tnAT10, and the parts they are split
	// into.
	branch := regexp.MustCompile(`(?m)^\t+if (?:[a-z][A-Za-z0-9]* :?= .*; )?err != nil \{\n\t+r\.step\("([^"]+)", err\)\n\t+return(?: false)?\n\t\}\n`)
	passed := regexp.MustCompile(`^\t+r\.step\("([^"]+)", nil\)`)
	for _, fn := range []string{"tnManual", "tnOtherIdentityRefused", "tnLAN", "tnLANOptOut", "tnDHT", "tnChurn",
		"tnNAT", "tnJourneys", "tnJourneyLAN", "tnJourneyDHT", "tnJourneyManual", "tnAT10"} {
		i := strings.Index(src, "func "+fn+"(r *tnRun")
		if i < 0 {
			t.Fatalf("%s not found", fn)
		}
		checkFailuresHavePasses(t, fn, functionFrom(src, i), branch, passed)
	}
	checkRefusalSteps(t, src)
}

// functionFrom is the source from i to the next top-level function.
func functionFrom(src string, i int) string {
	body := src[i:]
	if end := strings.Index(body[1:], "\nfunc "); end > 0 {
		body = body[:end+1]
	}
	return body
}

func checkFailuresHavePasses(t *testing.T, fn, body string, branch, passed *regexp.Regexp) {
	t.Helper()
	for _, m := range branch.FindAllStringSubmatchIndex(body, -1) {
		name := body[m[2]:m[3]]
		if p := passed.FindStringSubmatch(body[m[1]:]); p == nil || p[1] != name {
			t.Errorf("%s: step %q is recorded only when it fails; a pass must be a recorded step", fn, name)
		}
	}
}

// The manual scenario's refusal checks are each a recorded step that stops
// the scenario (the last one is the function's result), and the scenario
// runs them.
func checkRefusalSteps(t *testing.T, src string) {
	t.Helper()
	if !strings.Contains(src, "\n\ttnOtherIdentityRefused(r, fps[\"a1\"])\n}\n") {
		t.Error("tnManual no longer ends with the refusal checks")
	}
	i := strings.Index(src, "func tnOtherIdentityRefused(r *tnRun, pinned string) {\n")
	if i < 0 {
		t.Fatal("tnManual not found")
	}
	body := functionFrom(src, i)
	for _, name := range []string{
		"a1's replacement is another identity",
		"a2 dials a1's pinned address",
		"a2's dial to the other identity fails",
		"a2's status line shows no session with the other identity",
		"the other identity refused the connection without a contact's knock",
	} {
		if !strings.Contains(body, `!r.step("`+name+`"`) && !strings.Contains(body, "\n\tr.step(\""+name+"\",") {
			t.Errorf("tnManual: %q is not a step that stops the scenario (r.step through !r.step, or the function's result)", name)
		}
	}
}

// The harness installs the verified dist/ package: the verification
// (tools/pkg/dist.OpenVerified, the `./uv check dist` gate) precedes every
// VM start and refuses the run without it, the package disk is built from
// the staged package, and what each client VM reports of its installation
// is a recorded step before any scenario step. No built bundle of the
// checkout is run any more.
func TestTestnetInstallsVerifiedDist(t *testing.T) {
	src := source(t, "tools/cmd/umbravox-vm/cmd_testnet.go")
	checkPackageBeforeScenario(t, src)
	checkInstallInStart(t, src)
	if strings.Contains(src, "\"build\", \"runtime\"") || strings.Contains(src, "CreateAppDisk(bundle") {
		t.Error("the harness still names build/runtime or a bundle")
	}
	// The clients' launcher is the installed package's, through the
	// package the role installs (ClientScript), with the record's names.
	if !strings.Contains(src, "co.Package = testnet.Package{Target: r.pkg.Target, File: filepath.Base(r.pkg.Artifact), Root: r.pkg.RootDir, SHA256: r.pkg.SHA256}") {
		t.Error("the client options no longer carry the verified package")
	}
	// installed() compares both the digest the VM computed and the version
	// line it saw with the record's.
	i := strings.Index(src, "func (r *tnRun) installed(name string) error {")
	body := src[i:]
	if end := strings.Index(body[1:], "\nfunc "); end > 0 {
		body = body[:end+1]
	}
	for _, want := range []string{`r.pkg.SHA256, r.pkg.Artifact`, `r.pkg.VersionLine`, "installed-sha256.txt", "installed-version.txt"} {
		if !strings.Contains(body, want) {
			t.Errorf("installed() lacks %q", want)
		}
	}
}

func checkPackageBeforeScenario(t *testing.T, src string) {
	t.Helper()
	open := strings.Index(src, "pkg, err := dist.OpenVerified(repoRoot, dist.InstallTarget)")
	refuse := strings.Index(src, `log.Fail(tag, "no installed package to run: "+err.Error()`)
	stage := strings.Index(src, "pkg.Stage(stage)")
	start := strings.Index(src, "r.start(ctx, image, stage, sc)")
	disk := strings.Index(src, "CreateAppDisk(stage,")
	installed := strings.Index(src, `r.step(c.Name+" installed the verified package", r.installed(c.Name))`)
	scenario := strings.Index(src, "sc.run(r)")
	if open < 0 || refuse < open || stage < refuse || start < stage || disk < 0 || installed < 0 || scenario < start {
		t.Errorf("the verified package must be opened (refusing without it), staged, made the package disk, and the clients started before a scenario runs: open %d refuse %d stage %d start %d disk %d installed %d scenario %d", open, refuse, stage, start, disk, installed, scenario)
	}
}

// Inside start(): every client's installation is a recorded step after its
// ready line and before start() returns.
func checkInstallInStart(t *testing.T, src string) {
	t.Helper()
	fn := src[strings.Index(src, "func (r *tnRun) start("):]
	ready := strings.Index(fn, "r.clients[c.Name].WaitReady(5*time.Minute)")
	if ready < 0 {
		t.Fatal("start() no longer waits for ready")
	}
	inst := strings.Index(fn, `r.step(c.Name+" installed the verified package", r.installed(c.Name))`)
	ret := strings.Index(fn, "\n\treturn true\n}")
	if inst < ready || ret < inst {
		t.Errorf("the installation check must follow ready and precede start()'s success: ready %d installed %d return %d", ready, inst, ret)
	}
}

// The tooling subcommands the AT-10 probe refuses are those the client's
// CLI dispatches: read from the source, so a renamed or added command fails
// here, not in a VM run.
func TestAT10ToolingCommandsMatchSource(t *testing.T) {
	want := bridgeCommandNames(t)
	if len(want) != 25 {
		t.Fatalf("25 tooling commands expected in the source, found %d: %v", len(want), want)
	}
	if strings.Join(want, " ") != strings.Join(ToolingCommands, " ") {
		t.Errorf("ToolingCommands differ from bridgeCommandNames:\n got %v\nwant %v", ToolingCommands, want)
	}
	// The probe script refuses each of them and counts them.
	s := AT10ToolingScript("/opt/umbravox/x")
	for _, c := range want {
		if !strings.Contains(s, " '"+c+"' ") && !strings.Contains(s, " '"+c+"';") {
			t.Errorf("the probe script does not refuse %q", c)
		}
	}
	if !strings.Contains(s, "refused $n of 28 commands") {
		t.Error("the probe script's count changed: 25 tooling subcommands plus release-bridge build, release-bridge and an unknown command")
	}
}

func bridgeCommandNames(t *testing.T) []string {
	t.Helper()
	hs := source(t, "src/UmbraVox/Tools/ReleaseBridge.hs")
	i := strings.Index(hs, "bridgeCommandNames =\n")
	if i < 0 {
		t.Fatal("bridgeCommandNames not found")
	}
	list := hs[i:]
	if end := strings.Index(list[1:], "\n\n"); end > 0 {
		list = list[:end+1]
	}
	names := regexp.MustCompile(`"([a-z0-9-]+)"`).FindAllStringSubmatch(list, -1)
	var want []string
	for _, m := range names {
		want = append(want, m[1])
	}
	return want
}

// Every AT-10 script parses as bash, carries its positive control (so a
// check cannot pass because nothing was measured) and its refusal path,
// and passes the installed package's path as data.
func TestAT10Scripts(t *testing.T) {
	P := "/opt/umbravox/umbravox-v0.7.0-linux-x86_64-strict"
	scripts := map[string]string{
		"tooling": AT10ToolingScript(P), "headless": AT10HeadlessScript(P), "start": AT10StartScript(P),
		"limits": AT10LimitsScript(), "dumpable": AT10DumpableScript(), "audit": AT10AuditScript(),
		"end": AT10EndScript(), "launcher": AT10LauncherScript(P),
	}
	checkAT10Common(t, P, scripts)
	checkAT10Start(t, P, scripts["start"])
	checkAT10Audit(t, scripts["audit"])
	// The node is the installed headless launcher, run as nobody with an
	// empty environment and the data directory's config naming the
	// passphrase file (S2: no environment variable carries a secret).
	st := scripts["start"]
	if !strings.Contains(st, `env -i HOME=/work/at10/home PATH=/run/current-system/sw/bin`) || !strings.Contains(st, P+"/bin/umbravox-headless") {
		t.Error("start script does not run the installed headless launcher as nobody with an empty environment")
	}
	// The installed package's path is data in the scripts (quoted).
	for name, s := range scripts {
		if strings.Contains(s, "; rm") || strings.Contains(s, "$(id)") {
			t.Errorf("%s: unexpected command", name)
		}
	}
}

func checkAT10Common(t *testing.T, P string, scripts map[string]string) {
	t.Helper()
	bash, err := exec.LookPath("bash")
	if err != nil {
		t.Fatal("bash: the AT-10 scripts are bash and must parse here")
	}
	controls := map[string]string{
		"tooling":  `"$P/bin/umbravox" --help >` + AT10Dir + `/out`,
		"headless": `"$H" --help >` + AT10Dir + `/out`,
		"dumpable": "setpriv --reuid=65534 --regid=65534 --clear-groups sleep 30 &",
		"audit":    "touch /var/tmp/at10-control",
		"launcher": `LD_DEBUG=libs '` + P + `/lib/ld-linux-x86-64.so.2' --inhibit-cache --library-path`,
	}
	for name, s := range scripts {
		checkAT10Script(t, bash, name, s, controls)
	}
}

func checkAT10Script(t *testing.T, bash, name, s string, controls map[string]string) {
	t.Helper()
	if strings.Contains(s, "UMBRAVOX_") {
		t.Errorf("%s: sets an environment variable", name)
	}
	cmd := exec.Command(bash, "-n")
	cmd.Stdin = strings.NewReader(s)
	if out, err := cmd.CombinedOutput(); err != nil {
		t.Errorf("%s: bash -n: %v: %s", name, err, out)
	}
	if c, ok := controls[name]; ok && !strings.Contains(s, c) {
		t.Errorf("%s: lacks its control %q", name, c)
	}
	// Every script creates the probe's scratch first: the control
	// channel runs each one as a new shell (run 1 of 2026-12-19: the
	// scripts wrote into a directory nobody had made).
	if !strings.HasPrefix(s, "mkdir -p "+AT10Dir+"\n") {
		t.Errorf("%s: does not create %s first", name, AT10Dir)
	}
	if !strings.Contains(s, "exit 1") {
		t.Errorf("%s: no refusal path", name)
	}
}

// The start script writes the node's data directory before the marker of the
// audit and finds the node by its executable (the package's loader) and its
// exact command-line argument, never by a name pattern of a process it did not
// start nor by the owner of /proc/<pid> (which is root for the non-dumpable
// node: run 1 of 2026-12-19).
func checkAT10Start(t *testing.T, P, st string) {
	t.Helper()
	checkAT10StartOrder(t, st)
	if strings.Contains(st, "pkill") || strings.Contains(st, "killall") || strings.Contains(st, "pgrep") {
		t.Error("start script finds or signals processes by pattern")
	}
	if !strings.Contains(st, "--timeout 60") {
		t.Error("the node must end by itself")
	}
	for _, want := range []string{`[ "$(readlink "$p/exe" 2>/dev/null)" = '` + P + `/lib/ld-linux-x86-64.so.2' ] || continue`, `tr '\0' '\n' < "$p/cmdline" 2>/dev/null | grep -qx '` + P + `/libexec/umbravox-headless'`} {
		if !strings.Contains(st, want) {
			t.Errorf("start script does not find the node by %q", want)
		}
	}
	if strings.Contains(st, `stat -c %u "$p"`) {
		t.Error("start script selects the node by the owner of /proc/<pid> (root's for a non-dumpable process)")
	}
}

func checkAT10StartOrder(t *testing.T, st string) {
	t.Helper()
	marker := "touch " + AT10Dir + "/marker"
	for _, order := range [][2]string{{`mkdir -p "$D"`, marker}, {marker, "--timeout 60"}, {`printf 'passphrase_file`, marker}} {
		if a, b := strings.Index(st, order[0]), strings.Index(st, order[1]); a < 0 || b < a {
			t.Errorf("start script: %q must precede %q", order[0], order[1])
		}
	}
}

// The audit covers every mount of the VM but the kernel's pseudo-filesystems
// and the 9p shares (/work, DATA's filesystem, is a tmpfs of its own: run 7 of
// 2026-12-19 found that `find / -xdev` never entered it), requires /work in
// its audited set, excludes /nix and the journal (counted) by name, and its
// marker is in the scratch (/run: tmpfs), so no audited directory changes with
// it; its expected set is DATA, its identity store, the two lock files and the control's own
// directory (/var/tmp) by name.
func checkAT10Audit(t *testing.T, au string) {
	t.Helper()
	if strings.Contains(au, "/work/at10/marker") {
		t.Error("the audit's marker is on the audited filesystem")
	}
	if strings.Contains(au, "find / -xdev") {
		t.Error("the audit walks the root filesystem only (/work is a tmpfs of its own)")
	}
	for _, want := range []string{"mounts=$(audited)", `findmnt -rno TARGET,FSTYPE | awk '$2 != "9p" && $1 !~ /^\/(proc|sys|dev|run)(\/|$)/ { print $1 }'`, `echo "$mounts" | grep -qx /work ||`, "find $mounts -xdev -newer " + AT10Dir + "/marker", "grep -v '^/nix/'", "grep -v '^/var/log/journal/'", "grep -v -x -e /var/log/wtmp -e /var/log/btmp -e /var/lib/lastlog -e /var/lib/lastlog/lastlog2.db", "last -n 3 -F", "D=" + AT10Data + "\n", `"$D/identity.store" "$D/lock" "$D/identity.store.lock" /var/tmp > `, "written outside DATA since the marker"} {
		if !strings.Contains(au, want) {
			t.Errorf("audit script lacks %q", want)
		}
	}
}

// The Privacy panel wraps a row longer than its box by words, which drops
// the column padding (the manual run of 2026-12-23).
func TestPanelShowsWrappedRow(t *testing.T) {
	wrapped := "│  [1]  Requests: CARD contacts, plus requests from holders of your contact    │"
	if !PanelShows(wrapped, PanelRequests, "CARD") {
		t.Error("the wrapped requests row is not read as CARD")
	}
	if PanelShows(wrapped, PanelRequests, "NONE") {
		t.Error("the wrapped requests row is read as NONE")
	}
	if PanelShows(" [d] Internet discovery: OFF  Off", PanelDHT, "ON ") {
		t.Error("an OFF switch is read as ON")
	}
}
