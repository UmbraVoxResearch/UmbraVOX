// SPDX-License-Identifier: Apache-2.0

package testnet

import (
	"regexp"
	"strings"
	"testing"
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

// nftKeywords are words of nft's grammar that appear in the role scripts; a
// chain named after one of them is a syntax error ("fwd" was, 2026-12-19).
var nftKeywords = map[string]bool{
	"nat": true, "filter": true, "forward": true, "prerouting": true, "postrouting": true,
	"input": true, "output": true, "fwd": true, "masquerade": true, "counter": true,
	"bridge": true,
}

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

func TestClientScript(t *testing.T) {
	topo := smokeTopo()
	c, _ := topo.Client("b1")
	s, err := ClientScript(topo, c, ClientOptions{Config: map[string]string{"relay_host": "it's"}, Args: []string{"--port", "7853"}, StartApp: true})
	if err != nil {
		t.Fatal(err)
	}
	for _, want := range []string{
		"ip addr add 10.77.2.10/24", "ip route add default via 10.77.2.1",
		"nameserver 203.0.113.53", "echo 'relay_host = it'\\''s' >> /work/data/config",
		"echo 'debug_log = on' > /work/data/config", "conf_set() {",
		"umbravox '--port' '7853'", "\napp_start\n", "stty -F /dev/ttyS1 rows 40 cols 132",
	} {
		if !strings.Contains(s, want) {
			t.Errorf("client script lacks %q", want)
		}
	}
	if _, err := ClientScript(topo, c, ClientOptions{Config: map[string]string{"BAD_KEY": "x"}}); err == nil {
		t.Error("bad configuration key accepted")
	}
	if _, err := ClientScript(topo, c, ClientOptions{Config: map[string]string{"peers": "a\nb"}}); err == nil {
		t.Error("configuration value with a line break accepted")
	}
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
	for _, want := range []string{"server=off,reconnect-ms=500", "socket,id=tui,path=tui,server=on,wait=off", "-serial chardev:tui", "mac=" + MAC(1, false)} {
		if !strings.Contains(c, want) {
			t.Errorf("client args lack %q", want)
		}
	}
}

func TestReadFingerprintFromPanel(t *testing.T) {
	s := NewScreen(12, 80)
	s.Write([]byte("\x1b[3;1H│ Fingerprint (for invitations):    │ chat"))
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

func TestReadInvitationWrapped(t *testing.T) {
	hex := strings.Repeat("0123456789abcdef", 10)
	s := NewScreen(10, 100)
	s.Write([]byte("\x1b[2;1Hleft │ Invitation (share):                      │"))
	s.Write([]byte("\x1b[3;1Hleft │   umbravox://invite#" + hex[:20] + "   │"))
	s.Write([]byte("\x1b[4;1Hleft │   " + hex[20:60] + "│"))
	s.Write([]byte("\x1b[5;1Hleft │   " + hex[60:100] + "│"))
	s.Write([]byte("\x1b[6;1Hleft │   " + hex[100:] + "         │"))
	s.Write([]byte("\x1b[7;1Hleft │                                          │"))
	uri, err := ReadInvitation(s.Text())
	if err != nil || uri != invitePrefix+hex {
		t.Fatalf("uri %q, %v", uri, err)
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
