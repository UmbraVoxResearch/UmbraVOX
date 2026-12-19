// SPDX-License-Identifier: Apache-2.0

package testnet

import (
	"fmt"
	"os"
	"path/filepath"
	"regexp"
	"strconv"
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
		"umbravox '--port' '7853'", "\napp_start\n",
		// The size is set on the open tty, in the session that keeps it open.
		"sh -c 'stty rows 40 cols 132 && exec \"$@\"' umbravox /app/bin/umbravox '--port' '7853' </dev/hvc0 >/dev/hvc0 2>&1",
		"modprobe virtio_console", "[ -e /dev/hvc0 ] ||", "systemctl stop serial-getty@hvc0.service",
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
	for _, want := range []string{"server=off,reconnect-ms=500", "socket,id=tui,path=tui,server=on,wait=on", "-device virtio-serial-pci,id=vser", "-device virtconsole,chardev=tui,name=umbravox-tui", "mac=" + MAC(1, false)} {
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
// tab's list of what the development profile offers (menuTabEntries, which
// leaves out only the items behind a refused capability). The list is read
// from Types.hs so a moved item fails here, not in a VM run.
func TestMenuItemsMatchSource(t *testing.T) {
	types := source(t, "src/UmbraVox/TUI/Types.hs")
	list := regexp.MustCompile(`(?s)allMenuEntries MenuIdentity =(.*?)\nallMenuEntries MenuQuit`).FindStringSubmatch(types)
	if list == nil {
		t.Fatal("allMenuEntries MenuIdentity not found")
	}
	items := regexp.MustCompile(`\("([^"]+)", (Cmd[A-Za-z]+)\)`).FindAllStringSubmatch(list[1], -1)
	pos := map[string]int{}
	cmdAt := map[int]string{}
	for i, m := range items {
		pos[m[1]] = i
		cmdAt[i] = m[2]
	}
	for label, want := range map[string]int{"Add Contact": MenuAddContact, "Verify Contact": MenuVerifyContact, "Create Invitation": MenuCreateInvitation} {
		if pos[label] != want {
			t.Errorf("%s is item %d in Types.hs, the harness uses %d", label, pos[label], want)
		}
	}
	for ix, cmd := range map[int]string{MenuAddContact: "CmdAddContact", MenuVerifyContact: "CmdVerifyContact", MenuCreateInvitation: "CmdCreateInvitation"} {
		if cmdAt[ix] != cmd {
			t.Errorf("item %d dispatches %s, the harness expects %s", ix, cmdAt[ix], cmd)
		}
	}
	// Every Identity item is offered in the development profile: the only
	// commands of the list with a capability are the two key export/import
	// items, and CapIdentityExport is allowed outside the strict profile.
	caps := regexp.MustCompile(`(?s)commandCapability cmd = case cmd of(.*?)\n    _ -> Nothing`).FindStringSubmatch(types)
	if caps == nil {
		t.Fatal("commandCapability not found")
	}
	for _, m := range items {
		c := regexp.MustCompile(`\b` + m[2] + `\b\s*->\s*Just (Cap[A-Za-z]+)`).FindStringSubmatch(caps[1])
		if c == nil {
			continue
		}
		if m[2] != "CmdOpenExportWarn" && m[2] != "CmdOpenImportKey" || c[1] != "CapIdentityExport" {
			t.Errorf("%s needs %s: the development profile may not offer it, so the indices move", m[2], c[1])
		}
	}
	if !strings.Contains(source(t, "src/UmbraVox/App/Capabilities.hs"), "CapIdentityExport  -> not mvpStrictProfile") {
		t.Error("CapIdentityExport is no longer allowed outside the strict profile: the Identity menu indices move")
	}
}

// The strings the harness waits for in the Privacy panel, Settings and the
// start-up prompts, read from the source they come from.
func TestScreenTextsMatchSource(t *testing.T) {
	dialog := source(t, "src/UmbraVox/TUI/Dialog.hs")
	for _, want := range []string{
		`panelSetting 1 "Requests:"`, `panelSetting 2 "Relay-only:"`,
		`" [" ++ show i ++ "] " ++ padTo 12 name ++ padTo 5 value ++ text`,
		`" [d] DHT  " ++ onOff dhtOn`, `" [l] LAN  " ++ onOff lanOn`,
		`"   3. mDNS (LAN):    [" ++ tf (sctxMdns ctx) ++ "]"`,
		`"   1. Listen port:    " ++ show (sctxPort ctx)`,
		`"Discovered peers (D:"`, `++ "  [mDNS]"`,
	} {
		if !strings.Contains(dialog, want) {
			t.Errorf("Dialog.hs/Render.hs lacks %q", want)
		}
	}
	render := source(t, "src/UmbraVox/TUI/Render.hs")
	if !strings.Contains(render, `" Fingerprint (for invitations):"`) {
		t.Error("Render.hs lacks the fingerprint header")
	}
	// Term.Prompt waits for the client to consume a typed value: every
	// character changes the chrome token (the prompt's buffer is in it)
	// and so redraws the whole screen.
	if !strings.Contains(render, "show (rows, cols, mOpen, menuIdx, dlg, browsePage, browseFilter, dlgBuf, status, dialogToken, dlgScroll,") {
		t.Error("Render.hs: the chrome token no longer holds the prompt buffer (Term.Prompt's settle)")
	}
	caps := source(t, "src/UmbraVox/App/Capabilities.hs")
	if !strings.Contains(caps, "CapIdentityExport  -> not mvpStrictProfile") {
		t.Error("CapIdentityExport no longer allowed outside the strict profile")
	}
	settings := source(t, "src/UmbraVox/TUI/RuntimeSettings.hs")
	for _, want := range []string{`"mDNS enabled and applied"`, `"mDNS disabled and applied"`} {
		if !strings.Contains(settings, want) {
			t.Errorf("RuntimeSettings.hs lacks %q", want)
		}
	}
	// Term.Type follows the reader: a lone ESC is a sequence start when
	// another byte waits, and the loop sleeps one tick when nothing does.
	input := source(t, "src/UmbraVox/TUI/Input.hs")
	for _, want := range []string{
		`'5' -> drainTilde' >> pure KeyF5`, `KeyF5    -> runRuntimeCommand st CmdOpenPrivacy`,
		// tnSay focuses the composer by a click in the chat region.
		"handleChatRegionClick st lay richEnabled row col toolbarRow0 = do\n    writeIORef (asFocus st) ChatPane",
		"KeyEnter -> runRuntimeCommand st CmdOpenRegenKey",
		"uiTickMicros = 250000", "if not ready then pure KeyEscape else do", `'[' -> readCSI; 'O' -> readSS3; _ -> pure KeyEscape`,
	} {
		if !strings.Contains(input, want) {
			t.Errorf("Input.hs lacks %q", want)
		}
	}
	if !strings.Contains(source(t, "src/UmbraVox/TUI/Menu.hs"), "KeyF3      -> openMenu st MenuIdentity") {
		t.Error("Menu.hs: F3 no longer opens the Identity menu")
	}
	panel := source(t, "src/UmbraVox/TUI/RuntimeReach.hs")
	for _, want := range []string{`"REQUESTS: CARD: contacts, plus requests from holders of your contact card (k)"`, `relayOnlyStatus True = "RELAY-ONLY: ON:`} {
		if !strings.Contains(panel, want) {
			t.Errorf("RuntimeReach.hs lacks %q", want)
		}
	}
	startup := source(t, "src/UmbraVox/App/Startup.hs")
	if !strings.Contains(startup, `"  Enter the same passphrase again to confirm."`) {
		t.Error("Startup.hs: the passphrase confirmation changed")
	}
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
	for _, want := range []string{`"  Identity store passphrase`, `"  Network: DHT participation enabled"`, `"  Network: DHT bootstrap entry: "`} {
		if !strings.Contains(main, want) {
			t.Errorf("Main.hs lacks %q", want)
		}
	}
	relay := source(t, "src/UmbraVox/Runtime/RelayNode.hs")
	if !strings.Contains(relay, `"Relay entry: "`) {
		t.Error("RelayNode.hs lacks the relay entry line")
	}
	commands := source(t, "src/UmbraVox/TUI/RuntimeCommand.hs")
	for _, want := range []string{`"Invitation applied: "`, `"Contact verified: "`, `"Add contact: invitation (umbravox://invite#...) or contact card (umbravox://card#...)"`} {
		if !strings.Contains(commands, want) {
			t.Errorf("RuntimeCommand.hs lacks %q", want)
		}
	}
	card := source(t, "src/UmbraVox/TUI/ContactCard.hs")
	for _, want := range []string{`"Contact added from a card (pending until accepted): "`} {
		if !strings.Contains(card, want) {
			t.Errorf("ContactCard.hs lacks %q", want)
		}
	}
	network := source(t, "src/UmbraVox/TUI/RuntimeNetwork.hs")
	if !strings.Contains(network, `"Request sent #" ++ show sid ++ " with a contact card to "`) {
		t.Error("RuntimeNetwork.hs lacks the request-sent status")
	}
	requests := source(t, "src/UmbraVox/TUI/Requests.hs")
	for _, want := range []string{
		`else "Contact requests (nothing is shown until you accept; compare the fingerprint before you trust it): "`,
		`("Accepted " ++ shortFingerprint fp ++ " as a contact (UNVERIFIED); "`,
	} {
		if !strings.Contains(requests, want) {
			t.Errorf("Requests.hs lacks %q", want)
		}
	}
	session := source(t, "src/UmbraVox/TUI/Actions/Session.hs")
	if !strings.Contains(session, `"  [Your request was accepted: you are now contacts \`) {
		t.Error("Session.hs: the acceptance line changed")
	}
	listener := source(t, "src/UmbraVox/Network/Listener.hs")
	for _, want := range []string{`("Contact request from " ++ take 8 (fingerprint (ipX25519 p))`, `"Refused a connection without a contact's knock"`} {
		if !strings.Contains(listener, want) {
			t.Errorf("Listener.hs lacks %q", want)
		}
	}
}

func TestReadCardURI(t *testing.T) {
	hex := strings.Repeat("0123456789abcdef", 24) // 384 bytes
	got, err := ReadCardURI("┌─ Your contact card ... umbravox://card#" + hex + "   While requests are CARD")
	if err != nil || got.URI != "umbravox://card#"+hex || got.Hex != hex {
		t.Fatalf("got %+q, %v", got, err)
	}
	for _, bad := range []string{
		"no card here",
		"umbravox://card#" + hex[:100], // under the minimum size
		"umbravox://card#" + hex[:101], // odd
	} {
		if _, err := ReadCardURI(bad); err == nil {
			t.Fatalf("accepted %q", bad)
		}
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

// A negative Browse check (a peer gone from the list) must read the list
// only after the redraw is complete: the header "Discovered peers" is
// rendered before the peer lines, and on a slow terminal the check ran on
// a half-drawn screen (the ttyS1 runs of 2026-12-19 passed "a1 drops a2
// after the eviction time" so; the virtio console showed a2 still listed).
func TestBrowseListReadAfterSettle(t *testing.T) {
	src := source(t, "tools/cmd/umbravox-vm/cmd_testnet.go")
	i := strings.Index(src, "func (r *tnRun) browseShows(")
	if i < 0 {
		t.Fatal("browseShows not found")
	}
	body := src[i:]
	if end := strings.Index(body[1:], "\nfunc "); end > 0 {
		body = body[:end+1]
	}
	wait := strings.Index(body, `t.WaitText("Discovered peers", 15*time.Second)`)
	settle := strings.Index(body, "t.Settle(500*time.Millisecond, 10*time.Second)")
	read := strings.Index(body, `strings.Split(t.Screen.Text(), "\n")`)
	if wait < 0 || settle < 0 || read < 0 || !(wait < settle && settle < read) {
		t.Fatalf("browseShows must wait for the header, settle, then read the list (wait %d, settle %d, read %d)", wait, settle, read)
	}
}

// The LAN scenario gives a silent peer at least twice the product's eviction
// time (Defaults.hs mdnsPeerEvictionSeconds) before it must be gone from the
// Browse list: the quiet window plus the Browse poll must cover it with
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
	gone := regexp.MustCompile(`r\.browseShows\("a1", a2addr, false, (\d+)\*time\.Second\)`).FindStringSubmatch(src)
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
		i := strings.Index(src, "func "+c.scenario+"(r *tnRun) {\n")
		if i < 0 {
			t.Fatalf("%s not found", c.scenario)
		}
		body := src[i:]
		if end := strings.Index(body[1:], "\nfunc "); end > 0 {
			body = body[:end+1]
		}
		counter := strings.Index(body, c.counter)
		start := strings.Index(body, `"app_start", 0, 30*time.Second)`)
		launch := strings.Index(body, "r.launch(n)")
		if counter < 0 || start < counter || launch < start {
			t.Errorf("%s: the counter must precede the client's start, which must precede its launch (counter %d, start %d, launch %d)", c.scenario, counter, start, launch)
		}
		if strings.Count(body, `"app_start", 0, 30*time.Second)`) != 1 || strings.Count(body, "r.launch(n)") != 1 {
			t.Errorf("%s: one start loop expected (a counter after a second start would be late again)", c.scenario)
		}
	}
	// The scenarios' clients are not started at boot, or the count would
	// begin after the launch.
	for _, c := range []struct{ scenario, clients string }{{`"lan": {`, "tnCountedClient"}, {`"journeys": {`, "tnJourneyClient"}} {
		i := strings.Index(src, "\t"+c.scenario+"\n")
		if i < 0 {
			t.Fatalf("scenario %s not found", c.scenario)
		}
		if !strings.Contains(src[i:i+400], "clients:  "+c.clients+",") {
			t.Errorf("scenario %s no longer runs %s", c.scenario, c.clients)
		}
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

// Every check of a scenario is a recorded step, passed or failed: a check
// whose pass is not recorded (r.step called inside the error branch only)
// is missing from the summary and from the count, so the register under-
// reports what ran (the fix of 2026-12-19 for the B9 review found "a2's
// status line shows no session with the other identity" recorded only when
// it failed).
func TestScenarioChecksAreRecordedSteps(t *testing.T) {
	src := source(t, "tools/cmd/umbravox-vm/cmd_testnet.go")
	// A step recorded on failure only: r.step(name, err) as the whole
	// body of an `if err != nil {` branch, not followed by the same step
	// recorded on pass. The scenario functions are tnManual, tnLAN,
	// tnDHT, tnNAT and tnJourneys.
	branch := regexp.MustCompile(`(?m)^\t+if (?:[a-z][A-Za-z0-9]* :?= .*; )?err != nil \{\n\t+r\.step\("([^"]+)", err\)\n\t+return\n\t\}\n`)
	passed := regexp.MustCompile(`^\t+r\.step\("([^"]+)", nil\)`)
	for _, fn := range []string{"tnManual", "tnLAN", "tnDHT", "tnNAT", "tnJourneys"} {
		i := strings.Index(src, "func "+fn+"(r *tnRun) {\n")
		if i < 0 {
			t.Fatalf("%s not found", fn)
		}
		body := src[i:]
		if end := strings.Index(body[1:], "\nfunc "); end > 0 {
			body = body[:end+1]
		}
		for _, m := range branch.FindAllStringSubmatchIndex(body, -1) {
			name := body[m[2]:m[3]]
			if p := passed.FindStringSubmatch(body[m[1]:]); p == nil || p[1] != name {
				t.Errorf("%s: step %q is recorded only when it fails; a pass must be a recorded step", fn, name)
			}
		}
	}
	// The manual scenario's refusal checks are each a recorded step that
	// stops the scenario (the last one is the function's result).
	i := strings.Index(src, "func tnManual(r *tnRun) {\n")
	if i < 0 {
		t.Fatal("tnManual not found")
	}
	body := src[i:]
	if end := strings.Index(body[1:], "\nfunc "); end > 0 {
		body = body[:end+1]
	}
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
