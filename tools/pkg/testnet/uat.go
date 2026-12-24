// SPDX-License-Identifier: Apache-2.0

package testnet

// Control scripts and terminal helpers of the installed-package UAT
// scenarios `uat` and `uat-relay` (cmd_testnet_uat.go; the claims they
// decide are in doc/recovery/UAT-REGISTER.md).

import (
	"fmt"
	"regexp"
	"strings"
)

// Ctrl+L locks (src/UmbraVox/TUI/Input.hs).
const KeyCtrlL = "\x0c"

// The marks a terminal puts around pasted text when the program has asked
// for bracketed paste (ESC [ ? 2004 h).
const (
	PasteStart  = "\x1b[200~"
	PasteEnd    = "\x1b[201~"
	pasteModeOn = "\x1b[?2004h"
)

// Paste delivers text as a terminal delivers a paste: in one write between
// the marks, a line break as a carriage return.
func (t *Term) Paste(text string) error { return t.Send(PasteStart + text + PasteEnd) }

// PasteModeOn fails unless the client asked its terminal for bracketed
// paste: without that a real terminal sends no marks.
func (t *Term) PasteModeOn() error {
	if !strings.Contains(t.Screen.Raw(), pasteModeOn) {
		return fmt.Errorf("the client did not ask for bracketed paste")
	}
	return nil
}

// ResetIdentity opens the Identity menu and runs its sixth item, "Reset
// Identity".
func (t *Term) ResetIdentity() error { return t.menu(KeyF3, resetIdentityIndex) }

const resetIdentityIndex = 5

// PlainSendScript sends text in clear over TCP to addr:port: a string that a
// capture of that link must hold.
func PlainSendScript(addr string, port int, text string) (string, error) {
	if !uatWord.MatchString(text) {
		return "", fmt.Errorf("%q is not a plain word", text)
	}
	return fmt.Sprintf("timeout 5 bash -c 'printf %%s %s > /dev/tcp/%s/%d'", text, addr, port), nil
}

// BlockedContacts opens the Contacts menu item "Blocked Contacts".
func (t *Term) BlockedContacts() error { return t.ContactsMenu("Blocked Contacts") }

var uatWord = regexp.MustCompile(`^[a-z0-9]{8,}$`)

// UATKillScript kills the installed client with SIGKILL (no clean exit). It
// fails when there is no client to kill or one survives.
const UATKillScript = `pgrep -f ` + InstallDir + `/ >/dev/null || { echo "control: no client process to kill"; exit 1; }
pkill -KILL -f ` + InstallDir + `/
for i in $(seq 1 50); do pgrep -f ` + InstallDir + `/ >/dev/null || exit 0; sleep 0.2; done
echo "the client survived SIGKILL"
exit 1`

// CutScript drops, in chain of the network VM's table, every TCP frame
// between clients a and b (at addresses aAddr and bAddr), with a counter.
func CutScript(chain, a, aAddr, b, bAddr string) (string, error) {
	if !nftIdent.MatchString(chain) || nftKeywords[chain] || !ident(a, 8) || !ident(b, 8) {
		return "", fmt.Errorf("bad cut: chain %q between %q and %q", chain, a, b)
	}
	if !nftRule.MatchString(aAddr) || !nftRule.MatchString(bAddr) {
		return "", fmt.Errorf("bad address %q or %q", aAddr, bAddr)
	}
	var s strings.Builder
	fmt.Fprintf(&s, "nft list table bridge %s >/dev/null 2>&1 || nft add table bridge %s\n", tnTable, tnTable)
	fmt.Fprintf(&s, "nft add chain bridge %s %s '{ type filter hook prerouting priority -10; policy accept; }' || exit 1\n",
		tnTable, chain)
	for _, leg := range [][2]string{{a, bAddr}, {b, aAddr}} {
		fmt.Fprintf(&s, "nft add rule bridge %s %s iifname \"$(cat /run/tn/nic-%s)\" ip daddr %s "+
			"ip protocol tcp counter drop || exit 1\n", tnTable, chain, leg[0], leg[1])
	}
	return s.String(), nil
}

// UncutScript removes the drop rules of CutScript.
func UncutScript(chain string) (string, error) {
	if !nftIdent.MatchString(chain) || nftKeywords[chain] {
		return "", fmt.Errorf("bad nft chain name %q", chain)
	}
	return fmt.Sprintf("nft flush chain bridge %s %s && nft delete chain bridge %s %s", tnTable, chain, tnTable, chain), nil
}

// UATNoTraceScript fails when marker (the text of the chat messages) or
// secret (the store passphrase) is in any file of the client VM's writable
// trees: no message or passphrase is on disk. Control: a file holding the
// marker, written by the script, must be found by the same search. A search
// that cannot run is a failure.
func UATNoTraceScript(marker, secret string) (string, error) {
	if !uatWord.MatchString(marker) {
		return "", fmt.Errorf("marker %q is not a plain word", marker)
	}
	if secret == "" || strings.ContainsAny(secret, "\n\r") {
		return "", fmt.Errorf("bad secret")
	}
	return `[ -s /work/data/identity.store ] || { echo "no identity store to search beside"; exit 1; }
search() { grep -r -a -l -F -e "$1" /work /tmp /var /root /home /etc 2>/dev/null; true; }
printf '%s\n' ` + ShellQuote(marker) + ` > /work/data/.uat-control
search ` + ShellQuote(marker) + ` | grep -qx /work/data/.uat-control || { echo "control: the search does not find a planted marker"; exit 1; }
rm -f /work/data/.uat-control
hit=$(search ` + ShellQuote(marker) + `)
[ -z "$hit" ] || { echo "message text on disk:"; echo "$hit"; exit 1; }
hit=$(search ` + ShellQuote(secret) + `)
[ -z "$hit" ] || { echo "the passphrase is on disk:"; echo "$hit"; exit 1; }
echo "no message text and no passphrase in /work /tmp /var /root /home /etc (control found)"
`, nil
}

// UATPortScript connects to addr:port from a client VM; it exits 0 only
// when the connection is accepted.
func UATPortScript(addr string, port int) string {
	return fmt.Sprintf("timeout 5 bash -c 'exec 3<>/dev/tcp/%s/%d'", addr, port)
}

// UATPortRefused is bash's text for a closed port on a reachable host.
const UATPortRefused = "Connection refused"

// UATStopScript stops the client, records the store's digest and clears the
// recorded exit status, then starts the client again (locked at its launch
// prompt).
const UATStopScript = `app_stop
rm -f /output/app-exit
sha256sum /work/data/identity.store > /run/uat-store.sha || exit 1
app_start`

// UATRefusedStartScript succeeds only when the client has ended with a
// status other than 0 and the identity store is byte for byte unchanged.
const UATRefusedStartScript = `for i in $(seq 1 60); do [ -s /output/app-exit ] && break; sleep 1; done
[ -s /output/app-exit ] || { echo "the client did not end after three wrong passphrases"; exit 1; }
[ "$(cat /output/app-exit)" != 0 ] || { echo "the refused start ended with status 0"; exit 1; }
sha256sum --check --status /run/uat-store.sha || { echo "the identity store changed"; exit 1; }
echo "refused start: exit $(cat /output/app-exit), identity store unchanged"`

// Packet rules of the absence checks (CounterScript). Only packets the
// client itself starts are counted where a peer may probe it: a reset in
// answer to a probe is not a dial.
const (
	RuleSYN  = "ip protocol tcp tcp flags == syn"
	RuleMDNS = "ip protocol udp udp dport 5353"
	RuleDNS  = "ip protocol udp udp dport 53"
)

// RuleDial counts connection attempts to addr.
func RuleDial(addr string) string { return "ip daddr " + addr + " " + RuleSYN }

// RuleTCPTo counts every TCP packet to addr.
func RuleTCPTo(addr string) string { return "ip daddr " + addr + " ip protocol tcp" }
