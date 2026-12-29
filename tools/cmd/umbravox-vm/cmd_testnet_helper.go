// SPDX-License-Identifier: Apache-2.0
package main

// ./uv vm testnet helper | address-change | one-helper: a helper on a server
// (doc/RUN-A-HELPER.md) and two apps behind two NATs that know only its entry
// code. h1 runs the guide's commands on the installed package. The test image
// is NixOS: /etc/systemd/system is read-only there, so the unit goes to
// /run/systemd/system and is started, not enabled; start at boot is not
// covered.

import (
	"fmt"
	"regexp"
	"strings"
	"time"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/testnet"
)

// Screen texts of the app (TUI/HomeView, PasteInvite, Invite; App/PasteField,
// KeepSession). Change them here only.
const (
	uiPasteAction = "I have an invitation or entry code" // button on the empty screen
	uiPasteTitle  = "Invitation or Entry Code"
	uiCodeTaken   = "Entry code taken:"
	uiHelperAsk   = "The helpers in this code will see"
	uiInvite      = "Invite someone" // button on the empty screen
	uiInviteTitle = "Invite Someone"
	uiCopyLink    = "Copy link"
	uiAccept      = "Connect with "         // followed by the inviter's name; confirmed with Enter
	uiLost        = "[Reconnecting"         // a note in the chat
	uiStillLost   = "[Waiting for "         // the note that may follow it
	uiOnlineMark  = "\u25cf"                // beside a contact that is connected
	uiHelped      = "[1 helper]"            // beside the name of a chat through a relay
	uiConnected   = "accepted your request" // status of the side that dials
	uiAnswered    = "you are now contacts"  // note in the chat of the side that was dialled
)

const (
	helperData = "/var/lib/umbravox-helper"
	helperUnit = "umbravox-helper"
	helperPort = 7855
)

// The guide's commands, as the guide writes them.
const (
	helperUserCmd = "useradd --system --user-group --home-dir " + helperData +
		" --shell /usr/sbin/nologin umbravox"
	helperDirCmd  = "install -d -o umbravox -g umbravox -m 700 " + helperData
	helperCodeCmd = "runuser -u umbravox -- /opt/umbravox/current/bin/umbravox relay --data " +
		helperData + " --entry-code"
)

var entryCodeLine = regexp.MustCompile(`(?m)^umbravox://entry#\S+`)

func init() {
	tnScenarios["helper"] = helperScenario("", tnHelperRestart, true)
	tnScenarios["address-change"] = helperScenario("d", tnAddressChange, false)
	tnScenarios["one-helper"] = helperScenario("", tnOneHelper, false)
}

// helperScenario: h1 on a routed LAN, b1 and c1 behind NATs; second is b1's
// second NAT LAN, when it moves.
func helperScenario(second string, then func(*tnRun) bool, reboots bool) tnScenario {
	lans := []testnet.LAN{{Name: "a", Index: 1}, {Name: "b", Index: 2, NAT: true}, {Name: "c", Index: 3, NAT: true}}
	if second != "" {
		lans = append(lans, testnet.LAN{Name: second, Index: 4, NAT: true})
	}
	return tnScenario{
		topo: testnet.Topology{LANs: lans, Clients: []testnet.Client{
			{Name: "h1", LAN: "a", Host: 10}, {Name: "b1", LAN: "b", Host: 10, Second: second},
			{Name: "c1", LAN: "c", Host: 10},
		}},
		clients:  tnHelperClient,
		run:      func(r *tnRun) { defer r.dumpScreens(); _ = r.helperChat() && then(r) },
		deadline: 40 * time.Minute,
		reboots:  reboots,
	}
}

// tnHelperClient: the apps advertise no address; h1 starts no app.
func tnHelperClient(c testnet.Client) testnet.ClientOptions {
	o := tnAppClient(c)
	delete(o.Config, "advertised_endpoint")
	if c.Name == "h1" {
		o.StartApp = false
	}
	return o
}

// helperStartScript is the guide's steps 2 to 7 on a package already
// unpacked and checked by the role script; it can run again after a reboot.
func helperStartScript(installed, host string) string {
	return fmt.Sprintf(`set -e
ln -sfn %[1]s /opt/umbravox/current
getent passwd umbravox >/dev/null || %[2]s
%[3]s
runuser -u umbravox -- sh -c 'umask 077; cat > %[4]s/config' <<'END'
relay_key_file = %[4]s/relay.key
relay_port = %[5]d
relay_host = %[6]s
END
mkdir -p /run/systemd/system
cp /opt/umbravox/current/share/umbravox/%[7]s.service /run/systemd/system/
systemctl daemon-reload
systemctl start %[7]s
for i in $(seq 30); do journalctl -u %[7]s -b | grep -q 'Public relay running' && break; sleep 1; done
systemctl is-active %[7]s
journalctl -u %[7]s -b | grep -F 'Relay entry: '
journalctl -u %[7]s -b | grep -F 'Public relay running'
`, testnet.ShellQuote(installed), helperUserCmd, helperDirCmd, helperData, helperPort, host, helperUnit)
}

// entryCode takes the code from the output of the guide's command.
func entryCode(out string) (string, error) {
	code := entryCodeLine.FindString(out)
	if code == "" {
		return "", fmt.Errorf("no entry code in: %s", testnet.LastLines(out, 4))
	}
	return code, nil
}

func (r *tnRun) helperStart(when string) bool {
	p := testnet.Package{Root: r.pkg.RootDir}
	return r.expectCtl(r.clients["h1"], "h1 runs the helper by the guide "+when,
		helperStartScript(p.Installed(), tnClientAddr["h1"]), 0, 2*time.Minute)
}

func (r *tnRun) helperCode() (string, bool) {
	rc, out, err := r.clients["h1"].Ctl(helperCodeCmd, time.Minute)
	if err == nil && rc != 0 {
		err = fmt.Errorf("exit %d: %s", rc, testnet.LastLines(out, 4))
	}
	code := ""
	if err == nil {
		code, err = entryCode(out)
	}
	return code, r.step("h1 prints its entry code", err)
}

// pasteLink opens the one paste field and pastes a whole link, which is
// read at once.
func pasteLink(t *testnet.Term, link string) error {
	if err := t.Click(uiPasteAction); err != nil {
		return err
	}
	if err := t.WaitText(uiPasteTitle, 15*time.Second); err != nil {
		return err
	}
	return t.Paste(link)
}

func (r *tnRun) enterCode(n, code string) bool {
	t := r.terms[n]
	return r.step(n+" pastes the entry code", pasteLink(t, code)) &&
		r.step(n+" is told the code was taken", t.WaitText(uiCodeTaken, 30*time.Second)) &&
		r.step(n+" is told who sees its address", t.WaitText(uiHelperAsk, 30*time.Second)) &&
		r.step(n+" closes the dialog", t.Type(testnet.KeyEsc))
}

// copiedLink waits for the card link the app gave its terminal's clipboard.
func copiedLink(t *testnet.Term) (string, error) {
	var link string
	err := t.WaitFor("a copied link", time.Minute, func(string) bool {
		text, err := testnet.Clipboard(t.Screen.Raw())
		link = text
		return err == nil && strings.HasPrefix(text, "umbravox://card#")
	})
	return link, err
}

// makeInvitation: b1 makes a one-person invitation and copies its link.
func (r *tnRun) makeInvitation() (string, bool) {
	tb := r.terms["b1"]
	if !r.step("b1 opens Invite someone", tb.Click(uiInvite)) ||
		!r.step("b1 copies the link", tb.Press(uiInviteTitle, uiCopyLink)) {
		return "", false
	}
	link, err := copiedLink(tb)
	return link, r.step("b1's invitation is read", err) && r.step("b1 closes the dialog", tb.Type(testnet.KeyEsc))
}

// invite: b1 makes an invitation, c1 takes it.
func (r *tnRun) invite() bool {
	tb, tc := r.terms["b1"], r.terms["c1"]
	link, ok := r.makeInvitation()
	return ok && r.step("c1 pastes the invitation", pasteLink(tc, link)) &&
		r.step("c1 is asked to connect", tc.WaitText(uiAccept, time.Minute)) &&
		r.step("c1 connects", tc.Type(testnet.KeyEnter)) &&
		r.step("c1 is connected", tc.WaitText(uiConnected, 2*time.Minute)) &&
		r.step("b1 is connected", tb.WaitText(uiAnswered, 2*time.Minute))
}

func (r *tnRun) helperChat() bool {
	if !r.helperStart("at first") {
		return false
	}
	code, ok := r.helperCode()
	return ok && r.launchAll("b1", "c1") && r.enterCode("b1", code) && r.enterCode("c1", code) &&
		r.invite() && r.exchange("first: ", "one"+r.nonce+" ", "b1", "c1", r.terms["c1"])
}

// lost waits for each chat to say that its connection is gone.
func (r *tnRun) lost(names ...string) bool {
	for _, n := range names {
		err := r.terms[n].WaitFor("the note of a lost connection", 4*time.Minute, func(s string) bool {
			return strings.Contains(s, uiLost) || strings.Contains(s, uiStillLost)
		})
		if !r.step(n+" says it is reconnecting", err) {
			return false
		}
	}
	return true
}

// again waits for the notes to go and sends text both ways.
func (r *tnRun) again(mark string, names ...string) bool {
	for _, n := range names {
		err := r.terms[n].WaitFor("the notes of a lost connection to go", 3*time.Minute, func(s string) bool {
			return !strings.Contains(s, uiLost) && !strings.Contains(s, uiStillLost)
		})
		if !r.step(n+" is connected again", err) {
			return false
		}
	}
	return r.exchange("after: ", mark+r.nonce+" ", "c1", "b1", r.terms["b1"])
}

// tnHelperRestart: h1's machine restarts; the helper is started again and
// the chat goes on, with no new code.
func tnHelperRestart(r *tnRun) bool {
	_, err := r.clients["h1"].PowerCut("sync", func() {}, 5*time.Minute)
	return r.step("h1's machine restarts", err) && r.lost("b1", "c1") &&
		r.helperStart("after the restart") && r.again("two", "b1", "c1")
}

// moveScript takes the first link down and brings the second up.
const moveScript = `set -e
read -r i j < /output/nics
ip link set "$i" down
ip link set "$j" up
ip addr add 10.77.4.10/24 dev "$j"
ip route add default via 10.77.4.1`

// tnAddressChange: b1 moves to another network during the chat.
func tnAddressChange(r *tnRun) bool {
	return r.expectCtl(r.clients["b1"], "b1 moves to another network", moveScript, 0, time.Minute) &&
		r.lost("b1") && r.again("moved", "b1", "c1")
}

// tnOneHelper: the only helper is off for some minutes.
func tnOneHelper(r *tnRun) bool {
	if !r.expectCtl(r.clients["h1"], "h1 stops the helper", "systemctl stop "+helperUnit, 0, time.Minute) ||
		!r.lost("b1", "c1") {
		return false
	}
	time.Sleep(4 * time.Minute)
	return r.expectCtl(r.clients["h1"], "h1 starts the helper after some minutes",
		"systemctl start "+helperUnit, 0, time.Minute) && r.again("back", "b1", "c1")
}
