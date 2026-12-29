// SPDX-License-Identifier: Apache-2.0
package main

// Installed steps for claims of doc/recovery/UAT-REGISTER.md that a suite
// alone did not decide, added to the existing scenarios. Each claim that
// something does not happen has a control where the harness can make one.

import (
	"encoding/base64"
	"fmt"
	"path/filepath"
	"strings"
	"time"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/testnet"
)

const (
	cardHead      = "umbravox://card#"
	nearbyDialog  = "Find Nearby"
	nearbyPeer    = "Nearby User"
	panelNearbyAt = "[n] Nearby requests: "
)

// pairUnverified (UAT-03): x and y accept each other and text goes both
// ways before anyone verifies; verifyBoth is the caller's next step, so the
// "Not verified." seen here is the control of its "Verified." marks.
func (r *tnRun) pairUnverified(x, y string, fps map[string]string) bool {
	card, ok := r.shareCard(y)
	return ok && r.sendRequest(x, y, card, fps) && r.acceptRequest(x, y, fps) &&
		r.restartApp(x, "") && r.unverified(x, fps[y]) && r.unverified(y, fps[x]) && r.unverifiedChat(x, y, fps[y])
}

func (r *tnRun) unverified(n, peer string) bool {
	t := r.terms[n]
	ok := r.step(n+" opens Manage Contacts before verifying", t.ContactsMenu("Manage Contacts")) &&
		r.step(n+" views the accepted contact", t.WaitModal("Manage Contacts", shortOf(peer), 20*time.Second)) &&
		r.step(n+" opens its view", t.Press("Manage Contacts", "View 1")) &&
		r.step(n+" shows the contact as not verified", t.WaitModal("Manage Contact", "Not verified.", 20*time.Second))
	_ = t.Type(testnet.KeyEsc)
	return ok
}

func (r *tnRun) unverifiedChat(x, y, fp string) bool {
	tx := r.terms[x]
	return r.step("unverified: "+x+" opens its chat with "+y, openChat(tx, fp)) &&
		r.step("unverified: "+x+" is connected to "+y, tx.WaitFor("the connection", 90*time.Second, tnConnected)) &&
		r.step("unverified: "+x+"'s chat says UNVERIFIED", tx.WaitText("[UNVERIFIED]", 20*time.Second)) &&
		r.exchange("unverified: ", "unv ", x, y, r.terms[y]) &&
		r.restartApp(y, "")
}

// reinstall (UAT-32): the unpacked folder is deleted, as USER-GUIDE says to
// remove the program, and the same package is unpacked again; the identity
// stays. There is no older package, so no update between versions is run.
func (r *tnRun) reinstall(n, fp string) bool {
	p := testnet.Package{Target: r.pkg.Target, File: filepath.Base(r.pkg.Artifact), Root: r.pkg.RootDir}
	bin := testnet.ShellQuote(p.Installed() + "/bin/umbravox")
	remove := fmt.Sprintf("app_stop\n[ -x %s ] || { echo 'control: no launcher to remove'; exit 1; }\n"+
		"rm -rf %s\n[ ! -e %s ] && [ -s /work/data/identity.store ]", bin, testnet.ShellQuote(p.Installed()), bin)
	again := fmt.Sprintf("tar -C %s -xzf %s && %s --version\napp_start",
		testnet.InstallDir, testnet.ShellQuote(p.Path()), bin)
	if !r.expectCtl(r.clients[n], n+" deletes the program folder; its identity store stays", remove, 0, time.Minute) {
		return false
	}
	r.terms[n].Screen.Reset()
	return r.expectCtl(r.clients[n], n+" unpacks the package again and starts it", again, 0, 3*time.Minute) &&
		r.step(n+" unlocks its identity store after the reinstall", r.terms[n].Startup(tnPass, 3*time.Minute)) &&
		r.sameFingerprint(n, fp, "after removing and unpacking the program again")
}

// sendNearby: F4 > Find Nearby, the one listed peer, Send Request.
func sendNearby(t *testnet.Term) error {
	if err := t.ContactsMenu(nearbyDialog); err != nil {
		return err
	}
	if err := t.WaitModal(nearbyDialog, "Found: 1 ", 30*time.Second); err != nil {
		return err
	}
	if err := t.Press(nearbyDialog, "View 1"); err != nil {
		return err
	}
	if err := t.WaitModal(nearbyPeer, "At: ", 15*time.Second); err != nil {
		return err
	}
	return t.Press(nearbyPeer, "Send Request")
}

// panelShowing opens the Privacy panel, waits for a row and closes it.
func panelShowing(t *testnet.Term, marker, want string) error {
	if err := t.OpenPrivacy(); err != nil {
		return err
	}
	err := t.WaitFor(marker+want+" in the Privacy panel", 15*time.Second,
		func(s string) bool { return testnet.PanelShows(s, marker, want) })
	if e := t.Type(testnet.KeyEsc); err == nil {
		err = e
	}
	return err
}

// nearbyPairAndChat (UAT-02, 14): with the DNS server (the only thing
// beyond the LAN) stopped: Find Nearby alone lets nobody ask (control of the
// separate setting), then a2 takes nearby requests and a1's request, sent
// from Find Nearby, leads to a chat with the pinned identity.
func (r *tnRun) nearbyPairAndChat() bool {
	if !r.expectCtl(r.net, "the DNS server is stopped (no WAN service)", "dns_stop", 0, 30*time.Second) {
		return false
	}
	fps, ok := r.fingerprints("a1", "a2")
	return ok && r.nearbyOffRefuses() && r.nearbyRequestsOn() &&
		r.step("a1 sends a2 a request from Find Nearby", sendNearby(r.terms["a1"])) &&
		r.step("a2 sees the nearby request", r.terms["a2"].WaitText("New request: ", 4*time.Minute)) &&
		r.acceptRequest("a1", "a2", fps) && r.connectAndChat("a1", "a2", fps["a2"])
}

func (r *tnRun) nearbyOffRefuses() bool {
	t1, t2 := r.terms["a1"], r.terms["a2"]
	return r.step("a2's Find Nearby is on and its nearby requests are off (separate settings)",
		panelShowing(t2, panelNearbyAt, "OFF")) &&
		r.step("a2's findable setting is off", panelShowing(t2, testnet.PanelFindable, "OFF")) &&
		r.step("a1 sends a request while a2 takes none", sendNearby(t1)) &&
		r.step("a1 reports the request failed", t1.WaitText("Request failed", 4*time.Minute)) &&
		r.step("a2 has no request", contactsDialog(t2, "Contact Requests", "No contact requests."))
}

func (r *tnRun) nearbyRequestsOn() bool {
	t := r.terms["a2"]
	ok := r.step("a2 opens the Privacy panel", t.OpenPrivacy()) &&
		r.step("a2 turns nearby requests on", t.PanelSetting(panelNearbyAt, "ON,", "n"))
	_ = t.Type(testnet.KeyEsc)
	return ok
}

// tamperCard changes one bit of the card's signature.
func tamperCard(link string) (string, error) {
	a, err := base64.RawURLEncoding.DecodeString(strings.TrimPrefix(link, cardHead))
	if err != nil || !strings.HasPrefix(link, cardHead) || len(a) < 64 {
		return "", fmt.Errorf("not a contact card link: %v", err)
	}
	a[len(a)-1] ^= 1
	return cardHead + base64.RawURLEncoding.EncodeToString(a), nil
}

// uatTampered (UAT-04): a changed card is refused and nothing is stored or
// dialled; the unchanged card, previewed next, is the control.
func (r *tnRun) uatTampered(card string) bool {
	bad, err := tamperCard(card)
	t := r.terms["a2"]
	return r.step("a changed copy of a1's card is made", err) &&
		r.step("a2 opens Add Contact for the changed card", t.ContactsMenu("Add Contact")) &&
		r.step("a2 pastes the changed card", t.Prompt(uatAddPrompt, bad)) &&
		r.step("a2 refuses the changed card", t.WaitText("Not a valid contact card", 30*time.Second)) &&
		r.step("a2 stored no contact from it", contactsDialog(t, "Manage Contacts", "No contacts yet.")) &&
		r.step("a2 holds no outgoing request from it", contactsDialog(t, "Contact Requests", "No contact requests.")) &&
		r.countStep("uat-save", "a2 dials nothing for the changed card", false)
}

// uatWide (UAT-12): wide (CJK) and combining characters. The terminal
// model gives every rune one cell, so this shows the text arrives and is
// drawn in order, not its column widths.
func (r *tnRun) uatWide() bool {
	text := uatMarker + " \u4e2d\u6587 e\u0301"
	return r.step("a2 sends wide and combining characters", tnSay(r.terms["a2"], text)) &&
		r.step("a1 shows the wide and combining characters", r.terms["a1"].WaitText(text, 30*time.Second))
}

// uatLockedDisk (UAT-23): the disk search again while a1 is locked.
func (r *tnRun) uatLockedDisk() bool {
	script, err := testnet.UATNoTraceScript(uatMarker, tnPass)
	return r.step("the disk search script for the locked a1", err) &&
		r.expectCtl(r.clients["a1"], "the locked a1 has no message text or passphrase on disk (control found)",
			script, 0, 3*time.Minute)
}

// uatNoExposureAsked (UAT-16, 02): relay-only a1 is asked for Internet
// discovery and for findable; the packet counters decide the first.
func (r *tnRun) uatNoExposureAsked() bool {
	t := r.terms["a1"]
	ok := r.step("relay-only a1 opens the Privacy panel", t.OpenPrivacy()) &&
		r.step("relay-only a1 presses Internet discovery", t.Type("d")) &&
		r.step("relay-only a1 presses Findable", t.Type("a")) &&
		r.step("relay-only a1 refuses findable", t.WaitText("findable stays off", 20*time.Second))
	_ = t.Type(testnet.KeyEsc)
	return ok
}

// dhtWireClean (UAT-13): neither captured DHT link holds a fingerprint or
// display name of the pair in clear. The control is a plain string sent over
// the same link. It does not show what a node learns after decrypting.
func (r *tnRun) dhtWireClean(fps map[string]string) bool {
	probe := "uatprobe" + r.nonce
	script, err := testnet.PlainSendScript(tnClientAddr["s1"], tnDHTPort, probe)
	if !r.step("the plain probe script for the DHT link", err) ||
		!r.expectCtl(r.clients["u1"], "u1 sends a plain string to s1 (control)", script, 0, 30*time.Second) {
		return false
	}
	time.Sleep(3 * time.Second)
	needles, err := r.serverNeedles("u2", "u1", "srv"+r.nonce, fps)
	if !r.step("the DHT wire search's needles", err) {
		return false
	}
	return r.linkClean("u1", probe, needles) && r.linkClean("s1", probe, needles)
}

func (r *tnRun) linkClean(n, probe string, needles []testnet.Needle) bool {
	p, err := testnet.ReadCapture(r.linkPath(n))
	if !r.step(n+"'s link capture is read", err) ||
		!r.step("the search finds the plain string on "+n+"'s link (control)", uatFound(p, probe, true)) {
		return false
	}
	ok := true
	for _, needle := range needles {
		ok = r.step(n+"'s link does not hold "+needle.Label+" in clear", uatFound(p, needle.Text, false)) && ok
	}
	return ok
}

// routesDown (UAT-17, 22): without s1 (and s2, which s1 told it of), u1
// still joins through the typed s3; with every node stopped it says so; s1 started again, it joins again.
func (r *tnRun) routesDown() bool {
	t := r.terms["u1"]
	return r.stopApps("s1", "s2") && r.restartApp("u1", "") &&
		r.step("u1 joins without s1, through the typed node", internetShows(t, "Joined: ", 5*time.Minute)) &&
		r.stopApps("s3") && r.restartApp("u1", "") && r.unavailable() &&
		r.startAgain("s1") &&
		r.step("u1 joins again once s1 is back", internetShows(t, "Joined: ", 10*time.Minute))
}

func (r *tnRun) stopApps(names ...string) bool {
	for _, n := range names {
		if !r.expectCtl(r.clients[n], n+" stops", "app_stop", 0, time.Minute) {
			return false
		}
	}
	return true
}

// unavailable waits before reading: a start shows the same words until a
// node has answered.
func (r *tnRun) unavailable() bool {
	time.Sleep(2 * time.Minute)
	return r.step("with every node stopped u1 says no other node is reached",
		internetShows(r.terms["u1"], "no other node reached yet", time.Second))
}

func (r *tnRun) startAgain(n string) bool {
	r.terms[n].Screen.Reset()
	return r.expectCtl(r.clients[n], n+" starts again", "app_start", 0, time.Minute) &&
		r.step(n+" unlocks its identity store", r.terms[n].Startup(tnPass, 3*time.Minute))
}

// importStartsNothing (UAT-02): with Internet discovery off, importing a
// list dials none of its nodes; turning discovery on then does (the control,
// joinedThroughList).
func (r *tnRun) importStartsNothing(link string) bool {
	if !r.step("u1 turns Internet discovery off", r.dhtSwitch("u1", false)) || !r.trust(link) {
		return false
	}
	time.Sleep(time.Minute)
	return r.dials("the import with Internet discovery off dials no node", false, false) &&
		r.step("u1 turns Internet discovery on", r.dhtSwitch("u1", true))
}

// relayDialsNobody (UAT-19): r1's connection attempts are counted from
// before any client uses it. relayFailures reads the count.
func (r *tnRun) relayDialsNobody() bool {
	// Connections to r2's relay port are the first of two helpers reaching
	// the second; anything else is r1 dialling for a user.
	r2 := tnClientAddr["r2"]
	script, err := testnet.CounterScript("uat-relayout", "r1",
		"ip daddr ne "+r2+" "+testnet.RuleSYN, "ip daddr "+r2+" tcp dport ne 7855 "+testnet.RuleSYN)
	return r.step("the counter of r1's own connections", err) &&
		r.expectCtl(r.net, "count the connections r1 opens", script, 0, 30*time.Second)
}

// relayFailures (UAT-19): b1 is relay-only here. No shared relay, a relay of
// another identity, and bytes that ask the relay to reach a third host.
func (r *tnRun) relayFailures(entry string, fps map[string]string) bool {
	return r.noSharedRelay(fps) && r.otherRelayIdentity(entry, fps) && r.noOpenProxy()
}

func (r *tnRun) noSharedRelay(fps map[string]string) bool {
	other := tnClientAddr["r1"] + ":7999#" + strings.Repeat("cd", 32)
	t := r.terms["b1"]
	return r.restartApp("b1", "conf_set relays '"+other+"'") &&
		r.step("b1 (no relay in common) opens its chat with c1", openChat(t, fps["c1"])) &&
		r.step("b1 says its own helper does not answer",
			t.WaitText("Your helper does not answer", time.Minute))
}

// otherRelayIdentity: r1 comes back with another key; b1 keeps the pinned
// one. With the first key back, the same b1 gets through (control).
func (r *tnRun) otherRelayIdentity(entry string, fps map[string]string) bool {
	relay := r.clients["r1"]
	back := "app_stop\nmv /work/data/relay.key.first /work/data/relay.key\napp_start"
	return r.relayKeyChanged(entry) && r.changedRelayRefused(entry, fps) &&
		r.expectCtl(relay, "r1 restarts with its first key", back, 0, time.Minute) &&
		r.restartApp("c1", "") && r.relayChat("b1", "c1", fps["c1"], "fast")
}

func (r *tnRun) relayKeyChanged(entry string) bool {
	swap := "app_stop\nmv /work/data/relay.key /work/data/relay.key.first\napp_start"
	r.terms["r1"].Screen.Reset()
	if !r.expectCtl(r.clients["r1"], "r1 restarts with another relay key", swap, 0, time.Minute) {
		return false
	}
	now, ok := r.relayEntryOf("r1")
	return ok && r.step("r1's entry has another key", tnExpectDiffers(now, entry))
}

func (r *tnRun) changedRelayRefused(entry string, fps map[string]string) bool {
	t := r.terms["b1"]
	return r.restartApp("b1", "conf_set relays '"+entry+"'") &&
		r.step("b1 opens its chat with c1 through the changed relay", openChat(t, fps["c1"])) &&
		r.step("b1 does not connect through a relay of another identity",
			t.WaitFor("the refused dial", 3*time.Minute, tnDialRefused))
}

func tnExpectDiffers(got, old string) error {
	if got == old {
		return fmt.Errorf("unchanged: %q", got)
	}
	return nil
}

func (r *tnRun) noOpenProxy() bool {
	ask := fmt.Sprintf("timeout 5 bash -c 'exec 3<>/dev/tcp/%s/7855; printf \"CONNECT %s:7853 HTTP/1.1\\r\\n\\r\\n\" >&3; "+
		"sleep 3'; true", tnClientAddr["r1"], tnClientAddr["r2"])
	own := fmt.Sprintf("timeout 3 bash -c 'exec 3<>/dev/tcp/%s/7855'; true", testnet.DNSAddr)
	if !r.expectCtl(r.clients["b1"], "b1 asks r1 to connect to a third host", ask, 0, 30*time.Second) {
		return false
	}
	time.Sleep(3 * time.Second)
	return r.countStep("uat-relayout", "r1 opened no connection but to the second relay since it started serving", false) &&
		r.expectCtl(r.clients["r1"], "r1's host opens one connection itself (control)", own, 0, 30*time.Second) &&
		r.countStep("uat-relayout", "the counter sees r1's own connection (control)", true)
}

// relayFailover (UAT-20): with both relays configured and r1 stopped, b1
// reaches c1 through r2.
func (r *tnRun) relayFailover(first, second string, fps map[string]string) bool {
	return r.restartApp("b1", "conf_set relays '"+first+","+second+"'") &&
		r.expectCtl(r.clients["r1"], "r1 stops", "app_stop", 0, time.Minute) &&
		r.relayChat("b1", "c1", fps["c1"], "failover") &&
		r.step("failover: the chat goes through one helper", r.terms["b1"].WaitText(uiHelped, time.Minute)) &&
		r.expectCtlFails(r.clients["b1"], "r1's relay port is closed",
			testnet.UATPortScript(tnClientAddr["r1"], 7855), testnet.UATPortRefused, 30*time.Second)
}

// secondBehindNAT (UAT-20): b2, behind the same NAT as b1, becomes c1's
// contact and reaches it through the relay while b1 is running.
func (r *tnRun) secondBehindNAT(entries string, fps map[string]string) bool {
	if !r.startWithRelay(entries, "b2") {
		return false
	}
	fp, ok := r.fingerprint("b2")
	if !ok {
		return false
	}
	both := map[string]string{"b2": fp, "c1": fps["c1"]}
	card, ok := r.shareCard("c1")
	return ok && r.sendRequest("b2", "c1", card, both) && r.acceptRequest("b2", "c1", both) &&
		r.shareRelays("b2", "c1") && r.restartApp("c1", "") && r.secondChat(both)
}

// secondChat is the chat of b2 and c1 through the relay.  c1's chat with b1
// has come back as well and is the one shown, so c1 opens the other first.
func (r *tnRun) secondChat(fps map[string]string) bool {
	return r.relayConnect("b2", "c1", fps["c1"], "fast") &&
		r.step("fast: c1 opens its chat with b2", openChat(r.terms["c1"], fps["b2"])) &&
		r.exchange("fast: ", "fast ", "b2", "c1", r.terms["c1"])
}

// otherFolder (UAT-32, USER-GUIDE section 14): the data folder is copied,
// the package unpacked in a second folder and started with the same --data;
// then the copy is put back and the first folder's program started. There is
// only one package, so both folders hold the same version.
func (r *tnRun) otherFolder(n string, fps map[string]string, peer string) bool {
	return r.secondFolder(n) && r.keptInFolder(n, fps, peer, "the same version in another folder") &&
		r.copyPutBack(n) && r.keptInFolder(n, fps, peer, "the copy put back and the first folder's program")
}

func (r *tnRun) secondFolder(n string) bool {
	p := testnet.Package{Target: r.pkg.Target, File: filepath.Base(r.pkg.Artifact), Root: r.pkg.RootDir}
	other := testnet.InstallDir + "2"
	bin := testnet.ShellQuote(other + "/" + p.Root + "/bin/umbravox")
	start := fmt.Sprintf("app_stop\nrm -rf /work/data.copy && cp -a /work/data /work/data.copy &&\n"+
		"mkdir -p %s && tar -C %s -xzf %s && %s --version &&\n"+
		"{ ( setsid --ctty --wait sh -c 'stty rows %d cols %d && exec \"$@\"' umbravox %s --data /work/data "+
		"</dev/hvc0 >/dev/hvc0 2>&1; echo $? > /output/app-exit ) & }",
		other, other, testnet.ShellQuote(p.Path()), bin, tnRows, tnCols, bin)
	r.terms[n].Screen.Reset()
	return r.expectCtl(r.clients[n], n+" copies its data folder and starts the same version from another folder",
		start, 0, 3*time.Minute) &&
		r.step(n+" unlocks its identity store in the other folder's program", r.terms[n].Startup(tnPass, 3*time.Minute))
}

func (r *tnRun) keptInFolder(n string, fps map[string]string, peer, when string) bool {
	return r.sameFingerprint(n, fps[n], "with "+when) &&
		r.step(n+" still lists its contact with "+when,
			contactsDialog(r.terms[n], "Manage Contacts", shortOf(fps[peer])))
}

func (r *tnRun) copyPutBack(n string) bool {
	back := fmt.Sprintf("pkill -TERM -f %[1]s; sleep 2; pkill -KILL -f %[1]s\n"+
		"rm -rf /work/data/* && cp -a /work/data.copy/. /work/data/ &&\napp_start",
		testnet.ShellQuote(testnet.InstallDir+"2/"))
	r.terms[n].Screen.Reset()
	return r.expectCtl(r.clients[n], n+" quits, puts the copy back and starts the first folder's program (same version)",
		back, 0, 2*time.Minute) &&
		r.step(n+" unlocks its identity store with the copy put back", r.terms[n].Startup(tnPass, 3*time.Minute))
}

const (
	unansweredControl = 9 * time.Minute
	unansweredEnd     = 11 * time.Minute // requestLifetimeSeconds is 10 minutes
)

// unansweredRequest (UAT-05): x asks y, y does not answer. The request is
// still listed at 9 minutes (control) and gone by 11. x's request session
// ends; x's pending record stays as "Outgoing", which it may send again.
func (r *tnRun) unansweredRequest(x, y string) bool {
	fps, ok := r.fingerprints(x, y)
	if !ok {
		return false
	}
	card, ok := r.shareCard(y)
	if !ok {
		return false
	}
	before := time.Now()
	if !r.sendRequest(x, y, card, fps) {
		return false
	}
	after := time.Now()
	return r.expectCtl(r.clients[x], x+" marks its event log", testnet.LogMarkScript, 0, 30*time.Second) &&
		r.stillWaiting(y, before) && r.requestEnded(x, y, after) && r.nothingMade(x, y)
}

func (r *tnRun) stillWaiting(y string, before time.Time) bool {
	time.Sleep(time.Until(before.Add(unansweredControl)))
	return r.step(y+" still lists the unanswered request after about 9 minutes (control)",
		contactsDialog(r.terms[y], "Contact Requests", "Incoming: 1 "))
}

func (r *tnRun) requestEnded(x, y string, after time.Time) bool {
	time.Sleep(time.Until(after.Add(unansweredEnd)))
	return r.step(y+"'s Contact Requests is empty 11 minutes after the request",
		contactsDialog(r.terms[y], "Contact Requests", "No contact requests.")) &&
		r.expectCtl(r.clients[x], x+"'s request session has ended",
			testnet.WaitLogScript(`transport\.(peer_disconnected|connection_lost)`, 60), 0, 2*time.Minute)
}

func (r *tnRun) nothingMade(x, y string) bool {
	return r.step(y+" made no contact", contactsDialog(r.terms[y], "Manage Contacts", "No contacts yet.")) &&
		r.step(y+" has no conversation with "+x, noConversation(r.terms[y])) &&
		r.step(x+" has no conversation with "+y, noConversation(r.terms[x])) &&
		r.step(x+" lists no incoming request and keeps one outgoing, not accepted (it may send again)",
			contactsDialog(r.terms[x], "Contact Requests", "Incoming: 0   Outgoing, not accepted yet: 1"))
}

const (
	operatorRelayDir = "/work/r2conf"
	operatorBootDir  = "/work/bootconf"
)

// operatorRelay (UAT-26, USER-GUIDE section 15): the installed package
// writes the relay's and a starting node's configuration files; n then runs
// its relay from the relay's file, refuses a key file others can read, and
// gets another entry from a new key. n is left running for the scenario.
func (r *tnRun) operatorRelay(n string) bool {
	return r.configInits(n) && r.relayFromConfig(n)
}

func (r *tnRun) launcher() string {
	p := testnet.Package{Root: r.pkg.RootDir}
	return testnet.ShellQuote(p.Installed() + "/bin/umbravox")
}

func configInitScript(bin, role, dir string) string {
	return fmt.Sprintf("%[1]s config init --role %[2]s --data %[3]s || exit 1\n"+
		"[ \"$(stat -c %%a %[3]s/config)\" = 600 ] || { echo 'mode is not 0600'; exit 1; }\n"+
		"cp %[3]s/config /run/config.first\n"+
		"out=$(%[1]s config init --role %[2]s --data %[3]s 2>&1) && { echo 'second run succeeded'; exit 1; }\n"+
		"echo \"$out\" | grep -F 'exists; not overwritten' && cmp %[3]s/config /run/config.first",
		bin, role, dir)
}

func (r *tnRun) configInits(n string) bool {
	for _, c := range [][2]string{{"relay", operatorRelayDir}, {"bootstrap", operatorBootDir}} {
		if !r.expectCtl(r.clients[n], n+": config init --role "+c[0]+
			" writes a 0600 file and a second run refuses to overwrite it",
			configInitScript(r.launcher(), c[0], c[1]), 0, time.Minute) {
			return false
		}
	}
	return true
}

func (r *tnRun) relayFromConfig(n string) bool {
	key := operatorRelayDir + "/relay.key"
	edit := fmt.Sprintf("sed -i -e 's|^relay_key_file = .*|relay_key_file = %s|' "+
		"-e 's|^relay_port = .*|relay_port = 7855|' -e 's|^relay_host = .*|relay_host = %s|' %s/config\napp_start",
		key, tnClientAddr[n], operatorRelayDir)
	first, ok := r.startRelay(n, "from its configuration file", edit)
	if !ok || !r.openKeyRefused(n, key) {
		return false
	}
	again, ok := r.startRelay(n, "with a new key (old one moved away)",
		fmt.Sprintf("chmod 600 %[1]s && mv %[1]s %[1]s.old && app_start", key))
	return ok && r.step(n+"'s new key gives another entry", tnExpectDiffers(again, first))
}

func (r *tnRun) startRelay(n, how, script string) (string, bool) {
	r.terms[n].Screen.Reset()
	if !r.expectCtl(r.clients[n], n+" starts its relay "+how, script, 0, time.Minute) {
		return "", false
	}
	entry, ok := r.relayEntryOf(n)
	return entry, ok && r.step(n+" says the public relay is running",
		r.terms[n].WaitText("Public relay running (no identity store, no contacts, no chat).", 30*time.Second))
}

func (r *tnRun) openKeyRefused(n, key string) bool {
	script := fmt.Sprintf("app_stop\n[ \"$(stat -c %%a %[1]s)\" = 600 ] || { echo 'control: key not 0600'; exit 1; }\n"+
		"chmod 644 %[1]s\nout=$(timeout 30 %[2]s relay --data %[3]s 2>&1); rc=$?\necho \"$out\"\n"+
		"[ $rc != 0 ] && [ $rc != 124 ] && echo \"$out\" | grep -F 'must be mode 0600'",
		key, r.launcher(), operatorRelayDir)
	return r.expectCtl(r.clients[n], n+" refuses a key file that others can read", script, 0, 2*time.Minute)
}
