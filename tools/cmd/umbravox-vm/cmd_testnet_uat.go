// SPDX-License-Identifier: Apache-2.0
package main

// ./uv vm testnet uat | uat-relay: the UAT checks that need the installed
// package and that no other scenario makes (doc/recovery/UAT-REGISTER.md
// names each step). Every claim that something does not happen has a
// control step that shows the same instrument seeing it happen.

import (
	"fmt"
	"strings"
	"time"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/testnet"
)

func init() {
	two := []testnet.Client{{Name: "a1", LAN: "a", Host: 10}, {Name: "a2", LAN: "a", Host: 11}}
	lan := []testnet.LAN{{Name: "a", Index: 1}}
	// UAT-01, 03, 04, 05, 10, 11, 12, 23, 24, 28: see tnUAT.
	tnScenarios["uat"] = tnScenario{
		topo:     testnet.Topology{LANs: lan, Clients: two},
		clients:  tnAppClient,
		run:      tnUAT,
		deadline: 60 * time.Minute,
		capture:  "a1",
	}
	// UAT-16: relay-only suppresses every direct, LAN, DHT and DNS path;
	// see tnUATRelay.
	tnScenarios["uat-relay"] = tnScenario{
		topo: testnet.Topology{LANs: lan, Clients: append([]testnet.Client{
			{Name: "r1", LAN: "a", Host: 20}}, two...)},
		clients:  tnUATRelayClient,
		run:      tnUATRelay,
		deadline: 60 * time.Minute,
		capture:  "r1",
	}
}

// tnUATRelayClient is tnNATClient; a1 also knows the test zone, so that its
// Internet discovery asks the DNS server when it is on.
func tnUATRelayClient(c testnet.Client) testnet.ClientOptions {
	o := tnNATClient(c)
	if c.Name == "a1" {
		o.Config["dht_bootstrap_dns"] = testnet.Zone
	}
	return o
}

const (
	uatMarker = "uatmarker7q"
	uatWrong  = "wrong passphrase that is long enough to be typed"
)

// tnUAT runs its parts in order; a part that cannot go on ends the run.
func tnUAT(r *tnRun) {
	defer r.dumpScreens()
	if !r.launchAll("a1", "a2") {
		return
	}
	fps, ok := r.fingerprints("a1", "a2")
	if !ok {
		return
	}
	_ = r.uatWrongPassphrase("a1", fps["a1"]) && r.uatFirstContact(fps) && r.uatChat(fps) &&
		r.uatLock(fps) && r.uatBlock(fps) && r.uatLast(fps)
}

// uatLast: the reset, then the search of everything the run put on the wire,
// then a2, no longer needed, deletes everything.
func (r *tnRun) uatLast(fps map[string]string) bool {
	return r.uatReset(fps) && r.uatWireClean() && r.uatDelete("a2")
}

// uatWrongPassphrase (UAT-01): after three wrong entries Quit ends the start
// and leaves the store as it was; the right one then gives the same identity.
func (r *tnRun) uatWrongPassphrase(n, fp string) bool {
	t := r.terms[n]
	t.Screen.Reset()
	if !r.expectCtl(r.clients[n], n+" stops and starts again", testnet.UATStopScript, 0, 60*time.Second) {
		return false
	}
	if !r.uatThreeWrong(n) {
		return false
	}
	if !r.expectCtl(r.clients[n], n+" ended with a failure and its identity store is unchanged",
		testnet.UATRefusedStartScript, 0, 2*time.Minute) {
		return false
	}
	return r.restartApp(n, "") && r.sameFingerprint(n, fp, "after the refused start and a restart")
}

// uatThreeWrong types three wrong entries into n's unlock dialog and quits
// from it.
func (r *tnRun) uatThreeWrong(n string) bool {
	t := r.terms[n]
	if !r.step(n+" is asked for the passphrase", t.WaitText(testnet.UnlockText, 3*time.Minute)) {
		return false
	}
	for i := 1; i <= 3; i++ {
		// Past the longest wait after the second miss.
		time.Sleep(2 * time.Second)
		if !r.step(fmt.Sprintf("%s enters a wrong passphrase, entry %d", n, i), t.Send(uatWrong+"\r")) ||
			!r.step(n+" says the passphrase is wrong", t.WaitText("Wrong passphrase. Nothing was changed.", time.Minute)) {
			return false
		}
	}
	time.Sleep(2 * time.Second)
	return r.step(n+" quits from the dialog", t.Type(testnet.KeyCtrlQ))
}

// sameFingerprint is a recorded step: n's identity panel shows fp.
func (r *tnRun) sameFingerprint(n, fp, when string) bool {
	got, ok := r.fingerprint(n)
	return ok && r.step(n+" keeps the same identity "+when, tnExpectEqual(got, fp))
}

// contactsDialog opens the Contacts menu item, waits for want in the dialog
// of the same title, and closes it.
func contactsDialog(t *testnet.Term, item, want string) error {
	if err := t.ContactsMenu(item); err != nil {
		return err
	}
	if err := t.WaitModal(item, want, 20*time.Second); err != nil {
		return err
	}
	return t.Type(testnet.KeyEsc)
}

// waitIncoming opens Contact Requests until it lists one incoming request.
// The dialog is read, not the status line, which may still show an earlier
// request.
func waitIncoming(t *testnet.Term, timeout time.Duration) error {
	deadline := time.Now().Add(timeout)
	for {
		err := contactsDialog(t, "Contact Requests", "Incoming: 1 ")
		if err == nil || time.Now().After(deadline) {
			return err
		}
		if e := t.Type(testnet.KeyEsc); e != nil {
			return e
		}
		time.Sleep(5 * time.Second)
	}
}

// sendAgain: n's one outgoing request is sent once more.
func sendAgain(t *testnet.Term) error {
	if err := t.ContactsMenu("Contact Requests"); err != nil {
		return err
	}
	if err := t.WaitModal("Contact Requests", "Outgoing, not accepted yet: 1", 20*time.Second); err != nil {
		return err
	}
	if err := t.Press("Contact Requests", "View 1"); err != nil {
		return err
	}
	return t.Press("Outgoing Request", "Send again")
}

// noConversation: New Conversation offers no contact.
func noConversation(t *testnet.Term) error {
	if err := t.Type(testnet.KeyCtrlN); err != nil {
		return err
	}
	if err := t.WaitModal("New Conversation", "No accepted contacts yet.", 20*time.Second); err != nil {
		return err
	}
	return t.Type(testnet.KeyEsc)
}

// listsBlocked opens Blocked Contacts, waits for want and closes it.
func listsBlocked(t *testnet.Term, want string) error {
	if err := t.BlockedContacts(); err != nil {
		return err
	}
	if err := t.WaitModal("Blocked Contacts", want, 20*time.Second); err != nil {
		return err
	}
	return t.Type(testnet.KeyEsc)
}

// uatDials installs a counter of a2's connection attempts to a1.
func (r *tnRun) uatDials() bool {
	s, err := testnet.CounterScript("uat-save", "a2", testnet.RuleDial(tnClientAddr["a1"]))
	if !r.step("counter of a2's connection attempts to a1", err) {
		return false
	}
	return r.expectCtl(r.net, "install a2's dial counter", s, 0, 30*time.Second)
}

// uatFirstContact (UAT-04, 05, 10, 03): saving a card dials nothing; with
// requests NONE nothing arrives; with CARD the request arrives and is
// pending; a declined one leaves nothing; then it is accepted and verified.
func (r *tnRun) uatFirstContact(fps map[string]string) bool {
	card, ok := r.shareCard("a1")
	return ok && r.uatRequests("NONE", "1") && r.uatCardAdded(card, fps) &&
		r.uatSavedOnly() && r.uatNothingWhileNone() && r.uatDecline(fps) && r.uatAccept(fps)
}

// uatCardAdded: a changed card is refused, then the unchanged one previewed.
func (r *tnRun) uatCardAdded(card string, fps map[string]string) bool {
	return r.uatDials() && r.uatTampered(card) && r.uatPreview(card, fps)
}

// uatPreview: a2 pastes a1's card and only saves it.
func (r *tnRun) uatPreview(card string, fps map[string]string) bool {
	t2 := r.terms["a2"]
	return r.step("a2 opens Add Contact", t2.ContactsMenu("Add Contact")) &&
		r.step("a2 pastes a1's card", t2.Prompt(uatAddPrompt, card)) &&
		r.step("a2's preview shows a1's full fingerprint",
			showsFingerprint(t2, "Contact Card", "Fingerprint:", fps["a1"])) &&
		r.step("a2 ticks the card's local addresses", t2.TickLocalAddresses()) &&
		r.step("a2 chooses Save only", t2.Press("Contact Card", "Save only"))
}

// uatSavedOnly: nothing was dialled; the contact waits; then the request goes.
func (r *tnRun) uatSavedOnly() bool {
	t2 := r.terms["a2"]
	time.Sleep(30 * time.Second)
	return r.countStep("uat-save", "a2 makes no connection to a1 after Save only", false) &&
		r.step("a2 lists the saved contact as not accepted", contactsDialog(t2, "Contact Requests",
			"Outgoing, not accepted yet: 1")) &&
		r.step("a2 cannot open a conversation with a pending contact", noConversation(t2)) &&
		r.step("a2 sends the request (requests NONE at a1)", sendAgain(t2))
}

func (r *tnRun) uatNothingWhileNone() bool {
	time.Sleep(60 * time.Second)
	return r.countStep("uat-save", "a2's request dials a1 (control of the dial counter)", true) &&
		r.step("a1 has no request while its requests are NONE",
			contactsDialog(r.terms["a1"], "Contact Requests", "No contact requests."))
}

// uatAccept: the third request is accepted and both sides verify.
func (r *tnRun) uatAccept(fps map[string]string) bool {
	return r.step("a2 sends the request a third time", sendAgain(r.terms["a2"])) &&
		r.step("a1 receives it again", waitIncoming(r.terms["a1"], 4*time.Minute)) &&
		r.acceptRequest("a2", "a1", fps) && r.verifyBoth("a2", "a1", fps)
}

// uatRequests sets a1's request setting in the Privacy panel.
func (r *tnRun) uatRequests(value, key string) bool {
	t := r.terms["a1"]
	ok := r.step("a1 opens the Privacy panel", t.OpenPrivacy()) &&
		r.step("a1 sets requests "+value, t.PanelSetting(testnet.PanelRequests, value, key))
	_ = t.Type(testnet.KeyEsc)
	return ok
}

func (r *tnRun) uatDecline(fps map[string]string) bool {
	t1, t2 := r.terms["a1"], r.terms["a2"]
	return r.uatRequests("CARD", "1") &&
		r.step("a2 sends the request again (requests CARD at a1)", sendAgain(t2)) &&
		r.step("a1 receives the request (control of requests NONE)", waitIncoming(t1, 4*time.Minute)) &&
		r.step("a2 still cannot open a conversation", noConversation(t2)) &&
		r.uatDeclineIt(fps)
}

func (r *tnRun) uatDeclineIt(fps map[string]string) bool {
	t1, t2 := r.terms["a1"], r.terms["a2"]
	return r.step("a1 opens Contact Requests", t1.ContactsMenu("Contact Requests")) &&
		r.step("a1 views the request", t1.Press("Contact Requests", "View 1")) &&
		r.step("a1's request shows a2's full fingerprint",
			showsFingerprint(t1, "Contact Request", "Fingerprint:", fps["a2"])) &&
		r.step("a1 declines", t1.Press("Contact Request", "Decline")) &&
		r.step("a1 reports the request closed", t1.WaitText("Declined. They can ask again.", 30*time.Second)) &&
		r.step("a1 stored no contact", contactsDialog(t1, "Manage Contacts", "No contacts yet.")) &&
		r.step("a2 is still pending after the decline", noConversation(t2))
}

// uatChat (UAT-12, 24, 28): after a restart of both ends the accepted,
// verified contact is kept, Unicode text arrives, and no message or
// passphrase is on disk.
func (r *tnRun) uatChat(fps map[string]string) bool {
	return r.restartApp("a1", "") && r.restartApp("a2", "") && r.uatKept(fps) && r.uatText() &&
		r.uatPaste() && r.uatDirectWire() && r.uatDelivery(fps) && r.uatNoTrace()
}

func (r *tnRun) uatKept(fps map[string]string) bool {
	t1, t2 := r.terms["a1"], r.terms["a2"]
	return r.sameFingerprint("a1", fps["a1"], "after a restart") && r.uatStillVerified("a1", fps["a2"]) &&
		r.step("a2 opens its chat with a1", openChat(t2, fps["a1"])) &&
		r.step("a2 is connected to a1", t2.WaitFor("the connection", 90*time.Second, tnConnected)) &&
		r.exchange("", uatMarker+" ", "a2", "a1", t1)
}

func (r *tnRun) uatText() bool { return r.uatUnicode() && r.uatWide() }

func (r *tnRun) uatUnicode() bool {
	text := uatMarker + " h\u00e9llo \u043c\u0438\u0440"
	return r.step("a2 sends non-ASCII text", tnSay(r.terms["a2"], text)) &&
		r.step("a1 shows the non-ASCII text", r.terms["a1"].WaitText(text, 30*time.Second))
}

func (r *tnRun) uatNoTrace() bool {
	script, err := testnet.UATNoTraceScript(uatMarker, tnPass)
	if !r.step("the disk search script", err) {
		return false
	}
	ok := true
	for _, n := range []string{"a1", "a2"} {
		ok = r.expectCtl(r.clients[n], n+" has no message text or passphrase on disk (control found)",
			script, 0, 3*time.Minute) && ok
	}
	return ok
}

func (r *tnRun) uatStillVerified(n, peer string) bool {
	t := r.terms[n]
	ok := r.step(n+" opens Manage Contacts", t.ContactsMenu("Manage Contacts")) &&
		r.step(n+" still lists its contact", t.WaitModal("Manage Contacts", shortOf(peer), 20*time.Second)) &&
		r.step(n+" views the contact", t.Press("Manage Contacts", "View 1")) &&
		r.step(n+" still shows it verified", t.WaitModal("Manage Contact", "Verified.", 20*time.Second))
	_ = t.Type(testnet.KeyEsc)
	return ok
}

// uatPort is a step: a connection from a2 to a1's listener is accepted
// (open) or refused (closed).
func (r *tnRun) uatPort(name string, open bool) bool {
	script := testnet.UATPortScript(tnClientAddr["a1"], 7853)
	if open {
		return r.expectCtl(r.clients["a2"], name, script, 0, 30*time.Second)
	}
	return r.expectCtlFails(r.clients["a2"], name, script, testnet.UATPortRefused, 30*time.Second)
}

// uatLockCounters starts a1's counters of what it starts itself.
func (r *tnRun) uatLockCounters(when string) bool {
	syn, err := testnet.CounterScript("uat-lock", "a1", testnet.RuleSYN)
	if !r.step("counters of a1's dials "+when, err) {
		return false
	}
	mdns, err := testnet.CounterScript("uat-lockm", "a1", testnet.RuleMDNS)
	if !r.step("counter of a1's mDNS "+when, err) {
		return false
	}
	return r.expectCtl(r.net, "install a1's counters "+when, syn+mdns, 0, 30*time.Second)
}

// uatLock (UAT-23, 02): a locked client sends nothing and listens on
// nothing; a wrong passphrase keeps it locked; unlock resumes the
// remembered Find Nearby switch and the identity, without the messages.
func (r *tnRun) uatLock(fps map[string]string) bool {
	return r.uatCovered(fps) && r.uatBeforeLock() && r.uatPressLock() && r.uatSilent() && r.uatLockedDisk() && r.uatUnlock(fps)
}

// uatBeforeLock: the controls of what must stop at the lock.
func (r *tnRun) uatBeforeLock() bool {
	if !r.lanOn("a1") || !r.uatLockCounters("before the lock") {
		return false
	}
	time.Sleep(25 * time.Second)
	return r.countStep("uat-lockm", "a1 announces with Find Nearby on (control)", true) &&
		r.uatPort("a2 can connect to a1's listener before the lock (control)", true) &&
		r.step("a1 shows a message before the lock", r.terms["a1"].WaitText(uatMarker, 10*time.Second))
}

func (r *tnRun) uatPressLock() bool {
	t1 := r.terms["a1"]
	if !r.step("a1 covers the screen and presses C, C", fullLock(t1)) ||
		!r.step("a1 shows it is locked", t1.WaitText("unlock with the passphrase", 60*time.Second)) {
		return false
	}
	time.Sleep(3 * time.Second)
	return r.uatLockCounters("while locked")
}

func (r *tnRun) uatSilent() bool {
	r.check("a2 cannot connect to the locked a1", r.uatRefused())
	time.Sleep(40 * time.Second)
	return r.countStep("uat-lock", "the locked a1 starts no connection", false) &&
		r.countStep("uat-lockm", "the locked a1 sends no mDNS", false) &&
		r.step("the locked screen shows no message", tnExpectLacks(r.terms["a1"].Screen.Text(), uatMarker))
}

// uatRefused is the port check as an error, for a check that does not end
// the run.
func (r *tnRun) uatRefused() error {
	rc, out, err := r.clients["a2"].Ctl(testnet.UATPortScript(tnClientAddr["a1"], 7853), 30*time.Second)
	if err != nil {
		return err
	}
	return testnet.RefusedCtl(rc, out, testnet.UATPortRefused)
}

const uatUnlockPrompt = "Unlock: enter the passphrase"

// fullLock covers the screen (Ctrl+L), then does the full lock (C, C on the
// cover, then a pause).  The locked screen takes no input for a second.
func fullLock(t *testnet.Term) error {
	if err := t.Type(testnet.KeyCtrlL); err != nil {
		return err
	}
	// Any other key shows the hint: the cover is there.
	time.Sleep(time.Second)
	if err := t.Type("x"); err != nil {
		return err
	}
	if err := t.WaitText("C C: erase", 20*time.Second); err != nil {
		return err
	}
	for range 2 {
		if err := t.Type("c"); err != nil {
			return err
		}
	}
	if err := t.WaitText("unlock with the passphrase", 60*time.Second); err != nil {
		return err
	}
	time.Sleep(2 * time.Second)
	return nil
}

// askUnlock opens the unlock prompt when it is not on screen.
func askUnlock(t *testnet.Term) error {
	if !strings.Contains(t.Screen.Text(), uatUnlockPrompt) {
		if err := t.Type(testnet.KeyEnter); err != nil {
			return err
		}
	}
	return t.WaitText(uatUnlockPrompt, 20*time.Second)
}

func (r *tnRun) uatUnlock(fps map[string]string) bool {
	if !r.uatPassphrases() || !r.sameFingerprint("a1", fps["a1"], "after unlocking") ||
		!r.step("the unlocked a1 shows no earlier message",
			tnExpectLacks(r.terms["a1"].Screen.Text(), uatMarker)) ||
		!r.uatLockCounters("after the unlock") {
		return false
	}
	time.Sleep(25 * time.Second)
	return r.countStep("uat-lockm", "a1 announces again after the unlock (remembered switch)", true) &&
		r.uatPort("a2 can connect to a1 again after the unlock", true)
}

// uatMainScreen: the identity panel is back. The status "Unlocked" may be
// cut off behind a longer notice.
func uatMainScreen(s string) bool {
	_, err := testnet.ReadFingerprint(s)
	return err == nil
}

// uatPassphrases: a wrong one keeps a1 locked, the right one unlocks it.
func (r *tnRun) uatPassphrases() bool {
	t1 := r.terms["a1"]
	return r.step("a1 asks for the passphrase", askUnlock(t1)) &&
		r.step("a1 gets a wrong passphrase", t1.Send(uatWrong+"\r")) &&
		r.step("a1 stays locked", t1.WaitText("still locked", 30*time.Second)) &&
		r.step("a1 asks again", askUnlock(t1)) &&
		r.step("a1 gets the right passphrase", t1.Send(tnPass+"\r")) &&
		r.step("a1 is unlocked", t1.WaitFor("the main screen after the unlock", 2*time.Minute, uatMainScreen))
}

// uatBlock (UAT-11): a blocked contact gets no session.
func (r *tnRun) uatBlock(fps map[string]string) bool {
	return r.connectAndChat("a2", "a1", fps["a1"]) && r.uatDoBlock(fps) &&
		r.restartApp("a1", "") && r.restartApp("a2", "") && r.uatBlockedDial(fps)
}

func (r *tnRun) uatDoBlock(fps map[string]string) bool {
	t1 := r.terms["a1"]
	return r.step("a1 opens Manage Contacts", t1.ContactsMenu("Manage Contacts")) &&
		r.step("a1 views a2", t1.Press("Manage Contacts", "View 1")) &&
		r.step("a1 chooses Block", t1.Press("Manage Contact", "Block")) &&
		r.step("a1 confirms the block", t1.Press("Block Contact", "Block now")) &&
		r.step("a1 lists a2 as blocked", listsBlocked(t1, shortOf(fps["a2"])))
}

func (r *tnRun) uatBlockedDial(fps map[string]string) bool {
	t2 := r.terms["a2"]
	if !r.step("a2 dials a1 after the block", openChat(t2, fps["a1"])) ||
		!r.step("a2's dial fails", t2.WaitFor("the refused dial", 2*time.Minute, tnDialRefused)) {
		return false
	}
	r.check("a2 has no session with a1", tnExpectLacks(testnet.LastLines(t2.Screen.Text(), 3), "Connected #"))
	return r.step("a1 still lists a2 as blocked after a restart",
		listsBlocked(r.terms["a1"], shortOf(fps["a2"])))
}

// The relay-only counters of a1: connection attempts to a2, mDNS, DNS, and
// the TCP packets to the relay (the positive control of relay-only).
var uatRelayChains = []string{"uat-direct", "uat-mcast", "uat-dns", "uat-relay", "uat-dht"}

func (r *tnRun) uatRelayCounters(when string) bool {
	rules := []string{testnet.RuleDial(tnClientAddr["a2"]), testnet.RuleMDNS, testnet.RuleDNS,
		testnet.RuleTCPTo(tnClientAddr["r1"]), testnet.RuleDial(tnClientAddr["r1"]) + " tcp dport 7854"}
	all := ""
	for i, chain := range uatRelayChains {
		s, err := testnet.CounterScript(chain, "a1", rules[i])
		if !r.step("counter "+chain+" "+when, err) {
			return false
		}
		all += s
	}
	return r.expectCtl(r.net, "install a1's counters "+when, all, 0, 30*time.Second)
}

// uatNameClients gives a1 and a2 display names of this run.
func (r *tnRun) uatNameClients() {
	for _, n := range []string{"a1", "a2"} {
		r.names[n] = "uatname" + n + r.nonce
	}
}

// tnUATRelay (UAT-16): on one LAN, where a direct path exists, a1 first
// connects directly with Find Nearby and Internet discovery on (the controls
// of every counter); with relay-only on, and after a restart, it reaches a2
// only through the relay and sends none of the others.
func tnUATRelay(r *tnRun) {
	defer r.dumpScreens()
	r.uatNameClients()
	entry, ok := r.relayEntry()
	if !ok || !r.publishEntry(tnClientAddr["r1"]+":7854#"+strings.Repeat("ab", 32)) {
		return
	}
	if !r.startWithRelay(entry, "a1", "a2") {
		return
	}
	fps, ok := r.fingerprints("a1", "a2")
	if !ok || !r.pairThroughCut("a1", "a2", fps) || !r.uatNamesKnown(fps) {
		return
	}
	_ = r.uatDirect(fps) && r.uatRelayOnly(fps)
}

func (r *tnRun) uatDirect(fps map[string]string) bool {
	if !r.lanOn("a1") || !r.step("a1 turns Internet discovery on", r.dhtSwitch("a1", true)) ||
		!r.uatRelayCounters("before relay-only") {
		return false
	}
	if !r.uatFirstDials(fps) {
		return false
	}
	time.Sleep(25 * time.Second)
	ok := r.countStep("uat-direct", "a1 dials a2 directly (control)", true)
	ok = r.countStep("uat-mcast", "a1 sends mDNS (control)", true) && ok
	ok = r.uatAsks() && ok
	return r.expectCtl(r.clients["a2"], "a2 can connect to a1's listener (control)",
		testnet.UATPortScript(tnClientAddr["a1"], 7853), 0, 30*time.Second) && ok
}

// uatFirstDials: a2 restarts last and so has no chat to bring back; a1 is the
// one that dials.
func (r *tnRun) uatFirstDials(fps map[string]string) bool {
	return r.restartApp("a1", "") && r.restartApp("a2", "") && r.chatWith("a1", "a2", fps["a2"])
}

// uatAsks: the controls of the two discovery counters.
func (r *tnRun) uatAsks() bool {
	ok := r.countStep("uat-dns", "a1 asks the DNS server (control)", true)
	return r.countStep("uat-dht", "a1 dials the DHT node of the DNS record (control)", true) && ok
}

func (r *tnRun) uatRelayOnly(fps map[string]string) bool {
	if !r.uatRelayOn() {
		return false
	}
	before, ok := r.capturedSoFar()
	mark := "ro" + r.nonce + " "
	if !ok || !r.uatNoExposureAsked() || !r.uatViaRelay(fps, mark) {
		return false
	}
	// The window ends after the exchange; the counters are read in any case.
	after, ok := r.capturedSoFar()
	silent := r.uatRelaySilent()
	return ok && r.uatNoPlaintext(before, after, mark) && silent
}

func (r *tnRun) uatRelayOn() bool {
	t := r.terms["a1"]
	if !r.step("a1 opens the Privacy panel", t.OpenPrivacy()) ||
		!r.step("a1 turns relay-only on", t.PanelSetting("[2] Relay-only: ", "ON", "2")) {
		return false
	}
	_ = t.Type(testnet.KeyEsc)
	time.Sleep(5 * time.Second)
	// The counters start before the restart: the whole launch is counted.
	return r.uatRelayCounters("with relay-only on") && r.restartApp("a1", "")
}

func tnRelayed(screen string) bool {
	for _, mark := range []string{"via relay", uiHelped, uiTwoHelpers, uiAnsweredHelped} {
		if strings.Contains(screen, mark) {
			return true
		}
	}
	return false
}

func (r *tnRun) uatViaRelay(fps map[string]string, mark string) bool {
	t := r.terms["a1"]
	return r.step("a1 opens its chat with a2", openChat(t, fps["a2"])) &&
		r.step("a1 is connected through the relay", t.WaitFor("the relay", 3*time.Minute, tnRelayed)) &&
		r.exchange("relay-only: ", mark, "a1", "a2", r.terms["a2"])
}

// uatRelaySilent reports every counter, also after one has failed.
func (r *tnRun) uatRelaySilent() bool {
	time.Sleep(40 * time.Second)
	ok := r.countStep("uat-relay", "a1 talks to the relay (control)", true)
	ok = r.countStep("uat-direct", "relay-only a1 dials no contact directly", false) && ok
	ok = r.countStep("uat-mcast", "relay-only a1 sends no mDNS", false) && ok
	ok = r.countStep("uat-dns", "relay-only a1 asks no name", false) && ok
	ok = r.countStep("uat-dht", "relay-only a1 dials no DHT node, also when asked for Internet discovery", false) && ok
	return r.expectCtlFails(r.clients["a2"], "relay-only a1 has no listener",
		testnet.UATPortScript(tnClientAddr["a1"], 7853), testnet.UATPortRefused, 30*time.Second) && ok
}
