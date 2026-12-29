// SPDX-License-Identifier: Apache-2.0
package main

// Pairing and chats as a user does them (A7): contact cards, the request
// screens, verification, New Conversation. Every dialog is driven by its
// buttons (testnet.Term.Press).

import (
	"fmt"
	"strings"
	"time"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/testnet"
)

// pairUp makes x and y accepted, verified contacts of each other:
//
//  1. y allows requests from card holders and shares its contact card;
//  2. x adds the card (Add Contact), reads the preview and sends the
//     request; y accepts it in Contact Requests, and x is told;
//  3. both open Verify; the harness compares the safety numbers and the
//     full fingerprints (the separate channel), and both mark verified.
func (r *tnRun) pairUp(x, y string, fps map[string]string) bool {
	card, ok := r.shareCard(y)
	return ok && r.sendRequest(x, y, card, fps) && r.acceptRequest(x, y, fps) && r.verifyBoth(x, y, fps)
}

// shareCard: n allows requests from card holders (the Privacy panel's
// setting 1, pressed only when it is not set), opens Share My Card (F3) and
// joins the pages of the link.
func (r *tnRun) shareCard(n string) (string, bool) {
	t := r.terms[n]
	if !r.step(n+" opens the Privacy panel", t.OpenPrivacy()) {
		return "", false
	}
	if !r.step(n+" allows requests from card holders", t.PanelSetting(testnet.PanelRequests, "CARD", "1")) {
		return "", false
	}
	_ = t.Type(testnet.KeyEsc)
	if !r.step(n+" opens Share My Card", t.ShareMyCard()) {
		return "", false
	}
	card, err := t.ReadShare()
	if !r.step(n+" shows its whole contact card link in pages", err) {
		return "", false
	}
	_ = t.Type(testnet.KeyEsc)
	return card, true
}

// sendRequest: x adds y's card, sees y's fingerprint in the preview and
// sends the request; y sees it.
func (r *tnRun) sendRequest(x, y, card string, fps map[string]string) bool {
	tf, tt := r.terms[x], r.terms[y]
	if !r.step(x+" opens Add Contact", tf.ContactsMenu("Add Contact")) {
		return false
	}
	if !r.step(x+" pastes "+y+"'s contact card", tf.Prompt(uatAddPrompt, card)) {
		return false
	}
	err := showsFingerprint(tf, "Contact Card", "Fingerprint:", fps[y])
	if !r.step(x+"'s preview shows "+y+"'s full fingerprint", err) {
		return false
	}
	if !r.step(x+" ticks the card's local addresses", tf.TickLocalAddresses()) {
		return false
	}
	if !r.step(x+" sends "+y+" its request", tf.Press("Contact Card", "Send Request")) {
		return false
	}
	if !r.step(x+" reports the request sent", tf.WaitText("Request sent #", 240*time.Second)) {
		return false
	}
	return r.step(y+" sees the request", tt.WaitText("New request: ", 240*time.Second))
}

// showsRequest: the request details show the fingerprint fp and, for the
// display name name, what showsClaim expects.
func showsRequest(t *testnet.Term, fp, name string) error {
	if err := showsFingerprint(t, "Contact Request", "Fingerprint:", fp); err != nil {
		return err
	}
	return showsClaim(t, name)
}

// showsClaim waits for the request details to say what L22-22 says: a card
// request carries the requester's name, quoted and marked as a claim (any
// quoted name where the run set none); any other request carries none.
func showsClaim(t *testnet.Term, name string) error {
	claim := `Claims to be: "` + name
	if name != "" {
		claim += `" (not checked)`
	}
	return t.WaitFor("the claimed name in the request details", 15*time.Second, func(s string) bool {
		body, ok := testnet.ModalBody(s, "Contact Request")
		text := strings.Join(body, "\n")
		if !ok || strings.Contains(text, "With your contact card: no") {
			return ok && strings.Contains(text, "No name sent.")
		}
		return strings.Contains(text, claim)
	})
}

// storedName is what the app calls x after Accept: the name this run gave
// x, else the one the open request claims (the app made it up at random).
func (r *tnRun) storedName(x string, t *testnet.Term) string {
	if r.names[x] != "" {
		return r.names[x]
	}
	return claimedName(t.Screen.Text())
}

// claimedName is the name in the request details, "" when they show none.
func claimedName(screen string) string {
	body, _ := testnet.ModalBody(screen, "Contact Request")
	_, rest, found := strings.Cut(strings.Join(body, "\n"), `Claims to be: "`)
	name, _, closed := strings.Cut(rest, `" (not checked)`)
	if !found || !closed {
		return ""
	}
	return name
}

// showsFingerprint waits for the dialog to show the fingerprint want under
// header.
func showsFingerprint(t *testnet.Term, title, header, want string) error {
	got := ""
	err := t.WaitFor("a full fingerprint in the "+title+" dialog", 30*time.Second, func(s string) bool {
		fp, e := testnet.ModalFingerprint(s, title, header)
		got = fp
		return e == nil
	})
	if err != nil {
		return err
	}
	return tnExpectEqual(got, want)
}

// acceptRequest: y opens Contact Requests, views x's request, compares the
// fingerprint and accepts; x is told.
func (r *tnRun) acceptRequest(x, y string, fps map[string]string) bool {
	tf, tt := r.terms[x], r.terms[y]
	if !r.step(y+" opens Contact Requests", tt.ContactsMenu("Contact Requests")) {
		return false
	}
	if !r.step(y+" lists one incoming request", tt.WaitModal("Contact Requests", "Incoming: 1 ", 15*time.Second)) {
		return false
	}
	if !r.step(y+" views the request", tt.Press("Contact Requests", "View 1")) {
		return false
	}
	err := showsRequest(tt, fps[x], r.names[x])
	if !r.step(y+"'s request details show "+x+"'s full fingerprint and what it claims to be", err) {
		return false
	}
	name := r.storedName(x, tt)
	if !r.step(y+" accepts "+x+"'s request", tt.Press("Contact Request", "Accept")) {
		return false
	}
	// Their app may confirm before the screen is read: the status then says
	// so already, which also shows the acceptance.
	short := shortOf(fps[x])
	if !r.step(y+" reports waiting for "+x+"'s app", tt.WaitFor("the acceptance status", 30*time.Second,
		acceptedStatus(short, name))) {
		return false
	}
	return r.step(x+" is told its request was accepted",
		tf.WaitText("Your request was accepted: you are now contacts", 90*time.Second)) &&
		r.step(y+" is told that "+x+"'s app confirmed, not verified: compare the fingerprints",
			tt.WaitFor("the confirmation note or status", 90*time.Second, toldConfirmed(short, name)))
}

// tnWaiting is what the message box of the accepted chat says.
const tnWaiting = "Waiting for their app to confirm"

// tnSaysWaiting is the status line after Accept; short names the requester.
func tnSaysWaiting(short string) string { return "Waiting for " + short + " to confirm" }

// toldConfirmed: the accepting side shows the confirmation note (in the
// requester's chat) or, with another chat selected, the status naming them:
// by the stored name, or by short where none is stored.
func toldConfirmed(short, name string) func(string) bool {
	return func(screen string) bool {
		return confirmedNote(screen) || statusConfirms(screen, short) ||
			(name != "" && statusConfirms(screen, name))
	}
}

func statusConfirms(screen, who string) bool {
	return strings.Contains(screen, "Confirmed, not verified: "+who)
}

// acceptedStatus: waiting for the requester, or their app already confirmed.
func acceptedStatus(short, name string) func(string) bool {
	return func(screen string) bool {
		return strings.Contains(screen, tnSaysWaiting(short)) || toldConfirmed(short, name)(screen)
	}
}

// confirmedNote: the note of the accepting side is on screen in full, over
// however many lines of the chat it wraps.
func confirmedNote(screen string) bool {
	const note = "[Confirmed by their app: you are now contacts (UNVERIFIED until you compare fingerprints)]"
	var chat strings.Builder
	for _, line := range strings.Split(screen, "\n") {
		if cols := strings.Split(line, "\u2502"); len(cols) > 2 {
			chat.WriteString(strings.Join(strings.Fields(cols[2]), ""))
		}
	}
	return strings.Contains(chat.String(), strings.ReplaceAll(note, " ", ""))
}

// pairThroughCut pairs x (asks) and y (accepts) with the link cut right
// after the request arrived, so the acceptance notice is lost (L22-21): y
// shows that it waits and cannot send; after both restarted and x chose
// Send again, both can write.
func (r *tnRun) pairThroughCut(x, y string, fps map[string]string) bool {
	card, ok := r.shareCard(y)
	return ok && r.sendRequest(x, y, card, fps) && r.acceptIntoCut(x, y, fps) &&
		r.repairBySendAgain(x, y, fps) && r.verifyBoth(x, y, fps)
}

func (r *tnRun) acceptIntoCut(x, y string, fps map[string]string) bool {
	tt := r.terms[y]
	return r.uatCutLink(x, y) &&
		r.step(y+" opens Contact Requests", tt.ContactsMenu("Contact Requests")) &&
		r.step(y+" views the request", tt.Press("Contact Requests", "View 1")) &&
		r.step(y+" accepts "+x+"'s request", tt.Press("Contact Request", "Accept")) &&
		r.step(y+" reports waiting for "+x+"'s app",
			tt.WaitText(tnSaysWaiting(shortOf(fps[x])), 30*time.Second)) &&
		r.step(y+" types and presses Enter: nothing is taken or sent", tnHeld(tt, "too early"))
}

// tnHeld types text and Enter into a message box that is held: the reason
// stays on its frame and the text is nowhere on the screen.
func tnHeld(t *testnet.Term, text string) error {
	if err := focusComposer(t); err != nil {
		return err
	}
	if err := t.Send(text + "\r"); err != nil {
		return err
	}
	t.Settle(2*time.Second, 20*time.Second)
	screen := t.Screen.Text()
	if !strings.Contains(screen, "\u2500 "+tnWaiting) {
		return fmt.Errorf("the message box does not say %q", tnWaiting)
	}
	return tnExpectLacks(screen, text)
}

func (r *tnRun) repairBySendAgain(x, y string, fps map[string]string) bool {
	tf, tt := r.terms[x], r.terms[y]
	return r.restartApp(x, "") && r.restartApp(y, "") && r.uatUncutLink() &&
		r.step(x+" chooses Send again", sendAgain(tf)) &&
		r.step(x+" is told its request was accepted",
			tf.WaitText("Your request was accepted: you are now contacts", 4*time.Minute)) &&
		r.step(y+" opens its chat with "+x, openChat(tt, fps[x])) &&
		r.exchange("after the repair: ", "cut ", y, x, tf)
}

// verifyBoth: both open Verify for the other; the shown fingerprints are
// the other's full one and the safety numbers are equal; then both mark
// verified.
func (r *tnRun) verifyBoth(x, y string, fps map[string]string) bool {
	nx, ok := r.openVerify(x, y, fps[y])
	if !ok {
		return false
	}
	ny, ok := r.openVerify(y, x, fps[x])
	if !ok {
		return false
	}
	if !r.step(x+" and "+y+" show the same safety number", tnExpectEqual(nx, ny)) {
		return false
	}
	return r.markVerified(x, y, fps[y]) && r.markVerified(y, x, fps[x])
}

// openVerify opens Verify Contact of x's only contact, y, and returns the
// safety number it shows.
func (r *tnRun) openVerify(x, y, fp string) (string, bool) {
	t := r.terms[x]
	if !r.step(x+" opens Manage Contacts", t.ContactsMenu("Manage Contacts")) {
		return "", false
	}
	if !r.step(x+" lists "+y, t.WaitModal("Manage Contacts", shortOf(fp), 15*time.Second)) {
		return "", false
	}
	if !r.step(x+" views "+y, t.Press("Manage Contacts", "View 1")) {
		return "", false
	}
	if !r.step(x+" opens Verify for "+y, t.Press("Manage Contact", "Verify")) {
		return "", false
	}
	err := showsFingerprint(t, "Verify Contact", "Their fingerprint:", fp)
	if !r.step(x+"'s Verify dialog shows "+y+"'s full fingerprint", err) {
		return "", false
	}
	number, err := testnet.SafetyNumber(t.Screen.Text())
	return number, r.step(x+" shows a safety number", err)
}

func (r *tnRun) markVerified(x, y, fp string) bool {
	t := r.terms[x]
	if !r.step(x+" presses Mark Verified", t.Press("Verify Contact", "Mark Verified")) {
		return false
	}
	if !r.step(x+" reports "+y+" verified", t.WaitText("Contact verified: "+shortOf(fp), 30*time.Second)) {
		return false
	}
	_ = t.Type(testnet.KeyEsc)
	return true
}

// shortOf is the first eight hex digits of a full fingerprint.
func shortOf(fp string) string { return strings.ReplaceAll(fp, ":", "")[:8] }

// openChat opens New Conversation and the chat with the one accepted
// contact, whose fingerprint is fp.
func openChat(t *testnet.Term, fp string) error {
	if err := t.Type(testnet.KeyCtrlN); err != nil {
		return err
	}
	if err := t.WaitModal("New Conversation", shortOf(fp), 15*time.Second); err != nil {
		return err
	}
	n, ok := testnet.ConversationNumber(t.Screen.Text(), shortOf(fp))
	if !ok {
		return fmt.Errorf("no numbered row with %s in New Conversation", shortOf(fp))
	}
	return t.Press("New Conversation", "Chat "+n)
}

// connectAndChat: from restarts (no session is left), opens its chat with
// its accepted contact to, which dials the stored contact, then text goes
// both ways.
func (r *tnRun) connectAndChat(from, to, fp string) bool {
	if !r.restartApp(from, "") {
		return false
	}
	return r.chatWith(from, to, fp)
}

func (r *tnRun) chatWith(from, to, fp string) bool {
	tf, tt := r.terms[from], r.terms[to]
	if !r.step(from+" opens its chat with "+to, openChat(tf, fp)) {
		return false
	}
	if !r.step(from+" is connected to "+to, tf.WaitFor("the connection", 90*time.Second, tnConnected)) {
		return false
	}
	return r.exchange("", "", from, to, tt)
}

// exchange sends text both ways; prefix names the steps and mark tells the
// texts of one session from those of another.
func (r *tnRun) exchange(prefix, mark, from, to string, tt *testnet.Term) bool {
	tf := r.terms[from]
	if !r.step(prefix+from+" sends text", tnSay(tf, mark+"hello from "+from)) {
		return false
	}
	if !r.step(prefix+to+" receives "+from+"'s text", tt.WaitText(mark+"hello from "+from, 30*time.Second)) {
		return false
	}
	if !r.step(prefix+to+" replies", tnSay(tt, mark+"reply from "+to)) {
		return false
	}
	return r.step(prefix+from+" receives "+to+"'s reply", tf.WaitText(mark+"reply from "+to, 30*time.Second))
}

// waitLog waits for a line of n's event log after the last mark.
func (r *tnRun) waitLog(n, name, pattern string) bool {
	return r.expectCtl(r.clients[n], name, testnet.WaitLogScript(pattern, 240), 0, 6*time.Minute)
}

// tooSmallThenPublished is the N2 check: with DHT nodes in one network only
// (s1's), u1's card record is held back and the client says so. s2 and u2
// joining as ordinary clients changes nothing: s1 passes no one on who is
// not a bootstrap node or findable (D22-06). Once both are findable there
// are three networks and the held record is published.
func (r *tnRun) tooSmallThenPublished() bool {
	return r.heldAlone() && r.heldAmongOrdinary() && r.noRecordRequests() &&
		r.makeFindable("s2", "u2") && r.publishedNow() && r.recordWentByStem()
}

// heldAlone: u1, with only s1, holds its card record back.
func (r *tnRun) heldAlone() bool {
	if !r.joinDHT("u1") {
		return false
	}
	if _, ok := r.shareCard("u1"); !ok {
		return false
	}
	if !r.restartApp("u1", testnet.LogMarkScript) {
		return false
	}
	if !r.waitLog("u1", "u1, with DHT nodes in one network only, holds its card record back",
		`presence\.card\.not_stored reason="not published: need 3 other networks"`) {
		return false
	}
	return r.step("u1's Privacy panel shows not published: need 3 other networks", privacyShows(r.terms["u1"], true))
}

// heldAmongOrdinary: two more ordinary clients join; after two maintenance
// rounds and more, u1 still holds its record and says why.
func (r *tnRun) heldAmongOrdinary() bool {
	if !r.expectCtl(r.clients["u1"], "u1 marks its event log", testnet.LogMarkScript, 0, 30*time.Second) {
		return false
	}
	if !r.joinDHT("s2", "u2") {
		return false
	}
	if !r.expectCtl(r.clients["u1"], "u1 publishes nothing while s2 and u2 are not findable",
		testnet.NoLogScript(`presence\.card\.announce`, 150), 0, 5*time.Minute) {
		return false
	}
	return r.step("u1's Privacy panel still shows not published: need 3 other networks",
		privacyShows(r.terms["u1"], true))
}

// makeFindable switches each client findable and waits until it is listed.
func (r *tnRun) makeFindable(names ...string) bool {
	for _, n := range names {
		if !r.step(n+" switches Findable on after its warning", r.terms[n].SwitchFindableOn()) {
			return false
		}
		if !r.step(n+" is listed by a node (Privacy panel)", r.terms[n].WaitListed(6*time.Minute)) {
			return false
		}
	}
	return true
}

// publishedNow: with three findable or bootstrap nodes u1 publishes.
func (r *tnRun) publishedNow() bool {
	if !r.waitLog("u1", "u1 publishes its card record once it knows three networks", `presence\.card\.announce`) {
		return false
	}
	return r.step("u1's Privacy panel no longer shows it", privacyShows(r.terms["u1"], false))
}

const tnNeedNetworks = "Now: not published: need 3 other networks"

// privacyShows opens the Privacy panel and checks whether it says the
// network is too small; the panel is closed afterwards.
func privacyShows(t *testnet.Term, want bool) error {
	if err := t.OpenPrivacy(); err != nil {
		return err
	}
	t.Settle(500*time.Millisecond, 10*time.Second)
	got := strings.Contains(t.Screen.Text(), tnNeedNetworks)
	if err := t.Type(testnet.KeyEsc); err != nil {
		return err
	}
	if got != want {
		return fmt.Errorf("%q on screen: %t, expected %t", tnNeedNetworks, got, want)
	}
	return nil
}

// shareRelays: each of the two saves its relays setting again while their
// session is open, which tells the other where it waits (a card names no
// relay, and accepting a card request sends none); each must receive the
// other's notice.
func (r *tnRun) shareRelays(x, y string) bool {
	for _, p := range [][2]string{{x, y}, {y, x}} {
		from, to := p[0], p[1]
		if !r.expectCtl(r.clients[to], to+" marks its event log", testnet.LogMarkScript, 0, 30*time.Second) {
			return false
		}
		if !r.step(from+" saves its relays setting again", r.terms[from].SaveRelays()) {
			return false
		}
		if !r.waitLog(to, to+" receives "+from+"'s relay notice", `relay\.notice\.received`) {
			return false
		}
	}
	return true
}

// publishWithNodes writes the bootstrap record and starts further DHT nodes.
func (r *tnRun) publishWithNodes(entry string, nodes ...string) bool {
	return r.publishEntry(entry) && r.joinDHT(nodes...)
}

// publishJourney: n makes its card, turns the DHT on and publishes the card
// record through nodes in three networks.
func (r *tnRun) publishJourney(n string) bool {
	if _, ok := r.shareCard(n); !ok {
		return false
	}
	if !r.expectCtl(r.clients[n], n+" marks its event log", testnet.LogMarkScript, 0, 30*time.Second) {
		return false
	}
	if !r.step(n+" turns the DHT on in the Privacy panel", r.dhtSwitch(n, true)) {
		return false
	}
	return r.waitLog(n, n+"'s card record is published through nodes in three networks", `presence\.card\.announce`)
}

// fastRelayChat: the two learn where the other waits, then from reaches to
// through the relay.
func (r *tnRun) fastRelayChat(from, to, fp string) bool {
	return r.shareRelays(from, to) && r.relayChat(from, to, fp, "fast")
}
