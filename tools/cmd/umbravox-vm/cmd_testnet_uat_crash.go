// SPDX-License-Identifier: Apache-2.0
package main

// ./uv vm testnet uat-crash (UAT-08): a client is killed (SIGKILL, no clean
// exit) at two stages of an acceptance that the harness controls:
//  1. the requester, after its request arrived and before any answer;
//  2. the accepter after Accept and the requester before it has read the
//     answer (the network VM drops the frames until both are killed).
// After each the store opens, no pending contact opens a chat, and normal use
// ends in one accepted, verified contact on each side. A kill is not a loss
// of power: the guest's page cache survives it.

import (
	"fmt"
	"regexp"
	"strings"
	"time"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/testnet"
)

const uatAccepted = "Accepted contact."

func init() {
	tnScenarios["uat-crash"] = tnScenario{
		topo: testnet.Topology{
			LANs:    []testnet.LAN{{Name: "a", Index: 1}},
			Clients: []testnet.Client{{Name: "a1", LAN: "a", Host: 10}, {Name: "a2", LAN: "a", Host: 11}},
		},
		clients:  tnAppClient,
		run:      tnUATCrash,
		deadline: 40 * time.Minute,
	}
}

func tnUATCrash(r *tnRun) {
	defer r.dumpScreens()
	if !r.launchAll("a1", "a2") {
		return
	}
	fps, ok := r.fingerprints("a1", "a2")
	if !ok {
		return
	}
	_ = r.crashRequester(fps) && r.crashAccept(fps) && r.crashRecover(fps)
}

// waitDialog opens the Contacts menu item until its dialog holds want.
func waitDialog(t *testnet.Term, item, want string, timeout time.Duration) error {
	deadline := time.Now().Add(timeout)
	for {
		err := contactsDialog(t, item, want)
		if err == nil || time.Now().After(deadline) {
			return err
		}
		if e := t.Type(testnet.KeyEsc); e != nil {
			return e
		}
		time.Sleep(5 * time.Second)
	}
}

var uatContactRow = regexp.MustCompile(`^[0-9]+\. `)

// oneContact fails unless the list of body holds exactly one contact, short.
func oneContact(body []string, short string) error {
	var rows []string
	for _, l := range body {
		if uatContactRow.MatchString(l) {
			rows = append(rows, l)
		}
	}
	if len(rows) != 1 || !strings.Contains(rows[0], short) {
		return fmt.Errorf("expected one contact %s, the list has %q", short, rows)
	}
	return nil
}

func listsOneContact(t *testnet.Term, fp string) error {
	if err := t.ContactsMenu("Manage Contacts"); err != nil {
		return err
	}
	if err := t.WaitModal("Manage Contacts", shortOf(fp), 20*time.Second); err != nil {
		return err
	}
	body, ok := testnet.ModalBody(t.Screen.Text(), "Manage Contacts")
	if !ok {
		return fmt.Errorf("the contact list is not on screen")
	}
	if err := oneContact(body, shortOf(fp)); err != nil {
		return err
	}
	return t.Type(testnet.KeyEsc)
}

// reopens: after the kill n's store opens with the right passphrase and
// holds the same identity.
func (r *tnRun) reopens(n string, fps map[string]string, stage string) bool {
	return r.restartApp(n, "") && r.sameFingerprint(n, fps[n], "after "+stage)
}

// stillPending: a2 has the saved, unaccepted contact and no chat with it.
func (r *tnRun) stillPending(stage string) bool {
	t := r.terms["a2"]
	return r.step("a2 lists a1 as not accepted after "+stage,
		contactsDialog(t, "Contact Requests", "Outgoing, not accepted yet: 1")) &&
		r.step("a2 cannot open a conversation after "+stage, noConversation(t))
}

func (r *tnRun) crashRequester(fps map[string]string) bool {
	card, ok := r.shareCard("a1")
	if !ok || !r.sendRequest("a2", "a1", card, fps) ||
		!r.step("a1 lists the request before the kill (control)", waitIncoming(r.terms["a1"], time.Minute)) ||
		!r.uatKill("a2") {
		return false
	}
	t1 := r.terms["a1"]
	const stage = "the requester was killed"
	return r.step("a1's request is gone after "+stage,
		waitDialog(t1, "Contact Requests", "No contact requests.", 3*time.Minute)) &&
		r.step("a1 stored no contact after "+stage, contactsDialog(t1, "Manage Contacts", "No contacts yet.")) &&
		r.reopens("a2", fps, stage) && r.stillPending(stage)
}

// crashAccept: a1 accepts while nothing can reach a2; both are killed before
// the frames pass again.
func (r *tnRun) crashAccept(fps map[string]string) bool {
	return r.step("a2 sends the request again", sendAgain(r.terms["a2"])) &&
		r.step("a1 receives it again", waitIncoming(r.terms["a1"], 4*time.Minute)) &&
		r.uatCutLink("a1", "a2") && r.crashDoAccept(fps) && r.crashKillBoth(fps)
}

func (r *tnRun) crashDoAccept(fps map[string]string) bool {
	t := r.terms["a1"]
	if !r.step("a1 opens Contact Requests", t.ContactsMenu("Contact Requests")) ||
		!r.step("a1 views the request", t.Press("Contact Requests", "View 1")) ||
		!r.step("a1's request shows a2's full fingerprint",
			showsFingerprint(t, "Contact Request", "Fingerprint:", fps["a2"])) ||
		!r.step("a1 accepts while the frames are cut", t.Press("Contact Request", "Accept")) ||
		!r.step("a1 reports waiting for a2's app",
			t.WaitText(tnSaysWaiting(shortOf(fps["a2"])), 30*time.Second)) {
		return false
	}
	time.Sleep(20 * time.Second)
	return r.uatDroppedFromFirst("a1's frames to a2 were dropped (control)") &&
		r.step("a2 was not told of the acceptance",
			tnExpectLacks(r.terms["a2"].Screen.Text(), "Your request was accepted"))
}

func (r *tnRun) crashKillBoth(fps map[string]string) bool {
	const stage = "both were killed during the acceptance"
	return r.uatKill("a1") && r.uatKill("a2") && r.uatUncutLink() &&
		r.reopens("a1", fps, stage) && r.reopens("a2", fps, stage) &&
		r.step("a1 kept the accepted contact", contactShows(r.terms["a1"], uatAccepted)) &&
		r.step("a1 lists exactly one contact after "+stage, listsOneContact(r.terms["a1"], fps["a2"])) &&
		r.stillPending(stage)
}

// waitContact views the one contact until it shows want.
func waitContact(t *testnet.Term, want string, timeout time.Duration) error {
	deadline := time.Now().Add(timeout)
	for {
		err := contactShows(t, want)
		if err == nil || time.Now().After(deadline) {
			return err
		}
		if e := t.Type(testnet.KeyEsc); e != nil {
			return e
		}
		time.Sleep(5 * time.Second)
	}
}

// crashRecover: a2 sends again; both verify, chat over a new session and hold
// one contact each.
func (r *tnRun) crashRecover(fps map[string]string) bool {
	t2 := r.terms["a2"]
	return r.step("a2 sends the request once more", sendAgain(t2)) &&
		r.step("a2 has a1 as an accepted contact", waitContact(t2, uatAccepted, 4*time.Minute)) &&
		r.verifyBoth("a2", "a1", fps) && r.connectAndChat("a2", "a1", fps["a1"]) &&
		r.step("a1 holds exactly one contact", listsOneContact(r.terms["a1"], fps["a2"])) &&
		r.step("a2 holds exactly one contact", listsOneContact(t2, fps["a1"]))
}
