// SPDX-License-Identifier: Apache-2.0
package main

// The paste part of `uat` (threat row A104): bracketed pastes written to the
// client's console, which is a raw byte stream (no terminal multiplexer
// between). Each "nothing happens" step follows a step that shows the paste
// arrived, and is followed by the typed key that does act.

import (
	"fmt"
	"strings"
	"time"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/testnet"
)

const (
	uatNotPasted   = "Not pasted: choose"
	uatPrivacyBox  = "Privacy (F5)"
	uatAddContact  = "Add Contact"
	uatAddPrompt   = "Paste a contact card link."
	uatPasteStatus = "Pasted: line breaks and tabs became spaces."
)

// uatPaste runs with a1 and a2 connected, a2 and a1 showing the chat.
func (r *tnRun) uatPaste() bool {
	return r.step("a2's client asked its terminal for bracketed paste", r.terms["a2"].PasteModeOn()) &&
		r.step("a1's client asked its terminal for bracketed paste", r.terms["a1"].PasteModeOn()) &&
		r.uatPasteMessage() && r.uatPasteOutside() && r.uatPasteField()
}

// uatPasteMessage: two lines and a last line break go into the message box
// as one line; nothing is sent until Enter is typed.
func (r *tnRun) uatPasteMessage() bool {
	t1, t2 := r.terms["a1"], r.terms["a2"]
	first, second := uatMarker+r.nonce+"pa", "pb"+r.nonce
	line := first + " " + second
	if !r.step("a2 clicks into the message box", focusComposer(t2)) ||
		!r.step("a2 pastes two lines into the message box", t2.Paste(first+"\r"+second+"\r")) ||
		!r.step("a2's message box holds both lines as one", t2.WaitText(line, 30*time.Second)) ||
		!r.step("a2 says the line break became a space", t2.WaitText(uatPasteStatus, 15*time.Second)) {
		return false
	}
	time.Sleep(20 * time.Second)
	return r.step("a1 receives nothing from the pasted line breaks", tnExpectLacks(t1.Screen.Text(), first)) &&
		r.step("a2 types Enter", t2.Type(testnet.KeyEnter)) &&
		r.step("a1 shows the pasted text once Enter is typed (control)", t1.WaitText(line, 30*time.Second))
}

// privacyBody is the Privacy panel as shown.
func privacyBody(t *testnet.Term) (string, error) {
	t.Settle(time.Second, 15*time.Second)
	body, ok := testnet.ModalBody(t.Screen.Text(), uatPrivacyBox)
	if !ok {
		return "", fmt.Errorf("the Privacy panel is not on screen")
	}
	return strings.Join(body, "\n"), nil
}

// privacyUnchanged fails unless the panel is open and reads as before.
func privacyUnchanged(t *testnet.Term, before string) error {
	after, err := privacyBody(t)
	if err != nil {
		return err
	}
	return tnExpectEqual(after, before)
}

// uatPasteOutside: on the Privacy panel, whose rows are switched by single
// keys, a paste of those keys and line breaks changes and closes nothing.
func (r *tnRun) uatPasteOutside() bool {
	t := r.terms["a1"]
	if !r.step("a1 opens the Privacy panel for a paste", t.OpenPrivacy()) {
		return false
	}
	before, err := privacyBody(t)
	if !r.step("a1 reads the panel before the paste", err) ||
		!r.step("a1 pastes shortcut keys and line breaks", t.Paste("1\r2\rd\rl\ra\rq\r\t1")) ||
		!r.step("a1 says the paste was not used", t.WaitText(uatNotPasted, 30*time.Second)) {
		return false
	}
	return r.step("a1's panel is still open and unchanged after the paste", privacyUnchanged(t, before)) &&
		r.step("the typed key 1 changes the panel (control)",
			t.PanelSetting(testnet.PanelRequests, "NONE", "1")) &&
		r.step("a1 sets requests CARD again", t.PanelSetting(testnet.PanelRequests, "CARD", "1")) &&
		r.step("a1 closes the panel", t.Type(testnet.KeyEsc))
}

// uatPasteField: a paste into a text field arrives without its line breaks
// and does not submit it.
func (r *tnRun) uatPasteField() bool {
	t := r.terms["a2"]
	one, two := "uatfield"+r.nonce, "tail"+r.nonce
	return r.step("a2 opens Add Contact for a paste", t.ContactsMenu("Add Contact")) &&
		r.step("a2 sees the Add Contact field", t.WaitText(uatAddPrompt, 15*time.Second)) &&
		r.step("a2 pastes two lines into the field", t.Paste(one+"\r"+two+"\r")) &&
		r.step("a2's field holds the text without line breaks",
			t.WaitModal(uatAddContact, one+two, 30*time.Second)) &&
		r.step("a2 types Enter in the field", t.Type(testnet.KeyEnter)) &&
		r.step("a2's Enter submits the field (control)", t.WaitText("Not a valid contact card", 30*time.Second))
}
