// SPDX-License-Identifier: Apache-2.0
package main

// The last part of `uat`: Reset identity through the menus (threat rows
// A101 and A105; doc/USER-GUIDE.md "Reset your identity"). Nothing after it
// needs a1's old identity.

import (
	"fmt"
	"strings"
	"time"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/testnet"
)

const (
	uatResetPrompt = "Reset identity: enter the passphrase"
	uatResetBox    = "Reset Identity"
	uatOffline     = "Reconnecting: you can send once it is back"
)

func (r *tnRun) uatReset(fps map[string]string) bool {
	mark := uatMarker + r.nonce + "rs "
	return r.uatPairAgain(fps) && r.uatBeforeReset(fps, mark) && r.uatDoReset() &&
		r.uatAfterReset(fps, mark)
}

// uatPairAgain: the block removed a2 from a1's contacts, so a1 unblocks, a2
// removes its old entry and the two pair again.
func (r *tnRun) uatPairAgain(fps map[string]string) bool {
	return r.uatUnblock() && r.uatRemove() && r.pairUp("a2", "a1", fps) &&
		r.connectAndChat("a2", "a1", fps["a1"])
}

func (r *tnRun) uatUnblock() bool {
	t := r.terms["a1"]
	ok := r.step("a1 opens Blocked Contacts", t.BlockedContacts()) &&
		r.step("a1 views the blocked identity", t.Press("Blocked Contacts", "View 1")) &&
		r.step("a1 chooses Unblock", t.Press("Blocked Identity", "Unblock")) &&
		r.step("a1 confirms the unblock", t.Press("Unblock", "Unblock now")) &&
		r.step("a1 reports the unblock", t.WaitText("unblocked ", 30*time.Second))
	_ = t.Type(testnet.KeyEsc)
	return ok
}

func (r *tnRun) uatRemove() bool {
	t := r.terms["a2"]
	ok := r.step("a2 opens Manage Contacts to remove a1", t.ContactsMenu("Manage Contacts")) &&
		r.step("a2 views a1", t.Press("Manage Contacts", "View 1")) &&
		r.step("a2 chooses Remove", t.Press("Manage Contact", "Remove")) &&
		r.step("a2 confirms the removal", t.Press("Remove Contact", "Remove now")) &&
		r.step("a2 reports the removal", t.WaitText("Contact removed:", 30*time.Second))
	_ = t.Type(testnet.KeyEsc)
	return ok
}

// contactShows opens the one contact of t and waits for want in it.
func contactShows(t *testnet.Term, want string) error {
	if err := t.ContactsMenu("Manage Contacts"); err != nil {
		return err
	}
	if err := t.Press("Manage Contacts", "View 1"); err != nil {
		return err
	}
	if err := t.WaitModal("Manage Contact", want, 20*time.Second); err != nil {
		return err
	}
	return t.Type(testnet.KeyEsc)
}

// tnPeerGone: the chat says that its session ended, also when the app is
// bringing it back (KeepSession).
func tnPeerGone(screen string) bool {
	return tnComingBack(screen) || strings.Contains(screen, "[Peer disconnected]") || strings.Contains(screen, "[Connection lost]")
}

// uatBeforeReset: an open conversation on a connected, verified contact,
// and the controls of what the reset must end.
func (r *tnRun) uatBeforeReset(fps map[string]string, mark string) bool {
	t1, t2 := r.terms["a1"], r.terms["a2"]
	return r.exchange("before the reset: ", mark, "a2", "a1", t1) &&
		r.uatStillVerified("a1", fps["a2"]) &&
		r.step("a1 shows the conversation before the reset (control)",
			t1.WaitText(mark+"hello from a2", 15*time.Second)) &&
		r.step("a2 shows its contact connected before the reset (control)", contactShows(t2, "Connected now.")) &&
		r.step("a2 shows no disconnection before the reset (control)", uatNotGone(t2.Screen.Text())) &&
		r.step("a2's message box is open before the reset (control)",
			tnExpectLacks(t2.Screen.Text(), uatOffline))
}

func tnComingBack(screen string) bool {
	return strings.Contains(screen, uiLost) || strings.Contains(screen, uiStillLost)
}

// tnConnected: either side may have made the connection, since a lost chat
// comes back by itself: the status line of the side that dialled, or the
// contact's mark for online with no note of a loss.
func tnConnected(screen string) bool {
	return strings.Contains(screen, "Connected #") ||
		(strings.Contains(screen, uiOnlineMark) && !tnComingBack(screen))
}

func uatNotGone(screen string) error {
	if tnPeerGone(screen) {
		return fmt.Errorf("a disconnection is already on screen")
	}
	return nil
}

// uatDoReset: Reset Identity, the passphrase, the dialog's claims, the tick.
func (r *tnRun) uatDoReset() bool {
	return r.uatAskReset() && r.uatResetClaims() && r.uatConfirmReset()
}

func (r *tnRun) uatAskReset() bool {
	t := r.terms["a1"]
	return r.step("a1 chooses Reset Identity", t.ResetIdentity()) &&
		r.step("a1 is asked for the passphrase before a reset", t.WaitText(uatResetPrompt, 20*time.Second)) &&
		r.step("a1 gives the passphrase", t.Send(tnPass+"\r"))
}

// resetSays waits for want in the reset dialog of a1.
func (r *tnRun) resetSays(want string) error {
	return r.terms["a1"].WaitModal(uatResetBox, want, 30*time.Second)
}

func (r *tnRun) uatResetClaims() bool {
	return r.step("the reset dialog says a new identity key is made",
		r.resetSays("This will generate a new identity key.")) &&
		r.step("the reset dialog says conversations and Private Notes are removed",
			r.resetSays("All conversations and Private Notes are removed.")) &&
		r.step("the reset dialog says contacts are kept", r.resetSays("Your contacts are kept."))
}

func (r *tnRun) uatConfirmReset() bool {
	t := r.terms["a1"]
	return r.step("a1 ticks that it is irreversible", t.Type(" ")) &&
		r.step("the tick is shown", r.resetSays("[x] I understand")) &&
		r.step("a1 confirms the reset", t.Type(testnet.KeyEnter)) &&
		r.step("a1 reports the identity reset", t.WaitText("Identity reset:", time.Minute))
}

// newFingerprint waits for a1's identity panel to show another fingerprint.
func (r *tnRun) newFingerprint(n, old string) (string, bool) {
	var fp string
	err := r.terms[n].WaitFor("another fingerprint", 30*time.Second, func(s string) bool {
		f, e := testnet.ReadFingerprint(s)
		fp = f
		return e == nil && f != old
	})
	return fp, r.step(n+" shows another full fingerprint after the reset", err)
}

func (r *tnRun) uatAfterReset(fps map[string]string, mark string) bool {
	fp, ok := r.newFingerprint("a1", fps["a1"])
	return ok && r.uatResetEnded(mark) && r.uatResetKept(fps, fp, mark)
}

// uatResetEnded: the old conversation is gone and the session is closed.
func (r *tnRun) uatResetEnded(mark string) bool {
	t1, t2 := r.terms["a1"], r.terms["a2"]
	return r.step("a1 no longer shows the old conversation", tnExpectLacks(t1.Screen.Text(), uatMarker)) &&
		r.step("a2 is told the session ended", t2.WaitFor("the disconnection", time.Minute, tnPeerGone)) &&
		r.step("a2 shows its contact not connected", contactShows(t2, "Not connected.")) &&
		r.uatNothingSent()
}

// uatNothingSent: a2's message box says the session is offline and takes no
// text, and what a2 types and enters does not reach a1.
func (r *tnRun) uatNothingSent() bool {
	t1, t2 := r.terms["a1"], r.terms["a2"]
	after := uatMarker + r.nonce + "after"
	if !r.step("a2's message box says the session is offline", t2.WaitText(uatOffline, 30*time.Second)) ||
		!r.step("a2 clicks into the message box after the reset", focusComposer(t2)) ||
		!r.step("a2 types a text after the reset", t2.TypeText(after)) ||
		!r.step("a2 types Enter after the reset", t2.Type(testnet.KeyEnter)) {
		return false
	}
	time.Sleep(30 * time.Second)
	return r.step("a2's message box took no text", tnExpectLacks(t2.Screen.Text(), after)) &&
		r.step("a2's text does not reach a1", tnExpectLacks(t1.Screen.Text(), after))
}

// uatResetKept: the contact is kept, and after a restart the right
// passphrase opens the store with the new identity and the contact.
func (r *tnRun) uatResetKept(fps map[string]string, fp, mark string) bool {
	t := r.terms["a1"]
	lists := func() error { return contactsDialog(t, "Manage Contacts", shortOf(fps["a2"])) }
	return r.step("a1 still lists a2 after the reset", lists()) &&
		r.restartApp("a1", "") &&
		r.sameFingerprint("a1", fp, "of the reset, after a restart") &&
		r.step("a1 still lists a2 after the restart", lists()) &&
		r.step("a1 shows no old conversation after the restart", tnExpectLacks(t.Screen.Text(), mark))
}
