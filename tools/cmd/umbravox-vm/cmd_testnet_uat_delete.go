// SPDX-License-Identifier: Apache-2.0
package main

// The covered screen still receives, and "delete everything" on a client the
// run no longer needs leaves no identity store.

import (
	"time"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/testnet"
)

const (
	uatDeleteQuestion = "y/N"
	uatDeletePrompt   = "Passphrase, to delete"
	uatCoverPrompt    = "Passphrase:" // the cover's field
	uatDeleted        = "deleted its identity"
	// uatNoStore succeeds when no identity store and no marker are left.
	uatNoStore = "[ ! -e /work/data/identity.store ] && [ ! -e /work/data/erasing ]"
)

// uatCovered: a1 covers its screen, a2 sends, the cover does not show the
// text, and uncovering shows it.
func (r *tnRun) uatCovered(fps map[string]string) bool {
	return r.connectAndChat("a2", "a1", fps["a1"]) && r.uatSendsToCover() && r.uatUncover()
}

func (r *tnRun) uatSendsToCover() bool {
	t1 := r.terms["a1"]
	mark := uatMarker + r.nonce + "cv"
	if !r.step("a1 covers the screen", coverOnly(t1)) ||
		!r.step("a2 sends text to the covered a1", tnSay(r.terms["a2"], mark)) {
		return false
	}
	time.Sleep(20 * time.Second)
	return r.step("the cover shows no message", tnExpectLacks(t1.Screen.Text(), mark))
}

func (r *tnRun) uatUncover() bool {
	t1 := r.terms["a1"]
	mark := uatMarker + r.nonce + "cv"
	return r.step("a1 asks for the passphrase", askUncover(t1)) &&
		r.step("a1 gets the passphrase", t1.Send(tnPass+"\r")) &&
		r.step("a1 shows what arrived behind the cover", t1.WaitText(mark, time.Minute))
}

// coverOnly covers the screen (Ctrl+L) and waits for the hint a key shows.
func coverOnly(t *testnet.Term) error {
	if err := t.Type(testnet.KeyCtrlL); err != nil {
		return err
	}
	time.Sleep(time.Second)
	if err := t.Type("x"); err != nil {
		return err
	}
	return t.WaitText("C C: erase", 20*time.Second)
}

// askUncover opens the passphrase field of the cover, which has no title; the
// full lock's has one (askUnlock).
func askUncover(t *testnet.Term) error {
	if err := t.Type(testnet.KeyEnter); err != nil {
		return err
	}
	return t.WaitText(uatCoverPrompt, 20*time.Second)
}

// uatDelete: n deletes everything with its passphrase; nothing of the store
// is left.  Nothing after it needs n.
func (r *tnRun) uatDelete(n string) bool {
	return r.uatAskDelete(n) && r.uatConfirmDelete(n)
}

func (r *tnRun) uatAskDelete(n string) bool {
	t := r.terms[n]
	return r.step(n+" does the full lock", fullLock(t)) &&
		r.step(n+" presses D", t.Type("d")) &&
		r.step(n+" is asked y/N", t.WaitText(uatDeleteQuestion, 20*time.Second))
}

func (r *tnRun) uatConfirmDelete(n string) bool {
	t := r.terms[n]
	return r.step(n+" says yes", t.Type("y")) &&
		r.step(n+" is asked for the passphrase", t.WaitText(uatDeletePrompt, 20*time.Second)) &&
		r.step(n+" gives the passphrase", t.Send(tnPass+"\r")) &&
		r.step(n+" says it deleted everything", t.WaitText(uatDeleted, time.Minute)) &&
		r.expectCtl(r.clients[n], n+" has no identity store and no marker", uatNoStore, 0, time.Minute)
}
