// SPDX-License-Identifier: Apache-2.0
package main

// The relay capture of `uat-relay`: QEMU writes every frame of the relay
// node's link; the product is unchanged. The capture must hold the relayed
// session (payload on all four legs during the exchange) and a string sent
// in clear (the search's control), and none of the texts or display names.

import (
	"fmt"
	"time"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/testnet"
)

const tnRelayPort = 7855

// uatNamesKnown: both display names are set, and a1 holds a2's from the card
// it added. A request carries no name (TUI/Requests.hs unverifiedContact),
// so a1's is never given to a2 here.
func (r *tnRun) uatNamesKnown(fps map[string]string) bool {
	return r.step("a1's Settings shows its display name", ownName(r.terms["a1"], r.names["a1"])) &&
		r.step("a2's Settings shows its display name", ownName(r.terms["a2"], r.names["a2"])) &&
		r.step("a1 holds a2's display name", contactShows(r.terms["a1"], r.names["a2"]))
}

// ownName opens Settings, waits for the display name and closes it.
func ownName(t *testnet.Term, name string) error {
	if err := t.PrefsMenu(testnet.MenuSettings); err != nil {
		return err
	}
	if err := t.WaitText("Display name:   "+name, 15*time.Second); err != nil {
		return err
	}
	return t.Type(testnet.KeyEsc)
}

// capturedSoFar is the number of frames captured until now.
func (r *tnRun) capturedSoFar() (int, bool) {
	time.Sleep(3 * time.Second)
	p, err := testnet.ReadCapture(r.capturePath())
	if err == nil && len(p) == 0 {
		err = fmt.Errorf("the capture is empty")
	}
	return len(p), r.step("the capture of the relay's link has frames", err)
}

// relayedLegs fails unless each leg of a relayed exchange carried at least
// size bytes.
func relayedLegs(p []testnet.Packet, size int) error {
	relay := tnClientAddr["r1"]
	for _, c := range []string{tnClientAddr["a1"], tnClientAddr["a2"]} {
		for _, leg := range [][2]string{{c, relay}, {relay, c}} {
			if n := testnet.PayloadBytes(p, leg[0], leg[1], tnRelayPort); n < size {
				return fmt.Errorf("%d payload bytes from %s to %s, expected at least %d", n, leg[0], leg[1], size)
			}
		}
	}
	return nil
}

// uatNoPlaintext: from and to bound the frames of the relayed exchange.
func (r *tnRun) uatNoPlaintext(from, to int, mark string) bool {
	probe := "uatprobe" + r.nonce
	script, err := testnet.PlainSendScript(tnClientAddr["r1"], tnRelayPort, probe)
	if !r.step("the plain probe script", err) ||
		!r.expectCtl(r.clients["a2"], "a2 sends a plain string to the relay (control)", script, 0, 30*time.Second) {
		return false
	}
	time.Sleep(3 * time.Second)
	p, err := testnet.ReadCapture(r.capturePath())
	if !r.step("the capture is read", err) {
		return false
	}
	if !r.step("the capture holds the relayed session on all four legs",
		relayedLegs(p[from:to], len(mark+"hello from a1"))) ||
		!r.step("the search finds the plain string in the capture (control)", uatFound(p, probe, true)) {
		return false
	}
	ok := true
	for _, s := range []struct{ name, text string }{
		{"a1's message text", mark + "hello from a1"}, {"a2's message text", mark + "reply from a2"},
		{"the run's text marker", "ro" + r.nonce},
		{"a1's display name", r.names["a1"]}, {"a2's display name", r.names["a2"]},
	} {
		ok = r.step("the relay capture does not hold "+s.name, uatFound(p, s.text, false)) && ok
	}
	return ok
}

// uatFound checks that text is, or is not, in the capture.
func uatFound(p []testnet.Packet, text string, want bool) error {
	if text == "" {
		return fmt.Errorf("nothing to search for")
	}
	if testnet.Holds(p, text) != want {
		return fmt.Errorf("%q in the capture: %t, expected %t", text, !want, want)
	}
	return nil
}
