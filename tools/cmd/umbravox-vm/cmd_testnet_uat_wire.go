// SPDX-License-Identifier: Apache-2.0
package main

// The direct path on the wire (UAT-28): `uat` captures a1's link as
// `uat-relay` captures r1's. The capture must hold the direct session's
// frames in both directions and a string sent in clear (the search's
// control), and none of the run's texts and passphrases. `uat` gives no
// display name, so no name is searched for.

import (
	"fmt"
	"time"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/testnet"
)

const tnDirectPort = 7853

// uatFrames is the number of frames captured on a1's link until now.
func (r *tnRun) uatFrames() (int, bool) {
	time.Sleep(3 * time.Second)
	p, err := testnet.ReadCapture(r.capturePath())
	if err == nil && len(p) == 0 {
		err = fmt.Errorf("the capture is empty")
	}
	return len(p), r.step("the capture of a1's link has frames", err)
}

// directLegs fails unless both directions between a1 and a2 carried at least
// size bytes of the direct port.
func directLegs(p []testnet.Packet, size int) error {
	a1, a2 := tnClientAddr["a1"], tnClientAddr["a2"]
	for _, leg := range [][2]string{{a1, a2}, {a2, a1}} {
		if n := testnet.PayloadBytes(p, leg[0], leg[1], tnDirectPort); n < size {
			return fmt.Errorf("%d payload bytes from %s to %s, expected at least %d", n, leg[0], leg[1], size)
		}
	}
	return nil
}

// uatDirectWire: one exchange over the open session is on the wire both ways.
func (r *tnRun) uatDirectWire() bool {
	mark := uatMarker + r.nonce + "wr "
	from, ok := r.uatFrames()
	if !ok || !r.exchange("on the wire: ", mark, "a2", "a1", r.terms["a1"]) {
		return false
	}
	to, ok := r.uatFrames()
	if !ok {
		return false
	}
	p, err := testnet.ReadCapture(r.capturePath())
	return r.step("the capture is read after the exchange", err) &&
		r.step("the capture holds the direct session in both directions",
			directLegs(p[from:to], len(mark+"hello from a1")))
}

// uatWireTexts are the texts and passphrases the run sent or typed: every
// marked text holds uatMarker or one of these.
func (r *tnRun) uatWireTexts() []struct{ name, text string } {
	return []struct{ name, text string }{
		{"the run's text marker", uatMarker},
		{"the pasted second line", "pb" + r.nonce},
		{"the non-ASCII text", "h\u00e9llo \u043c\u0438\u0440"},
		{"a1's unmarked text", "reply from a1"}, {"a2's unmarked text", "hello from a2"},
		{"the store passphrase", tnPass}, {"the wrong passphrase", uatWrong},
	}
}

// uatWireClean searches the whole capture of the run.
func (r *tnRun) uatWireClean() bool {
	probe := "uatprobe" + r.nonce
	script, err := testnet.PlainSendScript(tnClientAddr["a1"], tnDirectPort, probe)
	if !r.step("the plain probe script", err) ||
		!r.expectCtl(r.clients["a2"], "a2 sends a plain string to a1 (control)", script, 0, 30*time.Second) {
		return false
	}
	time.Sleep(3 * time.Second)
	p, err := testnet.ReadCapture(r.capturePath())
	if !r.step("the capture of a1's link is read at the end", err) ||
		!r.step("the search finds the plain string on a1's link (control)", uatFound(p, probe, true)) {
		return false
	}
	ok := true
	for _, s := range r.uatWireTexts() {
		ok = r.step("the capture of a1's link does not hold "+s.name, uatFound(p, s.text, false)) && ok
	}
	return ok
}
