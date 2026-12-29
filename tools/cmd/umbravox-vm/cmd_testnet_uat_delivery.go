// SPDX-License-Identifier: Apache-2.0
package main

// The delivery words of `uat` (UAT-12; doc/recovery/DELIVERY-STATUS.md):
// `delivered` once the peer has the text; `delivery unknown`, never
// `delivered`, for a text whose frames the network VM drops before the peer
// is killed; and with no session the text stays in the box. The first text
// is the control of the second: the same send, nothing cut.

import (
	"fmt"
	"strings"
	"time"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/testnet"
)

var uatDeliveryWords = []string{"(waiting)", "(not sent)", "(sent)", "(delivered)", "(delivery unknown)"}

const (
	uatEndNote = "[Some messages may not have arrived."
	uatCut     = "uat-cut"
)

// ownLine is the sender's line of text in the state word.
func ownLine(word, text string) string { return "You (" + word + "): " + text }

// bareLine fails unless the row that holds text is there and has no
// delivery word.
func bareLine(screen, text string) error {
	for _, l := range strings.Split(screen, "\n") {
		if !strings.Contains(l, text) {
			continue
		}
		for _, w := range uatDeliveryWords {
			if strings.Contains(l, w) {
				return fmt.Errorf("the peer's line carries %s", w)
			}
		}
		return nil
	}
	return fmt.Errorf("%q is not on screen", text)
}

type uatTexts struct{ sent, cut, reply, draft string }

// uatDelivery runs with a1 and a2 connected. It ends with both restarted and
// connected again, a1 showing a marked text, as the parts after it expect.
func (r *tnRun) uatDelivery(fps map[string]string) bool {
	m := uatMarker + r.nonce
	x := uatTexts{sent: m + "dv", cut: m + "du", reply: m + "dr", draft: m + "dd"}
	return r.uatDelivered(x) && r.uatUnknown(x) && r.uatNoSession(x) && r.uatDeliveryReconnect(fps)
}

func (r *tnRun) uatDelivered(x uatTexts) bool {
	t1, t2 := r.terms["a1"], r.terms["a2"]
	return r.step("a1 sends a text with nothing cut", tnSay(t1, x.sent)) &&
		r.step("a1 shows it delivered", t1.WaitText(ownLine("delivered", x.sent), 30*time.Second)) &&
		r.step("a2 shows it on a line with no delivery word", bareLine(t2.Screen.Text(), x.sent)) &&
		r.step("a2 replies", tnSay(t2, x.reply)) &&
		r.step("a2 shows its reply delivered", t2.WaitText(ownLine("delivered", x.reply), 30*time.Second)) &&
		r.step("a1 shows the reply on a line with no delivery word", bareLine(t1.Screen.Text(), x.reply))
}

// uatUnknown: the frames are cut, the text is sent, the peer is killed and
// only then the cut is lifted: the peer's program can never have read it.
func (r *tnRun) uatUnknown(x uatTexts) bool {
	return r.uatSendIntoCut(x) && r.uatKill("a2") && r.uatUncutLink() && r.uatEnded(x)
}

func (r *tnRun) uatSendIntoCut(x uatTexts) bool {
	t1 := r.terms["a1"]
	if !r.uatCutLink("a1", "a2") ||
		!r.step("a1 sends a text while the frames are cut", tnSay(t1, x.cut)) ||
		!r.step("a1 shows it sent", t1.WaitText(ownLine("sent", x.cut), 15*time.Second)) ||
		!r.step("a1 types a text and leaves it in the box", uatDraft(t1, x.draft)) {
		return false
	}
	time.Sleep(20 * time.Second)
	return r.uatDroppedFromFirst("a1's frames to a2 were dropped (control)") &&
		r.step("a2 does not show the cut text", tnExpectLacks(r.terms["a2"].Screen.Text(), x.cut)) &&
		r.step("a1 does not show the cut text delivered",
			tnExpectLacks(t1.Screen.Text(), ownLine("delivered", x.cut)))
}

func (r *tnRun) uatEnded(x uatTexts) bool {
	t1 := r.terms["a1"]
	return r.step("a1 sees the session end", t1.WaitFor("the disconnection", 4*time.Minute, tnPeerGone)) &&
		r.step("a1 shows the cut text as delivery unknown",
			t1.WaitText(ownLine("delivery unknown", x.cut), 30*time.Second)) &&
		r.step("a1 says some messages may not have arrived", t1.WaitText(uatEndNote, 15*time.Second)) &&
		r.step("a1 never shows the cut text delivered",
			tnExpectLacks(t1.Screen.Text(), ownLine("delivered", x.cut))) &&
		r.step("a1 still shows the earlier text delivered",
			t1.WaitText(ownLine("delivered", x.sent), 5*time.Second))
}

// uatDraft types text into the box without Enter.
func uatDraft(t *testnet.Term, text string) error {
	if err := focusComposer(t); err != nil {
		return err
	}
	if err := t.TypeText(text); err != nil {
		return err
	}
	return t.WaitText(text, 15*time.Second)
}

func statusLacks(t *testnet.Term, sub string) error { return tnExpectLacks(t.Screen.StatusLine(), sub) }

// uatNoSession: Enter with no session sends nothing, keeps the text and says
// why.
func (r *tnRun) uatNoSession(x uatTexts) bool {
	t := r.terms["a1"]
	if !r.step("a1's status line does not yet say the session is offline", statusLacks(t, uatOffline)) ||
		!r.step("a1 types Enter with no session", t.Type(testnet.KeyEnter)) ||
		!r.step("a1's status line says the session is offline",
			t.WaitFor("the refusal", 15*time.Second, func(string) bool {
				return strings.Contains(t.Screen.StatusLine(), uatOffline)
			})) {
		return false
	}
	time.Sleep(3 * time.Second)
	return r.step("a1's text is still in the box", t.WaitText(x.draft, 5*time.Second)) &&
		r.step("a1 has no line of its own with that text",
			tnExpectLacks(t.Screen.Text(), "): "+x.draft))
}

func (r *tnRun) uatDeliveryReconnect(fps map[string]string) bool {
	mark := uatMarker + r.nonce + "dz "
	return r.restartApp("a1", "") && r.restartApp("a2", "") &&
		r.step("a2 opens its chat with a1 again", openChat(r.terms["a2"], fps["a1"])) &&
		r.step("a2 is connected to a1 again", r.terms["a2"].WaitFor("the connection", 90*time.Second, tnConnected)) &&
		r.exchange("after the delivery checks: ", mark, "a2", "a1", r.terms["a1"])
}

// uatCutLink drops every TCP frame between the two clients in the network
// VM, counting what it drops.
func (r *tnRun) uatCutLink(a, b string) bool {
	script, err := testnet.CutScript(uatCut, a, tnClientAddr[a], b, tnClientAddr[b])
	return r.step("the cut script", err) &&
		r.expectCtl(r.net, "cut the frames between "+a+" and "+b, script, 0, 30*time.Second)
}

func (r *tnRun) uatUncutLink() bool {
	script, err := testnet.UncutScript(uatCut)
	return r.step("the uncut script", err) &&
		r.expectCtl(r.net, "stop cutting frames", script, 0, 30*time.Second)
}

// uatDroppedFromFirst: the first client of the cut sent frames, and they
// were dropped (the first rule of CutScript).
func (r *tnRun) uatDroppedFromFirst(name string) bool {
	script, err := testnet.CountScript(uatCut)
	if !r.step("the cut's counter script", err) {
		return false
	}
	rc, out, err := r.net.Ctl(script, 30*time.Second)
	if err == nil && rc != 0 {
		err = fmt.Errorf("nft exit %d: %s", rc, testnet.LastLines(out, 2))
	}
	if err == nil {
		err = firstRuleCounted(out)
	}
	return r.step(name, err)
}

func firstRuleCounted(out string) error {
	counts, err := testnet.ChainRuleCounts(out)
	if err == nil && counts[0] == 0 {
		err = fmt.Errorf("no packet counted on the first leg")
	}
	return err
}

// uatKill kills n's client with SIGKILL: no clean exit.
func (r *tnRun) uatKill(n string) bool {
	return r.expectCtl(r.clients[n], n+"'s client is killed", testnet.UATKillScript, 0, 60*time.Second)
}
