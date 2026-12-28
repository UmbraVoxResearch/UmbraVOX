// SPDX-License-Identifier: Apache-2.0
package main

import (
	"encoding/base64"
	"os"
	"os/exec"
	"path/filepath"
	"regexp"
	"strings"
	"testing"
	"time"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/testnet"
)

// The UAT scenarios are registered, valid, within 60 minutes and 3 VMs.
func TestUATScenarios(t *testing.T) {
	for _, n := range []string{"uat", "uat-relay", "uat-crash", "uat-power"} {
		sc, ok := tnScenarios[n]
		if !ok {
			t.Fatalf("%s is not registered", n)
		}
		if err := sc.topo.Validate(); err != nil {
			t.Errorf("%s: %v", n, err)
		}
		if len(sc.topo.Clients) > 3 || sc.deadline.Minutes() > 60 {
			t.Errorf("%s: %d VMs, %s", n, len(sc.topo.Clients), sc.deadline)
		}
	}
}

// No check is recorded only when it fails: a step's error is never wrapped
// in an `if err != nil` branch that records it and nothing on success.
func TestUATStepsAreRecordedBothWays(t *testing.T) {
	files, err := filepath.Glob("cmd_testnet_uat*.go")
	if err != nil || len(files) < 4 {
		t.Fatalf("scenario sources: %v %v", files, err)
	}
	for _, f := range files {
		src, err := os.ReadFile(f)
		if err != nil {
			t.Fatal(err)
		}
		if !strings.HasSuffix(f, "_test.go") &&
			regexp.MustCompile(`if err != nil \{\n\t+r\.(step|check)\(`).Match(src) {
			t.Errorf("%s: a step is recorded on failure only", f)
		}
	}
}

// uat captures a1's link and uat-relay its relay node's; no other captures.
func TestUATCaptures(t *testing.T) {
	for n, sc := range tnScenarios {
		want := map[string]string{"uat": "a1", "uat-relay": "r1"}[n]
		if sc.capture != want {
			t.Errorf("%s captures %q, expected %q", n, sc.capture, want)
		}
	}
}

// The relayed exchange counts only when all four legs carried it, and a
// search for an empty string is no search.
func TestUATCaptureChecks(t *testing.T) {
	tnSetAddresses(tnScenarios["uat-relay"].topo)
	r1, a1, a2 := tnClientAddr["r1"], tnClientAddr["a1"], tnClientAddr["a2"]
	leg := func(s, d string) testnet.Packet {
		return testnet.Packet{Src: s, Dst: d, SrcPort: 40000, DstPort: tnRelayPort, Payload: make([]byte, 9)}
	}
	all := []testnet.Packet{leg(a1, r1), leg(r1, a1), leg(a2, r1), leg(r1, a2)}
	if err := relayedLegs(all, 9); err != nil {
		t.Error(err)
	}
	if relayedLegs(all[:3], 9) == nil || relayedLegs(all, 10) == nil {
		t.Error("a missing or short leg was accepted")
	}
	if uatFound(all, "", false) == nil || uatFound(all, "absent", true) == nil {
		t.Error("an empty or absent string passed")
	}
}

// The direct capture needs both directions, the peer's line no delivery
// word, and the contact list exactly one row.
func TestUATDeliveryAndListChecks(t *testing.T) {
	tnSetAddresses(tnScenarios["uat"].topo)
	a1, a2 := tnClientAddr["a1"], tnClientAddr["a2"]
	leg := func(s, d string) testnet.Packet {
		return testnet.Packet{Src: s, Dst: d, SrcPort: 40000, DstPort: tnDirectPort, Payload: make([]byte, 9)}
	}
	both := []testnet.Packet{leg(a1, a2), leg(a2, a1)}
	if err := directLegs(both, 9); err != nil {
		t.Error(err)
	}
	if directLegs(both[:1], 9) == nil || directLegs(both, 10) == nil {
		t.Error("a missing or short direction was accepted")
	}
}

// The peer's line has no delivery word, the contact list exactly one row and
// the dropped frames are the sender's.
func TestUATLineAndListChecks(t *testing.T) {
	if bareLine("[10:00] a: hi", "hi") != nil || bareLine("[10:00] a (delivered): hi", "hi") == nil ||
		bareLine("", "hi") == nil {
		t.Error("bareLine")
	}
}

func TestUATContactAndCutChecks(t *testing.T) {
	one := []string{"Your contacts:", "", "1. (no name) abcd1234 verified", "*[ View 1 ]*"}
	if oneContact(one, "abcd1234") != nil || oneContact(append(one, "2. x abcd1234 pending"), "abcd1234") == nil ||
		oneContact(one, "ffff0000") == nil || oneContact(nil, "abcd1234") == nil {
		t.Error("oneContact")
	}
	if firstRuleCounted("counter packets 3 bytes 9\ncounter packets 0 bytes 0") != nil ||
		firstRuleCounted("counter packets 0 bytes 0\ncounter packets 3 bytes 9") == nil {
		t.Error("firstRuleCounted")
	}
}

var mayReboot = map[string]bool{"uat-power": true, "helper": true}

// Only uat-power and helper may reboot; its cut and check lines are shell, and no
// cut line syncs.
func TestUATPower(t *testing.T) {
	for n, sc := range tnScenarios {
		if sc.reboots != mayReboot[n] {
			t.Errorf("%s reboots: %t", n, sc.reboots)
		}
	}
	cut := uatCutLines("uatcut1abc")
	if strings.Contains(strings.ReplaceAll(cut, "unsynced", ""), "sync") {
		t.Errorf("the cut lines sync: %q", cut)
	}
	for _, s := range []string{cut, uatPrepareScript, uatUnsyncedLost("uatcut1abc"), uatRenameLost} {
		if out, err := exec.Command("bash", "-n", "-c", s).CombinedOutput(); err != nil {
			t.Errorf("bash -n: %v %s", err, out)
		}
	}
	if within(time.Second, uatCutWithin) != nil || within(3*time.Second, uatCutWithin) == nil {
		t.Error("within")
	}
}

// Every client that is power cut keeps its data on the disk.
func TestUATPowerDataOnDisk(t *testing.T) {
	sc := tnScenarios["uat-power"]
	for _, c := range sc.topo.Clients {
		if !sc.clients(c).DiskData {
			t.Errorf("%s keeps its data in a tmpfs", c.Name)
		}
	}
}

func TestUATNonce(t *testing.T) {
	if n := tnNonce(); !regexp.MustCompile(`^[0-9a-z]{6}$`).MatchString(n) {
		t.Errorf("nonce %q", n)
	}
}

// The boxes the steps read are titled as the product titles them.
func TestUATBoxTitles(t *testing.T) {
	var src []byte
	for _, f := range []string{"Render.hs", "Dialog.hs", "Overlay.hs", "Contacts/AddContact.hs"} {
		b, err := os.ReadFile(filepath.Join("../../../src/UmbraVox/TUI", f))
		if err != nil {
			t.Fatal(err)
		}
		src = append(src, b...)
	}
	if !strings.Contains(string(src), `"`+uatAddPrompt+`"`) {
		t.Errorf("no prompt says %q", uatAddPrompt)
	}
	for _, title := range []string{uatPrivacyBox, uatResetBox, uatAddContact} {
		if !strings.Contains(string(src), `"`+title+`"`) {
			t.Errorf("no box titled %q in the product", title)
		}
	}
}

// A changed card differs from the card in its bytes only; anything else is
// refused.
func TestTamperCard(t *testing.T) {
	link := cardHead + base64.RawURLEncoding.EncodeToString(make([]byte, 80))
	bad, err := tamperCard(link)
	if err != nil || bad == link || !strings.HasPrefix(bad, cardHead) || len(bad) != len(link) {
		t.Errorf("tampered: %q %v", bad, err)
	}
	for _, s := range []string{"", cardHead + "AAAA", "umbravox://bootstrap#" + link[len(cardHead):]} {
		if _, err := tamperCard(s); err == nil {
			t.Errorf("%q accepted", s)
		}
	}
}

// tuiSource is the text of the product's terminal screens.
func tuiSource(t *testing.T) string {
	var src []byte
	for _, pattern := range []string{"*.hs", "Contacts/*.hs"} {
		files, err := filepath.Glob("../../../src/UmbraVox/TUI/" + pattern)
		if err != nil || len(files) == 0 {
			t.Fatal("no product sources", pattern, err)
		}
		for _, f := range files {
			b, err := os.ReadFile(f)
			if err != nil {
				t.Fatal(err)
			}
			src = append(src, b...)
		}
	}
	return string(src)
}

// The installed steps wait for words the product says.
func TestUATStepTexts(t *testing.T) {
	src := tuiSource(t)
	for _, s := range []string{"Not verified.", "[UNVERIFIED]", nearbyPeer, "Send Request", "Request failed: ",
		"Not a valid contact card", "findable stays off", "you have not configured", "did not connect",
		" [n] Nearby requests: ON, "} {
		if !strings.Contains(src, s) {
			t.Errorf("%q is not in the product", s)
		}
	}
}
