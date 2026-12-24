// SPDX-License-Identifier: Apache-2.0
package main

import (
	"os"
	"path/filepath"
	"regexp"
	"strings"
	"testing"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/testnet"
)

// The UAT scenarios are registered, valid, within 60 minutes and 3 VMs.
func TestUATScenarios(t *testing.T) {
	for _, n := range []string{"uat", "uat-relay"} {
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

// uat-relay captures the link of its relay node; no other scenario captures.
func TestOnlyUATRelayCaptures(t *testing.T) {
	for n, sc := range tnScenarios {
		want := ""
		if n == "uat-relay" {
			want = "r1"
		}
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

func TestUATNonce(t *testing.T) {
	if n := tnNonce(); !regexp.MustCompile(`^[0-9a-z]{6}$`).MatchString(n) {
		t.Errorf("nonce %q", n)
	}
}

// The boxes the steps read are titled as the product titles them.
func TestUATBoxTitles(t *testing.T) {
	var src []byte
	for _, f := range []string{"Render.hs", "Dialog.hs", "Contacts/AddContact.hs"} {
		b, err := os.ReadFile(filepath.Join("../../../src/UmbraVox/TUI", f))
		if err != nil {
			t.Fatal(err)
		}
		src = append(src, b...)
	}
	for _, title := range []string{uatPrivacyBox, uatResetBox, uatAddContact} {
		if !strings.Contains(string(src), `"`+title+`"`) {
			t.Errorf("no box titled %q in the product", title)
		}
	}
}
