// SPDX-License-Identifier: Apache-2.0

package testnet

import (
	"os/exec"
	"strings"
	"testing"
)

func TestUATNoTraceScript(t *testing.T) {
	s, err := UATNoTraceScript("uatmarker7q", "seven random words here")
	if err != nil {
		t.Fatal(err)
	}
	for _, want := range []string{"control: the search does not find", "message text on disk", "passphrase is on disk"} {
		if !strings.Contains(s, want) {
			t.Errorf("script lacks %q", want)
		}
	}
	if out, err := exec.Command("bash", "-n", "-c", s).CombinedOutput(); err != nil {
		t.Errorf("bash -n: %v %s", err, out)
	}
	for _, bad := range [][2]string{{"short", "x"}, {"has space here", "x"}, {"uatmarker7q", ""}, {"uatmarker7q", "a\nb"}} {
		if _, err := UATNoTraceScript(bad[0], bad[1]); err == nil {
			t.Errorf("accepted %q", bad)
		}
	}
}

func TestUATScriptsParse(t *testing.T) {
	cut, err := CutScript("uat-cut", "a1", "10.77.1.10", "a2", "10.77.1.11")
	if err != nil || strings.Count(cut, "counter drop") != 2 {
		t.Fatalf("cut script: %v %s", err, cut)
	}
	uncut, err := UncutScript("uat-cut")
	if err != nil {
		t.Fatal(err)
	}
	if _, err := CutScript("counter", "a1", "10.77.1.10", "a2", "10.77.1.11"); err == nil {
		t.Error("a keyword chain was accepted")
	}
	for _, s := range []string{cut, uncut, UATKillScript, UATStopScript, UATRefusedStartScript,
		UATPortScript("10.77.1.10", 7853)} {
		if out, err := exec.Command("bash", "-n", "-c", s).CombinedOutput(); err != nil {
			t.Errorf("bash -n: %v %s", err, out)
		}
	}
}

// Every rule of the absence checks is one CounterScript accepts.
func TestUATCounterRules(t *testing.T) {
	rules := []string{RuleSYN, RuleMDNS, RuleDNS, RuleDial("10.77.1.11"), RuleTCPTo("10.77.1.20")}
	for _, chain := range []string{"uat-save", "uat-lock", "uat-lockm", "uat-direct", "uat-mcast", "uat-dns", "uat-relay"} {
		if _, err := CounterScript(chain, "a1", rules...); err != nil {
			t.Errorf("%s: %v", chain, err)
		}
	}
}

// The screen and status texts the scenarios wait for are the client's.
func TestUATTextsMatchSource(t *testing.T) {
	for file, texts := range map[string][]string{
		"src/UmbraVox/App/Startup.hs":                  {"Wrong passphrase: nothing was changed.", "FATAL: wrong passphrase"},
		"src/UmbraVox/TUI/RuntimeLock.hs":              {"still locked"},
		"src/UmbraVox/TUI/Render.hs":                   {"unlock with the passphrase"},
		"src/UmbraVox/TUI/Cover.hs":                    {"Unlock: enter the passphrase", "C C: erase", `"Passphrase:"`},
		"src/UmbraVox/TUI/Dialog.hs":                   {`panelSetting 2 "Relay-only:" "ON"`},
		"src/UmbraVox/TUI/Requests.hs":                 {"Declined. They can ask again."},
		"src/UmbraVox/TUI/Contacts/AddContact.hs":      {`("Save only", save)`},
		"src/UmbraVox/TUI/Contacts/Requests.hs":        {`("Send again", resend)`, "Outgoing, not accepted yet: "},
		"src/UmbraVox/TUI/Contacts/Manage.hs":          {`("Block now", block st fp)`, "No contacts yet.", "Accepted contact."},
		"src/UmbraVox/TUI/Contacts/NewConversation.hs": {"No accepted contacts yet."},
		"src/UmbraVox/App/Types.hs":                    {`-> "delivery unknown"`, `-> "delivered"`, `-> "sent"`},
		"src/UmbraVox/App/Delivery.hs":                 {"[Some messages may not have arrived."},
		"src/UmbraVox/TUI/Composer.hs": {
			"Reconnecting: you can send once it is back", "Not connected: F4, Reconnect Contacts"},
	} {
		src := source(t, file)
		for _, s := range texts {
			if !strings.Contains(src, s) {
				t.Errorf("%s lacks %q", file, s)
			}
		}
	}
}
