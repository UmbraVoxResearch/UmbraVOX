// SPDX-License-Identifier: Apache-2.0
package main

import (
	"fmt"
	"strings"
	"testing"
)

func TestConfirmedNote(t *testing.T) {
	wrapped := "│ side │[00:29]   [Confirmed by their app: you are now contacts (UNVERIFIED until  │\n" +
		"│ side │        you compare fingerprints)]                                          │\n"
	cut := "│ side │[00:29]   [Confirmed by their app: you are now contacts (UNVERIFIED until  │\n"
	if !confirmedNote(wrapped) {
		t.Error("a note over two lines is not found")
	}
	if confirmedNote(cut) {
		t.Error("a cut note passes")
	}
}

func TestToldConfirmed(t *testing.T) {
	note := "│ side │ [Confirmed by their app: you are now contacts (UNVERIFIED until you compare fingerprints)] │\n"
	told := toldConfirmed("3dcd13aa", "Sam")
	if !told(note) {
		t.Error("the note alone is not taken")
	}
	if !told(" Confirmed, not verified: 3dcd13aa    REQUESTS: CARD\n") {
		t.Error("the status alone is not taken")
	}
	if !told(" Confirmed, not verified: Sam    REQUESTS: CARD\n") {
		t.Error("the status by name is not taken")
	}
	for _, s := range []string{
		" Waiting for 3dcd13aa to confirm\n",
		" Confirmed, not verified: 0badc0de\n",
		" Confirmed, not verified: Dana\n",
	} {
		if told(s) {
			t.Errorf("%q passes", s)
		}
	}
	if !acceptedStatus("3dcd13aa", "Sam")(" Waiting for 3dcd13aa to confirm\n") {
		t.Error("the waiting status is not taken after Accept")
	}
	if acceptedStatus("3dcd13aa", "Sam")(" Waiting for 0badc0de to confirm\n") {
		t.Error("another contact's waiting status passes")
	}
}

func TestClaimedName(t *testing.T) {
	dialog := func(claim string) string {
		return "\u250c\u2500 Contact Request " + strings.Repeat("\u2500", 28) + "[X]\u2510\n" +
			"\u2502 " + fmt.Sprintf("%-47s", claim) + "\u2502\n\u2514\n"
	}
	for claim, want := range map[string]string{
		`Claims to be: "powder" (not checked)`: "powder",
		`Claims to be: "powder`:                "",
		"No name sent.":                        "",
	} {
		if got := claimedName(dialog(claim)); got != want {
			t.Errorf("%q: name %q, want %q", claim, got, want)
		}
	}
	if got := claimedName(`Claims to be: "powder" (not checked)`); got != "" {
		t.Errorf("a name outside the dialog was read: %q", got)
	}
}
