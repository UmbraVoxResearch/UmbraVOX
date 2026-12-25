// SPDX-License-Identifier: Apache-2.0
package main

import "testing"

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
	told := toldConfirmed("3dcd13aa")
	if !told(note) {
		t.Error("the note alone is not taken")
	}
	if !told(" 3dcd13aa confirmed: UNVERIFIED    REQUESTS: CARD\n") {
		t.Error("the status alone is not taken")
	}
	for _, s := range []string{
		" Waiting for 3dcd13aa to confirm\n",
		" 0badc0de confirmed: UNVERIFIED\n",
	} {
		if told(s) {
			t.Errorf("%q passes", s)
		}
	}
	if !acceptedStatus("3dcd13aa")(" Waiting for 3dcd13aa to confirm\n") {
		t.Error("the waiting status is not taken after Accept")
	}
	if acceptedStatus("3dcd13aa")(" Waiting for 0badc0de to confirm\n") {
		t.Error("another contact's waiting status passes")
	}
}
