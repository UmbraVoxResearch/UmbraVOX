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
