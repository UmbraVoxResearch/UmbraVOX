// SPDX-License-Identifier: Apache-2.0

package main

import (
	"os"
	"testing"
)

// The committed known-answer module is what the vector file gives.
func TestPQKATCurrent(t *testing.T) {
	root, err := repoRoot()
	if err != nil {
		t.Fatal(err)
	}
	want, err := pqKAT(root)
	if err != nil {
		t.Fatal(err)
	}
	got, err := os.ReadFile(pqKATPath(root))
	if err != nil {
		t.Fatal(err)
	}
	if string(got) != want {
		t.Fatalf("%s differs from the vector file: run fstar-eval --write-pq-kat", pqKATName)
	}
}
