package main

import (
	"os"
	"strings"
	"testing"
)

// A change to a cc-options value or to one of its continuation lines must
// change the hash, otherwise the stale-object guard would silently keep the
// previous C objects (the exact M40.46 failure mode).
func TestCFlagHash_TracksFlagStanzas(t *testing.T) {
	base := "library umbravox\n  exposed-modules: A\n  if !flag(wasm)\n    cc-options: -std=gnu11\n      -DFIAT_VENDORED\n    c-sources:\n      csrc/a.c\n      -- a comment inside the block\n  ghc-options: -Wall\n"
	h := cFlagHash([]byte(base))

	if cFlagHash([]byte(strings.Replace(base, "-DFIAT_VENDORED", "-DOTHER", 1))) == h {
		t.Error("continuation line change must change the hash")
	}
	if cFlagHash([]byte(strings.Replace(base, "-std=gnu11", "-std=c11", 1))) == h {
		t.Error("cc-options change must change the hash")
	}
	if cFlagHash([]byte(strings.Replace(base, "csrc/a.c", "csrc/b.c", 1))) == h {
		t.Error("c-sources change must change the hash")
	}

	// Unrelated edits keep the hash stable so C objects are not rebuilt needlessly.
	unchanged := []string{
		strings.Replace(base, "exposed-modules: A", "exposed-modules: A, B", 1),
		strings.Replace(base, "-Wall", "-Wall -Wcompat", 1),
		strings.Replace(base, "library umbravox", "library umbravox\n  version: 0.8", 1),
	}
	for _, v := range unchanged {
		if cFlagHash([]byte(v)) != h {
			t.Errorf("unrelated edit must not change the hash:\n%s", v)
		}
	}
}

// The project's real cabal file must hash deterministically and must include
// the conditional x86-64 cc-options block (where the -mavx regression lived;
// since M36E.3 it holds only -msse4.2, the AES-NI/PCLMUL flags went with the
// EverCrypt dispatch).
func TestCFlagHash_RealCabalFile(t *testing.T) {
	data, err := os.ReadFile("../../../UmbraVox.cabal")
	if err != nil {
		t.Skipf("cabal file not available: %v", err)
	}
	h := cFlagHash(data)
	if h != cFlagHash(data) {
		t.Fatal("hash must be deterministic")
	}
	mutated := strings.Replace(string(data), "    cc-options: -msse4.2\n", "    cc-options: -msse4.2 -mavx2\n", 1)
	if mutated == string(data) {
		t.Fatal("test fixture: x86-64 cc-options line not found")
	}
	if cFlagHash([]byte(mutated)) == h {
		t.Fatal("adding -mavx2 to the x86-64 cc-options must change the hash")
	}
}
