// SPDX-License-Identifier: Apache-2.0
package main

import (
	"os"
	"path/filepath"
	"strings"
	"testing"
)

// writeTree lays out a minimal cabal project for the reachability gate.
func writeTree(t *testing.T, files map[string]string) string {
	t.Helper()
	root := t.TempDir()
	for rel, body := range files {
		p := filepath.Join(root, rel)
		if err := os.MkdirAll(filepath.Dir(p), 0o755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(p, []byte(body), 0o644); err != nil {
			t.Fatal(err)
		}
	}
	return root
}

const reachCabal = `name: UmbraVox
library
  hs-source-dirs:   src
executable umbravox
  main-is:          Main.hs
  hs-source-dirs:   app
`

var reachExcluded = map[string]string{"A.VRF": "T14"}

func TestMVPReachabilityClean(t *testing.T) {
	root := writeTree(t, map[string]string{
		"UmbraVox.cabal": reachCabal,
		"app/Main.hs":    "module Main where\nimport A.B\nimport Data.List\n",
		"src/A/B.hs":     "module A.B where\n",
		"src/A/VRF.hs":   "module A.VRF where\n",
	})
	problems, n, err := mvpReachabilityProblems(root, []string{"umbravox"}, reachExcluded)
	if err != nil || len(problems) != 0 || n != 2 {
		t.Fatalf("clean tree: problems=%v n=%d err=%v", problems, n, err)
	}
}

// Fault control: a transitive import of an excluded module, through a
// qualified import under a CPP branch, is reported with its chain.
func TestMVPReachabilityTransitiveHit(t *testing.T) {
	root := writeTree(t, map[string]string{
		"UmbraVox.cabal": reachCabal,
		"app/Main.hs":    "module Main where\nimport A.B\n",
		"src/A/B.hs":     "module A.B where\n#ifdef X\nimport qualified A.VRF as V\n#endif\n",
		"src/A/VRF.hs":   "module A.VRF where\n",
	})
	problems, _, err := mvpReachabilityProblems(root, []string{"umbravox"}, reachExcluded)
	if err != nil || len(problems) != 1 || !strings.Contains(problems[0], "Main -> A.B -> A.VRF") {
		t.Fatalf("expected one chain problem, got %v err=%v", problems, err)
	}
}

// Fail closed: a listed module missing from the tree, and a shipped
// executable without a stanza, are problems.
func TestMVPReachabilityFailClosed(t *testing.T) {
	root := writeTree(t, map[string]string{
		"UmbraVox.cabal": reachCabal,
		"app/Main.hs":    "module Main where\nimport A.B\n",
		"src/A/B.hs":     "module A.B where\n",
	})
	problems, _, err := mvpReachabilityProblems(root, []string{"umbravox", "umbravox-headless"}, reachExcluded)
	if err != nil || len(problems) != 2 {
		t.Fatalf("expected stale-list and missing-stanza problems, got %v err=%v", problems, err)
	}
}
