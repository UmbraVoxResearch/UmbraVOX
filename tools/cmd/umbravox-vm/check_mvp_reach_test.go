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

// Every fail-closed condition of an executable, and the order of the report.
func TestMVPReachabilityExecutableProblems(t *testing.T) {
	root := writeTree(t, map[string]string{
		"UmbraVox.cabal": "library\n  hs-source-dirs: src, lib\nexecutable nomain\n  main-is: No.hs\n  hs-source-dirs: app\n" +
			"executable alone\n  main-is: Alone.hs\n  hs-source-dirs: app\nexecutable two\n  main-is:  Two.hs\n  hs-source-dirs: x\tapp\n",
		"app/Alone.hs": "module Main where\nimport Data.List\n",
		"app/Two.hs":   "import {-# SOURCE #-} qualified \"pkg\" A.VRF\nimport safe B\nimport B\n",
		"lib/B.hs":     "import A.VRF\nimport A.Z\n",
		"src/A/VRF.hs": "",
		"src/A/Z.hs":   "",
	})
	excluded := map[string]string{"A.VRF": "T14", "A.Z": "why", "A.Gone": "old"}
	problems, n, err := mvpReachabilityProblems(root, []string{"two", "nomain", "alone", "none"}, excluded)
	checkProblems(t, problems, err, []string{
		"excluded module A.Gone is not in the tree: update the gate's list (a stale list would pass silently)",
		"shipped executable alone: import closure is empty (nothing checked is not a pass)",
		"shipped executable nomain: main module No.hs not found",
		"shipped executable none: no stanza with main-is and hs-source-dirs in UmbraVox.cabal",
		"two reaches A.VRF (T14): Main -> A.VRF",
		"two reaches A.Z (why): Main -> B -> A.Z",
	})
	if n != 5 {
		t.Errorf("reached %d, want 5", n)
	}
}

func TestMVPReachabilityUnreadable(t *testing.T) {
	for _, cabal := range []string{"", "library\n  exposed-modules: A\n"} {
		root := writeTree(t, map[string]string{"UmbraVox.cabal": cabal})
		if _, _, err := mvpReachabilityProblems(root, nil, nil); err == nil {
			t.Errorf("cabal %q: no error", cabal)
		}
	}
	if _, _, err := mvpReachabilityProblems(t.TempDir(), nil, nil); err == nil {
		t.Error("no cabal file: no error")
	}
}
