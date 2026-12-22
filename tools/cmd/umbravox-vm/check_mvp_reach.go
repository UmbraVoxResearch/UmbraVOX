// SPDX-License-Identifier: Apache-2.0
package main

import (
	"bufio"
	"fmt"
	"os"
	"path/filepath"
	"regexp"
	"sort"
	"strings"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/log"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/repo"
)

// MVP reachability gate (TODO M36E.9, decision T14, 2026-12-15).
//
// The VRF follows the MVP (T14): nothing at runtime may call it until our own
// extraction exists (M36E.BF.17).  The gate computes the Haskell import
// closure of every executable the MVP ships (umbravox, umbravox-headless),
// starting from its main module as UmbraVox.cabal names it, over the
// executable's own source directory and the library's, and fails when the
// closure contains a module this file lists as unreachable.
//
// The scan is textual and over-approximates: every import line counts,
// whichever CPP branch holds it, so a module reachable in any profile is
// reported.  It fails closed: a shipped executable whose stanza or main
// module cannot be found, an empty closure, and a listed module that no
// longer exists in the tree (a rename would otherwise pass silently) are all
// failures.  The linked-symbol half (no VRF code in the built executables) is
// in scripts/check-isa-baseline.sh, which already inspects them.

// mvpShippedExecutables are the cabal executables of the MVP client.
var mvpShippedExecutables = []string{"umbravox", "umbravox-headless"}

// mvpUnreachableModules maps each module that no MVP executable may import,
// directly or transitively, to the decision that excludes it.
var mvpUnreachableModules = map[string]string{
	"UmbraVox.Crypto.VRF":               "T14: VRF follows the MVP (M36E.9, M36E.BF.17)",
	"UmbraVox.Crypto.Generated.VRF":     "T14: VRF follows the MVP (M36E.9, M36E.BF.17)",
	"UmbraVox.Crypto.Generated.FFI.VRF": "T14: VRF follows the MVP (M36E.9, M36E.BF.17)",
	// The variable-time Haskell references of the two curves are oracles only
	// since M36E.2/M36E.1 (D06-C): the runtime is HACL*.  StealthAddress and
	// Relay, which do point arithmetic with the Ed25519 reference, are kept
	// out through it.
	"UmbraVox.Crypto.Ed25519":    "D06-C M36E.1: the Ed25519 reference is an oracle; the runtime is Hacl_Ed25519",
	"UmbraVox.Crypto.Curve25519": "D06-C M36E.2: the X25519 reference is an oracle; the runtime is Hacl_Curve25519_51",
	// The hash, MAC and KEM references are oracles too (D06-C, TODO
	// M36D.PROV): the Noise handshake hash and the safety numbers called
	// the first three, and the ML-KEM key types lived in the ML-KEM
	// reference, until 2026-12-15.  Keccak, SHA-512 and HMAC are reached
	// only through these and so stay out with them.
	"UmbraVox.Crypto.SHA256": "D06-C: the SHA-256 reference is an oracle; the runtime is our extracted C",
	"UmbraVox.Crypto.HMAC":   "D06-C: the HMAC reference is an oracle; the runtime is Hacl_HMAC",
	"UmbraVox.Crypto.HKDF":   "D06-C: the HKDF reference is an oracle; the runtime is Hacl_HKDF",
	"UmbraVox.Crypto.MLKEM":  "D06-C T13: the ML-KEM-768 reference is an oracle; the runtime is mlkem-native",
	// The symmetric references were unreached but unguarded until
	// 2026-12-15 (M40.71b): AGENTS.md forbids wiring the pure-Haskell GCM
	// as a production fallback, and the AES and Poly1305 references carry
	// variable-time WARNING pragmas.
	"UmbraVox.Crypto.AES":      "T09: the AES reference is an oracle; the runtime AES-256-GCM is our extracted C",
	"UmbraVox.Crypto.GCM":      "T09: the pure-Haskell GCM is an oracle only, never a production fallback",
	"UmbraVox.Crypto.Poly1305": "D06-C: the Poly1305 reference is an oracle; the runtime is Hacl_AEAD_Chacha20Poly1305",
}

var hsImportRe = regexp.MustCompile(`^import\s+(?:\{-#\s*SOURCE\s*#-\}\s+)?(?:safe\s+)?(?:qualified\s+)?(?:"[^"]*"\s+)?([A-Z][A-Za-z0-9_']*(?:\.[A-Z][A-Za-z0-9_']*)*)`)

func checkMVPReachability() int {
	log.Info(tag, "Checking MVP reachability (no shipped executable imports a module excluded from the MVP)...")
	root, err := repo.Root()
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	problems, n, err := mvpReachabilityProblems(root, mvpShippedExecutables, mvpUnreachableModules)
	if err != nil {
		log.Fail(tag, "MVP reachability cannot be checked: "+err.Error())
		return 1
	}
	if len(problems) > 0 {
		for _, p := range problems {
			fmt.Fprintf(os.Stderr, "  %s\n", p)
		}
		log.Fail(tag, fmt.Sprintf("MVP reachability: %d problem(s)", len(problems)))
		return 1
	}
	log.OK(tag, fmt.Sprintf("MVP reachability: passed (%d executables, %d in-tree modules reached summed over them, %d excluded modules absent)",
		len(mvpShippedExecutables), n, len(mvpUnreachableModules)))
	return 0
}

// cabalStanza holds what the gate needs from one cabal component.
type cabalStanza struct {
	mainIs  string
	srcDirs []string
}

// parseCabalStanzas reads the library and executable stanzas of a cabal file:
// "library" and "executable <name>" map to their main-is and hs-source-dirs.
func parseCabalStanzas(path string) (map[string]cabalStanza, error) {
	f, err := os.Open(path)
	if err != nil {
		return nil, err
	}
	defer f.Close()
	out := map[string]cabalStanza{}
	cur := ""
	sc := bufio.NewScanner(f)
	for sc.Scan() {
		line := sc.Text()
		if line != "" && line[0] != ' ' && line[0] != '\t' {
			cur = cabalStanzaName(line)
			continue
		}
		if cur == "" {
			continue
		}
		st := out[cur]
		st.read(strings.TrimSpace(line))
		out[cur] = st
	}
	return out, sc.Err()
}

// cabalStanzaName names the stanza an unindented line opens, "" for any the
// gate does not read.
func cabalStanzaName(line string) string {
	fields := strings.Fields(line)
	if len(fields) == 1 && fields[0] == "library" {
		return "library"
	}
	if len(fields) == 2 && fields[0] == "executable" {
		return "executable " + fields[1]
	}
	return ""
}

// read takes what the gate needs from one trimmed line of a stanza.
func (st *cabalStanza) read(t string) {
	switch {
	case strings.HasPrefix(t, "main-is:"):
		st.mainIs = strings.TrimSpace(strings.TrimPrefix(t, "main-is:"))
	case strings.HasPrefix(t, "hs-source-dirs:"):
		st.srcDirs = append(st.srcDirs, strings.FieldsFunc(strings.TrimPrefix(t, "hs-source-dirs:"), func(r rune) bool { return r == ',' || r == ' ' || r == '\t' })...)
	}
}

// hsImports returns the modules a Haskell source file imports.
func hsImports(path string) ([]string, error) {
	data, err := os.ReadFile(path)
	if err != nil {
		return nil, err
	}
	var mods []string
	for _, line := range strings.Split(string(data), "\n") {
		if m := hsImportRe.FindStringSubmatch(line); m != nil {
			mods = append(mods, m[1])
		}
	}
	return mods, nil
}

// resolveModule finds the source file of a module in the search directories;
// "" means the module is not in the tree (a dependency package).
func resolveModule(root string, dirs []string, mod string) string {
	rel := strings.ReplaceAll(mod, ".", string(filepath.Separator)) + ".hs"
	for _, d := range dirs {
		p := filepath.Join(root, d, rel)
		if _, err := os.Stat(p); err == nil {
			return p
		}
	}
	return ""
}

// mvpReachabilityProblems returns one problem per excluded module reached
// (with the import chain that reaches it) and per fail-closed condition,
// plus the number of in-tree modules reached.
func mvpReachabilityProblems(root string, exes []string, excluded map[string]string) ([]string, int, error) {
	stanzas, err := parseCabalStanzas(filepath.Join(root, "UmbraVox.cabal"))
	if err != nil {
		return nil, 0, err
	}
	lib, ok := stanzas["library"]
	if !ok || len(lib.srcDirs) == 0 {
		return nil, 0, fmt.Errorf("UmbraVox.cabal: library stanza without hs-source-dirs")
	}
	problems := staleExclusions(root, lib.srcDirs, excluded)
	reached := map[string]bool{}
	for _, exe := range exes {
		parent, found, err := executableProblems(root, exe, stanzas["executable "+exe], lib.srcDirs, excluded)
		if err != nil {
			return nil, 0, err
		}
		problems = append(problems, found...)
		for mod := range parent {
			reached[exe+":"+mod] = true
		}
	}
	sort.Strings(problems)
	return problems, len(reached), nil
}

// executableProblems judges one shipped executable and returns its closure.
func executableProblems(root, exe string, st cabalStanza, libDirs []string, excluded map[string]string) (map[string]string, []string, error) {
	parent, problem, err := executableClosure(root, exe, st, libDirs)
	if err != nil {
		return nil, nil, err
	}
	if problem != "" {
		return nil, []string{problem}, nil
	}
	var problems []string
	if len(parent) < 2 {
		problems = append(problems, fmt.Sprintf("shipped executable %s: import closure is empty (nothing checked is not a pass)", exe))
	}
	return parent, append(problems, excludedReached(exe, parent, excluded)...), nil
}

// staleExclusions names the listed modules that are no longer in the tree.
func staleExclusions(root string, dirs []string, excluded map[string]string) []string {
	var problems []string
	for mod := range excluded {
		if resolveModule(root, dirs, mod) == "" {
			problems = append(problems, fmt.Sprintf("excluded module %s is not in the tree: update the gate's list (a stale list would pass silently)", mod))
		}
	}
	return problems
}

// executableClosure returns the import closure of one shipped executable, or
// the problem that keeps it from being walked.  A missing stanza is the zero
// value.
func executableClosure(root, exe string, st cabalStanza, libDirs []string) (map[string]string, string, error) {
	if st.mainIs == "" || len(st.srcDirs) == 0 {
		return nil, fmt.Sprintf("shipped executable %s: no stanza with main-is and hs-source-dirs in UmbraVox.cabal", exe), nil
	}
	mainPath := mainModulePath(root, st)
	if mainPath == "" {
		return nil, fmt.Sprintf("shipped executable %s: main module %s not found", exe, st.mainIs), nil
	}
	parent, err := importClosure(root, append(append([]string{}, st.srcDirs...), libDirs...), mainPath)
	return parent, "", err
}

func mainModulePath(root string, st cabalStanza) string {
	for _, d := range st.srcDirs {
		p := filepath.Join(root, d, st.mainIs)
		if _, err := os.Stat(p); err == nil {
			return p
		}
	}
	return ""
}

// importClosure walks the imports breadth first from the main module.  It
// maps every in-tree module reached to the one that first imported it.
func importClosure(root string, dirs []string, mainPath string) (map[string]string, error) {
	parent := map[string]string{"Main": ""}
	paths := map[string]string{"Main": mainPath}
	queue := []string{"Main"}
	for len(queue) > 0 {
		mod := queue[0]
		queue = queue[1:]
		imps, err := hsImports(paths[mod])
		if err != nil {
			return nil, err
		}
		for _, imp := range imps {
			if _, seen := parent[imp]; seen {
				continue
			}
			p := resolveModule(root, dirs, imp)
			if p == "" {
				continue
			}
			parent[imp] = mod
			paths[imp] = p
			queue = append(queue, imp)
		}
	}
	return parent, nil
}

// excludedReached reports each excluded module of a closure with its chain.
func excludedReached(exe string, parent map[string]string, excluded map[string]string) []string {
	var hits []string
	for mod := range parent {
		if _, bad := excluded[mod]; bad {
			hits = append(hits, mod)
		}
	}
	sort.Strings(hits)
	var problems []string
	for _, mod := range hits {
		chain := []string{mod}
		for p := parent[mod]; p != ""; p = parent[p] {
			chain = append([]string{p}, chain...)
		}
		problems = append(problems, fmt.Sprintf("%s reaches %s (%s): %s", exe, mod, excluded[mod], strings.Join(chain, " -> ")))
	}
	return problems
}
