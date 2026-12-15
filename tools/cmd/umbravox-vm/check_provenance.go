// SPDX-License-Identifier: Apache-2.0
package main

import (
	"bufio"
	"crypto/sha256"
	"encoding/hex"
	"fmt"
	"io/fs"
	"os"
	"path/filepath"
	"sort"
	"strings"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/log"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/repo"
)

// Provenance gate (2026-12-15, TODO M36D.PROV).  csrc/PROVENANCE.tsv states,
// for every C and assembly source under csrc/, where it comes from and what
// it is for.  The gate fails closed on any disagreement between that
// registry and the tree, so a primitive switch that leaves a file
// unaccounted for, a stale role, an unlisted extraction or a missing test,
// ISA rule or assurance entry is caught by `./uv check`, not by a reader.

const provenancePath = "csrc/PROVENANCE.tsv"

type provRow struct {
	Path, Origin, Role, Primitive, Suite, Note string
	Line                                       int
}

var (
	provOrigins = map[string]bool{"extracted": true, "adapter": true, "krmllib": true,
		"cryptogen": true, "hacl": true, "fiat": true, "pqclean": true, "mlkem-native": true, "monocypher": true,
		"own": true, "unverified": true}
	provRoles = map[string]bool{"runtime": true, "link-probe": true, "test-oracle": true, "unused": true}
)

func checkProvenance() int {
	log.Info(tag, "Checking C provenance (csrc/PROVENANCE.tsv against the tree, the cabal file and the evidence)...")
	root, err := repo.Root()
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	problems, err := provenanceProblems(root)
	if err != nil {
		log.Fail(tag, "Provenance check cannot be performed: "+err.Error())
		return 1
	}
	if len(problems) > 0 {
		for _, p := range problems {
			fmt.Fprintf(os.Stderr, "  %s\n", p)
		}
		log.Fail(tag, fmt.Sprintf("Provenance: %d problem(s); fix the tree or %s (never by deleting a row's requirement)", len(problems), provenancePath))
		return 1
	}
	log.OK(tag, "Provenance: passed (every csrc source registered; roles match the cabal file; extracted C matches its MANIFEST and has its suite, ISA rule and assurance entry; every HACL*/mlkem-native runtime primitive names a suite with an independent oracle; csrc/hacl is HACL* 504c298 plus documented changes; csrc/mlkem-native/mlkem is mlkem-native d2cae2be unmodified; csrc/fiat is fiat-crypto v0.1.6 as pinned)")
	return 0
}

// readProvenance parses the registry.  Malformed rows are problems, not
// silently skipped.
func readProvenance(root string) ([]provRow, []string, error) {
	f, err := os.Open(filepath.Join(root, provenancePath))
	if err != nil {
		return nil, nil, err
	}
	defer f.Close()
	var rows []provRow
	var problems []string
	sc := bufio.NewScanner(f)
	n := 0
	for sc.Scan() {
		n++
		line := sc.Text()
		if strings.TrimSpace(line) == "" || strings.HasPrefix(line, "#") {
			continue
		}
		c := strings.Split(line, "\t")
		if len(c) != 6 {
			problems = append(problems, fmt.Sprintf("%s:%d: %d columns, want 6 (tab-separated)", provenancePath, n, len(c)))
			continue
		}
		r := provRow{c[0], c[1], c[2], c[3], c[4], c[5], n}
		if !provOrigins[r.Origin] {
			problems = append(problems, fmt.Sprintf("%s:%d: unknown origin %q", provenancePath, n, r.Origin))
		}
		if !provRoles[r.Role] {
			problems = append(problems, fmt.Sprintf("%s:%d: unknown role %q", provenancePath, n, r.Role))
		}
		if r.Role == "unused" && strings.TrimSpace(r.Note) == "" {
			problems = append(problems, fmt.Sprintf("%s:%d: %s is unused without a note saying why", provenancePath, n, r.Path))
		}
		rows = append(rows, r)
	}
	return rows, problems, sc.Err()
}

// cabalSources returns the csrc paths listed in the c-sources and
// asm-sources fields of the library stanza of UmbraVox.cabal (any
// conditional block inside it), and those listed in any other stanza.
// Comment lines are ignored: a path named in a comment is not compiled.
func cabalSources(cabal string) (library, other map[string]bool) {
	library, other = map[string]bool{}, map[string]bool{}
	section := ""
	inField := false
	fieldIndent := 0
	for _, raw := range strings.Split(cabal, "\n") {
		trimmed := strings.TrimSpace(raw)
		indent := len(raw) - len(strings.TrimLeft(raw, " \t"))
		if trimmed == "" || strings.HasPrefix(trimmed, "--") {
			continue
		}
		if indent == 0 {
			section = strings.Fields(trimmed)[0]
			inField = false
			continue
		}
		if i := strings.Index(trimmed, ":"); i > 0 && !strings.Contains(trimmed[:i], "/") && !strings.Contains(trimmed[:i], " ") {
			name := strings.ToLower(trimmed[:i])
			inField = name == "c-sources" || name == "asm-sources"
			fieldIndent = indent
			trimmed = strings.TrimSpace(trimmed[i+1:])
			if !inField || trimmed == "" {
				continue
			}
		} else if inField && indent <= fieldIndent {
			inField = false
		}
		if !inField {
			continue
		}
		for _, p := range strings.FieldsFunc(trimmed, func(r rune) bool { return r == ' ' || r == ',' }) {
			// csrc/ and the vendored oracle trees (contrib/), which test
			// stanzas compile from where they are vendored.
			if !strings.HasPrefix(p, "csrc/") && !strings.HasPrefix(p, "contrib/") {
				continue
			}
			if section == "library" {
				library[p] = true
			} else {
				other[p] = true
			}
		}
	}
	return library, other
}

// manifestHashes reads "<sha256>  <file>" lines of csrc/extracted/MANIFEST.txt.
func manifestHashes(root string) (map[string]string, error) {
	data, err := os.ReadFile(filepath.Join(root, "csrc", "extracted", "MANIFEST.txt"))
	if err != nil {
		return nil, err
	}
	m := map[string]string{}
	for _, l := range strings.Split(string(data), "\n") {
		f := strings.Fields(l)
		if len(f) == 2 && len(f[0]) == 64 && !strings.HasPrefix(l, "#") {
			m[f[1]] = f[0]
		}
	}
	return m, nil
}

func fileSHA256(path string) (string, error) {
	data, err := os.ReadFile(path)
	if err != nil {
		return "", err
	}
	s := sha256.Sum256(data)
	return hex.EncodeToString(s[:]), nil
}

func provenanceProblems(root string) ([]string, error) {
	rows, problems, err := readProvenance(root)
	if err != nil {
		return nil, err
	}
	cabalData, err := os.ReadFile(filepath.Join(root, "UmbraVox.cabal"))
	if err != nil {
		return nil, err
	}
	library, other := cabalSources(string(cabalData))
	manifest, err := manifestHashes(root)
	if err != nil {
		return nil, err
	}
	read := func(rel string) (string, error) {
		b, err := os.ReadFile(filepath.Join(root, rel))
		return string(b), err
	}
	mainHs, err := read("test/Main.hs")
	if err != nil {
		return nil, err
	}
	isa, err := read("scripts/check-isa-baseline.sh")
	if err != nil {
		return nil, err
	}
	matrix, err := read("doc/assurance-matrix.md")
	if err != nil {
		return nil, err
	}

	// Every C/asm source in the tree has exactly one row.
	tree := map[string]bool{}
	err = filepath.WalkDir(filepath.Join(root, "csrc"), func(p string, d fs.DirEntry, err error) error {
		if err != nil {
			return err
		}
		if d.IsDir() {
			return nil
		}
		ext := filepath.Ext(p)
		if ext == ".c" || ext == ".S" || ext == ".s" {
			rel, _ := filepath.Rel(root, p)
			tree[filepath.ToSlash(rel)] = true
		}
		return nil
	})
	if err != nil {
		return nil, err
	}
	// Suites that compile a third-party oracle (a test-oracle row names them).
	oracleSuites := map[string]bool{}
	for _, r := range rows {
		if r.Role == "test-oracle" && r.Suite != "-" {
			oracleSuites[r.Suite] = true
		}
	}
	seen := map[string]int{}
	for _, r := range rows {
		if prev, dup := seen[r.Path]; dup {
			problems = append(problems, fmt.Sprintf("%s:%d: %s already registered at line %d", provenancePath, r.Line, r.Path, prev))
			continue
		}
		seen[r.Path] = r.Line
		if !tree[r.Path] && !(strings.HasPrefix(r.Path, "contrib/") && fileExists(filepath.Join(root, r.Path))) {
			problems = append(problems, fmt.Sprintf("%s:%d: %s is registered but not in the tree", provenancePath, r.Line, r.Path))
			continue
		}
		inLib := library[r.Path]
		if strings.HasPrefix(r.Path, "contrib/") && r.Role != "test-oracle" {
			problems = append(problems, fmt.Sprintf("%s:%d: %s is a vendored oracle tree file: its role must be test-oracle (third-party C is never runtime)", provenancePath, r.Line, r.Path))
		}
		switch r.Role {
		case "runtime", "link-probe":
			if !inLib {
				problems = append(problems, fmt.Sprintf("%s:%d: %s has role %s but is not in the library's c-sources/asm-sources", provenancePath, r.Line, r.Path, r.Role))
			}
		case "test-oracle":
			// Third-party or oracle C for tests: compiled by a test stanza,
			// never by the library that the shipped executables link.
			if inLib {
				problems = append(problems, fmt.Sprintf("%s:%d: %s has role test-oracle but the library compiles it (an oracle must never reach the shipped executables)", provenancePath, r.Line, r.Path))
			}
			if !other[r.Path] {
				problems = append(problems, fmt.Sprintf("%s:%d: %s has role test-oracle but no test stanza compiles it", provenancePath, r.Line, r.Path))
			}
			if r.Suite == "-" {
				problems = append(problems, fmt.Sprintf("%s:%d: %s has role test-oracle but names no suite that uses it", provenancePath, r.Line, r.Path))
			}
		case "unused":
			if inLib || other[r.Path] {
				problems = append(problems, fmt.Sprintf("%s:%d: %s has role unused but UmbraVox.cabal compiles it", provenancePath, r.Line, r.Path))
			}
		}
		if r.Origin == "extracted" {
			base := strings.TrimPrefix(r.Path, "csrc/extracted/")
			want, ok := manifest[base]
			got, herr := fileSHA256(filepath.Join(root, r.Path))
			switch {
			case herr != nil:
				problems = append(problems, fmt.Sprintf("%s: cannot hash: %v", r.Path, herr))
			case !ok:
				problems = append(problems, fmt.Sprintf("%s: extracted but not listed in csrc/extracted/MANIFEST.txt", r.Path))
			case want != got:
				problems = append(problems, fmt.Sprintf("%s: sha256 %s differs from MANIFEST.txt %s (hand edit or stale extraction)", r.Path, got[:16], want[:16]))
			}
		}
		if r.Origin == "extracted" && r.Role == "runtime" {
			obj := strings.TrimSuffix(r.Path, ".c") + ".o"
			if r.Suite == "-" || !strings.Contains(mainHs, `Suite "`+r.Suite+`"`) {
				problems = append(problems, fmt.Sprintf("%s: runtime extracted C needs its test suite registered in test/Main.hs (suite column: %q)", r.Path, r.Suite))
			}
			if !strings.Contains(isa, obj) {
				problems = append(problems, fmt.Sprintf("%s: runtime extracted C has no rule for %s in scripts/check-isa-baseline.sh", r.Path, obj))
			}
			if !strings.Contains(matrix, filepath.Base(r.Path)) {
				problems = append(problems, fmt.Sprintf("%s: runtime extracted C has no entry naming it in doc/assurance-matrix.md", r.Path))
			}
		}
		// Owner decision D06-C condition C3 (M36E.4): third-party runtime C of
		// a primitive (HACL*, mlkem-native) is accepted only with a registered
		// suite that compares it with an independent oracle, that is a suite a
		// test-oracle row of this registry names.
		if (r.Origin == "hacl" || r.Origin == "mlkem-native") && r.Role == "runtime" && r.Primitive != "-" && !oracleSuites[r.Suite] {
			problems = append(problems, fmt.Sprintf("%s:%d: %s is %s runtime C of %s but its suite %q compiles no third-party oracle (D06-C C3: name the suite that compares it with a test-oracle row's code)", provenancePath, r.Line, r.Path, r.Origin, r.Primitive, r.Suite))
		}
		if !(r.Origin == "extracted" && r.Role == "runtime") && r.Suite != "-" && !strings.Contains(mainHs, `Suite "`+r.Suite+`"`) {
			problems = append(problems, fmt.Sprintf("%s:%d: suite %q is not registered in test/Main.hs", provenancePath, r.Line, r.Suite))
		}
	}
	var missing []string
	for p := range tree {
		if _, ok := seen[p]; !ok {
			missing = append(missing, p)
		}
	}
	sort.Strings(missing)
	for _, p := range missing {
		problems = append(problems, fmt.Sprintf("%s is not registered in %s", p, provenancePath))
	}
	// Everything the cabal file compiles is in the tree and registered.
	var compiled []string
	for p := range library {
		compiled = append(compiled, p)
	}
	for p := range other {
		compiled = append(compiled, p)
	}
	sort.Strings(compiled)
	for _, p := range compiled {
		if _, ok := seen[p]; !ok && !strings.HasPrefix(p, "csrc/") {
			// csrc files are caught by the one-row-per-file rule above.
			problems = append(problems, fmt.Sprintf("UmbraVox.cabal compiles %s, which has no row in %s", p, provenancePath))
		}
		if !tree[p] && !(strings.HasPrefix(p, "contrib/") && fileExists(filepath.Join(root, p))) {
			problems = append(problems, fmt.Sprintf("UmbraVox.cabal compiles %s, which is not in the tree", p))
		}
	}
	vendor, err := haclVendorProblems(root, rows)
	if err != nil {
		return nil, err
	}
	problems = append(problems, vendor...)
	mlkem, err := mlkemVendorProblems(root, rows)
	if err != nil {
		return nil, err
	}
	problems = append(problems, mlkem...)
	fiat, err := fiatVendorProblems(root, rows)
	if err != nil {
		return nil, err
	}
	problems = append(problems, fiat...)
	upstream, err := upstreamLedgerProblems(root, rows)
	if err != nil {
		return nil, err
	}
	problems = append(problems, upstream...)
	return problems, nil
}

func fileExists(path string) bool {
	st, err := os.Stat(path)
	return err == nil && st.Mode().IsRegular()
}
