// SPDX-License-Identifier: Apache-2.0
package main

import (
	"crypto/sha256"
	"encoding/hex"
	"fmt"
	"io/fs"
	"os"
	"path/filepath"
	"sort"
	"strings"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/dist"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/log"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/repo"
)

// Provenance gate (2026-12-15, TODO M36D.PROV).  csrc/PROVENANCE.tsv states,
// for every C and assembly source under csrc/, where it comes from and what
// it is for.  The gate fails closed on any disagreement between that
// registry and the tree, so a primitive switch that leaves a file
// unaccounted for, a stale role, an unlisted extraction or a missing test,
// ISA rule or assurance entry is caught by `./uv check`, not by a reader.

// The registry itself (rows, origins, roles, parser) lives in
// tools/pkg/dist, which the package SBOM and the license bundle read it
// through (review R08/R12); this gate judges it against the tree.
type provRow = dist.ProvenanceRow

const provenancePath = dist.ProvenancePath

var (
	provOrigins = dist.ProvenanceOrigins
	provRoles   = dist.ProvenanceRoles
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

// readProvenance parses the registry (tools/pkg/dist).  Malformed rows
// are problems, not silently skipped.
func readProvenance(root string) ([]provRow, []string, error) {
	return dist.ReadProvenance(root)
}

// cabalSources returns the csrc paths listed in the c-sources and
// asm-sources fields of the library stanza of UmbraVox.cabal (any
// conditional block inside it), and those listed in any other stanza.
// Comment lines are ignored: a path named in a comment is not compiled.
func cabalSources(cabal string) (library, other map[string]bool) {
	library, other = map[string]bool{}, map[string]bool{}
	var scan cabalScan
	for _, raw := range strings.Split(cabal, "\n") {
		value := scan.sourceValue(raw)
		into := other
		if scan.section == "library" {
			into = library
		}
		for _, p := range strings.FieldsFunc(value, func(r rune) bool { return r == ' ' || r == ',' }) {
			// csrc/ and the vendored oracle trees (contrib/), which test
			// stanzas compile from where they are vendored.
			if strings.HasPrefix(p, "csrc/") || strings.HasPrefix(p, "contrib/") {
				into[p] = true
			}
		}
	}
	return library, other
}

// cabalScan is the position in a cabal file read line by line.
type cabalScan struct {
	section     string // the first word of the stanza
	inField     bool   // inside a c-sources or asm-sources field
	fieldIndent int
}

// sourceValue returns the part of a line that belongs to a c-sources or
// asm-sources field, "" for any other line.
func (s *cabalScan) sourceValue(raw string) string {
	trimmed := strings.TrimSpace(raw)
	indent := len(raw) - len(strings.TrimLeft(raw, " \t"))
	if trimmed == "" || strings.HasPrefix(trimmed, "--") {
		return ""
	}
	if indent == 0 {
		s.section = strings.Fields(trimmed)[0]
		s.inField = false
		return ""
	}
	return s.fieldValue(trimmed, indent)
}

// fieldValue reads an indented line: a field name, or a value line.
func (s *cabalScan) fieldValue(trimmed string, indent int) string {
	if name, value, ok := cabalField(trimmed); ok {
		s.inField = name == "c-sources" || name == "asm-sources"
		s.fieldIndent = indent
		trimmed = value
	} else if indent <= s.fieldIndent {
		s.inField = false
	}
	if !s.inField {
		return ""
	}
	return trimmed
}

// cabalField splits a "name: value" line; a colon after a slash or a space
// opens no field.
func cabalField(trimmed string) (name, value string, ok bool) {
	i := strings.Index(trimmed, ":")
	if i <= 0 || strings.ContainsAny(trimmed[:i], "/ ") {
		return "", "", false
	}
	return strings.ToLower(trimmed[:i]), strings.TrimSpace(trimmed[i+1:]), true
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

// provInputs is what the registry rows are judged against.
type provInputs struct {
	root               string
	library, other     map[string]bool // cabalSources
	manifest           map[string]string
	mainHs, isa        string
	matrix             string
	tree, oracleSuites map[string]bool
}

func provenanceProblems(root string) ([]string, error) {
	rows, problems, err := readProvenance(root)
	if err != nil {
		return nil, err
	}
	in, err := loadProvInputs(root)
	if err != nil {
		return nil, err
	}
	in.oracleSuites = oracleSuiteNames(rows)
	seen := map[string]int{}
	for _, r := range rows {
		if prev, dup := seen[r.Path]; dup {
			problems = append(problems, fmt.Sprintf("%s:%d: %s already registered at line %d", provenancePath, r.Line, r.Path, prev))
			continue
		}
		seen[r.Path] = r.Line
		problems = append(problems, in.rowProblems(r)...)
	}
	problems = append(problems, in.unregistered(seen)...)
	problems = append(problems, in.compiledProblems(seen)...)
	return appendVendorProblems(problems, root, rows)
}

func loadProvInputs(root string) (*provInputs, error) {
	cabalData, err := os.ReadFile(filepath.Join(root, "UmbraVox.cabal"))
	if err != nil {
		return nil, err
	}
	in := &provInputs{root: root}
	in.library, in.other = cabalSources(string(cabalData))
	if in.manifest, err = manifestHashes(root); err != nil {
		return nil, err
	}
	for _, f := range []struct {
		rel  string
		into *string
	}{
		{"test/Main.hs", &in.mainHs},
		{"scripts/check-isa-baseline.sh", &in.isa},
		{"doc/assurance-matrix.md", &in.matrix},
	} {
		b, err := os.ReadFile(filepath.Join(root, f.rel))
		if err != nil {
			return nil, err
		}
		*f.into = string(b)
	}
	if in.tree, err = csrcSources(root); err != nil {
		return nil, err
	}
	return in, nil
}

// csrcSources lists every C and assembly source under csrc/.
func csrcSources(root string) (map[string]bool, error) {
	tree := map[string]bool{}
	err := filepath.WalkDir(filepath.Join(root, "csrc"), func(p string, d fs.DirEntry, err error) error {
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
	return tree, nil
}

// oracleSuiteNames returns the suites that compile a third-party oracle (a
// test-oracle row names them).
func oracleSuiteNames(rows []provRow) map[string]bool {
	suites := map[string]bool{}
	for _, r := range rows {
		if r.Role == "test-oracle" && r.Suite != "-" {
			suites[r.Suite] = true
		}
	}
	return suites
}

// inTree reports whether a path is a csrc source or a vendored oracle file.
func (in *provInputs) inTree(path string) bool {
	return in.tree[path] || (strings.HasPrefix(path, "contrib/") && fileExists(filepath.Join(in.root, path)))
}

// rowProblems judges the first row of a path.
func (in *provInputs) rowProblems(r provRow) []string {
	if !in.inTree(r.Path) {
		return []string{fmt.Sprintf("%s:%d: %s is registered but not in the tree", provenancePath, r.Line, r.Path)}
	}
	problems := in.roleProblems(r)
	if r.Origin == "extracted" {
		problems = append(problems, in.extractedHashProblems(r)...)
	}
	if extractedRuntime(r) {
		problems = append(problems, in.extractedEvidenceProblems(r)...)
	}
	return append(problems, in.suiteProblems(r)...)
}

// roleProblems judges a row's role against what UmbraVox.cabal compiles.
func (in *provInputs) roleProblems(r provRow) []string {
	var problems []string
	if strings.HasPrefix(r.Path, "contrib/") && r.Role != "test-oracle" {
		problems = append(problems, fmt.Sprintf("%s:%d: %s is a vendored oracle tree file: its role must be test-oracle (third-party C is never runtime)", provenancePath, r.Line, r.Path))
	}
	return append(problems, in.compiledAsRoleProblems(r)...)
}

// compiledAsRoleProblems: each role says which stanzas compile the file.
func (in *provInputs) compiledAsRoleProblems(r provRow) []string {
	inLib := in.library[r.Path]
	switch r.Role {
	case "runtime", "link-probe":
		if !inLib {
			return []string{fmt.Sprintf("%s:%d: %s has role %s but is not in the library's c-sources/asm-sources", provenancePath, r.Line, r.Path, r.Role)}
		}
	case "test-oracle":
		return in.testOracleProblems(r)
	case "unused":
		if inLib || in.other[r.Path] {
			return []string{fmt.Sprintf("%s:%d: %s has role unused but UmbraVox.cabal compiles it", provenancePath, r.Line, r.Path)}
		}
	}
	return nil
}

// testOracleProblems: third-party or oracle C for tests is compiled by a test
// stanza, never by the library that the shipped executables link.
func (in *provInputs) testOracleProblems(r provRow) []string {
	var problems []string
	if in.library[r.Path] {
		problems = append(problems, fmt.Sprintf("%s:%d: %s has role test-oracle but the library compiles it (an oracle must never reach the shipped executables)", provenancePath, r.Line, r.Path))
	}
	if !in.other[r.Path] {
		problems = append(problems, fmt.Sprintf("%s:%d: %s has role test-oracle but no test stanza compiles it", provenancePath, r.Line, r.Path))
	}
	if r.Suite == "-" {
		problems = append(problems, fmt.Sprintf("%s:%d: %s has role test-oracle but names no suite that uses it", provenancePath, r.Line, r.Path))
	}
	return problems
}

// extractedHashProblems compares an extracted file with MANIFEST.txt.
func (in *provInputs) extractedHashProblems(r provRow) []string {
	want, ok := in.manifest[strings.TrimPrefix(r.Path, "csrc/extracted/")]
	got, err := fileSHA256(filepath.Join(in.root, r.Path))
	switch {
	case err != nil:
		return []string{fmt.Sprintf("%s: cannot hash: %v", r.Path, err)}
	case !ok:
		return []string{fmt.Sprintf("%s: extracted but not listed in csrc/extracted/MANIFEST.txt", r.Path)}
	case want != got:
		return []string{fmt.Sprintf("%s: sha256 %s differs from MANIFEST.txt %s (hand edit or stale extraction)", r.Path, got[:16], want[:16])}
	}
	return nil
}

func extractedRuntime(r provRow) bool { return r.Origin == "extracted" && r.Role == "runtime" }

func (in *provInputs) suiteRegistered(suite string) bool {
	return strings.Contains(in.mainHs, `Suite "`+suite+`"`)
}

// extractedEvidenceProblems: runtime extracted C has its suite, ISA rule and
// assurance entry.
func (in *provInputs) extractedEvidenceProblems(r provRow) []string {
	var problems []string
	obj := strings.TrimSuffix(r.Path, ".c") + ".o"
	if r.Suite == "-" || !in.suiteRegistered(r.Suite) {
		problems = append(problems, fmt.Sprintf("%s: runtime extracted C needs its test suite registered in test/Main.hs (suite column: %q)", r.Path, r.Suite))
	}
	if !strings.Contains(in.isa, obj) {
		problems = append(problems, fmt.Sprintf("%s: runtime extracted C has no rule for %s in scripts/check-isa-baseline.sh", r.Path, obj))
	}
	if !strings.Contains(in.matrix, filepath.Base(r.Path)) {
		problems = append(problems, fmt.Sprintf("%s: runtime extracted C has no entry naming it in doc/assurance-matrix.md", r.Path))
	}
	return problems
}

// suiteProblems judges the suite column: the oracle rule of D06-C, and that
// a named suite exists (extracted runtime rows: extractedEvidenceProblems).
func (in *provInputs) suiteProblems(r provRow) []string {
	var problems []string
	// Owner decision D06-C condition C3 (M36E.4): third-party runtime C of
	// a primitive (HACL*, mlkem-native) is accepted only with a registered
	// suite that compares it with an independent oracle, that is a suite a
	// test-oracle row of this registry names.
	if upstreamRuntime(r) && !in.oracleSuites[r.Suite] {
		problems = append(problems, fmt.Sprintf("%s:%d: %s is %s runtime C of %s but its suite %q compiles no third-party oracle (D06-C C3: name the suite that compares it with a test-oracle row's code)", provenancePath, r.Line, r.Path, r.Origin, r.Primitive, r.Suite))
	}
	if !extractedRuntime(r) && r.Suite != "-" && !in.suiteRegistered(r.Suite) {
		problems = append(problems, fmt.Sprintf("%s:%d: suite %q is not registered in test/Main.hs", provenancePath, r.Line, r.Suite))
	}
	return problems
}

// unregistered names the csrc sources without a row.
func (in *provInputs) unregistered(seen map[string]int) []string {
	var missing []string
	for p := range in.tree {
		if _, ok := seen[p]; !ok {
			missing = append(missing, p)
		}
	}
	sort.Strings(missing)
	var problems []string
	for _, p := range missing {
		problems = append(problems, fmt.Sprintf("%s is not registered in %s", p, provenancePath))
	}
	return problems
}

// compiledProblems: everything the cabal file compiles is in the tree and
// registered.
func (in *provInputs) compiledProblems(seen map[string]int) []string {
	var compiled []string
	for p := range in.library {
		compiled = append(compiled, p)
	}
	for p := range in.other {
		compiled = append(compiled, p)
	}
	sort.Strings(compiled)
	var problems []string
	for _, p := range compiled {
		if _, ok := seen[p]; !ok && !strings.HasPrefix(p, "csrc/") {
			// csrc files are caught by the one-row-per-file rule above.
			problems = append(problems, fmt.Sprintf("UmbraVox.cabal compiles %s, which has no row in %s", p, provenancePath))
		}
		if !in.inTree(p) {
			problems = append(problems, fmt.Sprintf("UmbraVox.cabal compiles %s, which is not in the tree", p))
		}
	}
	return problems
}

// appendVendorProblems adds what the vendored-source and ledger checks find.
func appendVendorProblems(problems []string, root string, rows []provRow) ([]string, error) {
	for _, check := range []func(string, []provRow) ([]string, error){
		haclVendorProblems, mlkemVendorProblems, fiatVendorProblems, upstreamLedgerProblems,
	} {
		found, err := check(root, rows)
		if err != nil {
			return nil, err
		}
		problems = append(problems, found...)
	}
	return problems, nil
}

func fileExists(path string) bool {
	st, err := os.Stat(path)
	return err == nil && st.Mode().IsRegular()
}
