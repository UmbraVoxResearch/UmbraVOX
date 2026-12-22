// SPDX-License-Identifier: Apache-2.0
package dist

import (
	"bufio"
	"crypto/sha256"
	"encoding/hex"
	"fmt"
	"os"
	"path/filepath"
	"strings"
)

// The C provenance registry, csrc/PROVENANCE.tsv (2026-12-15, TODO
// M36D.PROV): for every C and assembly source under csrc/, where it comes
// from and what it is for. `./uv check provenance` (package main) judges
// the registry against the tree; the package SBOM and the license bundle
// (review R08/R12) read it for the components a package holds. The
// registry says what is linked (roles runtime and link-probe); files
// compiled nowhere are not components.

// ProvenancePath is the registry's path relative to the repository root.
const ProvenancePath = "csrc/PROVENANCE.tsv"

// ProvenanceRow is one tab-separated row of the registry.
type ProvenanceRow struct {
	Path, Origin, Role, Primitive, Suite, Note string
	Line                                       int
}

// ProvenanceOrigins and ProvenanceRoles are the values the columns may hold.
var (
	ProvenanceOrigins = map[string]bool{"extracted": true, "adapter": true, "krmllib": true,
		"cryptogen": true, "hacl": true, "fiat": true, "pqclean": true, "mlkem-native": true, "monocypher": true,
		"own": true, "unverified": true}
	ProvenanceRoles = map[string]bool{"runtime": true, "link-probe": true, "test-oracle": true, "unused": true}
)

// ReadProvenance parses the registry. Malformed rows are problems, not
// silently skipped.
func ReadProvenance(root string) ([]ProvenanceRow, []string, error) {
	f, err := os.Open(filepath.Join(root, filepath.FromSlash(ProvenancePath)))
	if err != nil {
		return nil, nil, err
	}
	defer f.Close()
	var rows []ProvenanceRow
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
			problems = append(problems, fmt.Sprintf("%s:%d: %d columns, want 6 (tab-separated)", ProvenancePath, n, len(c)))
			continue
		}
		r := ProvenanceRow{c[0], c[1], c[2], c[3], c[4], c[5], n}
		problems = append(problems, r.problems()...)
		rows = append(rows, r)
	}
	return rows, problems, sc.Err()
}

// problems lists what is wrong with a well-shaped row.
func (r ProvenanceRow) problems() []string {
	var problems []string
	if !ProvenanceOrigins[r.Origin] {
		problems = append(problems, fmt.Sprintf("%s:%d: unknown origin %q", ProvenancePath, r.Line, r.Origin))
	}
	if !ProvenanceRoles[r.Role] {
		problems = append(problems, fmt.Sprintf("%s:%d: unknown role %q", ProvenancePath, r.Line, r.Role))
	}
	if r.Role == "unused" && strings.TrimSpace(r.Note) == "" {
		problems = append(problems, fmt.Sprintf("%s:%d: %s is unused without a note saying why", ProvenancePath, r.Line, r.Path))
	}
	return problems
}

// fileSHA256 is the SHA-256 of a file's bytes.
func fileSHA256(path string) (string, error) {
	data, err := os.ReadFile(path)
	if err != nil {
		return "", err
	}
	s := sha256.Sum256(data)
	return hex.EncodeToString(s[:]), nil
}
