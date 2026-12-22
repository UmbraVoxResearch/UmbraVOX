// SPDX-License-Identifier: Apache-2.0
package main

import (
	"fmt"
	"io/fs"
	"os"
	"path/filepath"
	"sort"
	"strings"
)

// Vendored HACL* check (2026-12-15, TODO M36D.PROV), part of the provenance
// gate.  csrc/hacl/ was copied from HACL* commit 504c298, dist/gcc-compatible,
// whose tree is tracked at contrib/oracles/src/hacl-star.  Files labelled
// upstream were found that were not upstream output, and edits beyond the
// documented ones were found in vendored headers.  So every file under
// csrc/hacl (documentation excepted) must be one of:
//
//   - the upstream file plus inserted lines that are comments or blank lines
//     (the AVX2 include pair umbravox_avx2_begin.h/_end.h was also allowed
//     until M36E.3 removed the three units that used it);
//   - listed in the "Local modifications" table of csrc/hacl/README.md, which
//     says what differs and why; a listed file identical to upstream is a
//     stale entry;
//   - a C file registered in csrc/PROVENANCE.tsv with origin "own".
//
// A row with origin "hacl" must name a file that exists upstream.

const (
	haclDir      = "csrc/hacl"
	haclUpstream = "contrib/oracles/src/hacl-star/dist/gcc-compatible"
	haclReadme   = "csrc/hacl/README.md"
	haclModsHead = "## Local modifications to vendored sources"
)

// haclListedModifications returns the paths (relative to csrc/hacl) in the
// first column of the README's local-modifications table.
func haclListedModifications(readme string) (map[string]bool, bool) {
	listed := map[string]bool{}
	in, found := false, false
	for _, line := range strings.Split(readme, "\n") {
		if strings.HasPrefix(line, "## ") {
			in = strings.HasPrefix(line, haclModsHead)
			found = found || in
			continue
		}
		if !in || !strings.HasPrefix(line, "| `") {
			continue
		}
		cell := strings.TrimPrefix(line, "| `")
		if i := strings.Index(cell, "`"); i > 0 {
			listed[cell[:i]] = true
		}
	}
	return listed, found
}

// haclCommentLine reports whether a line (outside or opening a block
// comment) is a comment or blank line; inBlock tracks a /* ... */ block.
func haclAllowedInsertion(line string, inBlock *bool) bool {
	t := strings.TrimSpace(line)
	if *inBlock {
		if strings.Contains(t, "*/") {
			*inBlock = false
		}
		return true
	}
	switch {
	case t == "":
		return true
	case strings.HasPrefix(t, "//"):
		return true
	case strings.HasPrefix(t, "/*"):
		if !strings.Contains(t[2:], "*/") {
			*inBlock = true
		}
		return true
	}
	return false
}

// haclUpstreamPlusInsertions reports whether ours is upstream with only
// allowed lines inserted: every upstream line appears in ours, in order, and
// every other line of ours is an allowed insertion.  Returns the first line
// (1-based) of ours that breaks this, or the first upstream line missing.
func haclUpstreamPlusInsertions(ours, up string) (bool, string) {
	o := strings.Split(ours, "\n")
	u := strings.Split(up, "\n")
	j := 0
	inBlock := false
	for i, line := range o {
		if j < len(u) && line == u[j] {
			j++
			continue
		}
		if !haclAllowedInsertion(line, &inBlock) {
			return false, fmt.Sprintf("line %d differs from upstream and is not an inserted comment or blank line", i+1)
		}
	}
	if j < len(u) {
		return false, fmt.Sprintf("upstream line %d (%q) is missing", j+1, strings.TrimSpace(u[j]))
	}
	return true, ""
}

func haclVendorProblems(root string, rows []provRow) ([]string, error) {
	listed, err := haclReadmeListing(root)
	if err != nil {
		return nil, err
	}
	if _, err := os.Stat(filepath.Join(root, haclUpstream)); err != nil {
		return nil, fmt.Errorf("upstream HACL* tree %s: %v", haclUpstream, err)
	}
	origin := map[string]string{}
	for _, r := range rows {
		origin[r.Path] = r.Origin
	}
	files, err := haclVendoredFiles(root)
	if err != nil {
		return nil, err
	}
	var problems []string
	present := map[string]bool{}
	for _, rel := range files {
		present[rel] = true
		found, err := haclFileProblems(root, rel, listed[rel], origin[haclDir+"/"+rel])
		if err != nil {
			return nil, err
		}
		problems = append(problems, found...)
	}
	return append(problems, haclStaleEntries(listed, present)...), nil
}

// haclReadmeListing reads the local-modifications table of the README.
func haclReadmeListing(root string) (map[string]bool, error) {
	readme, err := os.ReadFile(filepath.Join(root, haclReadme))
	if err != nil {
		return nil, err
	}
	listed, found := haclListedModifications(string(readme))
	if !found {
		return nil, fmt.Errorf("%s has no %q section", haclReadme, haclModsHead)
	}
	return listed, nil
}

// haclVendoredFiles lists the files under csrc/hacl but documentation, sorted.
func haclVendoredFiles(root string) ([]string, error) {
	var files []string
	err := filepath.WalkDir(filepath.Join(root, haclDir), func(p string, d fs.DirEntry, err error) error {
		if err != nil {
			return err
		}
		if d.IsDir() {
			return nil
		}
		rel, _ := filepath.Rel(filepath.Join(root, haclDir), p)
		rel = filepath.ToSlash(rel)
		if strings.HasSuffix(rel, ".md") || rel == "README" {
			return nil
		}
		files = append(files, rel)
		return nil
	})
	if err != nil {
		return nil, err
	}
	sort.Strings(files)
	return files, nil
}

// haclFileProblems judges one file of csrc/hacl against upstream, the README
// table (listed) and its registry origin.
func haclFileProblems(root, rel string, listed bool, origin string) ([]string, error) {
	path := haclDir + "/" + rel
	ours, err := os.ReadFile(filepath.Join(root, path))
	if err != nil {
		return nil, err
	}
	var problems []string
	up, uerr := os.ReadFile(filepath.Join(root, haclUpstream, rel))
	if uerr == nil {
		problems = haclUpstreamFileProblems(path, string(ours), string(up), listed)
	} else if !listed && origin != "own" {
		// Not upstream: only a documented or an own file may be here.
		problems = append(problems, fmt.Sprintf("%s is not in HACL* 504c298 (%s) and is neither registered as origin own nor listed in %s", path, haclUpstream, haclReadme))
	}
	if origin == "hacl" && uerr != nil {
		problems = append(problems, fmt.Sprintf("%s: origin hacl in %s, but no such file upstream", path, provenancePath))
	}
	return problems, nil
}

// haclUpstreamFileProblems judges a file that exists upstream.
func haclUpstreamFileProblems(path, ours, up string, listed bool) []string {
	if listed {
		if ours == up {
			return []string{fmt.Sprintf("%s is identical to upstream but listed as modified in %s (stale entry)", path, haclReadme)}
		}
		return nil
	}
	if ok, why := haclUpstreamPlusInsertions(ours, up); !ok {
		return []string{fmt.Sprintf("%s differs from HACL* 504c298 (%s) and is not in the local-modifications table of %s", path, why, haclReadme)}
	}
	return nil
}

// haclStaleEntries names the README entries without a file.
func haclStaleEntries(listed, present map[string]bool) []string {
	var stale []string
	for rel := range listed {
		if !present[rel] {
			stale = append(stale, rel)
		}
	}
	sort.Strings(stale)
	var problems []string
	for _, rel := range stale {
		problems = append(problems, fmt.Sprintf("%s lists %s, which is not in %s", haclReadme, rel, haclDir))
	}
	return problems
}
