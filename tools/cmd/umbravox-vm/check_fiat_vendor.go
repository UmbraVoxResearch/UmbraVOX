// SPDX-License-Identifier: Apache-2.0
package main

import (
	"fmt"
	"os"
	"path/filepath"
	"sort"
	"strings"
)

// Vendored fiat-crypto check (M36E.2a, owner decision 2026-12-15), part of
// the provenance gate.  The file once in csrc/fiat was labelled fiat-crypto
// output but was a rewrite under that label, and no checksum was ever
// recorded.  It was replaced by genuine fiat-crypto (tag v0.1.6), and so:
//
//   - csrc/fiat/SHA256SUMS must exist and every file it lists must have the
//     sha256 it records (the files are kept byte for byte as upstream);
//   - every C file under csrc/fiat must be listed there;
//   - every row with origin "fiat" must name a file under csrc/fiat.
//
// The checksums were taken from the upstream files at the tag
// (csrc/fiat/VENDORING.md); this check keeps the vendored copy unchanged.

const (
	fiatDir  = "csrc/fiat"
	fiatSums = "csrc/fiat/SHA256SUMS"
)

// readFiatSums parses "sha256  name" lines; malformed lines are problems.
func readFiatSums(text string) (map[string]string, []string) {
	sums := map[string]string{}
	var problems []string
	for i, line := range strings.Split(text, "\n") {
		if strings.TrimSpace(line) == "" {
			continue
		}
		f := strings.Fields(line)
		if len(f) != 2 || len(f[0]) != 64 {
			problems = append(problems, fmt.Sprintf("%s:%d: malformed line %q", fiatSums, i+1, line))
			continue
		}
		sums[strings.TrimPrefix(f[1], "*")] = f[0]
	}
	return sums, problems
}

func fiatVendorProblems(root string, rows []provRow) ([]string, error) {
	data, err := os.ReadFile(filepath.Join(root, fiatSums))
	if err != nil {
		if os.IsNotExist(err) {
			return []string{fiatSums + " is missing (the vendored fiat-crypto files must be pinned, M36E.2a)"}, nil
		}
		return nil, err
	}
	sums, problems := readFiatSums(string(data))
	if len(sums) == 0 {
		problems = append(problems, fiatSums+" lists no file")
	}
	problems = append(problems, fiatPinProblems(root, sums)...)
	unpinned, err := fiatUnpinnedProblems(root, sums)
	if err != nil {
		return nil, err
	}
	problems = append(problems, unpinned...)
	problems = append(problems, fiatRowProblems(rows)...)
	sort.Strings(problems)
	return problems, nil
}

// fiatPinProblems compares every listed file with its pinned checksum.
func fiatPinProblems(root string, sums map[string]string) []string {
	names := make([]string, 0, len(sums))
	for n := range sums {
		names = append(names, n)
	}
	sort.Strings(names)
	var problems []string
	for _, n := range names {
		got, err := fileSHA256(filepath.Join(root, fiatDir, n))
		if err != nil {
			problems = append(problems, fmt.Sprintf("%s lists %s, which cannot be read: %v", fiatSums, n, err))
			continue
		}
		if got != sums[n] {
			problems = append(problems, fmt.Sprintf("%s/%s has sha256 %s, not the pinned %s: vendored fiat-crypto is kept byte for byte", fiatDir, n, got, sums[n]))
		}
	}
	return problems
}

// fiatUnpinnedProblems names the C files under csrc/fiat without a checksum.
func fiatUnpinnedProblems(root string, sums map[string]string) ([]string, error) {
	local, err := listFiles(filepath.Join(root, fiatDir))
	if err != nil && !os.IsNotExist(err) {
		return nil, err
	}
	var problems []string
	for f := range local {
		if strings.HasSuffix(f, ".c") || strings.HasSuffix(f, ".h") {
			if _, ok := sums[f]; !ok {
				problems = append(problems, fmt.Sprintf("%s/%s is not pinned in %s", fiatDir, f, fiatSums))
			}
		}
	}
	return problems, nil
}

// fiatRowProblems names the fiat rows of the registry outside csrc/fiat.
func fiatRowProblems(rows []provRow) []string {
	var problems []string
	for _, r := range rows {
		if r.Origin == "fiat" && !strings.HasPrefix(r.Path, fiatDir+"/") {
			problems = append(problems, fmt.Sprintf("%s:%d: %s has origin fiat but is not under %s", provenancePath, r.Line, r.Path, fiatDir))
		}
	}
	return problems
}
