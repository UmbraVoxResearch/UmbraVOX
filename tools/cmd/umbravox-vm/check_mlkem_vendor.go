// SPDX-License-Identifier: Apache-2.0
package main

import (
	"bytes"
	"fmt"
	"io/fs"
	"os"
	"path/filepath"
	"sort"
	"strings"
)

// Vendored mlkem-native check (decision T13, TODO M36E.8), part of the
// provenance gate.  csrc/mlkem-native/mlkem is mlkem-native's portable
// ML-KEM-768 at upstream commit d2cae2be, copied from the tree liboqs
// imported (contrib/oracles/src/liboqs/src/kem/ml_kem/
// mlkem-native_ml-kem-768_ref/mlkem, pinned by liboqs'
// copy_from_upstream.yml and by contrib/oracles/liboqs-MANIFEST.sha256).
// There are no local modifications: every UmbraVOX choice is in the
// configuration and glue under csrc/mlkem-native/integration/umbravox.  So:
//
//   - the two file sets are equal and every file is byte-identical;
//   - no assembly anywhere under csrc/mlkem-native (portable C only, T09);
//   - every row with origin mlkem-native is a file of csrc/mlkem-native/mlkem,
//     and every C file there has that origin;
//   - a C file under integration/umbravox is ours (origin own), and a
//     runtime mlkem-native row names its test suite.

const (
	mlkemDir      = "csrc/mlkem-native/mlkem"
	mlkemOwnDir   = "csrc/mlkem-native/integration/umbravox"
	mlkemUpstream = "contrib/oracles/src/liboqs/src/kem/ml_kem/mlkem-native_ml-kem-768_ref/mlkem"
)

func listFiles(dir string) (map[string]bool, error) {
	out := map[string]bool{}
	err := filepath.WalkDir(dir, func(p string, d fs.DirEntry, err error) error {
		if err != nil {
			return err
		}
		if !d.IsDir() {
			rel, _ := filepath.Rel(dir, p)
			out[filepath.ToSlash(rel)] = true
		}
		return nil
	})
	return out, err
}

func mlkemVendorProblems(root string, rows []provRow) ([]string, error) {
	local, err := listFiles(filepath.Join(root, mlkemDir))
	if err != nil {
		if os.IsNotExist(err) {
			return []string{mlkemDir + " is missing (ML-KEM-768 runtime, T13)"}, nil
		}
		return nil, err
	}
	upstream, err := listFiles(filepath.Join(root, mlkemUpstream))
	if err != nil {
		return nil, fmt.Errorf("upstream copy %s: %w", mlkemUpstream, err)
	}
	if len(upstream) == 0 {
		return nil, fmt.Errorf("upstream copy %s is empty", mlkemUpstream)
	}
	problems, err := mlkemTreeProblems(root, local, upstream)
	if err != nil {
		return nil, err
	}
	assembly, err := mlkemAssemblyProblems(root)
	if err != nil {
		return nil, err
	}
	problems = append(problems, assembly...)
	for _, r := range rows {
		problems = append(problems, mlkemRowProblems(r)...)
	}
	sort.Strings(problems)
	return problems, nil
}

// mlkemTreeProblems compares the vendored file set and bytes with upstream.
func mlkemTreeProblems(root string, local, upstream map[string]bool) ([]string, error) {
	var problems []string
	for f := range upstream {
		if !local[f] {
			problems = append(problems, fmt.Sprintf("%s/%s: in upstream d2cae2be but not vendored", mlkemDir, f))
		}
	}
	for f := range local {
		if !upstream[f] {
			problems = append(problems, fmt.Sprintf("%s/%s: not an upstream file (UmbraVOX files belong in %s)", mlkemDir, f, mlkemOwnDir))
			continue
		}
		same, err := sameBytes(filepath.Join(root, mlkemDir, f), filepath.Join(root, mlkemUpstream, f))
		if err != nil {
			return nil, err
		}
		if !same {
			problems = append(problems, fmt.Sprintf("%s/%s: differs from upstream d2cae2be (no local modification is allowed; configure in %s)", mlkemDir, f, mlkemOwnDir))
		}
	}
	return problems, nil
}

func sameBytes(first, second string) (bool, error) {
	a, err := os.ReadFile(first)
	if err != nil {
		return false, err
	}
	b, err := os.ReadFile(second)
	if err != nil {
		return false, err
	}
	return bytes.Equal(a, b), nil
}

// mlkemAssemblyProblems names every assembly file under csrc/mlkem-native.
func mlkemAssemblyProblems(root string) ([]string, error) {
	all, err := listFiles(filepath.Join(root, "csrc/mlkem-native"))
	if err != nil {
		return nil, err
	}
	var problems []string
	for f := range all {
		if ext := filepath.Ext(f); ext == ".S" || ext == ".s" {
			problems = append(problems, fmt.Sprintf("csrc/mlkem-native/%s: assembly is not allowed (portable C only, T09/T13)", f))
		}
	}
	return problems, nil
}

// mlkemRowProblems judges one registry row's origin, place and suite.
func mlkemRowProblems(r provRow) []string {
	problems := mlkemOriginProblems(r)
	if r.Origin == "mlkem-native" && r.Role == "runtime" && r.Suite == "-" {
		problems = append(problems, fmt.Sprintf("%s:%d: runtime mlkem-native C needs the suite that tests it on the runtime path", provenancePath, r.Line))
	}
	return problems
}

// mlkemOriginProblems judges one row's origin against its place.
func mlkemOriginProblems(r provRow) []string {
	inVendor := strings.HasPrefix(r.Path, mlkemDir+"/")
	switch {
	case r.Origin == "mlkem-native" && !inVendor:
		return []string{fmt.Sprintf("%s:%d: origin mlkem-native outside %s", provenancePath, r.Line, mlkemDir)}
	case inVendor && r.Origin != "mlkem-native":
		return []string{fmt.Sprintf("%s:%d: %s is vendored mlkem-native: its origin must be mlkem-native", provenancePath, r.Line, r.Path)}
	case strings.HasPrefix(r.Path, mlkemOwnDir+"/") && r.Origin != "own":
		return []string{fmt.Sprintf("%s:%d: %s is UmbraVOX glue: its origin must be own", provenancePath, r.Line, r.Path)}
	}
	return nil
}

// upstreamLedgerProblems (TODO M36E.5, decisions T10/T13): every primitive
// whose runtime code is third-party verified C (origin hacl or mlkem-native,
// role runtime, a named primitive) has an entry in the "Upstream assumptions"
// table of test/evidence/formal-proofs/ASSUMPTIONS.md, so nothing runs on an
// upstream proof that the ledger does not name.
func upstreamLedgerProblems(root string, rows []provRow) ([]string, error) {
	const ledger = "test/evidence/formal-proofs/ASSUMPTIONS.md"
	const head = "## Upstream assumptions"
	data, err := os.ReadFile(filepath.Join(root, ledger))
	if err != nil {
		return nil, err
	}
	named, found := ledgerPrimitives(string(data), head)
	if !found {
		return []string{ledger + ": no \"" + head + "\" section (T10/T13 entries)"}, nil
	}
	var problems []string
	seen := map[string]bool{}
	for _, r := range rows {
		if !upstreamRuntime(r) || seen[r.Primitive] {
			continue
		}
		seen[r.Primitive] = true
		if !named[r.Primitive] {
			problems = append(problems, fmt.Sprintf("%s: primitive %s runs %s C (%s) but has no entry in %s, %q", provenancePath, r.Primitive, r.Origin, r.Path, ledger, head))
		}
	}
	sort.Strings(problems)
	return problems, nil
}

// ledgerPrimitives returns the second column of the T rows under head, and
// whether the ledger has that section.
func ledgerPrimitives(text, head string) (map[string]bool, bool) {
	named := map[string]bool{}
	in, found := false, false
	for _, line := range strings.Split(text, "\n") {
		if strings.HasPrefix(line, "## ") {
			in = strings.HasPrefix(line, head)
			found = found || in
			continue
		}
		if !in || !strings.HasPrefix(line, "| T") {
			continue
		}
		cells := strings.Split(line, "|")
		if len(cells) > 2 {
			named[strings.TrimSpace(cells[2])] = true
		}
	}
	return named, found
}

// upstreamRuntime reports whether a row runs third-party verified C of a
// named primitive.
func upstreamRuntime(r provRow) bool {
	thirdParty := r.Origin == "hacl" || r.Origin == "mlkem-native"
	return thirdParty && r.Role == "runtime" && r.Primitive != "-"
}
