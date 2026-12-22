// SPDX-License-Identifier: Apache-2.0
package main

import (
	"os"
	"path/filepath"
	"slices"
	"strings"
	"testing"
)

// Fixture paths.
const (
	fxExt    = "csrc/extracted/Impl_A_Api.c"
	fxOracle = "contrib/oracles/o.c"
	fxHacl   = "csrc/hacl/H.c"
	fxMlkem  = "csrc/mlkem-native/mlkem/m.c"
	fxGlue   = "csrc/mlkem-native/integration/umbravox/g.c"
	fxFiat   = "csrc/fiat/f.c"
	fxOld    = "csrc/own/old.c"
	fxLedger = "test/evidence/formal-proofs/ASSUMPTIONS.md"
)

func fxRow(path, origin, role, primitive, suite, note string) string {
	return strings.Join([]string{path, origin, role, primitive, suite, note}, "\t") + "\n"
}

// provenanceFixture is a tree the provenance gate accepts.
func provenanceFixture() map[string]string {
	return map[string]string{
		"csrc/PROVENANCE.tsv": "# registry\n" +
			fxRow(fxExt, "extracted", "runtime", "SHA-256", "ext", "") +
			fxRow(fxOracle, "pqclean", "test-oracle", "-", "oracle", "") +
			fxRow(fxHacl, "hacl", "runtime", "HMAC", "oracle", "") +
			fxRow(fxMlkem, "mlkem-native", "runtime", "ML-KEM", "oracle", "") +
			fxRow(fxGlue, "own", "link-probe", "-", "-", "") +
			fxRow(fxFiat, "fiat", "runtime", "-", "-", "") +
			fxRow(fxOld, "own", "unused", "-", "-", "kept"),
		"UmbraVox.cabal": "name: x\nlibrary\n  -- csrc/comment.c\n  c-sources: " + fxExt + "\n    " + fxHacl + ", " + fxMlkem + "\n    " + fxGlue + " " + fxFiat + "\n  ghc-options: -W\n" +
			"test-suite t\n  if os(linux)\n    c-sources:\n      " + fxOracle + "\n",
		"csrc/extracted/MANIFEST.txt":   "# m\n" + sumLine("Impl_A_Api.c", "int a;\n"),
		"test/Main.hs":                  "Suite \"ext\"\nSuite \"oracle\"\n",
		"scripts/check-isa-baseline.sh": "csrc/extracted/Impl_A_Api.o\n",
		"doc/assurance-matrix.md":       "Impl_A_Api.c\n",
		fxExt:                           "int a;\n",
		fxOracle:                        "int o;\n",
		fxHacl:                          "int h;\n",
		fxMlkem:                         "int m;\n",
		fxGlue:                          "int g;\n",
		fxFiat:                          "int f;\n",
		fxOld:                           "int old;\n",
		haclReadme:                      haclModsHead + "\n",
		haclUpstream + "/H.c":           "int h;\n",
		mlkemUpstream + "/m.c":          "int m;\n",
		fiatSums:                        sumLine("f.c", "int f;\n"),
		fxLedger:                        "## Upstream assumptions\n| T10 | HMAC | x |\n| T13 | ML-KEM | x |\n## Other\n",
	}
}

// fxEdit replaces old by new in one file of the fixture; an empty old appends.
type fxEdit struct{ file, old, new string }

func editedFixture(t *testing.T, edits []fxEdit) map[string]string {
	t.Helper()
	files := provenanceFixture()
	for _, e := range edits {
		if e.old == "" {
			files[e.file] += e.new
			continue
		}
		if !strings.Contains(files[e.file], e.old) {
			t.Fatalf("fixture %s holds no %q", e.file, e.old)
		}
		files[e.file] = strings.Replace(files[e.file], e.old, e.new, 1)
	}
	return files
}

func checkProblems(t *testing.T, got []string, err error, want []string) {
	t.Helper()
	if err != nil || !slices.Equal(got, want) {
		t.Errorf("err %v\n got: %q\nwant: %q", err, got, want)
	}
}

func TestProvenanceProblems(t *testing.T) {
	const tsv = "csrc/PROVENANCE.tsv"
	const cabal = "UmbraVox.cabal"
	for _, c := range []struct {
		name  string
		edits []fxEdit
		want  []string
	}{
		{"clean", nil, nil},
		{"duplicate and unregistered", []fxEdit{{tsv, fxOld + "\town\tunused\t-\t-\tkept", fxFiat + "\tfiat\truntime\t-\t-\t"}}, []string{
			tsv + ":8: " + fxFiat + " already registered at line 7",
			fxOld + " is not registered in " + tsv}},
		{"registered, absent", []fxEdit{{tsv, "", fxRow("csrc/own/gone.c", "own", "unused", "-", "-", "n")}}, []string{
			tsv + ":9: csrc/own/gone.c is registered but not in the tree"}},
		{"vendored oracle as runtime", []fxEdit{{tsv, "pqclean\ttest-oracle", "pqclean\truntime"}}, []string{
			tsv + ":3: " + fxOracle + " is a vendored oracle tree file: its role must be test-oracle (third-party C is never runtime)",
			tsv + ":3: " + fxOracle + " has role runtime but is not in the library's c-sources/asm-sources",
			tsv + ":4: " + fxHacl + " is hacl runtime C of HMAC but its suite \"oracle\" compiles no third-party oracle (D06-C C3: name the suite that compares it with a test-oracle row's code)",
			tsv + ":5: " + fxMlkem + " is mlkem-native runtime C of ML-KEM but its suite \"oracle\" compiles no third-party oracle (D06-C C3: name the suite that compares it with a test-oracle row's code)"}},
		{"oracle in the library", []fxEdit{{cabal, "  ghc-options", "  c-sources: " + fxOracle + "\n  ghc-options"}}, []string{
			tsv + ":3: " + fxOracle + " has role test-oracle but the library compiles it (an oracle must never reach the shipped executables)"}},
		{"oracle compiled nowhere, no suite", []fxEdit{{cabal, "      " + fxOracle, ""}, {tsv, "-\toracle\t", "-\t-\t"}, {tsv, "HMAC", "-"}, {tsv, "ML-KEM", "-"}}, []string{
			tsv + ":3: " + fxOracle + " has role test-oracle but no test stanza compiles it",
			tsv + ":3: " + fxOracle + " has role test-oracle but names no suite that uses it"}},
		{"unused but compiled", []fxEdit{{cabal, "  ghc-options", "  c-sources: " + fxOld + "\n  ghc-options"}}, []string{
			tsv + ":8: " + fxOld + " has role unused but UmbraVox.cabal compiles it"}},
		{"extracted edited", []fxEdit{{fxExt, "int a;", "int b;"}}, []string{
			fxExt + ": sha256 " + shaPrefix("int b;\n") + " differs from MANIFEST.txt " + shaPrefix("int a;\n") + " (hand edit or stale extraction)"}},
		{"extracted unlisted", []fxEdit{{"csrc/extracted/MANIFEST.txt", "Impl_A_Api.c", "Other.c"}}, []string{
			fxExt + ": extracted but not listed in csrc/extracted/MANIFEST.txt"}},
		{"extracted without evidence", []fxEdit{{"test/Main.hs", "Suite \"ext\"", ""}, {"scripts/check-isa-baseline.sh", "Api.o", "Api.x"}, {"doc/assurance-matrix.md", "Impl_A", "x"}}, []string{
			fxExt + ": runtime extracted C needs its test suite registered in test/Main.hs (suite column: \"ext\")",
			fxExt + ": runtime extracted C has no rule for csrc/extracted/Impl_A_Api.o in scripts/check-isa-baseline.sh",
			fxExt + ": runtime extracted C has no entry naming it in doc/assurance-matrix.md"}},
		{"unknown suite", []fxEdit{{tsv, "old.c\town\tunused\t-\t-", "old.c\town\tunused\t-\tnosuch"}}, []string{
			tsv + ":8: suite \"nosuch\" is not registered in test/Main.hs"}},
		{"cabal compiles the absent", []fxEdit{{cabal, "  ghc-options", "  asm-sources: csrc/no.S contrib/no.c\n  ghc-options"}}, []string{
			"UmbraVox.cabal compiles contrib/no.c, which has no row in " + tsv,
			"UmbraVox.cabal compiles contrib/no.c, which is not in the tree",
			"UmbraVox.cabal compiles csrc/no.S, which is not in the tree"}},
		{"malformed row first, vendor checks last", []fxEdit{{tsv, "# registry\n", "bad\n"}, {fxHacl, "int h;", "int i;"}, {fxMlkem, "int m;", "int n;"}, {fxFiat, "int f;", "int e;"}, {fxLedger, "HMAC", "x"}}, []string{
			tsv + ":1: 1 columns, want 6 (tab-separated)",
			fxHacl + " differs from HACL* 504c298 (line 1 differs from upstream and is not an inserted comment or blank line) and is not in the local-modifications table of " + haclReadme,
			fxMlkem + ": differs from upstream d2cae2be (no local modification is allowed; configure in " + mlkemOwnDir + ")",
			fxFiat + " has sha256 " + shaHex("int e;\n") + ", not the pinned " + shaHex("int f;\n") + ": vendored fiat-crypto is kept byte for byte",
			tsv + ": primitive HMAC runs hacl C (" + fxHacl + ") but has no entry in " + fxLedger + ", \"## Upstream assumptions\""}},
	} {
		t.Run(c.name, func(t *testing.T) {
			root := t.TempDir()
			writeFiles(t, root, editedFixture(t, c.edits))
			got, err := provenanceProblems(root)
			checkProblems(t, got, err, c.want)
		})
	}
}

// An input that cannot be read is an error, never an empty problem list.
func TestProvenanceUnreadableInputs(t *testing.T) {
	for _, rel := range []string{"csrc/PROVENANCE.tsv", "UmbraVox.cabal", "csrc/extracted/MANIFEST.txt", "test/Main.hs",
		"scripts/check-isa-baseline.sh", "doc/assurance-matrix.md", haclReadme, haclUpstream, mlkemUpstream, fxLedger} {
		root := t.TempDir()
		writeFiles(t, root, provenanceFixture())
		if err := os.RemoveAll(filepath.Join(root, rel)); err != nil {
			t.Fatal(err)
		}
		if got, err := provenanceProblems(root); err == nil {
			t.Errorf("without %s: no error, problems %q", rel, got)
		}
	}
}

func TestHaclVendorProblems(t *testing.T) {
	up := "int a;\nint b;\n"
	root := t.TempDir()
	writeFiles(t, root, map[string]string{
		haclReadme:                 "# x\n| `before.c` | |\n" + haclModsHead + " (x)\n| File | Why |\n| `mod.c` | w |\n| `same.c` | w |\n| `gone.c` | w |\n| `new.c` | w |\n## After\n| `after.c` | |\n",
		haclUpstream + "/ok.c":     up,
		haclUpstream + "/block.c":  up,
		haclUpstream + "/code.c":   up,
		haclUpstream + "/short.c":  up,
		haclUpstream + "/mod.c":    up,
		haclUpstream + "/same.c":   up,
		haclDir + "/ok.c":          "// c\n\nint a;\n/* one */\n  /* two\n more */\nint b;\n",
		haclDir + "/block.c":       "/* open\nint a;\n*/\nint z;\nint b;\n",
		haclDir + "/code.c":        "int a;\nint z;\nint b;\n",
		haclDir + "/short.c":       "int a;\n",
		haclDir + "/mod.c":         "int z;\n",
		haclDir + "/same.c":        up,
		haclDir + "/new.c":         "n",
		haclDir + "/mine.c":        "n",
		haclDir + "/stray.c":       "n",
		haclDir + "/README":        "n",
		haclDir + "/doc/NOTES.md":  "n",
		haclDir + "/sub/claimed.h": "n",
	})
	rows := []provRow{{Path: haclDir + "/mine.c", Origin: "own"}, {Path: haclDir + "/sub/claimed.h", Origin: "hacl"}}
	got, err := haclVendorProblems(root, rows)
	neither := " is not in HACL* 504c298 (" + haclUpstream + ") and is neither registered as origin own nor listed in " + haclReadme
	notListed := ") and is not in the local-modifications table of " + haclReadme
	checkProblems(t, got, err, []string{
		haclDir + "/block.c differs from HACL* 504c298 (line 4 differs from upstream and is not an inserted comment or blank line" + notListed,
		haclDir + "/code.c differs from HACL* 504c298 (line 2 differs from upstream and is not an inserted comment or blank line" + notListed,
		haclDir + "/same.c is identical to upstream but listed as modified in " + haclReadme + " (stale entry)",
		haclDir + "/short.c differs from HACL* 504c298 (upstream line 2 (\"int b;\") is missing" + notListed,
		haclDir + "/stray.c" + neither,
		haclDir + "/sub/claimed.h" + neither,
		haclDir + "/sub/claimed.h: origin hacl in " + provenancePath + ", but no such file upstream",
		haclReadme + " lists gone.c, which is not in " + haclDir,
	})
	writeFiles(t, root, map[string]string{haclReadme: "no table\n"})
	if _, err := haclVendorProblems(root, nil); err == nil || !strings.Contains(err.Error(), "has no") {
		t.Errorf("README without the section: %v", err)
	}
}

func TestMlkemVendorProblems(t *testing.T) {
	root := t.TempDir()
	got, err := mlkemVendorProblems(root, nil)
	checkProblems(t, got, err, []string{mlkemDir + " is missing (ML-KEM-768 runtime, T13)"})
	writeFiles(t, root, map[string]string{
		mlkemDir + "/same.c": "s", mlkemDir + "/edit.c": "a", mlkemDir + "/extra.c": "x",
		mlkemUpstream + "/same.c": "s", mlkemUpstream + "/edit.c": "b", mlkemUpstream + "/absent.c": "y",
		"csrc/mlkem-native/asm/a.S": "", "csrc/mlkem-native/asm/b.s": "",
	})
	rows := []provRow{
		{Path: "csrc/other.c", Origin: "mlkem-native", Role: "runtime", Suite: "-", Line: 1},
		{Path: mlkemDir + "/same.c", Origin: "own", Line: 2},
		{Path: mlkemOwnDir + "/g.c", Origin: "hacl", Line: 3},
	}
	got, err = mlkemVendorProblems(root, rows)
	checkProblems(t, got, err, []string{
		"csrc/PROVENANCE.tsv:1: origin mlkem-native outside " + mlkemDir,
		"csrc/PROVENANCE.tsv:1: runtime mlkem-native C needs the suite that tests it on the runtime path",
		"csrc/PROVENANCE.tsv:2: " + mlkemDir + "/same.c is vendored mlkem-native: its origin must be mlkem-native",
		"csrc/PROVENANCE.tsv:3: " + mlkemOwnDir + "/g.c is UmbraVOX glue: its origin must be own",
		"csrc/mlkem-native/asm/a.S: assembly is not allowed (portable C only, T09/T13)",
		"csrc/mlkem-native/asm/b.s: assembly is not allowed (portable C only, T09/T13)",
		mlkemDir + "/absent.c: in upstream d2cae2be but not vendored",
		mlkemDir + "/edit.c: differs from upstream d2cae2be (no local modification is allowed; configure in " + mlkemOwnDir + ")",
		mlkemDir + "/extra.c: not an upstream file (UmbraVOX files belong in " + mlkemOwnDir + ")",
	})
	empty := filepath.Join(root, mlkemUpstream)
	if err := os.RemoveAll(empty); err != nil {
		t.Fatal(err)
	}
	if err := os.MkdirAll(empty, 0o755); err != nil {
		t.Fatal(err)
	}
	if _, err := mlkemVendorProblems(root, nil); err == nil || !strings.Contains(err.Error(), "is empty") {
		t.Errorf("empty upstream: %v", err)
	}
}

func TestUpstreamLedgerProblems(t *testing.T) {
	root := t.TempDir()
	writeFiles(t, root, map[string]string{fxLedger: "| T1 | Before |\n## Upstream assumptions (x)\n| T1 |  Named  | y |\n| X | Other |\n| T2\n## End\n| T3 | After |\n"})
	row := func(prim, origin, role, path string) provRow {
		return provRow{Path: path, Origin: origin, Role: role, Primitive: prim}
	}
	rows := []provRow{
		row("Named", "hacl", "runtime", "n.c"), row("Zed", "mlkem-native", "runtime", "z.c"),
		row("After", "hacl", "runtime", "a.c"), row("After", "hacl", "runtime", "a2.c"),
		row("-", "hacl", "runtime", "d.c"), row("P", "own", "runtime", "p.c"), row("Q", "hacl", "unused", "q.c"),
	}
	got, err := upstreamLedgerProblems(root, rows)
	tail := " but has no entry in " + fxLedger + ", \"## Upstream assumptions\""
	checkProblems(t, got, err, []string{
		"csrc/PROVENANCE.tsv: primitive After runs hacl C (a.c)" + tail,
		"csrc/PROVENANCE.tsv: primitive Zed runs mlkem-native C (z.c)" + tail,
	})
	writeFiles(t, root, map[string]string{fxLedger: "## Other\n"})
	got, err = upstreamLedgerProblems(root, rows)
	checkProblems(t, got, err, []string{fxLedger + ": no \"## Upstream assumptions\" section (T10/T13 entries)"})
}

func TestCabalSources(t *testing.T) {
	lib, other := cabalSources("c-sources: csrc/top.c\nlibrary\n  C-Sources: csrc/a.c,csrc/b.c other/x.c\n\n  -- csrc/no.c\n      csrc/c.c\n  if flag(x)\n      csrc/no2.c\n    c-sources:\n      csrc/d.c\n  include-dirs: csrc/no3.c\nexecutable e\n  asm-sources:\n    contrib/e.S\n  build-depends: base, csrc/no4.c\n")
	keys := func(m map[string]bool) string {
		var k []string
		for p := range m {
			k = append(k, p)
		}
		slices.Sort(k)
		return strings.Join(k, " ")
	}
	if got := keys(lib); got != "csrc/a.c csrc/b.c csrc/c.c csrc/d.c" {
		t.Errorf("library: %s", got)
	}
	if got := keys(other); got != "contrib/e.S" {
		t.Errorf("other: %s", got)
	}
}

func shaHex(s string) string    { return strings.Fields(sumLine("x", s))[0] }
func shaPrefix(s string) string { return shaHex(s)[:16] }
