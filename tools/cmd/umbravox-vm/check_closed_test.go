// SPDX-License-Identifier: Apache-2.0
package main

// A required check that cannot run is a failure (AGENTS.md).

import (
	"os"
	"path/filepath"
	"strings"
	"testing"
)

// fakeTool returns a PATH holding only a program `name` with this shell body;
// an empty body gives a PATH without it.
func fakeTool(t *testing.T, name, body string) string {
	t.Helper()
	dir := t.TempDir()
	if body != "" {
		if err := os.WriteFile(filepath.Join(dir, name), []byte("#!/bin/sh\n"+body+"\n"), 0o755); err != nil {
			t.Fatal(err)
		}
	}
	return "PATH=" + dir
}

// mustFail runs the gate and expects exit 1, the text, and no "passed".
func mustFail(t *testing.T, root, args, want string, env ...string) {
	t.Helper()
	code, out := runInTree(t, root, args, env...)
	if code != 1 || !strings.Contains(out, want) || strings.Contains(out, "passed") {
		t.Errorf("%s: exit %d, want 1 with %q: %q", args, code, want, out)
	}
}

func TestLintAndFormatNeedGrep(t *testing.T) {
	root := t.TempDir()
	writeFiles(t, root, map[string]string{"src/A.hs": "x\n", "test/.keep": ""})
	for name, body := range map[string]string{
		"missing":               "",
		"error":                 "echo 'grep: boom' >&2; exit 2",
		"error beside a match":  "echo src/A.hs:1:x; exit 2",
		"silent error":          "exit 2",
		"exit 1 with a message": "echo 'grep: boom' >&2; exit 1",
		"exit 1 with output":    "echo src/A.hs:3; exit 1",
		"exit 0 without output": "exit 0",
		"killed":                "kill -9 $$",
	} {
		t.Run(name, func(t *testing.T) {
			path := fakeTool(t, "grep", body)
			mustFail(t, root, "check lint", "src/ cannot be checked", path)
			mustFail(t, root, "check format", "src/ cannot be checked", path)
		})
	}
}

// grep -c lists every file, also with 0, and then exits 1: that is no match.
func TestLintZeroCountsAreNoMatch(t *testing.T) {
	root := t.TempDir()
	writeFiles(t, root, map[string]string{"src/A.hs": "x\n", "src/B.hs": "y\n", "test/.keep": ""})
	if code, out := runInTree(t, root, "check lint"); code != 0 {
		t.Errorf("exit %d: %q", code, out)
	}
}

func TestLicenseNeedsFindAndEveryFile(t *testing.T) {
	root := t.TempDir()
	writeFiles(t, root, map[string]string{"src/.keep": "", "test/.keep": ""})
	for _, args := range []string{"check license", "check license --fix"} {
		mustFail(t, root, args, "cannot be checked: find src/", fakeTool(t, "find", ""))
		mustFail(t, root, args, "cannot be checked: find src/", fakeTool(t, "find", "exit 1"))
		mustFail(t, root, args, "Cannot read src/gone.hs", fakeTool(t, "find", `echo "$1/gone.hs"`))
	}
	writeFiles(t, root, map[string]string{"src/S.hs": "ab\n"})
	mustFail(t, root, "check license", "Missing SPDX header: src/S.hs")
}

func TestGeneratedHeadersNeedFiles(t *testing.T) {
	const want = "No .c files in csrc/generated/"
	for _, files := range []map[string]string{nil, {"csrc/generated/notes.txt": ""}} {
		root := t.TempDir()
		writeFiles(t, root, files)
		mustFail(t, root, "check generated-headers", want)
	}
}

func TestGeneratedCBranchCheckNeedsFiles(t *testing.T) {
	for name, files := range map[string]map[string]string{
		"no directory": nil,
		"no C file":    {"csrc/generated/notes.txt": ""},
		"unreadable":   {"csrc/generated/d.c/x": ""},
	} {
		root := t.TempDir()
		writeFiles(t, root, files)
		var free bool
		out := captureOutput(t, func() { free = generatedCBranchFree(root) })
		if free || !strings.Contains(out, "Generated C cannot be checked") {
			t.Errorf("%s: free=%v %q", name, free, out)
		}
	}
}

// Lines are counted as `grep -c 'if\s*('` counts them.
func TestGeneratedCBranchLines(t *testing.T) {
	root := t.TempDir()
	writeFiles(t, root, map[string]string{
		"csrc/generated/a.c": "if (a) if (b)\nif\t \r(c)\nelif(d)\nif\n(e)\nif x (f)\nif(g)",
		"csrc/generated/b.c": "int x;\n",
		"csrc/generated/c.c": "",
	})
	var free bool
	out := captureOutput(t, func() { free = generatedCBranchFree(root) })
	if free || !strings.Contains(out, "  a.c: 4 branch(es) — review") || strings.Contains(out, "b.c") || strings.Contains(out, "c.c") {
		t.Errorf("free=%v %q", free, out)
	}
}

func TestAssuranceNeedsBothCryptoPaths(t *testing.T) {
	const date = "2020-01-01T00:00:00+0000"
	paths := []string{"src/UmbraVox/Crypto/A.hs", "src/UmbraVox/Storage/Encryption.hs"}
	for i, want := range []string{"src/UmbraVox/Crypto has no commit", "src/UmbraVox/Storage/Encryption.hs has no commit"} {
		root := assuranceRepo(t)
		commitAt(t, root, date, assuranceMatrix, paths[1-i])
		mustFail(t, root, "check assurance", want)
	}
	for _, gone := range []string{"src/UmbraVox/Crypto", "src/UmbraVox/Storage/Encryption.hs"} {
		root := assuranceRepo(t)
		commitAt(t, root, date, append([]string{assuranceMatrix}, paths...)...)
		if err := os.RemoveAll(filepath.Join(root, gone)); err != nil {
			t.Fatal(err)
		}
		mustFail(t, root, "check assurance", "Missing: "+gone)
	}
}

func TestAssuranceNeedsAReadableCommit(t *testing.T) {
	root := assuranceRepo(t)
	for name, log := range map[string]string{
		"timestamp not a number": "echo 'abc soon'",
		"timestamp half number":  "echo 'abc 12x'",
		"no timestamp":           "echo abc",
		"log fails":              "exit 128",
	} {
		t.Run(name, func(t *testing.T) {
			git := fakeTool(t, "git", `case "$*" in *rev-parse*) echo true ;; *) `+log+" ;; esac")
			mustFail(t, root, "check assurance", "Cannot read the last commit of doc/assurance-matrix.md", git)
		})
	}
}

// src/ and test/ are both there to be checked; a missing one is not "clean".
func TestSourceGatesNeedBothTrees(t *testing.T) {
	header := "-- SPDX-License-Identifier: Apache-2.0\n"
	for missing, there := range map[string]string{"src": "test", "test": "src"} {
		root := t.TempDir()
		writeFiles(t, root, map[string]string{there + "/A.hs": header})
		mustFail(t, root, "check lint", missing+"/ cannot be checked")
		mustFail(t, root, "check format", missing+"/ cannot be checked")
		mustFail(t, root, "check license", "cannot be checked: find "+missing+"/")
		mustFail(t, root, "check license --fix", "cannot be checked: find "+missing+"/")
	}
}

func TestCoverageNeedsModuleLines(t *testing.T) {
	const summary = "build/coverage/coverage-summary.txt"
	for name, c := range map[string]struct{ text, want string }{
		"empty":                 {"", "FAILED: no module was checked"},
		"no module line":        {"---\nProgram x 100%\n", "FAILED: no module was checked"},
		"only a skipped module": {"UmbraVox.Crypto.Warning 0%\n", "FAILED: no module was checked"},
		"hpc per-module report": {"-----<module UmbraVox.Crypto.A>-----\n100% expressions used (2/2)\n", "FAILED: no module was checked"},
		"no percentage":         {"UmbraVox.TUI.X 80%\nUmbraVox.Crypto.A\n", "ERROR: no readable expression coverage for UmbraVox.Crypto.A"},
		"unparsable percentage": {"UmbraVox.TUI.X 80%\nX.Y 99999999999999999999%\n", "ERROR: no readable expression coverage for X.Y"},
	} {
		t.Run(name, func(t *testing.T) {
			root := t.TempDir()
			writeFiles(t, root, map[string]string{summary: c.text})
			mustFail(t, root, "coverage --check", c.want)
			if _, out := runInTree(t, root, "coverage --check"); strings.Contains(out, "PASSED") {
				t.Errorf("passed: %q", out)
			}
		})
	}
}
