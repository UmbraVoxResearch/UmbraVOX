// SPDX-License-Identifier: Apache-2.0
package main

import (
	"os"
	"path/filepath"
	"strings"
	"testing"
)

// Command lines that end before any VM: their exit status and their words.
func TestCommandLineRefusals(t *testing.T) {
	root := t.TempDir()
	for args, c := range map[string]struct {
		code int
		out  string
	}{
		"bogus x":                {2, "Unknown command: bogus\nRun 'uv help' for usage.\n"},
		"build --bogus --direct": {2, "[UV] Unknown build option: --bogus\n"},
		"build --direct":         {2, "[UV] Direct host build/test disabled; use the VM path.\n"},
		"build --docs --direct-bypass-interactive": {2, "[UV] Direct host build/test disabled; use the VM path.\n"},
		"test core --direct":                       {2, "[UV] Direct host build/test disabled; use the VM path.\n"},
		"test core x":                              {2, "[UV] Unexpected test arguments\n"},
		"test nosuch":                              {2, "Unknown test suite: nosuch\nRun './uv test --list' for available suites.\n"},
		"test deferred":                            {1, "[UV] BLOCKED: deferred suite is empty\n"},
		"test ephemeral":                           {1, "[UV] BLOCKED: true isolated clean-cache testing not implemented\n"},
		"release linux":                            {1, "[UV] BLOCKED: application release packaging requires candidate-bound security and assurance gates\n"},
		"release --smoke":                          {2, ""},
		"release --smoke a b":                      {2, ""},
		"release --compliance all":                 {2, ""},
		"run --port 1":                             {2, "[UV] Port forwarding blocked: current VM policy does not authorize it\n"},
		"run x":                                    {2, "[UV] Unknown run option: x\n"},
		"clean --x":                                {2, "[UV] Unsupported clean option: --x\n"},
		"clean --all --x":                          {2, "[UV] Unsupported clean option: --x\n"},
	} {
		if code, out := runInTree(t, root, args); code != c.code || out != c.out {
			t.Errorf("%s: exit %d %q", args, code, out)
		}
	}
}

func TestCommandLineLists(t *testing.T) {
	root := t.TempDir()
	for args, want := range map[string][]string{
		"help":          {"Usage: ./uv <command> [args]", "check [GATE]"},
		"-h":            {"Usage: ./uv <command> [args]"},
		"--help":        {"Usage: ./uv <command> [args]"},
		"test -l":       {"Available test suites:\n  adversarial\n", "  secure-mvp-strict  (", "required' runs it in one process.\n"},
		"test --list x": {"Available test suites:"},
		"release":       {"BLOCKED: candidate application release packaging not implemented\n", "--compliance         SBOM/license/checksums\n"},
	} {
		code, out := runInTree(t, root, args)
		if code != 0 {
			t.Errorf("%s: exit %d", args, code)
		}
		wantAll(t, out, want)
	}
}

func TestCoverageTargetsGate(t *testing.T) {
	root := t.TempDir()
	code, out := runInTree(t, root, "coverage --check")
	want := "[UV] Checking coverage against tier targets...\nERROR: Coverage summary not found: ROOT/build/coverage/coverage-summary.txt\nRun './uv coverage' first.\n"
	if code != 1 || out != want {
		t.Errorf("missing: exit %d %q", code, out)
	}
	summary := "---\nProgram x 1%\n12% Foo.Bar\nfoo.Bar 1%\nA.Nopct\n\nUmbraVox.Crypto.Warning 0%\n" +
		"UmbraVox.Crypto.A 1% alts, 100% exprs\nUmbraVox.Crypto.B 100% x, 99% exprs\nUmbraVox.TUI.X 80%\nX.Y 99999999999999999999%\n"
	writeFiles(t, root, map[string]string{"build/coverage/coverage-summary.txt": summary})
	code, out = runInTree(t, root, "coverage --check")
	want = "[UV] Checking coverage against tier targets...\nFAIL: UmbraVox.Crypto.B — 99% expression coverage (target: 100%)\n" +
		"\nChecked 3 modules against tier targets.\nFAILED: 1 module(s) below target.\n"
	if code != 1 || out != want {
		t.Errorf("below: exit %d %q", code, out)
	}
	writeFiles(t, root, map[string]string{"build/coverage/coverage-summary.txt": "UmbraVox.TUI.X 80%\n"})
	if code, out = runInTree(t, root, "coverage --check"); code != 0 || !strings.Contains(out, "PASSED: All modules meet") {
		t.Errorf("met: exit %d %q", code, out)
	}
}

func TestCleanKeepsUserData(t *testing.T) {
	removed := []string{"dist-newstyle/x", "build/tools/x", "build/go/mod/x", "build/runtime/x", "build/vm-output/x", "build/vm-output-history/x"}
	for args, gone := range map[string][]string{"clean": removed, "clean --all": append([]string{"build/vm/image"}, removed...)} {
		root := t.TempDir()
		kept := ".umbravox-data/identity"
		writeFiles(t, root, map[string]string{kept: "k", "build/vm/image": "i"})
		for _, f := range removed {
			writeFiles(t, root, map[string]string{f: "x"})
		}
		if err := os.Chmod(filepath.Join(root, "build/go/mod"), 0o555); err != nil {
			t.Fatal(err)
		}
		if code, out := runInTree(t, root, args); code != 0 || out != "[UV] Build artifacts cleaned; user data preserved\n" {
			t.Errorf("%s: exit %d %q", args, code, out)
		}
		wantExists(t, root, []string{kept}, true)
		wantExists(t, root, gone, false)
		if args == "clean" {
			wantExists(t, root, []string{"build/vm/image"}, true)
		}
	}
}

func wantExists(t *testing.T, root string, files []string, want bool) {
	t.Helper()
	for _, f := range files {
		if _, err := os.Stat(filepath.Join(root, f)); (err == nil) != want {
			t.Errorf("%s: exists=%v, want %v", f, err == nil, want)
		}
	}
}

// The legacy packaging (not reachable from the CLI) keeps its choices.
func TestReleaseLegacyPlatforms(t *testing.T) {
	root := t.TempDir()
	writeFiles(t, root, map[string]string{"scripts/release-package.sh": "echo \"$1\" >> log\n[ \"$1\" != freedos ]\n"})
	for _, c := range []struct {
		args []string
		code int
		log  string
	}{
		{[]string{"linux", "--smoke", "windows"}, 0, "linux\nwindows-cli\n"},
		{[]string{"nosuch", "linux"}, 2, ""},
		{[]string{"all"}, 1, "linux\nwindows-cli\nmacos-terminal\nbsd-terminal\nfreedos\n"},
		{[]string{"freedos", "linux"}, 1, "freedos\n"},
	} {
		os.Remove(filepath.Join(root, "log"))
		var code int
		captureOutput(t, func() { code = runReleaseLegacy(root, c.args) })
		got, _ := os.ReadFile(filepath.Join(root, "log"))
		if code != c.code || string(got) != c.log {
			t.Errorf("%v: exit %d, ran %q", c.args, code, got)
		}
	}
}
