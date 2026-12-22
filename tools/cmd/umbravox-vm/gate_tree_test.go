// SPDX-License-Identifier: Apache-2.0
package main

import (
	"errors"
	"io"
	"os"
	"os/exec"
	"path/filepath"
	"regexp"
	"strings"
	"testing"
)

// writeFiles creates the files (path relative to root -> content) under root.
func writeFiles(t *testing.T, root string, files map[string]string) {
	t.Helper()
	for rel, body := range files {
		p := filepath.Join(root, rel)
		if err := os.MkdirAll(filepath.Dir(p), 0o755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(p, []byte(body), 0o644); err != nil {
			t.Fatal(err)
		}
	}
}

var ansiColor = regexp.MustCompile("\x1b\\[[0-9;]*m")

// captureOutput runs f with stdout and stderr going to one file and returns
// what it wrote, without the colors.
func captureOutput(t *testing.T, f func()) string {
	t.Helper()
	tmp, err := os.Create(filepath.Join(t.TempDir(), "out"))
	if err != nil {
		t.Fatal(err)
	}
	defer tmp.Close()
	oldOut, oldErr := os.Stdout, os.Stderr
	os.Stdout, os.Stderr = tmp, tmp
	defer func() { os.Stdout, os.Stderr = oldOut, oldErr }()
	f()
	if _, err := tmp.Seek(0, io.SeekStart); err != nil {
		t.Fatal(err)
	}
	data, err := io.ReadAll(tmp)
	if err != nil {
		t.Fatal(err)
	}
	return ansiColor.ReplaceAllString(string(data), "")
}

// gateChildEnv makes the test binary act as umbravox-vm with these
// arguments: a copy of it inside a fixture tree takes that tree for the
// repository root (repo.Root walks up from the executable).
const gateChildEnv = "UMBRAVOX_TEST_GATE"

func TestMain(m *testing.M) {
	if args := os.Getenv(gateChildEnv); args != "" {
		os.Exit(run(strings.Fields(args)))
	}
	os.Exit(m.Run())
}

// installGate marks root as a repository and places the test binary in it.
func installGate(t *testing.T, root string) string {
	t.Helper()
	writeFiles(t, root, map[string]string{"uv": "", "tools/.keep": "", ".bin/.keep": ""})
	self, err := os.Executable()
	if err != nil {
		t.Fatal(err)
	}
	gate := filepath.Join(root, ".bin", "gate.test")
	if _, err := os.Lstat(gate); err == nil {
		return gate // an earlier run in this tree; never written to (it may be this binary)
	}
	if os.Link(self, gate) == nil {
		return gate
	}
	data, err := os.ReadFile(self)
	if err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(gate, data, 0o755); err != nil {
		t.Fatal(err)
	}
	return gate
}

// runInTree runs `umbravox-vm args` in root and returns the exit code and the
// output, without colors and with the root written as ROOT.  git does not
// look above root.
func runInTree(t *testing.T, root, args string, env ...string) (int, string) {
	t.Helper()
	root, err := filepath.EvalSymlinks(root)
	if err != nil {
		t.Fatal(err)
	}
	cmd := exec.Command(installGate(t, root))
	cmd.Dir = root
	cmd.Env = append(append(os.Environ(), gateChildEnv+"="+args, "GIT_CEILING_DIRECTORIES="+filepath.Dir(root), "LC_ALL=C"), env...)
	out, err := cmd.CombinedOutput()
	var exit *exec.ExitError
	if err != nil && !errors.As(err, &exit) {
		t.Fatal(err)
	}
	text := ansiColor.ReplaceAllString(string(out), "")
	return cmd.ProcessState.ExitCode(), strings.ReplaceAll(text, root, "ROOT")
}
