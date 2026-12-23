// SPDX-License-Identifier: Apache-2.0
package main

import (
	"os"
	"os/exec"
	"path/filepath"
	"strings"
	"testing"
)

// candidateRepo is a committed fixture checkout with the real target
// registry; the gate binary placed in it is ignored.
func candidateRepo(t *testing.T) string {
	t.Helper()
	t.Setenv("GIT_CONFIG_GLOBAL", "/dev/null")
	t.Setenv("GIT_CONFIG_NOSYSTEM", "1")
	root := t.TempDir()
	reg, err := os.ReadFile(filepath.Join("..", "..", "..", "packaging", "targets.json"))
	if err != nil {
		t.Fatal(err)
	}
	writeFiles(t, root, map[string]string{"packaging/targets.json": string(reg), ".gitignore": "/.bin/\n", "a": "one\n"})
	installGate(t, root)
	for _, args := range [][]string{{"init", "-q"}, {"add", "-A"},
		{"-c", "user.name=t", "-c", "user.email=t@invalid", "commit", "-q", "-m", "c"}} {
		if out, err := exec.Command("git", append([]string{"-C", root}, args...)...).CombinedOutput(); err != nil {
			t.Fatalf("git %v: %v: %s", args, err, out)
		}
	}
	return root
}

// A candidate is never taken from a tree with uncommitted or untracked
// changes.
func TestCandidateCommandsRefuseADirtyTree(t *testing.T) {
	for _, args := range []string{"release secure-mvp", "dist reproducible"} {
		for name, change := range map[string]map[string]string{
			"uncommitted": {"a": "two\n"},
			"untracked":   {"b": "new\n"},
		} {
			root := candidateRepo(t)
			writeFiles(t, root, change)
			code, out := runInTree(t, root, args)
			if code != 1 || !strings.Contains(out, "uncommitted or untracked changes") {
				t.Errorf("%s with an %s change: exit %d, %q", args, name, code, out)
			}
		}
		// The clean control gets past the refusal (and stops for lack of dist/).
		code, out := runInTree(t, candidateRepo(t), args)
		if code != 1 || strings.Contains(out, "uncommitted or untracked changes") || !strings.Contains(out, "dist") {
			t.Errorf("%s on a clean tree: exit %d, %q", args, code, out)
		}
	}
}
