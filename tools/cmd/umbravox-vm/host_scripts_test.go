// SPDX-License-Identifier: Apache-2.0

package main

import (
	"os"
	"os/exec"
	"path/filepath"
	"strings"
	"testing"
)

// Scripts that run nix, cabal or ghc stop on a host: these tests run on one.
func TestHandRunScriptsRefuseOnHost(t *testing.T) {
	for _, c := range []struct {
		script string
		args   []string
	}{
		{"test-shells.sh", nil},
		{"test-infrastructure.sh", nil},
		{"ci-overnight-verify.sh", nil},
		{"tui-screenshot-local.sh", nil},
		{"build-wasm.sh", nil},
		{"vm-tinycore-setup.sh", nil},
		{"release-package.sh", []string{"linux"}},
		{"release-package.sh", []string{"appimage"}},
		{"release-package.sh", []string{"all"}},
	} {
		t.Run(c.script+" "+strings.Join(c.args, " "), func(t *testing.T) {
			ran, out, err := runHostScript(t, c.script, c.args...)
			if ran != "" {
				t.Errorf("ran on the host: %s", ran)
			}
			if err == nil || !strings.Contains(out, "host nix store is never touched") {
				t.Errorf("no refusal (%v): %q", err, out)
			}
		})
	}
}

// runHostScript runs a copy of the script in an empty tree, with stand-ins for
// the build tools that only record that they were called.
func runHostScript(t *testing.T, script string, args ...string) (ran, out string, err error) {
	t.Helper()
	root := t.TempDir()
	bin := filepath.Join(root, "bin")
	marker := filepath.Join(root, "ran")
	files := map[string]string{"build/runtime/bin/umbravox": "x"}
	for _, name := range []string{script, "require-vm.sh", "lib-vm.sh", "lib-release.sh"} {
		if body, err := os.ReadFile(filepath.Join("../../../scripts", name)); err == nil {
			files["scripts/"+name] = string(body)
		}
	}
	writeFiles(t, root, files)
	stubTools(t, bin, marker)
	os.Chmod(filepath.Join(root, "build/runtime/bin/umbravox"), 0o755)
	cmd := exec.Command("bash", append([]string{filepath.Join(root, "scripts", script)}, args...)...)
	cmd.Dir = root
	cmd.Env = []string{"PATH=" + bin + ":/usr/bin:/bin", "HOME=" + root, "TMPDIR=" + root,
		"UMBRAVOX_ALLOW_DIRTY_RELEASE=1", "UMBRAVOX_ALLOW_UNTAGGED_RELEASE=1"}
	text, err := cmd.CombinedOutput()
	called, _ := os.ReadFile(marker)
	return string(called), string(text), err
}

func stubTools(t *testing.T, bin, marker string) {
	t.Helper()
	if err := os.MkdirAll(bin, 0o755); err != nil {
		t.Fatal(err)
	}
	for _, name := range []string{"nix", "nix-build", "nix-shell", "cabal", "ghc", "wasm32-wasi-cabal", "tmux",
		"patchelf", "genext2fs"} {
		body := "#!/bin/sh\necho " + name + " >>'" + marker + "'\n"
		if err := os.WriteFile(filepath.Join(bin, name), []byte(body), 0o755); err != nil {
			t.Fatal(err)
		}
	}
}
