// SPDX-License-Identifier: Apache-2.0

package main

import (
	"os"
	"path/filepath"
	"strings"
	"testing"
)

// The tinycore script runs nix-build for a missing ISO, on the host.
func TestSmokeTinycoreRefusesWithoutISO(t *testing.T) {
	root := t.TempDir()
	writeFiles(t, root, map[string]string{"scripts/vm-tinycore-setup.sh": ": >ran\n"})

	code, out := runInTree(t, root, "vm smoke tinycore")

	if _, err := os.Stat(filepath.Join(root, "ran")); err == nil {
		t.Error("the setup script ran without an ISO")
	}
	if code != 1 || !strings.Contains(out, "not built on the host") {
		t.Errorf("exit %d, want 1 with a refusal: %q", code, out)
	}
}

func TestSmokeTinycoreRunsWithISO(t *testing.T) {
	root := t.TempDir()
	writeFiles(t, root, map[string]string{
		"scripts/vm-tinycore-setup.sh":           ": >ran\n",
		"build/vm-cache/tinycore/corepure64.iso": "iso",
	})

	code, out := runInTree(t, root, "vm smoke tinycore")

	if _, err := os.Stat(filepath.Join(root, "ran")); err != nil || code != 0 {
		t.Errorf("exit %d, script not run: %q", code, out)
	}
}
