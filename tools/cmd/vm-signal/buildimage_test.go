// SPDX-License-Identifier: Apache-2.0

package main

import (
	"os"
	"path/filepath"
	"strings"
	"testing"
)

// A missing build image is refused; nix-build is never run on the host.
func TestEnsureBuildImageRefusesWithoutRunningNix(t *testing.T) {
	root := t.TempDir()
	bin := t.TempDir()
	marker := filepath.Join(root, "nix-ran")
	script := "#!/bin/sh\n: >'" + marker + "'\n"
	write(t, filepath.Join(bin, "nix-build"), script)
	t.Setenv("PATH", bin)
	image := filepath.Join(root, "build", "vm-signal-server", "build-image")

	err := ensureBuildImage(image)

	if _, statErr := os.Stat(marker); statErr == nil {
		t.Error("nix-build ran on the host")
	}
	if err == nil {
		t.Fatal("missing image was not refused")
	}
	for _, want := range []string{image, "not built on the host", "nix/vm-signal-server.nix", "builder VM"} {
		if !strings.Contains(err.Error(), want) {
			t.Errorf("message lacks %q: %v", want, err)
		}
	}
}

// An image that is there is used as it is.
func TestEnsureBuildImageUsesPresentImage(t *testing.T) {
	image := t.TempDir()
	if err := ensureBuildImage(image); err != nil {
		t.Fatal(err)
	}
}

func write(t *testing.T, path, body string) {
	t.Helper()
	if err := os.MkdirAll(filepath.Dir(path), 0o755); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(path, []byte(body), 0o755); err != nil {
		t.Fatal(err)
	}
}
