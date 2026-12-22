// SPDX-License-Identifier: Apache-2.0
// Package repo finds the UmbraVOX repository root and runs preflight checks.
package repo

import (
	"fmt"
	"os"
	"os/exec"
	"path/filepath"

	"github.com/UmbraVoxResearch/vmctl"
)

// Root walks up from the executable path (then cwd) to find the repo root.
// It looks for the uv bootstrap script alongside tools/, or UmbraVox.cabal.
func Root() (string, error) {
	// Try from executable location first
	if exe, err := os.Executable(); err == nil {
		if dir, ok := findUp(filepath.Dir(exe)); ok {
			return dir, nil
		}
	}

	// Fallback: walk up from cwd
	cwd, err := os.Getwd()
	if err != nil {
		return "", fmt.Errorf("cannot determine working directory: %w", err)
	}
	if dir, ok := findUp(cwd); ok {
		return dir, nil
	}

	return "", fmt.Errorf("cannot find repo root (looked for uv + tools/ or UmbraVox.cabal)")
}

// findUp returns the first of dir and its nine parents that is a repo root.
func findUp(dir string) (string, bool) {
	for i := 0; i < 10; i++ {
		if isRoot(dir) {
			return dir, true
		}
		dir = filepath.Dir(dir)
	}
	return "", false
}

func isRoot(dir string) bool {
	// Primary: uv wrapper + tools/ directory
	if present(dir, "uv") && present(dir, "tools") {
		return true
	}
	// Fallback: UmbraVox.cabal
	return present(dir, "UmbraVox.cabal")
}

func present(dir, name string) bool {
	_, err := os.Stat(filepath.Join(dir, name))
	return err == nil
}

// Preflight refuses missing host prerequisites rather than invoking host Nix.
func Preflight(vmImagePath string, requireImage bool) error {
	if err := vmctl.PreflightQEMU(); err != nil {
		return err
	}
	for _, tool := range []string{"qemu-img", "genext2fs", "tar"} {
		if _, err := exec.LookPath(tool); err != nil {
			return fmt.Errorf("required host tool %s not found", tool)
		}
	}
	if requireImage {
		if fi, err := os.Stat(filepath.Join(vmImagePath, "nixos.img")); err != nil || !fi.Mode().IsRegular() {
			return fmt.Errorf("VM image missing; run ./uv vm build-image first")
		}
	}
	return nil
}

// PreflightFirecracker checks that Firecracker and KVM are available.
// Delegates to vmctl.PreflightFirecracker.
func PreflightFirecracker() error {
	return vmctl.PreflightFirecracker()
}
