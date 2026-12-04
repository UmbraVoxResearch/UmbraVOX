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
	isRoot := func(dir string) bool {
		// Primary: uv wrapper + tools/ directory
		if _, err := os.Stat(filepath.Join(dir, "uv")); err == nil {
			if _, err := os.Stat(filepath.Join(dir, "tools")); err == nil {
				return true
			}
		}
		// Fallback: UmbraVox.cabal
		if _, err := os.Stat(filepath.Join(dir, "UmbraVox.cabal")); err == nil {
			return true
		}
		return false
	}

	// Try from executable location first
	if exe, err := os.Executable(); err == nil {
		dir := filepath.Dir(exe)
		for i := 0; i < 10; i++ {
			if isRoot(dir) {
				return dir, nil
			}
			dir = filepath.Dir(dir)
		}
	}

	// Fallback: walk up from cwd
	cwd, err := os.Getwd()
	if err != nil {
		return "", fmt.Errorf("cannot determine working directory: %w", err)
	}
	dir := cwd
	for i := 0; i < 10; i++ {
		if isRoot(dir) {
			return dir, nil
		}
		dir = filepath.Dir(dir)
	}

	return "", fmt.Errorf("cannot find repo root (looked for uv + tools/ or UmbraVox.cabal)")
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
