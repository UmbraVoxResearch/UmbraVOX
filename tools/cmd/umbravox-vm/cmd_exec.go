// SPDX-License-Identifier: Apache-2.0
package main

import (
	"context"
	"fmt"
	"os"
	"path/filepath"
	"strconv"
	"strings"
	"time"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/disk"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/log"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/netpol"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/ninep"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/qemu"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/repo"
	"github.com/UmbraVoxResearch/vmctl"
)

const tag = "UV"

// runExec handles: uv exec -- <command>
func runExec(args []string) int {
	// Skip optional "--" separator
	if len(args) > 0 && args[0] == "--" {
		args = args[1:]
	}
	if len(args) == 0 {
		fmt.Fprintln(os.Stderr, "Usage: uv exec -- <command> [args...]")
		return 2
	}
	cmd := strings.Join(args, " ")
	return execInVM(cmd, qemu.ProfileDev, execTimeout())
}

// execTimeout returns the host deadline for one in-VM command.  The default
// is 30 minutes; UMBRAVOX_EXEC_TIMEOUT_MIN extends it (1..360) for in-VM
// commands that legitimately run longer than that, such as cold
// formal-verification runs (M36B.10: the pre-rewrite Spec.AES256.fst took
// 1719 s cold on the build host, 2026-12-04) or the full test matrix.
// A zero or invalid value keeps the default.
func execTimeout() time.Duration {
	const def = 30 * time.Minute
	v := strings.TrimSpace(os.Getenv("UMBRAVOX_EXEC_TIMEOUT_MIN"))
	if v == "" {
		return def
	}
	n, err := strconv.Atoi(v)
	if err != nil || n < 1 || n > 360 {
		log.Warn(tag, fmt.Sprintf("ignoring UMBRAVOX_EXEC_TIMEOUT_MIN=%q (want 1..360 minutes)", v))
		return def
	}
	return time.Duration(n) * time.Minute
}

// prepareVMDisks creates the source disk, COW overlay, and cache disk needed
// to boot the dev VM. The caller must invoke cleanup() when done.
func prepareVMDisks(repoRoot, cmd string) (srcDisk, overlayPath, cacheDisk, outputDir string, cleanup func(), err error) {
	vmCacheDir := filepath.Join(repoRoot, "build", "vm")
	vmImagePath := filepath.Join(vmCacheDir, "image")

	if pfErr := repo.Preflight(vmImagePath, true); pfErr != nil {
		err = pfErr
		return
	}

	diskImg, evalErr := filepath.EvalSymlinks(filepath.Join(vmImagePath, "nixos.img"))
	if evalErr != nil {
		err = fmt.Errorf("cannot resolve nixos.img: %w", evalErr)
		return
	}

	// Create source disk with init script + exec command
	tmpDir := filepath.Join(vmCacheDir, "tmp")
	if sweepErr := prepareTmpDir(tmpDir); sweepErr != nil {
		err = fmt.Errorf("failed to prepare temp dir: %w", sweepErr)
		return
	}
	initScript := generateInitScript("exec", cmd)
	srcDisk, err = disk.CreateSourceDisk(repoRoot, tmpDir, initScript, cmd)
	if err != nil {
		err = fmt.Errorf("failed to create source disk: %w", err)
		return
	}

	// COW overlay
	log.Info(tag, "Creating COW overlay...")
	overlayDir := filepath.Join(vmCacheDir, "tmp")
	if mkErr := os.MkdirAll(overlayDir, 0o755); mkErr != nil {
		os.Remove(srcDisk)
		err = fmt.Errorf("failed to create overlay dir: %w", mkErr)
		return
	}
	overlay, overlayErr := disk.CreateOverlay(diskImg, overlayDir)
	if overlayErr != nil {
		os.Remove(srcDisk)
		err = fmt.Errorf("failed to create overlay: %w", overlayErr)
		return
	}
	overlayPath = overlay.Path

	// Persistent build cache
	cacheDisk = filepath.Join(vmCacheDir, "build-cache.qcow2")
	if cacheErr := disk.EnsureCacheDisk(cacheDisk, "4G"); cacheErr != nil {
		os.Remove(srcDisk)
		overlay.Remove()
		err = fmt.Errorf("failed to create cache disk: %w", cacheErr)
		return
	}

	// Output directory (9p share)
	outputDir = filepath.Join(repoRoot, "build", "vm-output")
	if mkErr := freshVMOutput(outputDir); mkErr != nil {
		os.Remove(srcDisk)
		overlay.Remove()
		err = fmt.Errorf("failed to create output dir: %w", mkErr)
		return
	}

	cleanup = func() {
		os.Remove(srcDisk)
		overlay.Remove()
	}
	return
}

// profileToResources converts a qemu.VMProfile to vmctl.Resources,
// preserving the same fraction/floor semantics used by qemu.ScaleToHost.
func profileToResources(p qemu.VMProfile) vmctl.Resources {
	var frac int
	switch p {
	case qemu.ProfileBuild:
		frac = 75
	case qemu.ProfileRuntime:
		frac = 25
	default: // ProfileDev
		frac = 50
	}
	return vmctl.Resources{
		Fraction: frac,
		MinCores: 2,
		MinMemMB: 2048,
	}
}

// execInVM boots the dev VM via vmctl, runs cmd inside it, and returns the
// guest exit code. This is the primary boot path used by all callers.
//
// Resource fractions, network mode, hypervisor selection, and boot timeout
// defaults are loaded from vm-defs/dev.yaml when present.  If the file does
// not exist the function falls back to the hardcoded profile values so that
// repos without a vm-defs/ directory still work.  The caller-supplied timeout
// always overrides the YAML value (0 means "use YAML default").
func execInVM(cmd string, profile qemu.VMProfile, timeout time.Duration) int {
	repoRoot, err := repo.Root()
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}

	srcDisk, overlayPath, cacheDisk, outputDir, cleanup, err := prepareVMDisks(repoRoot, cmd)
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	defer cleanup()

	// Parse network policy (same as buildExecQEMUConfig).
	policyFile := filepath.Join(repoRoot, "conf/vm-network-policy.conf")
	policy, err := netpol.ParseFile(policyFile)
	if err != nil {
		log.Fail(tag, fmt.Sprintf("failed to parse network policy: %v", err))
		return 1
	}
	netArgs, err := policy.QEMUNetArgs()
	if err != nil {
		log.Fail(tag, fmt.Sprintf("network policy error: %v", err))
		return 1
	}

	outputShare := ninep.DefaultOutputShare(outputDir)
	vmStatusFile := filepath.Join(outputDir, "vm-exec-status")

	// Start with defaults derived from the profile (backward-compat fallback).
	hypervisor := vmctl.HypervisorQEMU
	resources := profileToResources(profile)
	noReboot := true
	effectiveTimeout := timeout

	// Attempt to load vm-defs/dev.yaml and overlay its values.
	if def, defErr := loadVMDef(repoRoot, "dev"); defErr != nil {
		log.Fail(tag, fmt.Sprintf("failed to load vm-def: %v", defErr))
		return 1
	} else if def != nil {
		hypervisor = def.Hypervisor
		if hypervisor != vmctl.HypervisorQEMU {
			log.Fail(tag, "dev execution requires QEMU; unsupported hypervisor in vm-def")
			return 1
		}
		resources = def.Resources
		noReboot = def.NoReboot
		// Use the YAML timeout only when the caller did not specify one.
		if timeout == 0 && def.Timeout > 0 {
			effectiveTimeout = def.Timeout
		}
	}

	spec := &vmctl.VMSpec{
		Hypervisor: hypervisor,
		Resources:  resources,
		BaseImage: vmctl.ImageRef{
			Path:   overlayPath,
			Format: vmctl.DiskFormatQCOW2,
		},
		Disks: []vmctl.DiskSpec{
			{Path: srcDisk, Format: vmctl.DiskFormatRaw, ReadOnly: true, Interface: "virtio"},
			{Path: cacheDisk, Format: vmctl.DiskFormatQCOW2, Interface: "virtio"},
		},
		Shares: []vmctl.ShareSpec{{
			HostPath:      outputShare.LocalPath,
			MountTag:      outputShare.MountTag,
			SecurityModel: string(outputShare.SecurityModel),
			ID:            outputShare.ID,
		}},
		Network: vmctl.NetworkSpec{
			RawArgs: netArgs,
		},
		Display:    vmctl.DisplayNone,
		NoReboot:   noReboot,
		Timeout:    effectiveTimeout,
		StatusFile: vmStatusFile,
	}

	log.Info(tag, fmt.Sprintf("exec: %s", cmd))
	fmt.Fprintln(os.Stderr)

	ctx := context.Background()
	if effectiveTimeout > 0 {
		var cancel context.CancelFunc
		ctx, cancel = context.WithTimeout(ctx, effectiveTimeout)
		defer cancel()
	}

	hyp := &vmctl.QEMUHypervisor{Logger: nil}
	tmpDir := filepath.Join(repoRoot, "build", "vm", "tmp")
	result, err := hyp.Boot(ctx, spec, tmpDir)
	if err != nil {
		log.Fail(tag, fmt.Sprintf("vmctl boot failed: %v", err))
		return 1
	}

	if result.ExitCode == 0 {
		log.OK(tag, "Guest command completed successfully.")
	} else {
		log.Fail(tag, fmt.Sprintf("Guest command failed with exit %d.", result.ExitCode))
	}
	return result.ExitCode
}

// generateInitScript delegates to the freshly cross-compiled guest init.
// No shell fallback is accepted.
func generateInitScript(mode, cmd string) string {
	return `#!/usr/bin/env bash
set -euo pipefail
export PATH="/run/current-system/sw/bin:/run/current-system/sw/sbin:$PATH"
mkdir -p /mnt/src
if ! mountpoint -q /mnt/src; then mount -o ro /dev/vdb /mnt/src; fi
exec /mnt/src/tools/bin/vm-init "` + mode + `"
`
}
