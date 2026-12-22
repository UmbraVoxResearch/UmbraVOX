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
	srcDisk, err = execSourceDisk(repoRoot, tmpDir, cmd)
	if err != nil {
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

// execSourceDisk clears tmpDir and builds the source disk of an exec run.
func execSourceDisk(repoRoot, tmpDir, cmd string) (string, error) {
	if err := prepareTmpDir(tmpDir); err != nil {
		return "", fmt.Errorf("failed to prepare temp dir: %w", err)
	}
	srcDisk, err := disk.CreateSourceDisk(repoRoot, tmpDir, generateInitScript("exec", cmd), cmd)
	if err != nil {
		return srcDisk, fmt.Errorf("failed to create source disk: %w", err)
	}
	return srcDisk, nil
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
	netArgs, err := policyNetArgs(repoRoot, "failed to parse network policy", "network policy error")
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	outputShare := outputShareSpec(outputDir)

	settings, err := devVMSettings(repoRoot, profile, timeout)
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}

	spec := &vmctl.VMSpec{
		Hypervisor: settings.hypervisor,
		Resources:  settings.resources,
		BaseImage: vmctl.ImageRef{
			Path:   overlayPath,
			Format: vmctl.DiskFormatQCOW2,
		},
		Disks:  devDisks(srcDisk, cacheDisk),
		Shares: []vmctl.ShareSpec{outputShare},
		Network: vmctl.NetworkSpec{
			RawArgs: netArgs,
		},
		Display:    vmctl.DisplayNone,
		NoReboot:   settings.noReboot,
		Timeout:    settings.timeout,
		StatusFile: filepath.Join(outputDir, "vm-exec-status"),
	}

	log.Info(tag, fmt.Sprintf("exec: %s", cmd))
	fmt.Fprintln(os.Stderr)
	return bootGuestCommand(spec, filepath.Join(repoRoot, "build", "vm", "tmp"))
}

// policyNetArgs reads conf/vm-network-policy.conf and returns its QEMU
// network arguments; the prefixes start the two error texts.
func policyNetArgs(repoRoot, parsePrefix, argsPrefix string) (string, error) {
	policy, err := netpol.ParseFile(filepath.Join(repoRoot, "conf/vm-network-policy.conf"))
	if err != nil {
		return "", fmt.Errorf("%s: %v", parsePrefix, err)
	}
	netArgs, err := policy.QEMUNetArgs()
	if err != nil {
		return "", fmt.Errorf("%s: %v", argsPrefix, err)
	}
	return netArgs, nil
}

// outputShareSpec is the 9p share the guest writes its results to.
func outputShareSpec(outputDir string) vmctl.ShareSpec {
	share := ninep.DefaultOutputShare(outputDir)
	return vmctl.ShareSpec{
		HostPath:      share.LocalPath,
		MountTag:      share.MountTag,
		SecurityModel: string(share.SecurityModel),
		ID:            share.ID,
	}
}

// devDisks are the dev VM's disks after its root: the read-only source disk
// and the build cache.
func devDisks(srcDisk, cacheDisk string) []vmctl.DiskSpec {
	return []vmctl.DiskSpec{
		{Path: srcDisk, Format: vmctl.DiskFormatRaw, ReadOnly: true, Interface: "virtio"},
		{Path: cacheDisk, Format: vmctl.DiskFormatQCOW2, Interface: "virtio"},
	}
}

type vmSettings struct {
	hypervisor vmctl.HypervisorType
	resources  vmctl.Resources
	noReboot   bool
	timeout    time.Duration
}

// devVMSettings overlays vm-defs/dev.yaml on the profile's defaults.
func devVMSettings(repoRoot string, profile qemu.VMProfile, timeout time.Duration) (vmSettings, error) {
	// Start with defaults derived from the profile (backward-compat fallback).
	s := vmSettings{vmctl.HypervisorQEMU, profileToResources(profile), true, timeout}

	// Attempt to load vm-defs/dev.yaml and overlay its values.
	def, err := loadVMDef(repoRoot, "dev")
	if err != nil {
		return s, fmt.Errorf("failed to load vm-def: %v", err)
	}
	if def == nil {
		return s, nil
	}
	if def.Hypervisor != vmctl.HypervisorQEMU {
		return s, fmt.Errorf("dev execution requires QEMU; unsupported hypervisor in vm-def")
	}
	s.hypervisor, s.resources, s.noReboot = def.Hypervisor, def.Resources, def.NoReboot
	// Use the YAML timeout only when the caller did not specify one.
	if timeout == 0 && def.Timeout > 0 {
		s.timeout = def.Timeout
	}
	return s, nil
}

// bootGuestCommand boots spec under its timeout and reports the guest's exit.
func bootGuestCommand(spec *vmctl.VMSpec, tmpDir string) int {
	ctx := context.Background()
	if spec.Timeout > 0 {
		var cancel context.CancelFunc
		ctx, cancel = context.WithTimeout(ctx, spec.Timeout)
		defer cancel()
	}

	hyp := &vmctl.QEMUHypervisor{Logger: nil}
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
