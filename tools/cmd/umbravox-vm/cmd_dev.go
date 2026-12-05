// SPDX-License-Identifier: Apache-2.0
package main

import (
	"context"
	"fmt"
	"os"
	"path/filepath"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/disk"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/log"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/netpol"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/ninep"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/qemu"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/repo"
	"github.com/UmbraVoxResearch/vmctl"
)

// runDev handles: uv dev [--gui] — vmctl-based implementation.
// It constructs a VMSpec and delegates to QEMUHypervisor.Boot instead of
// manually assembling QEMU arguments. runDevLegacy is kept intact as the original path.
func runDev(args []string) int {
	gui := false
	for _, a := range args {
		if a == "--gui" || a == "gui" {
			gui = true
		}
	}

	mode := "interactive"
	if gui {
		mode = "gui"
	}

	repoRoot, err := repo.Root()
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}

	vmCacheDir := filepath.Join(repoRoot, "build", "vm")
	vmImagePath := filepath.Join(vmCacheDir, "image")

	if err := repo.Preflight(vmImagePath, true); err != nil {
		return 1
	}

	diskImg, err := filepath.EvalSymlinks(filepath.Join(vmImagePath, "nixos.img"))
	if err != nil {
		log.Fail(tag, fmt.Sprintf("Cannot resolve nixos.img: %v", err))
		return 1
	}

	// Source disk with interactive init script.
	tmpDir := filepath.Join(vmCacheDir, "tmp")
	if err := prepareTmpDir(tmpDir); err != nil {
		log.Fail(tag, fmt.Sprintf("Failed to prepare temp dir: %v", err))
		return 1
	}
	initScript := generateInitScript(mode, "")
	srcDisk, err := disk.CreateSourceDisk(repoRoot, tmpDir, initScript, "")
	if err != nil {
		log.Fail(tag, fmt.Sprintf("Failed to create source disk: %v", err))
		return 1
	}
	defer os.Remove(srcDisk)

	// COW overlay.
	overlayDir := filepath.Join(vmCacheDir, "tmp")
	if err := os.MkdirAll(overlayDir, 0o755); err != nil {
		log.Fail(tag, fmt.Sprintf("Failed to create overlay dir: %v", err))
		return 1
	}
	overlay, err := disk.CreateOverlay(diskImg, overlayDir)
	if err != nil {
		log.Fail(tag, fmt.Sprintf("Failed to create overlay: %v", err))
		return 1
	}
	defer overlay.Remove()

	// Persistent build cache.
	cacheDisk := filepath.Join(vmCacheDir, "build-cache.qcow2")
	if err := disk.EnsureCacheDisk(cacheDisk, "4G"); err != nil {
		log.Fail(tag, fmt.Sprintf("Failed to create cache disk: %v", err))
		return 1
	}

	// Output dir (9p share).
	outputDir := filepath.Join(repoRoot, "build", "vm-output")
	if err := freshVMOutput(outputDir); err != nil {
		log.Fail(tag, fmt.Sprintf("Failed to create output dir: %v", err))
		return 1
	}

	// Network policy.
	policyFile := filepath.Join(repoRoot, "conf/vm-network-policy.conf")
	policy, err := netpol.ParseFile(policyFile)
	if err != nil {
		log.Fail(tag, fmt.Sprintf("Failed to parse network policy: %v", err))
		return 1
	}
	netArgs, err := policy.QEMUNetArgs()
	if err != nil {
		log.Fail(tag, fmt.Sprintf("Network policy error: %v", err))
		return 1
	}

	outputShare := ninep.DefaultOutputShare(outputDir)

	display := vmctl.DisplayNone
	if gui {
		display = vmctl.DisplayGTK
		log.Info(tag, "Display: GUI (QEMU VGA window)")
	}

	// Load vm-defs/dev.yaml; fall back to hardcoded defaults.
	resources := profileToResources(qemu.ProfileDev)
	if def, defErr := loadVMDef(repoRoot, "dev"); defErr != nil {
		log.Fail(tag, fmt.Sprintf("failed to load vm-def: %v", defErr))
		return 1
	} else if def != nil {
		resources = def.Resources
	}

	spec := &vmctl.VMSpec{
		Hypervisor: vmctl.HypervisorQEMU,
		Resources:  resources,
		BaseImage: vmctl.ImageRef{
			Path:   overlay.Path,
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
		Network:  vmctl.NetworkSpec{RawArgs: netArgs},
		Display:  display,
		NoReboot: false,
	}

	res := vmctl.ResolveResources(resources)
	log.Info(tag, fmt.Sprintf("VM: %d cores, %dMB RAM | mode: %s", res.Cores, res.MemoryMB, mode))
	log.Info(tag, "Booting NixOS development VM (vmctl)...")
	fmt.Fprintln(os.Stderr)

	hyp := &vmctl.QEMUHypervisor{Logger: nil}
	result, err := hyp.Boot(context.Background(), spec, tmpDir)
	if err != nil {
		log.Fail(tag, fmt.Sprintf("vmctl boot failed: %v", err))
		return 1
	}
	return result.ExitCode
}
