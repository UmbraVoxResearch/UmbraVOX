// SPDX-License-Identifier: Apache-2.0
package main

import (
	"context"
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"slices"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/disk"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/log"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/qemu"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/repo"
	"github.com/UmbraVoxResearch/vmctl"
)

// runDev handles: uv dev [--gui] — vmctl-based implementation.
// It constructs a VMSpec and delegates to QEMUHypervisor.Boot instead of
// manually assembling QEMU arguments. runDevLegacy is kept intact as the original path.
func runDev(args []string) int {
	gui := slices.ContainsFunc(args, func(a string) bool { return a == "--gui" || a == "gui" })

	mode := "interactive"
	if gui {
		mode = "gui"
	}

	repoRoot, err := repo.Root()
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}

	disks, err := prepareDevDisks(repoRoot, mode)
	if errors.Is(err, errPreflight) {
		return 1
	}
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	defer disks.cleanup()

	// Network policy.
	netArgs, err := policyNetArgs(repoRoot, "Failed to parse network policy", "Network policy error")
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	outputShare := outputShareSpec(disks.outputDir)

	display := devDisplay(gui)

	resources, err := devShellResources(repoRoot)
	if err != nil {
		log.Fail(tag, fmt.Sprintf("failed to load vm-def: %v", err))
		return 1
	}

	spec := &vmctl.VMSpec{
		Hypervisor: vmctl.HypervisorQEMU,
		Resources:  resources,
		BaseImage: vmctl.ImageRef{
			Path:   disks.overlayPath,
			Format: vmctl.DiskFormatQCOW2,
		},
		Disks:    devDisks(disks.srcDisk, disks.cacheDisk),
		Shares:   []vmctl.ShareSpec{outputShare},
		Network:  vmctl.NetworkSpec{RawArgs: netArgs},
		Display:  display,
		NoReboot: false,
	}
	return bootDevShell(spec, disks.tmpDir, mode)
}

func devDisplay(gui bool) vmctl.DisplayMode {
	if !gui {
		return vmctl.DisplayNone
	}
	log.Info(tag, "Display: GUI (QEMU VGA window)")
	return vmctl.DisplayGTK
}

// devShellResources loads vm-defs/dev.yaml; without it the profile's defaults.
func devShellResources(repoRoot string) (vmctl.Resources, error) {
	def, err := loadVMDef(repoRoot, "dev")
	if err != nil || def == nil {
		return profileToResources(qemu.ProfileDev), err
	}
	return def.Resources, nil
}

// bootDevShell boots the interactive VM and returns the guest's exit code.
func bootDevShell(spec *vmctl.VMSpec, tmpDir, mode string) int {
	res := vmctl.ResolveResources(spec.Resources)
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

// errPreflight: repo.Preflight refused; runDev exits without a line of its own.
var errPreflight = errors.New("preflight refused")

// devRunDisks is what an interactive dev VM boots from and writes to.
type devRunDisks struct {
	tmpDir, srcDisk, overlayPath, cacheDisk, outputDir string
	cleanup                                            func()
}

// prepareDevDisks creates the interactive source disk, the overlay, the cache
// disk and the output directory.  On an error nothing temporary is left.
func prepareDevDisks(repoRoot, mode string) (*devRunDisks, error) {
	vmCacheDir := filepath.Join(repoRoot, "build", "vm")
	vmImagePath := filepath.Join(vmCacheDir, "image")

	if err := repo.Preflight(vmImagePath, true); err != nil {
		return nil, errPreflight
	}

	diskImg, err := filepath.EvalSymlinks(filepath.Join(vmImagePath, "nixos.img"))
	if err != nil {
		return nil, fmt.Errorf("Cannot resolve nixos.img: %v", err)
	}

	// Source disk with interactive init script.
	d := &devRunDisks{tmpDir: filepath.Join(vmCacheDir, "tmp")}
	if err := prepareTmpDir(d.tmpDir); err != nil {
		return nil, fmt.Errorf("Failed to prepare temp dir: %v", err)
	}
	d.srcDisk, err = disk.CreateSourceDisk(repoRoot, d.tmpDir, generateInitScript(mode, ""), "")
	if err != nil {
		return nil, fmt.Errorf("Failed to create source disk: %v", err)
	}
	d.cleanup = func() { os.Remove(d.srcDisk) }
	if err := d.addWritable(repoRoot, vmCacheDir, diskImg); err != nil {
		d.cleanup()
		return nil, err
	}
	return d, nil
}

// addWritable adds the overlay, the build cache and the 9p output directory.
func (d *devRunDisks) addWritable(repoRoot, vmCacheDir, diskImg string) error {
	// COW overlay.
	overlayDir := filepath.Join(vmCacheDir, "tmp")
	if err := os.MkdirAll(overlayDir, 0o755); err != nil {
		return fmt.Errorf("Failed to create overlay dir: %v", err)
	}
	overlay, err := disk.CreateOverlay(diskImg, overlayDir)
	if err != nil {
		return fmt.Errorf("Failed to create overlay: %v", err)
	}
	d.overlayPath = overlay.Path
	d.cleanup = func() {
		overlay.Remove()
		os.Remove(d.srcDisk)
	}

	// Persistent build cache.
	d.cacheDisk = filepath.Join(vmCacheDir, "build-cache.qcow2")
	if err := disk.EnsureCacheDisk(d.cacheDisk, "4G"); err != nil {
		return fmt.Errorf("Failed to create cache disk: %v", err)
	}

	// Output dir (9p share).
	d.outputDir = filepath.Join(repoRoot, "build", "vm-output")
	if err := freshVMOutput(d.outputDir); err != nil {
		return fmt.Errorf("Failed to create output dir: %v", err)
	}
	return nil
}
