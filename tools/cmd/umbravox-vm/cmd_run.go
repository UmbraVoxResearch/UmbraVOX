// SPDX-License-Identifier: Apache-2.0
package main

import (
	"context"
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"strings"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/disk"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/log"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/repo"
	"github.com/UmbraVoxResearch/vmctl"
)

// runRun handles: uv run [gui|tui|headless] [--port PORT]
//
//	uv run          → tui (default: lightweight QEMU, serial console)
//	uv run tui      → lightweight QEMU, serial console in terminal
//	uv run headless → lightweight QEMU, headless daemon mode
//	uv run gui      → lightweight QEMU with VGA display
func runRun(args []string) int {
	mode := "tui" // DEFAULT IS NOW TUI
	port := ""

	for i := 0; i < len(args); i++ {
		switch args[i] {
		case "gui":
			mode = "gui"
		case "tui":
			mode = "tui"
		case "headless":
			mode = "headless"
		case "--port":
			log.Fail(tag, "Port forwarding blocked: current VM policy does not authorize it")
			return 2
		default:
			log.Fail(tag, "Unknown run option: "+args[i])
			return 2
		}
	}

	// All modes use lightweight QEMU runtime image.
	// GUI mode: QEMU with VGA display. TUI/headless: QEMU with serial console.
	return runRunQEMUAll(mode, port)
}

// canDisplayGUI checks whether a GUI window can be opened.
func canDisplayGUI() bool {
	// X11/Wayland: DISPLAY or WAYLAND_DISPLAY must be set
	if os.Getenv("DISPLAY") != "" || os.Getenv("WAYLAND_DISPLAY") != "" {
		return true
	}
	// SSH sessions, containers, headless servers → no GUI
	return false
}

// runRunQEMU boots the runtime bundle in a lightweight QEMU VM with VGA
// display using QEMUHypervisor.Boot from the vmctl package.
// runRunQEMUAll runs the app in the lightweight QEMU runtime image.
// mode: "gui" (VGA display), "tui" (serial console), "headless" (serial, no input)
func runRunQEMUAll(mode, port string) int {
	useGUI := mode == "gui" && canDisplayGUI()
	if mode == "gui" && !canDisplayGUI() {
		log.Info(tag, "No display available, falling back to TUI (serial console)")
	}
	return runRunQEMUInner(useGUI, port)
}

func runRunQEMU(port string) int {
	return runRunQEMUInner(true, port)
}

func runRunQEMUInner(useGUI bool, port string) int {

	repoRoot, err := repo.Root()
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	if err := runtimeInputs(repoRoot); err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	disks, err := prepareRuntimeDisks(repoRoot)
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	defer disks.cleanup()

	// 5. Resolve network from policy file
	outputDir := filepath.Join(repoRoot, "build", "vm-output")
	if err := runtimeOutputDir(outputDir, useGUI); err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	netArgs, err := policyNetArgs(repoRoot, "Failed to parse network policy", "Network policy error")
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	if port != "" {
		log.Fail(tag, "Port forwarding blocked by policy")
		return 2
	}
	spec, err := runtimeSpec(repoRoot, disks, outputDir, netArgs, useGUI)
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	return bootRuntime(spec, disks.tmpDir, outputDir, useGUI)
}

// runtimeInputs checks for the runtime bundle and the runtime image.
func runtimeInputs(repoRoot string) error {
	// 1. Check runtime bundle
	runtimeBin := filepath.Join(repoRoot, "build", "runtime", "bin", "umbravox")
	if _, err := os.Stat(runtimeBin); err != nil {
		return errors.New("No runtime bundle. Run ./uv build first.")
	}
	// 2. Check / auto-build QEMU runtime image
	if _, err := os.Stat(runtimeImageDir(repoRoot)); err != nil {
		return errors.New("QEMU runtime image missing; run ./uv vm build-runtime-image first.")
	}
	return nil
}

func runtimeImageDir(repoRoot string) string {
	return filepath.Join(repoRoot, "build", "vm", "runtime-qemu-image")
}

// runtimeDisks are the app disk and the overlay of one `./uv run`.
type runtimeDisks struct {
	tmpDir, appDisk, overlayPath string
	cleanup                      func()
}

func prepareRuntimeDisks(repoRoot string) (*runtimeDisks, error) {
	// 3. Create app disk from build/runtime/
	bundleDir := filepath.Join(repoRoot, "build", "runtime")
	d := &runtimeDisks{tmpDir: filepath.Join(repoRoot, "build", "vm", "tmp")}
	if err := prepareTmpDir(d.tmpDir); err != nil {
		return nil, fmt.Errorf("Failed to create tmp dir: %v", err)
	}
	d.appDisk = filepath.Join(d.tmpDir, "app-disk-qemu-v2.ext2")
	if err := (&vmctl.DiskManager{}).CreateAppDisk(bundleDir, d.appDisk); err != nil {
		return nil, fmt.Errorf("Failed to create app disk: %v", err)
	}
	d.cleanup = func() { os.Remove(d.appDisk) }

	// 4. Resolve base image and create qcow2 overlay
	diskImg, err := filepath.EvalSymlinks(filepath.Join(runtimeImageDir(repoRoot), "nixos.img"))
	if err != nil {
		d.cleanup()
		return nil, fmt.Errorf("Cannot resolve runtime QEMU image: %v", err)
	}
	overlay, err := disk.CreateOverlay(diskImg, d.tmpDir)
	if err != nil {
		d.cleanup()
		return nil, fmt.Errorf("Failed to create overlay: %v", err)
	}
	d.overlayPath = overlay.Path
	d.cleanup = func() {
		overlay.Remove()
		os.Remove(d.appDisk)
	}
	return d, nil
}

// runtimeOutputDir starts a fresh output share holding the run mode.
func runtimeOutputDir(outputDir string, useGUI bool) error {
	if err := freshVMOutput(outputDir); err != nil {
		return err
	}
	// The runtime image reads one word from this share to pick the terminal
	// the application runs on: tty1 for the GUI window, ttyS0 for the serial
	// console (the image's own default is the VGA console, so without this
	// `./uv run` on a headless host showed nothing of the application).
	runMode := "serial"
	if useGUI {
		runMode = "vga"
	}
	if err := os.WriteFile(filepath.Join(outputDir, "run-mode"), []byte(runMode+"\n"), 0o644); err != nil {
		return fmt.Errorf("Failed to write run-mode file: %v", err)
	}
	return nil
}

// runtimeSpec is the runtime VM: the image overlay, the read-only app disk
// and the output share, sized by vm-defs/runtime-qemu.yaml or 25%.
func runtimeSpec(repoRoot string, disks *runtimeDisks, outputDir string, netArgs string, useGUI bool) (*vmctl.VMSpec, error) {
	resources := vmctl.Resources{Fraction: 25}
	def, err := loadVMDef(repoRoot, "runtime-qemu")
	if err != nil {
		return nil, fmt.Errorf("failed to load vm-def: %v", err)
	}
	if def != nil {
		resources = def.Resources
	}
	spec := &vmctl.VMSpec{
		Hypervisor: vmctl.HypervisorQEMU,
		Resources:  resources,
		BaseImage: vmctl.ImageRef{
			Path:   disks.overlayPath,
			Format: vmctl.DiskFormatQCOW2,
		},
		Disks: []vmctl.DiskSpec{
			{
				Path:      disks.appDisk,
				Format:    vmctl.DiskFormatExt2,
				ReadOnly:  true,
				Interface: "virtio",
			},
		},
		Shares:  []vmctl.ShareSpec{outputShareSpec(outputDir)},
		Network: vmctl.NetworkSpec{RawArgs: netArgs},
	}
	if useGUI {
		spec.Display = vmctl.DisplayGTK
	}
	return spec, nil
}

// bootRuntime boots the runtime VM and reports the application's exit status.
func bootRuntime(spec *vmctl.VMSpec, tmpDir, outputDir string, useGUI bool) int {
	res := vmctl.ResolveResources(spec.Resources)
	displayLabel := "serial console"
	if useGUI {
		displayLabel = "GUI (QEMU VGA window)"
	}
	log.Warn(tag, "Research runtime only; not a secure MVP or sensitive-use release")
	log.Info(tag, fmt.Sprintf("VM: %d cores, %dMB RAM | %s (runtime image, vmctl)", res.Cores, res.MemoryMB, displayLabel))
	fmt.Fprintln(os.Stderr)

	// 8. Boot via QEMUHypervisor
	result, err := (&vmctl.QEMUHypervisor{}).Boot(context.Background(), spec, tmpDir)
	if err != nil {
		log.Fail(tag, fmt.Sprintf("QEMU error: %v", err))
		return 1
	}
	// The runtime service records the application's exit status in the share
	// before it powers the VM off (seeds older than that write nothing).
	if status, err := os.ReadFile(filepath.Join(outputDir, "umbravox-exit-status")); err == nil {
		if code := strings.TrimSpace(string(status)); code != "" {
			log.Info(tag, "Application exit status: "+code)
		}
	}
	return result.ExitCode
}
