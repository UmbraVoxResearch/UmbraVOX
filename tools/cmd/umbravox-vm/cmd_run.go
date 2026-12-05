// SPDX-License-Identifier: Apache-2.0
package main

import (
	"context"
	"fmt"
	"os"
	"path/filepath"
	"strings"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/disk"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/log"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/netpol"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/ninep"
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

	// 1. Check runtime bundle
	runtimeBin := filepath.Join(repoRoot, "build", "runtime", "bin", "umbravox")
	if _, err := os.Stat(runtimeBin); err != nil {
		log.Fail(tag, "No runtime bundle. Run ./uv build first.")
		return 1
	}

	// 2. Check / auto-build QEMU runtime image
	runtimeImageDir := filepath.Join(repoRoot, "build", "vm", "runtime-qemu-image")
	if _, err := os.Stat(runtimeImageDir); err != nil {
		log.Fail(tag, "QEMU runtime image missing; run ./uv vm build-runtime-image first.")
		return 1

	}

	// 3. Create app disk from build/runtime/
	bundleDir := filepath.Join(repoRoot, "build", "runtime")
	tmpDir := filepath.Join(repoRoot, "build", "vm", "tmp")
	if err := prepareTmpDir(tmpDir); err != nil {
		log.Fail(tag, fmt.Sprintf("Failed to create tmp dir: %v", err))
		return 1
	}
	appDiskPath := filepath.Join(tmpDir, "app-disk-qemu-v2.ext2")
	if err := (&vmctl.DiskManager{}).CreateAppDisk(bundleDir, appDiskPath); err != nil {
		log.Fail(tag, fmt.Sprintf("Failed to create app disk: %v", err))
		return 1
	}
	defer os.Remove(appDiskPath)

	// 4. Resolve base image and create qcow2 overlay
	diskImg, err := filepath.EvalSymlinks(filepath.Join(runtimeImageDir, "nixos.img"))
	if err != nil {
		log.Fail(tag, fmt.Sprintf("Cannot resolve runtime QEMU image: %v", err))
		return 1
	}
	overlay, err := disk.CreateOverlay(diskImg, tmpDir)
	if err != nil {
		log.Fail(tag, fmt.Sprintf("Failed to create overlay: %v", err))
		return 1
	}
	defer overlay.Remove()

	// 5. Resolve network from policy file
	outputDir := filepath.Join(repoRoot, "build", "vm-output")
	if err := freshVMOutput(outputDir); err != nil {
		log.Fail(tag, err.Error())
		return 1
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
		log.Fail(tag, fmt.Sprintf("Failed to write run-mode file: %v", err))
		return 1
	}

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

	if port != "" {
		log.Fail(tag, "Port forwarding blocked by policy")
		return 2
	}

	// 6. Build output share for guest-written results
	outputShare := ninep.DefaultOutputShare(outputDir)

	// 7. Construct VMSpec: load from vm-defs/runtime-qemu.yaml, fall back to 25%.
	resources := vmctl.Resources{Fraction: 25}
	if def, defErr := loadVMDef(repoRoot, "runtime-qemu"); defErr != nil {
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
			{
				Path:      appDiskPath,
				Format:    vmctl.DiskFormatExt2,
				ReadOnly:  true,
				Interface: "virtio",
			},
		},
		Shares: []vmctl.ShareSpec{
			{
				HostPath:      outputShare.LocalPath,
				MountTag:      outputShare.MountTag,
				SecurityModel: string(outputShare.SecurityModel),
				ID:            outputShare.ID,
			},
		},
		Network: vmctl.NetworkSpec{RawArgs: netArgs},
	}
	if useGUI {
		spec.Display = vmctl.DisplayGTK
	}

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
