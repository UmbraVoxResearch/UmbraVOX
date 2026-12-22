// SPDX-License-Identifier: Apache-2.0

package vmctl

import (
	"context"
	"errors"
	"fmt"
	"os"
	"os/exec"
	"strconv"
	"strings"
)

// QEMUHypervisor implements the Hypervisor interface using QEMU/KVM.
type QEMUHypervisor struct {
	Logger Logger
}

// Preflight checks that qemu-system-x86_64 is on PATH and /dev/kvm exists.
func (h *QEMUHypervisor) Preflight() error {
	return PreflightQEMU()
}

// Boot converts the VMSpec into QEMU arguments, launches
// qemu-system-x86_64, and blocks until the process exits or ctx is
// cancelled. The returned Result carries the exit code read from
// spec.StatusFile when set, or the hypervisor process exit code.
func (h *QEMUHypervisor) Boot(ctx context.Context, spec *VMSpec, tmpDir string) (*Result, error) {
	res := ResolveResources(spec.Resources)
	args := qemuArgs(spec, res)

	// Launch QEMU.
	qemuBin := "qemu-system-x86_64"
	if h.Logger != nil {
		h.Logger.Info("qemu", fmt.Sprintf("launching %s (%d cores, %d MB RAM)", qemuBin, res.Cores, res.MemoryMB))
	}

	cmd := exec.CommandContext(ctx, qemuBin, args...)
	return runGuest(ctx, cmd, spec, "QEMUHypervisor")
}

// qemuArgs assembles the QEMU argument list.
func qemuArgs(spec *VMSpec, res Resources) []string {
	// CPU model: "host", not "max".  With KVM (including nested KVM, where
	// the build host is itself a QEMU guest) "-cpu max" advertises vector
	// extensions that the underlying hardware cannot execute; verified crypto
	// libraries (HACL*) select them via CPUID at runtime and die with SIGILL
	// (observed: every HMAC-SHA-512 FFI call).  "-cpu host" exposes only the
	// features the real CPU supports, which is the configuration the produced
	// binaries must run under anyway.
	args := []string{
		"-machine", "q35,accel=kvm",
		"-cpu", "host",
		"-m", strconv.Itoa(res.MemoryMB),
		"-smp", strconv.Itoa(res.Cores),
	}
	args = append(args, qemuStorageArgs(spec)...)

	// Network.
	netArgs := spec.Network.RawArgs
	if netArgs == "" {
		netArgs = spec.Network.Mode.QEMUNetArgs()
	}
	if netArgs != "" {
		args = append(args, strings.Fields(netArgs)...)
	}

	args = append(args, qemuBootArgs(spec.Boot)...)

	// Display.
	switch spec.Display {
	case DisplayGTK:
		args = append(args, "-display", "gtk", "-vga", "std")
	default:
		args = append(args, "-nographic", "-nodefaults", "-serial", "stdio")
	}

	if spec.NoReboot {
		args = append(args, "-no-reboot")
	}
	return args
}

// qemuStorageArgs lists the drives and the 9p shares.
func qemuStorageArgs(spec *VMSpec) []string {
	var args []string
	// Base image as the first drive.
	if spec.BaseImage.Path != "" {
		driveSpec := fmt.Sprintf("if=virtio,format=%s,file=%s",
			diskFormatQEMU(spec.BaseImage.Format), spec.BaseImage.Path)
		args = append(args, "-drive", driveSpec)
	}

	// Additional drives.
	for _, d := range spec.Disks {
		args = append(args, "-drive", qemuDriveSpec(d))
	}

	// VirtFS / 9p shares.
	for _, s := range spec.Shares {
		secModel := s.SecurityModel
		if secModel == "" {
			secModel = "mapped-xattr"
		}
		fsSpec := fmt.Sprintf("local,path=%s,mount_tag=%s,security_model=%s,id=%s",
			s.HostPath, s.MountTag, secModel, s.ID)
		args = append(args, "-virtfs", fsSpec)
	}
	return args
}

// qemuBootArgs is the direct-kernel boot.
func qemuBootArgs(boot *BootSpec) []string {
	if boot == nil {
		return nil
	}
	var args []string
	if boot.KernelPath != "" {
		args = append(args, "-kernel", boot.KernelPath)
	}
	if boot.InitrdPath != "" {
		args = append(args, "-initrd", boot.InitrdPath)
	}
	if boot.KernelArgs != "" {
		args = append(args, "-append", boot.KernelArgs)
	}
	return args
}

// runGuest runs the hypervisor process on the console and judges the run; who
// names the hypervisor in an error.
func runGuest(ctx context.Context, cmd *exec.Cmd, spec *VMSpec, who string) (*Result, error) {
	cmd.Stdin = os.Stdin
	cmd.Stdout = os.Stdout
	cmd.Stderr = os.Stderr

	if err := ClearGuestStatus(spec.StatusFile); err != nil {
		return nil, err
	}
	runErr := cmd.Run()

	// Required guest evidence takes precedence over a clean shutdown alone.
	if spec.StatusFile != "" {
		code, err := ReadGuestStatus(ctx, spec.StatusFile, runErr)
		if err != nil {
			return nil, err
		}
		return &Result{StatusFile: spec.StatusFile, ExitCode: code}, nil
	}
	if err := ctx.Err(); err != nil {
		return nil, err
	}
	return processResult(runErr, who)
}

// processResult takes the exit status of the process as the result.
func processResult(runErr error, who string) (*Result, error) {
	result := &Result{}
	if runErr != nil {
		var exitErr *exec.ExitError
		if !errors.As(runErr, &exitErr) {
			return nil, fmt.Errorf("%s: %w", who, runErr)
		}
		result.ExitCode = exitErr.ExitCode()
	}
	return result, nil
}

// Supports reports whether the QEMU backend supports the given feature.
// QEMU/KVM supports all currently defined features.
func (h *QEMUHypervisor) Supports(feature Feature) bool {
	switch feature {
	case Feature9P, FeatureGUI, FeatureResize:
		return true
	default:
		return true
	}
}

// qemuDriveSpec renders one additional drive as a -drive argument.
func qemuDriveSpec(d DiskSpec) string {
	iface := d.Interface
	if iface == "" {
		iface = "virtio"
	}
	spec := fmt.Sprintf("if=%s,format=%s,file=%s", iface, diskFormatQEMU(d.Format), d.Path)
	if d.ReadOnly {
		spec += ",readonly=on"
	}
	if d.Discard != "" {
		spec += ",discard=" + d.Discard
	}
	if d.DetectZeroes != "" {
		spec += ",detect-zeroes=" + d.DetectZeroes
	}
	return spec
}

// diskFormatQEMU maps DiskFormat to the string QEMU expects in -drive format=.
func diskFormatQEMU(f DiskFormat) string {
	switch f {
	case DiskFormatQCOW2:
		return "qcow2"
	case DiskFormatRaw, DiskFormatExt2, DiskFormatExt4:
		// ext2/ext4 images are raw block images from QEMU's perspective.
		return "raw"
	default:
		return "raw"
	}
}
