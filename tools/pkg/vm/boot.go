// SPDX-License-Identifier: Apache-2.0
// Package vm provides a unified VM boot factory for UmbraVOX.
//
// All VM types (dev, builder, signal, etc.) share the same boot pattern:
// create overlay, ensure scratch disk, set up 9p shares, launch QEMU,
// wait for completion, extract exit status. This package encapsulates
// that pattern.
package vm

import (
	"context"
	"fmt"
	"os"
	"os/exec"
	"path/filepath"
	"time"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/disk"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/log"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/ninep"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/qemu"
	"github.com/UmbraVoxResearch/vmctl"
)

const tag = "VM"

// BootConfig describes how to boot a VM.
type BootConfig struct {
	// BaseImage is the path to the NixOS .img file (raw format).
	BaseImage string

	// Profile controls resource scaling (Dev=50%, Build=75%, Runtime=25%).
	Profile qemu.VMProfile

	// SourceDisk is an optional ext2 source disk (read-only, /dev/vdb).
	SourceDisk string

	// ScratchSize is the size of the persistent scratch/cache qcow2 disk.
	// Empty string means no scratch disk. Examples: "4G", "100G".
	ScratchSize string

	// ScratchPath is the path to the scratch disk. If empty and ScratchSize
	// is set, defaults to <TmpDir>/scratch.qcow2.
	ScratchPath string

	// OutputDir is the host directory exposed as a 9p share (mount_tag=output).
	// Empty string means no 9p share.
	OutputDir string

	// StatusFile is the filename within OutputDir to read for guest exit code.
	// Empty string means don't check (return QEMU exit code directly).
	StatusFile string

	// Network is the QEMU network argument string.
	// Examples: "-nic none", "-nic user,model=virtio"
	Network string

	// Display controls the QEMU display mode.
	Display qemu.DisplayMode

	// NoReboot adds -no-reboot (VM powers off instead of rebooting on exit).
	NoReboot bool

	// Timeout is the maximum time to wait for the VM. 0 means no timeout.
	Timeout time.Duration

	// TmpDir is where overlay and temp files are created.
	TmpDir string

	// Interactive connects stdin to the VM.
	Interactive bool
}

// BootResult contains the outcome of a VM boot.
type BootResult struct {
	// ExitCode is the guest exit code (from StatusFile) or QEMU exit code.
	ExitCode int

	// QEMUExitCode is the raw QEMU process exit code.
	QEMUExitCode int
}

// Boot launches a QEMU VM with the given configuration.
func Boot(cfg BootConfig) (*BootResult, error) {
	if cfg.TmpDir == "" {
		return nil, fmt.Errorf("TmpDir is required")
	}
	if err := os.MkdirAll(cfg.TmpDir, 0o755); err != nil { // #nosec G301 -- build directory, needs traversal
		return nil, fmt.Errorf("create tmp dir: %w", err)
	}

	// Resolve base image (follow symlinks)
	diskImg, err := filepath.EvalSymlinks(cfg.BaseImage)
	if err != nil {
		diskImg = cfg.BaseImage
	}

	// Create COW overlay
	overlay, err := disk.CreateOverlay(diskImg, cfg.TmpDir)
	if err != nil {
		return nil, fmt.Errorf("create overlay: %w", err)
	}
	defer overlay.Remove()

	qcfg, err := bootConfig(cfg, overlay.Path)
	if err != nil {
		return nil, err
	}

	log.Info(tag, fmt.Sprintf("Boot: %d cores, %dMB RAM | net: %s",
		qcfg.SMP, qcfg.MemoryMB, qcfg.NetArgs))

	// Boot QEMU
	args := qcfg.Args()
	var cmd *exec.Cmd
	ctx := context.Background()
	if cfg.Timeout > 0 {
		var cancel context.CancelFunc
		ctx, cancel = context.WithTimeout(ctx, cfg.Timeout)
		defer cancel()
		cmd = exec.CommandContext(ctx, "qemu-system-x86_64", args...)
	} else {
		cmd = exec.Command("qemu-system-x86_64", args...)
	}

	if cfg.Interactive {
		cmd.Stdin = os.Stdin
	}
	cmd.Stdout = os.Stdout
	cmd.Stderr = os.Stderr

	return runQEMU(ctx, cfg, cmd)
}

// bootConfig builds the QEMU configuration and creates what it refers to.
func bootConfig(cfg BootConfig, overlayPath string) (*qemu.Config, error) {
	qcfg := qemu.ProfileConfig(cfg.Profile)
	qcfg.Display = cfg.Display
	qcfg.NoReboot = cfg.NoReboot
	qcfg.Timeout = cfg.Timeout

	// Drives: overlay is always first (/dev/vda)
	qcfg.Drives = []qemu.Drive{
		{Interface: "virtio", Format: qemu.FormatQCOW2, File: overlayPath},
	}

	// Source disk (/dev/vdb, read-only)
	if cfg.SourceDisk != "" {
		qcfg.Drives = append(qcfg.Drives, qemu.Drive{
			Interface: "virtio", Format: qemu.FormatRaw,
			File: cfg.SourceDisk, ReadOnly: true,
		})
	}

	// Scratch disk (/dev/vdc, persistent)
	if cfg.ScratchSize != "" {
		scratch, err := scratchDrive(cfg)
		if err != nil {
			return nil, err
		}
		qcfg.Drives = append(qcfg.Drives, scratch)
	}

	// 9p output share
	if cfg.OutputDir != "" {
		if err := os.MkdirAll(cfg.OutputDir, 0o755); err != nil { // #nosec G301 -- build directory, needs traversal
			return nil, fmt.Errorf("create output dir: %w", err)
		}
		share := ninep.DefaultOutputShare(cfg.OutputDir)
		qcfg.VirtFS = []qemu.VirtFS{{
			LocalPath:     share.LocalPath,
			MountTag:      share.MountTag,
			SecurityModel: string(share.SecurityModel),
			ID:            share.ID,
		}}
	}

	// Network
	if cfg.Network != "" {
		qcfg.NetArgs = cfg.Network
	}
	return &qcfg, nil
}

func scratchDrive(cfg BootConfig) (qemu.Drive, error) {
	scratchPath := cfg.ScratchPath
	if scratchPath == "" {
		scratchPath = filepath.Join(cfg.TmpDir, "scratch.qcow2")
	}
	if err := disk.EnsureCacheDisk(scratchPath, cfg.ScratchSize); err != nil {
		return qemu.Drive{}, fmt.Errorf("create scratch disk: %w", err)
	}
	return qemu.Drive{Interface: "virtio", Format: qemu.FormatQCOW2, File: scratchPath}, nil
}

// clearStatus returns the guest status file, cleared, or "" when none is
// wanted.
func clearStatus(cfg BootConfig) (string, error) {
	if cfg.StatusFile == "" {
		return "", nil
	}
	if cfg.OutputDir == "" {
		return "", fmt.Errorf("status file requires output directory")
	}
	statusPath := filepath.Join(cfg.OutputDir, cfg.StatusFile)
	if err := vmctl.ClearGuestStatus(statusPath); err != nil {
		return "", err
	}
	return statusPath, nil
}

func runQEMU(ctx context.Context, cfg BootConfig, cmd *exec.Cmd) (*BootResult, error) {
	statusPath, err := clearStatus(cfg)
	if err != nil {
		return nil, err
	}
	qemuErr := cmd.Run()
	result := &BootResult{}

	if qemuErr != nil {
		exitErr, ok := qemuErr.(*exec.ExitError)
		if !ok {
			return nil, fmt.Errorf("qemu error: %w", qemuErr)
		}
		result.QEMUExitCode = exitErr.ExitCode()
	}

	if statusPath == "" {
		result.ExitCode = result.QEMUExitCode
		return result, nil
	}
	code, err := vmctl.ReadGuestStatus(ctx, statusPath, qemuErr)
	if err != nil {
		return nil, err
	}
	result.ExitCode = code
	return result, nil
}
