// SPDX-License-Identifier: Apache-2.0
package main

import (
	"bufio"
	"compress/gzip"
	"context"
	"encoding/hex"
	"encoding/json"
	"fmt"
	"net/http"
	"os"
	"os/exec"
	"path/filepath"
	"strings"
	"time"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/disk"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/download"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/log"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/netproxy"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/ninep"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/qemu"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/repo"
	"github.com/UmbraVoxResearch/vmctl"
)

const (
	// The GitHub release tag is v0.5.0; the asset is umbravox-builder.img.gz.
	// (builder-v0.5.0 is not a release tag and returns HTTP 404.)
	builderVersionDefault = "v0.5.0"
	// builderVersionWithoutBuildTarget is the seed that runs
	// `nix build .#vm-image` unconditionally. It never read the build target
	// the runtime-image path left in the output share, so with that seed a
	// "runtime image" build rebuilds the 27GB dev image (observed
	// 2026-12-05, M40.73). Every later seed is published from
	// nix/vm-builder.nix, which honours build-target.
	builderVersionWithoutBuildTarget = "v0.5.0"
	scratchSize                      = "100G"
)

var (
	builderVersion = builderVersionDefault
	builderBaseURL = "https://github.com/UmbraVoxResearch/UmbraVOX/releases/download/" + builderVersionDefault
)

func init() {
	if v := os.Getenv("UMBRAVOX_BUILDER_VERSION"); v != "" {
		builderVersion = v
		builderBaseURL = "https://github.com/UmbraVoxResearch/UmbraVOX/releases/download/" + v
	}
}

// runVM handles: uv vm <action>
func runVM(args []string) int {
	if len(args) == 0 {
		printVMHelp()
		return 0
	}

	action := args[0]
	rest := args[1:]

	switch action {
	case "build-image":
		return vmBuildImage(rest)
	case "build-runtime-image":
		return vmBuildRuntimeImage(rest)
	case "clean-image":
		return vmCleanImage(rest)
	case "sparsify":
		return vmSparsify()
	case "smoke":
		return vmSmoke(rest)
	case "seed":
		// Legacy — redirect to appropriate new command
		log.Warn(tag, "Seed commands removed. Use './uv vm build-image' instead.")
		return 1
	case "kyber":
		return vmKyber(rest)
	case "signal":
		return vmSignal(rest)
	case "integration":
		return vmIntegration(rest)
	case "info":
		return vmInfo()
	default:
		fmt.Fprintf(os.Stderr, "Unknown vm action: %s\n", action)
		printVMHelp()
		return 2
	}
}

func printVMHelp() {
	fmt.Print(`Usage: ./uv vm <action>

Actions:
  build-image [--keep-scratch]    Build the dev VM image inside the builder VM
  build-runtime-image [--keep-scratch] Build the runtime VM image (needs a seed with build-target support)
  clean-image [--image|--runtime|--builder|--scratch|--output]
                                  Remove the selected cached image(s); no flag removes all of them
  sparsify                        De-allocate zero blocks of cached images (same content, less disk)
  smoke [TARGET]             Platform smoke (freebsd, openbsd, netbsd, illumos, dragonfly, tinycore, arm64, release)
  signal build-jar|update|test|run|health Signal Server VM
  kyber generate-kat         Generate Kyber768 KAT vectors via oracle VM
  integration [--dual-lan]   Multi-VM integration test
  info                       VM config and disk usage diagnostics
`)
}

func vmBuildImage(args []string) int {
	onHost, keepScratch := parseImageBuildFlags(args)

	repoRoot, err := repo.Root()
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}

	if onHost {
		log.Fail(tag, "Host Nix build disabled; use the guest builder.")
		return 2
	}

	if !imagePreflight(repoRoot, devTarget, keepScratch) {
		return 1
	}
	if code := ensureBuilder(repoRoot); code != 0 {
		return code
	}
	return bootBuilderVM(repoRoot, builderImagePath(repoRoot), devTarget, keepScratch)
}

// parseImageBuildFlags handles the flags shared by both image builds.
func parseImageBuildFlags(args []string) (onHost, keepScratch bool) {
	for _, a := range args {
		switch a {
		case "--on-host":
			onHost = true
		case "--keep-scratch":
			keepScratch = true
		default:
			log.Warn(tag, fmt.Sprintf("ignoring unknown flag %q", a))
		}
	}
	return onHost, keepScratch
}

func builderImagePath(repoRoot string) string {
	return filepath.Join(repoRoot, "build", "vm", "builder-image", "nixos.img")
}

// ensureBuilder makes sure the builder seed image is present (downloaded and
// verified against its SHA-256 sidecar on first use).
func ensureBuilder(repoRoot string) int {
	builderImg := builderImagePath(repoRoot)
	return downloadOrBuildBuilder(repoRoot, filepath.Dir(builderImg), builderImg)
}

// builderTarget names what the builder VM builds and where the result lands.
type builderTarget struct {
	flake  string // flake package, handed to the seed through build-target
	final  string // build/vm subdirectory receiving nixos.img
	budget disk.ImageBudget
}

var (
	devTarget = builderTarget{flake: "vm-image", final: "image", budget: disk.DevImageBudget}
	// The runtime image is a different, smaller closure. The seed selects it
	// through build-target; the result never touches build/vm/image, so a
	// runtime build cannot destroy the dev image (it used to: M40.73).
	runtimeTarget = builderTarget{flake: "qemu-runtime-image", final: "runtime-qemu-image", budget: disk.RuntimeImageBudget}
)

// imagePreflight is the honest disk-space gate for image builds. It applies
// the scratch budget policy, then fails with a breakdown when the host cannot
// hold the build. The flat "35GB free" check it replaces passed a build that
// then filled the host (M40.73).
func imagePreflight(repoRoot string, tgt builderTarget, keepScratch bool) bool {
	scratch := filepath.Join(repoRoot, "build", "vm", "nix-cache.qcow2")
	onDisk := disk.AllocatedSize(scratch)
	if reason := scratchDiscardReason(onDisk, keepScratch); reason != "" {
		log.Info(tag, reason)
		if err := os.Remove(scratch); err != nil {
			log.Warn(tag, fmt.Sprintf("Could not remove scratch cache: %v", err))
		} else {
			onDisk = 0
		}
	}

	need, parts := disk.Required(tgt.budget, onDisk)
	free := disk.FreeSpace(repoRoot)
	if free >= need {
		log.Info(tag, fmt.Sprintf("Disk preflight: %s free, %s needed", disk.SizeString(free), disk.SizeString(need)))
		return true
	}
	log.Fail(tag, fmt.Sprintf("Insufficient disk space for the %s build: %s free, %s needed",
		tgt.flake, disk.SizeString(free), disk.SizeString(need)))
	for _, p := range parts {
		log.Info(tag, "  "+p)
	}
	log.Info(tag, "Free space with: ./uv vm sparsify, ./uv vm clean-image --scratch | --output | --runtime, ./uv clean --all")
	return false
}

// vmBuildImageOnHost builds the VM image directly on the host via nix-build.
func vmBuildImageOnHost(repoRoot string) int {
	log.Info(tag, "Building VM image on host (writes to /nix/store)...")
	b := &vmctl.NixBuild{
		File:    filepath.Join(repoRoot, "nix", "vm-image.nix"),
		Attr:    "qemu",
		OutLink: filepath.Join(repoRoot, "build", "vm", "image"),
		Stdout:  os.Stdout,
		Stderr:  os.Stderr,
	}
	if err := b.Build(); err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	log.OK(tag, "VM image built successfully.")
	return 0
}

func vmBuildRuntimeImage(args []string) int {
	onHost, keepScratch := parseImageBuildFlags(args)

	repoRoot, err := repo.Root()
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}

	if onHost {
		log.Fail(tag, "Host Nix build disabled; use the guest builder.")
		return 2
	}

	if !builderSupportsBuildTarget() {
		log.Fail(tag, fmt.Sprintf("builder seed %s always builds the dev image: it ignores the build target and would spend ~40GB of scratch and most of an hour leaving a second dev image labelled as the runtime image",
			builderVersion))
		log.Info(tag, "The runtime image needs a seed published from nix/vm-builder.nix (build-target support, M40.73): set UMBRAVOX_BUILDER_VERSION=<tag>.")
		log.Info(tag, "For a locally provisioned seed set UMBRAVOX_BUILDER_SUPPORTS_BUILD_TARGET=1.")
		return 1
	}

	if os.Getenv("UMBRAVOX_BUILDER_SUPPORTS_BUILD_TARGET") == "1" {
		log.Warn(tag, "UMBRAVOX_BUILDER_SUPPORTS_BUILD_TARGET=1: trusting a locally provisioned seed to honour build-target")
	}
	if !imagePreflight(repoRoot, runtimeTarget, keepScratch) {
		return 1
	}
	if code := ensureBuilder(repoRoot); code != 0 {
		return code
	}
	return bootBuilderVM(repoRoot, builderImagePath(repoRoot), runtimeTarget, keepScratch)
}

// builderSupportsBuildTarget reports whether the builder seed reads
// build-target from the output share. v0.5.0 does not; every later seed is
// published from nix/vm-builder.nix, which does.
func builderSupportsBuildTarget() bool {
	return os.Getenv("UMBRAVOX_BUILDER_SUPPORTS_BUILD_TARGET") == "1" ||
		builderVersion != builderVersionWithoutBuildTarget
}

// vmBuildRuntimeImageOnHost builds runtime images directly on the host.
func vmBuildRuntimeImageOnHost(repoRoot string) int {
	runtimeNix := filepath.Join(repoRoot, "nix", "vm-runtime.nix")
	vmDir := filepath.Join(repoRoot, "build", "vm")

	// ── QEMU image ───────────────────────────────────────────────
	qemuOutDir := filepath.Join(vmDir, "runtime-qemu-image")
	os.RemoveAll(qemuOutDir) // clean stale symlink/dir before nix-build
	log.Info(tag, "Building QEMU runtime image on host...")
	cmd := exec.Command("nix-build", runtimeNix, "-A", "qemu", "-o", qemuOutDir)
	cmd.Stdout = os.Stdout
	cmd.Stderr = os.Stderr
	if err := cmd.Run(); err != nil {
		log.Fail(tag, fmt.Sprintf("nix-build qemu failed: %v", err))
		return 1
	}

	qemuSize := pathSize(qemuOutDir)
	log.OK(tag, "Runtime image built successfully")
	log.Info(tag, fmt.Sprintf("  QEMU: %s (%s)", qemuOutDir, formatSize(qemuSize)))
	return 0
}

// downloadOrBuildBuilder ensures the builder image exists, downloading or
// building it if necessary. Returns 0 on success.
func downloadOrBuildBuilder(repoRoot, builderDir, builderImg string) int {
	vmCacheDir := filepath.Dir(builderDir)
	if err := os.MkdirAll(vmCacheDir, 0o755); err != nil {
		log.Fail(tag, fmt.Sprintf("Failed to create cache dir: %v", err))
		return 1
	}

	if _, err := os.Stat(builderImg); os.IsNotExist(err) {
		// Try download, fall back to local build
		if code := ensureBuilderImage(repoRoot, builderDir, builderImg); code != 0 {
			return code
		}
	}
	// Verify image exists after ensure
	if _, err := os.Stat(builderImg); os.IsNotExist(err) {
		log.Fail(tag, "Builder image not available after download/build attempt")
		return 1
	}
	return 0
}

// builderDisks holds the disk and overlay paths created for a builder VM boot.
type builderDisks struct {
	srcDisk     string
	scratchDisk string
	overlay     *disk.Overlay
}

// prepareBuilderDisks creates the source disk, scratch disk, and COW overlay
// needed to boot the builder VM. The caller must clean up via cleanup().
func prepareBuilderDisks(repoRoot, diskImg, tmpDir string) (*builderDisks, func(), error) {
	vmCacheDir := filepath.Join(repoRoot, "build", "vm")

	log.Info(tag, "Creating source disk (with .git for flake eval)...")
	srcDisk, err := createBuilderSourceDisk(repoRoot, tmpDir)
	if err != nil {
		return nil, nil, fmt.Errorf("failed to create source disk: %w", err)
	}

	scratchDisk := filepath.Join(vmCacheDir, "nix-cache.qcow2")
	if err := disk.EnsureCacheDisk(scratchDisk, scratchSize); err != nil {
		os.Remove(srcDisk)
		return nil, nil, fmt.Errorf("failed to create scratch disk: %w", err)
	}

	log.Info(tag, "Creating COW overlay...")
	overlay, err := disk.CreateOverlay(diskImg, tmpDir)
	if err != nil {
		os.Remove(srcDisk)
		return nil, nil, fmt.Errorf("failed to create overlay: %w", err)
	}

	cleanup := func() {
		os.Remove(srcDisk)
		overlay.Remove()
	}
	return &builderDisks{srcDisk: srcDisk, scratchDisk: scratchDisk, overlay: overlay}, cleanup, nil
}

// setupNetworkFilter initialises the network policy filter for the builder VM.
// If no policy file exists or the allowlist is empty, the filter is not started
// and a nil stop function is returned.
func setupNetworkFilter(repoRoot, tmpDir string) (stop func(), socketPath string, err error) {
	policyFile := filepath.Join(repoRoot, "conf/vm-builder-network-policy.conf")
	allowed, parseErr := netproxy.ParseAllowlist(policyFile)
	if parseErr != nil {
		log.Warn(tag, fmt.Sprintf("No network policy file, using unrestricted: %v", parseErr))
		return nil, "", nil
	}
	if len(allowed) == 0 {
		return nil, "", nil
	}

	sockPath := filepath.Join(tmpDir, fmt.Sprintf("uv-proxy.%d.sock", os.Getpid()))
	filter := &netproxy.Filter{
		SocketPath: sockPath,
		Allowed:    allowed,
	}
	if err := filter.Start(); err != nil {
		return nil, "", fmt.Errorf("failed to start network filter: %w", err)
	}
	log.Info(tag, fmt.Sprintf("Network filter: allowing %d destination(s)", len(allowed)))
	return filter.Stop, filter.SocketPath, nil
}

// checkBuilderResult reads the builder status file and returns an error if the
// build failed or no status was written.
func checkBuilderResult(statusFile string) error {
	statusData, err := os.ReadFile(statusFile)
	if err != nil {
		return fmt.Errorf("builder VM did not produce a status file")
	}
	status := strings.TrimSpace(string(statusData))
	if status != "0" {
		return fmt.Errorf("builder VM failed (status %s)", status)
	}
	return nil
}

// decompressBuilderImage decompresses the zstd-compressed VM image from
// outputDir into finalDir as nixos.img, writing it sparsely. finalDir is the
// image's own directory, so one image never lands on top of another.
func decompressBuilderImage(outputDir, finalDir string) error {
	compressedImg := filepath.Join(outputDir, "nixos.img.zst")
	if err := os.MkdirAll(finalDir, 0o755); err != nil {
		return fmt.Errorf("failed to create image dir: %w", err)
	}
	finalImg := filepath.Join(finalDir, "nixos.img")
	partial := finalImg + ".partial"
	os.Remove(partial)

	log.Info(tag, "Decompressing VM image (sparse)...")
	zstdCmd := exec.Command("zstd", "-dc", compressedImg)
	zstdCmd.Stderr = os.Stderr
	pipe, err := zstdCmd.StdoutPipe()
	if err != nil {
		return fmt.Errorf("zstd pipe: %w", err)
	}
	if err := zstdCmd.Start(); err != nil {
		return fmt.Errorf("failed to decompress: %w", err)
	}
	n, copyErr := disk.CopySparse(partial, pipe)
	if waitErr := zstdCmd.Wait(); waitErr != nil || copyErr != nil {
		os.Remove(partial)
		return fmt.Errorf("failed to decompress: copy=%v zstd=%v", copyErr, waitErr)
	}
	// Rename over an older image of the same target: atomic, and the old
	// blocks are freed only once the new image is complete.
	if err := os.Rename(partial, finalImg); err != nil {
		os.Remove(partial)
		return fmt.Errorf("failed to move image into place: %w", err)
	}
	os.Remove(compressedImg)
	log.Info(tag, fmt.Sprintf("Image: %s apparent, %s on disk",
		formatSize(uint64(n)), formatSize(disk.AllocatedSize(finalImg))))
	return nil
}

// bootBuilderVM boots the builder VM to build one image target, watches the
// host's free space while it runs, and extracts the result sparsely into the
// target's own directory. Returns 0 on success.
func bootBuilderVM(repoRoot, builderImg string, tgt builderTarget, keepScratch bool) int {
	vmCacheDir := filepath.Join(repoRoot, "build", "vm")
	builderDir := filepath.Dir(builderImg)

	if err := repo.Preflight(builderDir, false); err != nil {
		log.Fail(tag, fmt.Sprintf("Host preflight failed: %v", err))
		return 1
	}

	diskImg, err := filepath.EvalSymlinks(builderImg)
	if err != nil {
		diskImg = builderImg
	}

	// Every VM command runs under the per-checkout ./uv flock, so anything
	// already here is left over from a killed run (M40.73: ~1GB after the
	// ENOSPC-hung builder).
	tmpDir := filepath.Join(vmCacheDir, "tmp")
	if err := prepareTmpDir(tmpDir); err != nil {
		log.Fail(tag, fmt.Sprintf("Failed to prepare temp dir: %v", err))
		return 1
	}

	disks, diskCleanup, err := prepareBuilderDisks(repoRoot, diskImg, tmpDir)
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	defer diskCleanup()
	scratchBefore := disk.AllocatedSize(disks.scratchDisk)

	// ── Output directory ──────────────────────────────────────────
	outputDir := filepath.Join(repoRoot, "build", "vm-output")
	if err := os.MkdirAll(outputDir, 0o755); err != nil {
		log.Fail(tag, fmt.Sprintf("Failed to create output dir: %v", err))
		return 1
	}
	statusFile := filepath.Join(outputDir, "builder-status")
	os.Remove(statusFile)
	os.Remove(filepath.Join(outputDir, "nixos.img.zst"))
	// The seed reads one word: the flake package to build. Seeds that
	// predate it ignore the file and build vm-image.
	if err := os.WriteFile(filepath.Join(outputDir, "build-target"), []byte(tgt.flake+"\n"), 0o644); err != nil {
		log.Fail(tag, fmt.Sprintf("Failed to write build-target file: %v", err))
		return 1
	}

	// ── Network filter ────────────────────────────────────────────
	stopFilter, filterSockPath, err := setupNetworkFilter(repoRoot, tmpDir)
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	if stopFilter != nil {
		defer stopFilter()
	}

	// ── VMSpec ────────────────────────────────────────────────────
	// Load vm-defs/builder.yaml; fall back to hardcoded defaults.
	resources := vmctl.Resources{Fraction: 75, MinCores: 2, MinMemMB: 2048}
	builderTimeout := 2 * time.Hour
	if def, defErr := loadVMDef(repoRoot, "builder"); defErr != nil {
		log.Fail(tag, fmt.Sprintf("failed to load vm-def: %v", defErr))
		return 1
	} else if def != nil {
		resources = def.Resources
		if def.Timeout > 0 {
			builderTimeout = def.Timeout
		}
	}

	// When the network filter is active, restrict=on prevents the guest from
	// reaching the host or internet directly; guestfwd routes proxy traffic
	// through the host-side netproxy UNIX socket instead.
	networkArgs := "-nic user,model=virtio"
	if filterSockPath != "" && os.Getenv("UMBRAVOX_BUILDER_UNRESTRICTED") == "" {
		networkArgs = fmt.Sprintf(
			"-nic user,model=virtio,restrict=on,"+
				"guestfwd=tcp:10.0.2.100:3128-chardev:uvproxy "+
				"-chardev socket,id=uvproxy,path=%s",
			filterSockPath)
	} else if filterSockPath != "" {
		log.Warn(tag, "Builder network allowlist DISABLED by "+
			"UMBRAVOX_BUILDER_UNRESTRICTED=1 (bootstrap repair only)")
	}

	outputShare := ninep.DefaultOutputShare(outputDir)
	spec := &vmctl.VMSpec{
		Hypervisor: vmctl.HypervisorQEMU,
		BaseImage: vmctl.ImageRef{
			Path:   disks.overlay.Path,
			Format: vmctl.DiskFormatQCOW2,
		},
		Disks: []vmctl.DiskSpec{
			{Path: disks.srcDisk, Format: vmctl.DiskFormatRaw, ReadOnly: true, Interface: "virtio"},
			scratchSpec(disks.scratchDisk),
		},
		Shares: []vmctl.ShareSpec{{
			HostPath:      outputShare.LocalPath,
			MountTag:      outputShare.MountTag,
			SecurityModel: string(outputShare.SecurityModel),
			ID:            outputShare.ID,
		}},
		Network:    vmctl.NetworkSpec{RawArgs: networkArgs},
		Resources:  resources,
		Timeout:    builderTimeout,
		NoReboot:   true,
		StatusFile: statusFile,
	}

	res := vmctl.ResolveResources(spec.Resources)
	log.Info(tag, fmt.Sprintf("VM: %d cores, %dMB RAM", res.Cores, res.MemoryMB))
	log.Info(tag, fmt.Sprintf("Building %s inside builder VM (vmctl)...", tgt.flake))
	fmt.Fprintln(os.Stderr)

	// ── Boot, watched ─────────────────────────────────────────────
	// The guest cannot see the host filesystem; only the host can stop a
	// scratch disk that is about to fill it.
	ctx, cancel := context.WithTimeout(context.Background(), spec.Timeout)
	defer cancel()
	watch := &disk.SpaceWatch{
		RepoRoot:    repoRoot,
		ScratchPath: disks.scratchDisk,
		Logf: func(format string, a ...any) {
			log.Warn(tag, fmt.Sprintf(format, a...))
		},
	}
	watched, stopWatch := watch.Start(ctx)
	result, bootErr := (&vmctl.QEMUHypervisor{}).Boot(watched, spec, tmpDir)
	reason := stopWatch()

	scratchAfter := disk.AllocatedSize(disks.scratchDisk)
	delta := int64(scratchAfter) - int64(scratchBefore)
	log.Info(tag, fmt.Sprintf("Scratch cache: %s on disk (%s during this build)",
		disk.SizeString(scratchAfter), scratchDelta(delta)))
	if reason != "" {
		log.Fail(tag, reason)
		log.Info(tag, "The scratch cache holds the partial build; ./uv vm clean-image --scratch removes it.")
		return 1
	}
	if bootErr != nil {
		log.Fail(tag, fmt.Sprintf("QEMU error: %v", bootErr))
		return 1
	}
	if result.ExitCode != 0 {
		log.Fail(tag, fmt.Sprintf("QEMU exited with %d", result.ExitCode))
		return 1
	}

	// ── Check result ──────────────────────────────────────────────
	if err := checkBuilderResult(statusFile); err != nil {
		log.Fail(tag, err.Error())
		return 1
	}

	// ── Scratch budget ────────────────────────────────────────────
	if reason := scratchDiscardReason(scratchAfter, keepScratch); reason != "" {
		log.Info(tag, reason)
		if err := os.Remove(disks.scratchDisk); err != nil {
			log.Warn(tag, fmt.Sprintf("Could not remove scratch cache: %v", err))
		}
	}

	// ── Extract result ────────────────────────────────────────────
	finalDir := filepath.Join(vmCacheDir, tgt.final)
	if err := decompressBuilderImage(outputDir, finalDir); err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	log.OK(tag, fmt.Sprintf("%s built inside builder VM: %s", tgt.flake, finalDir))
	return 0
}

// prepareTmpDir creates the per-run scratch directory and removes what a
// killed earlier run left in it (safe under the per-checkout ./uv flock).
// Call it before creating anything in dir.
func prepareTmpDir(dir string) error {
	removed, err := disk.PrepareTmpDir(dir)
	if err != nil {
		return err
	}
	if removed > 0 {
		log.Info(tag, fmt.Sprintf("Removed %d stale file(s) from a previous run in %s", removed, dir))
	}
	return nil
}

// scratchDiscardReason explains why a scratch disk of on-disk size n should
// be removed rather than built upon, or "" to keep it. --keep-scratch keeps
// it regardless.
func scratchDiscardReason(n uint64, keepScratch bool) string {
	if n == 0 || keepScratch {
		return ""
	}
	if !scratchIsCache() {
		return fmt.Sprintf("Scratch disk %s on disk is being removed (regenerable): the %s seed cannot reuse it, so building on top of it would only stack a new closure on the old one. Pass --keep-scratch to keep it.",
			disk.SizeString(n), builderVersion)
	}
	if disk.ScratchExceeded(n) {
		return fmt.Sprintf("Scratch cache %s on disk exceeds its %s budget and cannot be compacted in place; discarding it (regenerable). Pass --keep-scratch to keep it.",
			disk.SizeString(n), disk.SizeString(disk.ScratchKeepBudget))
	}
	return ""
}

// scratchSpec is the builder's scratch disk. discard=unmap lets a seed that
// trims its scratch store hand blocks back to the qcow2 instead of only
// growing it. Only the seed that honours build-target trims; the v0.5.0
// seed never issues a discard, and with the flag attached its build stalled
// after 266 derivations (2026-12-05, M40.73), so it stays off there.
func scratchSpec(path string) vmctl.DiskSpec {
	spec := vmctl.DiskSpec{Path: path, Format: vmctl.DiskFormatQCOW2, Interface: "virtio"}
	if scratchIsCache() {
		spec.Discard = "unmap"
	}
	return spec
}

// scratchIsCache reports whether the builder seed can reuse its scratch store
// across builds. Only the seed that honours build-target keeps a persistent
// nix database and trims. With v0.5.0 every boot starts with an empty
// database over the previous build's files, so nix fetches and builds
// everything again on top of them (measured 2026-12-05: 286 derivations and
// 790 paths with a 17GB scratch present) and the file only grows.
func scratchIsCache() bool { return builderSupportsBuildTarget() }

func scratchDelta(delta int64) string {
	if delta >= 0 {
		return "+" + disk.SizeString(uint64(delta))
	}
	return "-" + disk.SizeString(uint64(-delta))
}

// ensureBuilderImage downloads the builder image or prompts to build locally.
func ensureBuilderImage(repoRoot, builderDir, builderImg string) int {
	log.Info(tag, "Builder VM image not found. Downloading from GitHub release...")

	if err := os.MkdirAll(builderDir, 0o755); err != nil {
		log.Fail(tag, fmt.Sprintf("Failed to create builder dir: %v", err))
		return 1
	}

	// Download SHA-256 sidecar
	hashURL := builderBaseURL + "/umbravox-builder.img.gz.sha256"
	hashFile := filepath.Join(builderDir, "builder.sha256")
	if err := download.FetchFile(hashURL, hashFile, ""); err != nil {
		log.Warn(tag, fmt.Sprintf("Download failed: %v", err))
		return fallbackLocalBuild(repoRoot, builderDir)
	}

	hashData, err := os.ReadFile(hashFile)
	if err != nil {
		log.Warn(tag, "Failed to read hash file")
		return fallbackLocalBuild(repoRoot, builderDir)
	}
	fields := strings.Fields(string(hashData))
	if len(fields) == 0 || len(fields[0]) != 64 {
		log.Fail(tag, "Malformed builder SHA-256 sidecar")
		return 1
	}
	expectedHash := fields[0]
	if _, err := hex.DecodeString(expectedHash); err != nil {
		log.Fail(tag, "Malformed builder SHA-256 sidecar")
		return 1
	}

	// Download compressed image
	imgURL := builderBaseURL + "/umbravox-builder.img.gz"
	gzFile := filepath.Join(builderDir, "builder.img.gz")
	log.Info(tag, fmt.Sprintf("Downloading builder image from %s ...", builderVersion))
	if err := download.FetchFile(imgURL, gzFile, expectedHash); err != nil {
		log.Warn(tag, fmt.Sprintf("Download or verification failed: %v", err))
		os.Remove(gzFile)
		return fallbackLocalBuild(repoRoot, builderDir)
	}

	// Decompress
	log.Info(tag, "Decompressing builder image...")
	if err := decompressGzip(gzFile, builderImg); err != nil {
		log.Fail(tag, fmt.Sprintf("Decompression failed: %v", err))
		return 1
	}
	os.Remove(gzFile)
	os.Remove(hashFile)

	if fi, statErr := os.Stat(builderImg); statErr == nil {
		log.Info(tag, fmt.Sprintf("Builder image: %s apparent, %s on disk",
			formatSize(uint64(fi.Size())), formatSize(disk.AllocatedSize(builderImg))))
	}
	log.OK(tag, "Builder image ready.")
	return 0
}

func fallbackLocalBuild(repoRoot, builderDir string) int {
	log.Fail(tag, "Builder image unavailable; implicit host Nix fallback disabled. Provision a verified builder image or repair the download.")
	return 1
}

// createBuilderSourceDisk creates a source disk including .git for flake eval.
func createBuilderSourceDisk(repoRoot, tmpDir string) (string, error) {
	diskFile, err := os.CreateTemp(tmpDir, fmt.Sprintf("uv-builder-src.%d.*.ext2", os.Getpid()))
	if err != nil {
		return "", fmt.Errorf("create temp file: %w", err)
	}
	diskPath := diskFile.Name()
	diskFile.Close()
	os.Remove(diskPath)

	srcDir, err := os.MkdirTemp(tmpDir, "uv-builder-src.")
	if err != nil {
		return "", fmt.Errorf("create temp dir: %w", err)
	}
	defer os.RemoveAll(srcDir)

	// Export worktree INCLUDING .git (needed for flake eval)
	tarCreate := exec.Command("tar",
		"-C", repoRoot,
		"--exclude=dist-newstyle",
		"--exclude=.umbravox-data",
		"--exclude=.claude",
		"--exclude=.codex",
		"--exclude=build",
		"--exclude=result",
		"-cf", "-", ".")
	tarExtract := exec.Command("tar", "-xf", "-", "-C", srcDir, "--no-same-owner", "--no-same-permissions")

	pipe, err := tarCreate.StdoutPipe()
	if err != nil {
		return "", fmt.Errorf("tar pipe: %w", err)
	}
	tarExtract.Stdin = pipe
	if err := tarCreate.Start(); err != nil {
		return "", fmt.Errorf("tar create: %w", err)
	}
	if err := tarExtract.Start(); err != nil {
		return "", fmt.Errorf("tar extract: %w", err)
	}
	if err := tarCreate.Wait(); err != nil {
		return "", fmt.Errorf("tar create: %w", err)
	}
	if err := tarExtract.Wait(); err != nil {
		return "", fmt.Errorf("tar extract: %w", err)
	}

	// Build ext2 image — larger block count for .git
	genCmd := exec.Command("genext2fs", "-b", "2097152", "-d", srcDir, diskPath)
	if out, err := genCmd.CombinedOutput(); err != nil {
		return "", fmt.Errorf("genext2fs: %w\n%s", err, out)
	}

	return diskPath, nil
}

func decompressGzip(src, dst string) error {
	in, err := os.Open(src)
	if err != nil {
		return err
	}
	defer in.Close()
	gz, err := gzip.NewReader(in)
	if err != nil {
		return err
	}
	defer gz.Close()
	tmp, err := os.CreateTemp(filepath.Dir(dst), ".image-*")
	if err != nil {
		return err
	}
	tmpPath := tmp.Name()
	tmp.Close()
	os.Remove(tmpPath) // CopySparse creates the file itself
	defer os.Remove(tmpPath)
	// The seed is more than half zeros; writing it densely would cost the
	// full apparent size for the life of the cache.
	if _, err := disk.CopySparse(tmpPath, gz); err != nil {
		return err
	}
	return os.Rename(tmpPath, dst)
}

func vmCleanImage(args []string) int {
	repoRoot, err := repo.Root()
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}

	type item struct {
		flag string
		path string
		what string
	}
	items := []item{
		{"--image", "image", "dev VM image (./uv build/test/verify/exec/dev); rebuild with ./uv vm build-image"},
		{"--runtime", "runtime-qemu-image", "runtime VM image (./uv run)"},
		{"--builder", "builder-image", "builder seed; downloaded again on the next image build"},
		{"--scratch", "nix-cache.qcow2", "builder scratch cache; the next image build runs cold"},
		{"--output", "vm-output", "builder/exec output share"},
		{"--output", "vm-runtime-output", "runtime output share (legacy location)"},
	}
	selected := map[string]bool{}
	for _, a := range args {
		switch a {
		case "--image", "--runtime", "--builder", "--scratch", "--output":
			selected[a] = true
		default:
			log.Fail(tag, fmt.Sprintf("Unknown clean-image option %q", a))
			log.Info(tag, "Usage: ./uv vm clean-image [--image|--runtime|--builder|--scratch|--output]   (no flag: all)")
			return 2
		}
	}

	buildDir := filepath.Join(repoRoot, "build")
	freed := uint64(0)
	remove := func(path, what string) {
		p := filepath.Join(buildDir, path)
		size := disk.AllocatedSize(p)
		if size == 0 {
			return
		}
		if err := os.RemoveAll(p); err != nil {
			log.Fail(tag, fmt.Sprintf("Could not remove %s: %v", p, err))
			return
		}
		freed += size
		log.Info(tag, fmt.Sprintf("Removed %-22s %8s  %s", path, disk.SizeString(size), what))
	}
	for _, it := range items {
		if len(args) == 0 || selected[it.flag] {
			remove("vm/"+it.path, it.what)
		}
	}
	if len(args) == 0 {
		// Per-run scratch is swept at every VM command; this is only reached
		// after a kill.
		remove("vm/tmp", "per-run source disks and overlays")
	}
	if freed == 0 {
		log.OK(tag, "Nothing to remove")
		return 0
	}
	log.OK(tag, fmt.Sprintf("Freed %s on disk", disk.SizeString(freed)))
	return 0
}

// vmSparsify de-allocates the zero blocks of cached raw images. Content and
// apparent size are unchanged; only the host footprint shrinks.
func vmSparsify() int {
	repoRoot, err := repo.Root()
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	freed := uint64(0)
	failed := false
	for _, rel := range []string{"image/nixos.img", "runtime-qemu-image/nixos.img", "builder-image/nixos.img"} {
		p := filepath.Join(repoRoot, "build", "vm", rel)
		fi, err := os.Stat(p)
		if err != nil || !fi.Mode().IsRegular() {
			continue
		}
		n, ok, err := disk.Sparsify(p)
		switch {
		case err != nil && ok:
			log.Warn(tag, fmt.Sprintf("%s: %v", rel, err))
		case err != nil:
			log.Fail(tag, fmt.Sprintf("%s: %v", rel, err))
			failed = true
		default:
			freed += n
			log.OK(tag, fmt.Sprintf("%s: %s freed, now %s on disk (%s apparent)",
				rel, disk.SizeString(n), disk.SizeString(disk.AllocatedSize(p)), formatSize(uint64(fi.Size()))))
		}
	}
	if failed {
		return 1
	}
	log.OK(tag, fmt.Sprintf("Sparsify: %s freed on the host", disk.SizeString(freed)))
	return 0
}

// pathSize returns the on-disk size of a file or directory in bytes.
func pathSize(path string) uint64 {
	fi, err := os.Stat(path)
	if err != nil {
		return 0
	}
	if !fi.IsDir() {
		return uint64(fi.Size())
	}
	var total uint64
	filepath.Walk(path, func(_ string, info os.FileInfo, _ error) error {
		if info != nil {
			total += uint64(info.Size())
		}
		return nil
	})
	return total
}

// formatSize returns a human-readable size string.
func formatSize(bytes uint64) string {
	const gb = 1024 * 1024 * 1024
	const mb = 1024 * 1024
	if bytes >= gb {
		return fmt.Sprintf("%.1fGB", float64(bytes)/float64(gb))
	}
	return fmt.Sprintf("%.0fMB", float64(bytes)/float64(mb))
}

func vmSmoke(args []string) int {
	if len(args) == 0 {
		fmt.Fprintln(os.Stderr, "Usage: ./uv vm smoke <target>")
		fmt.Fprintln(os.Stderr, "Targets: freebsd, openbsd, netbsd, illumos, dragonfly, tinycore, arm64, release")
		return 2
	}

	repoRoot, err := repo.Root()
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}

	target := args[0]
	scriptMap := map[string]string{
		"freebsd":   "scripts/vm-freebsd-setup.sh",
		"openbsd":   "scripts/vm-openbsd-setup.sh",
		"netbsd":    "scripts/vm-netbsd-setup.sh",
		"illumos":   "scripts/vm-illumos-setup.sh",
		"dragonfly": "scripts/vm-dragonfly-setup.sh",
		"tinycore":  "scripts/vm-tinycore-setup.sh",
	}

	if script, ok := scriptMap[target]; ok {
		log.Info(tag, fmt.Sprintf("Running %s platform smoke test...", target))
		cmd := exec.Command("bash", filepath.Join(repoRoot, script))
		cmd.Dir = repoRoot
		cmd.Stdout = os.Stdout
		cmd.Stderr = os.Stderr
		cmd.Stdin = os.Stdin
		if err := cmd.Run(); err != nil {
			log.Fail(tag, fmt.Sprintf("%s smoke test failed: %v", target, err))
			return 1
		}
		log.OK(tag, fmt.Sprintf("%s smoke test passed.", target))
		return 0
	}

	if target == "arm64" {
		log.Info(tag, "Running arm64 platform smoke test...")
		cmd := exec.Command("bash", filepath.Join(repoRoot, "scripts/vm-arm64-setup.sh"))
		cmd.Dir = repoRoot
		cmd.Stdout = os.Stdout
		cmd.Stderr = os.Stderr
		if err := cmd.Run(); err != nil {
			log.Fail(tag, fmt.Sprintf("arm64 smoke test failed: %v", err))
			return 1
		}
		return 0
	}

	if target == "release" {
		return vmSmokeRelease(args[1:])
	}

	fmt.Fprintf(os.Stderr, "Unknown smoke target: %s\n", target)
	return 2
}

func vmSignal(args []string) int {
	if len(args) == 0 {
		fmt.Fprintln(os.Stderr, "Usage: ./uv vm signal build-jar|update|test|run|health")
		return 2
	}

	repoRoot, err := repo.Root()
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}

	signalBin := filepath.Join(repoRoot, "build", "tools", "vm-signal")
	if _, err := os.Stat(signalBin); os.IsNotExist(err) {
		log.Info(tag, "Building vm-signal tool...")
		buildCmd := exec.Command("go", "build", "-trimpath", "-ldflags=-s -w", "-o", signalBin, "./cmd/vm-signal/")
		buildCmd.Dir = filepath.Join(repoRoot, "tools")
		buildCmd.Env = append(os.Environ(),
			"GOMODCACHE="+filepath.Join(repoRoot, "build", "go", "mod"),
			"GOCACHE="+filepath.Join(repoRoot, "build", "go", "cache"))
		if out, err := buildCmd.CombinedOutput(); err != nil {
			log.Fail(tag, fmt.Sprintf("Failed to build vm-signal: %v\n%s", err, out))
			return 1
		}
	}

	signalCmd := ""
	switch args[0] {
	case "build-jar":
		signalCmd = "build-jar"
	case "extract-hash":
		signalCmd = "extract-hash"
	case "run":
		signalCmd = "interactive"
	case "health":
		signalCmd = "check-health"
	case "test":
		testBin := filepath.Join(repoRoot, "build", "tools", "signal-test")
		if _, err := os.Stat(testBin); os.IsNotExist(err) {
			log.Info(tag, "Building signal-test tool...")
			buildCmd := exec.Command("go", "build", "-trimpath", "-ldflags=-s -w", "-o", testBin, "./cmd/signal-test/")
			buildCmd.Dir = filepath.Join(repoRoot, "tools")
			buildCmd.Env = append(os.Environ(),
				"GOMODCACHE="+filepath.Join(repoRoot, "build", "go", "mod"),
				"GOCACHE="+filepath.Join(repoRoot, "build", "go", "cache"))
			if out, err := buildCmd.CombinedOutput(); err != nil {
				log.Fail(tag, fmt.Sprintf("Failed to build signal-test: %v\n%s", err, out))
				return 1
			}
		}
		cmd := exec.Command(testBin, args[1:]...)
		cmd.Dir = repoRoot
		cmd.Stdout = os.Stdout
		cmd.Stderr = os.Stderr
		cmd.Stdin = os.Stdin
		if err := cmd.Run(); err != nil {
			if exitErr, ok := err.(*exec.ExitError); ok {
				return exitErr.ExitCode()
			}
			log.Fail(tag, fmt.Sprintf("signal-test failed: %v", err))
			return 1
		}
		return 0
	case "update":
		return vmSignalUpdate(repoRoot)
	default:
		fmt.Fprintf(os.Stderr, "Unknown signal action: %s\n", args[0])
		return 2
	}

	cmd := exec.Command(signalBin, signalCmd)
	cmd.Dir = repoRoot
	cmd.Stdout = os.Stdout
	cmd.Stderr = os.Stderr
	cmd.Stdin = os.Stdin
	if err := cmd.Run(); err != nil {
		if exitErr, ok := err.(*exec.ExitError); ok {
			return exitErr.ExitCode()
		}
		log.Fail(tag, fmt.Sprintf("vm-signal %s failed: %v", signalCmd, err))
		return 1
	}
	return 0
}

func vmIntegration(args []string) int {
	agents := "3"
	dualLan := false
	for _, a := range args {
		if a == "--dual-lan" {
			dualLan = true
			agents = "6"
		}
	}

	cmd := fmt.Sprintf("cabal run umbravox -- vm-integration-test --agents=%s", agents)
	if dualLan {
		cmd += " --dual-lan"
	}
	return execInVM(cmd, qemu.ProfileBuild, 60*time.Minute)
}

func vmInfo() int {
	repoRoot, err := repo.Root()
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}

	buildDir := filepath.Join(repoRoot, "build")
	vmDir := filepath.Join(buildDir, "vm")
	hasImage := false
	if fi, err := os.Stat(filepath.Join(vmDir, "image", "nixos.img")); err == nil && fi.Mode().IsRegular() {
		hasImage = true
	}
	hasBuilder := false
	if _, err := os.Stat(filepath.Join(vmDir, "builder-image", "nixos.img")); err == nil {
		hasBuilder = true
	}

	cores, mem := qemu.ScaleToHost(qemu.ProfileDev)
	freeBytes := disk.FreeSpace(repoRoot)

	fmt.Printf("Repository:    %s\n", repoRoot)
	fmt.Printf("Dev VM image:  %v\n", hasImage)
	fmt.Printf("Builder image: %v (seed %s)\n", hasBuilder, builderVersion)
	fmt.Printf("Scratch disk:  ")
	if _, err := os.Stat(filepath.Join(vmDir, "nix-cache.qcow2")); err == nil {
		fmt.Println("present")
	} else {
		fmt.Println("none")
	}
	fmt.Printf("VM profile:    dev (%d cores, %dMB RAM)\n", cores, mem)
	fmt.Printf("KVM:           ")
	if _, err := os.Stat("/dev/kvm"); err == nil {
		fmt.Println("available")
	} else {
		fmt.Println("NOT available")
	}

	// What ./uv actually occupies. Sizes are bytes on disk, which for the
	// raw images is far below their apparent size once sparsified.
	fmt.Printf("\nHost disk free: %s\n", disk.SizeString(freeBytes))
	fmt.Println("build/ footprint (on disk, apparent):")
	type entry struct{ name, path string }
	rows := []entry{
		{"dev VM image", "vm/image"},
		{"runtime VM image", "vm/runtime-qemu-image"},
		{"builder seed", "vm/builder-image"},
		{"builder scratch cache", "vm/nix-cache.qcow2"},
		{"cabal store cache", "vm/build-cache.qcow2"},
		{"output share", "vm-output"},
		{"per-run scratch", "vm/tmp"},
		{"Go modules + cache", "go"},
	}
	total := uint64(0)
	for _, r := range rows {
		p := filepath.Join(buildDir, r.path)
		size := disk.AllocatedSize(p)
		total += size
		if size == 0 {
			continue
		}
		fmt.Printf("  %-22s %8s  %s\n", r.name, disk.SizeString(size), r.path)
		if img := filepath.Join(p, "nixos.img"); disk.IsDense(img) {
			fmt.Printf("  %-22s  dense raw image: ./uv vm sparsify de-allocates its zero blocks\n", "")
		}
	}
	fmt.Printf("  %-22s %8s\n", "total", disk.SizeString(total))
	if d := disk.AllocatedSize(filepath.Join(repoRoot, "dist-newstyle")); d > 0 {
		fmt.Printf("  (plus dist-newstyle: %s; ./uv clean)\n", disk.SizeString(d))
	}

	need, _ := disk.Required(devTarget.budget, disk.AllocatedSize(filepath.Join(vmDir, "nix-cache.qcow2")))
	verdict := "OK"
	if freeBytes < need {
		verdict = "NOT enough (./uv vm clean-image / ./uv clean --all to free)"
	}
	fmt.Printf("Cold dev image build needs %s free: %s\n", disk.SizeString(need), verdict)
	return 0
}

// signalServerConfig represents nix/signal-server.json.
type signalServerConfig struct {
	Version         string `json:"version"`
	Tag             string `json:"tag"`
	Owner           string `json:"owner"`
	Repo            string `json:"repo"`
	SHA256          string `json:"sha256"`
	JDK             string `json:"jdk"`
	MavenVersion    string `json:"mavenVersion"`
	OutputTimestamp string `json:"outputTimestamp"`
}

// githubTag represents a tag from the GitHub API.
type githubTag struct {
	Name string `json:"name"`
}

// vmSignalUpdate prompts with recent Signal-Server tags, lets the user
// pick one, computes the source hash, and updates signal-server.json.
func vmSignalUpdate(repoRoot string) int {
	configPath := filepath.Join(repoRoot, "nix", "signal-server.json")

	data, err := os.ReadFile(configPath)
	if err != nil {
		log.Fail(tag, fmt.Sprintf("Cannot read %s: %v", configPath, err))
		return 1
	}
	var cfg signalServerConfig
	if err := json.Unmarshal(data, &cfg); err != nil {
		log.Fail(tag, fmt.Sprintf("Cannot parse %s: %v", configPath, err))
		return 1
	}

	// Fetch recent tags from GitHub API
	log.Info(tag, fmt.Sprintf("Fetching recent tags from %s/%s...", cfg.Owner, cfg.Repo))
	apiURL := fmt.Sprintf("https://api.github.com/repos/%s/%s/tags?per_page=10", cfg.Owner, cfg.Repo)
	client := &http.Client{Timeout: 15 * time.Second}
	resp, err := client.Get(apiURL)
	if err != nil {
		log.Fail(tag, fmt.Sprintf("GitHub API error: %v", err))
		return 1
	}
	defer resp.Body.Close()

	if resp.StatusCode != 200 {
		log.Fail(tag, fmt.Sprintf("GitHub API returned %d", resp.StatusCode))
		return 1
	}

	var tags []githubTag
	if err := json.NewDecoder(resp.Body).Decode(&tags); err != nil {
		log.Fail(tag, fmt.Sprintf("Cannot parse tags: %v", err))
		return 1
	}

	if len(tags) == 0 {
		log.Fail(tag, "No tags found")
		return 1
	}

	// Display tags
	fmt.Printf("\nCurrent: %s\n\n", cfg.Tag)
	fmt.Println("Available Signal-Server versions:")
	limit := 10
	if len(tags) < limit {
		limit = len(tags)
	}
	for i := 0; i < limit; i++ {
		marker := "  "
		if tags[i].Name == cfg.Tag {
			marker = "* "
		}
		fmt.Printf("  %s[%d] %s\n", marker, i+1, tags[i].Name)
	}

	// Prompt
	fmt.Printf("\nSelect version (1-%d) or Enter to keep current: ", limit)
	reader := bufio.NewReader(os.Stdin)
	input, _ := reader.ReadString('\n')
	input = strings.TrimSpace(input)

	if input == "" {
		fmt.Println("Keeping current version.")
		return 0
	}

	var sel int
	if _, err := fmt.Sscanf(input, "%d", &sel); err != nil {
		log.Fail(tag, "Invalid selection")
		return 1
	}
	if sel < 1 || sel > limit {
		log.Fail(tag, fmt.Sprintf("Selection out of range (1-%d)", limit))
		return 1
	}

	selected := tags[sel-1]
	if selected.Name == cfg.Tag {
		fmt.Println("Already on this version.")
		return 0
	}

	// Compute source hash
	log.Info(tag, fmt.Sprintf("Computing source hash for %s...", selected.Name))
	tarURL := fmt.Sprintf("https://github.com/%s/%s/archive/refs/tags/%s.tar.gz",
		cfg.Owner, cfg.Repo, selected.Name)
	hashCmd := exec.Command("nix-prefetch-url", "--unpack", tarURL)
	hashOut, err := hashCmd.Output()
	if err != nil {
		log.Fail(tag, fmt.Sprintf("nix-prefetch-url failed: %v", err))
		return 1
	}
	newHash := strings.TrimSpace(string(hashOut))

	// Extract version from tag (strip leading "v")
	newVersion := strings.TrimPrefix(selected.Name, "v")

	// Update config
	cfg.Tag = selected.Name
	cfg.Version = newVersion
	cfg.SHA256 = newHash
	if len(newVersion) >= 8 {
		datePart := newVersion[:8]
		cfg.OutputTimestamp = fmt.Sprintf("%s-%s-%sT00:00:00Z",
			datePart[:4], datePart[4:6], datePart[6:8])
	}

	outData, err := json.MarshalIndent(cfg, "", "  ")
	if err != nil {
		log.Fail(tag, fmt.Sprintf("Cannot marshal config: %v", err))
		return 1
	}
	outData = append(outData, '\n')
	if err := os.WriteFile(configPath, outData, 0o644); err != nil {
		log.Fail(tag, fmt.Sprintf("Cannot write %s: %v", configPath, err))
		return 1
	}

	log.OK(tag, fmt.Sprintf("Updated signal-server.json to %s", selected.Name))
	fmt.Printf("  Tag:       %s\n", cfg.Tag)
	fmt.Printf("  Version:   %s\n", cfg.Version)
	fmt.Printf("  SHA256:    %s\n", cfg.SHA256)
	fmt.Printf("  Timestamp: %s\n", cfg.OutputTimestamp)
	fmt.Printf("\nRun './uv vm signal build-jar' to build with the new version.\n")
	return 0
}
