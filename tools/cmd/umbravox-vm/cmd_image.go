// SPDX-License-Identifier: Apache-2.0
package main

import (
	"bufio"
	"bytes"
	"compress/gzip"
	"context"
	"crypto/sha256"
	"encoding/hex"
	"encoding/json"
	"errors"
	"fmt"
	"io"
	"net/http"
	"os"
	"os/exec"
	"path/filepath"
	"strings"
	"sync"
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
	// The GitHub release tag of the default seed; the assets are
	// umbravox-builder.img.gz and its .sha256 sidecar. seed-2026.12.05 is the
	// first self-hosted seed (built by v0.5.0 inside a VM, M40.74; published
	// M40.80). v0.5.0, the hosted bootstrap seed before it, stays readable
	// with UMBRAVOX_BUILDER_VERSION=v0.5.0. (builder-v0.5.0 is not a release
	// tag and returns HTTP 404.)
	builderVersionDefault = "seed-2026.12.05"
	// builderSHA256Default is the SHA-256 of the umbravox-builder.img.gz
	// asset of builderVersionDefault, pinned in source (M40.85).  A download
	// of the default seed is checked against this value as well as against
	// the release's sidecar, so that the release alone cannot substitute a
	// different image: a changed asset needs a change in this repository.
	// (Checked 2026-12-12 against the packed seed, its sidecar and the
	// published asset, 553775117 bytes.)  A locally built seed ("local") is
	// never downloaded; an explicit UMBRAVOX_BUILDER_VERSION selects another
	// release and is checked against that release's sidecar only.
	builderSHA256Default = "bdb114e89a280458663798d46e0dfd9fc6d3940e832fdcc163758e8d66fc2b2a"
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
	run, ok := vmActions()[action]
	if !ok {
		fmt.Fprintf(os.Stderr, "Unknown vm action: %s\n", action)
		printVMHelp()
		return 2
	}
	return run(args[1:])
}

// vmActions maps each `uv vm` action to its command, which gets the
// remaining arguments.
func vmActions() map[string]func([]string) int {
	return map[string]func([]string) int{
		"build-image":         vmBuildImage,
		"build-runtime-image": vmBuildRuntimeImage,
		"build-testnet-image": vmBuildTestnetImage,
		"testnet":             vmTestnet,
		"clean-image":         vmCleanImage,
		"build-seed":          vmBuildSeed,
		"seed-pack":           func([]string) int { return vmSeedPack() },
		"seed-publish":        vmSeedPublish,
		"sparsify":            func([]string) int { return vmSparsify() },
		"smoke":               vmSmoke,
		"seed":                vmLegacySeed,
		"kyber":               vmKyber,
		"signal":              vmSignal,
		"integration":         vmIntegration,
		"info":                func([]string) int { return vmInfo() },
	}
}

// vmLegacySeed redirects the removed seed commands.
func vmLegacySeed([]string) int {
	log.Warn(tag, "Seed commands removed. Use './uv vm build-image' instead.")
	return 1
}

func printVMHelp() {
	fmt.Print(`Usage: ./uv vm <action>

Actions:
  build-image [--keep-scratch]    Build the dev VM image inside the builder VM
  build-runtime-image [--keep-scratch] Build the runtime VM image (needs a seed with build-target support)
  build-testnet-image [--keep-scratch] Build the MVP-09 test-network image (needs a seed that knows the target)
  testnet SCENARIO                Run an MVP-09 test-network scenario (doc/recovery/TESTNET.md)
  clean-image [--image|--runtime|--testnet|--builder|--scratch|--output]
                                  Remove the selected cached image(s); no flag removes all of them
  build-seed                      Build the next builder seed inside the current one (self-hosting)
  seed-pack                       Pack the builder seed for publication (image + SHA-256 sidecar)
  seed-publish TAG                Upload the packed seed as release TAG (GH_TOKEN, or a seed-upload-TAG branch; never overwrites)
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
	return bootBuilderVM(repoRoot, builderImagePath(repoRoot), devTarget, keepScratch, nil)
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
	label  string // what is built, for messages
	final  string // build/vm subdirectory receiving nixos.img
	budget disk.ImageBudget
}

var (
	devTarget = builderTarget{flake: "vm-image", label: "dev image", final: "image", budget: disk.DevImageBudget}
	// The runtime image is a different, smaller closure. The seed selects it
	// through build-target; the result never touches build/vm/image, so a
	// runtime build cannot destroy the dev image (it used to: M40.73).
	runtimeTarget = builderTarget{flake: "qemu-runtime-image", label: "runtime image", final: "runtime-qemu-image", budget: disk.RuntimeImageBudget}
	// The MVP-09 test network (nix/vm-testnet.nix, doc/recovery/TESTNET.md):
	// the network VM (bridges, NAT routers, test-only DNS server) and the
	// client VMs. Its closure is close to the runtime image's.
	testnetTarget = builderTarget{flake: "testnet-image", label: "test-network image", final: "testnet-image", budget: disk.RuntimeImageBudget}
	// The builder seed builds its own successor through the vm-image
	// attribute (see vmBuildSeed), and the result replaces the seed in place
	// once it is fully extracted.
	seedTarget = builderTarget{flake: "vm-image", label: "builder seed", final: "builder-image", budget: disk.SeedBudget}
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
		tgt.label, disk.SizeString(free), disk.SizeString(need)))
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
	return bootBuilderVM(repoRoot, builderImagePath(repoRoot), runtimeTarget, keepScratch, nil)
}

// seedsWithoutTestnetTarget are the published seeds whose build-target
// allowlist predates testnet-image (nix/vm-builder.nix, 2026-12-16). A seed
// built from this tree (./uv vm build-seed, recorded as "local") knows it;
// any other seed that does not refuses the target itself (fail closed).
var seedsWithoutTestnetTarget = map[string]bool{
	builderVersionWithoutBuildTarget: true,
	"seed-2026.12.05":                true,
}

// vmBuildTestnetImage builds the test-network image inside the builder VM.
func vmBuildTestnetImage(args []string) int {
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
	if seedsWithoutTestnetTarget[seedVersion()] {
		log.Fail(tag, fmt.Sprintf("builder seed %s does not know the testnet-image target (its allowlist predates it)", seedVersion()))
		log.Info(tag, "Build a seed from this tree first: ./uv vm build-seed (recorded as local).")
		return 1
	}
	if !imagePreflight(repoRoot, testnetTarget, keepScratch) {
		return 1
	}
	if code := ensureBuilder(repoRoot); code != 0 {
		return code
	}
	return bootBuilderVM(repoRoot, builderImagePath(repoRoot), testnetTarget, keepScratch, nil)
}

// builderSupportsBuildTarget reports whether the builder seed reads
// build-target from the output share. v0.5.0 does not; every later seed is
// published from nix/vm-builder.nix, which does.
func builderSupportsBuildTarget() bool {
	return os.Getenv("UMBRAVOX_BUILDER_SUPPORTS_BUILD_TARGET") == "1" ||
		seedVersion() != builderVersionWithoutBuildTarget
}

// seedVersionFile records which seed build/vm/builder-image/nixos.img is:
// the release tag it was downloaded under, or "local" for one built by
// ./uv vm build-seed. Without it an old cache cannot be told from the
// version a download would fetch, and a locally built seed would be
// treated as v0.5.0 — refused for the runtime target and given no scratch
// reuse — until a release tag is named by hand.
const seedVersionFile = "version"

var seedVersionOnce, seedVersionValue = sync.Once{}, ""

// seedVersion names the seed actually present: an explicit
// UMBRAVOX_BUILDER_VERSION wins, then the marker, then the configured
// version (what a download would fetch).
func seedVersion() string {
	seedVersionOnce.Do(func() {
		seedVersionValue = builderVersion
		if os.Getenv("UMBRAVOX_BUILDER_VERSION") != "" {
			return
		}
		root, err := repo.Root()
		if err != nil {
			return
		}
		data, err := os.ReadFile(filepath.Join(filepath.Dir(builderImagePath(root)), seedVersionFile))
		if v := strings.TrimSpace(string(data)); err == nil && v != "" {
			seedVersionValue = v
		}
	})
	return seedVersionValue
}

// writeSeedVersion records the provenance of the seed in the cache.
func writeSeedVersion(repoRoot, v string) {
	os.WriteFile(filepath.Join(filepath.Dir(builderImagePath(repoRoot)), seedVersionFile), []byte(v+"\n"), 0o644)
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

	dropOutdatedSeed(builderDir, builderImg)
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

// dropOutdatedSeed removes a cached seed downloaded under an older release
// tag, so the configured one replaces it (a locally built seed, "local", is
// never replaced; an explicit UMBRAVOX_BUILDER_VERSION has already been
// honoured).
func dropOutdatedSeed(builderDir, builderImg string) {
	if _, err := os.Stat(builderImg); err != nil || os.Getenv("UMBRAVOX_BUILDER_VERSION") != "" {
		return
	}
	if v := seedVersion(); v != builderVersion && v != "local" {
		log.Info(tag, fmt.Sprintf("Cached builder seed %s is not the configured %s; downloading the latter (./uv vm clean-image --builder keeps the old one out of the way)", v, builderVersion))
		os.Remove(builderImg)
		os.Remove(filepath.Join(builderDir, seedVersionFile))
	}
}

// builderDisks holds the disk and overlay paths created for a builder VM boot.
type builderDisks struct {
	srcDisk     string
	scratchDisk string
	overlay     *disk.Overlay
}

// prepareBuilderDisks creates the source disk, scratch disk, and COW overlay
// needed to boot the builder VM. The caller must clean up via cleanup().
func prepareBuilderDisks(repoRoot, diskImg, tmpDir string, overlayFn sourceOverlay) (*builderDisks, func(), error) {
	vmCacheDir := filepath.Join(repoRoot, "build", "vm")

	log.Info(tag, "Creating source disk (with .git for flake eval)...")
	srcDisk, err := createBuilderSourceDisk(repoRoot, tmpDir, overlayFn)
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

// sourceOverlay, when non-nil, edits the exported source tree in place after
// the worktree copy and before the ext2 image is made. The worktree itself is
// never modified.
type sourceOverlay func(srcDir string) error

// bootBuilderVM boots the builder VM to build one image target, watches the
// host's free space while it runs, and extracts the result sparsely into the
// target's own directory. Returns 0 on success.
func bootBuilderVM(repoRoot, builderImg string, tgt builderTarget, keepScratch bool, overlay sourceOverlay) int {
	vmCacheDir := filepath.Join(repoRoot, "build", "vm")
	tmpDir := filepath.Join(vmCacheDir, "tmp")
	diskImg, err := prepareBuilderHost(builderImg, tmpDir)
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}

	disks, diskCleanup, err := prepareBuilderDisks(repoRoot, diskImg, tmpDir, overlay)
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	defer diskCleanup()
	scratchBefore := disk.AllocatedSize(disks.scratchDisk)

	outputDir, statusFile, err := prepareBuilderOutput(repoRoot, tgt)
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}

	// ── Network filter ────────────────────────────────────────────
	stopFilter, networkMode, filterSockPath, err := startBuilderNetwork(repoRoot, tmpDir, outputDir)
	defer stopFilter()
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}

	spec, err := builderVMSpec(repoRoot, disks, outputDir, statusFile, networkMode, filterSockPath)
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	run := bootWatched(repoRoot, tgt, spec, tmpDir, disks.scratchDisk)

	// The scratch policy does not depend on the build succeeding: a disk the
	// seed cannot reuse, or one over its budget, is dead weight whether the
	// build passed or failed (a failed build on the v0.5.0 seed used to leave
	// 6GB behind). Only a reusable, in-budget scratch is kept as the partial
	// or complete build it holds.
	scratch := reportScratch(disks.scratchDisk, scratchBefore, keepScratch)

	if err := run.failure(statusFile); err != nil {
		log.Fail(tag, err.Error())
		scratch.noteKept()
		scratch.discard()
		return 1
	}

	// ── Scratch budget ────────────────────────────────────────────
	scratch.discard()

	// ── Extract result ────────────────────────────────────────────
	finalDir := filepath.Join(vmCacheDir, tgt.final)
	if err := decompressBuilderImage(outputDir, finalDir); err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	log.OK(tag, fmt.Sprintf("%s built inside builder VM: %s", tgt.label, finalDir))
	return 0
}

// prepareBuilderHost checks the host and empties the run's temp directory,
// and returns the builder image to boot.
func prepareBuilderHost(builderImg, tmpDir string) (string, error) {
	if err := repo.Preflight(filepath.Dir(builderImg), false); err != nil {
		return "", fmt.Errorf("Host preflight failed: %v", err)
	}
	diskImg, err := filepath.EvalSymlinks(builderImg)
	if err != nil {
		diskImg = builderImg
	}

	// Every VM command runs under the per-checkout ./uv flock, so anything
	// already here is left over from a killed run (M40.73: ~1GB after the
	// ENOSPC-hung builder).
	if err := prepareTmpDir(tmpDir); err != nil {
		return "", fmt.Errorf("Failed to prepare temp dir: %v", err)
	}
	return diskImg, nil
}

// prepareBuilderOutput readies the output share of a builder run: no status
// or image of an earlier run, and the build target the seed is to build.
func prepareBuilderOutput(repoRoot string, tgt builderTarget) (outputDir, statusFile string, err error) {
	outputDir = filepath.Join(repoRoot, "build", "vm-output")
	if err := os.MkdirAll(outputDir, 0o755); err != nil {
		return "", "", fmt.Errorf("Failed to create output dir: %v", err)
	}
	statusFile = filepath.Join(outputDir, "builder-status")
	os.Remove(statusFile)
	os.Remove(filepath.Join(outputDir, "nixos.img.zst"))
	// The seed reads one word: the flake package to build. Seeds that
	// predate it ignore the file and build vm-image.
	if err := os.WriteFile(filepath.Join(outputDir, "build-target"), []byte(tgt.flake+"\n"), 0o644); err != nil {
		return "", "", fmt.Errorf("Failed to write build-target file: %v", err)
	}
	return outputDir, statusFile, nil
}

// startBuilderNetwork starts the builder's network filter and records for the
// seed how to reach the network. stop is never nil and must be called.
func startBuilderNetwork(repoRoot, tmpDir, outputDir string) (stop func(), mode, sockPath string, err error) {
	stop, sockPath, err = setupNetworkFilter(repoRoot, tmpDir)
	if stop == nil {
		stop = func() {}
	}
	if err != nil {
		return stop, "", "", err
	}
	mode, err = writeBuilderNetwork(outputDir, sockPath)
	return stop, mode, sockPath, err
}

// writeBuilderNetwork tells the seed how to reach the network and returns
// that mode. It is one decision for the NIC and for the seed: behind the
// allowlist the guest can only reach the host-side proxy (guestfwd to
// 10.0.2.100:3128), so the seed routes nix through it; without the filter
// there is no such endpoint and the seed must go direct. Seeds that predate
// the file ignore it.
func writeBuilderNetwork(outputDir, filterSockPath string) (string, error) {
	mode := "direct"
	if filterSockPath != "" && os.Getenv("UMBRAVOX_BUILDER_UNRESTRICTED") == "" {
		mode = "proxy"
	}
	if err := os.WriteFile(filepath.Join(outputDir, "builder-network"), []byte(mode+"\n"), 0o644); err != nil {
		return "", fmt.Errorf("Failed to write builder-network file: %v", err)
	}
	return mode, nil
}

// builderVMLimits reads the resources and timeout of vm-defs/builder.yaml,
// falling back to the built-in defaults.
func builderVMLimits(repoRoot string) (vmctl.Resources, time.Duration, error) {
	resources := vmctl.Resources{Fraction: 75, MinCores: 2, MinMemMB: 2048}
	builderTimeout := 2 * time.Hour
	def, err := loadVMDef(repoRoot, "builder")
	if err != nil {
		return resources, builderTimeout, fmt.Errorf("failed to load vm-def: %v", err)
	}
	if def == nil {
		return resources, builderTimeout, nil
	}
	if def.Timeout > 0 {
		builderTimeout = def.Timeout
	}
	return def.Resources, builderTimeout, nil
}

// builderNetworkArgs is the builder VM's NIC. When the network filter is
// active, restrict=on prevents the guest from reaching the host or internet
// directly; guestfwd routes proxy traffic through the host-side netproxy
// UNIX socket instead.
func builderNetworkArgs(networkMode, filterSockPath string) string {
	if networkMode == "proxy" {
		return fmt.Sprintf(
			"-nic user,model=virtio,restrict=on,"+
				"guestfwd=tcp:10.0.2.100:3128-chardev:uvproxy "+
				"-chardev socket,id=uvproxy,path=%s",
			filterSockPath)
	}
	if filterSockPath != "" {
		log.Warn(tag, "Builder network allowlist DISABLED by "+
			"UMBRAVOX_BUILDER_UNRESTRICTED=1 (bootstrap repair only)")
	}
	return "-nic user,model=virtio"
}

// builderVMSpec describes the builder VM of one run.
func builderVMSpec(repoRoot string, disks *builderDisks, outputDir, statusFile, networkMode, filterSockPath string) (*vmctl.VMSpec, error) {
	resources, builderTimeout, err := builderVMLimits(repoRoot)
	if err != nil {
		return nil, err
	}
	networkArgs := builderNetworkArgs(networkMode, filterSockPath)
	outputShare := ninep.DefaultOutputShare(outputDir)
	return &vmctl.VMSpec{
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
	}, nil
}

// builderRun is how a watched builder VM run ended.
type builderRun struct {
	result  *vmctl.Result
	bootErr error
	reason  string // why the space watch stopped it, or ""
}

// bootWatched boots the builder VM under the host free-space watch: the
// guest cannot see the host filesystem; only the host can stop a scratch
// disk that is about to fill it.
func bootWatched(repoRoot string, tgt builderTarget, spec *vmctl.VMSpec, tmpDir, scratchDisk string) builderRun {
	res := vmctl.ResolveResources(spec.Resources)
	log.Info(tag, fmt.Sprintf("VM: %d cores, %dMB RAM", res.Cores, res.MemoryMB))
	log.Info(tag, fmt.Sprintf("Building %s inside builder VM (vmctl)...", tgt.label))
	fmt.Fprintln(os.Stderr)

	ctx, cancel := context.WithTimeout(context.Background(), spec.Timeout)
	defer cancel()
	watch := &disk.SpaceWatch{
		RepoRoot:    repoRoot,
		ScratchPath: scratchDisk,
		Logf: func(format string, a ...any) {
			log.Warn(tag, fmt.Sprintf(format, a...))
		},
	}
	watched, stopWatch := watch.Start(ctx)
	result, bootErr := (&vmctl.QEMUHypervisor{}).Boot(watched, spec, tmpDir)
	return builderRun{result: result, bootErr: bootErr, reason: stopWatch()}
}

// failure returns why the run failed: stopped by the watch, a boot error, a
// non-zero QEMU exit or the guest's status, checked in that order.
func (r builderRun) failure(statusFile string) error {
	if r.reason != "" {
		return errors.New(r.reason)
	}
	if r.bootErr != nil {
		return fmt.Errorf("QEMU error: %v", r.bootErr)
	}
	if r.result.ExitCode != 0 {
		return fmt.Errorf("QEMU exited with %d", r.result.ExitCode)
	}
	return checkBuilderResult(statusFile)
}

// builderScratch is the scratch disk after a run and, if it is not to be
// kept, why.
type builderScratch struct {
	path   string
	reason string
}

// reportScratch logs the scratch disk's size and decides whether it stays.
func reportScratch(path string, before uint64, keepScratch bool) builderScratch {
	after := disk.AllocatedSize(path)
	delta := int64(after) - int64(before)
	log.Info(tag, fmt.Sprintf("Scratch cache: %s on disk (%s during this build)",
		disk.SizeString(after), scratchDelta(delta)))
	return builderScratch{path: path, reason: scratchDiscardReason(after, keepScratch)}
}

// discard removes a scratch disk that is not to be kept.
func (s builderScratch) discard() {
	if s.reason == "" {
		return
	}
	log.Info(tag, s.reason)
	if err := os.Remove(s.path); err != nil {
		log.Warn(tag, fmt.Sprintf("Could not remove scratch cache: %v", err))
	}
}

// noteKept says, after a failed build, that a kept scratch holds part of it.
func (s builderScratch) noteKept() {
	if s.reason == "" {
		log.Info(tag, "The scratch cache holds the partial build; ./uv vm clean-image --scratch removes it.")
	}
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
			disk.SizeString(n), seedVersion())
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

// seedShim replaces nix/vm-image.nix in the tree handed to the published
// builder seed. That seed only ever builds `.#vm-image`, so the factory
// points the attribute at the builder image and lets the seed build its own
// successor inside a VM, with no nix on the host. Nothing else changes.
const seedShim = `# Generated by ./uv vm build-seed: the published builder seed only builds
# .#vm-image, so this tree makes that attribute the builder image
# (nix/vm-builder.nix) and the seed builds its own successor.
{ pkgs ? import <nixpkgs> { system = "x86_64-linux"; }
, karamelHome ? null
}:
{ qemu = import ./vm-builder.nix { inherit pkgs; }; }
`

// seedOverlay writes the shim into the exported tree. Flake evaluation uses
// the working tree of a dirty git checkout, so the modified file is what the
// seed evaluates.
func seedOverlay(srcDir string) error {
	return os.WriteFile(filepath.Join(srcDir, "nix", "vm-image.nix"), []byte(seedShim), 0o644)
}

// vmBuildSeed builds the next builder seed inside the current one. The seed
// in build/vm/builder-image is the base image of the run; its successor
// replaces it only after the VM has shut down and the new image is fully
// extracted.
func vmBuildSeed(args []string) int {
	_, keepScratch := parseImageBuildFlags(args)

	repoRoot, err := repo.Root()
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	if !imagePreflight(repoRoot, seedTarget, keepScratch) {
		return 1
	}
	if code := ensureBuilder(repoRoot); code != 0 {
		return code
	}
	log.Info(tag, fmt.Sprintf("Seed factory: builder seed %s builds its successor from this tree (nix/vm-builder.nix, same nixpkgs pin as the images)", seedVersion()))
	log.Info(tag, "The exported tree's nix/vm-image.nix is replaced by a shim so that .#vm-image is the builder image; the worktree is not modified.")
	if code := bootBuilderVM(repoRoot, builderImagePath(repoRoot), seedTarget, keepScratch, seedOverlay); code != 0 {
		return code
	}
	// From here on this checkout knows the seed honours build-target and
	// reuses its scratch, whatever release tag the download default names.
	writeSeedVersion(repoRoot, "local")
	log.Info(tag, "Seed recorded as local: ./uv vm build-image and ./uv vm build-runtime-image now use it without UMBRAVOX_BUILDER_VERSION; publish it with ./uv vm seed-publish <tag>.")
	return 0
}

// vmSeedPack writes the release assets for the builder seed:
// umbravox-builder.img.gz and its SHA-256 sidecar, the names ensureBuilderImage
// downloads. The gzip stream carries no name or timestamp.
func vmSeedPack() int {
	repoRoot, err := repo.Root()
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	seed := builderImagePath(repoRoot)
	fi, err := os.Stat(seed)
	if err != nil || !fi.Mode().IsRegular() {
		log.Fail(tag, fmt.Sprintf("Builder seed missing at %s (./uv vm build-seed)", seed))
		return 1
	}
	rawHash, err := sha256File(seed)
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	gzPath := filepath.Join(repoRoot, "build", "release", "umbravox-builder.img.gz")
	gzHash, err := packSeed(seed, gzPath)
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	log.OK(tag, fmt.Sprintf("umbravox-builder.img.gz      %s  sha256 %s", formatSize(pathSize(gzPath)), gzHash))
	log.Info(tag, fmt.Sprintf("umbravox-builder.img (raw)    %s  sha256 %s", formatSize(uint64(fi.Size())), rawHash))
	log.Info(tag, "Publish with: GH_TOKEN=<token> ./uv vm seed-publish <tag>   (then set builderVersionDefault in tools/cmd/umbravox-vm/cmd_image.go to <tag>)")
	return 0
}

// packSeed writes the compressed seed and its SHA-256 sidecar and returns
// the compressed file's digest.
func packSeed(seed, gzPath string) (string, error) {
	if err := os.MkdirAll(filepath.Dir(gzPath), 0o755); err != nil {
		return "", err
	}
	os.Remove(gzPath)
	log.Info(tag, "Compressing the builder seed (gzip -6 -n)...")
	if err := gzipFile(seed, gzPath); err != nil {
		return "", err
	}
	gzHash, err := sha256File(gzPath)
	if err != nil {
		return "", err
	}
	if err := os.WriteFile(gzPath+".sha256", []byte(gzHash+"  umbravox-builder.img.gz\n"), 0o644); err != nil {
		return "", err
	}
	return gzHash, nil
}

// seedRepoAPI is the GitHub API of the repository that hosts the seed release.
const seedRepoAPI = "https://api.github.com/repos/UmbraVoxResearch/UmbraVOX"

// vmSeedPublish uploads the packed builder seed as a GitHub release that
// holds only the seed assets. A seed release is never an application release
// (./uv release stays fail-closed), and an existing tag is never replaced:
// a published seed is what other checkouts verify against, so a new seed gets
// a new tag. Authentication is GH_TOKEN (contents:write on the repository).
func vmSeedPublish(args []string) int {
	if len(args) != 1 {
		log.Fail(tag, "usage: GH_TOKEN=<token> ./uv vm seed-publish <tag>")
		return 2
	}
	// The release tag is also the log prefix of everything that follows.
	tag := args[0]
	token := githubToken()
	if token == "" {
		log.Fail(tag, "GH_TOKEN is not set (a token with contents:write on the repository)")
		return 2
	}
	repoRoot, err := repo.Root()
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	if err := checkPackedSeed(repoRoot); err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	head, err := exec.Command("git", "-C", repoRoot, "rev-parse", "HEAD").Output()
	if err != nil {
		log.Fail(tag, fmt.Sprintf("git rev-parse HEAD: %v", err))
		return 1
	}
	commit := strings.TrimSpace(string(head))

	gh := &seedGitHub{token: token, client: &http.Client{Timeout: 30 * time.Minute}}
	created, err := gh.createSeedRelease(tag, commit)
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	if err := gh.uploadSeedAssets(tag, repoRoot, created.UploadURL); err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	log.OK(tag, "Seed published: "+created.HTMLURL)
	log.Info(tag, "Set builderVersionDefault in tools/cmd/umbravox-vm/cmd_image.go to "+tag+" and commit, so fresh checkouts download this seed.")
	return 0
}

// githubToken is GH_TOKEN, else GITHUB_TOKEN.
func githubToken() string {
	if token := os.Getenv("GH_TOKEN"); token != "" {
		return token
	}
	return os.Getenv("GITHUB_TOKEN")
}

// checkPackedSeed checks the packed seed against its SHA-256 sidecar.
func checkPackedSeed(repoRoot string) error {
	gzPath := filepath.Join(repoRoot, "build", "release", "umbravox-builder.img.gz")
	sidecar, err := os.ReadFile(gzPath + ".sha256")
	if err != nil {
		return fmt.Errorf("Packed seed missing (%v); run ./uv vm seed-pack", err)
	}
	gzHash, err := sha256File(gzPath)
	if err != nil || gzHash != strings.Fields(string(sidecar))[0] {
		return errors.New("The packed seed does not match its SHA-256 sidecar; run ./uv vm seed-pack again")
	}
	return nil
}

// seedGitHub is the authenticated GitHub API client of a seed publication.
type seedGitHub struct {
	token  string
	client *http.Client
}

func (g *seedGitHub) do(method, url string, body io.Reader, contentType string) (int, []byte, error) {
	req, err := http.NewRequest(method, url, body)
	if err != nil {
		return 0, nil, err
	}
	req.Header.Set("Authorization", "Bearer "+g.token)
	req.Header.Set("Accept", "application/vnd.github+json")
	req.Header.Set("X-GitHub-Api-Version", "2022-11-28")
	if contentType != "" {
		req.Header.Set("Content-Type", contentType)
	}
	resp, err := g.client.Do(req)
	if err != nil {
		return 0, nil, err
	}
	defer resp.Body.Close()
	data, err := io.ReadAll(io.LimitReader(resp.Body, 1<<20))
	return resp.StatusCode, data, err
}

// createdRelease is what GitHub answers for a new release.
type createdRelease struct {
	ID        int64  `json:"id"`
	UploadURL string `json:"upload_url"`
	HTMLURL   string `json:"html_url"`
}

// createSeedRelease creates the seed-only prerelease releaseTag at commit,
// refusing a tag that already has a release.
func (g *seedGitHub) createSeedRelease(releaseTag, commit string) (createdRelease, error) {
	var created createdRelease
	code, data, err := g.do(http.MethodGet, seedRepoAPI+"/releases/tags/"+releaseTag, nil, "")
	if err != nil {
		return created, err
	}
	if code != http.StatusNotFound {
		return created, fmt.Errorf("Release %s already exists (HTTP %d); a published seed is never replaced, use a new tag", releaseTag, code)
	}

	notes := fmt.Sprintf("Builder seed `%s`, built from commit %s by the previous seed inside a VM "+
		"(`./uv vm build-seed`). Proxy routing, build-target support, persistent scratch database with trimming. "+
		"This release holds only the builder seed; it is not an application release.", releaseTag, commit[:12])
	release, err := json.Marshal(map[string]any{
		"tag_name": releaseTag, "target_commitish": commit, "name": "Builder seed " + releaseTag + " (not an application release)",
		"body": notes, "prerelease": true,
	})
	if err != nil {
		return created, err
	}
	code, data, err = g.do(http.MethodPost, seedRepoAPI+"/releases", bytes.NewReader(release), "application/json")
	if err != nil || code != http.StatusCreated {
		return created, fmt.Errorf("Creating the release failed (HTTP %d): %v %s", code, err, tailOf(data))
	}
	if err := json.Unmarshal(data, &created); err != nil || created.ID == 0 {
		return created, errors.New("Malformed release response")
	}
	return created, nil
}

// uploadSeedAssets uploads the sidecar, then the image, to the new release.
func (g *seedGitHub) uploadSeedAssets(releaseTag, repoRoot, uploadTemplate string) error {
	for _, name := range []string{"umbravox-builder.img.gz.sha256", "umbravox-builder.img.gz"} {
		if err := g.uploadSeedAsset(releaseTag, repoRoot, uploadTemplate, name); err != nil {
			return err
		}
	}
	return nil
}

func (g *seedGitHub) uploadSeedAsset(releaseTag, repoRoot, uploadTemplate, name string) error {
	f, err := os.Open(filepath.Join(repoRoot, "build", "release", name))
	if err != nil {
		return err
	}
	contentType := "application/octet-stream"
	if strings.HasSuffix(name, ".sha256") {
		contentType = "text/plain"
	}
	uploadURL := strings.Replace(uploadTemplate, "{?name,label}", "?name="+name, 1)
	log.Info(releaseTag, "Uploading "+name+"...")
	code, data, err := g.do(http.MethodPost, uploadURL, f, contentType)
	f.Close()
	if err != nil || code != http.StatusCreated {
		return fmt.Errorf("Uploading %s failed (HTTP %d): %v %s", name, code, err, tailOf(data))
	}
	return nil
}

func tailOf(data []byte) string {
	if len(data) > 300 {
		data = data[len(data)-300:]
	}
	return strings.TrimSpace(string(data))
}

func sha256File(path string) (string, error) {
	f, err := os.Open(path)
	if err != nil {
		return "", err
	}
	defer f.Close()
	h := sha256.New()
	if _, err := io.Copy(h, f); err != nil {
		return "", err
	}
	return hex.EncodeToString(h.Sum(nil)), nil
}

func gzipFile(src, dst string) error {
	in, err := os.Open(src)
	if err != nil {
		return err
	}
	defer in.Close()
	out, err := os.OpenFile(dst, os.O_WRONLY|os.O_CREATE|os.O_EXCL, 0o644)
	if err != nil {
		return err
	}
	defer out.Close()
	cmd := exec.Command("gzip", "-6", "-n", "-c")
	cmd.Stdin = in
	cmd.Stdout = out
	cmd.Stderr = os.Stderr
	if err := cmd.Run(); err != nil {
		os.Remove(dst)
		return fmt.Errorf("gzip: %w", err)
	}
	return out.Sync()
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
	expectedHash, ok := sidecarDigest(hashData)
	if !ok {
		log.Fail(tag, "Malformed builder SHA-256 sidecar")
		return 1
	}
	if err := checkSeedPin(builderVersion, expectedHash); err != nil {
		log.Fail(tag, err.Error())
		os.Remove(hashFile)
		return 1
	}
	return installBuilderImage(repoRoot, builderDir, builderImg, hashFile, expectedHash)
}

// sidecarDigest is the SHA-256 a sidecar names: its first field, 64 hex
// digits.
func sidecarDigest(data []byte) (string, bool) {
	fields := strings.Fields(string(data))
	if len(fields) == 0 || len(fields[0]) != 64 {
		return "", false
	}
	if _, err := hex.DecodeString(fields[0]); err != nil {
		return "", false
	}
	return fields[0], true
}

// installBuilderImage downloads the compressed seed, checks it against
// expectedHash and unpacks it as builderImg.
func installBuilderImage(repoRoot, builderDir, builderImg, hashFile, expectedHash string) int {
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
	writeSeedVersion(repoRoot, builderVersion)

	if fi, statErr := os.Stat(builderImg); statErr == nil {
		log.Info(tag, fmt.Sprintf("Builder image: %s apparent, %s on disk",
			formatSize(uint64(fi.Size())), formatSize(disk.AllocatedSize(builderImg))))
	}
	log.OK(tag, "Builder image ready.")
	return 0
}

// checkSeedPin is the trust anchor of the default seed's download (M40.85):
// the sidecar that came with the release must name the hash pinned in
// source, so that the release alone cannot substitute another image.  Any
// other release was asked for explicitly (UMBRAVOX_BUILDER_VERSION) and is
// checked against its own sidecar only.
func checkSeedPin(version, sidecarHash string) error {
	if version == builderVersionDefault && sidecarHash != builderSHA256Default {
		return fmt.Errorf("the sidecar of %s names SHA-256 %s, not the %s pinned in tools/cmd/umbravox-vm/cmd_image.go; refusing the download",
			builderVersionDefault, sidecarHash, builderSHA256Default)
	}
	return nil
}

func fallbackLocalBuild(repoRoot, builderDir string) int {
	log.Fail(tag, "Builder image unavailable; implicit host Nix fallback disabled. Provision a verified builder image or repair the download.")
	return 1
}

// createBuilderSourceDisk creates a source disk including .git for flake eval.
func createBuilderSourceDisk(repoRoot, tmpDir string, overlay sourceOverlay) (string, error) {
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

	if err := exportWorktree(repoRoot, srcDir); err != nil {
		return "", err
	}
	if err := adjustExport(srcDir, overlay); err != nil {
		return "", err
	}

	// Build ext2 image — larger block count for .git
	genCmd := exec.Command("genext2fs", "-b", "2097152", "-d", srcDir, diskPath)
	if out, err := genCmd.CombinedOutput(); err != nil {
		return "", fmt.Errorf("genext2fs: %w\n%s", err, out)
	}

	return diskPath, nil
}

// exportWorktree copies the worktree INCLUDING .git (needed for flake eval)
// into srcDir.
func exportWorktree(repoRoot, srcDir string) error {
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
		return fmt.Errorf("tar pipe: %w", err)
	}
	tarExtract.Stdin = pipe
	if err := tarCreate.Start(); err != nil {
		return fmt.Errorf("tar create: %w", err)
	}
	if err := tarExtract.Start(); err != nil {
		return fmt.Errorf("tar extract: %w", err)
	}
	if err := tarCreate.Wait(); err != nil {
		return fmt.Errorf("tar create: %w", err)
	}
	if err := tarExtract.Wait(); err != nil {
		return fmt.Errorf("tar extract: %w", err)
	}
	return nil
}

// adjustExport prepares the exported tree for the guest.
func adjustExport(srcDir string, overlay sourceOverlay) error {
	// A git worktree's .git is a pointer to a directory of the main
	// checkout, which the guest does not have: nix would fail to open the
	// flake as a Git tree. Without the pointer it reads the export as a path
	// flake (disk.PlainFlakeTree). The worktree itself is never modified.
	if removed, err := disk.PlainFlakeTree(srcDir); err != nil {
		return err
	} else if removed {
		log.Info(tag, "Exported tree: .git is a worktree pointer whose target is not in the guest; removed, nix reads the tree as a path flake")
	}
	if overlay != nil {
		if err := overlay(srcDir); err != nil {
			return fmt.Errorf("source overlay: %w", err)
		}
	}
	return nil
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
		{"--testnet", "testnet-image", "test-network VM image (./uv vm testnet); rebuild with ./uv vm build-testnet-image"},
		{"--builder", "builder-image", "builder seed; downloaded again on the next image build"},
		{"--scratch", "nix-cache.qcow2", "builder scratch cache; the next image build runs cold"},
		{"--output", "vm-output", "builder/exec output share"},
		{"--output", "vm-runtime-output", "runtime output share (legacy location)"},
	}
	selected, ok := cleanSelection(args)
	if !ok {
		return 2
	}

	buildDir := filepath.Join(repoRoot, "build")
	freed := uint64(0)
	for _, it := range items {
		if len(args) == 0 || selected[it.flag] {
			freed += removeCached(buildDir, "vm/"+it.path, it.what)
		}
	}
	if len(args) == 0 {
		// Per-run scratch is swept at every VM command; this is only reached
		// after a kill.
		freed += removeCached(buildDir, "vm/tmp", "per-run source disks and overlays")
	}
	if freed == 0 {
		log.OK(tag, "Nothing to remove")
		return 0
	}
	log.OK(tag, fmt.Sprintf("Freed %s on disk", disk.SizeString(freed)))
	return 0
}

// cleanSelection reads the clean-image flags; an unknown one is refused.
func cleanSelection(args []string) (map[string]bool, bool) {
	selected := map[string]bool{}
	for _, a := range args {
		switch a {
		case "--image", "--runtime", "--testnet", "--builder", "--scratch", "--output":
			selected[a] = true
		default:
			log.Fail(tag, fmt.Sprintf("Unknown clean-image option %q", a))
			log.Info(tag, "Usage: ./uv vm clean-image [--image|--runtime|--testnet|--builder|--scratch|--output]   (no flag: all)")
			return nil, false
		}
	}
	return selected, true
}

// removeCached removes build/<path> and returns the bytes it freed.
func removeCached(buildDir, path, what string) uint64 {
	p := filepath.Join(buildDir, path)
	size := disk.AllocatedSize(p)
	if size == 0 {
		return 0
	}
	if err := os.RemoveAll(p); err != nil {
		log.Fail(tag, fmt.Sprintf("Could not remove %s: %v", p, err))
		return 0
	}
	log.Info(tag, fmt.Sprintf("Removed %-22s %8s  %s", path, disk.SizeString(size), what))
	return size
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
		n, bad := sparsifyImage(repoRoot, rel)
		freed += n
		failed = failed || bad
	}
	if failed {
		return 1
	}
	log.OK(tag, fmt.Sprintf("Sparsify: %s freed on the host", disk.SizeString(freed)))
	return 0
}

// sparsifyImage sparsifies build/vm/<rel> if it is there and returns the
// bytes freed and whether it failed.
func sparsifyImage(repoRoot, rel string) (uint64, bool) {
	p := filepath.Join(repoRoot, "build", "vm", rel)
	fi, err := os.Stat(p)
	if err != nil || !fi.Mode().IsRegular() {
		return 0, false
	}
	n, ok, err := disk.Sparsify(p)
	switch {
	case err != nil && ok:
		log.Warn(tag, fmt.Sprintf("%s: %v", rel, err))
	case err != nil:
		log.Fail(tag, fmt.Sprintf("%s: %v", rel, err))
		return 0, true
	default:
		log.OK(tag, fmt.Sprintf("%s: %s freed, now %s on disk (%s apparent)",
			rel, disk.SizeString(n), disk.SizeString(disk.AllocatedSize(p)), formatSize(uint64(fi.Size()))))
		return n, false
	}
	return 0, false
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

	signalBin, ok := ensureHostTool(repoRoot, "vm-signal")
	if !ok {
		return 1
	}

	switch args[0] {
	case "test":
		return vmSignalTest(repoRoot, args[1:])
	case "update":
		return vmSignalUpdate(repoRoot)
	}
	signalCmd, ok := signalToolCommands[args[0]]
	if !ok {
		fmt.Fprintf(os.Stderr, "Unknown signal action: %s\n", args[0])
		return 2
	}
	return runHostTool(repoRoot, "vm-signal "+signalCmd, signalBin, signalCmd)
}

// signalToolCommands maps a `uv vm signal` action to the vm-signal command.
var signalToolCommands = map[string]string{
	"build-jar":    "build-jar",
	"extract-hash": "extract-hash",
	"run":          "interactive",
	"health":       "check-health",
}

func vmSignalTest(repoRoot string, args []string) int {
	testBin, ok := ensureHostTool(repoRoot, "signal-test")
	if !ok {
		return 1
	}
	return runHostTool(repoRoot, "signal-test", testBin, args...)
}

// ensureHostTool returns build/tools/<name>, building it on first use.
func ensureHostTool(repoRoot, name string) (string, bool) {
	bin := filepath.Join(repoRoot, "build", "tools", name)
	if _, err := os.Stat(bin); !os.IsNotExist(err) {
		return bin, true
	}
	log.Info(tag, "Building "+name+" tool...")
	buildCmd := exec.Command("go", "build", "-trimpath", "-ldflags=-s -w", "-o", bin, "./cmd/"+name+"/")
	buildCmd.Dir = filepath.Join(repoRoot, "tools")
	buildCmd.Env = append(os.Environ(),
		"GOMODCACHE="+filepath.Join(repoRoot, "build", "go", "mod"),
		"GOCACHE="+filepath.Join(repoRoot, "build", "go", "cache"))
	if out, err := buildCmd.CombinedOutput(); err != nil {
		log.Fail(tag, fmt.Sprintf("Failed to build %s: %v\n%s", name, err, out))
		return "", false
	}
	return bin, true
}

// runHostTool runs a tool on this terminal and returns its exit status.
func runHostTool(repoRoot, what, bin string, args ...string) int {
	cmd := exec.Command(bin, args...)
	cmd.Dir = repoRoot
	cmd.Stdout = os.Stdout
	cmd.Stderr = os.Stderr
	cmd.Stdin = os.Stdin
	if err := cmd.Run(); err != nil {
		if exitErr, ok := err.(*exec.ExitError); ok {
			return exitErr.ExitCode()
		}
		log.Fail(tag, fmt.Sprintf("%s failed: %v", what, err))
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

	cores, mem := qemu.ScaleToHost(qemu.ProfileDev)
	freeBytes := disk.FreeSpace(repoRoot)

	fmt.Printf("Repository:    %s\n", repoRoot)
	fmt.Printf("Dev VM image:  %v\n", hasImage)
	fmt.Printf("Builder image: %v (seed %s)\n", pathExists(filepath.Join(vmDir, "builder-image", "nixos.img")), seedVersion())
	fmt.Printf("Scratch disk:  ")
	printWhether(pathExists(filepath.Join(vmDir, "nix-cache.qcow2")), "present", "none")
	fmt.Printf("VM profile:    dev (%d cores, %dMB RAM)\n", cores, mem)
	fmt.Printf("KVM:           ")
	printWhether(pathExists("/dev/kvm"), "available", "NOT available")

	// What ./uv actually occupies. Sizes are bytes on disk, which for the
	// raw images is far below their apparent size once sparsified.
	fmt.Printf("\nHost disk free: %s\n", disk.SizeString(freeBytes))
	printFootprint(repoRoot, buildDir)

	need, _ := disk.Required(devTarget.budget, disk.AllocatedSize(filepath.Join(vmDir, "nix-cache.qcow2")))
	verdict := "OK"
	if freeBytes < need {
		verdict = "NOT enough (./uv vm clean-image / ./uv clean --all to free)"
	}
	fmt.Printf("Cold dev image build needs %s free: %s\n", disk.SizeString(need), verdict)
	return 0
}

func pathExists(path string) bool {
	_, err := os.Stat(path)
	return err == nil
}

func printWhether(yes bool, ifYes, ifNo string) {
	if yes {
		fmt.Println(ifYes)
		return
	}
	fmt.Println(ifNo)
}

// printFootprint lists what build/ (and dist-newstyle) occupy on disk.
func printFootprint(repoRoot, buildDir string) {
	fmt.Println("build/ footprint (on disk, apparent):")
	type entry struct{ name, path string }
	rows := []entry{
		{"dev VM image", "vm/image"},
		{"runtime VM image", "vm/runtime-qemu-image"},
		{"test-network VM image", "vm/testnet-image"},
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

	cfg, err := readSignalConfig(configPath)
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	tags, err := fetchSignalTags(cfg)
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	selected, code := chooseSignalTag(tags, cfg.Tag)
	if selected == nil {
		return code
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
	cfg.selectTag(selected.Name, strings.TrimSpace(string(hashOut)))

	if err := writeSignalConfig(configPath, cfg); err != nil {
		log.Fail(tag, err.Error())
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

func readSignalConfig(configPath string) (signalServerConfig, error) {
	var cfg signalServerConfig
	data, err := os.ReadFile(configPath)
	if err != nil {
		return cfg, fmt.Errorf("Cannot read %s: %v", configPath, err)
	}
	if err := json.Unmarshal(data, &cfg); err != nil {
		return cfg, fmt.Errorf("Cannot parse %s: %v", configPath, err)
	}
	return cfg, nil
}

// fetchSignalTags asks the GitHub API for the recent tags.
func fetchSignalTags(cfg signalServerConfig) ([]githubTag, error) {
	log.Info(tag, fmt.Sprintf("Fetching recent tags from %s/%s...", cfg.Owner, cfg.Repo))
	apiURL := fmt.Sprintf("https://api.github.com/repos/%s/%s/tags?per_page=10", cfg.Owner, cfg.Repo)
	client := &http.Client{Timeout: 15 * time.Second}
	resp, err := client.Get(apiURL)
	if err != nil {
		return nil, fmt.Errorf("GitHub API error: %v", err)
	}
	defer resp.Body.Close()

	if resp.StatusCode != 200 {
		return nil, fmt.Errorf("GitHub API returned %d", resp.StatusCode)
	}

	var tags []githubTag
	if err := json.NewDecoder(resp.Body).Decode(&tags); err != nil {
		return nil, fmt.Errorf("Cannot parse tags: %v", err)
	}

	if len(tags) == 0 {
		return nil, errors.New("No tags found")
	}
	return tags, nil
}

// chooseSignalTag lists up to ten tags and reads the user's choice. It
// returns nil and the exit status when there is nothing to update to.
func chooseSignalTag(tags []githubTag, current string) (*githubTag, int) {
	limit := printSignalTags(tags, current)

	// Prompt
	fmt.Printf("\nSelect version (1-%d) or Enter to keep current: ", limit)
	reader := bufio.NewReader(os.Stdin)
	input, _ := reader.ReadString('\n')
	input = strings.TrimSpace(input)

	if input == "" {
		fmt.Println("Keeping current version.")
		return nil, 0
	}

	var sel int
	if _, err := fmt.Sscanf(input, "%d", &sel); err != nil {
		log.Fail(tag, "Invalid selection")
		return nil, 1
	}
	if sel < 1 || sel > limit {
		log.Fail(tag, fmt.Sprintf("Selection out of range (1-%d)", limit))
		return nil, 1
	}

	if tags[sel-1].Name == current {
		fmt.Println("Already on this version.")
		return nil, 0
	}
	return &tags[sel-1], 0
}

// printSignalTags lists up to ten tags and returns how many it listed.
func printSignalTags(tags []githubTag, current string) int {
	fmt.Printf("\nCurrent: %s\n\n", current)
	fmt.Println("Available Signal-Server versions:")
	limit := 10
	if len(tags) < limit {
		limit = len(tags)
	}
	for i := 0; i < limit; i++ {
		marker := "  "
		if tags[i].Name == current {
			marker = "* "
		}
		fmt.Printf("  %s[%d] %s\n", marker, i+1, tags[i].Name)
	}
	return limit
}

// selectTag moves the configuration to a tag and its source hash.
func (cfg *signalServerConfig) selectTag(name, hash string) {
	// Extract version from tag (strip leading "v")
	newVersion := strings.TrimPrefix(name, "v")
	cfg.Tag = name
	cfg.Version = newVersion
	cfg.SHA256 = hash
	if len(newVersion) >= 8 {
		datePart := newVersion[:8]
		cfg.OutputTimestamp = fmt.Sprintf("%s-%s-%sT00:00:00Z",
			datePart[:4], datePart[4:6], datePart[6:8])
	}
}

func writeSignalConfig(configPath string, cfg signalServerConfig) error {
	outData, err := json.MarshalIndent(cfg, "", "  ")
	if err != nil {
		return fmt.Errorf("Cannot marshal config: %v", err)
	}
	outData = append(outData, '\n')
	if err := os.WriteFile(configPath, outData, 0o644); err != nil {
		return fmt.Errorf("Cannot write %s: %v", configPath, err)
	}
	return nil
}
