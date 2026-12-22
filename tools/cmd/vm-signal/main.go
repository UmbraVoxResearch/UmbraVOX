// Command vm-signal manages the UmbraVOX Signal-Server VM lifecycle.
//
// This is the Go replacement for scripts/vm-signal-server-run.sh.
//
// Usage:
//
//	vm-signal build-jar     Stage 1: boot build VM with network, run Maven, output JAR
//	vm-signal interactive   Stage 2: boot runtime VM with services
//	vm-signal check         Stage 2: boot runtime VM, health-check, exit
//	vm-signal check-health  Stage 2: host-side health endpoint verification
//
// Requires: qemu-system-x86_64, /dev/kvm
package main

import (
	"context"
	"errors"
	"flag"
	"fmt"
	"net/http"
	"os"
	"os/exec"
	"path/filepath"
	"regexp"
	"strings"
	"time"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/repo"
	"github.com/UmbraVoxResearch/vmctl"
)

// ANSI color helpers.
const (
	red    = "\033[0;31m"
	green  = "\033[0;32m"
	blue   = "\033[0;34m"
	yellow = "\033[1;33m"
	nc     = "\033[0m"
)

const usage = `vm-signal — UmbraVOX Signal-Server VM runner

Usage:
  vm-signal <subcommand> [flags]

Subcommands:
  build-jar      Stage 1: boot build VM with network, run Maven, output JAR
  extract-hash   Extract FOD hash from failed build log and patch nix file
  interactive    Stage 2: boot runtime VM with services (interactive shell)
  check          Stage 2: boot runtime VM, health-check, exit
  check-health   Stage 2: host-side health endpoint verification

Flags for 'build-jar':
  --network-policy <path>   Network policy file (reserved, not yet implemented)
  --output-dir <path>       JAR output directory (default: build/signal-server-jar)
  --timeout <duration>      Kill QEMU after this duration (default: 30m)

Flags for 'extract-hash':
  --log <path>              Build log file (default: build/signal-server-build.log)
  --nix-file <path>         Nix file to patch (default: nix/signal-server-build.nix)
  --dry-run                 Print the hash but do not patch the file

Flags for 'check-health':
  --host <host>             Health check host (default: localhost)
  --port <port>             Health check port (default: 8081)
  --retries <n>             Max retries (default: 30)

Flags for 'check':
  --timeout <duration>      Health-check timeout (default: 120s)
  --endpoint <url>          Health endpoint URL (default: http://localhost:8081/healthcheck)

Requires: qemu-system-x86_64, /dev/kvm
The VM images must be pre-built via './uv vm signal build-jar'.
`

func logMsg(color, msg string) {
	fmt.Fprintf(os.Stderr, "%s[SIGNAL-VM]%s %s\n", color, nc, msg)
}

func main() {
	flag.Usage = func() { fmt.Fprint(os.Stderr, usage) }
	flag.Parse()

	args := flag.Args()
	if len(args) == 0 {
		flag.Usage()
		os.Exit(2)
	}

	os.Exit(run(args))
}

func run(args []string) int {
	subcmd := args[0]
	switch subcmd {
	case "build-jar":
		fs := flag.NewFlagSet("build-jar", flag.ExitOnError)
		// TODO: --network-policy is reserved for future per-build egress filtering;
		// currently all build VMs use the same user-mode NAT NIC.
		_ = fs.String("network-policy", "conf/vm-network-policy.conf", "network policy file (reserved, not yet implemented)")
		outputDir := fs.String("output-dir", "", "JAR output directory")
		fs.Parse(args[1:])
		return runBuildJar(*outputDir)

	case "extract-hash":
		fs := flag.NewFlagSet("extract-hash", flag.ExitOnError)
		logFile := fs.String("log", "", "build log file")
		nixFile := fs.String("nix-file", "", "nix file to patch")
		dryRun := fs.Bool("dry-run", false, "print hash without patching")
		fs.Parse(args[1:])
		return runExtractHash(*logFile, *nixFile, *dryRun)

	case "interactive":
		fs := flag.NewFlagSet("interactive", flag.ExitOnError)
		fs.Parse(args[1:])
		return runRuntime("interactive")

	case "check":
		fs := flag.NewFlagSet("check", flag.ExitOnError)
		fs.Parse(args[1:])
		return runRuntime("check")

	case "check-health":
		fs := flag.NewFlagSet("check-health", flag.ExitOnError)
		host := fs.String("host", "localhost", "health check host")
		port := fs.Int("port", 8081, "health check port")
		retries := fs.Int("retries", 30, "max retries")
		fs.Parse(args[1:])
		if err := runCheckHealth(*host, *port, *retries); err != nil {
			logMsg(red, err.Error())
			return 1
		}
		return 0

	case "help", "-h", "--help":
		flag.Usage()
		return 0

	default:
		fmt.Fprintf(os.Stderr, "vm-signal: unknown subcommand %q\n\n", subcmd)
		flag.Usage()
		return 2
	}
}

// preflightCheck validates KVM and QEMU availability.
// Delegates to vmctl.PreflightQEMU.
func preflightCheck() error {
	return vmctl.PreflightQEMU()
}

// loadVMDef loads a vm-def YAML by name from the vm-defs/ directory rooted at
// repoRoot.  It returns (spec, nil) on success, (nil, nil) when the file does
// not exist (caller should fall back to defaults), or (nil, err) on a parse
// error.
func loadVMDef(repoRoot, name string) (*vmctl.VMSpec, error) {
	path := filepath.Join(repoRoot, "vm-defs", name+".yaml")
	_, spec, err := vmctl.LoadSpec(path)
	if err != nil {
		if errors.Is(err, os.ErrNotExist) {
			return nil, nil // file absent — caller falls back
		}
		return nil, err
	}
	return spec, nil
}

// resolveJarOutputDir returns the absolute path for the JAR output directory.
func resolveJarOutputDir(repoRoot, outputDirFlag string) string {
	if outputDirFlag == "" {
		return filepath.Join(repoRoot, "build", "signal-server-jar")
	}
	if filepath.IsAbs(outputDirFlag) {
		return outputDirFlag
	}
	return filepath.Join(repoRoot, outputDirFlag)
}

// findNixBuild locates the nix-build binary on PATH or at the default Nix
// profile location. Returns an error if not found.
func findNixBuild() (string, error) {
	nixBuild, err := exec.LookPath("nix-build")
	if err == nil {
		return nixBuild, nil
	}
	nixBuild = "/nix/var/nix/profiles/default/bin/nix-build"
	if _, err := os.Stat(nixBuild); err != nil {
		return "", fmt.Errorf("nix-build not found on PATH")
	}
	return nixBuild, nil
}

// parseSandboxBuildDir extracts UMBRAVOX_NIX_SANDBOX_BUILD_DIR from the
// nix-vm-build-config.sh output, returning fallback if not found.
func parseSandboxBuildDir(cfgOutput, fallback string) string {
	for _, line := range strings.Split(cfgOutput, "\n") {
		line = strings.TrimSpace(line)
		if strings.HasPrefix(line, "export ") {
			line = strings.TrimPrefix(line, "export ")
		}
		if strings.HasPrefix(line, "UMBRAVOX_NIX_SANDBOX_BUILD_DIR=") {
			val := strings.TrimPrefix(line, "UMBRAVOX_NIX_SANDBOX_BUILD_DIR=")
			val = strings.Trim(val, "\"'")
			if val != "" {
				return val
			}
		}
	}
	return fallback
}

// ensureBuildImage builds the signal-server build VM image via nix-build if it
// does not already exist at buildImagePath.
func ensureBuildImage(repoRoot, buildImagePath, tmpDir string) error {
	if fi, err := os.Stat(buildImagePath); err == nil && fi.IsDir() {
		return nil
	}

	logMsg(yellow, "Build VM image not found, building now...")
	os.RemoveAll(buildImagePath)

	cfgScript := filepath.Join(repoRoot, "scripts", "nix-vm-build-config.sh")
	if info, err := os.Stat(cfgScript); err == nil && info.Mode()&0o111 == 0 {
		os.Chmod(cfgScript, 0o755)
	}

	nixBuild, err := findNixBuild()
	if err != nil {
		logMsg(yellow, "Install Nix or add /nix/var/nix/profiles/default/bin to PATH.")
		return err
	}

	cfgCmd := exec.Command(cfgScript, "shell")
	cfgOut, err := cfgCmd.Output()
	if err != nil {
		return fmt.Errorf("failed to run nix-vm-build-config.sh: %w", err)
	}
	sandboxBuildDir := parseSandboxBuildDir(string(cfgOut), tmpDir+"/sandbox")

	os.MkdirAll(tmpDir, 0o755)

	logMsg(blue, fmt.Sprintf("Using TMPDIR=%s", tmpDir))
	logMsg(blue, "Building via nix (this may take several minutes)...")

	nixCmd := exec.Command(nixBuild,
		filepath.Join(repoRoot, "nix", "vm-signal-server.nix"),
		"-A", "buildVm",
		"--option", "build-dir", tmpDir,
		"--option", "sandbox-build-dir", sandboxBuildDir,
		"-o", buildImagePath)
	nixCmd.Stdout = os.Stdout
	nixCmd.Stderr = os.Stderr
	nixCmd.Env = append(os.Environ(), "TMPDIR="+tmpDir)
	if err := nixCmd.Run(); err != nil {
		return fmt.Errorf("nix-build failed: %w", err)
	}
	return nil
}

// checkJarResult reports success or failure based on whether the JAR file was
// produced, returning 0 on success.
func checkJarResult(jarOutputDir string, qemuErr error) int {
	jarPath := filepath.Join(jarOutputDir, "signal-server.jar")
	if _, err := os.Stat(jarPath); err == nil {
		fmt.Fprintln(os.Stderr)
		logMsg(green, "Signal-Server JAR built successfully!")
		logMsg(green, fmt.Sprintf("Location: %s", jarPath))
		fmt.Fprintln(os.Stderr)
		logMsg(blue, "Now rebuild the runtime VM image:")
		logMsg(blue, "  ./uv vm signal build-jar")
		return 0
	}

	fmt.Fprintln(os.Stderr)
	logMsg(red, "Build failed -- no JAR produced.")
	logMsg(red, "Check the VM console output above for errors.")
	return 1
}

// checkHealthURL performs a single HTTP GET against healthURL using client,
// returning nil on HTTP 200, or the error/status encountered.
// Extracted for testability (allows injecting httptest server and custom client).
func checkHealthURL(client *http.Client, healthURL string) error {
	resp, err := client.Get(healthURL)
	if err != nil {
		return err
	}
	resp.Body.Close()
	if resp.StatusCode == http.StatusOK {
		return nil
	}
	return fmt.Errorf("unexpected status %d from %s", resp.StatusCode, healthURL)
}

// runCheckHealth performs a host-side HTTP health check against the Signal-Server
// admin endpoint, retrying until success or max retries exhausted.
func runCheckHealth(host string, port int, maxRetries int) error {
	client := &http.Client{Timeout: 5 * time.Second}
	healthURL := fmt.Sprintf("http://%s:%d/healthcheck", host, port)

	logMsg(blue, fmt.Sprintf("Checking Signal-Server health at %s:%d...", host, port))

	for i := 0; i < maxRetries; i++ {
		if err := checkHealthURL(client, healthURL); err == nil {
			logMsg(green, "Health check passed")
			return nil
		}
		time.Sleep(2 * time.Second)
	}
	return fmt.Errorf("health check failed after %d retries (%s:%d)", maxRetries, host, port)
}

// runExtractHash parses a build log for the Nix FOD hash mismatch error,
// extracts the correct hash, and patches nix/signal-server-build.nix.
//
// This implements the same logic as the archived Makefile target
// vm-signal-server-hash (M19.4.5).
func runExtractHash(logFileFlag, nixFileFlag string, dryRun bool) int {
	repoRoot, err := repo.Root()
	if err != nil {
		logMsg(red, fmt.Sprintf("Cannot find repo root: %v", err))
		return 1
	}

	logFile := repoPath(repoRoot, logFileFlag, filepath.Join("build", "signal-server-build.log"))
	nixFile := repoPath(repoRoot, nixFileFlag, filepath.Join("nix", "signal-server-build.nix"))

	gotHash, ok := fodHash(logFile)
	if !ok {
		return 1
	}
	logMsg(green, fmt.Sprintf("Extracted FOD hash: %s", gotHash))

	if dryRun {
		logMsg(blue, "Dry run: not patching file.")
		fmt.Println(gotHash)
		return 0
	}

	if !patchOutputHash(nixFile, gotHash) {
		return 1
	}
	logMsg(green, fmt.Sprintf("Updated %s with FOD hash", nixFile))
	logMsg(blue, "Next step: ./uv vm signal build-jar  (should succeed now)")
	return 0
}

// repoPath is the path the flag names, relative ones under repoRoot, or def.
func repoPath(repoRoot, flagValue, def string) string {
	switch {
	case flagValue == "":
		return filepath.Join(repoRoot, def)
	case !filepath.IsAbs(flagValue):
		return filepath.Join(repoRoot, flagValue)
	}
	return flagValue
}

// fodHash reads the hash Nix reported from the build log.
func fodHash(logFile string) (string, bool) {
	data, err := os.ReadFile(logFile)
	if err != nil {
		logMsg(red, fmt.Sprintf("Build log not found: %s", logFile))
		logMsg(yellow, "Run the build first and capture output:")
		logMsg(yellow, "  ./uv vm signal build-jar 2>&1 | tee build/signal-server-build.log")
		return "", false
	}

	// Extract the "got: sha256-..." hash from the Nix error output.
	// Nix prints lines like:
	//   got:    sha256-XXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXX=
	re := regexp.MustCompile(`got:\s+(sha256-[A-Za-z0-9+/]+=*)`)
	matches := re.FindAllStringSubmatch(string(data), -1)
	if len(matches) == 0 {
		logMsg(red, fmt.Sprintf("No 'got: sha256-...' hash found in %s", logFile))
		logMsg(yellow, "The build may not have reached the hash mismatch stage.")
		logMsg(yellow, "Look for 'hash mismatch in fixed-output derivation' in the log.")
		return "", false
	}

	// Use the last match (in case there are multiple FOD steps)
	return matches[len(matches)-1][1], true
}

// patchOutputHash replaces the outputHash value in the nix file.
func patchOutputHash(nixFile, gotHash string) bool {
	nixData, err := os.ReadFile(nixFile)
	if err != nil {
		logMsg(red, fmt.Sprintf("Cannot read nix file: %s", nixFile))
		return false
	}

	hashRe := regexp.MustCompile(`outputHash = "sha256-[A-Za-z0-9+/=]*";`)
	if !hashRe.Match(nixData) {
		logMsg(red, "Cannot find outputHash line in nix file")
		return false
	}

	replacement := fmt.Sprintf(`outputHash = "%s";`, gotHash)
	newData := hashRe.ReplaceAll(nixData, []byte(replacement))

	if err := os.WriteFile(nixFile, newData, 0o644); err != nil {
		logMsg(red, fmt.Sprintf("Failed to write nix file: %v", err))
		return false
	}
	return true
}

// runBuildJar is the vmctl-based replacement for runBuildJarLegacy.
// It constructs a VMSpec and delegates all QEMU argument assembly to
// QEMUHypervisor.Boot, eliminating the hand-rolled arg slice in runBuildJarLegacy.
func runBuildJar(outputDirFlag string) int {
	repoRoot, tmpDir, ok := prepareSignalCache()
	if !ok {
		return 1
	}
	buildImagePath := filepath.Join(repoRoot, "build", "vm-signal-server", "build-image")
	jarOutputDir := resolveJarOutputDir(repoRoot, outputDirFlag)

	if err := ensureBuildImage(repoRoot, buildImagePath, tmpDir); err != nil {
		logMsg(red, err.Error())
		return 1
	}

	overlay, ok := signalOverlay(buildImagePath, tmpDir)
	if !ok {
		return 1
	}
	defer overlay.Remove()

	if err := os.MkdirAll(jarOutputDir, 0o755); err != nil {
		logMsg(red, fmt.Sprintf("Failed to create JAR output dir: %v", err))
		return 1
	}

	logMsg(blue, "Stage 1 (v2): Building Signal-Server JAR in VM...")
	logMsg(blue, "Network: enabled (Maven needs to fetch deps)")
	logMsg(blue, fmt.Sprintf("Output: %s/signal-server.jar", jarOutputDir))
	fmt.Fprintln(os.Stderr)

	spec, ok := jarBuildSpec(repoRoot, overlay.Path, jarOutputDir)
	if !ok {
		return 1
	}

	ctx := context.Background()
	if spec.Timeout > 0 {
		var cancel context.CancelFunc
		ctx, cancel = context.WithTimeout(ctx, spec.Timeout)
		defer cancel()
	}

	hv := vmctl.QEMUHypervisor{}
	result, hvErr := hv.Boot(ctx, spec, tmpDir)
	if hvErr != nil {
		logMsg(red, fmt.Sprintf("VM boot failed: %v", hvErr))
		return 1
	}
	_ = result
	return checkJarResult(jarOutputDir, hvErr)
}

// prepareSignalCache checks the host and makes the Signal-Server temp dir.
func prepareSignalCache() (repoRoot, tmpDir string, ok bool) {
	if err := preflightCheck(); err != nil {
		return "", "", false
	}

	repoRoot, err := repo.Root()
	if err != nil {
		logMsg(red, fmt.Sprintf("Cannot find repo root: %v", err))
		return "", "", false
	}
	tmpDir = filepath.Join(repoRoot, "build", "vm-signal-server", "tmp")
	if err := os.MkdirAll(tmpDir, 0o755); err != nil {
		logMsg(red, fmt.Sprintf("Failed to create tmp dir: %v", err))
		return "", "", false
	}
	return repoRoot, tmpDir, true
}

// signalOverlay makes a throw-away overlay over the image in imagePath.
func signalOverlay(imagePath, tmpDir string) (*vmctl.Overlay, bool) {
	diskImg, err := filepath.EvalSymlinks(filepath.Join(imagePath, "nixos.img"))
	if err != nil {
		logMsg(red, fmt.Sprintf("Cannot resolve nixos.img: %v", err))
		return nil, false
	}

	dm := vmctl.DiskManager{}
	overlay, err := dm.CreateOverlay(diskImg, tmpDir)
	if err != nil {
		logMsg(red, fmt.Sprintf("Failed to create overlay: %v", err))
		return nil, false
	}
	return overlay, true
}

// jarBuildSpec loads vm-defs/signal-build.yaml and falls back to hardcoded
// defaults.
func jarBuildSpec(repoRoot, overlayPath, jarOutputDir string) (*vmctl.VMSpec, bool) {
	resources := vmctl.Resources{Fraction: 50}
	timeout := 30 * time.Minute
	noReboot := true
	if def, defErr := loadVMDef(repoRoot, "signal-build"); defErr != nil {
		logMsg(red, fmt.Sprintf("failed to load vm-def: %v", defErr))
		return nil, false
	} else if def != nil {
		resources = def.Resources
		if def.Timeout > 0 {
			timeout = def.Timeout
		}
		noReboot = def.NoReboot
	}

	return &vmctl.VMSpec{
		BaseImage: vmctl.ImageRef{
			Path:   overlayPath,
			Format: vmctl.DiskFormatQCOW2,
		},
		Shares: []vmctl.ShareSpec{
			{
				HostPath: jarOutputDir,
				MountTag: "output",
				ID:       "output",
			},
		},
		Network:   vmctl.NetworkSpec{Mode: vmctl.NetworkUserMode},
		Resources: resources,
		Timeout:   timeout,
		NoReboot:  noReboot,
	}, true
}

// runRuntime is the vmctl-based replacement for runRuntimeLegacy.
// It constructs a VMSpec and delegates all QEMU argument assembly to
// QEMUHypervisor.Boot, eliminating the hand-rolled arg slice in runRuntimeLegacy.
func runRuntime(mode string) int {
	repoRoot, tmpDir, ok := prepareSignalCache()
	if !ok {
		return 1
	}
	vmImagePath := filepath.Join(repoRoot, "build", "vm-signal-server", "image")

	if fi, err := os.Stat(vmImagePath); err != nil || !fi.IsDir() {
		logMsg(red, fmt.Sprintf("Runtime VM image not found at %s", vmImagePath))
		logMsg(yellow, "Run './uv vm signal build-jar' first.")
		return 1
	}

	overlay, ok := signalOverlay(vmImagePath, tmpDir)
	if !ok {
		return 1
	}
	defer overlay.Remove()

	logMsg(blue, "Stage 2 (v2): Booting Signal-Server runtime VM...")
	logMsg(blue, "Network: deny-all (runtime isolation)")
	logMsg(blue, fmt.Sprintf("Mode: %s", mode))
	fmt.Fprintln(os.Stderr)

	spec, ok := runtimeSpec(repoRoot, overlay.Path, mode)
	if !ok {
		return 1
	}

	ctx := context.Background()
	hv := vmctl.QEMUHypervisor{}
	result, hvErr := hv.Boot(ctx, spec, tmpDir)
	if hvErr != nil {
		logMsg(red, fmt.Sprintf("VM boot failed: %v", hvErr))
		return 1
	}
	return result.ExitCode
}

// runtimeSpec loads vm-defs/signal-runtime.yaml and falls back to hardcoded
// defaults.
func runtimeSpec(repoRoot, overlayPath, mode string) (*vmctl.VMSpec, bool) {
	resources := vmctl.Resources{Fraction: 25}
	noReboot := mode != "interactive"
	if def, defErr := loadVMDef(repoRoot, "signal-runtime"); defErr != nil {
		logMsg(red, fmt.Sprintf("failed to load vm-def: %v", defErr))
		return nil, false
	} else if def != nil {
		resources = def.Resources
		// For runtime, mode still overrides: interactive keeps reboot enabled.
		if mode != "interactive" {
			noReboot = def.NoReboot
		}
	}

	return &vmctl.VMSpec{
		BaseImage: vmctl.ImageRef{
			Path:   overlayPath,
			Format: vmctl.DiskFormatQCOW2,
		},
		Network:   vmctl.NetworkSpec{Mode: vmctl.NetworkNone},
		Resources: resources,
		NoReboot:  noReboot,
	}, true
}
