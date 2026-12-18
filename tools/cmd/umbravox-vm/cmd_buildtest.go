// SPDX-License-Identifier: Apache-2.0
package main

import (
	"bufio"
	"fmt"
	"os"
	"os/exec"
	"path/filepath"
	"sort"
	"strings"
	"time"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/log"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/qemu"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/repo"
)

// testSuites maps suite names to cabal test-options arguments.
var testSuites = map[string]string{
	// The whole required group in one process (the pre-shard gate; the lane
	// in which finding D5 showed): ./uv test required.
	"required":     "required",
	"core":         "core",
	"core-crypto":  "core-crypto",
	"core-network": "core-network",
	"core-chat":    "core-chat",
	"core-tui":     "core-tui",
	"core-tools":   "core-tools",
	"secure-mvp":   "secure-mvp",
	"tcp":          "tcp",
	"fault":        "fault",
	"recovery":     "recovery",
	"tui-sim":      "tui-sim",
	"integrity":    "integrity",
	"mdns":         "mdns",

	"differential":                   "differential",
	"differential-kyber":             "differential-kyber",
	"regression":                     "regression",
	"regression-m7":                  "regression-m7",
	"regression-m8":                  "regression-m8",
	"regression-net":                 "regression-net",
	"soak":                           "soak",
	"audit":                          "audit",
	"differential-oracle":            "differential-oracle",
	"differential-hacl-vs-cryptogen": "differential-hacl-vs-cryptogen",
	"differential-fiat-vs-cryptogen": "differential-fiat-vs-cryptogen",
	"adversarial":                    "adversarial",
	"wycheproof":                     "wycheproof",
	"vectors-mlkem-kat":              "vectors-mlkem-kat",
}

// runBuild handles: uv build [--docs] [--direct]
// Codegen always runs before build to ensure generated files match specs.
// Legacy --direct is rejected during recovery.
func runBuild(args []string) int {
	docs := false
	direct := false
	for _, a := range args {
		switch a {
		case "--docs":
			docs = true
		case "--direct":
			direct = true
		case "--direct-bypass-interactive":
			direct = true
		default:
			log.Fail(tag, "Unknown build option: "+a)
			return 2
		}
	}

	if direct {
		log.Fail(tag, "Direct host build/test disabled; use the VM path.")
		return 2
	}

	var cmd string
	var dr *distRun
	if docs {
		cmd = "cabal haddock --haddock-html 2>&1"
	} else {
		// MVP-BUILD-01: every product build also builds, packages and smoke
		// tests every required target of packaging/targets.json into dist/.
		var err error
		if dr, err = newDistRun(); err != nil {
			log.Fail(tag, "dist: "+err.Error())
			return 1
		}
		// Always run codegen before build to ensure generated C/Haskell/FFI
		// files are in sync with .spec sources. This provides assurance that
		// the generated code matches the specifications.
		cmd = `set -euo pipefail
cabal run codegen
` + cabalBuildStep + `
mkdir -p /output/runtime/bin /output/runtime/lib
BIN=$(cabal list-bin exe:umbravox)
test -f "$BIN"
cp "$BIN" /output/runtime/bin/umbravox
chmod +x /output/runtime/bin/umbravox
INTERP=$(patchelf --print-interpreter "$BIN")
test -f "$INTERP"
cp "$INTERP" /output/runtime/lib/
test -f /output/runtime/lib/ld-linux-x86-64.so.2
ldd "$BIN" > /output/runtime/ldd.txt
if grep -q 'not found' /output/runtime/ldd.txt; then exit 1; fi
awk '/=>/ {print $3}' /output/runtime/ldd.txt | while read -r lib; do
  test -f "$lib"
  cp "$lib" /output/runtime/lib/
done
strip /output/runtime/bin/umbravox
patchelf --set-interpreter /app/lib/ld-linux-x86-64.so.2 /output/runtime/bin/umbravox
patchelf --set-rpath /app/lib /output/runtime/bin/umbravox`
		steps, err := dr.guestSteps()
		if err != nil {
			log.Fail(tag, "dist: "+err.Error())
			return 1
		}
		cmd += "\n" + steps
	}
	var runtimeDst string
	if !docs {
		root, err := repo.Root()
		if err != nil {
			log.Fail(tag, err.Error())
			return 1
		}
		runtimeDst = filepath.Join(root, "build", "runtime")
		if err := os.RemoveAll(runtimeDst); err != nil {
			log.Fail(tag, err.Error())
			return 1
		}
	}
	code := execInVM(cmd, qemu.ProfileDev, 120*time.Minute)
	if code == 0 && !docs {
		runtimeSrc := filepath.Join(filepath.Dir(runtimeDst), "vm-output", "runtime")
		if err := publishRuntime(runtimeSrc, runtimeDst); err != nil {
			log.Fail(tag, err.Error())
			return 1
		}
		log.Info(tag, "Runtime bundle saved to build/runtime/ (research only)")
		if err := dr.finish(); err != nil {
			log.Fail(tag, "dist: "+err.Error()+" (no current dist/; build FAILED)")
			return 1
		}
	}
	if code != 0 && !docs {
		log.Fail(tag, "dist: not written (the build failed; no current dist/)")
	}
	return code
}

// cabalBuildStep builds everything in the guest, keeps the full output in
// /output/cabal-build.log (build/vm-output/cabal-build.log on the host) and
// prints its last 40 lines.  On a failure it also prints every compiler error
// block of the full log: with a parallel build the error can come long before
// the last 40 lines, which then show only "Failed to build".  The build's own
// exit status is the step's status (it needs set -e; no pipe decides it).
// A GHC warning in any module the build compiled fails the step too (zero-
// warning rule, M40.71b): an incremental build shows only the modules it
// recompiled, which is exactly where a new warning appears.
const cabalBuildStep = `cabal_rc=0
cabal build all --enable-tests > /output/cabal-build.log 2>&1 || cabal_rc=$?
tail -n 40 /output/cabal-build.log
if [ "$cabal_rc" -ne 0 ]; then
  echo "=== cabal build failed (exit $cabal_rc); error blocks of /output/cabal-build.log follow ==="
  awk '/(^|[^A-Za-z])error[:]|[Ee]rror: \[|^cabal: / { n = 30 } n > 0 { print FNR ": " $0; n-- }' /output/cabal-build.log
  exit "$cabal_rc"
fi
cabal_warn=$(grep -c 'warning: \[' /output/cabal-build.log || true)
if [ "$cabal_warn" -ne 0 ]; then
  echo "=== $cabal_warn compiler warning(s) in the modules this build compiled (zero-warning rule, M40.71b) ==="
  awk '/warning: \[/ { n = 12 } n > 0 { print FNR ": " $0; n-- }' /output/cabal-build.log
  exit 1
fi`

// runTest handles: uv test [SUITE] [--list] [--direct]
// Legacy --direct is rejected during recovery.
func runTest(args []string) int {
	if len(args) > 0 && (args[0] == "--list" || args[0] == "-l") {
		fmt.Println("Available test suites:")
		for _, name := range sortedSuites() {
			fmt.Printf("  %s\n", name)
		}
		fmt.Println("  secure-mvp-strict  (secure-mvp on the strict mvp-profile build, own build dir)")
		fmt.Println("  all        (registered development suites; not exhaustive)")
		fmt.Println("  deferred   (BLOCKED: empty suite)")
		fmt.Println("  ephemeral  (BLOCKED: clean isolated test not implemented)")
		fmt.Println("  e2e              (BLOCKED: installed-peer integration not implemented)")
		fmt.Println("  e2e --bootstrap  (BLOCKED)")
		fmt.Println("\nUsage: ./uv test [SUITE]")
		fmt.Println("No suite argument runs the required group as shards (test/shards.txt),")
		fmt.Println("each its own process with its own deadline; 'required' runs it in one process.")
		return 0
	}

	// Check for --direct anywhere in args; collect remaining args without it.
	direct := false
	var filtered []string
	for _, a := range args {
		switch a {
		case "--direct":
			direct = true
		case "--direct-bypass-interactive":
			direct = true
		default:
			filtered = append(filtered, a)
		}
	}
	args = filtered

	if direct {
		log.Fail(tag, "Direct host build/test disabled; use the VM path.")
		return 2
	}

	if len(args) == 0 {
		// Default: the required group as shards, each its own process with
		// its own deadline (test/shards.txt, owner decision 2026-12-16).
		return runTestShards()
	}

	suite := args[0]

	if suite != "e2e" && len(args) != 1 {
		log.Fail(tag, "Unexpected test arguments")
		return 2
	}
	if suite == "deferred" {
		log.Fail(tag, "BLOCKED: deferred suite is empty")
		return 1
	}
	if suite == "ephemeral" {
		return runTestEphemeral()
	}

	if suite == "e2e" {
		return runE2E(args[1:])
	}

	if suite == "all" {
		return runTestAll()
	}

	if suite == "secure-mvp-strict" {
		return execInVM(strictProfileTestCmd, qemu.ProfileDev, 120*time.Minute)
	}

	opts, ok := testSuites[suite]
	if !ok {
		fmt.Fprintf(os.Stderr, "Unknown test suite: %s\nRun './uv test --list' for available suites.\n", suite)
		return 2
	}

	timeout := 45 * time.Minute
	switch suite {
	case "soak":
		timeout = 120 * time.Minute
	case "required":
		// The whole group in one process: 157 suites, more than 45 min
		// (2026-12-15: suite 106 reached at 45 min with no stall).
		timeout = 180 * time.Minute
	}

	cmd := fmt.Sprintf("cabal build all --enable-tests && cabal test umbravox-test --test-options='%s' 2>&1", opts)
	return execInVM(cmd, qemu.ProfileDev, timeout)
}

// strictProfileBuildDir keeps the mvp-profile build apart from the
// development build: switching the flag in one build directory would rebuild
// everything twice per alternation.
const strictProfileBuildDir = "dist-newstyle/mvp-profile"

// strictProfileTestCmd compiles the package with the strict MVP profile
// (cabal flag mvp-profile, -DMVP_PROFILE) and runs the secure-mvp suite group
// against it, so the profile-aware tests assert the strict branch (MVP-03,
// AT-10, owner scope reduction S1/S2). Without this lane no ./uv command ever
// compiled the strict profile.
const strictProfileTestCmd = "set -euo pipefail\n" +
	"cabal build all --enable-tests --builddir=" + strictProfileBuildDir +
	" --constraint='UmbraVox +mvp-profile'\n" +
	"cabal test umbravox-test --builddir=" + strictProfileBuildDir +
	" --constraint='UmbraVox +mvp-profile' --test-options='secure-mvp' 2>&1"

// runTestEphemeral builds a fresh VM image in a temp dir, runs tests, and discards.
func runTestEphemeral() int {
	log.Fail(tag, "BLOCKED: true isolated clean-cache testing not implemented")
	return 1
}

func sortedSuites() []string {
	names := make([]string, 0, len(testSuites))
	for name := range testSuites {
		names = append(names, name)
	}
	sort.Strings(names)
	return names
}

// runTestAll runs every named test suite sequentially in a single VM session.
// This ensures complete coverage of all test paths.
func runTestAll() int {
	log.Info(tag, "Running registered development suites (not complete release coverage)...")

	// Build once, then run each suite
	var parts []string
	parts = append(parts, "cabal build all --enable-tests")
	for _, name := range sortedSuites() {
		opts := testSuites[name]
		parts = append(parts, fmt.Sprintf(
			"echo '=== Suite: %s ===' && cabal test umbravox-test --test-options='%s' 2>&1",
			name, opts))
	}

	cmd := ""
	for i, p := range parts {
		if i == 0 {
			cmd = p
		} else {
			cmd += " && " + p
		}
	}

	// Soak suite alone is 2h; all suites together need generous timeout
	return execInVM(cmd, qemu.ProfileDev, 180*time.Minute)
}

// runVerify handles: uv verify [vectors [ARGS...]]
func runVerify(args []string) int {
	if len(args) > 0 && args[0] == "vectors" {
		return runFstarEval(args[1:])
	}
	cmd := "cabal build all --enable-tests && cabal run fstar-verify 2>&1"
	return execInVM(cmd, qemu.ProfileDev, 120*time.Minute)
}

// runFstarEval builds and runs the fstar-eval binary (M18.2.3 vector evaluation).
// Invoked via: uv verify vectors [--generate-all | <primitive> <args...>]
func runFstarEval(args []string) int {
	repoRoot, err := repo.Root()
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}

	evalBin := filepath.Join(repoRoot, "build", "tools", "fstar-eval")
	if _, err := os.Stat(evalBin); os.IsNotExist(err) {
		log.Info(tag, "Building fstar-eval tool...")
		buildCmd := exec.Command("go", "build", "-trimpath", "-ldflags=-s -w", "-o", evalBin, "./cmd/fstar-eval/")
		buildCmd.Dir = filepath.Join(repoRoot, "tools")
		buildCmd.Env = append(os.Environ(),
			"GOMODCACHE="+filepath.Join(repoRoot, "build", "go", "mod"),
			"GOCACHE="+filepath.Join(repoRoot, "build", "go", "cache"))
		if out, err := buildCmd.CombinedOutput(); err != nil {
			log.Fail(tag, fmt.Sprintf("Failed to build fstar-eval: %v\n%s", err, out))
			return 1
		}
	}

	if len(args) == 0 {
		args = []string{"--generate-all"}
	}

	cmd := exec.Command(evalBin, args...)
	cmd.Dir = repoRoot
	cmd.Stdout = os.Stdout
	cmd.Stderr = os.Stderr
	if err := cmd.Run(); err != nil {
		if exitErr, ok := err.(*exec.ExitError); ok {
			return exitErr.ExitCode()
		}
		log.Fail(tag, fmt.Sprintf("fstar-eval: %v", err))
		return 1
	}
	return 0
}

// runAll handles: uv (no args) — build + test + check
func runAll() int {
	// Build + test in VM
	cmd := "set -euo pipefail\n" + cabalBuildStep + "\ncabal test umbravox-test --test-options='required' 2>&1"
	if code := execInVM(cmd, qemu.ProfileDev, 60*time.Minute); code != 0 {
		return code
	}
	// Host-side checks
	return runCheck(nil)
}

// confirmDirect warns the user about --direct mode and asks for confirmation.
// Returns true if the user confirms (or bypass is set). Always shows warning.
func confirmDirect(action string, bypass bool) bool {
	fmt.Fprintln(os.Stderr)
	log.Warn(tag, "WARNING: --direct bypasses VM isolation.")
	fmt.Fprintf(os.Stderr, "  This will %s directly on the host via nix-shell.\n", action)
	fmt.Fprintf(os.Stderr, "  The primary development path uses VMs (./uv %s without --direct).\n", action)
	fmt.Fprintf(os.Stderr, "  --direct is intended for CI runners without KVM access.\n")
	fmt.Fprintln(os.Stderr)

	if bypass {
		log.Info(tag, "Proceeding (--direct-bypass-interactive)")
		return true
	}

	fmt.Fprintf(os.Stderr, "  Continue with host-direct %s? [y/N] ", action)
	reader := bufio.NewReader(os.Stdin)
	line, _ := reader.ReadString('\n')
	answer := strings.TrimSpace(strings.ToLower(line))
	if answer == "y" || answer == "yes" {
		return true
	}
	log.Info(tag, "Cancelled. Use VM-based ./uv "+action+" instead.")
	return false
}
