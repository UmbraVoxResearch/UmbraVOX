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

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/buildgate"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/dist"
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
	docs, code := parseBuildArgs(args)
	if code != 0 {
		return code
	}

	cmd := "cabal haddock --haddock-html 2>&1"
	var dr *distRun
	var runtimeDst string
	if !docs {
		var err error
		cmd, dr, err = productBuildCmd()
		if err != nil {
			log.Fail(tag, "dist: "+err.Error())
			return 1
		}
		if runtimeDst, err = clearRuntimeBundle(); err != nil {
			log.Fail(tag, err.Error())
			return 1
		}
	}
	code = execInVM(cmd, qemu.ProfileDev, 120*time.Minute)
	if docs {
		return code
	}
	return finishProductBuild(code, dr, runtimeDst)
}

// parseBuildArgs returns whether --docs was given and a non-zero exit status
// for a refused command line.
func parseBuildArgs(args []string) (docs bool, code int) {
	direct := false
	for _, a := range args {
		switch a {
		case "--docs":
			docs = true
		case "--direct", "--direct-bypass-interactive":
			direct = true
		default:
			log.Fail(tag, "Unknown build option: "+a)
			return docs, 2
		}
	}

	if direct {
		log.Fail(tag, "Direct host build/test disabled; use the VM path.")
		return docs, 2
	}
	return docs, 0
}

// productBuildCmd is the guest command of a product build and its dist job.
func productBuildCmd() (string, *distRun, error) {
	// MVP-BUILD-01: every product build also builds, packages and smoke
	// tests every required target of packaging/targets.json into dist/.
	dr, err := newDistRun()
	if err != nil {
		return "", nil, err
	}
	// Always run codegen before build to ensure generated C/Haskell/FFI
	// files are in sync with .spec sources. This provides assurance that
	// the generated code matches the specifications.
	cmd := "set -euo pipefail\n" + codegenStepCmd() + "\n" + cabalBuildStep + runtimeBundleSteps
	steps, err := dr.guestSteps()
	if err != nil {
		return "", nil, err
	}
	return cmd + "\n" + steps, dr, nil
}

// runtimeBundleSteps copies the built executable and its libraries to
// /output/runtime.
const runtimeBundleSteps = `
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

// clearRuntimeBundle removes build/runtime/ and returns its path.
func clearRuntimeBundle() (string, error) {
	root, err := repo.Root()
	if err != nil {
		return "", err
	}
	dst := filepath.Join(root, "build", "runtime")
	return dst, os.RemoveAll(dst)
}

// finishProductBuild publishes the runtime bundle and finalises dist/ after
// the guest command ended with code.
func finishProductBuild(code int, dr *distRun, runtimeDst string) int {
	if code != 0 {
		log.Fail(tag, "dist: not written (the build failed; no current dist/)")
		return code
	}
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
	return code
}

// cabalBuildStep builds everything in the guest through the gated step
// (tools/pkg/buildgate/step.sh): the full output is kept in
// /output/cabal-build.log (build/vm-output/cabal-build.log on the host), its
// last 40 lines are printed, a failed build keeps cabal's exit status and
// prints its error blocks, and a GHC warning in any module the build compiled
// fails the step with 1 (zero-warning rule, M40.71b).  Every ./uv command that
// compiles Haskell starts with this step or with a Component of it.
var cabalBuildStep = buildgate.All(buildgate.Log)

// codegenStepCmd is the start of ./uv build: the codegen executable is built
// through the gated step, then run.  `cabal run codegen` compiles whatever is
// out of date before it runs, and a compile outside the gated step would
// never reach the gate: the build that follows finds the module up to date
// and prints nothing.  Its log is /output/cabal-build-codegen.log.
func codegenStepCmd() string {
	return buildgate.Component(buildgate.CodegenLog, "codegen") + "\ncabal run codegen"
}

// runTest handles: uv test [SUITE] [--list] [--direct]
// Legacy --direct is rejected during recovery.
func runTest(args []string) int {
	if len(args) > 0 && (args[0] == "--list" || args[0] == "-l") {
		printSuiteList()
		return 0
	}

	// Check for --direct anywhere in args; collect remaining args without it.
	args, direct := withoutDirect(args)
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
	return runSuite(suite, args[1:])
}

// runSuite runs one suite by name; rest is what followed it.
func runSuite(suite string, rest []string) int {
	if run, ok := specialSuites(rest)[suite]; ok {
		return run()
	}

	opts, ok := testSuites[suite]
	if !ok {
		fmt.Fprintf(os.Stderr, "Unknown test suite: %s\nRun './uv test --list' for available suites.\n", suite)
		return 2
	}
	return execInVM(testSuiteCmd(opts), qemu.ProfileDev, suiteTimeout(suite))
}

// specialSuites are the names that are not one `cabal test` of testSuites;
// e2eArgs are what followed "e2e".
func specialSuites(e2eArgs []string) map[string]func() int {
	return map[string]func() int{
		"deferred":  runTestDeferred,
		"ephemeral": runTestEphemeral,
		"e2e":       func() int { return runE2E(e2eArgs) },
		"all":       runTestAll,
		"secure-mvp-strict": func() int {
			return execInVM(strictProfileTestCmd(), qemu.ProfileDev, 120*time.Minute)
		},
	}
}

func printSuiteList() {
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
}

// withoutDirect removes the refused --direct options and says whether any was
// there.
func withoutDirect(args []string) (rest []string, direct bool) {
	for _, a := range args {
		switch a {
		case "--direct", "--direct-bypass-interactive":
			direct = true
		default:
			rest = append(rest, a)
		}
	}
	return rest, direct
}

func runTestDeferred() int {
	log.Fail(tag, "BLOCKED: deferred suite is empty")
	return 1
}

// suiteTimeout is the VM deadline of a named suite.
func suiteTimeout(suite string) time.Duration {
	switch suite {
	case "soak":
		return 120 * time.Minute
	case "required":
		// The whole group in one process: 157 suites, more than 45 min
		// (2026-12-15: suite 106 reached at 45 min with no stall).
		return 180 * time.Minute
	}
	return 45 * time.Minute
}

// testSuiteCmd is `./uv test <suite>` in the guest: the gated build, then
// the suite.  A GHC warning in any module the build compiled fails the
// command before the suite runs (zero-warning rule, M40.71b); cabal test then
// compiles nothing, since the build just did.
func testSuiteCmd(opts string) string {
	return buildgate.All(buildgate.Log) +
		" && cabal test umbravox-test --test-options='" + opts + "' 2>&1"
}

// strictProfileTestCmd compiles the package with the strict MVP profile
// (cabal flag mvp-profile, -DMVP_PROFILE) and runs the secure-mvp suite group
// against it, so the profile-aware tests assert the strict branch (MVP-03,
// AT-10, owner scope reduction S1/S2). Without this lane no ./uv command ever
// compiled the strict profile.  The strict build goes through the gated step
// in its own build directory (dist-newstyle/mvp-profile, kept apart from the
// development build so the flag is not switched in one directory) with the
// strict build's log /output/cabal-build-strict.log: a GHC warning fails
// before the suite runs.
func strictProfileTestCmd() string {
	dir := dist.StrictProfileBuildDir
	return "set -euo pipefail\n" +
		buildgate.All(dist.StrictBuildLog, "--builddir="+dir, "--constraint=UmbraVox +mvp-profile") + "\n" +
		"cabal test umbravox-test --builddir=" + dir +
		" --constraint='UmbraVox +mvp-profile' --test-options='secure-mvp' 2>&1"
}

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
	// Soak suite alone is 2h; all suites together need generous timeout
	return execInVM(testAllCmd(), qemu.ProfileDev, 180*time.Minute)
}

// testAllCmd is `./uv test all` in the guest: the gated build once, then
// every named suite in order.
func testAllCmd() string {
	var parts []string
	parts = append(parts, buildgate.All(buildgate.Log))
	for _, name := range sortedSuites() {
		opts := testSuites[name]
		parts = append(parts, fmt.Sprintf(
			"echo '=== Suite: %s ===' && cabal test umbravox-test --test-options='%s' 2>&1",
			name, opts))
	}
	return strings.Join(parts, " && ")
}

// runVerify handles: uv verify [vectors [ARGS...]]
func runVerify(args []string) int {
	if len(args) > 0 && args[0] == "vectors" {
		return runFstarEval(args[1:])
	}
	return execInVM(verifyCmd(), qemu.ProfileDev, verifyTimeout)
}

// verifyTimeout is the VM deadline of a whole `./uv verify`.  It bounds the
// run, not a module: each module keeps its own bound in the runner
// (UmbraVox.Tools.FStarVerify, moduleTimeoutSecs).  A full run took more
// than the former 120 minutes (2026-12-23: 30 of 56 modules after 100).
const verifyTimeout = 10 * time.Hour

// fstarLogDir is where the runner copies each module's F* log
// (build/vm-output/fstar-logs on the host).
const fstarLogDir = "/output/fstar-logs"

// verifyCmd is `./uv verify` in the guest: the gated build, then the F*
// gate's runner.  A GHC warning in any module the build compiled fails the
// command before F* starts (zero-warning rule, M40.71b).
func verifyCmd() string {
	return buildgate.All(buildgate.Log) + " && cabal run fstar-verify -- --log-dir " + fstarLogDir + " 2>&1"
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
	if code := execInVM(allCmd(), qemu.ProfileDev, 60*time.Minute); code != 0 {
		return code
	}
	// Host-side checks; the sbom gate verifies the SBOM of this checkout, so
	// it is generated first.
	if code := runSBOM(nil); code != 0 {
		return code
	}
	return runCheck(nil)
}

// allCmd is `./uv` without arguments in the guest: the gated build, then the
// required group in one process.
func allCmd() string {
	return "set -euo pipefail\n" + cabalBuildStep + "\ncabal test umbravox-test --test-options='required' 2>&1"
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
