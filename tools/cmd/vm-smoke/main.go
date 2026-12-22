// Command vm-smoke runs the UmbraVOX isolated VM smoke pipeline.
//
// This is the Go replacement for scripts/vm-smoke-run.sh. The smoke
// pipeline runs INSIDE the NixOS QEMU guest and exercises build, test,
// verification, complexity checks, and release artifact generation.
//
// Usage:
//
//	vm-smoke run             Run the full smoke pipeline in-guest
//	vm-smoke status          Show last smoke run results
//
// Requires: runs inside a NixOS QEMU guest with dev tools pre-installed.
package main

import (
	"bufio"
	"context"
	"flag"
	"fmt"
	"os"
	"os/exec"
	"path/filepath"
	"strings"
	"time"
)

// ANSI color helpers.
const (
	red    = "\033[0;31m"
	green  = "\033[0;32m"
	blue   = "\033[0;34m"
	yellow = "\033[1;33m"
	nc     = "\033[0m"
)

const usageText = `vm-smoke — UmbraVOX isolated VM smoke pipeline

Usage:
  vm-smoke <subcommand> [flags]

Subcommands:
  run       Run the full smoke pipeline (build, test, verify, complexity,
            license, format-check, release-linux)
  status    Show results from the last smoke run

Flags for 'run':
  --work-dir <path>      Source directory (default: /work/umbravox)
  --output-dir <path>    Results output directory (default: /output)
  --skip <stages>        Comma-separated stages to skip
                         (build,test,verify,complexity,license,format,release)
  --only <stages>        Run only these stages (comma-separated)
  --verbose              Verbose output for each stage

Flags for 'status':
  --output-dir <path>    Results directory (default: /output)
  --json                 Output results as JSON

This tool runs INSIDE the NixOS QEMU guest. The source tree is expected
on /dev/vdb (ext2, read-only). All dev tools are pre-installed via the
NixOS VM image. No network access is needed or available.

Smoke pipeline stages:
  1. build       cabal build all --enable-tests
  2. test        cabal test umbravox-test (required gate)
  3. verify      F* verification
  4. complexity  Complexity metrics check
  5. license     License header check
  6. format      Source formatting check
  7. release     Release artifact generation (linux bundle)
`

func logMsg(color, msg string) {
	fmt.Fprintf(os.Stderr, "%s[vm-smoke]%s %s\n", color, nc, msg)
}

func main() {
	flag.Usage = func() { fmt.Fprint(os.Stderr, usageText) }
	flag.Parse()

	args := flag.Args()
	if len(args) == 0 {
		flag.Usage()
		os.Exit(2)
	}

	os.Exit(dispatch(args))
}

func dispatch(args []string) int {
	subcmd := args[0]
	switch subcmd {
	case "run":
		fs := flag.NewFlagSet("run", flag.ExitOnError)
		workDir := fs.String("work-dir", "/work/umbravox", "source directory")
		outputDir := fs.String("output-dir", "/output", "results output directory")
		skip := fs.String("skip", "", "comma-separated stages to skip")
		only := fs.String("only", "", "run only these stages (comma-separated)")
		verbose := fs.Bool("verbose", false, "verbose output for each stage")
		fs.Parse(args[1:])
		return runSmoke(*workDir, *outputDir, *skip, *only, *verbose)

	case "status":
		fs := flag.NewFlagSet("status", flag.ExitOnError)
		outputDir := fs.String("output-dir", "/output", "results directory")
		jsonOut := fs.Bool("json", false, "output results as JSON")
		fs.Parse(args[1:])
		return runStatus(*outputDir, *jsonOut)

	case "help", "-h", "--help":
		flag.Usage()
		return 0

	default:
		fmt.Fprintf(os.Stderr, "vm-smoke: unknown subcommand %q\n\n", subcmd)
		flag.Usage()
		return 2
	}
}

// allStages lists pipeline stages in order.
var allStages = []string{"build", "test", "verify", "complexity", "license", "format", "release"}

// shouldRun returns true if the stage should be executed given skip/only filters.
func shouldRun(stage, skip, only string) bool {
	if only != "" {
		for _, s := range strings.Split(only, ",") {
			if strings.TrimSpace(s) == stage {
				return true
			}
		}
		return false
	}
	if skip != "" {
		for _, s := range strings.Split(skip, ",") {
			if strings.TrimSpace(s) == stage {
				return false
			}
		}
	}
	return true
}

// isMountpoint returns true if the given path is a mount point.
func isMountpoint(path string) bool {
	err := exec.Command("mountpoint", "-q", path).Run()
	return err == nil
}

// stepTimeouts bounds each smoke step (audit M18); a step without an entry
// gets defaultStepTimeout.  A timeout is a failed step.
var stepTimeouts = map[string]time.Duration{
	"build":         180 * time.Minute,
	"test":          120 * time.Minute,
	"verify":        180 * time.Minute,
	"release-linux": 60 * time.Minute,
}

const defaultStepTimeout = 60 * time.Minute

// runStep executes a command under its step timeout, prints pass/fail, and
// returns true on success.
func runStep(label string, verbose bool, name string, args ...string) bool {
	fmt.Printf("\n-- %s --\n", label)
	limit, ok := stepTimeouts[label]
	if !ok {
		limit = defaultStepTimeout
	}
	ctx, cancel := context.WithTimeout(context.Background(), limit)
	defer cancel()
	cmd := exec.CommandContext(ctx, name, args...)
	cmd.Stdout = os.Stdout
	cmd.Stderr = os.Stderr

	err := cmd.Run()
	if ctx.Err() == context.DeadlineExceeded {
		fmt.Printf("  STEP FAIL: %s (timeout after %s)\n", label, limit)
		return false
	}
	if err == nil {
		fmt.Printf("  STEP PASS: %s\n", label)
		return true
	}
	fmt.Printf("  STEP FAIL: %s (%v)\n", label, err)
	return false
}

// findBin locates a built binary in dist-newstyle.
func findBin(workDir, name string) string {
	// Walk dist-newstyle looking for build/<name>/<name>
	distDir := filepath.Join(workDir, "dist-newstyle")
	var result string
	filepath.Walk(distDir, func(path string, info os.FileInfo, err error) error {
		if err != nil || result != "" {
			return nil
		}
		if info.IsDir() {
			return nil
		}
		if filepath.Base(path) == name {
			dir := filepath.Dir(path)
			if filepath.Base(dir) == name || filepath.Base(filepath.Dir(dir)) == "build" {
				result = path
			}
		}
		return nil
	})
	return result
}

// runLicenseCheck walks src/ and test/ looking for .hs files missing
// an SPDX-License-Identifier header in the first 5 lines.
func runLicenseCheck(workDir string) bool {
	fmt.Println("\n-- license --")
	missing := 0
	eachHaskellFile(workDir, func(f *os.File) {
		if !hasSPDXHeader(f) {
			missing++
		}
	})
	if missing > 0 {
		fmt.Printf("  %d files missing SPDX header\n", missing)
		fmt.Println("  STEP FAIL: license")
		return false
	}
	fmt.Println("  All files have SPDX headers")
	fmt.Println("  STEP PASS: license")
	return true
}

// eachHaskellFile opens every .hs file under src/ and test/; a file that
// cannot be listed or opened is passed over.
func eachHaskellFile(workDir string, visit func(*os.File)) {
	for _, dir := range []string{"src", "test"} {
		fullDir := filepath.Join(workDir, dir)
		filepath.Walk(fullDir, func(path string, info os.FileInfo, err error) error {
			if err != nil || info.IsDir() {
				return nil
			}
			if !strings.HasSuffix(path, ".hs") {
				return nil
			}
			f, ferr := os.Open(path)
			if ferr != nil {
				return nil
			}
			defer f.Close()
			visit(f)
			return nil
		})
	}
}

func hasSPDXHeader(f *os.File) bool {
	scanner := bufio.NewScanner(f)
	for i := 0; i < 5 && scanner.Scan(); i++ {
		if strings.Contains(scanner.Text(), "SPDX-License-Identifier") {
			return true
		}
	}
	return false
}

// runFormatCheck checks for tabs and trailing whitespace in .hs files
// under src/ and test/.
func runFormatCheck(workDir string) bool {
	fmt.Println("\n-- format-check --")
	var found whitespace
	eachHaskellFile(workDir, found.count)
	if found.tabs > 0 || found.trailing > 0 {
		fmt.Printf("  tabs=%d trailing-ws=%d\n", found.tabs, found.trailing)
		fmt.Println("  STEP FAIL: format-check")
		return false
	}
	fmt.Println("  Format OK")
	fmt.Println("  STEP PASS: format-check")
	return true
}

// whitespace counts the lines with tabs and with trailing white space.
type whitespace struct{ tabs, trailing int }

func (w *whitespace) count(f *os.File) {
	scanner := bufio.NewScanner(f)
	for scanner.Scan() {
		line := scanner.Text()
		if strings.Contains(line, "\t") {
			w.tabs++
		}
		if len(line) > 0 && (line[len(line)-1] == ' ' || line[len(line)-1] == '\t') {
			w.trailing++
		}
	}
}

// writeFstarCache writes .checked files to /dev/vdc if that block device
// exists. This is used by the two-stage image build to extract cache files.
func writeFstarCache(workDir string) {
	if _, err := os.Stat("/dev/vdc"); err != nil {
		return
	}
	fmt.Println("  writing F* cache to /dev/vdc...")
	os.MkdirAll("/mnt/cache-out", 0o755)
	exec.Command("mount", "/dev/vdc", "/mnt/cache-out").Run()
	if !isMountpoint("/mnt/cache-out") {
		return
	}

	cacheDir := filepath.Join(workDir, "test/evidence/formal-proofs/fstar/_cache")
	entries, _ := filepath.Glob(filepath.Join(cacheDir, "*.checked"))
	for _, e := range entries {
		exec.Command("cp", e, "/mnt/cache-out/").Run()
	}
	exec.Command("sync").Run()

	written, _ := filepath.Glob("/mnt/cache-out/*.checked")
	fmt.Printf("  wrote %d .checked files to /dev/vdc\n", len(written))
	exec.Command("umount", "/mnt/cache-out").Run()
}

// smokeFail prints the one verdict line the boot log is read for and is the
// exit status of a failed pipeline.
func smokeFail() int {
	fmt.Println("SMOKE_RESULT=FAIL")
	return 1
}

func runSmoke(workDir, outputDir, skip, only string, verbose bool) int {
	fmt.Println("========================================")
	fmt.Println("  UmbraVOX Isolated VM Smoke Pipeline")
	fmt.Println("========================================")
	fmt.Println()

	// Print system info
	hostname, _ := os.Hostname()
	uname, _ := exec.Command("uname", "-r").Output()
	fmt.Printf("kernel:    %s", string(uname))
	fmt.Printf("hostname:  %s\n", hostname)
	fmt.Printf("date:      %s\n", time.Now().UTC().Format("2006-01-02T15:04:05Z"))
	fmt.Println()

	if code := prepareWorkspace(workDir); code != 0 {
		return code
	}
	setSmokeEnvironment(workDir)

	s := &smokeRun{workDir: workDir, skip: skip, only: only, verbose: verbose}
	s.steps()
	artifact := s.verifyArtifact()

	// Summary
	fmt.Println()
	fmt.Println("========================================")
	fmt.Printf("  SMOKE SUMMARY: %d passed, %d failed\n", s.pass, s.fail)
	fmt.Println("========================================")

	printEvidence(uname, hostname, artifact)
	return writeSmokeResult(outputDir, s.pass, s.fail)
}

// prepareWorkspace mounts the source disk, copies it to workDir and enters it.
// It returns the exit status, 0 to go on.
func prepareWorkspace(workDir string) int {
	// Mount source disk
	os.MkdirAll("/mnt/src", 0o755)
	if isMountpoint("/mnt/src") {
		fmt.Println("source disk already mounted at /mnt/src")
	} else if err := exec.Command("mount", "-o", "ro", "/dev/vdb", "/mnt/src").Run(); err == nil {
		fmt.Println("source disk mounted at /mnt/src")
	} else {
		fmt.Println("SMOKE FAIL: cannot mount source disk /dev/vdb")
		fmt.Println("SMOKE_RESULT=FAIL")
		return 1
	}

	if code := copyWorkspace(workDir); code != 0 {
		return code
	}

	// Print workspace size
	if du, err := exec.Command("du", "-sh", workDir).Output(); err == nil {
		fields := strings.Fields(string(du))
		if len(fields) > 0 {
			fmt.Printf("workspace ready: %s\n", fields[0])
		}
	}

	if err := os.Chdir(workDir); err != nil {
		logMsg(red, fmt.Sprintf("Cannot chdir to %s: %v", workDir, err))
		return 1
	}
	fmt.Println()
	return 0
}

// copyWorkspace copies the source to a writable workspace.
func copyWorkspace(workDir string) int {
	markerPath := filepath.Join(workDir, ".vm-source-ready")
	if _, err := os.Stat(markerPath); !os.IsNotExist(err) {
		fmt.Println("workspace already prepared at", workDir, "(marker present)")
		return 0
	}
	fmt.Println("copying source to", workDir, "...")
	// A failed or partial copy is never marked ready: the pipeline would
	// then test a workspace that is not the source under test
	// (UVX-SEC-001.10, cross-oracle audit M17).
	if err := os.MkdirAll(workDir, 0o755); err != nil {
		fmt.Println("SMOKE FAIL: cannot create workspace " + workDir + ": " + err.Error())
		return smokeFail()
	}
	if out, err := exec.Command("cp", "-a", "/mnt/src/.", workDir+"/").CombinedOutput(); err != nil {
		fmt.Println("SMOKE FAIL: cannot copy the source to " + workDir + ": " + err.Error())
		fmt.Print(string(out))
		return smokeFail()
	}
	if err := os.WriteFile(markerPath, []byte("ready\n"), 0o644); err != nil {
		fmt.Println("SMOKE FAIL: cannot write " + markerPath + ": " + err.Error())
		return smokeFail()
	}
	return 0
}

func setSmokeEnvironment(workDir string) {
	os.Setenv("HOME", "/root")
	os.Setenv("UMBRAVOX_ROOT", workDir)
	os.Setenv("UMBRAVOX_ALLOW_DIRTY_RELEASE", "1")
	os.Setenv("UMBRAVOX_ALLOW_UNTAGGED_RELEASE", "1")
	path := os.Getenv("PATH")
	os.Setenv("PATH", filepath.Join(workDir, "scripts")+":"+path)
	os.Unsetenv("LD_LIBRARY_PATH")

	setFstarHome()

	// Offline cabal config
	os.MkdirAll("/root/.cabal", 0o755)
	os.WriteFile("/root/.cabal/config", []byte("offline: True\nnix: False\n"), 0o644)
}

func setFstarHome() {
	fstarExe, err := exec.LookPath("fstar.exe")
	if err != nil {
		return
	}
	if realPath, err := filepath.EvalSymlinks(fstarExe); err == nil {
		os.Setenv("FSTAR_HOME", filepath.Dir(filepath.Dir(realPath)))
	}
}

// smokeRun counts the steps of one pipeline run.
type smokeRun struct {
	workDir, skip, only string
	verbose             bool
	pass, fail          int
}

func (s *smokeRun) runs(step string) bool { return shouldRun(step, s.skip, s.only) }

func (s *smokeRun) count(ok bool) {
	if ok {
		s.pass++
	} else {
		s.fail++
	}
}

func (s *smokeRun) step(name, command string, args ...string) {
	s.count(runStep(name, s.verbose, command, args...))
}

func (s *smokeRun) missing(line string) {
	fmt.Println(line)
	s.fail++
}

func (s *smokeRun) steps() {
	// Step 1: Build
	if s.runs("build") {
		s.step("build", "cabal", "build", "all", "--enable-tests")
	}

	// Locate binaries
	testBin := findBin(s.workDir, "umbravox-test")
	fstarBin := findBin(s.workDir, "fstar-verify")
	complexityBin := findBin(s.workDir, "check-complexity")
	fmt.Printf("\n  binaries: test=%s fstar=%s complexity=%s\n",
		orMissing(testBin), orMissing(fstarBin), orMissing(complexityBin))

	s.testStep(testBin)
	s.verifyStep(fstarBin)
	s.complexityStep(complexityBin)
	s.sourceSteps()
}

// Step 2: Test
func (s *smokeRun) testStep(testBin string) {
	switch {
	case !s.runs("test"):
	case testBin == "":
		s.missing("  STEP FAIL: test (umbravox-test binary not found)")
	default:
		s.step("test", testBin, "required")
	}
}

// Step 3: F* verification
func (s *smokeRun) verifyStep(fstarBin string) {
	if !s.runs("verify") {
		return
	}
	cacheDir := prepareFstarCache(s.workDir)
	if fstarBin != "" {
		s.step("verify", fstarBin)
		// Report F* module results for evidence
		checked, _ := filepath.Glob(filepath.Join(cacheDir, "*.checked"))
		fmt.Printf("  F* cache: %d of 17 modules cached\n", len(checked))
	} else {
		s.missing("  STEP FAIL: verify (fstar-verify binary not found)")
	}

	// Write F* cache to output disk if available
	writeFstarCache(s.workDir)
}

// prepareFstarCache makes the F* cache directory and loads the pre-built cache.
func prepareFstarCache(workDir string) string {
	cacheDir := filepath.Join(workDir, "test/evidence/formal-proofs/fstar/_cache")
	outputFstar := filepath.Join(workDir, "test/evidence/formal-proofs/fstar/_output")
	os.MkdirAll(cacheDir, 0o755)
	os.MkdirAll(outputFstar, 0o755)

	// Copy pre-built cache if available
	if entries, err := filepath.Glob("/etc/umbravox-fstar-cache/*.checked"); err == nil && len(entries) > 0 {
		for _, e := range entries {
			exec.Command("cp", e, cacheDir+"/").Run()
		}
		fmt.Printf("  F* cache: %d pre-built .checked files loaded\n", len(entries))
	}
	return cacheDir
}

// Step 4: Complexity
func (s *smokeRun) complexityStep(complexityBin string) {
	switch {
	case !s.runs("complexity"):
	case complexityBin == "":
		s.missing("  STEP FAIL: complexity (check-complexity binary not found)")
	default:
		s.count(runComplexityCheck(s.workDir, complexityBin))
	}
}

// Steps 5 to 7: license, format check, release.
func (s *smokeRun) sourceSteps() {
	if s.runs("license") {
		s.count(runLicenseCheck(s.workDir))
	}
	if s.runs("format") {
		s.count(runFormatCheck(s.workDir))
	}
	if s.runs("release") {
		releaseTool := filepath.Join(s.workDir, "tools", "cmd", "release")
		s.step("release-linux", "go", "run", releaseTool, "linux")
	}
}

// verifyArtifact counts whether a release artifact exists and returns it.
func (s *smokeRun) verifyArtifact() string {
	fmt.Println("\n-- release artifact verification --")
	artifact := findArtifact(s.workDir)
	if artifact == "" {
		s.missing("  STEP FAIL: no release artifact produced")
		return ""
	}
	fmt.Printf("  artifact: %s\n", artifact)
	if fi, err := os.Stat(artifact); err == nil {
		fmt.Printf("  size: %dK\n", fi.Size()/1024)
	}
	s.pass++
	return artifact
}

func printEvidence(uname []byte, hostname, artifact string) {
	fmt.Println("\n-- evidence --")
	fmt.Printf("  kernel:     %s", string(uname))
	fmt.Printf("  hostname:   %s\n", hostname)
	fmt.Printf("  date:       %s\n", time.Now().UTC().Format("2006-01-02T15:04:05Z"))
	gitHash, _ := exec.Command("git", "rev-parse", "HEAD").Output()
	fmt.Printf("  git commit: %s\n", strings.TrimSpace(string(gitHash)))

	if artifact == "" {
		return
	}
	fmt.Printf("  artifact:   %s\n", filepath.Base(artifact))
	sha, _ := exec.Command("sha256sum", artifact).Output()
	if len(sha) > 0 {
		fmt.Printf("  sha256:     %s\n", strings.Fields(string(sha))[0])
	}
}

// writeSmokeResult prints and persists the result and returns the exit status.
func writeSmokeResult(outputDir string, pass, fail int) int {
	result := "PASS"
	if fail > 0 {
		result = "FAIL"
	}
	fmt.Printf("SMOKE_RESULT=%s\n", result)

	// Persist to output dir
	os.MkdirAll(outputDir, 0o755)
	summary := fmt.Sprintf("SMOKE_RESULT=%s\nPASS=%d\nFAIL=%d\nDATE=%s\n",
		result, pass, fail, time.Now().UTC().Format("2006-01-02T15:04:05Z"))
	os.WriteFile(filepath.Join(outputDir, "smoke-result"), []byte(summary), 0o644)

	if fail > 0 {
		return 1
	}
	return 0
}

func runComplexityCheck(workDir, complexityBin string) bool {
	fmt.Println("\n-- complexity --")
	violations := 0
	total := 0

	dirs := []string{"src/UmbraVox", "test/Test", "app/codegen"}
	for _, dir := range dirs {
		fullDir := filepath.Join(workDir, dir)
		filepath.Walk(fullDir, func(path string, info os.FileInfo, err error) error {
			if err != nil || info.IsDir() {
				return nil
			}
			if !strings.HasSuffix(path, ".hs") {
				return nil
			}
			total++
			cmd := exec.Command(complexityBin, path, "8")
			out, runErr := cmd.CombinedOutput()
			if runErr != nil {
				fmt.Print(string(out))
				violations++
			}
			return nil
		})
	}

	if violations > 0 {
		fmt.Printf("  %d file(s) exceed complexity threshold.\n", violations)
		fmt.Println("  STEP FAIL: complexity")
		return false
	}
	fmt.Printf("  All %d files pass complexity check (<= 8).\n", total)
	fmt.Println("  STEP PASS: complexity")
	return true
}

func findArtifact(workDir string) string {
	pattern := filepath.Join(workDir, "build/releases/umbravox-*-linux-x86_64.tar.gz")
	matches, _ := filepath.Glob(pattern)
	if len(matches) > 0 {
		return matches[0]
	}
	return ""
}

func orMissing(s string) string {
	if s == "" {
		return "MISSING"
	}
	return s
}

func runStatus(outputDir string, jsonOut bool) int {
	resultFile := filepath.Join(outputDir, "smoke-result")
	data, err := os.ReadFile(resultFile)
	if err != nil {
		fmt.Fprintf(os.Stderr, "vm-smoke: no smoke results found at %s\n", resultFile)
		return 1
	}

	if jsonOut {
		// Parse key=value pairs into JSON
		fmt.Println("{")
		lines := strings.Split(strings.TrimSpace(string(data)), "\n")
		for i, line := range lines {
			parts := strings.SplitN(line, "=", 2)
			if len(parts) == 2 {
				comma := ","
				if i == len(lines)-1 {
					comma = ""
				}
				fmt.Printf("  %q: %q%s\n", parts[0], parts[1], comma)
			}
		}
		fmt.Println("}")
	} else {
		fmt.Print(string(data))
	}

	if strings.Contains(string(data), "SMOKE_RESULT=FAIL") {
		return 1
	}
	return 0
}
