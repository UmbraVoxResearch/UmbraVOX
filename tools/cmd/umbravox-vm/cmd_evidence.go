// SPDX-License-Identifier: Apache-2.0
package main

import (
	"bufio"
	"context"
	"fmt"
	"os"
	"os/exec"
	"path/filepath"
	"regexp"
	"strconv"
	"strings"
	"time"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/buildgate"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/log"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/qemu"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/repo"
)

// runEvidence handles: uv evidence [--fast|--full]
func runEvidence(args []string) int {
	mode := "standard"
	for _, a := range args {
		switch a {
		case "--fast":
			mode = "fast"
		case "--full":
			mode = "full"
		}
	}

	switch mode {
	case "fast":
		return evidenceFast()
	case "full":
		if code := evidenceFast(); code != 0 {
			return code
		}
		return evidenceFull()
	default:
		// Standard: fast checks + quality pipeline
		if code := evidenceFast(); code != 0 {
			return code
		}
		return runAll()
	}
}

func evidenceFast() int {
	log.Info(tag, "Running fast assurance checks (host: read-only proof ledger and hygiene scripts; external evidence: dev VM)...")
	repoRoot, err := repo.Root()
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}

	failed := false

	// The proof ledger and proof hygiene (read-only: awk, grep, sed).  Every
	// F* `assume val` and Coq Axiom/Parameter must be declared in
	// ASSUMPTIONS.md, and no admit, Admitted, SMT-admitting option or
	// unannotated in-body assume may appear in code; comments do not count
	// (UVX-SEC-001 finding D6).  A script that is missing, cannot run or runs
	// out of time is a failure (audit H3, M12).
	for _, script := range []string{"check-assumption-ledger.sh", "check-proof-hygiene.sh"} {
		if err := runHostProofScript(repoRoot, script); err != nil {
			log.Fail(tag, err.Error())
			failed = true
		} else {
			log.OK(tag, script+": PASS")
		}
	}

	if !externalEvidence(repoRoot) {
		failed = true
	}

	if failed {
		return 1
	}
	log.OK(tag, "Fast assurance checks passed.")
	return 0
}

// externalEvidence runs the external evidence check.  The script is a
// required gate: a missing script is a check that did not run (UVX-SEC-001.11
// / audit M12).  It compiles (coqc, runghc), so it runs in the dev VM and
// never on the host (UVX-SEC-001 finding D6); the guest's exit status is its
// verdict.
func externalEvidence(repoRoot string) bool {
	evidenceScript := filepath.Join(repoRoot, "test", "evidence", "formal-proofs", "check-external-evidence.sh")
	if info, err := os.Stat(evidenceScript); err != nil || info.IsDir() || info.Mode()&0111 == 0 {
		log.Fail(tag, "External evidence check could not be performed: check-external-evidence.sh is missing or not executable")
		return false
	}
	if code := execInVM("bash "+externalEvidenceVMPath, qemu.ProfileBuild, 60*time.Minute); code != 0 {
		log.Fail(tag, fmt.Sprintf("External evidence check failed in the dev VM (exit %d; log: build/vm-output/vm-exec.log)", code))
		return false
	}
	return true
}

// externalEvidenceVMPath is check-external-evidence.sh in the dev VM's
// workspace; the script refuses to run anywhere else.
const externalEvidenceVMPath = "/work/umbravox/test/evidence/formal-proofs/check-external-evidence.sh"

// hostProofScriptTimeout bounds each read-only proof script on the host.
const hostProofScriptTimeout = 5 * time.Minute

// runHostProofScript runs one of the read-only proof scripts of
// test/evidence/formal-proofs on the host.  Its output goes to the terminal;
// only an exit status of 0 is a pass, and the script's last line must be its
// RESULT: PASS verdict, so a script that exits 0 without reaching its verdict
// is a failure too.
func runHostProofScript(repoRoot, name string) error {
	script := filepath.Join(repoRoot, "test", "evidence", "formal-proofs", name)
	if info, err := os.Stat(script); err != nil || info.IsDir() {
		return fmt.Errorf("%s could not be performed: the script is missing", name)
	}
	ctx, cancel := context.WithTimeout(context.Background(), hostProofScriptTimeout)
	defer cancel()
	cmd := exec.CommandContext(ctx, "bash", script)
	cmd.Dir = repoRoot
	cmd.Stderr = os.Stderr
	out, err := cmd.Output()
	os.Stdout.Write(out)
	if ctx.Err() != nil {
		return fmt.Errorf("%s did not finish within %s", name, hostProofScriptTimeout)
	}
	if err != nil {
		return fmt.Errorf("%s: FAIL (%v)", name, err)
	}
	lines := strings.Split(strings.TrimRight(string(out), "\n"), "\n")
	if !strings.HasPrefix(lines[len(lines)-1], "RESULT: PASS") {
		return fmt.Errorf("%s exited 0 without its RESULT: PASS verdict", name)
	}
	return nil
}

func evidenceFull() int {
	log.Info(tag, "Running full release-grade assurance suite...")
	return execInVM(evidenceFullCmd(), qemu.ProfileBuild, 120*time.Minute)
}

// evidenceFullCmd is `./uv evidence --full` in the guest: the gated build
// first (a GHC warning in any module it compiled fails before a suite runs;
// zero-warning rule, M40.71b), then the required group, then the F* gate.
func evidenceFullCmd() string {
	return buildgate.All(buildgate.Log) + ` && \
cabal test umbravox-test --test-options='required' && \
cabal run fstar-verify 2>&1`
}

// runCoverage handles: uv coverage [--check|--mcdc]
func runCoverage(args []string) int {
	check := false
	mcdc := false
	for _, a := range args {
		switch a {
		case "--check":
			check = true
		case "--mcdc":
			mcdc = true
		}
	}

	if mcdc {
		log.Info(tag, "Generating MC/DC expression-level coverage report...")
		cmd := `cabal configure --enable-coverage && \
cabal build all --enable-tests && \
cabal test umbravox-test 2>&1 && \
hpc report umbravox-test 2>&1`
		return execInVM(cmd, qemu.ProfileDev, 30*time.Minute)
	}

	if check {
		log.Info(tag, "Checking coverage against tier targets...")
		repoRoot, err := repo.Root()
		if err != nil {
			log.Fail(tag, err.Error())
			return 1
		}
		summary := filepath.Join(repoRoot, "build", "coverage", "coverage-summary.txt")
		return checkCoverageTargets(summary)
	}

	// Default: generate HTML coverage report
	log.Info(tag, "Generating HPC coverage report...")
	cmd := `cabal configure --enable-coverage && \
cabal build all --enable-tests && \
cabal test umbravox-test 2>&1 && \
mkdir -p build/coverage && \
hpc markup umbravox-test --destdir=build/coverage 2>&1`
	return execInVM(cmd, qemu.ProfileDev, 30*time.Minute)
}

// coverageTarget returns the expression-coverage target percentage for a
// Haskell module name, following the tier policy in doc/MCDC-TARGETS.md.
// Returns -1 for types-only modules that should be skipped entirely.
func coverageTarget(mod string) int {
	switch {
	case mod == "UmbraVox.Crypto.Warning":
		// Types-only, no executable code
		return -1
	case strings.HasPrefix(mod, "UmbraVox.Crypto.Generated."):
		// Generated FFI wrappers — expect 100% trivially
		return 100
	case strings.HasPrefix(mod, "UmbraVox.Crypto."):
		return 100
	case strings.HasPrefix(mod, "UmbraVox.Protocol."),
		strings.HasPrefix(mod, "UmbraVox.Network.Noise."):
		return 95
	case strings.HasPrefix(mod, "UmbraVox.Network."):
		return 90
	case strings.HasPrefix(mod, "UmbraVox.TUI."),
		strings.HasPrefix(mod, "UmbraVox.App."),
		strings.HasPrefix(mod, "UmbraVox.Chat."),
		strings.HasPrefix(mod, "UmbraVox.Storage."),
		strings.HasPrefix(mod, "UmbraVox.Tools."),
		strings.HasPrefix(mod, "UmbraVox.Bridge."),
		strings.HasPrefix(mod, "UmbraVox.Plugin."),
		mod == "UmbraVox.BuildProfile",
		mod == "UmbraVox.Version",
		strings.HasPrefix(mod, "UmbraVox.Runtime."):
		return 80
	case strings.HasPrefix(mod, "UmbraVox.Consensus."),
		strings.HasPrefix(mod, "UmbraVox.Economics."):
		// Stub/deferred modules — lower bar
		return 50
	default:
		// Unknown module — default to 80%
		return 80
	}
}

// moduleNameRe matches a Haskell module name: starts with an uppercase letter,
// contains dots, with each component starting uppercase (e.g. Foo.Bar.Baz).
var moduleNameRe = regexp.MustCompile(`^[A-Z][a-zA-Z0-9]*\.[A-Z]`)

// pctRe matches one or more percentage values like "75%" on a line.
var pctRe = regexp.MustCompile(`(\d+)%`)

// checkCoverageTargets parses an HPC per-module summary file and enforces the
// tier-based expression coverage targets.  It is the Go equivalent of
// scripts/coverage-check.sh.
//
// Input format (from `hpc report --per-module`):
//
//	ModuleName   75% ( 30/ 40) top-level, 88% ( 70/ 80) alts, 92% (230/250) exprs
func checkCoverageTargets(summaryPath string) int {
	f, err := os.Open(summaryPath)
	if err != nil {
		reportUnopenedSummary(summaryPath, err)
		return 1
	}
	defer f.Close()

	failures := 0
	checked := 0

	scanner := bufio.NewScanner(f)
	for scanner.Scan() {
		mod, exprPct, named, err := coverageLine(scanner.Text())
		if err != nil {
			fmt.Fprintf(os.Stderr, "ERROR: %v\n", err)
			return 1
		}
		if !named {
			continue
		}
		target := coverageTarget(mod)
		if target < 0 {
			// Skip types-only modules
			continue
		}

		checked++
		if exprPct < target {
			fmt.Printf("FAIL: %s — %d%% expression coverage (target: %d%%)\n", mod, exprPct, target)
			failures++
		}
	}

	if err := scanner.Err(); err != nil {
		fmt.Fprintf(os.Stderr, "ERROR: Reading coverage summary: %v\n", err)
		return 1
	}
	return coverageVerdict(checked, failures)
}

func reportUnopenedSummary(summaryPath string, err error) {
	if os.IsNotExist(err) {
		fmt.Fprintf(os.Stderr, "ERROR: Coverage summary not found: %s\nRun './uv coverage' first.\n", summaryPath)
		return
	}
	fmt.Fprintf(os.Stderr, "ERROR: Cannot open coverage summary: %v\n", err)
}

// coverageLine reads a module's expression coverage from a summary line.
// Blank, separator, "Program" and percentage lines name no module (named is
// false); a module line without a readable percentage is an error.
func coverageLine(line string) (mod string, exprPct int, named bool, err error) {
	// The first field must look like a Haskell module name (Foo.Bar...),
	// which a separator, "Program" or a percentage line does not.
	fields := strings.Fields(line)
	if len(fields) == 0 || !moduleNameRe.MatchString(fields[0]) {
		return "", 0, false, nil
	}
	unreadable := fmt.Errorf("no readable expression coverage for %s: %q", fields[0], line)
	// Extract expression coverage: the last percentage on the line
	matches := pctRe.FindAllStringSubmatch(line, -1)
	if len(matches) == 0 {
		return "", 0, false, unreadable
	}
	exprPct, err = strconv.Atoi(matches[len(matches)-1][1])
	if err != nil {
		return "", 0, false, unreadable
	}
	return fields[0], exprPct, true, nil
}

func coverageVerdict(checked, failures int) int {
	fmt.Printf("\nChecked %d modules against tier targets.\n", checked)
	if checked == 0 {
		fmt.Println("FAILED: no module was checked: the summary holds no module coverage line.")
		return 1
	}
	if failures > 0 {
		fmt.Printf("FAILED: %d module(s) below target.\n", failures)
		return 1
	}
	fmt.Println("PASSED: All modules meet or exceed their coverage targets.")
	return 0
}

// runFuzz handles: uv fuzz [MODE]
func runFuzz(args []string) int {
	mode := "differential"
	if len(args) > 0 {
		mode = args[0]
	}

	switch mode {
	case "differential":
		log.Info(tag, "Running differential fuzzing...")
		cmd := "cabal build all --enable-tests && cabal test umbravox-test --test-options='differential' 2>&1"
		return execInVM(cmd, qemu.ProfileDev, 60*time.Minute)
	case "afl":
		log.Info(tag, "Building AFL++ fuzz harnesses...")
		cmd := `cabal build all --enable-tests && \
ghc -O2 -o build/fuzz-gcm test/Fuzz/FuzzGCM.hs && \
ghc -O2 -o build/fuzz-ed25519 test/Fuzz/FuzzEd25519.hs && \
ghc -O2 -o build/fuzz-x25519 test/Fuzz/FuzzX25519.hs 2>&1`
		return execInVM(cmd, qemu.ProfileDev, 30*time.Minute)
	default:
		fmt.Fprintf(os.Stderr, "Unknown fuzz mode: %s\nAvailable: differential, afl\n", mode)
		return 2
	}
}
