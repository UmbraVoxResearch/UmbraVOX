// SPDX-License-Identifier: Apache-2.0
package main

import (
	"bytes"
	"errors"
	"fmt"
	"os"
	"os/exec"
	"path/filepath"
	"strconv"
	"strings"
	"time"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/buildgate"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/log"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/qemu"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/repo"
)

// checkOracleAssurance runs scripts/oracle-wycheproof.sh in the dev VM
// (UVX-SEC-001): four generic-C builds of the vendored liboqs, the pinned
// Wycheproof corpus against each, the harness regression matrix under
// python3 and python3 -O, and real fault-injection controls.  The exit
// status of the guest command is the verdict; nothing here relaxes it.
func checkOracleAssurance() int {
	log.Info(tag, "Checking oracle assurance (liboqs x Wycheproof, sanitizer builds, fault controls)...")
	// The source disk carries no .git: the revision under test is stated here
	// and the gate refuses to run without it.
	cmd := fmt.Sprintf("export UMBRAVOX_SOURCE_REVISION=%s; bash scripts/oracle-wycheproof.sh 2>&1",
		sourceRevision())
	if code := execInVM(cmd, qemu.ProfileDev, 60*time.Minute); code != 0 {
		log.Fail(tag, "Oracle assurance gate failed: a vector failed, a sanitizer reported, an outcome was abnormal, or a documented deviation is open (never a pass)")
		return code
	}
	// A deviation that an owner decision accepts (D1 of 2026-12-14) passes
	// the gate only with its warning; the gate repeats it last.
	warnings, err := oracleWarnings()
	if err != nil {
		log.Fail(tag, "Oracle assurance: cannot read the gate log for warnings: "+err.Error())
		return 1
	}
	for _, w := range warnings {
		log.Warn(tag, w)
	}
	if len(warnings) > 0 {
		log.OK(tag, "Oracle assurance OK with accepted deviations (not passes; see the warnings above)")
		return 0
	}
	log.OK(tag, "Oracle assurance OK")
	return 0
}

// oracleWarnings returns the distinct warning lines of an accepted deviation
// ("WARNING (UVX-SEC-001 ...") that the last in-VM run printed.
func oracleWarnings() ([]string, error) {
	repoRoot, err := repo.Root()
	if err != nil {
		return nil, err
	}
	data, err := os.ReadFile(filepath.Join(repoRoot, "build", "vm-output", "vm-exec.log"))
	if err != nil {
		return nil, err
	}
	seen := map[string]bool{}
	var out []string
	for _, line := range strings.Split(string(data), "\n") {
		line = strings.TrimSpace(line)
		if strings.HasPrefix(line, "WARNING (UVX-SEC-001 ") && !seen[line] {
			seen[line] = true
			out = append(out, line)
		}
	}
	return out, nil
}

// sourceRevision names the sources under test for in-VM evidence: the
// checked-out commit, marked "+dirty" while the tree holds uncommitted or
// untracked changes, so that evidence never claims a clean revision it does
// not have.
func sourceRevision() string {
	repoRoot, err := repo.Root()
	if err != nil {
		return "unavailable"
	}
	rev, err := exec.Command("git", "-C", repoRoot, "rev-parse", "HEAD").Output()
	if err != nil {
		return "unavailable"
	}
	status, err := exec.Command("git", "-C", repoRoot, "status", "--porcelain").Output()
	if err != nil {
		return "unavailable"
	}
	if len(bytes.TrimSpace(status)) > 0 {
		return strings.TrimSpace(string(rev)) + "+dirty"
	}
	return strings.TrimSpace(string(rev))
}

func checkLint() int {
	log.Info(tag, "Checking lint (tabs, long lines, trailing newlines)...")
	repoRoot, err := repo.Root()
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}

	failed := false
	for _, dir := range haskellDirs {
		d := filepath.Join(repoRoot, dir)
		// Check for tabs
		if !grepClean(dir, fmt.Sprintf("Tab characters found in %s/:", dir), d, "-Prn", "\t") {
			failed = true
		}
		// Check for lines > 120 chars
		if !grepClean(dir, fmt.Sprintf("Lines > 120 chars in %s/:", dir), d, "-Pcn", ".{121,}") {
			failed = true
		}
	}

	if failed {
		return 1
	}
	log.OK(tag, "Lint: passed")
	return 0
}

// haskellDirs are the trees lint, format and license check; a missing one
// makes grep or find fail, and with it the gate.
var haskellDirs = []string{"src", "test"}

// grepClean greps the .hs files under d (flags -Pcn: counts per file) and
// reports whether nothing matched.  A match is printed as the failure `what`;
// a grep that cannot run or reports an error is a failure too.
func grepClean(dir, what, d, flags, pattern string) bool {
	var stderr bytes.Buffer
	cmd := exec.Command("grep", flags, pattern, "--include=*.hs", "-r", d)
	cmd.Stderr = &stderr
	out, err := cmd.Output()
	matched, gerr := grepMatched(flags == "-Pcn", string(out), stderr.String(), err)
	switch {
	case gerr != nil:
		log.Fail(tag, fmt.Sprintf("%s/ cannot be checked: %v", dir, gerr))
	case matched:
		log.Fail(tag, what)
		fmt.Fprintf(os.Stderr, "%s", out)
	}
	return gerr == nil && !matched
}

// grepMatched reads grep's answer.  Exit 0 with output is a match and exit 1
// without output is none; nothing else is an answer.  With counts, grep lists
// every file it read, so "no output" means every count is 0.
func grepMatched(counts bool, stdout, stderr string, err error) (bool, error) {
	none := stdout == "" || (counts && allCountsZero(stdout))
	switch {
	case stderr != "":
		return false, fmt.Errorf("grep reported an error (%v): %s", err, strings.TrimSpace(stderr))
	case err == nil && stdout != "":
		return true, nil
	case exitedOne(err) && none:
		return false, nil
	}
	return false, fmt.Errorf("grep gave no answer (%v)", err)
}

func exitedOne(err error) bool {
	var exit *exec.ExitError
	return errors.As(err, &exit) && exit.ExitCode() == 1
}

func allCountsZero(out string) bool {
	for _, line := range splitLines(out) {
		if !strings.HasSuffix(line, ":0") {
			return false
		}
	}
	return true
}

func checkFormat() int {
	log.Info(tag, "Checking format (tabs, trailing whitespace)...")
	repoRoot, err := repo.Root()
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}

	failed := false
	for _, dir := range haskellDirs {
		d := filepath.Join(repoRoot, dir)
		if !grepClean(dir, fmt.Sprintf("Trailing whitespace in %s/:", dir), d, "-Pn", `\s$`) {
			failed = true
		}
	}

	if failed {
		return 1
	}
	log.OK(tag, "Format: passed")
	return 0
}

func checkLicense(fix bool) int {
	log.Info(tag, "Checking SPDX license headers...")
	repoRoot, err := repo.Root()
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}

	failed := false
	for _, dir := range haskellDirs {
		// Find .hs files missing SPDX header
		findCmd := exec.Command("find", filepath.Join(repoRoot, dir), "-name", "*.hs", "-type", "f")
		out, err := findCmd.Output()
		if err != nil {
			log.Fail(tag, fmt.Sprintf("SPDX headers cannot be checked: find %s/: %v", dir, err))
			failed = true
			continue
		}
		for _, f := range splitLines(string(out)) {
			if !licenseFileOK(repoRoot, f, fix) {
				failed = true
			}
		}
	}

	if failed {
		return 1
	}
	log.OK(tag, "License: passed")
	return 0
}

// licenseFileOK checks one file's header and, with fix, adds it.  A file that
// cannot be read fails; a very short file lacks the header like any other.
func licenseFileOK(repoRoot, f string, fix bool) bool {
	if f == "" {
		return true
	}
	rel, _ := filepath.Rel(repoRoot, f)
	data, err := os.ReadFile(f)
	if err != nil {
		log.Fail(tag, fmt.Sprintf("Cannot read %s: %v", rel, err))
		return false
	}
	content := string(data)
	// Check first 5 lines for SPDX
	if headContains(content, 5, "SPDX-License-Identifier") {
		return true
	}
	if !fix {
		log.Fail(tag, fmt.Sprintf("Missing SPDX header: %s", rel))
		return false
	}
	newContent := "-- SPDX-License-Identifier: Apache-2.0\n" + content
	if err := os.WriteFile(f, []byte(newContent), 0o644); err != nil {
		log.Fail(tag, fmt.Sprintf("Failed to fix %s: %v", rel, err))
		return false
	}
	log.Info(tag, fmt.Sprintf("Fixed: %s", rel))
	return true
}

// headContains reports whether one of the first n lines holds marker.
func headContains(content string, n int, marker string) bool {
	lines := splitLines(content)
	if len(lines) > n {
		lines = lines[:n]
	}
	for _, line := range lines {
		if contains(line, marker) {
			return true
		}
	}
	return false
}

// checkISABaseline runs the M40.47 instruction-set baseline gate inside the
// dev VM: every built object is scanned for VEX-encoded (AVX) instructions,
// which may exist only in the translation units reached through EverCrypt's
// runtime cpuid gate.  The gate fails closed when no build objects exist.
func checkISABaseline() int {
	log.Info(tag, "Checking ISA baseline (SSE4.2 baseline: no AVX, no cpuid, T09 AES-GCM rules)...")
	cmd := "bash scripts/check-isa-baseline.sh 2>&1"
	if code := execInVM(cmd, qemu.ProfileDev, 20*time.Minute); code != 0 {
		log.Fail(tag, "ISA baseline check failed")
		return code
	}
	log.OK(tag, "ISA baseline OK")
	return 0
}

func checkGeneratedHeaders() int {
	log.Info(tag, "Checking generated file headers (CryptoGen marker)...")
	repoRoot, err := repo.Root()
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}

	genDir := filepath.Join(repoRoot, "csrc", "generated")
	entries, err := filepath.Glob(filepath.Join(genDir, "*.c"))
	if err != nil {
		log.Fail(tag, fmt.Sprintf("Failed to glob generated files: %v", err))
		return 1
	}
	if len(entries) == 0 {
		log.Fail(tag, "No .c files in csrc/generated/: the generated headers cannot be checked (run codegen first)")
		return 1
	}

	failed := false
	for _, f := range entries {
		if !generatedHeaderOK(repoRoot, f) {
			failed = true
		}
	}

	if failed {
		return 1
	}
	log.OK(tag, "Generated headers: passed")
	return 0
}

// generatedHeaderOK reports on the CryptoGen marker of one generated file.
func generatedHeaderOK(repoRoot, f string) bool {
	const marker = "Auto-generated by CryptoGen"
	data, err := os.ReadFile(f)
	if err != nil {
		rel, _ := filepath.Rel(repoRoot, f)
		log.Fail(tag, fmt.Sprintf("Cannot read %s: %v", rel, err))
		return false
	}
	found := headContains(string(data), 3, marker)
	rel, _ := filepath.Rel(repoRoot, f)
	if found {
		log.OK(tag, fmt.Sprintf("Generated header: PASS  %s", rel))
	} else {
		log.Fail(tag, fmt.Sprintf("Generated header: FAIL  %s (missing \"%s\" in first 3 lines)", rel, marker))
	}
	return found
}

// checkGeneratedDrift verifies that the committed generated crypto artifacts
// (src/UmbraVox/Crypto/Generated/*.hs, .../FFI/*.hs, csrc/generated/*.c) still
// match what CryptoGen deterministically produces. It runs the codegen
// executable in --check mode, which regenerates every artifact in-memory and
// diffs it byte-for-byte against the on-disk file, writing nothing and exiting
// non-zero on any drift. This catches accidental hand-edits to generated files
// and generator/spec changes that were never regenerated.
//
// Runs in the dev VM because the codegen executable must be built with the
// project's GHC toolchain.
func checkGeneratedDrift() int {
	log.Info(tag, "Checking generated crypto artifacts for drift (idempotency)...")
	if code := execInVM(generatedDriftCmd(), qemu.ProfileDev, 15*time.Minute); code != 0 {
		log.Fail(tag, "Generated crypto artifacts have drifted from CryptoGen output.")
		fmt.Fprintf(os.Stderr, "  Do not hand-edit Generated/*.hs or csrc/generated/*.c.\n")
		fmt.Fprintf(os.Stderr, "  Edit app/codegen/CryptoGen.hs (or the .spec), then regenerate.\n")
		return code
	}
	log.OK(tag, "Generated drift: passed (no drift)")
	return 0
}

// complexityCmd is the guest command of `./uv check complexity`: the gated
// build, then the checker.  A GHC warning in any module the build compiled
// fails the gate before the checker runs (zero-warning rule, M40.71b).
func complexityCmd() string {
	return buildgate.All(buildgate.Log) + " && cabal run check-complexity 2>&1"
}

// generatedDriftCmd is the guest command of `./uv check generated-drift`:
// the gated build, then the codegen executable in check mode.  `cabal run`
// compiles whatever is out of date before it runs, at -v0: a compile there
// is outside the gated step and would never be seen by it, so the build runs
// first and the run compiles nothing.
func generatedDriftCmd() string {
	return buildgate.All(buildgate.Log) + " && cabal run -v0 codegen -- --check"
}

// warningGateVerdict is the last line of the fault control when every shape
// it ran behaved.
const warningGateVerdict = "WARNING-GATE-CONTROL PASS"

// checkWarningGate runs the fault control of the gated build step in the dev
// VM (scripts/dev/warning-gate-control.sh): a real GHC warning injected into
// a real module of the VM's copy of the tree must fail every build shape
// ./uv uses and be named in the report, and the restored tree must build
// again with a log that holds no warning.  The control's exit status and
// its verdict line must agree; a control that exits 0 without its verdict,
// or that does not finish, is a failure.
func checkWarningGate() int {
	log.Info(tag, "Checking the warning gate (fault control: an injected GHC warning must fail every build)...")
	if code := execInVM("bash scripts/dev/warning-gate-control.sh 2>&1", qemu.ProfileDev, 40*time.Minute); code != 0 {
		log.Fail(tag, "Warning gate fault control FAILED: a build shape did not fail on an injected GHC warning, or the control did not finish (logs: build/vm-output/vm-exec.log, build/vm-output/warning-gate/)")
		return code
	}
	root, err := repo.Root()
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	verdict, err := warningGateResult(filepath.Join(root, "build", "vm-output", "vm-exec.log"))
	if err != nil {
		log.Fail(tag, "Warning gate: "+err.Error())
		return 1
	}
	log.OK(tag, "Warning gate: "+verdict)
	return 0
}

// warningGateResult returns the verdict line that must end the control's log;
// a log that is missing, unreadable or ends otherwise is an error.
func warningGateResult(path string) (string, error) {
	vmLog, err := os.ReadFile(path)
	if err != nil {
		return "", fmt.Errorf("cannot read the VM log for the verdict: %w", err)
	}
	lines := strings.Split(strings.TrimRight(string(vmLog), "\n"), "\n")
	last := strings.TrimSpace(lines[len(lines)-1])
	if !strings.HasPrefix(last, warningGateVerdict) {
		return "", fmt.Errorf("the control exited 0 without its verdict line (last line: %q)", last)
	}
	return last, nil
}

// checkExtractedDrift reruns the KaRaMeL extraction inside the dev VM
// (scripts/fstar-extract.sh --check): the committed C in csrc/extracted and
// the vendored krmllib in csrc/krml must equal a fresh extraction of the F*
// sources (M40.87).  The script fails closed on everything F* or KaRaMeL
// report beyond an explicit allowlist, so a hand edit of the generated C, a
// changed F* source and a tool update all turn this gate red.
func checkExtractedDrift() int {
	log.Info(tag, "Checking the extracted C (csrc/extracted, csrc/krml) for drift (fresh KaRaMeL extraction)...")
	cmd := "bash scripts/fstar-extract.sh --check 2>&1"
	if code := execInVM(cmd, qemu.ProfileDev, 20*time.Minute); code != 0 {
		log.Fail(tag, "Extracted C has drifted from the verified Low* sources.")
		fmt.Fprintf(os.Stderr, "  Do not hand-edit csrc/extracted/Impl_*_Api.*, csrc/extracted/internal/** or csrc/krml/**.\n")
		fmt.Fprintf(os.Stderr, "  Change the F* source or scripts/fstar-extract.sh, then run: ./uv exec -- bash scripts/fstar-extract.sh\n")
		return code
	}
	log.OK(tag, "Extracted drift: passed (no drift)")
	return 0
}

func checkAssurance() int {
	log.Info(tag, "Checking assurance matrix (present and not stale)...")
	repoRoot, err := repo.Root()
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}

	matrix := filepath.Join(repoRoot, "doc", "assurance-matrix.md")
	roadmap := filepath.Join(repoRoot, "doc", "assurance-roadmap.md")
	if !matrixHasStatement(matrix) || !roadmapHasStatement(roadmap) || !matrixIsCurrent(repoRoot) {
		return 1
	}

	log.OK(tag, "Assurance: passed")
	return 0
}

// matrixHasStatement checks that the matrix exists and states the current
// assurance.
func matrixHasStatement(matrix string) bool {
	// 1. Check file exists.
	if _, err := os.Stat(matrix); os.IsNotExist(err) {
		log.Fail(tag, fmt.Sprintf("Missing: doc/assurance-matrix.md"))
		fmt.Fprintf(os.Stderr, "  The assurance matrix must exist before release.\n")
		return false
	}

	// 2. Check for required section.
	matrixData, err := os.ReadFile(matrix)
	if err != nil {
		log.Fail(tag, fmt.Sprintf("Cannot read doc/assurance-matrix.md: %v", err))
		return false
	}
	if !contains(string(matrixData), "## Current Assurance Statement") {
		log.Fail(tag, "Missing section: '## Current Assurance Statement' in doc/assurance-matrix.md")
		fmt.Fprintf(os.Stderr, "  The matrix must contain the current assurance statement.\n")
		return false
	}
	return true
}

// roadmapHasStatement checks for the bounded MVP statement.  A missing
// roadmap is a check that cannot be performed, not a pass (UVX-SEC-001.11 /
// audit M11).
func roadmapHasStatement(roadmap string) bool {
	// 3. Check for bounded MVP statement in roadmap.
	if _, err := os.Stat(roadmap); err != nil {
		log.Fail(tag, fmt.Sprintf("Missing: doc/assurance-roadmap.md (the bounded MVP statement cannot be checked)"))
		return false
	}
	roadmapData, err := os.ReadFile(roadmap)
	if err != nil {
		log.Fail(tag, fmt.Sprintf("Cannot read doc/assurance-roadmap.md: %v", err))
		return false
	}
	if !contains(string(roadmapData), "## Bounded MVP Assurance Statement") {
		log.Fail(tag, "Missing section: '## Bounded MVP Assurance Statement' in doc/assurance-roadmap.md")
		return false
	}
	return true
}

// matrixIsCurrent is the staleness check via git: the matrix must be at least
// as recent as any material change under src/UmbraVox/Crypto or
// src/UmbraVox/Storage/Encryption.hs.  It fails when it cannot be performed:
// without git, outside a work tree, or with a path that has no commit,
// "unknown" is not a pass.
func matrixIsCurrent(repoRoot string) bool {
	if !insideGitWorkTree(repoRoot) {
		return false
	}
	matrixHash, matrixTS, ok := committedAt(repoRoot, "doc/assurance-matrix.md")
	if !ok {
		return false
	}
	latestHash, latestTS, ok := lastCryptoChange(repoRoot)
	if !ok {
		return false
	}

	if latestTS > matrixTS {
		log.Fail(tag, "Stale: doc/assurance-matrix.md was last updated before the most recent crypto source change.")
		matrixDate := gitCommitDate(repoRoot, matrixHash)
		cryptoDate := gitCommitDate(repoRoot, latestHash)
		fmt.Fprintf(os.Stderr, "  Matrix last updated: %s\n", matrixDate)
		fmt.Fprintf(os.Stderr, "  Crypto last changed: %s\n", cryptoDate)
		fmt.Fprintf(os.Stderr, "  Update the assurance matrix to reflect any material changes.\n")
		return false
	}
	return true
}

func insideGitWorkTree(repoRoot string) bool {
	if _, err := exec.LookPath("git"); err != nil {
		log.Fail(tag, "git is not available: the assurance matrix staleness check cannot be performed")
		return false
	}
	check := exec.Command("git", "-C", repoRoot, "rev-parse", "--is-inside-work-tree")
	if out, err := check.CombinedOutput(); err != nil || strings.TrimSpace(string(out)) != "true" {
		log.Fail(tag, fmt.Sprintf("not a git work tree: the assurance matrix staleness check cannot be performed (%v)", err))
		return false
	}
	return true
}

// committedAt returns the last commit of a path, or says why there is none.
func committedAt(repoRoot, path string) (string, int64, bool) {
	hash, ts, err := gitLastCommit(repoRoot, path)
	switch {
	case err != nil:
		log.Fail(tag, fmt.Sprintf("Cannot read the last commit of %s: %v: the staleness check cannot be performed", path, err))
	case hash == "":
		log.Fail(tag, path+" has no commit: the staleness check cannot be performed")
	}
	return hash, ts, err == nil && hash != ""
}

// lastCryptoChange returns the newest commit of the crypto sources.  Each of
// them must exist and have a commit.
func lastCryptoChange(repoRoot string) (latestHash string, latestTS int64, ok bool) {
	for _, p := range []string{"src/UmbraVox/Crypto", "src/UmbraVox/Storage/Encryption.hs"} {
		if _, err := os.Stat(filepath.Join(repoRoot, filepath.FromSlash(p))); err != nil {
			log.Fail(tag, fmt.Sprintf("Missing: %s: the staleness check cannot be performed (%v)", p, err))
			return "", 0, false
		}
		h, ts, found := committedAt(repoRoot, p)
		if !found {
			return "", 0, false
		}
		if latestHash == "" || ts > latestTS {
			latestHash, latestTS = h, ts
		}
	}
	return latestHash, latestTS, true
}

// checkPreRelease runs all pre-release assurance gates (Go port of
// scripts/pre-release-check.sh). Invoke with: ./uv check pre-release
func checkPreRelease() int {
	log.Fail(tag, "BLOCKED: candidate-bound assurance and isolated signing not implemented; see doc/SECURE-MVP.md")
	return 1
}

// gitLastCommit returns the commit hash and Unix timestamp of the most recent
// commit that touched path (relative to repoRoot), ("", 0, nil) when none did.
func gitLastCommit(repoRoot, path string) (string, int64, error) {
	cmd := exec.Command("git", "-C", repoRoot, "log", "-1", "--format=%H %ct", "--", path)
	out, err := cmd.Output()
	if err != nil {
		return "", 0, err
	}
	parts := splitFields(strings.TrimSpace(string(out)))
	if len(parts) == 0 {
		return "", 0, nil
	}
	if len(parts) != 2 {
		return "", 0, fmt.Errorf("unexpected git log output %q", out)
	}
	ts, err := strconv.ParseInt(parts[1], 10, 64)
	if err != nil {
		return "", 0, fmt.Errorf("unreadable commit time: %w", err)
	}
	return parts[0], ts, nil
}

// gitCommitDate returns a human-readable date string for a commit hash.
func gitCommitDate(repoRoot, hash string) string {
	cmd := exec.Command("git", "-C", repoRoot, "log", "-1", "--format=%ci", hash)
	out, err := cmd.Output()
	if err != nil {
		return hash
	}
	return strings.TrimSpace(string(out))
}

// splitFields splits s on whitespace, returning non-empty tokens.
func splitFields(s string) []string {
	return strings.FieldsFunc(s, func(r rune) bool { return r == ' ' || r == '\t' || r == '\n' || r == '\r' })
}

// helpers

func splitLines(s string) []string {
	var lines []string
	for _, line := range filepath.SplitList(s) {
		lines = append(lines, line)
	}
	// Use manual split since SplitList uses path separator
	lines = nil
	start := 0
	for i := 0; i < len(s); i++ {
		if s[i] == '\n' {
			lines = append(lines, s[start:i])
			start = i + 1
		}
	}
	if start < len(s) {
		lines = append(lines, s[start:])
	}
	return lines
}

func contains(s, sub string) bool {
	return len(s) >= len(sub) && (s == sub || len(sub) == 0 ||
		(len(s) > 0 && findSubstring(s, sub)))
}

func findSubstring(s, sub string) bool {
	for i := 0; i <= len(s)-len(sub); i++ {
		if s[i:i+len(sub)] == sub {
			return true
		}
	}
	return false
}
