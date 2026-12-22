// SPDX-License-Identifier: Apache-2.0
package main

import (
	"bytes"
	"errors"
	"fmt"
	"os"
	"os/exec"
	"path/filepath"
	"regexp"
	"strings"
	"time"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/log"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/qemu"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/repo"
)

// goComplexityLimit is the highest cyclomatic complexity a Go function of
// tools/ may have (owner decision D22-13).
const goComplexityLimit = "8"

// goComplexityReportOnly keeps the Go findings from failing the gate while
// functions over the limit remain.  The last step of B14 removes it.  A
// gocyclo that is missing or fails is not a finding and fails the gate now.
const goComplexityReportOnly = true

// gocycloFinding is one line of gocyclo: complexity, package, function, place.
var gocycloFinding = regexp.MustCompile(`^\d+ \S+ .+:\d+:\d+$`)

func checkComplexity() int {
	log.Info(tag, "Checking cyclomatic complexity <= 8 (all project code)...")

	// Haskell complexity runs in VM via check-complexity
	if code := execInVM(complexityCmd(), qemu.ProfileDev, 15*time.Minute); code != 0 {
		log.Fail(tag, "Haskell complexity check failed")
		return code
	}

	repoRoot, err := repo.Root()
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	return hostComplexity(repoRoot, goComplexityReportOnly)
}

// hostComplexity runs the host-side parts: Go, generated C, shell scripts.
func hostComplexity(repoRoot string, goReportOnly bool) int {
	note, ok := goComplexity(filepath.Join(repoRoot, "tools"), goReportOnly)
	if !ok || !generatedCBranchFree(repoRoot) {
		return 1
	}
	warnLongShellFunctions(repoRoot)
	log.OK(tag, "Complexity: passed"+note)
	return 0
}

// goComplexity judges the Go functions under dir.  It returns whether the
// gate goes on and what the final line must say about open findings.
func goComplexity(dir string, reportOnly bool) (note string, ok bool) {
	findings, err := gocycloFindings(dir)
	switch {
	case err != nil:
		log.Fail(tag, "Go complexity cannot be checked: "+err.Error())
		return "", false
	case len(findings) == 0:
		log.OK(tag, "Go complexity: no function over "+goComplexityLimit)
		return "", true
	case reportOnly:
		log.Warn(tag, fmt.Sprintf("Go complexity is REPORT-ONLY until B14 is done (D22-13): %d function(s) over %s; they do NOT pass (list: gocyclo -over %s tools)",
			len(findings), goComplexityLimit, goComplexityLimit))
		return fmt.Sprintf(" (Go part report-only: %d function(s) over %s)", len(findings), goComplexityLimit), true
	}
	log.Fail(tag, "Go functions with complexity > "+goComplexityLimit+":")
	fmt.Fprintln(os.Stderr, strings.Join(findings, "\n"))
	return "", false
}

// gocycloFindings runs gocyclo over dir.  gocyclo exits 1 both when it lists
// functions and when it cannot parse a file, and 0 for a path it cannot read,
// so an answer counts only when nothing came on stderr, every line is a
// finding and the exit status agrees with the number of findings.
func gocycloFindings(dir string) ([]string, error) {
	var stdout, stderr bytes.Buffer
	cmd := exec.Command("gocyclo", "-over", goComplexityLimit, dir)
	cmd.Stdout, cmd.Stderr = &stdout, &stderr
	err := cmd.Run()
	if errors.Is(err, exec.ErrNotFound) {
		return nil, fmt.Errorf("gocyclo is not on PATH (go install github.com/fzipp/gocyclo/cmd/gocyclo@v0.6.0): %w", err)
	}
	if stderr.Len() > 0 {
		return nil, fmt.Errorf("gocyclo reported an error: %s", strings.TrimSpace(stderr.String()))
	}
	findings, ferr := gocycloLines(stdout.String())
	if ferr != nil {
		return nil, ferr
	}
	return findings, gocycloStatus(err, len(findings))
}

func gocycloLines(out string) ([]string, error) {
	var findings []string
	for _, line := range strings.Split(out, "\n") {
		if line == "" {
			continue
		}
		if !gocycloFinding.MatchString(line) {
			return nil, fmt.Errorf("unexpected gocyclo output: %q", line)
		}
		findings = append(findings, line)
	}
	return findings, nil
}

// gocycloStatus accepts exit 0 without findings and exit 1 with findings.
func gocycloStatus(err error, findings int) error {
	var exit *exec.ExitError
	switch {
	case err == nil && findings == 0:
		return nil
	case errors.As(err, &exit) && exit.ExitCode() == 1 && findings > 0:
		return nil
	case err == nil:
		return fmt.Errorf("gocyclo exited 0 and listed %d function(s)", findings)
	}
	return fmt.Errorf("gocyclo failed with %d function(s) listed: %w", findings, err)
}

// generatedCBranch matches a line with a branch, as `grep 'if\s*('` does.
var generatedCBranch = regexp.MustCompile(`if[ \t\n\v\f\r]*\(`)

// generatedCBranchFree reports whether no generated C file holds an "if (".
// Constant-time crypto should be straight-line (complexity 1); a branch means
// the generator emits a conditional where it should use ct_select.  Without a
// file to read there is nothing checked, which is not a pass.
func generatedCBranchFree(repoRoot string) bool {
	found, err := generatedCBranches(filepath.Join(repoRoot, "csrc", "generated"))
	if err != nil {
		log.Fail(tag, "Generated C cannot be checked: "+err.Error())
		return false
	}
	if len(found) > 0 {
		log.Fail(tag, "Generated C contains branches (must use ct_select for constant-time):")
		fmt.Fprintln(os.Stderr, strings.Join(found, "\n"))
		return false
	}
	log.OK(tag, "Generated C: no branches (constant-time safe)")
	return true
}

// generatedCBranches lists the files of dir that hold branches.
func generatedCBranches(dir string) ([]string, error) {
	files, err := filepath.Glob(filepath.Join(dir, "*.c"))
	if err != nil {
		return nil, err
	}
	if len(files) == 0 {
		return nil, fmt.Errorf("no .c file in %s", dir)
	}
	var found []string
	for _, f := range files {
		data, err := os.ReadFile(f)
		if err != nil {
			return nil, err
		}
		if n := branchLines(string(data)); n > 0 {
			found = append(found, fmt.Sprintf("  %s: %d branch(es) — review for constant-time safety", filepath.Base(f), n))
		}
	}
	return found, nil
}

func branchLines(source string) int {
	n := 0
	for _, line := range strings.Split(source, "\n") {
		if generatedCBranch.MatchString(line) {
			n++
		}
	}
	return n
}

// warnLongShellFunctions lists shell functions over 100 lines, a rough proxy
// for complexity.  It never fails the gate.
func warnLongShellFunctions(repoRoot string) {
	scriptsDir := filepath.Join(repoRoot, "scripts")
	if _, err := os.Stat(scriptsDir); err != nil {
		return
	}
	longFuncs := exec.Command("bash", "-c",
		`grep -rl '() {' `+scriptsDir+` --include='*.sh' 2>/dev/null | while read f; do
				awk '/^[a-zA-Z_]+\(\) \{/{name=$1; lines=0; next} /^\}/{if(lines>100) print FILENAME":"name" ("lines" lines)"; lines=0; next} {lines++}' "$f"
			done`)
	if out, _ := longFuncs.Output(); len(out) > 0 {
		log.Warn(tag, "Shell functions > 100 lines (consider refactoring):")
		fmt.Fprintf(os.Stderr, "%s", out)
	}
}
