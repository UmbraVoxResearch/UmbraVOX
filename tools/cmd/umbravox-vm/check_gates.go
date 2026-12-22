// SPDX-License-Identifier: Apache-2.0
package main

import (
	"fmt"
	"slices"
	"strings"
	"time"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/log"
)

// The two groups of `./uv check --group N`. They exist so that the full gates
// can run on two VMs at once (scripts/agent-pipeline/gates-split.sh): group 1
// runs in the checkout that built, after ./uv build and the tests; group 2
// reads nothing a build left and runs in a second checkout of the same commit.
const (
	checkGroupBuilt = "1"
	checkGroupOther = "2"
)

// checkGate is one row of the gate table.
type checkGate struct {
	name string
	// group is the group of a gate of the full run; "" for a gate that runs
	// only by name and is not part of `./uv check`.
	group string
	// needsBuild: the gate reads dist/ or the objects a build left in this
	// checkout's build cache, so it belongs to checkGroupBuilt.
	needsBuild bool
	// reportOnly, when set, is the warning printed instead of failing the
	// aggregate run. The gate alone stays fatal.
	reportOnly string
	run        func(fix bool) int
}

// noFix adapts a gate that has nothing to fix.
func noFix(run func() int) func(bool) int { return func(bool) int { return run() } }

// checkGates is the one list of the `./uv check` gates: the full run (in this
// order), the single gates, the groups and the help text all come from it.
var checkGates = []checkGate{
	{name: "lint", group: checkGroupOther, run: noFix(checkLint)},
	{name: "format", group: checkGroupOther, run: noFix(checkFormat)},
	{name: "license", group: checkGroupOther, run: checkLicense},
	{name: "complexity", group: checkGroupOther, run: noFix(checkComplexity)},
	// The fault control of the gated build step that the builds of the ./uv
	// commands go through (complexity above builds through it): an injected
	// GHC warning must fail each build shape.
	{name: "warning-gate", group: checkGroupOther, run: noFix(checkWarningGate)},
	// Scans the objects ./uv build and ./uv test left in the build cache.
	{name: "isa-baseline", group: checkGroupBuilt, needsBuild: true, run: noFix(checkISABaseline)},
	{name: "generated-headers", group: checkGroupOther, run: noFix(checkGeneratedHeaders)},
	// Report-only in the aggregate gate until the M43 reviewed regeneration
	// eliminates the pre-existing legacy drift (committed generated artifacts
	// were hand-edited / produced by an older generator). The standalone gate
	// `./uv check generated-drift` remains fatal for explicit verification.
	{name: "generated-drift", group: checkGroupOther, run: noFix(checkGeneratedDrift),
		reportOnly: "Generated drift is report-only here pending M43 regeneration; " +
			"run `./uv check generated-drift` for the fatal gate."},
	// M40.87: the extracted AES-256-GCM is production code; drift is fatal.
	// It needs no build: the script extracts into its own directory.
	{name: "extracted-drift", group: checkGroupOther, run: noFix(checkExtractedDrift)},
	// 2026-12-15 (M36D.PROV): every csrc source registered with its origin
	// and role; fatal, like the drift gates.
	{name: "provenance", group: checkGroupOther, run: noFix(checkProvenance)},
	// 2026-12-15: workflow files parse and trigger only on release tags,
	// seed upload or by hand (an invalid file runs and fails on every push).
	{name: "workflows", group: checkGroupOther, run: noFix(checkWorkflows)},
	// M36E.9 (T14): no shipped executable imports a module excluded from
	// the MVP; fatal.
	{name: "mvp-reachability", group: checkGroupOther, run: noFix(checkMVPReachability)},
	{name: "assurance", group: checkGroupOther, run: noFix(checkAssurance)},
	// UVX-SEC-001: the cryptographic oracle gate is never report-only.  It
	// fails on any vector failure, sanitizer finding, missing binary,
	// unexpected skip, integrity mismatch and on every documented deviation
	// that no owner decision accepts (an open finding is never a pass).
	{name: "oracle-assurance", group: checkGroupOther, run: noFix(checkOracleAssurance)},
	// Not part of the full run: it always reports BLOCKED.
	{name: "pre-release", run: noFix(checkPreRelease)},
	{name: "sbom", group: checkGroupOther, run: noFix(checkSBOM)},
	// MVP-BUILD-01: dist/ is the complete, untampered output of a ./uv
	// build of this exact checkout and target registry (run ./uv build
	// first; a missing or stale dist/ fails).
	{name: "dist", group: checkGroupBuilt, needsBuild: true, run: noFix(runCheckDist)},
}

// checkRequest is a parsed `./uv check` command line.
type checkRequest struct {
	gate  string // one gate by name
	group string // one group of the full run
	fix   bool
}

// parseCheckArgs reads [GATE | --group 1|2] [--fix] [--direct].  --direct is
// accepted as a no-op: check already runs on the host.
func parseCheckArgs(args []string) (checkRequest, error) {
	var r checkRequest
	for i := 0; i < len(args); i++ {
		switch a := args[i]; a {
		case "--fix":
			r.fix = true
		case "--direct":
		case "--group":
			i++
			r.group = argAt(args, i)
			if !knownCheckGroup(r.group) {
				return r, fmt.Errorf("--group needs %s or %s", checkGroupBuilt, checkGroupOther)
			}
		default:
			r.gate = a
		}
	}
	return r, r.oneSelection()
}

// oneSelection rejects a command line that names both a gate and a group.
func (r checkRequest) oneSelection() error {
	if r.gate != "" && r.group != "" {
		return fmt.Errorf("give a gate or --group, not both")
	}
	return nil
}

// argAt returns args[i], or "" past the end.
func argAt(args []string, i int) string {
	if i < len(args) {
		return args[i]
	}
	return ""
}

func knownCheckGroup(g string) bool { return g == checkGroupBuilt || g == checkGroupOther }

// fullRunGates returns the gates of the full run in table order; a non-empty
// group restricts them to that group.
func fullRunGates(group string) []checkGate {
	var out []checkGate
	for _, g := range checkGates {
		if g.group != "" && (group == "" || g.group == group) {
			out = append(out, g)
		}
	}
	return out
}

func checkGateNames() string {
	names := make([]string, len(checkGates))
	for i, g := range checkGates {
		names[i] = g.name
	}
	return strings.Join(names, ", ")
}

// runGates runs every gate, also after a failure, and returns the exit code
// of the last fatal failure.
func runGates(gates []checkGate, fix bool) int {
	code := 0
	for _, g := range gates {
		start := time.Now()
		c := g.run(fix)
		log.Info(tag, fmt.Sprintf("check gate %s: exit %d after %ds", g.name, c, int(time.Since(start).Seconds())))
		switch {
		case c == 0:
		case g.reportOnly != "":
			log.Warn(tag, g.reportOnly)
		default:
			code = c
		}
	}
	if code == 0 {
		log.Info(tag, "Development diagnostics completed; report-only and missing optional checks are not release evidence.")
	}
	return code
}

// runCheck handles: uv check [GATE | --group 1|2] [--fix] [--direct]
// The gates are the rows of checkGates; no argument runs the full run.
// oracle-assurance runs in the dev VM (it builds the vendored liboqs).
func runCheck(args []string) int {
	r, err := parseCheckArgs(args)
	if err != nil {
		log.Fail(tag, "uv check: "+err.Error())
		return 2
	}
	if r.gate == "" {
		return runGates(fullRunGates(r.group), r.fix)
	}
	i := slices.IndexFunc(checkGates, func(g checkGate) bool { return g.name == r.gate })
	if i < 0 {
		log.Fail(tag, fmt.Sprintf("Unknown check gate: %s (available: %s)", r.gate, checkGateNames()))
		return 2
	}
	return checkGates[i].run(r.fix)
}
