// SPDX-License-Identifier: Apache-2.0
package main

import (
	"os"
	"os/exec"
	"path/filepath"
	"strconv"
	"strings"
	"testing"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/buildgate"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/dist"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/repo"
)

// The fault controls of the warning gate on the host: every guest command
// ./uv hands to the VM for a build (the exact strings) runs here with a fake
// cabal that prints a log holding a GHC warning, and must stop at the gate
// before its test or run; with a clean log it must go on to them.  The real
// GHC, the real cabal and the real scripts in the dev VM are the fault
// control `./uv check warning-gate` (scripts/dev/warning-gate-control.sh).

// gateFakeCabal prints the file in FAKE_GATE_LOG on `build` and exits with
// FAKE_GATE_RC, names its test and run calls in its output, answers list-bin
// with FAKE_GATE_BIN, and records every call (one argument per line, closed
// by a -- line) in FAKE_GATE_RECORD.
const gateFakeCabal = `#!/usr/bin/env bash
printf '%s\n' "$@" >> "${FAKE_GATE_RECORD:?}"
echo "--" >> "$FAKE_GATE_RECORD"
case "${1:-}" in
  build) cat "${FAKE_GATE_LOG:?}"; exit "${FAKE_GATE_RC:-0}" ;;
  test)  echo "CABAL-TEST-RAN $*"; exit 0 ;;
  run)   echo "CABAL-RUN-RAN $*"; exit 0 ;;
  list-bin) echo "${FAKE_GATE_BIN:?}"; exit 0 ;;
  *) echo "unexpected cabal call: $*" >&2; exit 99 ;;
esac
`

const (
	gateCleanLog = "[1 of 1] Compiling Main ( app/codegen/Main.hs, Main.o )\nLinking codegen ...\n"
	gateWarnLog  = gateCleanLog + "app/codegen/Main.hs:3:1: warning: [GHC-66111] [-Wunused-imports]\n" +
		"    The qualified import of 'Data.Char' is redundant\n"
)

// gateHarness is a fake cabal, a fake test binary and the directories the
// guest commands under test write to (the guest's /output is a temporary
// directory, so nothing is written outside the test temporary directory).
type gateHarness struct {
	root    string
	bin     string // the fake cabal's directory
	out     string // stands for the guest's /output
	record  string // the fake cabal's record of its calls
	testBin string // the test binary cabal list-bin names
}

func newGateHarness(t *testing.T) *gateHarness {
	t.Helper()
	root, err := repo.Root()
	if err != nil {
		t.Fatal(err)
	}
	dir := t.TempDir()
	h := &gateHarness{root: root, bin: filepath.Join(dir, "bin"), out: filepath.Join(dir, "out"), record: filepath.Join(dir, "calls.txt")}
	for _, d := range []string{h.bin, h.out} {
		if err := os.MkdirAll(d, 0o755); err != nil {
			t.Fatal(err)
		}
	}
	if err := os.WriteFile(filepath.Join(h.bin, "cabal"), []byte(gateFakeCabal), 0o755); err != nil {
		t.Fatal(err)
	}
	h.testBin = filepath.Join(dir, "umbravox-test")
	fakeBin := "#!/usr/bin/env bash\necho \"TEST-BIN-RAN $*\" >> \"${FAKE_GATE_RECORD:?}\"\necho \"--\"\nexit 1\n"
	if err := os.WriteFile(h.testBin, []byte(fakeBin), 0o755); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(h.record, nil, 0o644); err != nil {
		t.Fatal(err)
	}
	return h
}

// env is the fake cabal's environment for a run printing log and exiting rc.
func (h *gateHarness) env(log string, rc int) []string {
	logFile := filepath.Join(filepath.Dir(h.bin), "fake.log")
	if err := os.WriteFile(logFile, []byte(log), 0o644); err != nil {
		panic(err)
	}
	return append(os.Environ(),
		"PATH="+h.bin+":"+os.Getenv("PATH"),
		"FAKE_GATE_RECORD="+h.record,
		"FAKE_GATE_LOG="+logFile,
		"FAKE_GATE_RC="+strconv.Itoa(rc),
		"FAKE_GATE_BIN="+h.testBin,
	)
}

// run runs a guest command (the string ./uv hands to the VM, its /output
// relocated) from the repository root as in the guest, under the VM's own
// bash -o pipefail -c.
func (h *gateHarness) run(t *testing.T, guestCmd, log string, rc int) (int, string) {
	t.Helper()
	cmd := exec.Command("bash", "-o", "pipefail", "-c", strings.ReplaceAll(guestCmd, "/output", h.out))
	cmd.Dir = h.root
	cmd.Env = h.env(log, rc)
	return exitCode(t, cmd)
}

// stageStep puts the gated build step at tools/pkg/buildgate/step.sh inside
// dir, a temporary stand-in for the project root.
func (h *gateHarness) stageStep(t *testing.T, dir string) {
	t.Helper()
	data, err := os.ReadFile(filepath.Join(h.root, buildgate.GuestPath))
	if err != nil {
		t.Fatal(err)
	}
	path := filepath.Join(dir, buildgate.GuestPath)
	if err := os.MkdirAll(filepath.Dir(path), 0o755); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(path, data, 0o755); err != nil {
		t.Fatal(err)
	}
}

// relocatedScript copies a guest script into dir (a temporary stand-in for
// the project root) under its project-relative path, with the guest's /output
// and /work/umbravox relocated into dir, and returns the copy's path.
func (h *gateHarness) relocatedScript(t *testing.T, dir, script string) string {
	t.Helper()
	data, err := os.ReadFile(filepath.Join(h.root, script))
	if err != nil {
		t.Fatal(err)
	}
	text := strings.ReplaceAll(string(data), "/output", filepath.Join(dir, "out"))
	text = strings.ReplaceAll(text, "/work/umbravox", dir)
	scriptCopy := filepath.Join(dir, script)
	if err := os.MkdirAll(filepath.Dir(scriptCopy), 0o755); err != nil {
		t.Fatal(err)
	}
	if err := os.MkdirAll(filepath.Join(dir, "out"), 0o755); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(scriptCopy, []byte(text), 0o755); err != nil {
		t.Fatal(err)
	}
	return scriptCopy
}

// runScript runs a copy of a guest script in a temporary working copy of the
// tree: the script is copied under its project-relative path with the guest's
// /output and /work/umbravox relocated into the copy, the gated build step
// is put at tools/pkg/buildgate/step.sh, and the script runs from the copy
// as it would from the guest's project root.
func (h *gateHarness) runScript(t *testing.T, script, log string, rc int, args ...string) (int, string) {
	t.Helper()
	dir := t.TempDir()
	scriptCopy := h.relocatedScript(t, dir, script)
	h.stageStep(t, dir)
	cmd := exec.Command("bash", append([]string{scriptCopy}, args...)...)
	cmd.Dir = dir
	cmd.Env = h.env(log, rc)
	return exitCode(t, cmd)
}

// exitCode runs cmd and returns its exit status and combined output.
func exitCode(t *testing.T, cmd *exec.Cmd) (int, string) {
	t.Helper()
	out, err := cmd.CombinedOutput()
	if err == nil {
		return 0, string(out)
	}
	if ee, ok := err.(*exec.ExitError); ok {
		return ee.ExitCode(), string(out)
	}
	t.Fatal(err)
	return -1, ""
}

func (h *gateHarness) calls(t *testing.T) string {
	t.Helper()
	data, err := os.ReadFile(h.record)
	if err != nil {
		t.Fatal(err)
	}
	return string(data)
}

// gated is the fault control of one guest command: with a warning in the
// build log it stops at the gate (non-zero, the warning named, nothing after
// the gate ran); with a clean log it goes on (whatever runs after the build
// names itself in the output).
func gated(t *testing.T, h *gateHarness, name, guestCmd, cleanLog, wentOn string) {
	t.Helper()
	if code, out := h.run(t, guestCmd, gateWarnLog, 0); code == 0 {
		t.Errorf("%s: a warning passed the gate: %s", name, out)
	} else if !strings.Contains(out, "1 compiler warning(s)") || !strings.Contains(out, "app/codegen/Main.hs:3:1") {
		t.Errorf("%s: the warning is not named: %s", name, out)
	} else if strings.Contains(out, wentOn) {
		t.Errorf("%s: ran on past the gate: %s", name, out)
	}
	if code, out := h.run(t, guestCmd, gateCleanLog, 0); code != 0 || !strings.Contains(out, wentOn) {
		t.Errorf("%s: a clean build did not go on to %q (code %d): %s", name, wentOn, code, out)
	}
}

func TestTestSuiteCmdIsGated(t *testing.T) {
	h := newGateHarness(t)
	gated(t, h, "./uv test <suite>", testSuiteCmd("core"), gateCleanLog, "CABAL-TEST-RAN test umbravox-test --test-options=core")
}

func TestStrictProfileTestCmdIsGated(t *testing.T) {
	h := newGateHarness(t)
	cmd := strictProfileTestCmd()
	if !strings.Contains(cmd, "'"+dist.StrictBuildLog+"'") {
		t.Errorf("the strict build does not log to %s: %s", dist.StrictBuildLog, cmd)
	}
	gated(t, h, "./uv test secure-mvp-strict", cmd, gateCleanLog, "CABAL-TEST-RAN test umbravox-test --builddir="+dist.StrictProfileBuildDir)
	calls := h.calls(t)
	for _, want := range []string{
		"all\n--enable-tests\n--builddir=" + dist.StrictProfileBuildDir + "\n--constraint=UmbraVox +mvp-profile\n--\n",
	} {
		if !strings.Contains(calls, want) {
			t.Errorf("the strict build was not called with %q: %s", want, calls)
		}
	}
}

func TestTestAllCmdIsGated(t *testing.T) {
	h := newGateHarness(t)
	gated(t, h, "./uv test all", testAllCmd(), gateCleanLog, "CABAL-TEST-RAN test umbravox-test --test-options=core")
}

func TestVerifyCmdIsGated(t *testing.T) {
	h := newGateHarness(t)
	gated(t, h, "./uv verify", verifyCmd(), gateCleanLog, "CABAL-RUN-RAN run fstar-verify")
}

func TestAllCmdIsGated(t *testing.T) {
	h := newGateHarness(t)
	gated(t, h, "./uv", allCmd(), gateCleanLog, "CABAL-TEST-RAN test umbravox-test --test-options=required")
}

func TestEvidenceFullCmdIsGated(t *testing.T) {
	h := newGateHarness(t)
	gated(t, h, "./uv evidence --full", evidenceFullCmd(), gateCleanLog, "CABAL-RUN-RAN run fstar-verify")
}

func TestComplexityCmdIsGated(t *testing.T) {
	h := newGateHarness(t)
	gated(t, h, "./uv check complexity", complexityCmd(), gateCleanLog, "CABAL-RUN-RAN run check-complexity")
}

func TestGeneratedDriftCmdIsGated(t *testing.T) {
	h := newGateHarness(t)
	// A compile that cabal run would do itself is outside the gate: the
	// command builds through the step first and then runs.
	cmd := generatedDriftCmd()
	if strings.HasPrefix(cmd, "cabal run") {
		t.Errorf("generated-drift still starts with cabal run: %s", cmd)
	}
	gated(t, h, "./uv check generated-drift", cmd, gateCleanLog, "CABAL-RUN-RAN run -v0 codegen -- --check")
}

// ./uv build compiles codegen itself before the gated build (cabal run
// codegen regenerates the generated files): that build is gated too, so a
// warning in app/codegen fails the build before codegen runs and before the
// main build could find the module up to date.
func TestBuildCodegenStepIsGated(t *testing.T) {
	h := newGateHarness(t)
	cmd := "set -euo pipefail\n" + codegenStepCmd() + "\n" + cabalBuildStep
	if code, out := h.run(t, cmd, gateWarnLog, 0); code != 1 {
		t.Errorf("a warning in the codegen build exited %d, want 1: %s", code, out)
	} else if !strings.Contains(out, "1 compiler warning(s)") || strings.Contains(out, "CABAL-RUN-RAN") {
		t.Errorf("codegen ran or the warning is not named: %s", out)
	}
	calls := h.calls(t)
	if !strings.HasPrefix(calls, "build\ncodegen\n--enable-tests\n--\n") || strings.Count(calls, "build\n") != 1 {
		t.Errorf("the build went past the gated codegen step: %s", calls)
	}
	if code, out := h.run(t, cmd, gateCleanLog, 0); code != 0 || !strings.Contains(out, "CABAL-RUN-RAN run codegen") {
		t.Errorf("a clean tree did not reach cabal run codegen (code %d): %s", code, out)
	}
}

// The default ./uv test builds through the gated step in scripts/test-shards.sh:
// a warning fails the job before any shard is listed or run.
func TestTestShardsScriptWarningStopsBeforeAnyShard(t *testing.T) {
	h := newGateHarness(t)
	code, out := h.runScript(t, "scripts/test-shards.sh", gateWarnLog, 0, "nonce1")
	if code != 3 || !strings.Contains(out, "SHARD-BUILD failed") || !strings.Contains(out, "1 compiler warning(s)") {
		t.Errorf("warning: code %d, want 3 with the gate's report: %s", code, out)
	}
	if strings.Contains(out, "SHARD-BUILD ok") || strings.Contains(h.calls(t), "list-bin") || strings.Contains(h.calls(t), "TEST-BIN-RAN") {
		t.Errorf("a shard path ran past the gate: %s\n%s", out, h.calls(t))
	}
}

// With a clean build the shards start: the test binary is asked for the shards.
func TestTestShardsScriptCleanBuildReachesTheShards(t *testing.T) {
	h := newGateHarness(t)
	code, out := h.runScript(t, "scripts/test-shards.sh", gateCleanLog, 0, "nonce2")
	if code == 0 || !strings.Contains(out, "SHARD-BUILD ok") || !strings.Contains(h.calls(t), "TEST-BIN-RAN check-shards") {
		t.Errorf("clean: the shards did not start (code %d): %s", code, out)
	}
}

// The fast suite runner builds through the gated step as well.
func TestSuitesScriptIsGated(t *testing.T) {
	h := newGateHarness(t)
	code, out := h.runScript(t, "scripts/dev/suites.sh", gateWarnLog, 0, "core")
	if code != 3 || !strings.Contains(out, "SUITES-BUILD failed") || !strings.Contains(out, "1 compiler warning(s)") {
		t.Errorf("warning: code %d, want 3 with the gate's report: %s", code, out)
	}
	if strings.Contains(h.calls(t), "list-bin") || strings.Contains(h.calls(t), "TEST-BIN-RAN") {
		t.Errorf("a suite ran past the gate: %s", h.calls(t))
	}
	code, out = h.runScript(t, "scripts/dev/suites.sh", gateCleanLog, 0, "core")
	if code == 0 || !strings.Contains(out, "SUITE core rc=1") {
		t.Errorf("clean: the suite did not run (code %d): %s", code, out)
	}
}

// The control's verdict: only a log that ends with the PASS line counts.
func TestWarningGateResult(t *testing.T) {
	dir := t.TempDir()
	if _, err := warningGateResult(filepath.Join(dir, "absent.log")); err == nil {
		t.Error("a missing log passed")
	}
	if _, err := warningGateResult(dir); err == nil {
		t.Error("an unreadable log passed")
	}
	for name, c := range map[string]struct {
		text string
		ok   bool
	}{
		"empty":     {"", false},
		"fail":      {"WG x\nWARNING-GATE-CONTROL FAIL (dev)\n", false},
		"cut short": {"WARNING-GATE-CONTROL PASS (dev)\nmore\n", false},
		"pass":      {"WG x\nWARNING-GATE-CONTROL PASS (dev)\n", true},
	} {
		path := filepath.Join(dir, "vm.log")
		if err := os.WriteFile(path, []byte(c.text), 0o644); err != nil {
			t.Fatal(err)
		}
		if _, err := warningGateResult(path); (err == nil) != c.ok {
			t.Errorf("%s: err=%v", name, err)
		}
	}
}
