// SPDX-License-Identifier: Apache-2.0

package buildgate

import (
	"os"
	"os/exec"
	"path/filepath"
	"strconv"
	"strings"
	"testing"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/repo"
)

// fakeCabal is a cabal that prints the text of the file in env FAKE_CABAL_LOG
// on `build` and exits with FAKE_CABAL_RC, answers test and run with a line
// naming the call, and records every argument vector of every call, one
// argument per line and each call closed by a "--" line, in the file named by
// FAKE_CABAL_RECORD.
const fakeCabal = `#!/usr/bin/env bash
printf '%s\n' "$@" >> "${FAKE_CABAL_RECORD:?}"
echo "--" >> "$FAKE_CABAL_RECORD"
case "${1:-}" in
  build) cat "${FAKE_CABAL_LOG:?}"; exit "${FAKE_CABAL_RC:-0}" ;;
  test)  echo "CABAL-TEST-RAN $*"; exit 0 ;;
  run)   echo "CABAL-RUN-RAN $*"; exit 0 ;;
  list-bin) echo "${FAKE_CABAL_BIN:?}"; exit 0 ;;
  *) echo "unexpected cabal call: $*" >&2; exit 99 ;;
esac
`

// harness is a fake cabal and the directories the guest commands under test
// write to, relocated under a temporary directory: the guest /output becomes
// out, so nothing is written outside the project's test temporary directory.
type harness struct {
	root   string // the repository root (the guest's project root)
	out    string // stands for the guest's /output
	record string // the fake cabal's record of its calls
}

// newHarness installs the fake cabal in a temporary bin directory and an
// empty output directory.
func newHarness(t *testing.T) *harness {
	t.Helper()
	root, err := repo.Root()
	if err != nil {
		t.Fatal(err)
	}
	dir := t.TempDir()
	bin := filepath.Join(dir, "bin")
	out := filepath.Join(dir, "out")
	if err := os.MkdirAll(bin, 0o755); err != nil {
		t.Fatal(err)
	}
	if err := os.MkdirAll(out, 0o755); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(filepath.Join(bin, "cabal"), []byte(fakeCabal), 0o755); err != nil {
		t.Fatal(err)
	}
	h := &harness{root: root, out: out, record: filepath.Join(dir, "calls.txt")}
	if err := os.WriteFile(h.record, nil, 0o644); err != nil {
		t.Fatal(err)
	}
	return h
}

// run runs a guest command (the string ./uv hands to the VM, with /output
// relocated) with the fake cabal printing log and exiting rc, from the
// repository root as in the guest, under the VM's own bash -o pipefail -c.
func (h *harness) run(t *testing.T, guestCmd, log string, rc int) (int, string) {
	t.Helper()
	logFile := filepath.Join(t.TempDir(), "fake.log")
	if err := os.WriteFile(logFile, []byte(log), 0o644); err != nil {
		t.Fatal(err)
	}
	bin := filepath.Join(filepath.Dir(h.out), "bin")
	cmd := exec.Command("bash", "-o", "pipefail", "-c", strings.ReplaceAll(guestCmd, "/output", h.out))
	cmd.Dir = h.root
	cmd.Env = append(os.Environ(),
		"PATH="+bin+":"+os.Getenv("PATH"),
		"FAKE_CABAL_RECORD="+h.record,
		"FAKE_CABAL_LOG="+logFile,
		"FAKE_CABAL_RC="+strconv.Itoa(rc),
		"FAKE_CABAL_BIN="+h.fakeTestBin(t),
	)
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

// fakeTestBin is the test binary cabal list-bin names: it records that it
// ran and fails, so a script that reaches it stops there.
func (h *harness) fakeTestBin(t *testing.T) string {
	t.Helper()
	path := filepath.Join(t.TempDir(), "umbravox-test")
	script := "#!/usr/bin/env bash\necho \"TEST-BIN-RAN $*\" >> \"${FAKE_CABAL_RECORD:?}\"\necho \"--\"\nexit 1\n"
	if err := os.WriteFile(path, []byte(script), 0o755); err != nil {
		t.Fatal(err)
	}
	return path
}

// calls is the fake cabal's record.
func (h *harness) calls(t *testing.T) string {
	t.Helper()
	data, err := os.ReadFile(h.record)
	if err != nil {
		t.Fatal(err)
	}
	return string(data)
}

const (
	cleanBuild = "[1 of 1] Compiling Main ( app/codegen/Main.hs, Main.o )\n" +
		"Linking /work/umbravox/dist-newstyle/build/x86_64-linux/ghc-9.10.1/UmbraVox-0.7.0/x/codegen/build/codegen/codegen ...\n"
	warnLine = "app/codegen/Main.hs:3:1: warning: [GHC-66111] [-Wunused-imports]\n" +
		"    The qualified import of 'Data.Char' is redundant\n"
)

// A clean build passes, keeps the whole log at LOG and prints its tail.
func TestStepCleanPasses(t *testing.T) {
	h := newHarness(t)
	log := filepath.Join(h.out, "cabal-build.log")
	code, out := h.run(t, Step(log, "all", "--enable-tests"), cleanBuild, 0)
	if code != 0 {
		t.Fatalf("clean build failed (%d): %s", code, out)
	}
	data, err := os.ReadFile(log)
	if err != nil || !strings.Contains(string(data), "Compiling Main") {
		t.Fatalf("the full log is not at %s: %v %s", log, err, data)
	}
	if !strings.Contains(out, "Linking") {
		t.Fatalf("the tail of the log is not printed: %s", out)
	}
}

// A GHC warning in a compiled module fails the step with 1 and is reported
// with its location, from the log.
func TestStepWarningFails(t *testing.T) {
	h := newHarness(t)
	code, out := h.run(t, Step("/output/cabal-build.log", "all", "--enable-tests"), cleanBuild+warnLine, 0)
	if code != 1 {
		t.Fatalf("a build with a warning exited %d: %s", code, out)
	}
	for _, want := range []string{"1 compiler warning(s)", "app/codegen/Main.hs:3:1", "warning: [GHC-66111]"} {
		if !strings.Contains(out, want) {
			t.Errorf("the report lacks %q: %s", want, out)
		}
	}
}

// A failed build keeps cabal's own exit status.
func TestStepErrorKeepsCabalStatus(t *testing.T) {
	h := newHarness(t)
	code, out := h.run(t, Step("/output/cabal-build.log", "all", "--enable-tests"),
		"src/A.hs:1:1: error: [GHC-88464]\n    Variable not in scope\n", 7)
	if code != 7 || !strings.Contains(out, "cabal build failed (exit 7)") {
		t.Fatalf("error build: code %d: %s", code, out)
	}
}

// The arguments reach cabal verbatim, one shell word each (a constraint with
// a space is one argument); nothing else is added and nothing is read from
// the environment.
func TestStepPassesArgumentsVerbatim(t *testing.T) {
	h := newHarness(t)
	cmd := All("/output/cabal-build.log", "--builddir=dist-newstyle/mvp-profile", "--constraint=UmbraVox +mvp-profile")
	if code, out := h.run(t, cmd, cleanBuild, 0); code != 0 {
		t.Fatalf("clean build failed (%d): %s", code, out)
	}
	if code, out := h.run(t, Component("/output/x.log", "codegen"), cleanBuild, 0); code != 0 {
		t.Fatalf("clean component build failed (%d): %s", code, out)
	}
	want := "build\nall\n--enable-tests\n--builddir=dist-newstyle/mvp-profile\n--constraint=UmbraVox +mvp-profile\n--\n" +
		"build\ncodegen\n--enable-tests\n--\n"
	if got := h.calls(t); got != want {
		t.Fatalf("cabal was called as:\n%s\nwant:\n%s", got, want)
	}
}

// A step without a log or without cabal arguments is a usage error, never a
// build that could pass.
func TestStepRefusesMissingArguments(t *testing.T) {
	h := newHarness(t)
	for _, guest := range []string{"bash " + GuestPath + " /output/cabal-build.log", "bash " + GuestPath} {
		if code, out := h.run(t, guest, cleanBuild, 0); code != 2 {
			t.Fatalf("%q exited %d, want 2: %s", guest, code, out)
		}
	}
	if h.calls(t) != "" {
		t.Fatalf("cabal ran without arguments: %s", h.calls(t))
	}
}

// The guest scripts that build call the step file: nothing else may compile
// Haskell on their paths.
func TestGuestScriptsBuildThroughTheStep(t *testing.T) {
	h := newHarness(t)
	for _, script := range []string{"scripts/test-shards.sh", "scripts/dev/suites.sh"} {
		data, err := os.ReadFile(filepath.Join(h.root, script))
		if err != nil {
			t.Fatal(err)
		}
		if !strings.Contains(string(data), "bash "+GuestPath+" ") {
			t.Errorf("%s does not build through %s", script, GuestPath)
		}
		if strings.Contains(string(data), "\ncabal build ") {
			t.Errorf("%s still calls cabal build itself", script)
		}
	}
}

// A build that did not run or left no log is red, never a pass.
func TestStepFailsClosedWithoutLog(t *testing.T) {
	h := newHarness(t)
	for name, c := range map[string]struct{ log, output string }{
		"empty output":          {"/output/cabal-build.log", ""},
		"log cannot be written": {"/output/absent/cabal-build.log", cleanBuild},
		"log is not a file":     {"/dev/null", cleanBuild},
	} {
		if code, out := h.run(t, All(c.log), c.output, 0); code == 0 {
			t.Errorf("%s passed: %s", name, out)
		}
	}
}

// After a warning, also in a build that then failed, the warned module's
// objects and cabal's up-to-date record are gone from the named build
// directory, so the next build compiles it and warns again; the rest stays.
func TestStepForgetsWarnedModules(t *testing.T) {
	gone := []string{"x/codegen/build/Main.o", "x/codegen/build/Main.hi", "cache/build"}
	kept := []string{"build/Other.o", "build/Other.hi", "cache/config"}
	for _, rc := range []int{0, 1} {
		h := newHarness(t)
		dir := t.TempDir()
		pkg := filepath.Join(dir, "build", "arch", "ghc", "pkg")
		writeCached(t, pkg, append(append([]string{}, gone...), kept...))
		if code, out := h.run(t, All("/output/b.log", "--builddir="+dir), cleanBuild+warnLine, rc); code == 0 {
			t.Fatalf("rc %d: passed: %s", rc, out)
		}
		checkForgotten(t, pkg, rc, gone, kept)
	}
}

func writeCached(t *testing.T, pkg string, files []string) {
	t.Helper()
	for _, f := range files {
		p := filepath.Join(pkg, f)
		if err := os.MkdirAll(filepath.Dir(p), 0o755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(p, []byte("x"), 0o644); err != nil {
			t.Fatal(err)
		}
	}
}

func checkForgotten(t *testing.T, pkg string, rc int, gone, kept []string) {
	t.Helper()
	for _, f := range gone {
		if _, err := os.Stat(filepath.Join(pkg, f)); !os.IsNotExist(err) {
			t.Errorf("rc %d: %s is still cached", rc, f)
		}
	}
	for _, f := range kept {
		if _, err := os.Stat(filepath.Join(pkg, f)); err != nil {
			t.Errorf("rc %d: %s was deleted", rc, f)
		}
	}
}
