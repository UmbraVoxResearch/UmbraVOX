// SPDX-License-Identifier: Apache-2.0
package dist

import (
	"os"
	"os/exec"
	"path/filepath"
	"strconv"
	"strings"
	"testing"
)

// reproStepResult is what a run of the second-build guest step left behind.
type reproStepResult struct {
	code     int
	out      string
	buildDir bool   // the fresh build directory still exists
	log      string // the second build's cabal log
	staged   string // arguments the packaging script received
	stageDir string // the guest's /output in this run
}

// stageStep puts the gated build step (tools/pkg/buildgate/step.sh, the file
// the guest commands run from the project root) into the temporary working
// copy dir, under its project-relative path.
func stageStep(t *testing.T, dir string) {
	t.Helper()
	data, err := os.ReadFile(filepath.Join("..", "buildgate", "step.sh"))
	if err != nil {
		t.Fatal(err)
	}
	path := filepath.Join(dir, "tools", "pkg", "buildgate", "step.sh")
	if err := os.MkdirAll(filepath.Dir(path), 0o755); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(path, data, 0o755); err != nil {
		t.Fatal(err)
	}
}

// runReproStep runs reproGuestSteps in a temporary working copy with a
// fake cabal (prints a cold build log, exits cabalRC), a fake df (always
// freeMB free) and a fake packaging script that records its arguments.
func runReproStep(t *testing.T, preexisting bool, cabalRC, freeMB int) reproStepResult {
	t.Helper()
	dir := t.TempDir()
	bin := filepath.Join(dir, "bin")
	for _, d := range []string{bin, filepath.Join(dir, "scripts"), filepath.Join(dir, "cache")} {
		if err := os.MkdirAll(d, 0o755); err != nil {
			t.Fatal(err)
		}
	}
	stageStep(t, dir)
	writeReproFakes(t, dir, bin, cabalRC, freeMB)
	buildDir := ReproBuildDir("tok")
	if preexisting {
		if err := os.MkdirAll(filepath.Join(dir, buildDir), 0o755); err != nil {
			t.Fatal(err)
		}
	}
	step, err := ReproGuestSteps("tok", buildDir, testSource, mustRegistry(t, testRegistry), 1797626067, "v0.7.0")
	if err != nil {
		t.Fatal(err)
	}
	step = strings.ReplaceAll(step, "/output", dir)
	step = strings.ReplaceAll(step, "/cache", filepath.Join(dir, "cache"))
	cmd := exec.Command("bash", "-c", step)
	cmd.Dir = dir
	cmd.Env = append(os.Environ(), "PATH="+bin+":"+os.Getenv("PATH"))
	out, err := cmd.CombinedOutput()
	res := reproStepResult{out: string(out), stageDir: strings.Replace(ReproStageGuestDir, "/output", dir, 1)}
	if err != nil {
		ee, ok := err.(*exec.ExitError)
		if !ok {
			t.Fatal(err)
		}
		res.code = ee.ExitCode()
	}
	readReproOutputs(dir, buildDir, &res)
	return res
}

// writeReproFakes writes the fake cabal, df and packaging script.
func writeReproFakes(t *testing.T, dir, bin string, cabalRC, freeMB int) {
	t.Helper()
	const cold = "Building library for UmbraVox-0.7.0...\n[  1 of 203] Compiling UmbraVox.Version ( src/UmbraVox/Version.hs, b/UmbraVox/Version.o )\n" +
		"Building executable 'umbravox-headless' for UmbraVox-0.7.0...\nBuilding executable 'umbravox' for UmbraVox-0.7.0...\n"
	write := func(p, s string) {
		if err := os.WriteFile(p, []byte(s), 0o755); err != nil {
			t.Fatal(err)
		}
	}
	write(filepath.Join(dir, "cold.log"), cold)
	write(filepath.Join(bin, "cabal"), "#!/usr/bin/env bash\ncat '"+filepath.Join(dir, "cold.log")+"'\nargs=(\"$@\")\nfor a in \"${args[@]}\"; do case \"$a\" in --builddir=*) mkdir -p \"${a#--builddir=}\";; esac; done\nexit "+strconv.Itoa(cabalRC)+"\n")
	write(filepath.Join(bin, "df"), "#!/usr/bin/env bash\necho Avail\necho "+strconv.Itoa(freeMB)+"\n")
	write(filepath.Join(dir, "scripts", "dist-package-linux.sh"), "#!/usr/bin/env bash\necho \"$*\" > '"+filepath.Join(dir, "packaging-args.txt")+"'\nmkdir -p \"$5/linux-x86_64\"\n")
}

// readReproOutputs records what the step left behind.
func readReproOutputs(dir, buildDir string, res *reproStepResult) {
	_, statErr := os.Stat(filepath.Join(dir, buildDir))
	res.buildDir = statErr == nil
	if data, err := os.ReadFile(filepath.Join(dir, ReproBuildLog)); err == nil {
		res.log = string(data)
	}
	if data, err := os.ReadFile(filepath.Join(dir, "packaging-args.txt")); err == nil {
		res.staged = strings.TrimSpace(string(data))
	}
}

// The positive control: a clean second build runs cabal in the fresh
// directory, packages with the same script and removes the directory.
func TestReproStepCleanBuild(t *testing.T) {
	r := runReproStep(t, false, 0, 4000)
	if r.code != 0 {
		t.Fatalf("clean second build failed (%d): %s", r.code, r.out)
	}
	if !strings.Contains(r.log, "Building library for UmbraVox") || !strings.Contains(r.log, "Compiling UmbraVox.Version") {
		t.Fatalf("cabal log not kept: %q", r.log)
	}
	if r.buildDir {
		t.Fatal("the second build's directory was left on the cache disk")
	}
	want := "tok 1797626067 v0.7.0 " + ReproBuildDir("tok") + " " + r.stageDir +
		" --commit " + testCommit + " --tree " + testTree + " --dirty 0 --dirty-digest  --commit-time " +
		strconv.FormatInt(testSource.CommitTime, 10) + " --registry-revision t1 --registry-sha256 " + mustRegistry(t, testRegistry).SHA256
	if r.staged != want {
		t.Fatalf("packaging got %q, want %q", r.staged, want)
	}
}

// Fault controls: an existing build directory, a failing build and a full
// cache disk each stop the step before anything can pass for a second build.
func TestReproStepRefuses(t *testing.T) {
	cases := map[string]struct {
		pre bool
		rc  int
		mb  int
		in  string
	}{
		"existing build directory": {pre: true, rc: 0, mb: 4000, in: "fresh build directory"},
		"cabal failed":             {pre: false, rc: 1, mb: 4000, in: "cabal build failed (exit 1)"},
		"cache disk full":          {pre: false, rc: 0, mb: 100, in: "free"},
	}
	for name, c := range cases {
		r := runReproStep(t, c.pre, c.rc, c.mb)
		checkReproRefused(t, name, r, c.pre, c.in)
	}
	// A pre-existing directory is refused before cabal runs and is not removed.
	if r := runReproStep(t, true, 0, 4000); !r.buildDir || r.log != "" {
		t.Errorf("existing directory: cabal ran (log %q) or directory removed", r.log)
	}
}

func checkReproRefused(t *testing.T, name string, r reproStepResult, pre bool, reason string) {
	t.Helper()
	if r.code == 0 {
		t.Errorf("%s: passed: %s", name, r.out)
	}
	if !strings.Contains(r.out, reason) {
		t.Errorf("%s: reason %q not reported: %s", name, reason, r.out)
	}
	if !pre && r.staged != "" {
		t.Errorf("%s: packaging ran", name)
	}
	if !pre && r.buildDir {
		t.Errorf("%s: build directory left behind", name)
	}
}

func TestReproBuildDir(t *testing.T) {
	if got := ReproBuildDir("ab12"); got != "dist-newstyle/mvp-profile-repro-ab12" {
		t.Fatalf("build dir %q", got)
	}
	if ReproBuildDir("ab12") == StrictProfileBuildDir || ReproBuildDir("ab12") == "dist-newstyle" {
		t.Fatal("the second build shares a build directory with the first")
	}
}

// The packaging step carries the build's identity to the guest as plain
// shell words: a dirty source passes its digest, a clean one an empty word
// (quoted, so the shell keeps it one argument), and an identity that is
// not a plain word is refused before any command is built.
func TestPackagingStep(t *testing.T) {
	reg := mustRegistry(t, testRegistry)
	step, err := PackagingStep("tok", "/output/dist-stage", 1797626067, testVersion, StrictProfileBuildDir, testSource, reg)
	if err != nil {
		t.Fatal(err)
	}
	for _, want := range []string{
		"bash scripts/dist-package-linux.sh tok 1797626067 v0.7.0 " + StrictProfileBuildDir + " /output/dist-stage --commit " + testCommit,
		" --tree " + testTree + " --dirty 0 --dirty-digest '' --commit-time " + strconv.FormatInt(testSource.CommitTime, 10) + " ",
	} {
		if !strings.Contains(step, want) {
			t.Errorf("step lacks %q: %s", want, step)
		}
	}
	if !strings.HasSuffix(step, " --registry-revision t1 --registry-sha256 "+reg.SHA256) {
		t.Errorf("step does not end with the registry: %s", step)
	}
	checkDirtyPackagingStep(t, reg)
	checkPackagingStepRefusals(t, reg)
}

func checkDirtyPackagingStep(t *testing.T, reg *Registry) {
	t.Helper()
	dirty := testSource
	dirty.Dirty, dirty.DirtyDigest = true, strings.Repeat("d", 64)
	dstep, err := PackagingStep("tok", "/output/dist-stage", 1797626067, testVersion, StrictProfileBuildDir, dirty, reg)
	if err != nil {
		t.Fatal(err)
	}
	if !strings.Contains(dstep, " --dirty 1 --dirty-digest "+dirty.DirtyDigest+" ") || strings.Contains(dstep, "''") {
		t.Errorf("dirty source not passed with its digest: %s", dstep)
	}
}

func checkPackagingStepRefusals(t *testing.T, reg *Registry) {
	t.Helper()
	for name, bad := range map[string]func(Source, *Registry) (string, error){
		"version with a space": func(s Source, r *Registry) (string, error) {
			return PackagingStep("tok", "/output/dist-stage", 1, "v0.7.0 x", StrictProfileBuildDir, s, r)
		},
		"commit that the shell would expand": func(s Source, r *Registry) (string, error) {
			s.Commit = "$(id)"
			return PackagingStep("tok", "/output/dist-stage", 1, testVersion, StrictProfileBuildDir, s, r)
		},
		"token with a quote": func(s Source, r *Registry) (string, error) {
			return PackagingStep("ab'c", "/output/dist-stage", 1, testVersion, StrictProfileBuildDir, s, r)
		},
		"registry revision with a semicolon": func(s Source, r *Registry) (string, error) {
			c := *r
			c.Revision = "t1;id"
			return PackagingStep("tok", "/output/dist-stage", 1, testVersion, StrictProfileBuildDir, s, &c)
		},
		"build directory with a newline": func(s Source, r *Registry) (string, error) {
			return PackagingStep("tok", "/output/dist-stage", 1, testVersion, "dist-newstyle/x\ny", s, r)
		},
	} {
		if step, err := bad(testSource, reg); err == nil {
			t.Errorf("%s: built %q", name, step)
		}
	}
}

// runStrictStep runs StrictBuildStep with a fake cabal that prints log and
// exits rc, the guest /output redirected to a temporary directory.
func runStrictStep(t *testing.T, log string, rc int) (int, string) {
	t.Helper()
	dir := t.TempDir()
	bin := filepath.Join(dir, "bin")
	if err := os.MkdirAll(bin, 0o755); err != nil {
		t.Fatal(err)
	}
	logFile := filepath.Join(dir, "fake.log")
	if err := os.WriteFile(logFile, []byte(log), 0o644); err != nil {
		t.Fatal(err)
	}
	fake := "#!/usr/bin/env bash\ncat " + logFile + "\nexit " + strconv.Itoa(rc) + "\n"
	if err := os.WriteFile(filepath.Join(bin, "cabal"), []byte(fake), 0o755); err != nil {
		t.Fatal(err)
	}
	step := "set -euo pipefail\n" + strings.ReplaceAll(StrictBuildStep(StrictProfileBuildDir, "/output/strict.log"), "/output", dir)
	stageStep(t, dir)
	cmd := exec.Command("bash", "-c", step)
	cmd.Dir = dir
	cmd.Env = append(os.Environ(), "PATH="+bin+":"+os.Getenv("PATH"))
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

// The strict step is the gated build step with the strict constraint, its
// own build directory and log (one shell word each), and the zero-warning
// rule of the normal build.
func TestStrictBuildStep(t *testing.T) {
	step := StrictBuildStep(StrictProfileBuildDir, "/output/strict.log")
	if step != "bash tools/pkg/buildgate/step.sh '/output/strict.log' 'all' '--enable-tests' "+
		"'--builddir=dist-newstyle/mvp-profile' '--constraint=UmbraVox +mvp-profile'" {
		t.Errorf("unexpected strict step: %s", step)
	}
	other := StrictBuildStep("dist-newstyle/mvp-profile-repro-tok", "/output/cabal-build-repro.log")
	if !strings.Contains(other, "'--builddir=dist-newstyle/mvp-profile-repro-tok' '--constraint=UmbraVox +mvp-profile'") ||
		!strings.Contains(other, "'/output/cabal-build-repro.log'") ||
		strings.Contains(other, StrictProfileBuildDir+" ") {
		t.Errorf("second build step does not use its own directory and log: %s", other)
	}
	checkStrictStepRuns(t)
}

// checkStrictStepRuns runs the step with fake builds.
func checkStrictStepRuns(t *testing.T) {
	t.Helper()
	const built = "[  1 of 203] Compiling UmbraVox.Version ( src/UmbraVox/Version.hs, b/UmbraVox/Version.o )\nBuilding executable 'umbravox' for UmbraVox-0.7.0...\n"
	if code, out := runStrictStep(t, built, 0); code != 0 {
		t.Fatalf("clean strict build failed (%d): %s", code, out)
	}
	warn := built + "src/A.hs:3:1: warning: [GHC-66111] [-Wunused-imports]\n"
	if code, out := runStrictStep(t, warn, 0); code == 0 || !strings.Contains(out, "1 compiler warning(s)") {
		t.Fatalf("a strict build with a warning passed (code %d): %s", code, out)
	}
	if code, out := runStrictStep(t, "src/A.hs:1:1: error: [GHC-88464]\n", 1); code != 1 || !strings.Contains(out, "cabal build failed (exit 1)") {
		t.Fatalf("failed strict build: code %d: %s", code, out)
	}
}
