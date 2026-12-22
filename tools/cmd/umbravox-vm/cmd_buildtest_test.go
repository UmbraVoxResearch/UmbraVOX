// SPDX-License-Identifier: Apache-2.0
package main

import (
	"os"
	"os/exec"
	"path/filepath"
	"strings"
	"testing"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/repo"
)

// runBuildStep runs cabalBuildStep with a fake cabal that prints log and
// exits with rc, /output redirected to a temporary directory, from the
// repository root as in the guest.
func runBuildStep(t *testing.T, log string, rc int) (int, string) {
	t.Helper()
	root, err := repo.Root()
	if err != nil {
		t.Fatal(err)
	}
	dir := t.TempDir()
	bin := filepath.Join(dir, "bin")
	if err := os.MkdirAll(bin, 0o755); err != nil {
		t.Fatal(err)
	}
	logFile := filepath.Join(dir, "fake.log")
	if err := os.WriteFile(logFile, []byte(log), 0o644); err != nil {
		t.Fatal(err)
	}
	fake := "#!/usr/bin/env bash\ncat " + logFile + "\nexit " + string(rune('0'+rc)) + "\n"
	if err := os.WriteFile(filepath.Join(bin, "cabal"), []byte(fake), 0o755); err != nil {
		t.Fatal(err)
	}
	step := "set -euo pipefail\n" + strings.ReplaceAll(cabalBuildStep, "/output", dir)
	cmd := exec.Command("bash", "-c", step)
	cmd.Dir = root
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

func TestCabalBuildStepCleanPasses(t *testing.T) {
	code, out := runBuildStep(t, "[1 of 1] Compiling A ( A.hs, A.o )\nLinking ...\n", 0)
	if code != 0 {
		t.Fatalf("clean build failed (%d): %s", code, out)
	}
}

func TestCabalBuildStepWarningFails(t *testing.T) {
	log := "[1 of 1] Compiling A ( A.hs, A.o )\n" +
		"src/A.hs:3:1: warning: [GHC-66111] [-Wunused-imports]\n" +
		"    The import of 'Data.List' is redundant\n"
	code, out := runBuildStep(t, log, 0)
	if code == 0 {
		t.Fatalf("a build with a warning passed: %s", out)
	}
	if !strings.Contains(out, "1 compiler warning(s)") || !strings.Contains(out, "src/A.hs:3:1") {
		t.Fatalf("the warning is not reported: %s", out)
	}
}

func TestCabalBuildStepErrorKeepsCabalStatus(t *testing.T) {
	code, out := runBuildStep(t, "src/A.hs:1:1: error: [GHC-88464]\n    Variable not in scope\n", 1)
	if code != 1 || !strings.Contains(out, "cabal build failed (exit 1)") {
		t.Fatalf("error build: code %d: %s", code, out)
	}
}
