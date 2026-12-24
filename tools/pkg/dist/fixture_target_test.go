// SPDX-License-Identifier: Apache-2.0
package dist

import (
	"encoding/json"
	"os"
	"path/filepath"
	"strings"
	"sync"
	"testing"
)

// UAT-33 and MVP-BUILD-01: a registry with one more required target, and two
// builds of one checkout.

const addedTarget = `{"id": "added-x86_64", "os": "linux", "arch": "x86_64", "abi": "glibc",
     "profile": "strict", "package": "tar.gz",
     "artifact": "umbravox-{version}-added-x86_64-strict.tar.gz",
     "builder": "dev-vm-linux-x86_64", "roles": ["client-tui"],
     "smoke": "s", "support": "required", "status": "development"},
    `

func twoTargetRegistry(t *testing.T) *Registry {
	t.Helper()
	at := `{"id": "browser"`
	return mustRegistry(t, strings.Replace(testRegistry, at, addedTarget+at, 1))
}

// stageTarget stages the good package and record of one target of reg.
func stageTarget(t *testing.T, stage, token string, reg *Registry, tg Target) {
	t.Helper()
	root := tg.RootDir(testVersion)
	bind := bindingOf(testVersion, tg, testSource, reg)
	name := tg.ArtifactName(testVersion)
	writeArchive(t, filepath.Join(stage, tg.ID, name), goodEntriesFor(t, bind, root))
	_, ref := provenanceFixtureFor(t, bind, root)
	sf := StageFile{
		RunToken: token, Target: tg.ID, Artifact: name, Version: testVersion, Profile: "strict",
		VersionLine: "umbravox v0.7.0 profile=strict build=standard",
		Smoke:       "PASS", SmokeChecks: []string{"version"},
		Toolchain: map[string]string{"ghc": "9"},
		Hardening: map[string]ELFHardening{
			"libexec/umbravox":          {RELRO: RelroFull, NX: true},
			"libexec/umbravox-headless": {RELRO: RelroFull, NX: true},
		},
		Provenance: &ref,
	}
	data, err := json.Marshal(sf)
	if err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(filepath.Join(stage, tg.ID, "stage.json"), data, 0o644); err != nil {
		t.Fatal(err)
	}
}

// A target added to the registry is required of every build: without its
// package the stage is refused and dist/ of the old output does not verify.
func TestAddedTargetIsRequired(t *testing.T) {
	reg := twoTargetRegistry(t)
	required := reg.Required()
	if len(required) != 2 {
		t.Fatalf("required targets: %v", required)
	}
	stage := t.TempDir()
	stageTarget(t, stage, "tok", reg, required[0])
	_, err := ValidateStage(stage, reg, "tok", testVersion, testSource)
	if err == nil || !strings.Contains(err.Error(), "added-x86_64") {
		t.Fatalf("without the added target's package: %v", err)
	}
	stageTarget(t, stage, "tok", reg, required[1])
	arts := bothStaged(t, stage, reg)
	root := t.TempDir()
	if err := Finalize(root, NewManifest("tok", testVersion, testSource, reg), arts[:1]); err != nil {
		t.Fatal(err)
	}
	if _, err := Verify(root, reg, testSource); err == nil || !strings.Contains(err.Error(), "added-x86_64") {
		t.Fatalf("dist/ without the added target: %v", err)
	}
}

// bothStaged is the control: with both packages the stage is taken.
func bothStaged(t *testing.T, stage string, reg *Registry) []Artifact {
	t.Helper()
	arts, err := ValidateStage(stage, reg, "tok", testVersion, testSource)
	if err != nil || len(arts) != 2 {
		t.Fatalf("control, both packages: %v %v", arts, err)
	}
	return arts
}

// Packages of two runs in one staging directory are refused.
func TestStagesOfTwoRunsDoNotMix(t *testing.T) {
	reg := twoTargetRegistry(t)
	required := reg.Required()
	stage := t.TempDir()
	stageTarget(t, stage, "run-a", reg, required[0])
	stageTarget(t, stage, "run-b", reg, required[1])
	for _, token := range []string{"run-a", "run-b"} {
		if _, err := ValidateStage(stage, reg, token, testVersion, testSource); err == nil ||
			!strings.Contains(err.Error(), "another run") {
			t.Errorf("%s: mixed stage: %v", token, err)
		}
	}
}

// finalizeAtOnce finalises dist/ once per token, all at once, and returns the
// tokens that succeeded.
func finalizeAtOnce(root string, reg *Registry, arts []Artifact, tokens []string) []string {
	errs := make([]error, len(tokens))
	var wg sync.WaitGroup
	for i, token := range tokens {
		wg.Add(1)
		go func() {
			defer wg.Done()
			errs[i] = Finalize(root, NewManifest(token, testVersion, testSource, reg), arts)
		}()
	}
	wg.Wait()
	winners := []string{}
	for i, e := range errs {
		if e == nil {
			winners = append(winners, tokens[i])
		}
	}
	return winners
}

// Of several finalisations at once exactly one writes dist/, and dist/ is
// wholly that run's.
func TestConcurrentFinalize(t *testing.T) {
	reg := mustRegistry(t, testRegistry)
	stage := t.TempDir()
	stageTarget(t, stage, "tok", reg, reg.Required()[0])
	arts, err := ValidateStage(stage, reg, "tok", testVersion, testSource)
	if err != nil {
		t.Fatal(err)
	}
	for round := range 20 {
		root := t.TempDir()
		winners := finalizeAtOnce(root, reg, arts, []string{"a", "b", "c", "d"})
		m, err := Verify(root, reg, testSource)
		if len(winners) != 1 || err != nil || m.RunToken != winners[0] {
			t.Fatalf("round %d: winners %v, verify %v", round, winners, err)
		}
	}
}
