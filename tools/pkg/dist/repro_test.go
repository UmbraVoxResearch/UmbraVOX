// SPDX-License-Identifier: Apache-2.0
package dist

import (
	"os"
	"path/filepath"
	"strings"
	"testing"
)

func art(target, sum string, size int64) Artifact {
	return Artifact{
		Target: target, Support: SupportRequired, Profile: "strict",
		Path: target + "/umbravox-v0.7.0-" + target + "-strict.tar.gz", Size: size, SHA256: sum,
		VersionLine: "umbravox v0.7.0 profile=strict build=standard",
		Toolchain:   map[string]string{"ghc": "9.14.1", "cabal": "3.12"},
	}
}

const coldLog = `Resolving dependencies...
Build profile: -w ghc-9.14.1 -O1
In order, the following will be built (use -v for more details):
 - UmbraVox-0.7.0 (lib)
 - UmbraVox-0.7.0 (exe:umbravox)
 - UmbraVox-0.7.0 (exe:umbravox-headless)
Configuring library for UmbraVox-0.7.0...
Building library for UmbraVox-0.7.0...
[  1 of 203] Compiling UmbraVox.Version ( src/UmbraVox/Version.hs, b/UmbraVox/Version.o, b/UmbraVox/Version.dyn_o )
[  2 of 203] Compiling UmbraVox.Crypto.SHA256 ( src/UmbraVox/Crypto/SHA256.hs, b/UmbraVox/Crypto/SHA256.o, b/UmbraVox/Crypto/SHA256.dyn_o )
[203 of 203] Compiling UmbraVox.TUI ( src/UmbraVox/TUI.hs, b/UmbraVox/TUI.o, b/UmbraVox/TUI.dyn_o )
Configuring executable 'umbravox-headless' for UmbraVox-0.7.0...
Building executable 'umbravox-headless' for UmbraVox-0.7.0...
[2 of 2] Linking b/x/umbravox-headless/build/umbravox-headless/umbravox-headless [Objects changed]
Configuring executable 'umbravox' for UmbraVox-0.7.0...
Building executable 'umbravox' for UmbraVox-0.7.0...
[2 of 2] Linking b/x/umbravox/build/umbravox/umbravox [Objects changed]
`

func writeLog(t *testing.T, s string) string {
	t.Helper()
	p := filepath.Join(t.TempDir(), "cabal-build-repro.log")
	if err := os.WriteFile(p, []byte(s), 0o644); err != nil {
		t.Fatal(err)
	}
	return p
}

// The positive control: a cold build log is accepted and its modules counted.
func TestCleanBuildLogAcceptsColdBuild(t *testing.T) {
	n, err := CleanBuildLog(writeLog(t, coldLog))
	if err != nil {
		t.Fatalf("cold build rejected: %v", err)
	}
	if n != 3 {
		t.Fatalf("compiled %d modules, want 3", n)
	}
}

// Fault controls: a build that reused the first build's objects is never
// an independent second build, whatever else its log says.
func TestCleanBuildLogRejects(t *testing.T) {
	cases := map[string]string{
		"up to date":         "Resolving dependencies...\nUp to date\n",
		"library not built":  strings.Replace(coldLog, "Building library for UmbraVox-0.7.0...", "Up to date", 1),
		"umbravox not built": strings.Replace(coldLog, "Building executable 'umbravox' for UmbraVox-0.7.0...", "", 1),
		"headless not built": strings.Replace(coldLog, "Building executable 'umbravox-headless' for UmbraVox-0.7.0...", "", 1),
		"nothing compiled":   strings.ReplaceAll(coldLog, "] Compiling ", "] skipped "),
		"empty":              "",
		"late up to date":    coldLog + "Up to date\n",
	}
	for name, log := range cases {
		if _, err := CleanBuildLog(writeLog(t, log)); err == nil {
			t.Errorf("%s: accepted", name)
		}
	}
	if _, err := CleanBuildLog(filepath.Join(t.TempDir(), "missing.log")); err == nil {
		t.Error("missing log accepted")
	}
}

func TestCompareArtifacts(t *testing.T) {
	a := art("linux-x86_64", "aa", 10)
	// Positive control: the same package twice.
	if _, all := CompareArtifacts([]Artifact{a}, []Artifact{art("linux-x86_64", "aa", 10)}); !all {
		t.Fatal("equal packages compared unequal")
	}
	b := art("linux-x86_64", "bb", 12)
	b.Toolchain["ghc"] = "9.15"
	b.VersionLine = "umbravox v0.7.0 profile=strict build=other"
	b.Profile = "development"
	if ts, all := CompareArtifacts([]Artifact{a}, []Artifact{b}); all || ts[0].Equal || ts[0].SizeDiff != 2 {
		t.Fatalf("differing package compared equal: %+v", ts)
	}
	checkSingleDifferences(t, a)
	checkTargetSets(t, a)
}

// checkSingleDifferences: any one difference makes a build unequal.
func checkSingleDifferences(t *testing.T, a Artifact) {
	t.Helper()
	oneDiff := func(mutate func(x *Artifact)) {
		x := art("linux-x86_64", "aa", 10)
		mutate(&x)
		if _, all := CompareArtifacts([]Artifact{a}, []Artifact{x}); all {
			t.Fatalf("difference accepted: %+v", x)
		}
	}
	oneDiff(func(x *Artifact) { x.SHA256 = "ff" })
	oneDiff(func(x *Artifact) { x.Size = 11 })
	oneDiff(func(x *Artifact) { x.VersionLine = "other" })
	oneDiff(func(x *Artifact) { x.Toolchain["gcc"] = "15" })
	// REV-D4: a second build whose executables hardened differently (here:
	// PIE in one and not in the other) is not the same package.
	oneDiff(func(x *Artifact) {
		x.Hardening = map[string]ELFHardening{"libexec/umbravox": {PIE: true, RELRO: RelroFull, NX: true}}
	})
	// Review R08/R12: a second build whose provenance record differs (here:
	// one license text fewer) is not the same package.
	oneDiff(func(x *Artifact) { x.Provenance.LicenseTexts++ })
}

func checkTargetSets(t *testing.T, a Artifact) {
	t.Helper()
	// A target missing from or extra in the second build is never reproducible.
	if ts, all := CompareArtifacts([]Artifact{a}, nil); all || ts[0].SHA256Repro != "" {
		t.Fatalf("missing target accepted: %+v", ts)
	}
	if _, all := CompareArtifacts([]Artifact{a}, []Artifact{art("linux-x86_64", "aa", 10), art("linux-arm64", "cc", 9)}); all {
		t.Fatal("extra target accepted")
	}
	if _, all := CompareArtifacts(nil, nil); all {
		t.Fatal("no targets compared: reproducible")
	}
}

func TestReproRecord(t *testing.T) {
	root := t.TempDir()
	reg := mustRegistry(t, testRegistry)
	stage := filepath.Join(root, "stage")
	stageGood(t, stage, "tok", nil)
	first, err := ValidateStage(stage, reg, "tok", testVersion, testSource)
	if err != nil {
		t.Fatal(err)
	}
	m := NewManifest("tok", testVersion, testSource, reg)
	m.Targets = first
	const digest = "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"

	got := checkEqualBuildRecord(t, root, &m, reg, first, digest)
	rec, got := checkDifferingBuildRecord(t, root, &m, reg, first, digest)
	checkRecordFaults(t, root, rec)
	checkRecordBinding(t, got, m, digest)
	checkRecordFiles(t, root, digest)
}

// checkEqualBuildRecord is the positive control; it returns the loaded record.
func checkEqualBuildRecord(t *testing.T, root string, m *Manifest, reg *Registry, first []Artifact, digest string) *ReproRecord {
	t.Helper()
	// Positive control: a second, equal build is REPRODUCIBLE, round-trips
	// through the record file and binds to its manifest.
	rec, err := NewReproRecord(m, digest, "tok2", "dist-newstyle/mvp-profile-repro-tok2", "build/vm-output/cabal-build-repro.log", 203, reg, first)
	if err != nil || rec.Status != ReproReproducible {
		t.Fatalf("equal build: %v %+v", err, rec)
	}
	p, err := WriteReproRecord(root, rec)
	if err != nil {
		t.Fatal(err)
	}
	if filepath.Base(p) != digest+".json" {
		t.Fatalf("record file %s", p)
	}
	got, err := LoadReproRecord(root, digest)
	if err != nil {
		t.Fatal(err)
	}
	if err := got.Binds(m, digest); err != nil {
		t.Fatalf("record does not bind: %v", err)
	}
	return got
}

func checkDifferingBuildRecord(t *testing.T, root string, m *Manifest, reg *Registry, first []Artifact, digest string) (ReproRecord, *ReproRecord) {
	t.Helper()
	// A differing second build is recorded NOT-REPRODUCIBLE and never binds as equal.
	second := append([]Artifact(nil), first...)
	second[0].SHA256 = "ff"
	rec, err := NewReproRecord(m, digest, "tok3", "d", "l", 203, reg, second)
	if err != nil || rec.Status != ReproNotReproducible || rec.Targets[0].Equal {
		t.Fatalf("differing build: %v %+v", err, rec)
	}
	if _, err := WriteReproRecord(root, rec); err != nil {
		t.Fatal(err)
	}
	got, err := LoadReproRecord(root, digest)
	if err != nil || got.Status != ReproNotReproducible {
		t.Fatalf("record not replaced by the newer verdict: %v %+v", err, got)
	}
	return rec, got
}

func checkRecordFaults(t *testing.T, root string, rec ReproRecord) {
	t.Helper()
	// Fault controls on the record itself.
	bad := map[string]func(*ReproRecord){
		"one run token":        func(r *ReproRecord) { r.ReproRunToken = r.DistRunToken },
		"no manifest":          func(r *ReproRecord) { r.ManifestSHA256 = "" },
		"no dist token":        func(r *ReproRecord) { r.DistRunToken = "" },
		"no targets":           func(r *ReproRecord) { r.Targets = nil },
		"nothing compiled":     func(r *ReproRecord) { r.ReproCompiled = 0 },
		"other method":         func(r *ReproRecord) { r.Method = "relinked" },
		"reproducible but not": func(r *ReproRecord) { r.Status = ReproReproducible },
		"package not staged":   func(r *ReproRecord) { r.Targets[0].SHA256Repro = "" },
		"unknown status":       func(r *ReproRecord) { r.Status = "PASS" },
		"other schema":         func(r *ReproRecord) { r.Schema = 2 },
	}
	for name, mutate := range bad {
		r := rec
		mutate(&r)
		if err := r.Check(); err == nil {
			t.Errorf("%s: accepted", name)
		}
		if _, err := WriteReproRecord(root, r); err == nil {
			t.Errorf("%s: written", name)
		}
	}
	// REPRODUCIBLE with an unequal target, and the reverse.
	r := rec
	r.Status = ReproReproducible
	if err := r.Check(); err == nil {
		t.Error("REPRODUCIBLE with an unequal target accepted")
	}
	r = rec
	r.Targets[0].Equal = true
	if err := r.Check(); err == nil {
		t.Error("NOT-REPRODUCIBLE with equal targets accepted")
	}
}

func checkRecordBinding(t *testing.T, got *ReproRecord, m Manifest, digest string) {
	t.Helper()
	// Binding: another dist/ (digest, source, registry, version, run).
	if err := got.Binds(&m, "ffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff"); err == nil {
		t.Error("record bound to another manifest digest")
	}
	other := m
	other.Source.Commit = strings.Repeat("c", 40)
	if err := got.Binds(&other, digest); err == nil {
		t.Error("record bound to another source")
	}
	other = m
	other.RunToken = "tok9"
	if err := got.Binds(&other, digest); err == nil {
		t.Error("record bound to another dist run")
	}
	other = m
	other.Version = "v0.8.0"
	if err := got.Binds(&other, digest); err == nil {
		t.Error("record bound to another version")
	}
}

func checkRecordFiles(t *testing.T, root, digest string) {
	t.Helper()
	// Unknown fields and a missing record are refused.
	if err := os.WriteFile(filepath.Join(root, "build", "dist-reproducibility", digest+".json"),
		[]byte(`{"schema":1,"status":"REPRODUCIBLE","skip":true}`), 0o644); err != nil {
		t.Fatal(err)
	}
	if _, err := LoadReproRecord(root, digest); err == nil {
		t.Error("malformed record accepted")
	}
	if _, err := LoadReproRecord(root, "1111111111111111111111111111111111111111111111111111111111111111"); err == nil {
		t.Error("missing record accepted")
	}
}

func TestManifestDigest(t *testing.T) {
	root := t.TempDir()
	if _, err := ManifestDigest(root); err == nil {
		t.Fatal("digest without a manifest")
	}
	stageGood(t, filepath.Join(root, "stage"), "tok", nil)
	reg := mustRegistry(t, testRegistry)
	arts, err := ValidateStage(filepath.Join(root, "stage"), reg, "tok", testVersion, testSource)
	if err != nil {
		t.Fatal(err)
	}
	if err := Finalize(root, NewManifest("tok", testVersion, testSource, reg), arts); err != nil {
		t.Fatal(err)
	}
	d, err := ManifestDigest(root)
	if err != nil || !safeDigest.MatchString(d) {
		t.Fatalf("digest %q %v", d, err)
	}
	data, _ := os.ReadFile(filepath.Join(root, "dist", "BUILD-MANIFEST.json"))
	data = append(data, '\n')
	if err := os.WriteFile(filepath.Join(root, "dist", "BUILD-MANIFEST.json"), data, 0o644); err != nil {
		t.Fatal(err)
	}
	if d2, _ := ManifestDigest(root); d2 == d {
		t.Fatal("digest unchanged after the manifest changed")
	}
}

// The second build's packages are kept beside the record, in a directory
// that did not exist before (measured 2026-12-18: the first run of the
// check failed here, after the build, because the directory was missing).
func TestKeepSecondBuild(t *testing.T) {
	root := t.TempDir()
	stage := filepath.Join(root, "stage")
	stageGood(t, stage, "tok2", nil)
	reg := mustRegistry(t, testRegistry)
	second, err := ValidateStage(stage, reg, "tok2", testVersion, testSource)
	if err != nil {
		t.Fatal(err)
	}
	const digest = "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"
	if err := KeepSecondBuild(root, digest, stage, second); err != nil {
		t.Fatal(err)
	}
	kept := filepath.Join(root, "build", "dist-reproducibility", digest, second[0].Path)
	src, _ := os.ReadFile(filepath.Join(stage, second[0].Path))
	dst, err := os.ReadFile(kept)
	if err != nil || string(src) != string(dst) {
		t.Fatalf("kept package differs: %v", err)
	}
	// A second run replaces it; a vanished staged file is an error.
	if err := KeepSecondBuild(root, digest, stage, second); err != nil {
		t.Fatal(err)
	}
	os.Remove(filepath.Join(stage, second[0].Path))
	if err := KeepSecondBuild(root, digest, stage, second); err == nil {
		t.Fatal("missing staged package accepted")
	}
}
