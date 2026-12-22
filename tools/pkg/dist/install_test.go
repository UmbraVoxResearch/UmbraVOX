// SPDX-License-Identifier: Apache-2.0
package dist

import (
	"bytes"
	"crypto/sha256"
	"encoding/hex"
	"os"
	"path/filepath"
	"strings"
	"testing"
)

// goodDist finalises a verified dist/ of the test package under root and
// returns the registry and the artifacts it holds.
func goodDist(t *testing.T) (string, *Registry, []Artifact) {
	t.Helper()
	reg := mustRegistry(t, testRegistry)
	root := t.TempDir()
	stage := filepath.Join(root, "stage")
	stageGood(t, stage, "tok", nil)
	arts, err := ValidateStage(stage, reg, "tok", testVersion, testSource)
	if err != nil {
		t.Fatal(err)
	}
	if err := Finalize(root, NewManifest("tok", testVersion, testSource, reg), arts); err != nil {
		t.Fatalf("finalize: %v", err)
	}
	return root, reg, arts
}

func sha256OfFile(t *testing.T, p string) string {
	t.Helper()
	b, err := os.ReadFile(p)
	if err != nil {
		t.Fatal(err)
	}
	sum := sha256.Sum256(b)
	return hex.EncodeToString(sum[:])
}

// OpenVerified is the `./uv check dist` gate followed by the selection of
// the target's package: the record names the package dist/ holds, and
// the staged package disk carries exactly those bytes.
func TestOpenVerified(t *testing.T) {
	root, reg, arts := goodDist(t)
	in, err := OpenVerifiedWith(root, "linux-x86_64", reg, testSource)
	if err != nil {
		t.Fatal(err)
	}
	a := arts[0]
	if in.File != filepath.Join(root, "dist", filepath.FromSlash(a.Path)) ||
		in.RootDir != "umbravox-v0.7.0-linux-x86_64-strict" || in.Target.ID != "linux-x86_64" ||
		in.Target.Profile != "strict" || in.Digest != sha256OfFile(t, filepath.Join(root, "dist", "BUILD-MANIFEST.json")) {
		t.Errorf("wrong package selected: %+v", in)
	}
	rec := checkInstallRecord(t, in, a)
	checkPackageDisk(t, root, in, a, rec)
}

func checkInstallRecord(t *testing.T, in *Installed, a Artifact) InstallRecord {
	t.Helper()
	rec := in.Record()
	switch {
	case rec.Artifact != a.Path, rec.RootDir != in.RootDir, rec.SHA256 != a.SHA256, rec.Size != a.Size,
		rec.VersionLine != a.VersionLine, rec.Profile != "strict", rec.Target != "linux-x86_64",
		rec.Status != Status, rec.RunToken != "tok", rec.ManifestSHA256 != in.Digest,
		rec.Source.Commit != testCommit:
		t.Errorf("record: %+v", rec)
	}
	return rec
}

func checkPackageDisk(t *testing.T, root string, in *Installed, a Artifact, rec InstallRecord) {
	t.Helper()
	// The package disk: the manifest, the sums and the package at its
	// dist/ path, each the verified bytes, and INSTALL.json.
	stage := filepath.Join(root, "pkgdisk")
	staged, err := in.Stage(stage)
	if err != nil {
		t.Fatal(err)
	}
	checkStagedBytes(t, stage, staged, in, a, rec)
	checkStagedSums(t, root, stage, a)
	data, err := os.ReadFile(filepath.Join(stage, InstallFile))
	if err != nil || !strings.Contains(string(data), `"sha256": "`+a.SHA256+`"`) ||
		!strings.Contains(string(data), `"root_dir": "umbravox-v0.7.0-linux-x86_64-strict"`) {
		t.Errorf("INSTALL.json: %v %s", err, data)
	}
}

func checkStagedBytes(t *testing.T, stage string, staged InstallRecord, in *Installed, a Artifact, rec InstallRecord) {
	t.Helper()
	if staged.SHA256 != rec.SHA256 || staged.Artifact != rec.Artifact {
		t.Errorf("staged record differs: %+v", staged)
	}
	if got := sha256OfFile(t, filepath.Join(stage, "linux-x86_64", a.Path[len("linux-x86_64/"):])); got != a.SHA256 {
		t.Errorf("staged package sha256 %s, want %s", got, a.SHA256)
	}
	if got := sha256OfFile(t, filepath.Join(stage, "BUILD-MANIFEST.json")); got != in.Digest {
		t.Errorf("staged manifest sha256 %s, want %s", got, in.Digest)
	}
}

func checkStagedSums(t *testing.T, root, stage string, a Artifact) {
	t.Helper()
	sums, err := os.ReadFile(filepath.Join(root, "dist", "SHA256SUMS"))
	if err != nil {
		t.Fatal(err)
	}
	if back, _ := os.ReadFile(filepath.Join(stage, "SHA256SUMS")); !bytes.Equal(back, sums) {
		t.Error("staged SHA256SUMS is not dist/SHA256SUMS")
	}
	// The staged sums verify the staged package the way the installing VM
	// does (sha256sum -c in the disk's root).
	line := strings.Fields(string(sums))
	if len(line) != 2 || line[1] != a.Path {
		t.Fatalf("SHA256SUMS: %q", string(sums))
	}
	if sha256OfFile(t, filepath.Join(stage, filepath.FromSlash(line[1]))) != line[0] {
		t.Error("the staged package does not verify against the staged SHA256SUMS")
	}
}

// A consumer never opens a missing, stale or tampered dist/, nor a target
// that is not a required package of the registry.
func TestOpenVerifiedRefuses(t *testing.T) {
	root, reg, arts := goodDist(t)
	checkMissingDistRefused(t, reg)
	checkStaleDistRefused(t, root, reg)
	checkOtherTargetsRefused(t, root, reg)
	// A tampered package.
	pkg := filepath.Join(root, "dist", filepath.FromSlash(arts[0].Path))
	f, _ := os.OpenFile(pkg, os.O_APPEND|os.O_WRONLY, 0)
	f.Write([]byte{0})
	f.Close()
	if _, err := OpenVerifiedWith(root, "linux-x86_64", reg, testSource); err == nil {
		t.Error("a tampered package was accepted")
	}
}

func checkMissingDistRefused(t *testing.T, reg *Registry) {
	t.Helper()
	empty := t.TempDir()
	if _, err := OpenVerifiedWith(empty, "linux-x86_64", reg, testSource); err == nil || !strings.Contains(err.Error(), "no current build manifest") {
		t.Errorf("a missing dist/ was not refused as such: %v", err)
	}
	// Missing dist/ through the checkout's registry path (OpenVerified).
	if _, err := OpenVerified(empty, "linux-x86_64"); err == nil {
		t.Error("OpenVerified accepted a checkout without a registry and dist/")
	}
}

func checkStaleDistRefused(t *testing.T, root string, reg *Registry) {
	t.Helper()
	// A stale source.
	if _, err := OpenVerifiedWith(root, "linux-x86_64", reg, Source{Commit: strings.Repeat("f", 40), Tree: testTree, CommitTime: testSource.CommitTime}); err == nil {
		t.Error("a dist/ of another commit was accepted")
	}
	// A dirty tree against a clean build.
	if _, err := OpenVerifiedWith(root, "linux-x86_64", reg, Source{Commit: testCommit, Tree: testTree, CommitTime: testSource.CommitTime, Dirty: true, DirtyDigest: strings.Repeat("d", 64)}); err == nil {
		t.Error("a dist/ of another working tree was accepted")
	}
}

func checkOtherTargetsRefused(t *testing.T, root string, reg *Registry) {
	t.Helper()
	// The targets.
	if _, err := OpenVerifiedWith(root, "browser", reg, testSource); err == nil || !strings.Contains(err.Error(), "no package of target browser") {
		t.Errorf("a research target was not refused as absent: %v", err)
	}
	if _, err := OpenVerifiedWith(root, "no-such-target", reg, testSource); err == nil {
		t.Error("an unknown target was accepted")
	}
	// A required target the registry lists but dist/ lacks is refused by
	// Verify (required target missing), never run from elsewhere.
	reg2 := mustRegistry(t, strings.Replace(testRegistry, `"id": "browser", "os": "browser", "arch": "wasm", "support": "research", "reason": "later"`,
		`"id": "linux-arm64", "os": "linux", "arch": "aarch64", "abi": "glibc", "profile": "strict", "package": "tar.gz", "artifact": "umbravox-{version}-linux-arm64-strict.tar.gz", "builder": "dev-vm-linux-x86_64", "smoke": "s", "support": "required", "status": "development"`, 1))
	if _, err := OpenVerifiedWith(root, "linux-arm64", reg, testSource); err == nil {
		t.Error("a package of a target the verified registry does not hold was accepted")
	}
	if _, err := OpenVerifiedWith(root, "linux-arm64", reg2, testSource); err == nil || !strings.Contains(err.Error(), "stale: built with target registry") {
		t.Errorf("a registry change was not refused: %v", err)
	}
}

// The staged package is the verified one: a package that changed since
// OpenVerified is refused at staging, never staged under the verified
// digest.
func TestStageRefusesAChangedPackage(t *testing.T) {
	root, reg, arts := goodDist(t)
	in, err := OpenVerifiedWith(root, "linux-x86_64", reg, testSource)
	if err != nil {
		t.Fatal(err)
	}
	pkg := filepath.Join(root, "dist", filepath.FromSlash(arts[0].Path))
	if err := os.WriteFile(pkg, []byte("another build's package"), 0o644); err != nil {
		t.Fatal(err)
	}
	if _, err := in.Stage(filepath.Join(root, "pkgdisk")); err == nil || !strings.Contains(err.Error(), "sha256") {
		t.Errorf("a package that changed since the verification was staged: %v", err)
	}
}
