// SPDX-License-Identifier: Apache-2.0
package dist

import (
	"bytes"
	"crypto/sha256"
	"encoding/hex"
	"encoding/json"
	"fmt"
	"io"
	"os"
	"path/filepath"
	"sort"
	"strings"
)

// StageFile is the guest's record of one staged package
// (/output/dist-stage/<target>/stage.json).
type StageFile struct {
	RunToken    string            `json:"run_token"`
	Target      string            `json:"target"`
	Artifact    string            `json:"artifact"`
	Version     string            `json:"version"`
	Profile     string            `json:"profile"`
	VersionLine string            `json:"version_line"`
	Smoke       string            `json:"smoke"`
	SmokeChecks []string          `json:"smoke_checks"`
	Toolchain   map[string]string `json:"toolchain"`
	// Hardening of each executable as the guest's readelf saw it (REV-D4,
	// review R11); it must equal what the host reads from the archive.
	Hardening map[string]ELFHardening `json:"hardening,omitempty"`
	// Provenance of the extracted package as the guest measured it (review
	// R08/R12: the digests of the SBOM and the notices, the number of license
	// texts); it must equal what the host reads from the archive.
	Provenance *ProvenanceRef `json:"provenance,omitempty"`
}

// Artifact is one validated package.
type Artifact struct {
	Target      string            `json:"target"`
	Support     string            `json:"support"`
	Profile     string            `json:"profile"`
	Path        string            `json:"path"` // relative to dist/
	Size        int64             `json:"size"`
	SHA256      string            `json:"sha256"`
	VersionLine string            `json:"version_line"`
	Validation  string            `json:"validation"`
	SmokeChecks []string          `json:"smoke_checks"`
	Toolchain   map[string]string `json:"toolchain"`
	// Hardening read from the executables' ELF by the host (ELFHardening);
	// equal to the guest's record, which ValidateStage requires.
	Hardening map[string]ELFHardening `json:"hardening,omitempty"`
	// Provenance read from the package's BUILD-INFO.json and the bytes
	// beside it (review R08/R12); equal to the guest's record.
	Provenance ProvenanceRef `json:"provenance"`
	stagedFile string
}

// ValidateStage checks the guest's staging directory against the registry:
// exactly one directory per required target, each holding exactly its
// stage.json and its package; the run token, target, artifact name,
// version and profile match; the guest's installed smoke test passed; the
// archive passes CheckArchive; and the package's BUILD-INFO.json names
// this build's source identity and registry (src, reg: review R08, the
// package bound to its build). Missing, extra, partial, foreign or stale
// entries are errors.
func ValidateStage(stageDir string, reg *Registry, token, version string, src Source) ([]Artifact, error) {
	if err := checkNoLinks(stageDir); err != nil {
		return nil, err
	}
	required := reg.Required()
	if err := checkStageEntries(stageDir, required); err != nil {
		return nil, err
	}
	var out []Artifact
	for _, t := range required {
		a, err := validateTarget(filepath.Join(stageDir, t.ID), t, token, version, src, reg)
		if err != nil {
			return nil, fmt.Errorf("target %s: %w", t.ID, err)
		}
		out = append(out, a)
	}
	return out, nil
}

// checkStageEntries refuses anything but directories of required targets.
func checkStageEntries(stageDir string, required []Target) error {
	want := map[string]bool{}
	for _, t := range required {
		want[t.ID] = true
	}
	entries, err := os.ReadDir(stageDir)
	if err != nil {
		return fmt.Errorf("staged packages: %w", err)
	}
	for _, e := range entries {
		if !want[e.Name()] || !e.IsDir() {
			return fmt.Errorf("staged packages: unexpected entry %s", e.Name())
		}
	}
	return nil
}

func validateTarget(dir string, t Target, token, version string, src Source, reg *Registry) (Artifact, error) {
	name := t.ArtifactName(version)
	entries, err := os.ReadDir(dir)
	if err != nil {
		return Artifact{}, fmt.Errorf("not staged: %w", err)
	}
	if len(entries) != 2 {
		return Artifact{}, fmt.Errorf("staged directory holds %d entries, want stage.json and %s", len(entries), name)
	}
	sf, err := readStageFile(filepath.Join(dir, "stage.json"))
	if err != nil {
		return Artifact{}, err
	}
	if err := sf.check(t, token, version, name); err != nil {
		return Artifact{}, err
	}
	file := filepath.Join(dir, name)
	info, err := inspectStaged(file, t.RootDir(version), bindingOf(version, t, src, reg), sf)
	if err != nil {
		return Artifact{}, err
	}
	size, sum, err := fileDigest(file)
	if err != nil {
		return Artifact{}, err
	}
	return Artifact{
		Target: t.ID, Support: t.Support, Profile: t.Profile,
		Path: t.ID + "/" + name, Size: size, SHA256: sum,
		VersionLine: sf.VersionLine,
		Validation:  "vm-extracted-smoke+host-archive-check",
		SmokeChecks: sf.SmokeChecks, Toolchain: sf.Toolchain,
		Hardening:  info.Hardening,
		Provenance: info.Provenance,
		stagedFile: file,
	}, nil
}

// inspectStaged inspects the staged package and compares it with what the
// guest recorded in its stage record.
func inspectStaged(file, root string, want Binding, sf StageFile) (PackageInfo, error) {
	info, err := InspectPackage(file, root, want)
	if err != nil {
		return info, err
	}
	// The guest's readelf verdict and the host's own read of the same
	// bytes must agree (REV-D4): a record without the hardening of every
	// executable, or with another state than the ELF shows, is refused.
	if err := ValidateHardening(sf.Hardening, info.Hardening); err != nil {
		return info, err
	}
	// The guest's measurement of the extracted package's provenance must
	// equal the host's read of the archive (review R08/R12).
	return info, ValidateProvenanceRecord(sf.Provenance, info.Provenance)
}

// bindingOf is what a package of target t built from src with registry reg
// must say in its BUILD-INFO.json.
func bindingOf(version string, t Target, src Source, reg *Registry) Binding {
	return Binding{Version: version, Target: t.ID, Profile: t.Profile, Source: src,
		Registry: RegistryRef{Path: RegistryPath, Revision: reg.Revision, SHA256: reg.SHA256}}
}

func readStageFile(p string) (StageFile, error) {
	var sf StageFile
	data, err := os.ReadFile(p)
	if err != nil {
		return sf, fmt.Errorf("stage record: %w", err)
	}
	dec := json.NewDecoder(bytes.NewReader(data))
	dec.DisallowUnknownFields()
	if err := dec.Decode(&sf); err != nil {
		return sf, fmt.Errorf("stage record: %w", err)
	}
	return sf, nil
}

func (sf StageFile) check(t Target, token, version, name string) error {
	if err := sf.checkNames(t, token, version, name); err != nil {
		return err
	}
	return sf.checkResults(t, version)
}

// checkNames: the record is of this run, target, artifact and version.
func (sf StageFile) checkNames(t Target, token, version, name string) error {
	switch {
	case token == "" || sf.RunToken != token:
		return fmt.Errorf("stage record belongs to another run (token %q)", sf.RunToken)
	case sf.Target != t.ID:
		return fmt.Errorf("stage record names target %q", sf.Target)
	case sf.Artifact != name:
		return fmt.Errorf("stage record names artifact %q, want %q", sf.Artifact, name)
	case sf.Version != version:
		return fmt.Errorf("stage record version %q, want %q", sf.Version, version)
	case sf.Profile != t.Profile:
		return fmt.Errorf("stage record profile %q, want %q", sf.Profile, t.Profile)
	}
	return nil
}

// checkResults: what the packaged executable and the smoke test reported.
func (sf StageFile) checkResults(t Target, version string) error {
	switch {
	case !strings.Contains(sf.VersionLine, " "+version+" ") ||
		!strings.Contains(sf.VersionLine, "profile="+t.Profile):
		return fmt.Errorf("packaged executable reports %q", sf.VersionLine)
	case sf.Smoke != "PASS" || len(sf.SmokeChecks) == 0:
		return fmt.Errorf("installed smoke test result %q", sf.Smoke)
	}
	return nil
}

// checkNoLinks rejects symlinks and special files anywhere under dir.
func checkNoLinks(dir string) error {
	return filepath.WalkDir(dir, func(p string, d os.DirEntry, err error) error {
		if err != nil {
			return err
		}
		if !d.IsDir() && !d.Type().IsRegular() {
			return fmt.Errorf("nonregular staged entry: %s", p)
		}
		return nil
	})
}

func fileDigest(p string) (int64, string, error) {
	f, err := os.Open(p)
	if err != nil {
		return 0, "", err
	}
	defer f.Close()
	h := sha256.New()
	n, err := io.Copy(h, f)
	if err != nil {
		return 0, "", err
	}
	return n, hex.EncodeToString(h.Sum(nil)), nil
}

func sortedArtifacts(a []Artifact) []Artifact {
	out := append([]Artifact(nil), a...)
	sort.Slice(out, func(i, j int) bool { return out[i].Path < out[j].Path })
	return out
}
