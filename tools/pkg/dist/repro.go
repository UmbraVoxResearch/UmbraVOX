// SPDX-License-Identifier: Apache-2.0
package dist

import (
	"bufio"
	"bytes"
	"cmp"
	"crypto/sha256"
	"encoding/hex"
	"encoding/json"
	"fmt"
	"io"
	"os"
	"path/filepath"
	"regexp"
	"sort"
	"strings"
	"time"
)

// Reproducibility of dist/ (UVS-BUILD-01; UAT-32). A second build of the
// same source tree, in a FRESH build directory (nothing compiled by the
// first build is reused), must stage packages with the SHA-256 of dist/.
// The record binds the verdict to the exact BUILD-MANIFEST.json digest;
// `./uv release secure-mvp` refuses a dist/ that has no REPRODUCIBLE
// record of its own.
//
// The second build runs in the dev VM: the same VM image, toolchain and
// dependency store as the first. That is a reproducibility check of this
// tree's own compilation and packaging; a build on an independent machine
// from a fresh environment is the owner's and reviewers' step (UAT-32) and
// is not claimed here.
const (
	// ReproReproducible: every package of the second build is byte-equal to
	// the package of dist/.
	ReproReproducible = "REPRODUCIBLE"
	// ReproNotReproducible: at least one package differs.
	ReproNotReproducible = "NOT-REPRODUCIBLE"
	// ReproMethod is written into every record, so a reader knows what the
	// second build is and is not.
	ReproMethod = "second build of the same source tree in the dev VM (same VM image, " +
		"toolchain and dependency store) in a fresh build directory; every package " +
		"digest compared with dist/; an independent-machine build is not part of this check"
	// ReproDir holds the records, relative to the repository root: one JSON
	// file per dist/ manifest digest, named <manifest sha256>.json.
	ReproDir = "build/dist-reproducibility"
)

var safeDigest = regexp.MustCompile(`^[0-9a-f]{64}$`)

// ReproTarget is the comparison of one package.
type ReproTarget struct {
	Target      string `json:"target"`
	Path        string `json:"path"`
	SHA256      string `json:"sha256"`       // dist/
	SHA256Repro string `json:"sha256_repro"` // second build (empty: not staged)
	SizeDiff    int64  `json:"size_diff"`    // second build minus dist/
	Equal       bool   `json:"equal"`
}

// ReproRecord is build/dist-reproducibility/<manifest sha256>.json.
type ReproRecord struct {
	Schema         int           `json:"schema"`
	Status         string        `json:"status"`
	Created        string        `json:"created"`
	Method         string        `json:"method"`
	ManifestSHA256 string        `json:"manifest_sha256"`
	DistRunToken   string        `json:"dist_run_token"`
	ReproRunToken  string        `json:"repro_run_token"`
	Version        string        `json:"version"`
	Source         Source        `json:"source"`
	RegistrySHA256 string        `json:"registry_sha256"`
	ReproBuildDir  string        `json:"repro_build_dir"`
	ReproBuildLog  string        `json:"repro_build_log"`
	ReproCompiled  int           `json:"repro_compiled_modules"`
	Targets        []ReproTarget `json:"targets"`
}

// ManifestDigest is the SHA-256 of dist/BUILD-MANIFEST.json. The manifest
// names the source, the registry and every package digest, so this is the
// candidate digest a reproducibility record is bound to.
func ManifestDigest(root string) (string, error) {
	data, err := os.ReadFile(filepath.Join(root, "dist", "BUILD-MANIFEST.json"))
	if err != nil {
		return "", fmt.Errorf("no current build manifest: %w", err)
	}
	sum := sha256.Sum256(data)
	return hex.EncodeToString(sum[:]), nil
}

// CompareArtifacts compares the staged packages of the second build
// (second) with the packages of dist/ (first). Both lists must hold the
// same targets; a target set that differs is never reproducible. A target
// whose path, size, digest, version line, profile or toolchain differs is
// reported with Equal=false. The boolean is true only when every target
// of both lists is equal.
func CompareArtifacts(first, second []Artifact) ([]ReproTarget, bool) {
	byID := map[string]Artifact{}
	for _, a := range second {
		byID[a.Target] = a
	}
	var out []ReproTarget
	all := len(first) == len(second) && len(first) > 0
	for _, a := range sortedArtifacts(first) {
		b, ok := byID[a.Target]
		if !ok {
			all = false
			out = append(out, ReproTarget{Target: a.Target, Path: a.Path, SHA256: a.SHA256})
			continue
		}
		delete(byID, a.Target)
		t := ReproTarget{Target: a.Target, Path: a.Path, SHA256: a.SHA256, SHA256Repro: b.SHA256, SizeDiff: b.Size - a.Size}
		t.Equal = sameArtifact(a, b)
		all = all && t.Equal
		out = append(out, t)
	}
	for id := range byID {
		all = false
		out = append(out, ReproTarget{Target: id, Path: "(second build only)", SHA256Repro: byID[id].SHA256})
	}
	sort.Slice(out, func(i, j int) bool {
		return cmp.Or(cmp.Compare(out[i].Path, out[j].Path), cmp.Compare(out[i].Target, out[j].Target)) < 0
	})
	return out, all
}

// sameArtifact reports whether two builds staged the same package.
func sameArtifact(a, b Artifact) bool {
	return a.Path == b.Path && a.Size == b.Size && a.SHA256 == b.SHA256 &&
		a.VersionLine == b.VersionLine && a.Profile == b.Profile && sameToolchain(a.Toolchain, b.Toolchain) &&
		sameHardening(a.Hardening, b.Hardening) && a.Provenance == b.Provenance
}

func sameToolchain(a, b map[string]string) bool {
	if len(a) != len(b) {
		return false
	}
	for k, v := range a {
		if b[k] != v {
			return false
		}
	}
	return true
}

// NewReproRecord assembles a record from the two builds' artifacts and
// the manifest digest the comparison is about.
func NewReproRecord(m *Manifest, manifestSHA, token, builddir, log string, compiled int, reg *Registry, second []Artifact) (ReproRecord, error) {
	targets, all := CompareArtifacts(m.Targets, second)
	status := ReproNotReproducible
	if all {
		status = ReproReproducible
	}
	r := ReproRecord{
		Schema: 1, Status: status, Created: time.Now().UTC().Format(time.RFC3339),
		Method: ReproMethod, ManifestSHA256: manifestSHA, DistRunToken: m.RunToken, ReproRunToken: token,
		Version: m.Version, Source: m.Source, RegistrySHA256: reg.SHA256,
		ReproBuildDir: builddir, ReproBuildLog: log, ReproCompiled: compiled,
		Targets: targets,
	}
	return r, r.Check()
}

// WriteReproRecord writes r to ReproDir/<manifest sha256>.json (replacing
// an older record of the same dist/) and returns its path.
func WriteReproRecord(root string, r ReproRecord) (string, error) {
	if err := r.Check(); err != nil {
		return "", fmt.Errorf("record: %w", err)
	}
	data, err := json.MarshalIndent(r, "", " ")
	if err != nil {
		return "", err
	}
	dir := filepath.Join(root, filepath.FromSlash(ReproDir))
	if err := os.MkdirAll(dir, 0o755); err != nil {
		return "", err
	}
	p := filepath.Join(dir, r.ManifestSHA256+".json")
	if err := os.WriteFile(p, append(data, '\n'), 0o644); err != nil {
		return "", err
	}
	return p, nil
}

// LoadReproRecord reads the record of the dist/ manifest with digest
// manifestSHA. A missing, unreadable, malformed or inconsistent record is
// an error; a NOT-REPRODUCIBLE record is returned (the caller reports it).
func LoadReproRecord(root, manifestSHA string) (*ReproRecord, error) {
	if !safeDigest.MatchString(manifestSHA) {
		return nil, fmt.Errorf("manifest digest %q", manifestSHA)
	}
	p := filepath.Join(root, filepath.FromSlash(ReproDir), manifestSHA+".json")
	data, err := os.ReadFile(p)
	if err != nil {
		return nil, fmt.Errorf("no reproducibility record for this dist/: %w", err)
	}
	dec := json.NewDecoder(bytes.NewReader(data))
	dec.DisallowUnknownFields()
	var r ReproRecord
	if err := dec.Decode(&r); err != nil {
		return nil, fmt.Errorf("%s: %w", p, err)
	}
	if err := r.Check(); err != nil {
		return nil, fmt.Errorf("%s: %w", p, err)
	}
	return &r, nil
}

// Check validates a record on its own terms.
func (r *ReproRecord) Check() error {
	if err := r.checkIdentity(); err != nil {
		return err
	}
	if err := r.checkComparison(); err != nil {
		return err
	}
	return r.checkVerdict()
}

func (r *ReproRecord) checkIdentity() error {
	switch {
	case r.Schema != 1:
		return fmt.Errorf("schema %d", r.Schema)
	case r.Status != ReproReproducible && r.Status != ReproNotReproducible:
		return fmt.Errorf("status %q", r.Status)
	case !safeDigest.MatchString(r.ManifestSHA256):
		return fmt.Errorf("manifest digest %q", r.ManifestSHA256)
	case r.DistRunToken == "" || r.ReproRunToken == "":
		return fmt.Errorf("run tokens missing")
	case r.DistRunToken == r.ReproRunToken:
		return fmt.Errorf("both builds carry one run token (%s): not two builds", r.DistRunToken)
	}
	return nil
}

func (r *ReproRecord) checkComparison() error {
	switch {
	case len(r.Targets) == 0:
		return fmt.Errorf("no target compared")
	case r.Method != ReproMethod:
		return fmt.Errorf("method %q", r.Method)
	case r.ReproCompiled <= 0:
		return fmt.Errorf("the second build compiled %d modules", r.ReproCompiled)
	}
	return nil
}

// checkVerdict: the status says what the targets show.
func (r *ReproRecord) checkVerdict() error {
	all := true
	for _, t := range r.Targets {
		if t.SHA256Repro == "" {
			return fmt.Errorf("target %s: the second build staged no package", t.Target)
		}
		all = all && t.Equal
	}
	if r.Status == ReproReproducible && !all {
		return fmt.Errorf("status REPRODUCIBLE with an unequal target")
	}
	if r.Status == ReproNotReproducible && all {
		return fmt.Errorf("status NOT-REPRODUCIBLE with every target equal")
	}
	return nil
}

// Binds checks that the record is about exactly the manifest with digest
// manifestSHA: the same source, registry, version and dist run token.
func (r *ReproRecord) Binds(m *Manifest, manifestSHA string) error {
	switch {
	case r.ManifestSHA256 != manifestSHA:
		return fmt.Errorf("record is for manifest %s, dist/ is %s", r.ManifestSHA256, manifestSHA)
	case r.Source.Commit != m.Source.Commit || r.Source.DirtyDigest != m.Source.DirtyDigest || r.Source.Dirty != m.Source.Dirty:
		return fmt.Errorf("record source %s differs from the manifest's %s", r.Source.Commit, m.Source.Commit)
	case r.RegistrySHA256 != m.Registry.SHA256:
		return fmt.Errorf("record registry %s differs from the manifest's %s", r.RegistrySHA256, m.Registry.SHA256)
	case r.Version != m.Version || r.DistRunToken != m.RunToken:
		return fmt.Errorf("record names %s run %s, dist/ is %s run %s", r.Version, r.DistRunToken, m.Version, m.RunToken)
	}
	return nil
}

var compileLine = regexp.MustCompile(`^\[ *\d+ of +\d+\] Compiling (\S+) `)

// CleanBuildLog proves that the second build compiled the package itself
// instead of reusing compiled objects: the log must show the library and
// the two packaged executables built and at least one module compiled,
// and must not be an "Up to date" build. It returns the number of modules
// compiled.
func CleanBuildLog(log string) (int, error) {
	f, err := os.Open(log)
	if err != nil {
		return 0, fmt.Errorf("second build log: %w", err)
	}
	defer f.Close()
	need := map[string]bool{
		"Building library for UmbraVox-":          false,
		"Building executable 'umbravox' for":      false,
		"Building executable 'umbravox-headless'": false,
	}
	compiled, err := scanBuildLog(f, need)
	if err != nil {
		return compiled, err
	}
	if missing := notSeen(need); len(missing) > 0 {
		return compiled, fmt.Errorf("the second build log does not show %s built", strings.Join(missing, ", "))
	}
	if compiled == 0 {
		return 0, fmt.Errorf("the second build compiled no module: not an independent build")
	}
	return compiled, nil
}

// scanBuildLog counts the compiled modules and marks the needed lines seen.
func scanBuildLog(r io.Reader, need map[string]bool) (int, error) {
	compiled := 0
	sc := bufio.NewScanner(r)
	sc.Buffer(make([]byte, 1<<20), 1<<20)
	for sc.Scan() {
		line := sc.Text()
		if strings.TrimSpace(line) == "Up to date" {
			return compiled, fmt.Errorf("the second build compiled nothing (cabal: Up to date): not an independent build")
		}
		if compileLine.MatchString(line) {
			compiled++
		}
		for k := range need {
			if strings.Contains(line, k) {
				need[k] = true
			}
		}
	}
	return compiled, sc.Err()
}

func notSeen(need map[string]bool) []string {
	var missing []string
	for k, seen := range need {
		if !seen {
			missing = append(missing, strings.TrimSpace(k))
		}
	}
	sort.Strings(missing)
	return missing
}

// KeepSecondBuild copies the second build's staged packages to
// ReproDir/<manifest sha256>/<path>, so a difference can be examined
// without building again. A staged package is read only through the path
// the stage validation accepted.
func KeepSecondBuild(root, manifestSHA, stage string, arts []Artifact) error {
	dir := filepath.Join(root, filepath.FromSlash(ReproDir), manifestSHA)
	for _, a := range arts {
		src := filepath.Join(stage, filepath.FromSlash(a.Path))
		if _, err := os.Lstat(src); err != nil {
			return fmt.Errorf("second build: %s: %w", a.Path, err)
		}
		if err := KeepFile(src, filepath.Join(dir, filepath.FromSlash(a.Path))); err != nil {
			return err
		}
	}
	return nil
}

// KeepFile copies src to dst, creating dst's directory; an existing dst
// is replaced.
func KeepFile(src, dst string) error {
	in, err := os.Open(src)
	if err != nil {
		return err
	}
	defer in.Close()
	if err := os.MkdirAll(filepath.Dir(dst), 0o755); err != nil {
		return err
	}
	out, err := os.Create(dst)
	if err != nil {
		return err
	}
	if _, err := io.Copy(out, in); err != nil {
		out.Close()
		os.Remove(dst)
		return err
	}
	return out.Close()
}
