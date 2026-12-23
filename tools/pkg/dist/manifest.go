// SPDX-License-Identifier: Apache-2.0
package dist

import (
	"bytes"
	"crypto/rand"
	"crypto/sha256"
	"encoding/hex"
	"encoding/json"
	"fmt"
	"io"
	"os"
	"os/exec"
	"path/filepath"
	"sort"
	"strings"
	"time"
)

// Status of every distributable this tool writes. Promotion to a release
// is a separate, owner-authorised step (T08, RELEASE-A, SIGN-01).
const Status = "UNSIGNED-DEVELOPMENT-NOT-PRODUCTION"

// Source identifies the exact source a build used.
type Source struct {
	Commit      string   `json:"commit"`
	Tree        string   `json:"tree"`
	Dirty       bool     `json:"dirty"`
	DirtyDigest string   `json:"dirty_digest,omitempty"`
	DirtyFiles  []string `json:"dirty_files,omitempty"`
	CommitTime  int64    `json:"commit_time"`
}

// RegistryRef binds the manifest to the registry the build used.
type RegistryRef struct {
	Path     string `json:"path"`
	Revision string `json:"revision"`
	SHA256   string `json:"sha256"`
}

// Manifest is dist/BUILD-MANIFEST.json.
type Manifest struct {
	Schema   int         `json:"schema"`
	Status   string      `json:"status"`
	RunToken string      `json:"run_token"`
	Created  string      `json:"created"`
	Version  string      `json:"version"`
	Source   Source      `json:"source"`
	Registry RegistryRef `json:"registry"`
	Targets  []Artifact  `json:"targets"`
	// Research targets: listed, never built, never a supported package.
	ResearchNotBuilt []string `json:"research_not_built"`
}

// NewRunToken returns a fresh random run identifier.
func NewRunToken() (string, error) {
	b := make([]byte, 16)
	if _, err := rand.Read(b); err != nil {
		return "", err
	}
	return hex.EncodeToString(b), nil
}

// SourceIdentity reads the checkout's commit, tree and dirty state.
func SourceIdentity(root string) (Source, error) {
	var s Source
	var err error
	if s.Commit, err = git(root, "rev-parse", "HEAD"); err != nil {
		return s, err
	}
	if s.Tree, err = git(root, "rev-parse", "HEAD^{tree}"); err != nil {
		return s, err
	}
	ct, err := git(root, "log", "-1", "--format=%ct", "HEAD")
	if err != nil {
		return s, err
	}
	if _, err := fmt.Sscan(ct, &s.CommitTime); err != nil {
		return s, fmt.Errorf("commit time %q: %w", ct, err)
	}
	status, err := git(root, "status", "--porcelain=v1", "--untracked-files=all")
	if err != nil {
		return s, err
	}
	if status == "" {
		return s, nil
	}
	s.Dirty = true
	s.DirtyFiles = strings.Split(status, "\n")
	s.DirtyDigest, err = dirtyDigest(root, status)
	return s, err
}

// dirtyDigest is the digest of a dirty tree. Neither status nor diff says
// what an untracked file holds, so their contents are added; a tree with
// only tracked changes hashes to what it did without that part.
func dirtyDigest(root, status string) (string, error) {
	diff, err := git(root, "diff", "HEAD", "--binary")
	if err != nil {
		return "", err
	}
	untracked, err := untrackedDigests(root)
	if err != nil {
		return "", err
	}
	h := sha256.Sum256([]byte(status + "\n" + diff + untracked))
	return hex.EncodeToString(h[:]), nil
}

// untrackedDigests names every untracked, not ignored file with its kind and
// the SHA-256 of its content (of its target, for a link). NUL separates the
// fields, so no file name can imitate another entry. Anything else (a nested
// repository, a pipe) or an unreadable file is an error: never left out.
func untrackedDigests(root string) (string, error) {
	list, err := git(root, "ls-files", "--others", "--exclude-standard", "-z")
	if err != nil {
		return "", err
	}
	var b strings.Builder
	for _, name := range strings.Split(list, "\x00") {
		if name == "" {
			continue
		}
		kind, data, err := untrackedContent(filepath.Join(root, name))
		if err != nil {
			return "", fmt.Errorf("untracked %q: %w", name, err)
		}
		sum := sha256.Sum256(data)
		fmt.Fprintf(&b, "\x00%s\x00%s\x00%x", name, kind, sum)
	}
	return b.String(), nil
}

// untrackedContent is the kind of a file, as git would record it, and the
// bytes it would record.
func untrackedContent(path string) (string, []byte, error) {
	info, err := os.Lstat(path)
	if err != nil {
		return "", nil, err
	}
	if info.Mode()&os.ModeSymlink != 0 {
		target, err := os.Readlink(path)
		return "120000", []byte(target), err
	}
	if !info.Mode().IsRegular() {
		return "", nil, fmt.Errorf("not a file or link (%s)", info.Mode())
	}
	kind := "100644"
	if info.Mode()&0o100 != 0 {
		kind = "100755"
	}
	data, err := os.ReadFile(path)
	return kind, data, err
}

func git(root string, args ...string) (string, error) {
	cmd := exec.Command("git", append([]string{"-C", root}, args...)...)
	var out, errb bytes.Buffer
	cmd.Stdout, cmd.Stderr = &out, &errb
	if err := cmd.Run(); err != nil {
		return "", fmt.Errorf("git %s: %v: %s", strings.Join(args, " "), err, strings.TrimSpace(errb.String()))
	}
	return strings.TrimRight(out.String(), "\n"), nil
}

// Quarantine moves an existing dist/ out of the way before a build, so a
// failed build never leaves an earlier generation that looks current. The
// earlier generation is kept in build/dist-previous/ with a marker file.
// Leftover partial directories of interrupted builds are removed.
func Quarantine(root string) error {
	partials, _ := filepath.Glob(filepath.Join(root, "dist.partial-*"))
	for _, p := range partials {
		if err := os.RemoveAll(p); err != nil {
			return err
		}
	}
	cur := filepath.Join(root, "dist")
	if _, err := os.Lstat(cur); os.IsNotExist(err) {
		return nil
	}
	prev := filepath.Join(root, "build", "dist-previous")
	if err := os.RemoveAll(prev); err != nil {
		return err
	}
	if err := os.MkdirAll(filepath.Dir(prev), 0o755); err != nil {
		return err
	}
	if err := os.Rename(cur, prev); err != nil {
		return err
	}
	note := "PREVIOUS generation, NOT CURRENT: moved here when a new ./uv build started.\n" +
		"It is kept for comparison only; the current build output is dist/ when that build succeeds.\n"
	return os.WriteFile(filepath.Join(prev, "PREVIOUS-NOT-CURRENT.txt"), []byte(note), 0o644)
}

// Finalize writes the validated packages, SHA256SUMS and
// BUILD-MANIFEST.json into a partial directory and renames it to dist/.
// dist/ must not exist (Quarantine ran at the start of this build); if it
// does, another build wrote it meanwhile and this one fails.
func Finalize(root string, m Manifest, artifacts []Artifact) error {
	tmp := filepath.Join(root, "dist.partial-"+m.RunToken)
	if err := os.Mkdir(tmp, 0o755); err != nil {
		return err
	}
	ok := false
	defer func() {
		if !ok {
			os.RemoveAll(tmp)
		}
	}()
	m.Targets = sortedArtifacts(artifacts)
	if err := writeDist(tmp, m); err != nil {
		return err
	}
	final := filepath.Join(root, "dist")
	if _, err := os.Lstat(final); err == nil {
		return fmt.Errorf("dist/ appeared during this build (concurrent output); refusing to replace it")
	}
	if err := os.Rename(tmp, final); err != nil {
		return err
	}
	ok = true
	return nil
}

// writeDist writes the packages, SHA256SUMS and the manifest of m into dir.
func writeDist(dir string, m Manifest) error {
	for _, a := range m.Targets {
		if err := copyVerified(a.stagedFile, filepath.Join(dir, filepath.FromSlash(a.Path)), a.SHA256); err != nil {
			return err
		}
	}
	if err := writeSums(dir, m.Targets); err != nil {
		return err
	}
	data, err := json.MarshalIndent(m, "", "  ")
	if err != nil {
		return err
	}
	return writeSynced(filepath.Join(dir, "BUILD-MANIFEST.json"), append(data, '\n'))
}

// NewManifest assembles the manifest fields known before finalisation.
func NewManifest(token, version string, src Source, reg *Registry) Manifest {
	return Manifest{
		Schema: 1, Status: Status, RunToken: token,
		Created: time.Now().UTC().Format(time.RFC3339),
		Version: version, Source: src,
		Registry:         RegistryRef{Path: RegistryPath, Revision: reg.Revision, SHA256: reg.SHA256},
		ResearchNotBuilt: reg.Research(),
	}
}

// Artifact returns the package of target in the manifest.
func (m *Manifest) Artifact(target string) (Artifact, bool) {
	for _, a := range m.Targets {
		if a.Target == target {
			return a, true
		}
	}
	return Artifact{}, false
}

func copyVerified(src, dst, want string) error {
	if err := os.MkdirAll(filepath.Dir(dst), 0o755); err != nil {
		return err
	}
	in, err := os.Open(src)
	if err != nil {
		return err
	}
	defer in.Close()
	out, err := os.OpenFile(dst, os.O_WRONLY|os.O_CREATE|os.O_EXCL, 0o644)
	if err != nil {
		return err
	}
	h := sha256.New()
	_, cerr := io.Copy(io.MultiWriter(out, h), in)
	serr := out.Sync()
	if err := firstErr(cerr, serr, out.Close()); err != nil {
		return err
	}
	if got := hex.EncodeToString(h.Sum(nil)); got != want {
		return fmt.Errorf("%s changed while copying (sha256 %s, validated %s)", src, got, want)
	}
	return nil
}

func writeSums(dir string, arts []Artifact) error {
	var b strings.Builder
	for _, a := range arts {
		fmt.Fprintf(&b, "%s  %s\n", a.SHA256, a.Path)
	}
	return writeSynced(filepath.Join(dir, "SHA256SUMS"), []byte(b.String()))
}

func writeSynced(p string, data []byte) error {
	f, err := os.OpenFile(p, os.O_WRONLY|os.O_CREATE|os.O_EXCL, 0o644)
	if err != nil {
		return err
	}
	_, werr := f.Write(data)
	return firstErr(werr, f.Sync(), f.Close())
}

func firstErr(errs ...error) error {
	for _, e := range errs {
		if e != nil {
			return e
		}
	}
	return nil
}

// Verify re-checks dist/ against the registry and the checkout: the
// manifest parses and is a development build of the current registry and
// source, every required target is present exactly once, SHA256SUMS and
// the manifest agree with the files' digests, no other file is present and
// every package passes CheckArchive. It is the `./uv check dist` gate.
func Verify(root string, reg *Registry, src Source) (*Manifest, error) {
	dir := filepath.Join(root, "dist")
	m, err := readManifest(filepath.Join(dir, "BUILD-MANIFEST.json"))
	if err != nil {
		return nil, err
	}
	if err := m.checkBinding(reg, src); err != nil {
		return m, err
	}
	if err := m.checkTargets(dir, reg); err != nil {
		return m, err
	}
	if err := checkSums(dir, m.Targets); err != nil {
		return m, err
	}
	return m, checkFileSet(dir, m.Targets)
}

func readManifest(p string) (*Manifest, error) {
	data, err := os.ReadFile(p)
	if err != nil {
		return nil, fmt.Errorf("no current build manifest: %w", err)
	}
	dec := json.NewDecoder(bytes.NewReader(data))
	dec.DisallowUnknownFields()
	var m Manifest
	if err := dec.Decode(&m); err != nil {
		return nil, fmt.Errorf("BUILD-MANIFEST.json: %w", err)
	}
	return &m, nil
}

func (m *Manifest) checkBinding(reg *Registry, src Source) error {
	switch {
	case m.Schema != 1:
		return fmt.Errorf("manifest schema %d", m.Schema)
	case m.Status != Status:
		return fmt.Errorf("manifest status %q", m.Status)
	case m.Registry.SHA256 != reg.SHA256:
		return fmt.Errorf("stale: built with target registry %s, current registry is %s", m.Registry.SHA256, reg.SHA256)
	case m.Source.Commit != src.Commit:
		return fmt.Errorf("stale: built from commit %s, checkout is at %s", m.Source.Commit, src.Commit)
	case m.Source.Dirty != src.Dirty || m.Source.DirtyDigest != src.DirtyDigest:
		return fmt.Errorf("stale: the working tree changed since this build (built dirty=%v, now dirty=%v)", m.Source.Dirty, src.Dirty)
	}
	return nil
}

func (m *Manifest) checkTargets(dir string, reg *Registry) error {
	byID := map[string]Artifact{}
	for _, a := range m.Targets {
		if _, dup := byID[a.Target]; dup {
			return fmt.Errorf("target %s listed twice", a.Target)
		}
		byID[a.Target] = a
	}
	for _, t := range reg.Required() {
		a, ok := byID[t.ID]
		if !ok {
			return fmt.Errorf("required target %s missing from dist/", t.ID)
		}
		if err := m.checkPackage(dir, t, a); err != nil {
			return err
		}
		delete(byID, t.ID)
	}
	for id := range byID {
		return fmt.Errorf("target %s is not a required target of the registry", id)
	}
	return nil
}

// checkPackage checks one required target's artifact in dir.
func (m *Manifest) checkPackage(dir string, t Target, a Artifact) error {
	if a.Path != t.ID+"/"+t.ArtifactName(m.Version) || a.Profile != t.Profile {
		return fmt.Errorf("target %s: path %q profile %q do not match the registry", t.ID, a.Path, a.Profile)
	}
	file := filepath.Join(dir, filepath.FromSlash(a.Path))
	info, err := InspectPackage(file, t.RootDir(m.Version), Binding{
		Version: m.Version, Target: t.ID, Profile: t.Profile, Source: m.Source, Registry: m.Registry})
	if err != nil {
		return err
	}
	// The manifest's hardening record must be what the package's ELF
	// says (REV-D4): a record that claims a state the bytes do not
	// have is refused like a wrong digest.
	if err := ValidateHardening(a.Hardening, info.Hardening); err != nil {
		return fmt.Errorf("%s: %w", a.Path, err)
	}
	// The manifest's provenance record must be what the package holds
	// (review R08/R12), and the package must name this manifest's
	// source and registry (InspectPackage).
	if err := ValidateProvenanceRecord(&a.Provenance, info.Provenance); err != nil {
		return fmt.Errorf("%s: %w", a.Path, err)
	}
	return nil
}

func checkSums(dir string, arts []Artifact) error {
	data, err := os.ReadFile(filepath.Join(dir, "SHA256SUMS"))
	if err != nil {
		return err
	}
	var want strings.Builder
	for _, a := range sortedArtifacts(arts) {
		fmt.Fprintf(&want, "%s  %s\n", a.SHA256, a.Path)
	}
	if string(data) != want.String() {
		return fmt.Errorf("SHA256SUMS does not match BUILD-MANIFEST.json")
	}
	for _, a := range arts {
		size, sum, err := fileDigest(filepath.Join(dir, filepath.FromSlash(a.Path)))
		if err != nil {
			return err
		}
		if sum != a.SHA256 || size != a.Size {
			return fmt.Errorf("%s: sha256 %s size %d, manifest says %s size %d", a.Path, sum, size, a.SHA256, a.Size)
		}
	}
	return nil
}

func checkFileSet(dir string, arts []Artifact) error {
	allowed := map[string]bool{"BUILD-MANIFEST.json": true, "SHA256SUMS": true}
	for _, a := range arts {
		allowed[a.Path] = true
	}
	var extra []string
	err := filepath.WalkDir(dir, func(p string, d os.DirEntry, err error) error {
		if err != nil {
			return err
		}
		rel, _ := filepath.Rel(dir, p)
		rel = filepath.ToSlash(rel)
		if d.IsDir() {
			return nil
		}
		if !d.Type().IsRegular() || !allowed[rel] {
			extra = append(extra, rel)
		}
		return nil
	})
	if err != nil {
		return err
	}
	if len(extra) > 0 {
		sort.Strings(extra)
		return fmt.Errorf("unexpected files in dist/: %s", strings.Join(extra, ", "))
	}
	return nil
}
