// SPDX-License-Identifier: Apache-2.0
package dist

// The package's provenance (review R08: "no manifest, signed digest, SBOM
// or source commit with the tarball"; R12: no SBOM or third-party license
// bundle in the archive). Every Linux package carries, under
// share/doc/umbravox/:
//
//   BUILD-INFO.json          the package bound to its build: status, version,
//                            target, profile, the source identity (commit,
//                            tree, dirty flag and digest, commit time), the
//                            registry, the toolchain, and the SHA-256 of
//                            the SBOM, the notices and every license text
//   sbom.cdx.json            the package SBOM (CycloneDX 1.5, PackageSBOM)
//   THIRD-PARTY-NOTICES.txt  the index of the third-party components (Notices)
//   licenses/<file>          the license texts (WriteLicenseBundle)
//
// The guest's packaging step writes them (`umbravox-vm provenance generate`)
// and checks the extracted package with the same code the host uses
// (`umbravox-vm provenance verify`); the host reads them from the archive
// (InspectPackage) and refuses a package whose BUILD-INFO.json is broken,
// names another source, target, profile, version or registry than the
// build's, or whose digests do not match the bytes beside it. A package
// cannot hold its own archive digest; dist/BUILD-MANIFEST.json holds the
// package digest and the same source identity, which is the binding.

import (
	"bytes"
	"crypto/sha256"
	"encoding/hex"
	"encoding/json"
	"fmt"
	"os"
	"path/filepath"
	"regexp"
	"sort"
	"strings"
)

// Members of the package's provenance, relative to the package root.
const (
	BuildInfoFile = "share/doc/umbravox/BUILD-INFO.json"
	SBOMFile      = "share/doc/umbravox/sbom.cdx.json"
	NoticesFile   = "share/doc/umbravox/THIRD-PARTY-NOTICES.txt"
)

// FileRef names a file of the package and the SHA-256 of its bytes.
type FileRef struct {
	Path   string `json:"path"`
	SHA256 string `json:"sha256"`
}

// LicensesRef names the license directory and every text in it.
type LicensesRef struct {
	Dir   string        `json:"dir"`
	Texts []LicenseFile `json:"texts"`
}

// BuildInfo is the package's BUILD-INFO.json.
type BuildInfo struct {
	Schema    int               `json:"schema"`
	Status    string            `json:"status"`
	Version   string            `json:"version"`
	Target    string            `json:"target"`
	Profile   string            `json:"profile"`
	Source    Source            `json:"source"`
	Registry  RegistryRef       `json:"registry"`
	Toolchain map[string]string `json:"toolchain"`
	SBOM      FileRef           `json:"sbom"`
	Notices   FileRef           `json:"notices"`
	Licenses  LicensesRef       `json:"licenses"`
}

// ProvenanceRef is what the stage record and the manifest carry of a
// package's provenance: the digests of the SBOM and the notices and the
// number of license texts, which must equal what the host measures on
// the archive.
type ProvenanceRef struct {
	SBOMSHA256    string `json:"sbom_sha256"`
	NoticesSHA256 string `json:"notices_sha256"`
	LicenseTexts  int    `json:"license_texts"`
}

// Binding is what a package's BUILD-INFO.json must say: the build's
// version, target, profile, source identity and registry.
type Binding struct {
	Version  string
	Target   string
	Profile  string
	Source   Source
	Registry RegistryRef
}

// PackageProvenance is the provenance of one package as read (from the
// archive on the host, or from the extracted package in the guest).
type PackageProvenance struct {
	Info    BuildInfo
	SBOM    []byte
	Notices []byte
	Texts   map[string][]byte // by file name under licenses/
}

var (
	hex40 = regexp.MustCompile(`^[0-9a-f]{40}$`)
	hex64 = regexp.MustCompile(`^[0-9a-f]{64}$`)
	// toolchainKeys are measured by the guest's packaging step.
	toolchainKeys = []string{"ghc", "cabal", "gcc", "glibc", "vm_system"}
)

// Validate checks the provenance on its own terms (structure, the digests
// against the bytes beside them, the SBOM as a document of this package)
// and against the build it must belong to (want). It returns the record
// the stage and the manifest carry.
func (p PackageProvenance) Validate(want Binding) (ProvenanceRef, error) {
	ref, err := p.checkSelf()
	if err != nil {
		return ref, err
	}
	return ref, p.checkBinding(want)
}

// parseBuildInfo reads BUILD-INFO.json strictly.
func parseBuildInfo(data []byte) (BuildInfo, error) {
	var bi BuildInfo
	dec := json.NewDecoder(bytes.NewReader(data))
	dec.DisallowUnknownFields()
	if err := dec.Decode(&bi); err != nil {
		return bi, fmt.Errorf("%s: %w", BuildInfoFile, err)
	}
	if dec.More() {
		return bi, fmt.Errorf("%s: trailing data", BuildInfoFile)
	}
	return bi, nil
}

// checkSelf judges the provenance on its own terms: the record's fields,
// the digests against the bytes beside them, the SBOM as a document of
// this package, the license texts against the record and the notices.
func (p PackageProvenance) checkSelf() (ProvenanceRef, error) {
	if err := p.checkRecord(); err != nil {
		return ProvenanceRef{}, err
	}
	if err := p.checkFiles(); err != nil {
		return ProvenanceRef{}, err
	}
	return ProvenanceRef{SBOMSHA256: p.Info.SBOM.SHA256, NoticesSHA256: p.Info.Notices.SHA256, LicenseTexts: len(p.Texts)}, p.checkTexts()
}

// checkRecord is BUILD-INFO.json as a record: its fixed fields, the source
// identity, the registry, the toolchain and the paths of the members.
func (p PackageProvenance) checkRecord() error {
	for _, check := range []func() error{
		p.checkHeader, p.checkSourceNames, p.checkSourceDirt,
		p.checkRegistryAndToolchain, p.checkMemberPaths,
	} {
		if err := check(); err != nil {
			return err
		}
	}
	return nil
}

func (p PackageProvenance) checkHeader() error {
	bi := p.Info
	switch {
	case bi.Schema != 1:
		return fmt.Errorf("%s: schema %d", BuildInfoFile, bi.Schema)
	case bi.Status != Status:
		return fmt.Errorf("%s: status %q, want %q", BuildInfoFile, bi.Status, Status)
	case bi.Version == "" || bi.Target == "" || bi.Profile == "":
		return fmt.Errorf("%s: version, target or profile missing", BuildInfoFile)
	}
	return nil
}

func (p PackageProvenance) checkSourceNames() error {
	s := p.Info.Source
	switch {
	case !hex40.MatchString(s.Commit) || !hex40.MatchString(s.Tree):
		return fmt.Errorf("%s: source commit %q or tree %q is not a git object name", BuildInfoFile, s.Commit, s.Tree)
	case s.CommitTime <= 0:
		return fmt.Errorf("%s: source commit time %d", BuildInfoFile, s.CommitTime)
	}
	return nil
}

func (p PackageProvenance) checkSourceDirt() error {
	s := p.Info.Source
	switch {
	case s.Dirty && !hex64.MatchString(s.DirtyDigest):
		return fmt.Errorf("%s: dirty build without a 64-hex digest of the dirty tree", BuildInfoFile)
	case !s.Dirty && s.DirtyDigest != "":
		return fmt.Errorf("%s: clean build with a dirty digest", BuildInfoFile)
	case len(s.DirtyFiles) != 0:
		return fmt.Errorf("%s: the package names dirty files; the manifest does", BuildInfoFile)
	}
	return nil
}

func (p PackageProvenance) checkRegistryAndToolchain() error {
	bi := p.Info
	if bi.Registry.Path == "" || bi.Registry.Revision == "" || !hex64.MatchString(bi.Registry.SHA256) {
		return fmt.Errorf("%s: registry path, revision or digest missing", BuildInfoFile)
	}
	for _, k := range toolchainKeys {
		if strings.TrimSpace(bi.Toolchain[k]) == "" {
			return fmt.Errorf("%s: toolchain %s missing", BuildInfoFile, k)
		}
	}
	return nil
}

func (p PackageProvenance) checkMemberPaths() error {
	bi := p.Info
	if bi.SBOM.Path != SBOMFile || bi.Notices.Path != NoticesFile || bi.Licenses.Dir != PackageLicensesDir {
		return fmt.Errorf("%s: the SBOM, the notices or the licenses are not at %s, %s, %s", BuildInfoFile, SBOMFile, NoticesFile, PackageLicensesDir)
	}
	if len(bi.Licenses.Texts) == 0 {
		return fmt.Errorf("%s: no license text", BuildInfoFile)
	}
	return nil
}

// checkFiles is the bytes beside the record: the SBOM and the notices must
// be there with the digests the record names, and the SBOM must be the
// document of this version and build time.
func (p PackageProvenance) checkFiles() error {
	bi := p.Info
	if err := p.checkFileDigests(); err != nil {
		return err
	}
	if err := ValidatePackageSBOM(p.SBOM, bi.Version, bi.Source.CommitTime); err != nil {
		return fmt.Errorf("%s: %w", SBOMFile, err)
	}
	if !bytes.Contains(p.Notices, []byte("UmbraVOX "+bi.Version+" ("+bi.Target)) || !bytes.Contains(p.Notices, []byte("License: ")) {
		return fmt.Errorf("%s: not the notices of %s %s", NoticesFile, bi.Version, bi.Target)
	}
	return nil
}

// checkFileDigests: the members are there with the recorded digests.
func (p PackageProvenance) checkFileDigests() error {
	bi := p.Info
	if len(p.SBOM) == 0 || len(p.Notices) == 0 || len(p.Texts) == 0 {
		return fmt.Errorf("package without its SBOM, notices or license texts")
	}
	if got := digest(p.SBOM); got != bi.SBOM.SHA256 {
		return fmt.Errorf("%s: SBOM sha256 %s, the package's is %s", BuildInfoFile, bi.SBOM.SHA256, got)
	}
	if got := digest(p.Notices); got != bi.Notices.SHA256 {
		return fmt.Errorf("%s: notices sha256 %s, the package's is %s", BuildInfoFile, bi.Notices.SHA256, got)
	}
	return nil
}

// checkTexts: every text the record lists is in the package with its
// digest and named by the notices, listed once, and nothing unlisted is
// there.
func (p PackageProvenance) checkTexts() error {
	seen := map[string]bool{}
	for _, t := range p.Info.Licenses.Texts {
		if err := p.checkText(t, seen); err != nil {
			return err
		}
		seen[t.File] = true
	}
	for f := range p.Texts {
		if !seen[f] {
			return fmt.Errorf("%s: the package holds %s, which is not listed", BuildInfoFile, PackageLicensesDir+"/"+f)
		}
	}
	return nil
}

// unsafeTextName reports whether a license text name is not a plain file name.
func unsafeTextName(name string) bool {
	return name == "" || strings.ContainsAny(name, "/\\\n") || name == "." || name == ".."
}

// checkText checks one listed license text; seen holds those before it.
func (p PackageProvenance) checkText(t LicenseFile, seen map[string]bool) error {
	body, ok := p.Texts[t.File]
	switch {
	case unsafeTextName(t.File):
		return fmt.Errorf("%s: license text name %q", BuildInfoFile, t.File)
	case seen[t.File]:
		return fmt.Errorf("%s: license text %s listed twice", BuildInfoFile, t.File)
	case !ok:
		return fmt.Errorf("%s: license text %s is not in the package", BuildInfoFile, t.File)
	case digest(body) != t.SHA256:
		return fmt.Errorf("%s: license text %s sha256 %s, the package's is %s", BuildInfoFile, t.File, t.SHA256, digest(body))
	case !bytes.Contains(p.Notices, []byte("Text:    licenses/"+t.File+"\n")):
		return fmt.Errorf("%s: does not name %s", NoticesFile, t.File)
	}
	return nil
}

func (p PackageProvenance) checkBinding(want Binding) error {
	if err := p.checkBuildBinding(want); err != nil {
		return err
	}
	if err := p.checkSourceBinding(want.Source); err != nil {
		return err
	}
	return p.checkRegistryBinding(want.Registry)
}

func (p PackageProvenance) checkBuildBinding(want Binding) error {
	bi := p.Info
	switch {
	case bi.Version != want.Version:
		return fmt.Errorf("%s: version %s, the build's is %s", BuildInfoFile, bi.Version, want.Version)
	case bi.Target != want.Target:
		return fmt.Errorf("%s: target %s, the build's is %s", BuildInfoFile, bi.Target, want.Target)
	case bi.Profile != want.Profile:
		return fmt.Errorf("%s: profile %s, the build's is %s", BuildInfoFile, bi.Profile, want.Profile)
	}
	return nil
}

func (p PackageProvenance) checkSourceBinding(want Source) error {
	bi := p.Info
	switch {
	case bi.Source.Commit != want.Commit || bi.Source.Tree != want.Tree:
		return fmt.Errorf("%s: built from commit %s (tree %s), the build's source is %s (tree %s)", BuildInfoFile, bi.Source.Commit, bi.Source.Tree, want.Commit, want.Tree)
	case bi.Source.Dirty != want.Dirty:
		return fmt.Errorf("%s: built from a %s tree, the build's source is %s", BuildInfoFile, dirtyWord(bi.Source.Dirty), dirtyWord(want.Dirty))
	case bi.Source.DirtyDigest != want.DirtyDigest:
		return fmt.Errorf("%s: built from a dirty tree with digest %s, the build's is %s", BuildInfoFile, bi.Source.DirtyDigest, want.DirtyDigest)
	case bi.Source.CommitTime != want.CommitTime:
		return fmt.Errorf("%s: source commit time %d, the build's is %d", BuildInfoFile, bi.Source.CommitTime, want.CommitTime)
	}
	return nil
}

func (p PackageProvenance) checkRegistryBinding(want RegistryRef) error {
	bi := p.Info
	switch {
	case bi.Registry.Path != want.Path:
		return fmt.Errorf("%s: registry %s, the build's is %s", BuildInfoFile, bi.Registry.Path, want.Path)
	case bi.Registry.Revision != want.Revision || bi.Registry.SHA256 != want.SHA256:
		return fmt.Errorf("%s: registry %s (%s), the build's is %s (%s)", BuildInfoFile, bi.Registry.Revision, bi.Registry.SHA256, want.Revision, want.SHA256)
	}
	return nil
}

func dirtyWord(dirty bool) string {
	if dirty {
		return "dirty"
	}
	return "clean"
}

// digest is the SHA-256 of b as lower-case hex.
func digest(b []byte) string {
	s := sha256.Sum256(b)
	return hex.EncodeToString(s[:])
}

// ValidateProvenanceRecord refuses a record (the stage's or the manifest's)
// that is missing or differs from what the package holds.
func ValidateProvenanceRecord(recorded *ProvenanceRef, measured ProvenanceRef) error {
	if recorded == nil {
		return fmt.Errorf("no provenance record (sbom sha256 %s, notices sha256 %s, %d license texts)", measured.SBOMSHA256, measured.NoticesSHA256, measured.LicenseTexts)
	}
	if *recorded != measured {
		return fmt.Errorf("the provenance record (sbom %s, notices %s, %d texts) differs from the package's (sbom %s, notices %s, %d texts)",
			recorded.SBOMSHA256, recorded.NoticesSHA256, recorded.LicenseTexts, measured.SBOMSHA256, measured.NoticesSHA256, measured.LicenseTexts)
	}
	return nil
}

// ReadPackageDir reads the provenance of an extracted package directory
// (the guest's installed check of the exact bytes it will ship).
func ReadPackageDir(dir string) (PackageProvenance, error) {
	var p PackageProvenance
	err := readProvenanceFiles(func(rel string) ([]byte, error) {
		return os.ReadFile(filepath.Join(dir, filepath.FromSlash(rel)))
	}, func(each func(file string, body []byte) error) error {
		entries, err := os.ReadDir(filepath.Join(dir, filepath.FromSlash(PackageLicensesDir)))
		if err != nil {
			return err
		}
		for _, e := range entries {
			if e.IsDir() || e.Type()&os.ModeSymlink != 0 {
				return fmt.Errorf("%s/%s: not a regular file", PackageLicensesDir, e.Name())
			}
			body, err := os.ReadFile(filepath.Join(dir, filepath.FromSlash(PackageLicensesDir), e.Name()))
			if err != nil {
				return err
			}
			if err := each(e.Name(), body); err != nil {
				return err
			}
		}
		return nil
	}, &p)
	return p, err
}

// readProvenanceFiles fills p with the four provenance parts through the
// two readers: one file by name, and one walk of the license directory.
func readProvenanceFiles(file func(string) ([]byte, error), walk func(func(string, []byte) error) error, p *PackageProvenance) error {
	body, err := file(BuildInfoFile)
	if err != nil {
		return err
	}
	if p.Info, err = parseBuildInfo(body); err != nil {
		return err
	}
	if p.SBOM, err = file(SBOMFile); err != nil {
		return err
	}
	if p.Notices, err = file(NoticesFile); err != nil {
		return err
	}
	p.Texts = map[string][]byte{}
	return walk(func(f string, body []byte) error {
		if _, dup := p.Texts[f]; dup {
			return fmt.Errorf("%s/%s listed twice", PackageLicensesDir, f)
		}
		p.Texts[f] = body
		return nil
	})
}

// sortedTextNames lists the texts of a package by name.
func sortedTextNames(texts map[string][]byte) []string {
	names := make([]string, 0, len(texts))
	for n := range texts {
		names = append(names, n)
	}
	sort.Strings(names)
	return names
}

// WriteProvenance writes the provenance members of a package under dir
// (share/doc/umbravox/BUILD-INFO.json, sbom.cdx.json, THIRD-PARTY-NOTICES.txt
// and licenses/), for the build want with the components comps, the
// toolchain the guest measured and the build's SOURCE_DATE_EPOCH, and
// judges the result as the host judges the archive (Validate): what it
// would refuse is an error. The members are written before they are
// judged, so on refusal the partial output stays under dir and the caller
// must not package the directory (the packaging script fails and its trap
// removes the work directory): nothing is copied into a package without a
// complete, accepted provenance. The packaging script copies
// share/doc/umbravox/ into the package root.
func WriteProvenance(root, dir string, want Binding, comps []Component, epoch int64, toolchain map[string]string) (PackageProvenance, ProvenanceRef, error) {
	var p PackageProvenance
	var ref ProvenanceRef
	if want.Source.CommitTime != epoch {
		return p, ref, fmt.Errorf("SOURCE_DATE_EPOCH %d is not the source commit's time %d", epoch, want.Source.CommitTime)
	}
	if err := writeProvenanceMembers(root, dir, want, SortedComponents(comps), epoch, toolchain); err != nil {
		return p, ref, err
	}
	p, err := ReadPackageDir(dir)
	if err != nil {
		return p, ref, err
	}
	ref, err = p.Validate(want)
	return p, ref, err
}

// writeProvenanceMembers writes the SBOM, the notices, the license texts and
// BUILD-INFO.json under dir/share/doc/umbravox.
func writeProvenanceMembers(root, dir string, want Binding, comps []Component, epoch int64, toolchain map[string]string) error {
	sbom, err := PackageSBOM(want.Version, epoch, comps)
	if err != nil {
		return err
	}
	notices := Notices(want.Version, want.Target, comps)
	doc := filepath.Join(dir, filepath.FromSlash("share/doc/umbravox"))
	if err := os.MkdirAll(doc, 0o755); err != nil {
		return err
	}
	texts, err := WriteLicenseBundle(root, filepath.Join(doc, "licenses"), comps)
	if err != nil {
		return err
	}
	for name, body := range map[string][]byte{"sbom.cdx.json": sbom, "THIRD-PARTY-NOTICES.txt": notices} {
		if err := os.WriteFile(filepath.Join(doc, name), body, 0o644); err != nil {
			return err
		}
	}
	bi := BuildInfo{
		Schema: 1, Status: Status, Version: want.Version, Target: want.Target, Profile: want.Profile,
		Source:    want.Source,
		Registry:  want.Registry,
		Toolchain: toolchain,
		SBOM:      FileRef{Path: SBOMFile, SHA256: digest(sbom)},
		Notices:   FileRef{Path: NoticesFile, SHA256: digest(notices)},
		Licenses:  LicensesRef{Dir: PackageLicensesDir, Texts: texts},
	}
	data, err := json.MarshalIndent(bi, "", "  ")
	if err != nil {
		return err
	}
	return os.WriteFile(filepath.Join(doc, "BUILD-INFO.json"), append(data, '\n'), 0o644)
}
