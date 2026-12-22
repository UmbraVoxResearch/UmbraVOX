// SPDX-License-Identifier: Apache-2.0
package dist

// CycloneDX 1.5 JSON structures — hand-built, no external library. The
// package SBOM (review R08/R12) and `./uv sbom` (build/sbom.cdx.json) share
// them and the component readers below.

import (
	"bytes"
	"encoding/json"
	"errors"
	"fmt"
	"path"
	"regexp"
	"sort"
	"strings"
	"time"
)

type CDXBOM struct {
	BOMFormat   string         `json:"bomFormat"`
	SpecVersion string         `json:"specVersion"`
	Version     int            `json:"version"`
	Metadata    CDXMetadata    `json:"metadata"`
	Components  []CDXComponent `json:"components"`
}

type CDXMetadata struct {
	Timestamp string           `json:"timestamp"`
	Tools     []CDXTool        `json:"tools"`
	Component CDXMetaComponent `json:"component"`
}

type CDXTool struct {
	Name    string `json:"name"`
	Version string `json:"version"`
}

type CDXMetaComponent struct {
	Type    string `json:"type"`
	Name    string `json:"name"`
	Version string `json:"version"`
}

type CDXComponent struct {
	Type        string             `json:"type"`
	Name        string             `json:"name"`
	Version     string             `json:"version"`
	Description string             `json:"description,omitempty"`
	Hashes      []CDXHash          `json:"hashes,omitempty"`
	Licenses    []CDXLicenseChoice `json:"licenses,omitempty"`
	PURL        string             `json:"purl,omitempty"`
	Properties  []CDXProperty      `json:"properties,omitempty"`
}

type CDXHash struct {
	Alg     string `json:"alg"`
	Content string `json:"content"`
}

// CDXLicenseChoice is one entry of a component's licenses: a single SPDX
// identifier, or an expression (an alternative, or a license with an
// exception such as "GPL-3.0-or-later WITH GCC-exception-3.1").
type CDXLicenseChoice struct {
	License    *CDXLicense `json:"license,omitempty"`
	Expression string      `json:"expression,omitempty"`
}

type CDXLicense struct {
	ID string `json:"id"`
}

type CDXProperty struct {
	Name  string `json:"name"`
	Value string `json:"value"`
}

const (
	cdxSpecVersion  = "1.5"
	sbomToolName    = "umbravox-vm"
	sbomToolVersion = "1.0.0"
)

// Component is one third-party component of a package as the package SBOM
// and the license index (THIRD-PARTY-NOTICES.txt) describe it: the SBOM
// entry, the group it belongs to, the license as shipped, the license
// texts that travel with it (files under the package's licenses/) and its
// copyright notice, or where the notices are.
type Component struct {
	CDX       CDXComponent
	Group     string
	License   string
	Texts     []licenseText
	Copyright string
	Note      string
}

// ProvenanceComponents emits the SBOM components of the C the library
// links, from csrc/PROVENANCE.tsv: one component per linked C source of
// our own making or of the vendored krmllib (extracted C with its
// adapter, CryptoGen link-probe stubs, krmllib) and one per vendored
// library that has a linked file (HACL*, mlkem-native, fiat-crypto), with
// its package URL. Every extracted, adapter or krmllib file carries its
// SHA-256; a file of our own making carries no package URL. A registry
// that cannot be read is an error, and so is a linked row of an origin
// without a component rule (only our own hand-written C, origin own, is
// deliberately not one).
func ProvenanceComponents(root string) ([]CDXComponent, error) {
	comps, err := CComponents(root)
	if err != nil {
		return nil, err
	}
	out := make([]CDXComponent, 0, len(comps))
	for _, c := range comps {
		out = append(out, c.CDX)
	}
	return out, nil
}

// CComponents is ProvenanceComponents with the license information of
// each component (license bundle).
func CComponents(root string) ([]Component, error) {
	rows, problems, err := ReadProvenance(root)
	if err != nil {
		return nil, err
	}
	if len(problems) > 0 {
		return nil, fmt.Errorf("%s: %d malformed row(s), first: %s", ProvenancePath, len(problems), problems[0])
	}
	var comps []Component
	vendored := map[string]bool{}
	for _, r := range rows {
		if r.Role == "unused" || r.Role == "test-oracle" { // not in a shipped executable
			continue
		}
		e, ok := originLicenses[r.Origin]
		if !ok {
			return nil, fmt.Errorf("%s:%d: origin %q has no license entry", ProvenancePath, r.Line, r.Origin)
		}
		own, err := rowComponents(root, r, e, vendored)
		if err != nil {
			return nil, err
		}
		comps = append(comps, own...)
	}
	return append(comps, vendoredComponents(vendored)...), nil
}

// rowComponents is the component of one linked row, if it is one of its own;
// a row of a vendored library only marks it in vendored.
func rowComponents(root string, r ProvenanceRow, e licenseEntry, vendored map[string]bool) ([]Component, error) {
	switch r.Origin {
	case "extracted", "adapter", "krmllib":
		c, err := fileComponent(root, r, e)
		if err != nil {
			return nil, err
		}
		return []Component{c}, nil
	case "cryptogen":
		return []Component{{CDX: CDXComponent{Type: "library",
			Name: "cryptogen-" + strings.TrimSuffix(path.Base(r.Path), ".c"), Version: "0.0.0",
			Description: r.Role + ", " + r.Path, Licenses: e.choices()},
			Group: "C component", License: e.expression(), Texts: e.Texts, Copyright: e.Copyright}}, nil
	case "hacl", "fiat", "mlkem-native":
		vendored[r.Origin] = true
	case "unverified":
		c, err := unverifiedComponent(root, r)
		if err != nil {
			return nil, err
		}
		return []Component{c}, nil
	case "own":
		// Our hand-written C (the bridges over HACL*, the helpers, the
		// mlkem-native adapter): UmbraVOX itself, not a third-party
		// component. The one origin of a linked row that is deliberately
		// not one; every other is an error, never a silent omission.
	default:
		return nil, fmt.Errorf("%s:%d: linked row of origin %q has no component rule", ProvenancePath, r.Line, r.Origin)
	}
	return nil, nil
}

// fileComponent is a component of our own extracted, adapter or krmllib C,
// identified by the file's hash.
func fileComponent(root string, r ProvenanceRow, e licenseEntry) (Component, error) {
	h, err := fileSHA256(path.Join(root, r.Path))
	if err != nil {
		return Component{}, err
	}
	name := "umbravox-" + r.Origin + "-" + strings.TrimSuffix(path.Base(r.Path), path.Ext(r.Path))
	desc := r.Origin + " C, " + r.Path
	switch r.Origin {
	case "krmllib":
		name = "karamel-krmllib-" + strings.TrimSuffix(path.Base(r.Path), ".c")
		desc = "KaRaMeL runtime, vendored (csrc/krml/KRMLLIB.txt), " + r.Path
	case "extracted":
		desc = "C extracted by KaRaMeL from verified Low* (csrc/extracted/MANIFEST.txt), " + r.Path
	case "adapter":
		desc = "hand-written FFI adapter over extracted C, " + r.Path
	}
	return Component{CDX: CDXComponent{Type: "library", Name: name, Version: "0.0.0",
		Description: desc, Hashes: []CDXHash{{Alg: "SHA-256", Content: h}}, Licenses: e.choices()},
		Group: "C component", License: e.expression(), Texts: e.Texts, Copyright: e.Copyright}, nil
}

// unverifiedComponent: labelled third-party but not shown to be
// (csrc/PROVENANCE.tsv): listed by its own hash, never under the claimed
// upstream's name, and without a licence.
func unverifiedComponent(root string, r ProvenanceRow) (Component, error) {
	h, err := fileSHA256(path.Join(root, r.Path))
	if err != nil {
		return Component{}, err
	}
	return Component{CDX: CDXComponent{Type: "library",
		Name: "unverified-" + strings.TrimSuffix(path.Base(r.Path), path.Ext(r.Path)), Version: "0.0.0",
		Description: "origin unverified (labelled third-party but not shown to be; see csrc/PROVENANCE.tsv), " + r.Role + ", " + r.Path,
		Hashes:      []CDXHash{{Alg: "SHA-256", Content: h}}},
		Group: "C component", License: "origin unverified"}, nil
}

// vendoredComponents: each vendored library is one component with the package
// URL (purl) of the commit the tree holds, as the repository SBOM always
// named them: the correlation identifier a vulnerability scanner resolves.
// The PURLs are literals here, beside the sources they were read from.
func vendoredComponents(vendored map[string]bool) []Component {
	var comps []Component
	if vendored["hacl"] {
		// Source: https://github.com/hacl-star/hacl-star commit 504c298 (dist/gcc-compatible/).
		comps = append(comps, vendoredComponent(originLicenses["hacl"], CDXComponent{Type: "library", Name: "hacl-star", Version: "504c298",
			Description: "interim runtime C (csrc/hacl/); linked files: csrc/PROVENANCE.tsv",
			PURL:        "pkg:github/hacl-star/hacl-star@504c298"}))
	}
	if vendored["mlkem-native"] {
		// Source: https://github.com/pq-code-package/mlkem-native commit d2cae2be
		// (mlkem/src, as imported by liboqs; decision T13).  Upstream licence:
		// Apache-2.0 OR ISC OR MIT; the SPDX identifier recorded here is the
		// option UmbraVOX uses, Apache-2.0 (doc/LICENSING.md; licenses.go).
		comps = append(comps, vendoredComponent(originLicenses["mlkem-native"], CDXComponent{Type: "library", Name: "mlkem-native", Version: "d2cae2be",
			Description: "ML-KEM-768 runtime C (csrc/mlkem-native/mlkem, unmodified); linked files: csrc/PROVENANCE.tsv",
			PURL:        "pkg:github/pq-code-package/mlkem-native@d2cae2be522a67bfae26100fdb520576f1b2ef90"}))
	}
	if vendored["fiat"] {
		// Source: https://github.com/mit-plv/fiat-crypto (fiat-c/src/curve25519_64.c),
		// tag v0.1.6, commit 9d068246; byte-identical (csrc/fiat/SHA256SUMS, M36E.2a).
		// Upstream licence: MIT OR Apache-2.0 OR BSD-1-Clause; recorded: MIT.
		// Emitted only for a linked row of origin fiat; there is none (the file
		// is a test oracle, so the SBOM of the shipped executables omits it).
		comps = append(comps, vendoredComponent(originLicenses["fiat"], CDXComponent{Type: "library", Name: "fiat-crypto", Version: "v0.1.6",
			Description: "field arithmetic (csrc/fiat/); linked files: csrc/PROVENANCE.tsv",
			PURL:        "pkg:github/mit-plv/fiat-crypto@9d0682462646bf645cba7409fa45794dee0418aa"}))
	}
	return comps
}

func vendoredComponent(e licenseEntry, cdx CDXComponent) Component {
	if cdx.Licenses == nil {
		cdx.Licenses = e.choices()
	}
	return Component{CDX: cdx, Group: "C component", License: e.expression(), Texts: e.Texts, Copyright: e.Copyright}
}

// BundledLibrary is one shared library under the package's lib/, as the
// packaging script lists them: "<sha256>  <soname>  <nix store path>".
type BundledLibrary struct {
	SHA256    string
	Name      string
	StorePath string
}

var libsLine = regexp.MustCompile(`^([0-9a-f]{64})  (\S+)  (\S+)$`)

// ParseBundledLibraries parses the packaging script's library list.
func ParseBundledLibraries(text string) ([]BundledLibrary, error) {
	var libs []BundledLibrary
	for _, line := range strings.Split(strings.TrimSpace(text), "\n") {
		if strings.TrimSpace(line) == "" {
			continue
		}
		m := libsLine.FindStringSubmatch(line)
		if m == nil {
			return nil, fmt.Errorf("library list: malformed line %q", line)
		}
		libs = append(libs, BundledLibrary{SHA256: m[1], Name: m[2], StorePath: m[3]})
	}
	if len(libs) == 0 {
		return nil, errors.New("library list: empty")
	}
	return libs, nil
}

// storePath is a nix store path up to the package name: the hash is nix'
// base32 (no e, o, t, u), the name runs to the first slash or the end.
var storePath = regexp.MustCompile(`^/nix/store/[0-9a-df-np-sv-z]{32}-([A-Za-z0-9][A-Za-z0-9._+-]*)(/|$)`)
var storeVersion = regexp.MustCompile(`^[0-9][0-9A-Za-z.]*(-[0-9]+)*`)
var storeDash = regexp.MustCompile(`-[0-9]`)

// ParseStorePath returns the package name and version a nix store path
// names (glibc-2.42-61/lib/libc.so.6 -> glibc, 2.42-61; gcc-15.2.0-lib ->
// gcc, 15.2.0).
func ParseStorePath(p string) (name, version string, err error) {
	m := storePath.FindStringSubmatch(p)
	if m == nil {
		return "", "", fmt.Errorf("not a nix store path: %s", p)
	}
	base := m[1]
	// The name ends before the first "-<digit>": gcc-15.2.0-lib -> gcc.
	dash := storeDash.FindStringIndex(base)
	if dash == nil {
		return "", "", fmt.Errorf("store path without a version: %s", p)
	}
	name = base[:dash[0]]
	v := storeVersion.FindString(base[dash[0]+1:])
	if v == "" {
		return "", "", fmt.Errorf("store path without a version: %s", p)
	}
	return name, v, nil
}

// BundledComponents are the components of the package's lib/: one per
// shared library (the dynamic loader included), its license from the table
// in licenses.go. A library whose package has no entry is an error: never
// a shipped library without a license text.
func BundledComponents(libs []BundledLibrary) ([]Component, error) {
	out := make([]Component, 0, len(libs))
	for _, l := range libs {
		name, version, err := ParseStorePath(l.StorePath)
		if err != nil {
			return nil, fmt.Errorf("%s: %w", l.Name, err)
		}
		e, ok := nixLicenses[name]
		if !ok {
			return nil, fmt.Errorf("%s: bundled from %s, which has no license entry (tools/pkg/dist/licenses.go)", l.Name, name)
		}
		cdx := CDXComponent{Type: "library", Name: name, Version: version,
			Description: "bundled shared library " + l.Name,
			Hashes:      []CDXHash{{Alg: "SHA-256", Content: l.SHA256}},
			Licenses:    e.choices(),
			Properties:  []CDXProperty{{Name: "umbravox:nix-store-path", Value: l.StorePath}, {Name: "umbravox:soname", Value: l.Name}},
		}
		out = append(out, Component{CDX: cdx, Group: "bundled shared library", License: e.expression(), Texts: e.Texts, Copyright: e.Copyright, Note: e.Note})
	}
	return out, nil
}

// HaskellComponents are the Haskell libraries linked into the executables:
// the transitive closure of the units named by exeNames in the cabal plan
// (dist-newstyle/<build>/cache/plan.json), one component per package with
// its version. The license comes from licenses.go; a package without an
// entry is an error.
func HaskellComponents(planJSON []byte, exeNames ...string) ([]Component, error) {
	var plan cabalPlan
	if err := json.Unmarshal(planJSON, &plan); err != nil {
		return nil, fmt.Errorf("cabal plan: %w", err)
	}
	roots := plan.roots(exeNames)
	if len(roots) == 0 {
		return nil, fmt.Errorf("cabal plan: none of %v found", exeNames)
	}
	pkgs, err := plan.closure(roots)
	if err != nil {
		return nil, err
	}
	return haskellPackageComponents(pkgs)
}

// cabalPlan is the part of dist-newstyle/<build>/cache/plan.json read here.
type cabalPlan struct {
	InstallPlan []struct {
		ID            string   `json:"id"`
		Type          string   `json:"type"`
		PkgName       string   `json:"pkg-name"`
		PkgVersion    string   `json:"pkg-version"`
		ComponentName string   `json:"component-name"`
		Depends       []string `json:"depends"`
	} `json:"install-plan"`
}

// roots are the units of the named executables.
func (plan cabalPlan) roots(exeNames []string) []string {
	var roots []string
	for _, u := range plan.InstallPlan {
		for _, exe := range exeNames {
			if u.ComponentName == exe {
				roots = append(roots, u.ID)
			}
		}
	}
	return roots
}

// closure is the packages (name -> version) the roots depend on, UmbraVox
// itself excluded.
func (plan cabalPlan) closure(roots []string) (map[string]string, error) {
	byID := map[string]int{}
	for i, u := range plan.InstallPlan {
		byID[u.ID] = i
	}
	seen := map[string]bool{}
	queue := append([]string(nil), roots...)
	pkgs := map[string]string{}
	for len(queue) > 0 {
		id := queue[0]
		queue = queue[1:]
		if seen[id] {
			continue
		}
		seen[id] = true
		i, ok := byID[id]
		if !ok {
			return nil, fmt.Errorf("cabal plan: unit %s not found", id)
		}
		u := plan.InstallPlan[i]
		if err := addPackage(pkgs, u.PkgName, u.PkgVersion); err != nil {
			return nil, err
		}
		queue = append(queue, u.Depends...)
	}
	return pkgs, nil
}

func addPackage(pkgs map[string]string, name, version string) error {
	if name == "" || name == "UmbraVox" {
		return nil
	}
	if v, dup := pkgs[name]; dup && v != version {
		return fmt.Errorf("cabal plan: %s at two versions (%s, %s)", name, v, version)
	}
	pkgs[name] = version
	return nil
}

func haskellPackageComponents(pkgs map[string]string) ([]Component, error) {
	names := make([]string, 0, len(pkgs))
	for n := range pkgs {
		names = append(names, n)
	}
	sort.Strings(names)
	out := make([]Component, 0, len(names))
	for _, n := range names {
		e, err := haskellLicense(n)
		if err != nil {
			return nil, err
		}
		cdx := CDXComponent{Type: "library", Name: n, Version: pkgs[n], Licenses: e.choices(),
			PURL: fmt.Sprintf("pkg:hackage/%s@%s", n, pkgs[n])}
		out = append(out, Component{CDX: cdx, Group: "Haskell library", License: e.expression(), Texts: e.Texts, Copyright: e.Copyright})
	}
	return out, nil
}

// SortedComponents orders components as the notices list them: by group,
// name, version and description.
func SortedComponents(comps []Component) []Component {
	out := append([]Component(nil), comps...)
	sort.SliceStable(out, func(i, j int) bool {
		a, b := out[i], out[j]
		return a.Group+a.CDX.Name+a.CDX.Version+a.CDX.Description < b.Group+b.CDX.Name+b.CDX.Version+b.CDX.Description
	})
	return out
}

// SHA256Hex is the SHA-256 of b as lower-case hex.
func SHA256Hex(b []byte) string { return digest(b) }

// PackageSBOM is the SBOM of a package: the application and its components
// (bundled shared libraries, Haskell libraries, C components), in a fixed
// order, with a timestamp derived from the build's SOURCE_DATE_EPOCH, so
// that two builds of one tree write the same bytes.
func PackageSBOM(version string, epoch int64, comps []Component) ([]byte, error) {
	if len(comps) == 0 {
		return nil, errors.New("package SBOM: no component")
	}
	bom := CDXBOM{
		BOMFormat:   "CycloneDX",
		SpecVersion: cdxSpecVersion,
		Version:     1,
		Metadata: CDXMetadata{
			Timestamp: time.Unix(epoch, 0).UTC().Format(time.RFC3339),
			Tools:     []CDXTool{{Name: sbomToolName, Version: sbomToolVersion}},
			Component: CDXMetaComponent{Type: "application", Name: "UmbraVOX", Version: version},
		},
		Components: make([]CDXComponent, 0, len(comps)),
	}
	for _, c := range comps {
		bom.Components = append(bom.Components, c.CDX)
	}
	sort.SliceStable(bom.Components, func(i, j int) bool {
		a, b := bom.Components[i], bom.Components[j]
		return a.Type+a.Name+a.Version+a.Description < b.Type+b.Name+b.Version+b.Description
	})
	var buf bytes.Buffer
	enc := json.NewEncoder(&buf)
	enc.SetIndent("", "  ")
	if err := enc.Encode(bom); err != nil {
		return nil, err
	}
	return buf.Bytes(), nil
}

// ValidatePackageSBOM refuses anything but the document PackageSBOM writes
// for this version and build time: CycloneDX 1.5, the application as the
// metadata component, the components with a name, a version and a license
// (a component of unverified origin is listed without one, by design), and
// the timestamp of the build's SOURCE_DATE_EPOCH.
func ValidatePackageSBOM(data []byte, version string, epoch int64) error {
	var bom CDXBOM
	dec := json.NewDecoder(bytes.NewReader(data))
	dec.DisallowUnknownFields()
	if err := dec.Decode(&bom); err != nil {
		return fmt.Errorf("sbom: %w", err)
	}
	if dec.More() {
		return errors.New("sbom: trailing data")
	}
	if err := checkSBOMHeader(bom, version, epoch); err != nil {
		return err
	}
	if len(bom.Components) == 0 {
		return errors.New("sbom: no component")
	}
	for _, c := range bom.Components {
		if err := checkSBOMComponent(c); err != nil {
			return err
		}
	}
	return nil
}

// checkSBOMHeader: the format, the application and the timestamp.
func checkSBOMHeader(bom CDXBOM, version string, epoch int64) error {
	app := bom.Metadata.Component
	switch {
	case bom.BOMFormat != "CycloneDX" || bom.SpecVersion != cdxSpecVersion || bom.Version != 1:
		return fmt.Errorf("sbom: %s %s version %d, want CycloneDX %s 1", bom.BOMFormat, bom.SpecVersion, bom.Version, cdxSpecVersion)
	case app.Type != "application" || app.Name != "UmbraVOX" || app.Version != version:
		return fmt.Errorf("sbom: describes %s %s %s, want application UmbraVOX %s", app.Type, app.Name, app.Version, version)
	case bom.Metadata.Timestamp != time.Unix(epoch, 0).UTC().Format(time.RFC3339):
		return fmt.Errorf("sbom: timestamp %q is not the build's SOURCE_DATE_EPOCH %d", bom.Metadata.Timestamp, epoch)
	}
	return nil
}

// checkSBOMComponent: a component is a named, versioned library with at
// least one license, and every license entry it lists says something
// (a `unverified-` component is one the registry could not place: it may
// have none, which the notices say).
func checkSBOMComponent(c CDXComponent) error {
	if c.Type != "library" || c.Name == "" || c.Version == "" {
		return fmt.Errorf("sbom: component %q %q %q is not a named, versioned library", c.Type, c.Name, c.Version)
	}
	if len(c.Licenses) == 0 && !strings.HasPrefix(c.Name, "unverified-") {
		return fmt.Errorf("sbom: component %s %s has no license", c.Name, c.Version)
	}
	return checkSBOMLicenses(c)
}

func checkSBOMLicenses(c CDXComponent) error {
	for _, l := range c.Licenses {
		if (l.License == nil || l.License.ID == "") && l.Expression == "" {
			return fmt.Errorf("sbom: component %s: an empty license entry", c.Name)
		}
	}
	return nil
}

// Notices is the package's THIRD-PARTY-NOTICES.txt: every component with
// the license it ships under, the license texts that travel with it and its
// copyright notice, grouped as the package holds them.
func Notices(version, target string, comps []Component) []byte {
	var b strings.Builder
	fmt.Fprintf(&b, "Third-party notices of UmbraVOX %s (%s, strict profile)\n", version, target)
	b.WriteString("\nThis package contains the third-party components listed below, together with\n")
	b.WriteString("the license texts they are distributed under (licenses/ in this directory).\n")
	b.WriteString("UmbraVOX itself is under the Apache License, Version 2.0 (LICENSE, NOTICE).\n")
	b.WriteString("The corresponding source of the bundled shared libraries is the nixpkgs\n")
	b.WriteString("revision pinned in flake.lock of the source tree; BUNDLED-LIBRARIES.txt names\n")
	b.WriteString("the store path of each. sbom.cdx.json is the machine-readable inventory\n")
	b.WriteString("(CycloneDX 1.5); BUILD-INFO.json binds this package to the source it was\n")
	b.WriteString("built from.\n")
	for _, g := range []string{"bundled shared library", "Haskell library", "C component"} {
		noticeGroup(&b, g, comps)
	}
	b.WriteString("\nWhere a license offers alternatives (OR), UmbraVOX distributes the component\n")
	b.WriteString("under the first one named. The per-file copyright notices of the FSF-owned\n")
	b.WriteString("works and of elfutils and numactl are in their sources (nixpkgs revision\n")
	b.WriteString("pinned in flake.lock).\n")
	return []byte(b.String())
}

// noticeGroup writes the heading and members of group g, if it has any.
func noticeGroup(b *strings.Builder, g string, comps []Component) {
	var members []Component
	for _, c := range comps {
		if c.Group == g {
			members = append(members, c)
		}
	}
	if len(members) == 0 {
		return
	}
	fmt.Fprintf(b, "\n%s%s\n", strings.ToUpper(g[:1]), g[1:])
	b.WriteString(strings.Repeat("-", 72) + "\n")
	for _, c := range members {
		noticeComponent(b, c)
	}
}

func noticeComponent(b *strings.Builder, c Component) {
	fmt.Fprintf(b, "\n  %s %s\n", c.CDX.Name, c.CDX.Version)
	if c.CDX.Description != "" {
		fmt.Fprintf(b, "    %s\n", c.CDX.Description)
	}
	fmt.Fprintf(b, "    License: %s\n", c.License)
	for _, t := range c.Texts {
		fmt.Fprintf(b, "    Text:    licenses/%s\n", t.File)
	}
	if c.Copyright != "" {
		fmt.Fprintf(b, "    Copyright: %s\n", c.Copyright)
	}
	if c.Note != "" {
		fmt.Fprintf(b, "    %s\n", c.Note)
	}
}
