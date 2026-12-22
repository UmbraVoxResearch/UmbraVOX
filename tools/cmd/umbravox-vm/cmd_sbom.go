// SPDX-License-Identifier: Apache-2.0
package main

import (
	"bufio"
	"bytes"
	"encoding/json"
	"fmt"
	"os"
	"path/filepath"
	"regexp"
	"sort"
	"strings"
	"time"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/dist"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/log"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/repo"
)

type (
	cdxBOM      = dist.CDXBOM
	cdxMetadata = dist.CDXMetadata
	cdxTool     = dist.CDXTool
	cdxMetaComp = dist.CDXMetaComponent
	cdxComp     = dist.CDXComponent
	cdxHash     = dist.CDXHash
	cdxLicWrap  = dist.CDXLicenseChoice
	cdxLicense  = dist.CDXLicense
)

// CycloneDX 1.5 JSON structures are tools/pkg/dist's (CDXBOM, CDXComponent),
// shared with the package SBOM; the component readers below read the
// build's dependency set (the package SBOM reads what a package holds).

// sbomPath is where `./uv sbom` writes and `./uv check sbom` reads.
func sbomPath(root string) string { return filepath.Join(root, "build", "sbom.cdx.json") }

// buildSBOM is the inventory of the checkout at root.  An input that cannot be
// read, or a version that cannot be found, is an error: an SBOM with a part
// silently missing is never written or accepted.  Apart from the timestamp it
// depends only on the checkout's files.
func buildSBOM(root string) (cdxBOM, error) {
	var components []cdxComp
	for _, scan := range []func(string) ([]cdxComp, error){
		// Haskell deps from cabal.project.freeze.
		scanCabalFreeze,
		// C linked into the library, from csrc/PROVENANCE.tsv.  Since
		// 2026-12-15 (M36D.PROV) the C components are what the registry
		// says is linked (roles runtime and link-probe), checked against
		// the cabal file by `./uv check provenance`; files compiled
		// nowhere are not components.
		dist.ProvenanceComponents,
		// Go deps from tools/go.mod.
		scanGoMod,
		// Nix deps from flake.lock.
		scanFlakeLock,
	} {
		comps, err := scan(root)
		if err != nil {
			return cdxBOM{}, err
		}
		components = append(components, comps...)
	}
	version := readVersion(root)
	if version == "unknown" {
		return cdxBOM{}, fmt.Errorf("no version in src/UmbraVox/Version.hs")
	}
	return cdxBOM{
		BOMFormat:   "CycloneDX",
		SpecVersion: "1.5",
		Version:     1,
		Metadata: cdxMetadata{
			Timestamp: time.Now().UTC().Format(time.RFC3339),
			Tools: []cdxTool{
				{Name: "umbravox-vm", Version: "1.0.0"},
			},
			Component: cdxMetaComp{
				Type:    "application",
				Name:    "UmbraVOX",
				Version: version,
			},
		},
		Components: components,
	}, nil
}

// countLicenses counts the distinct licenses the components name.
func countLicenses(comps []cdxComp) int {
	licenses := map[string]bool{}
	for _, c := range comps {
		for _, lw := range c.Licenses {
			if lw.License != nil {
				licenses[lw.License.ID] = true
			}
			if lw.Expression != "" {
				licenses[lw.Expression] = true
			}
		}
	}
	return len(licenses)
}

// writeSBOM generates the SBOM of the checkout at root into path.
func writeSBOM(root, path string) (cdxBOM, error) {
	bom, err := buildSBOM(root)
	if err != nil {
		return bom, err
	}
	data, err := json.MarshalIndent(bom, "", "  ")
	if err != nil {
		return bom, fmt.Errorf("marshal JSON: %w", err)
	}
	if err := os.MkdirAll(filepath.Dir(path), 0o755); err != nil {
		return bom, err
	}
	return bom, os.WriteFile(path, append(data, '\n'), 0o644)
}

func runSBOM(_ []string) int {
	root, err := repo.Root()
	if err != nil {
		log.Fail("sbom", fmt.Sprintf("find repo root: %v", err))
		return 1
	}
	bom, err := writeSBOM(root, sbomPath(root))
	if err != nil {
		log.Fail("sbom", err.Error())
		return 1
	}
	log.OK("sbom", fmt.Sprintf("SBOM generated: %d components, %d licenses",
		len(bom.Components), countLicenses(bom.Components)))
	log.Info("sbom", sbomPath(root))
	return 0
}

// verifySBOM checks the file at path against the checkout at root: it must be
// there, readable, a CycloneDX document with at least 10 components, at most 7
// days old, and, timestamp apart, equal to the SBOM generated from the
// checkout now (a file left from another commit is stale).
func verifySBOM(root, path string) (cdxBOM, error) {
	bom, age, err := readSBOM(path)
	if err != nil {
		return bom, err
	}
	switch {
	case bom.BOMFormat != "CycloneDX" || bom.SpecVersion == "":
		return bom, fmt.Errorf("not a CycloneDX document (bomFormat %q, specVersion %q)", bom.BOMFormat, bom.SpecVersion)
	case len(bom.Components) < 10:
		return bom, fmt.Errorf("only %d component(s); expected at least 10", len(bom.Components))
	case age > 7*24*time.Hour:
		return bom, fmt.Errorf("%.0f days old (max 7); run './uv sbom'", age.Hours()/24)
	}
	want, err := buildSBOM(root)
	if err != nil {
		return bom, fmt.Errorf("cannot generate the SBOM to compare with: %w", err)
	}
	if !sameSBOM(bom, want) {
		return bom, fmt.Errorf("stale: it does not describe this checkout; run './uv sbom'")
	}
	return bom, nil
}

// readSBOM reads and parses the file at path and returns its age.
func readSBOM(path string) (bom cdxBOM, age time.Duration, err error) {
	info, err := os.Stat(path)
	if err != nil {
		return bom, 0, fmt.Errorf("missing or unreadable (run './uv sbom'): %w", err)
	}
	data, err := os.ReadFile(path)
	if err != nil {
		return bom, 0, fmt.Errorf("unreadable: %w", err)
	}
	if err := json.Unmarshal(data, &bom); err != nil {
		return bom, 0, fmt.Errorf("not valid JSON: %w", err)
	}
	return bom, time.Since(info.ModTime()), nil
}

// sameSBOM compares two SBOMs without their timestamps.
func sameSBOM(a, b cdxBOM) bool {
	a.Metadata.Timestamp, b.Metadata.Timestamp = "", ""
	x, errA := json.Marshal(a)
	y, errB := json.Marshal(b)
	return errA == nil && errB == nil && bytes.Equal(x, y)
}

// checkSBOM is `./uv check sbom`: it verifies the SBOM and never writes it
// (the full gates generate it first, as a step of their own).
func checkSBOM() int {
	log.Info(tag, "Checking SBOM (build/sbom.cdx.json)...")
	root, err := repo.Root()
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	bom, err := verifySBOM(root, sbomPath(root))
	if err != nil {
		log.Fail(tag, "SBOM: build/sbom.cdx.json: "+err.Error())
		return 1
	}
	log.OK(tag, fmt.Sprintf("SBOM: passed (specVersion=%s components=%d, matches this checkout)",
		bom.SpecVersion, len(bom.Components)))
	return 0
}

// scanCabalFreeze parses cabal.project.freeze for "any.<pkg> ==<version>" lines.
func scanCabalFreeze(root string) ([]cdxComp, error) {
	path := filepath.Join(root, "cabal.project.freeze")
	f, err := os.Open(path)
	if err != nil {
		return nil, fmt.Errorf("cabal.project.freeze: %w", err)
	}
	defer f.Close()

	re := regexp.MustCompile(`any\.(\S+)\s+==(\S+),?`)
	var comps []cdxComp
	scanner := bufio.NewScanner(f)
	for scanner.Scan() {
		line := strings.TrimSpace(scanner.Text())
		m := re.FindStringSubmatch(line)
		if m == nil {
			continue
		}
		name := m[1]
		ver := m[2]
		// Strip trailing comma from version if present.
		ver = strings.TrimRight(ver, ",")
		comps = append(comps, cdxComp{
			Type:     "library",
			Name:     name,
			Version:  ver,
			Licenses: hackageLicense(name),
			PURL:     fmt.Sprintf("pkg:hackage/%s@%s", name, ver),
		})
	}
	if err := scanner.Err(); err != nil || len(comps) == 0 {
		return nil, fmt.Errorf("cabal.project.freeze: no packages read (%v)", err)
	}
	return comps, nil
}

// hackageLicense returns the license of a Haskell package of the freeze
// file from the table the package SBOM shares (tools/pkg/dist/licenses.go).
// A package outside the table is listed without one: `./uv sbom` is an
// inventory and does not stop for it, while the package SBOM does
// (HaskellComponents returns an error for it). The table holds the GHC
// boot libraries and network, the packages of today's freeze file; the
// fourteen Hackage packages the former table of this file knew (aeson,
// attoparsec, vector, hashable, crypton, memory, ...) are not in it, so one
// of them in the freeze file would be listed unlicensed here — add it to
// licenses.go with its license text when that happens.
func hackageLicense(pkg string) []cdxLicWrap {
	l, err := dist.HaskellLicense(pkg)
	if err != nil {
		return nil
	}
	return l
}

// scanGoMod parses tools/go.mod for require directives.
func scanGoMod(root string) ([]cdxComp, error) {
	path := filepath.Join(root, "tools", "go.mod")
	f, err := os.Open(path)
	if err != nil {
		return nil, fmt.Errorf("tools/go.mod: %w", err)
	}
	defer f.Close()

	var comps []cdxComp
	scanner := bufio.NewScanner(f)
	inRequire := false
	for scanner.Scan() {
		if mod, ver, ok := goModRequirement(strings.TrimSpace(scanner.Text()), &inRequire); ok {
			comps = append(comps, goModComp(mod, ver))
		}
	}
	if err := scanner.Err(); err != nil {
		return nil, fmt.Errorf("tools/go.mod: %w", err)
	}
	return comps, nil
}

// goModRequirement returns the module and version a trimmed go.mod line
// requires, if any; inBlock tracks a require ( ... ) block.
func goModRequirement(line string, inBlock *bool) (mod, ver string, ok bool) {
	switch {
	case line == "require (":
		*inBlock = true
	case *inBlock && line == ")":
		*inBlock = false
	case strings.HasPrefix(line, "require ") && !strings.Contains(line, "("):
		// Single-line require
		return modVersion(strings.Fields(line), 1)
	case *inBlock:
		return modVersion(strings.Fields(line), 0)
	}
	return "", "", false
}

// modVersion returns the module at parts[i] and the version after it.
func modVersion(parts []string, i int) (string, string, bool) {
	if len(parts) < i+2 {
		return "", "", false
	}
	return parts[i], parts[i+1], true
}

func goModComp(mod, ver string) cdxComp {
	return cdxComp{
		Type:     "library",
		Name:     mod,
		Version:  ver,
		Licenses: goLicense(mod),
		PURL:     fmt.Sprintf("pkg:golang/%s@%s", mod, ver),
	}
}

// goLicense returns the SPDX license for well-known Go modules.
func goLicense(mod string) []cdxLicWrap {
	// Go stdlib-adjacent and common modules.
	switch {
	case strings.HasPrefix(mod, "golang.org/x/"):
		return []cdxLicWrap{{License: &cdxLicense{ID: "BSD-3-Clause"}}}
	case strings.HasPrefix(mod, "github.com/golang/"):
		return []cdxLicWrap{{License: &cdxLicense{ID: "BSD-3-Clause"}}}
	default:
		return nil
	}
}

// flakePin is the locked input of one flake.lock node.
type flakePin struct {
	Owner string `json:"owner"`
	Repo  string `json:"repo"`
	Rev   string `json:"rev"`
	Type  string `json:"type"`
}

// scanFlakeLock parses flake.lock for nix dependency pins.
func scanFlakeLock(root string) ([]cdxComp, error) {
	path := filepath.Join(root, "flake.lock")
	data, err := os.ReadFile(path)
	if err != nil {
		return nil, fmt.Errorf("flake.lock: %w", err)
	}

	var lock struct {
		Nodes map[string]struct {
			Locked flakePin `json:"locked"`
		} `json:"nodes"`
	}
	if err := json.Unmarshal(data, &lock); err != nil {
		return nil, fmt.Errorf("flake.lock: %w", err)
	}

	var comps []cdxComp
	for name, node := range lock.Nodes {
		if name == "root" || node.Locked.Rev == "" {
			continue
		}
		comps = append(comps, flakeComp(name, node.Locked))
	}
	// Map order is random; the SBOM of one checkout is always the same.
	sort.Slice(comps, func(i, j int) bool { return comps[i].Name < comps[j].Name })
	return comps, nil
}

func flakeComp(name string, pin flakePin) cdxComp {
	purl := ""
	if pin.Type == "github" && pin.Owner != "" && pin.Repo != "" {
		purl = fmt.Sprintf("pkg:github/%s/%s@%s", pin.Owner, pin.Repo, pin.Rev)
	}
	return cdxComp{
		Type:    "library",
		Name:    name,
		Version: pin.Rev[:12], // short rev as version
		Licenses: []cdxLicWrap{
			{License: &cdxLicense{ID: "MIT"}}, // nixpkgs is MIT
		},
		PURL: purl,
	}
}

// readVersion extracts the version string from src/UmbraVox/Version.hs.
func readVersion(root string) string {
	path := filepath.Join(root, "src", "UmbraVox", "Version.hs")
	data, err := os.ReadFile(path)
	if err != nil {
		log.Warn("sbom", fmt.Sprintf("Version.hs: %v", err))
		return "unknown"
	}
	re := regexp.MustCompile(`version\s*=\s*"([^"]+)"`)
	m := re.FindSubmatch(data)
	if m == nil {
		return "unknown"
	}
	return string(m[1])
}
