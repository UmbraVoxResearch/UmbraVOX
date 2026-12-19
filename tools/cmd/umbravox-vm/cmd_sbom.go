// SPDX-License-Identifier: Apache-2.0
package main

import (
	"bufio"
	"encoding/json"
	"fmt"
	"os"
	"path/filepath"
	"regexp"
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

func runSBOM(_ []string) int {
	root, err := repo.Root()
	if err != nil {
		log.Fail("sbom", fmt.Sprintf("find repo root: %v", err))
		return 1
	}

	var components []cdxComp
	licenses := map[string]bool{}
	note := func(comps []cdxComp) {
		components = append(components, comps...)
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
	}

	// --- 1. Haskell deps from cabal.project.freeze ---
	note(scanCabalFreeze(root))

	// --- 2. C linked into the library, from csrc/PROVENANCE.tsv ---
	// Since 2026-12-15 (M36D.PROV) the C components are what the registry
	// says is linked (roles runtime and link-probe), checked against the
	// cabal file by `./uv check provenance`; files compiled nowhere are not
	// components.  A registry that cannot be read fails the SBOM.
	cComps, err := dist.ProvenanceComponents(root)
	if err != nil {
		log.Fail("sbom", fmt.Sprintf("%s: %v", dist.ProvenancePath, err))
		return 1
	}
	note(cComps)

	// --- 5. Go deps from tools/go.mod ---
	note(scanGoMod(root))

	// --- 6. Nix deps from flake.lock ---
	note(scanFlakeLock(root))

	// --- 7. Read VERSION ---
	version := readVersion(root)

	// --- Build CycloneDX 1.5 ---
	bom := cdxBOM{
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
	}

	data, err := json.MarshalIndent(bom, "", "  ")
	if err != nil {
		log.Fail("sbom", fmt.Sprintf("marshal JSON: %v", err))
		return 1
	}

	outDir := filepath.Join(root, "build")
	if err := os.MkdirAll(outDir, 0o755); err != nil {
		log.Fail("sbom", fmt.Sprintf("create build dir: %v", err))
		return 1
	}

	outPath := filepath.Join(outDir, "sbom.cdx.json")
	if err := os.WriteFile(outPath, append(data, '\n'), 0o644); err != nil {
		log.Fail("sbom", fmt.Sprintf("write %s: %v", outPath, err))
		return 1
	}

	log.OK("sbom", fmt.Sprintf("SBOM generated: %d components, %d licenses", len(components), len(licenses)))
	log.Info("sbom", outPath)
	return 0
}

// scanCabalFreeze parses cabal.project.freeze for "any.<pkg> ==<version>" lines.
func scanCabalFreeze(root string) []cdxComp {
	path := filepath.Join(root, "cabal.project.freeze")
	f, err := os.Open(path)
	if err != nil {
		log.Warn("sbom", fmt.Sprintf("cabal.project.freeze: %v", err))
		return nil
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
	return comps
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
func scanGoMod(root string) []cdxComp {
	path := filepath.Join(root, "tools", "go.mod")
	f, err := os.Open(path)
	if err != nil {
		log.Warn("sbom", fmt.Sprintf("tools/go.mod: %v", err))
		return nil
	}
	defer f.Close()

	var comps []cdxComp
	scanner := bufio.NewScanner(f)
	inRequire := false
	for scanner.Scan() {
		line := strings.TrimSpace(scanner.Text())

		// Handle require block
		if line == "require (" {
			inRequire = true
			continue
		}
		if inRequire && line == ")" {
			inRequire = false
			continue
		}

		// Single-line require
		if strings.HasPrefix(line, "require ") && !strings.Contains(line, "(") {
			parts := strings.Fields(line)
			if len(parts) >= 3 {
				comps = append(comps, goModComp(parts[1], parts[2]))
			}
			continue
		}

		// Inside require block
		if inRequire {
			parts := strings.Fields(line)
			if len(parts) >= 2 {
				comps = append(comps, goModComp(parts[0], parts[1]))
			}
		}
	}
	return comps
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

// scanFlakeLock parses flake.lock for nix dependency pins.
func scanFlakeLock(root string) []cdxComp {
	path := filepath.Join(root, "flake.lock")
	data, err := os.ReadFile(path)
	if err != nil {
		log.Warn("sbom", fmt.Sprintf("flake.lock: %v", err))
		return nil
	}

	var lock struct {
		Nodes map[string]struct {
			Locked struct {
				Owner string `json:"owner"`
				Repo  string `json:"repo"`
				Rev   string `json:"rev"`
				Type  string `json:"type"`
			} `json:"locked"`
		} `json:"nodes"`
	}
	if err := json.Unmarshal(data, &lock); err != nil {
		log.Warn("sbom", fmt.Sprintf("flake.lock parse: %v", err))
		return nil
	}

	var comps []cdxComp
	for name, node := range lock.Nodes {
		if name == "root" || node.Locked.Rev == "" {
			continue
		}
		owner := node.Locked.Owner
		repo := node.Locked.Repo
		rev := node.Locked.Rev
		purl := ""
		if node.Locked.Type == "github" && owner != "" && repo != "" {
			purl = fmt.Sprintf("pkg:github/%s/%s@%s", owner, repo, rev)
		}
		comps = append(comps, cdxComp{
			Type:    "library",
			Name:    name,
			Version: rev[:12], // short rev as version
			Licenses: []cdxLicWrap{
				{License: &cdxLicense{ID: "MIT"}}, // nixpkgs is MIT
			},
			PURL: purl,
		})
	}
	return comps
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
