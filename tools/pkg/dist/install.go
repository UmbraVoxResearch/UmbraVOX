// SPDX-License-Identifier: Apache-2.0
package dist

import (
	"bytes"
	"encoding/json"
	"fmt"
	"os"
	"path/filepath"
)

// InstallTarget is the target whose package the x86-64 Linux VMs of the
// test network install (tools/pkg/testnet; the only required target of
// the registry so far).
const InstallTarget = "linux-x86_64"

// Installed is a verified dist/ opened for a consumer that runs the
// package of one target: the test network's client VMs and the
// installed-package AT/UAT runs (doc/recovery/TESTNET.md). OpenVerified is
// `./uv check dist` (the same Verify) followed by the selection of the
// target's package, so a consumer never runs bytes that are not the
// package dist/ holds, and never a dist/ that is missing, stale or
// tampered.
type Installed struct {
	Root     string // the repository root
	Dir      string // <Root>/dist
	Registry *Registry
	Source   Source
	Manifest *Manifest
	Digest   string   // sha256 of dist/BUILD-MANIFEST.json
	Target   Target   // the registry row of the package
	Artifact Artifact // the manifest's record of the package
	File     string   // <Dir>/<Artifact.Path>
	RootDir  string   // the single top-level directory inside the package
}

// InstallRecord is what a consumer stages with the package (INSTALL.json
// on the package disk of the test network) and what the installing VM
// reports back: the digest the VM's sha256sum computed and the version
// line its installed launcher printed must be those of this record.
type InstallRecord struct {
	Target         string `json:"target"`
	Profile        string `json:"profile"`
	Artifact       string `json:"artifact"` // relative to dist/ and to the package disk
	RootDir        string `json:"root_dir"` // the directory the archive unpacks to
	Size           int64  `json:"size"`
	SHA256         string `json:"sha256"`
	VersionLine    string `json:"version_line"`
	Status         string `json:"status"`
	ManifestSHA256 string `json:"manifest_sha256"`
	RunToken       string `json:"run_token"`
	Source         Source `json:"source"`
}

// OpenVerified verifies dist/ of the checkout at root exactly as
// `./uv check dist` does and returns the package of target.
func OpenVerified(root, target string) (*Installed, error) {
	reg, err := LoadRegistry(filepath.Join(root, RegistryPath))
	if err != nil {
		return nil, err
	}
	src, err := SourceIdentity(root)
	if err != nil {
		return nil, err
	}
	return OpenVerifiedWith(root, target, reg, src)
}

// OpenVerifiedWith is OpenVerified with the registry and the source
// identity given (tests).
func OpenVerifiedWith(root, target string, reg *Registry, src Source) (*Installed, error) {
	m, err := Verify(root, reg, src)
	if err != nil {
		return nil, err
	}
	a, ok := m.Artifact(target)
	if !ok {
		return nil, fmt.Errorf("no package of target %s in dist/", target)
	}
	var row Target
	for _, t := range reg.Required() {
		if t.ID == target {
			row = t
		}
	}
	if row.ID == "" {
		return nil, fmt.Errorf("%s is not a required target of the registry", target)
	}
	digest, err := ManifestDigest(root)
	if err != nil {
		return nil, err
	}
	return &Installed{
		Root: root, Dir: filepath.Join(root, "dist"), Registry: reg, Source: src,
		Manifest: m, Digest: digest, Target: row, Artifact: a,
		File:    filepath.Join(root, "dist", filepath.FromSlash(a.Path)),
		RootDir: row.RootDir(m.Version),
	}, nil
}

// Record returns the install record of the package.
func (i *Installed) Record() InstallRecord {
	return InstallRecord{
		Target: i.Target.ID, Profile: i.Artifact.Profile, Artifact: i.Artifact.Path,
		RootDir: i.RootDir, Size: i.Artifact.Size, SHA256: i.Artifact.SHA256,
		VersionLine: i.Artifact.VersionLine, Status: i.Manifest.Status,
		ManifestSHA256: i.Digest, RunToken: i.Manifest.RunToken, Source: i.Manifest.Source,
	}
}

// InstallFile is the name of the staged install record.
const InstallFile = "INSTALL.json"

// Stage writes into dir (the root of the package disk a VM installs
// from) what the installation needs: the build's BUILD-MANIFEST.json and
// SHA256SUMS and every package the manifest holds at its dist/ path
// (SHA256SUMS names them all), each copied and checked against the
// verified digests, and INSTALL.json (Record), which names the package
// the VM installs. The VM verifies the package's digest against
// SHA256SUMS itself before it unpacks it (packaging/linux-x86_64/
// INSTALL.txt, "Verify").
func (i *Installed) Stage(dir string) (InstallRecord, error) {
	rec := i.Record()
	if err := i.stagePackages(dir); err != nil {
		return rec, err
	}
	manifest := filepath.Join(i.Dir, "BUILD-MANIFEST.json")
	if err := copyVerified(manifest, filepath.Join(dir, "BUILD-MANIFEST.json"), i.Digest); err != nil {
		return rec, fmt.Errorf("manifest: %w", err)
	}
	if err := i.stageSums(dir); err != nil {
		return rec, err
	}
	data, err := json.MarshalIndent(rec, "", "  ")
	if err != nil {
		return rec, err
	}
	return rec, os.WriteFile(filepath.Join(dir, InstallFile), append(data, '\n'), 0o644)
}

// stagePackages copies the verified packages into dir.
func (i *Installed) stagePackages(dir string) error {
	for _, a := range i.Manifest.Targets {
		dst := filepath.Join(dir, filepath.FromSlash(a.Path))
		if err := os.MkdirAll(filepath.Dir(dst), 0o755); err != nil {
			return err
		}
		if err := copyVerified(filepath.Join(i.Dir, filepath.FromSlash(a.Path)), dst, a.SHA256); err != nil {
			return fmt.Errorf("package %s: %w", a.Path, err)
		}
	}
	return nil
}

// stageSums copies SHA256SUMS into dir and reads it back.
func (i *Installed) stageSums(dir string) error {
	sums, err := os.ReadFile(filepath.Join(i.Dir, "SHA256SUMS"))
	if err != nil {
		return err
	}
	if err := os.WriteFile(filepath.Join(dir, "SHA256SUMS"), sums, 0o644); err != nil {
		return err
	}
	back, err := os.ReadFile(filepath.Join(dir, "SHA256SUMS"))
	if err != nil || !bytes.Equal(back, sums) {
		return fmt.Errorf("SHA256SUMS changed while staging")
	}
	return nil
}
