// SPDX-License-Identifier: Apache-2.0
package main

import (
	"flag"
	"fmt"
	"os"
	"path/filepath"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/dist"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/log"
)

// `umbravox-vm provenance` is the guest-side step of the package
// provenance (review R08/R12), run by scripts/dist-package-linux.sh in the
// dev VM, where the tool is built from this tree with the dev VM's Go:
//
//   provenance generate  writes BUILD-INFO.json, sbom.cdx.json,
//                        THIRD-PARTY-NOTICES.txt and licenses/ under
//                        OUT/share/doc/umbravox, and checks its own output
//                        with the same code the host checks the archive
//                        with (PackageProvenance.Validate)
//   provenance verify    checks the extracted package (the exact bytes
//                        that will ship) against the build's identity
//
// The host reads the same members from the archive (dist.InspectPackage)
// and refuses a package that lacks them or that names another build.

type provFlags struct {
	root, buildDir, libs, out, pkg, version, target, profile string
	epoch, commitTime                                        int64
	tree, dirtyDigest, registryRevision, registrySHA         string
	commit, dirty                                            string
	ghc, cabal, gcc, glibc, vmSystem                         string
}

func (f *provFlags) binding() (dist.Binding, error) {
	src := dist.Source{Commit: f.commit, Tree: f.tree, CommitTime: f.commitTime}
	switch f.dirty {
	case "0":
	case "1":
		src.Dirty = true
	default:
		return dist.Binding{}, fmt.Errorf("--dirty must be 0 or 1, got %q", f.dirty)
	}
	src.DirtyDigest = f.dirtyDigest
	return dist.Binding{Version: f.version, Target: f.target, Profile: f.profile, Source: src,
		Registry: dist.RegistryRef{Path: dist.RegistryPath, Revision: f.registryRevision, SHA256: f.registrySHA}}, nil
}

func commonFlags(fs *flag.FlagSet, f *provFlags) {
	fs.StringVar(&f.version, "version", "", "the build's version (vX.Y.Z)")
	fs.StringVar(&f.target, "target", "", "the package's target id")
	fs.StringVar(&f.profile, "profile", "", "the package's profile")
	fs.StringVar(&f.commit, "commit", "", "the source commit the build used")
	fs.StringVar(&f.tree, "tree", "", "the source tree the build used (git HEAD^{tree})")
	fs.StringVar(&f.dirty, "dirty", "", "1 when the build's working tree was dirty, else 0")
	fs.StringVar(&f.dirtyDigest, "dirty-digest", "", "the digest of the dirty tree (empty when clean)")
	fs.Int64Var(&f.commitTime, "commit-time", 0, "the source commit's time (seconds); SOURCE_DATE_EPOCH of the build")
	fs.StringVar(&f.registryRevision, "registry-revision", "", "the target registry's revision")
	fs.StringVar(&f.registrySHA, "registry-sha256", "", "the target registry's sha256")
}

func runProvenance(args []string) int {
	if len(args) == 0 {
		log.Fail(tag, "usage: umbravox-vm provenance generate|verify [flags]")
		return 2
	}
	rest := args[1:]
	switch args[0] {
	case "generate":
		return provenanceGenerate(rest)
	case "verify":
		return provenanceVerify(rest)
	}
	log.Fail(tag, "usage: umbravox-vm provenance generate|verify [flags]")
	return 2
}

func provenanceGenerate(args []string) int {
	f, fs := generateFlags()
	if err := fs.Parse(args); err != nil {
		return 2
	}
	want, err := f.binding()
	if err != nil {
		log.Fail(tag, "provenance: "+err.Error())
		return 1
	}
	if want.Source.CommitTime != f.epoch {
		log.Fail(tag, fmt.Sprintf("provenance: --commit-time %d is not --epoch %d", want.Source.CommitTime, f.epoch))
		return 1
	}
	if name := f.missingFlag(); name != "" {
		log.Fail(tag, "provenance generate: --"+name+" missing")
		return 1
	}
	comps, hs, bundled, c, err := f.components()
	if err != nil {
		log.Fail(tag, "provenance: "+err.Error())
		return 1
	}
	toolchain := map[string]string{"ghc": f.ghc, "cabal": f.cabal, "gcc": f.gcc, "glibc": f.glibc, "vm_system": f.vmSystem}
	_, ref, err := dist.WriteProvenance(f.root, f.out, want, comps, f.epoch, toolchain)
	if err != nil {
		log.Fail(tag, "provenance: "+err.Error())
		return 1
	}
	log.OK(tag, fmt.Sprintf("provenance: %d Haskell libraries, %d bundled libraries, %d C components; SBOM %s; notices %s; %d license texts",
		hs, bundled, c, ref.SBOMSHA256[:16], ref.NoticesSHA256[:16], ref.LicenseTexts))
	return 0
}

func generateFlags() (*provFlags, *flag.FlagSet) {
	f := &provFlags{}
	fs := flag.NewFlagSet("generate", flag.ContinueOnError)
	fs.StringVar(&f.root, "root", ".", "the source tree (holds csrc/PROVENANCE.tsv and packaging/licenses)")
	fs.StringVar(&f.buildDir, "builddir", "", "the strict profile's build directory (holds cache/plan.json), relative to --root")
	fs.StringVar(&f.libs, "libs", "", "the packaging script's library list: <sha256>  <soname>  <nix store path>")
	fs.StringVar(&f.out, "out", "", "the directory the provenance members are written under (share/doc/umbravox/...)")
	fs.Int64Var(&f.epoch, "epoch", 0, "SOURCE_DATE_EPOCH of the build (the SBOM's timestamp)")
	fs.StringVar(&f.ghc, "ghc", "", "ghc --numeric-version of the build")
	fs.StringVar(&f.cabal, "cabal", "", "cabal --numeric-version of the build")
	fs.StringVar(&f.gcc, "gcc", "", "gcc -dumpfullversion of the build")
	fs.StringVar(&f.glibc, "glibc", "", "the bundled glibc's store path name")
	fs.StringVar(&f.vmSystem, "vm-system", "", "the dev VM's /run/current-system, resolved")
	commonFlags(fs, f)
	return f, fs
}

// missingFlag names a required flag that was not given, "" when all were.
func (f *provFlags) missingFlag() string {
	for name, v := range map[string]string{"root": f.root, "builddir": f.buildDir, "libs": f.libs, "out": f.out,
		"ghc": f.ghc, "cabal": f.cabal, "gcc": f.gcc, "glibc": f.glibc, "vm-system": f.vmSystem} {
		if v == "" {
			return name
		}
	}
	return ""
}

// components lists what the package holds, and how many Haskell libraries,
// bundled libraries and C components that is.
func (f *provFlags) components() (comps []dist.Component, hs, bundled, c int, err error) {
	// 1. The Haskell libraries linked into the executables, from the plan.
	planPath := filepath.Join(f.root, filepath.FromSlash(f.buildDir), "cache", "plan.json")
	plan, err := os.ReadFile(planPath)
	if err != nil {
		return nil, 0, 0, 0, err
	}
	comps, err = dist.HaskellComponents(plan, "exe:umbravox", "exe:umbravox-headless")
	if err != nil {
		return nil, 0, 0, 0, err
	}
	hs = len(comps)
	// 2. The bundled shared libraries.
	shared, err := bundledComponents(f.libs)
	if err != nil {
		return nil, 0, 0, 0, err
	}
	comps = append(comps, shared...)
	// 3. The C components.
	own, err := dist.CComponents(f.root)
	if err != nil {
		return nil, 0, 0, 0, err
	}
	return append(comps, own...), hs, len(shared), len(own), nil
}

// bundledComponents reads the packaging script's library list.
func bundledComponents(path string) ([]dist.Component, error) {
	text, err := os.ReadFile(path)
	if err != nil {
		return nil, err
	}
	libs, err := dist.ParseBundledLibraries(string(text))
	if err != nil {
		return nil, err
	}
	return dist.BundledComponents(libs)
}

func provenanceVerify(args []string) int {
	f := &provFlags{}
	fs := flag.NewFlagSet("verify", flag.ContinueOnError)
	fs.StringVar(&f.pkg, "package", "", "the extracted package's root directory")
	commonFlags(fs, f)
	if err := fs.Parse(args); err != nil {
		return 2
	}
	if f.pkg == "" {
		log.Fail(tag, "provenance verify: --package missing")
		return 1
	}
	want, err := f.binding()
	if err != nil {
		log.Fail(tag, "provenance: "+err.Error())
		return 1
	}
	p, err := dist.ReadPackageDir(f.pkg)
	if err != nil {
		log.Fail(tag, fmt.Sprintf("provenance: %s: %v", f.pkg, err))
		return 1
	}
	ref, err := p.Validate(want)
	if err != nil {
		log.Fail(tag, fmt.Sprintf("provenance: %s: %v", f.pkg, err))
		return 1
	}
	log.OK(tag, fmt.Sprintf("provenance: %s names commit %s (%s tree), target %s, profile %s; SBOM %s; notices %s; %d license texts",
		f.pkg, want.Source.Commit, map[bool]string{true: "dirty", false: "clean"}[want.Source.Dirty], want.Target, want.Profile,
		ref.SBOMSHA256[:16], ref.NoticesSHA256[:16], ref.LicenseTexts))
	return 0
}
