// SPDX-License-Identifier: Apache-2.0
package dist

// The license table of a package (review R08, R12): which license each
// third-party component ships under, which text files travel with it
// (packaging/licenses/, or a license file of the tree for the vendored C
// components) and its copyright notice. A component without an entry is an
// error for the package SBOM and the license bundle, never a silent
// omission. packaging/licenses/SOURCES.txt records where each text comes
// from.

import (
	"crypto/sha256"
	"encoding/hex"
	"fmt"
	"os"
	"path/filepath"
	"sort"
	"strings"
)

// LicensesDir is the directory of the vendored texts, relative to the
// repository root; the package carries them under PackageLicensesDir.
const (
	LicensesDir        = "packaging/licenses"
	PackageLicensesDir = "share/doc/umbravox/licenses"
)

// licenseText is one license text: Path relative to the repository root,
// File the name it gets in the package's licenses/ directory.
type licenseText struct{ Path, File string }

func vendored(name string) licenseText {
	return licenseText{Path: LicensesDir + "/" + name, File: name}
}

// licenseEntry is a component's license as shipped.
type licenseEntry struct {
	// IDs are the SPDX identifiers of the license, or of the alternatives
	// offered (joined with OR in that order); Expression is set instead when
	// the license carries an exception.
	IDs        []string
	Expression string
	Texts      []licenseText
	Copyright  string
	Note       string
}

// choices is the component's CycloneDX licenses array: one entry per
// identifier, or the expression.
func (e licenseEntry) choices() []CDXLicenseChoice {
	if e.Expression != "" {
		return []CDXLicenseChoice{{Expression: e.Expression}}
	}
	out := make([]CDXLicenseChoice, 0, len(e.IDs))
	for _, id := range e.IDs {
		out = append(out, CDXLicenseChoice{License: &CDXLicense{ID: id}})
	}
	return out
}

func (e licenseEntry) expression() string {
	if e.Expression != "" {
		return e.Expression
	}
	return strings.Join(e.IDs, " OR ")
}

var (
	apacheOurs = licenseEntry{IDs: []string{"Apache-2.0"}, Texts: []licenseText{vendored("Apache-2.0.txt")},
		Copyright: "UmbraVoxResearch and contributors (our own code, like UmbraVOX itself)"}
	mitText = vendored("MIT.txt")
)

// nixLicenses keys the bundled shared libraries by the package name of
// their nix store path (ParseStorePath). The licenses are the upstream
// statements at the versions the dev VM image ships (nixpkgs
// b3da656039dc7a6240f27b2ef8cc6a3ef3bccae7); packaging/licenses/SOURCES.txt
// records the texts, the nixpkgs metadata and where they differ.
var gmpLicense = licenseEntry{IDs: []string{"LGPL-3.0-only", "GPL-2.0-only"}, Texts: []licenseText{vendored("LGPL-3.0.txt"), vendored("GPL-2.0.txt")},
	Copyright: "Free Software Foundation, Inc. (per-file notices in the source)",
	Note:      "GMP, under LGPL-3.0 or GPL-2.0 at the recipient's option (GMP 6.3.0 ships COPYING.LESSERv3 and COPYINGv2)"}

var nixLicenses = map[string]licenseEntry{
	"glibc": {IDs: []string{"LGPL-2.1-or-later"}, Texts: []licenseText{vendored("LGPL-2.1.txt")},
		Copyright: "Free Software Foundation, Inc. and the glibc contributors (per-file notices in the source)",
		Note:      "libc, libm, libdl, libpthread, librt and the dynamic loader ld-linux-x86-64.so.2, shipped unmodified"},
	"gcc": {Expression: "GPL-3.0-or-later WITH GCC-exception-3.1", Texts: []licenseText{vendored("GPL-3.0.txt"), vendored("GCC-Runtime-Library-Exception-3.1.txt")},
		Copyright: "Free Software Foundation, Inc.",
		Note:      "the GCC runtime library libatomic (store path gcc-<version>-lib), under the GCC Runtime Library Exception 3.1"},
	"bzip2": {IDs: []string{"bzip2-1.0.6"}, Texts: []licenseText{vendored("bzip2-1.0.8-LICENSE.txt")},
		Copyright: "Julian R Seward"},
	"elfutils": {IDs: []string{"GPL-2.0-only", "LGPL-3.0-or-later"}, Texts: []licenseText{vendored("GPL-2.0.txt"), vendored("LGPL-3.0.txt")},
		Copyright: "the elfutils authors (per-file notices in the source)",
		Note:      "libdw and libelf, under GPL-2.0-only or LGPL-3.0-or-later at the recipient's option"},
	"libffi": {IDs: []string{"MIT"}, Texts: []licenseText{vendored("libffi-3.5.2-LICENSE.txt")},
		Copyright: "Anthony Green, Red Hat, Inc and others"},
	"gmp":          gmpLicense,
	"gmp-with-cxx": gmpLicense, // the derivation of the dev VM image (libgmp built with its C++ interface)
	"xz": {IDs: []string{"0BSD"}, Texts: []licenseText{vendored("0BSD.txt"), vendored("xz-5.8.3-COPYING.txt")},
		Copyright: "The XZ Utils authors and contributors",
		Note:      "liblzma is under 0BSD (xz 5.8.3 COPYING); the GPL and LGPL names in nixpkgs' metadata apply to the package's tools and scripts, not to liblzma"},
	"numactl": {IDs: []string{"LGPL-2.1-only"}, Texts: []licenseText{vendored("LGPL-2.1.txt")},
		Copyright: "the numactl authors (per-file notices in the source)",
		Note:      "libnuma, under LGPL-2.1 (numactl 2.0.18 LICENSE.LGPL2.1)"},
	"sqlite": {IDs: []string{"blessing"}, Texts: []licenseText{vendored("SQLite-blessing.txt")},
		Copyright: "the author disclaims copyright (public domain)"},
	"zlib": {IDs: []string{"Zlib"}, Texts: []licenseText{vendored("zlib-1.3.2-LICENSE.txt")},
		Copyright: "Jean-loup Gailly and Mark Adler"},
	"zstd": {IDs: []string{"BSD-3-Clause", "GPL-2.0-only"}, Texts: []licenseText{vendored("zstd-1.5.7-LICENSE.txt"), vendored("GPL-2.0.txt")},
		Copyright: "Meta Platforms, Inc. and affiliates",
		Note:      "libzstd, under BSD-3-Clause or GPL-2.0-only at the recipient's option"},
}

// originLicenses keys the C components by their origin in
// csrc/PROVENANCE.tsv. Our own code (extracted C, adapters, CryptoGen
// output) is Apache-2.0 like UmbraVOX.
var originLicenses = map[string]licenseEntry{
	"extracted":  apacheOurs,
	"adapter":    apacheOurs,
	"cryptogen":  apacheOurs,
	"own":        apacheOurs,
	"unverified": {},
	"krmllib": {IDs: []string{"Apache-2.0", "MIT"},
		Texts:     []licenseText{{Path: "csrc/krml/LICENSE-APACHE", File: "krmllib-LICENSE-APACHE.txt"}, {Path: "csrc/krml/LICENSE-MIT", File: "krmllib-LICENSE-MIT.txt"}},
		Copyright: "2024 Eurydice Contributors",
		Note:      "the KaRaMeL runtime of the extracted C, under Apache-2.0 or MIT"},
	"hacl": {IDs: []string{"MIT"}, Texts: []licenseText{vendored("hacl-star-MIT-NOTICE.txt")},
		Copyright: "2016-2022 INRIA, CMU and Microsoft Corporation; 2022-2023 HACL* Contributors",
		Note:      "HACL* 504c298 (dist/gcc-compatible/), MIT or Apache-2.0; every vendored file carries the MIT notice"},
	"fiat": {IDs: []string{"MIT"}, Texts: []licenseText{{Path: "csrc/fiat/LICENSE-MIT", File: "fiat-crypto-LICENSE-MIT.txt"}},
		Copyright: "2015-2020 the fiat-crypto authors",
		Note:      "fiat-crypto v0.1.6, MIT OR Apache-2.0 OR BSD-1-Clause, used under MIT"},
	// mlkem-native is offered under Apache-2.0 OR ISC OR MIT. The SBOM and
	// the notices record the option UmbraVOX uses, Apache-2.0 (doc/LICENSING.md),
	// as the repository SBOM always did; the note names the alternatives, and
	// the upstream LICENSE file (which reproduces the three texts) ships.
	"mlkem-native": {IDs: []string{"Apache-2.0"}, Texts: []licenseText{vendored("mlkem-native-LICENSE.txt"), vendored("Apache-2.0.txt")},
		Copyright: "The mlkem-native project authors",
		Note:      "mlkem-native d2cae2be, Apache-2.0 OR ISC OR MIT; UmbraVOX uses Apache-2.0"},
	"pqclean":    apacheOurs,
	"monocypher": {IDs: []string{"BSD-2-Clause", "CC0-1.0"}, Texts: []licenseText{vendored("BSD-2-Clause.txt")}},
}

// haskellBootPackages are GHC's boot libraries: BSD-3-Clause under the
// Glasgow Haskell Compiler License.
var haskellBootPackages = map[string]bool{
	"array": true, "base": true, "binary": true, "bytestring": true,
	"containers": true, "deepseq": true, "directory": true, "exceptions": true,
	"filepath": true, "ghc-bignum": true, "ghc-boot": true, "ghc-boot-th": true,
	"ghc-compact": true, "ghc-heap": true, "ghc-prim": true, "ghci": true,
	"hpc": true, "integer-gmp": true, "mtl": true, "parsec": true,
	"pretty": true, "process": true, "stm": true, "template-haskell": true,
	"text": true, "time": true, "transformers": true, "unix": true,
	"rts": true, "ghc-internal": true, "ghc-experimental": true, "file-io": true,
	"os-string": true, "ghc-platform": true, "semaphore-compat": true,
	"Win32": true, "xhtml": true, "Cabal": true, "Cabal-syntax": true,
}

var ghcLicense = licenseEntry{IDs: []string{"BSD-3-Clause"}, Texts: []licenseText{vendored("GHC-9.14.1-LICENSE.txt")},
	Copyright: "The University Court of the University of Glasgow and the contributors (per-file notices in the source)",
	Note:      "GHC 9.14.1 boot library, under the Glasgow Haskell Compiler License (BSD-3-Clause)"}

// HaskellLicense is the license choices (`./uv sbom`) of a Haskell package.
func HaskellLicense(pkg string) ([]CDXLicenseChoice, error) {
	e, err := haskellLicense(pkg)
	if err != nil {
		return nil, err
	}
	return e.choices(), nil
}

// haskellLicense is the license entry of a Haskell package linked into the
// executables; a package without one is an error, never a missing license.
func haskellLicense(pkg string) (licenseEntry, error) {
	switch {
	case haskellBootPackages[pkg]:
		return ghcLicense, nil
	case pkg == "network":
		return licenseEntry{IDs: []string{"BSD-3-Clause"}, Texts: []licenseText{vendored("network-3.2.8.0-LICENSE.txt")},
			Copyright: "2002-2010, The University Court of the University of Glasgow; 2007-2010, Johan Tibell",
			Note:      "the one Haskell library of the executables that is not a GHC boot library (Hackage, network-3.2.8.0)"}, nil
	}
	return licenseEntry{}, fmt.Errorf("Haskell package %s has no license entry (tools/pkg/dist/licenses.go)", pkg)
}

// LicenseFile is one text of the bundle as the package carries it.
type LicenseFile struct {
	File   string `json:"file"`
	SHA256 string `json:"sha256"`
}

// WriteLicenseBundle copies every text the components name into dir (the
// package's licenses/ directory), each under its File name, and returns
// them sorted by name with the SHA-256 of the bytes written. A text named
// twice is written once; a text that is missing in the tree is an error.
func WriteLicenseBundle(root, dir string, comps []Component) ([]LicenseFile, error) {
	wanted, err := wantedTexts(comps)
	if err != nil {
		return nil, err
	}
	if err := os.MkdirAll(dir, 0o755); err != nil {
		return nil, err
	}
	names := make([]string, 0, len(wanted))
	for n := range wanted {
		names = append(names, n)
	}
	sort.Strings(names)
	out := make([]LicenseFile, 0, len(names))
	for _, n := range names {
		file, err := copyLicenseText(root, dir, wanted[n])
		if err != nil {
			return nil, err
		}
		out = append(out, file)
	}
	return out, nil
}

// wantedTexts collects the components' texts by file name.
func wantedTexts(comps []Component) (map[string]licenseText, error) {
	wanted := map[string]licenseText{}
	for _, c := range comps {
		for _, t := range c.Texts {
			if prev, dup := wanted[t.File]; dup && prev.Path != t.Path {
				return nil, fmt.Errorf("two texts named %s: %s and %s", t.File, prev.Path, t.Path)
			}
			wanted[t.File] = t
		}
	}
	if len(wanted) == 0 {
		return nil, fmt.Errorf("license bundle: no text")
	}
	return wanted, nil
}

func copyLicenseText(root, dir string, t licenseText) (LicenseFile, error) {
	data, err := os.ReadFile(filepath.Join(root, filepath.FromSlash(t.Path)))
	if err != nil {
		return LicenseFile{}, fmt.Errorf("license text %s: %w", t.Path, err)
	}
	if len(data) == 0 {
		return LicenseFile{}, fmt.Errorf("license text %s: empty", t.Path)
	}
	if err := os.WriteFile(filepath.Join(dir, t.File), data, 0o644); err != nil {
		return LicenseFile{}, err
	}
	sum := sha256.Sum256(data)
	return LicenseFile{File: t.File, SHA256: hex.EncodeToString(sum[:])}, nil
}
