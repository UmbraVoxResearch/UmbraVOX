// SPDX-License-Identifier: Apache-2.0
package dist

import (
	"bytes"
	"encoding/json"
	"os"
	"path/filepath"
	"reflect"
	"regexp"
	"strings"
	"testing"
	"time"
)

// realLibraries is the library list of the linux-x86_64 package as the
// packaging script wrote it for v0.7.0 (build/test-tmp/goose/b4, 2026-12-19):
// every bundled shared library with its digest and nix store path in the
// dev VM image.
const realLibraries = `1640ec4d1cfcc3c19430b368cbbb057c5652eac340ecba12cf9dfbe2c3769d07  ld-linux-x86-64.so.2  /nix/store/fjkx1l5cnskzrqacf08z7i8z17256w0j-glibc-2.42-61/lib/ld-linux-x86-64.so.2
d0ac5f3bf5f33ba7e9487ecf657511d29bbfcb4f300f2f30e0d1568685f23ee7  libatomic.so.1  /nix/store/si4q3zks5mn5jhzzyri9hhd3cv789vlm-gcc-15.2.0-lib/lib/libatomic.so.1.2.0
2b615cb8df4c09fbb25e0c19bce9da07f6fdb630ae94befc6b5cb3e8fb4031df  libbz2.so.1  /nix/store/2amncb4zvr32gm5d2i8m6gz29c02cn61-bzip2-1.0.8/lib/libbz2.so.1.0.8
6fcad203e10b304de3988b4e6e85df56a71f7ff9ae8898cb20fcf9bda330e2df  libc.so.6  /nix/store/fjkx1l5cnskzrqacf08z7i8z17256w0j-glibc-2.42-61/lib/libc.so.6
b865862b59d19329e775704b53560ae87bc09f2c4161f94101a9913b1936946e  libdl.so.2  /nix/store/fjkx1l5cnskzrqacf08z7i8z17256w0j-glibc-2.42-61/lib/libdl.so.2
6dbc74d76923ba5876a3f7c55bf4147974c0cde662a1421f142c9c7b027300f7  libdw.so.1  /nix/store/qph045w6z4ss6l0awl1sh228gdx98xns-elfutils-0.194/lib/libdw-0.194.so
546bc78e142c2df4597cf17a4c5d4f4dacb62de6ec08770f2f84475e3f9a5e1d  libelf.so.1  /nix/store/qph045w6z4ss6l0awl1sh228gdx98xns-elfutils-0.194/lib/libelf-0.194.so
f1e2b10d948a44a83f4aa7f03be009832dbee75f1e84f8ca4f4d1d38f3a9c5d8  libffi.so.8  /nix/store/hyai3q7gvdfppw4ky7s2mvhxvfyp5bh7-libffi-3.5.2/lib/libffi.so.8.2.0
acdcce8ccc9e7cb8b4459bccdd4073edc69153e1c5cc4d25968e46f3f89ac0a8  libgmp.so.10  /nix/store/1agm3iac17cykdmabxck60vwk5sjk4wc-gmp-with-cxx-6.3.0/lib/libgmp.so.10.5.0
51478f10fba176ae3b0c3394782f3b8a0fe015b362e288477c132c4d31a2f11a  liblzma.so.5  /nix/store/hmslvsxvs2ijb7iw5krdckai2im6vp2y-xz-5.8.3/lib/liblzma.so.5.8.3
1a5b421697440dc7095fed465890a3b964533a275b4043c689d1fd4ef57503e5  libm.so.6  /nix/store/fjkx1l5cnskzrqacf08z7i8z17256w0j-glibc-2.42-61/lib/libm.so.6
62980eba439e2bebf442ed608ae7c4617bf5e59e15e958f62d5f0ff49cd14d7a  libnuma.so.1  /nix/store/8xlwd35bpmj7n6bzjwfnr6vidpwicjdd-numactl-2.0.18/lib/libnuma.so.1.0.0
a91bfbc5485171fb38c6cce50e22c91f144628cadec61b57ce88c81b848d0828  libpthread.so.0  /nix/store/fjkx1l5cnskzrqacf08z7i8z17256w0j-glibc-2.42-61/lib/libpthread.so.0
6f485fa6927af7702c46ce27c2862a6459fdbfccae20b9e351ec54d0c76266b3  librt.so.1  /nix/store/fjkx1l5cnskzrqacf08z7i8z17256w0j-glibc-2.42-61/lib/librt.so.1
8378b745f5d169d7dd97937b0d390ebb262ee9d4b32d3dcbe2b7853340490ef0  libsqlite3.so  /nix/store/5087xk8l09k90gddzw8y9b4yypyn23a5-sqlite-3.51.2/lib/libsqlite3.so.3.51.2
28c32ea8ff4d42a32f8f485d43308e2253a7e448c26d397cf2b0d9b5ad8e9e2a  libz.so.1  /nix/store/ixhlv41i2wpl84xgjcks061dz4yssbg3-zlib-1.3.2/lib/libz.so.1.3.2
689114723cd530d5370e04a97e415fb0b37d87acacf2595a85e72c3391239b61  libzstd.so.1  /nix/store/k0rqiflg1vkn1kj96br5pfxj40p3srz4-zstd-1.5.7/lib/libzstd.so.1.5.7
`

// ParseStorePath: the store paths of the dev VM image, with the file under
// them, resolve to the package name and version the license table keys on.
func TestParseStorePath(t *testing.T) {
	cases := map[string][2]string{
		"/nix/store/fjkx1l5cnskzrqacf08z7i8z17256w0j-glibc-2.42-61/lib/libc.so.6":             {"glibc", "2.42-61"},
		"/nix/store/fjkx1l5cnskzrqacf08z7i8z17256w0j-glibc-2.42-61":                           {"glibc", "2.42-61"},
		"/nix/store/si4q3zks5mn5jhzzyri9hhd3cv789vlm-gcc-15.2.0-lib/lib/libatomic.so.1.2.0":   {"gcc", "15.2.0"},
		"/nix/store/1agm3iac17cykdmabxck60vwk5sjk4wc-gmp-with-cxx-6.3.0/lib/libgmp.so.10.5.0": {"gmp-with-cxx", "6.3.0"},
		"/nix/store/qph045w6z4ss6l0awl1sh228gdx98xns-elfutils-0.194/lib/libdw-0.194.so":       {"elfutils", "0.194"},
		"/nix/store/5087xk8l09k90gddzw8y9b4yypyn23a5-sqlite-3.51.2/lib/libsqlite3.so.3.51.2":  {"sqlite", "3.51.2"},
		"/nix/store/2amncb4zvr32gm5d2i8m6gz29c02cn61-bzip2-1.0.8/lib/libbz2.so.1.0.8":         {"bzip2", "1.0.8"},
		"/nix/store/hmslvsxvs2ijb7iw5krdckai2im6vp2y-xz-5.8.3/lib/liblzma.so.5.8.3":           {"xz", "5.8.3"},
		"/nix/store/8xlwd35bpmj7n6bzjwfnr6vidpwicjdd-numactl-2.0.18/lib/libnuma.so.1.0.0":     {"numactl", "2.0.18"},
		"/nix/store/ixhlv41i2wpl84xgjcks061dz4yssbg3-zlib-1.3.2/lib/libz.so.1.3.2":            {"zlib", "1.3.2"},
		"/nix/store/k0rqiflg1vkn1kj96br5pfxj40p3srz4-zstd-1.5.7/lib/libzstd.so.1.5.7":         {"zstd", "1.5.7"},
		"/nix/store/hyai3q7gvdfppw4ky7s2mvhxvfyp5bh7-libffi-3.5.2/lib/libffi.so.8.2.0":        {"libffi", "3.5.2"},
	}
	for p, want := range cases {
		n, v, err := ParseStorePath(p)
		if err != nil || n != want[0] || v != want[1] {
			t.Errorf("%s: %s %s %v, want %s %s", p, n, v, err, want[0], want[1])
		}
	}
	for name, p := range map[string]string{
		"not in the store":             "/usr/lib/libc.so.6",
		"no hash":                      "/nix/store/glibc-2.42-61/lib/libc.so.6",
		"hex hash, not nix base32":     "/nix/store/fjkx1l5cnskzrqacf08z7i8z17256e0j-glibc-2.42-61/lib/libc.so.6",
		"short hash":                   "/nix/store/fjkx1l5cnskzrqacf08z7i8z17256w0-glibc-2.42-61",
		"no version":                   "/nix/store/fjkx1l5cnskzrqacf08z7i8z17256w0j-glibc/lib/libc.so.6",
		"version starts with a letter": "/nix/store/fjkx1l5cnskzrqacf08z7i8z17256w0j-glibc-x/lib/libc.so.6",
		"empty":                        "",
	} {
		if _, _, err := ParseStorePath(p); err == nil {
			t.Errorf("%s: accepted", name)
		}
	}
}

// ParseBundledLibraries: the packaging script's three-column list; a line
// of another shape or an empty list is an error, never a silent loss.
func TestParseBundledLibraries(t *testing.T) {
	libs, err := ParseBundledLibraries(realLibraries)
	if err != nil || len(libs) != 17 {
		t.Fatalf("17 libraries: %d %v", len(libs), err)
	}
	first := BundledLibrary{SHA256: "1640ec4d1cfcc3c19430b368cbbb057c5652eac340ecba12cf9dfbe2c3769d07", Name: "ld-linux-x86-64.so.2",
		StorePath: "/nix/store/fjkx1l5cnskzrqacf08z7i8z17256w0j-glibc-2.42-61/lib/ld-linux-x86-64.so.2"}
	if libs[0] != first {
		t.Errorf("first library %+v, want %+v", libs[0], first)
	}
	for name, text := range map[string]string{
		"empty":            "",
		"blank":            "\n\n",
		"two columns":      "1640ec4d1cfcc3c19430b368cbbb057c5652eac340ecba12cf9dfbe2c3769d07  libc.so.6\n",
		"one column":       "libc.so.6\n",
		"short digest":     "1640ec  libc.so.6  /nix/store/fjkx1l5cnskzrqacf08z7i8z17256w0j-glibc-2.42-61/lib/libc.so.6\n",
		"uppercase digest": "1640EC4D1CFCC3C19430B368CBBB057C5652EAC340ECBA12CF9DFBE2C3769D07  libc.so.6  /nix/store/fjkx1l5cnskzrqacf08z7i8z17256w0j-glibc-2.42-61/lib/libc.so.6\n",
		"tabs":             "1640ec4d1cfcc3c19430b368cbbb057c5652eac340ecba12cf9dfbe2c3769d07\tlibc.so.6\t/nix/store/fjkx1l5cnskzrqacf08z7i8z17256w0j-glibc-2.42-61/lib/libc.so.6\n",
		"a heading line":   "Libraries bundled with UmbraVOX\n" + realLibraries,
		"one bad line":     strings.TrimSuffix(realLibraries, "\n") + "\nlibc.so.6\n",
	} {
		if _, err := ParseBundledLibraries(text); err == nil {
			t.Errorf("%s: accepted", name)
		}
	}
}

// The real library list resolves to eleven licensed packages, one
// component per library; a library from a package the table does not
// know is an error.
func TestBundledComponents(t *testing.T) {
	libs, err := ParseBundledLibraries(realLibraries)
	if err != nil {
		t.Fatal(err)
	}
	comps, err := BundledComponents(libs)
	if err != nil {
		t.Fatal(err)
	}
	checkBundledSet(t, comps, len(libs))
	checkBundledRefusals(t)
}

func checkBundledSet(t *testing.T, comps []Component, libs int) {
	t.Helper()
	pkgs := map[string]bool{}
	for _, c := range comps {
		pkgs[c.CDX.Name] = true
		checkBundledRecord(t, c)
	}
	want := []string{"glibc", "gcc", "bzip2", "elfutils", "libffi", "gmp-with-cxx", "xz", "numactl", "sqlite", "zlib", "zstd"}
	if len(comps) != libs || len(pkgs) != len(want) {
		t.Fatalf("%d components, packages %v, want %d packages %v", len(comps), pkgs, len(want), want)
	}
	for _, w := range want {
		if !pkgs[w] {
			t.Errorf("package %s missing", w)
		}
	}
}

func checkBundledRecord(t *testing.T, c Component) {
	t.Helper()
	if c.Group != "bundled shared library" || len(c.Texts) == 0 || c.License == "" || len(c.CDX.Licenses) == 0 || c.CDX.Version == "" ||
		len(c.CDX.Hashes) != 1 || len(c.CDX.Properties) != 2 {
		t.Errorf("incomplete component %+v", c)
	}
}

func checkBundledRefusals(t *testing.T) {
	t.Helper()
	for name, path := range map[string]string{
		"unknown package":  "/nix/store/fjkx1l5cnskzrqacf08z7i8z17256w0j-libfoo-1.0/lib/libfoo.so.1",
		"not a store path": "/usr/lib/libc.so.6",
		"plain name":       "libc.so.6",
	} {
		if _, err := BundledComponents([]BundledLibrary{{SHA256: strings.Repeat("a", 64), Name: "x.so", StorePath: path}}); err == nil {
			t.Errorf("%s: accepted", name)
		}
	}
}

// HaskellComponents: the closure of the executables in the cabal plan, one
// component per package; a unit nothing reaches is not a component, a
// package without a license entry or a missing executable is an error.
func TestHaskellComponents(t *testing.T) {
	const plan = `{"install-plan":[
		{"id":"base-4.22.0.0-9f07","type":"pre-existing","pkg-name":"base","pkg-version":"4.22.0.0","depends":["ghc-prim-0.14.0-abc","rts-1.0.2"]},
		{"id":"ghc-prim-0.14.0-abc","type":"pre-existing","pkg-name":"ghc-prim","pkg-version":"0.14.0","depends":["rts-1.0.2"]},
		{"id":"rts-1.0.2","type":"pre-existing","pkg-name":"rts","pkg-version":"1.0.2"},
		{"id":"network-3.2.8.0-1111","type":"pre-existing","pkg-name":"network","pkg-version":"3.2.8.0","depends":["base-4.22.0.0-9f07"]},
		{"id":"containers-0.7-e","type":"pre-existing","pkg-name":"containers","pkg-version":"0.7.0.0","depends":["base-4.22.0.0-9f07"]},
		{"id":"some-test-lib-1.0-x","type":"pre-existing","pkg-name":"some-test-lib","pkg-version":"1.0","depends":[]},
		{"id":"UmbraVox-0.7.0-inplace","type":"configured","pkg-name":"UmbraVox","pkg-version":"0.7.0","depends":["base-4.22.0.0-9f07","network-3.2.8.0-1111"]},
		{"id":"UmbraVox-0.7.0-inplace-umbravox","type":"configured","pkg-name":"UmbraVox","pkg-version":"0.7.0","component-name":"exe:umbravox","depends":["UmbraVox-0.7.0-inplace"]},
		{"id":"UmbraVox-0.7.0-inplace-umbravox-headless","type":"configured","pkg-name":"UmbraVox","pkg-version":"0.7.0","component-name":"exe:umbravox-headless","depends":["UmbraVox-0.7.0-inplace","containers-0.7-e"]},
		{"id":"UmbraVox-0.7.0-inplace-test","type":"configured","pkg-name":"UmbraVox","pkg-version":"0.7.0","component-name":"test:main","depends":["some-test-lib-1.0-x"]}
	]}`
	comps, err := HaskellComponents([]byte(plan), "exe:umbravox", "exe:umbravox-headless")
	if err != nil {
		t.Fatal(err)
	}
	checkHaskellSet(t, comps)
	checkTUIClosure(t, plan)
	checkPlanRefusals(t, plan)
}

func checkHaskellSet(t *testing.T, comps []Component) {
	t.Helper()
	names := map[string]string{}
	for _, c := range comps {
		names[c.CDX.Name] = c.CDX.Version
		if c.Group != "Haskell library" || len(c.Texts) == 0 || c.CDX.PURL == "" || len(c.CDX.Licenses) == 0 {
			t.Errorf("incomplete component %+v", c)
		}
	}
	checkHaskellVersions(t, names)
	if names["UmbraVox"] != "" || names["some-test-lib"] != "" {
		t.Errorf("the package itself or a test-only library is a component: %v", names)
	}
}

func checkHaskellVersions(t *testing.T, names map[string]string) {
	t.Helper()
	want := map[string]string{"base": "4.22.0.0", "ghc-prim": "0.14.0", "rts": "1.0.2", "network": "3.2.8.0", "containers": "0.7.0.0"}
	if len(names) != len(want) {
		t.Fatalf("components %v, want %v", names, want)
	}
	for n, v := range want {
		if names[n] != v {
			t.Errorf("%s %s, want %s", n, names[n], v)
		}
	}
}

// checkTUIClosure: the TUI executable alone does not reach containers.
func checkTUIClosure(t *testing.T, plan string) {
	t.Helper()
	// The TUI executable alone does not reach containers.
	comps, err := HaskellComponents([]byte(plan), "exe:umbravox")
	if err != nil {
		t.Fatal(err)
	}
	for _, c := range comps {
		if c.CDX.Name == "containers" {
			t.Error("containers is a component of a build that does not reach it")
		}
	}
}

func checkPlanRefusals(t *testing.T, plan string) {
	t.Helper()
	for name, mutate := range map[string]func(string) string{
		"unknown package": func(s string) string { return strings.Replace(s, `"pkg-name":"network"`, `"pkg-name":"network2"`, 1) },
		"missing exe": func(s string) string {
			return strings.ReplaceAll(s, `"component-name":"exe:`, `"component-name":"other:`)
		},
		"dangling depends": func(s string) string { return strings.Replace(s, `"rts-1.0.2"]`, `"rts-9.9.9"]`, 1) },
		"not json":         func(string) string { return `{` },
		"no plan":          func(string) string { return `{}` },
		"two versions": func(s string) string {
			s = strings.Replace(s, `{"id":"rts-1.0.2",`,
				`{"id":"base-4.21.0.0-xyz","type":"pre-existing","pkg-name":"base","pkg-version":"4.21.0.0","depends":[]},{"id":"rts-1.0.2",`, 1)
			return strings.Replace(s, `"depends":["rts-1.0.2"]}`, `"depends":["rts-1.0.2","base-4.21.0.0-xyz"]}`, 1)
		},
	} {
		if _, err := HaskellComponents([]byte(mutate(plan)), "exe:umbravox", "exe:umbravox-headless"); err == nil {
			t.Errorf("%s: accepted", name)
		}
	}
}

// PackageSBOM is deterministic (two calls, one byte string; the component
// order does not depend on the input order) and bound to the build time:
// another epoch changes the timestamp and nothing else.
func TestPackageSBOM(t *testing.T) {
	comps := testComponents()
	a, err := PackageSBOM(testVersion, testSource.CommitTime, comps)
	if err != nil {
		t.Fatal(err)
	}
	b, err := PackageSBOM(testVersion, testSource.CommitTime, reversed(comps))
	if err != nil || !bytes.Equal(a, b) {
		t.Fatalf("component order changes the document (%v)", err)
	}
	want := checkSBOMTimestamp(t, a, comps)
	checkSBOMDocument(t, a, want, len(comps))
	if _, err := PackageSBOM(testVersion, testSource.CommitTime, nil); err == nil {
		t.Error("no component accepted")
	}
	if err := ValidatePackageSBOM(a, testVersion, testSource.CommitTime); err != nil {
		t.Fatalf("own document refused: %v", err)
	}
}

// checkSBOMTimestamp: only the timestamp follows the epoch; it returns it.
func checkSBOMTimestamp(t *testing.T, a []byte, comps []Component) string {
	t.Helper()
	later, _ := PackageSBOM(testVersion, testSource.CommitTime+3600, comps)
	want := time.Unix(testSource.CommitTime, 0).UTC().Format(time.RFC3339)
	if bytes.Equal(a, later) || !bytes.Contains(a, []byte(`"timestamp": "`+want+`"`)) {
		t.Errorf("the timestamp is not the SOURCE_DATE_EPOCH as RFC 3339 (%s)", want)
	}
	if string(bytes.Replace(later, []byte(time.Unix(testSource.CommitTime+3600, 0).UTC().Format(time.RFC3339)), []byte(want), 1)) != string(a) {
		t.Error("another epoch changed more than the timestamp")
	}
	return want
}

// checkSBOMDocument reads the document back and checks its contents.
// sbomDoc is the document as a reader sees it.
type sbomDoc struct {
	BOMFormat   string `json:"bomFormat"`
	SpecVersion string `json:"specVersion"`
	Metadata    struct {
		Timestamp string `json:"timestamp"`
		Tools     []struct {
			Name string `json:"name"`
		} `json:"tools"`
		Component struct {
			Type, Name, Version string
		} `json:"component"`
	} `json:"metadata"`
	Components []struct {
		Type string `json:"type"`
		Name string `json:"name"`
	} `json:"components"`
}

func checkSBOMDocument(t *testing.T, a []byte, want string, given int) {
	t.Helper()
	var doc sbomDoc
	if err := json.Unmarshal(a, &doc); err != nil || doc.BOMFormat != "CycloneDX" || doc.SpecVersion != "1.5" || len(doc.Metadata.Tools) != 1 || doc.Metadata.Tools[0].Name != sbomToolName {
		t.Fatalf("not a CycloneDX 1.5 document of %s: %v %s %s", sbomToolName, err, doc.BOMFormat, doc.SpecVersion)
	}
	checkSBOMContents(t, doc, want, given)
}

func checkSBOMContents(t *testing.T, doc sbomDoc, want string, given int) {
	t.Helper()
	if doc.Metadata.Timestamp != want || doc.Metadata.Component.Type != "application" || doc.Metadata.Component.Name != "UmbraVOX" || doc.Metadata.Component.Version != testVersion {
		t.Errorf("metadata %+v", doc.Metadata)
	}
	if len(doc.Components) != given {
		t.Fatalf("%d components in the document, %d given", len(doc.Components), given)
	}
	checkSBOMOrder(t, doc)
}

func checkSBOMOrder(t *testing.T, doc sbomDoc) {
	t.Helper()
	for i := 1; i < len(doc.Components); i++ {
		if doc.Components[i-1].Name > doc.Components[i].Name {
			t.Errorf("components not sorted: %s after %s", doc.Components[i].Name, doc.Components[i-1].Name)
		}
		if doc.Components[i].Type != "library" {
			t.Errorf("%s is a %s", doc.Components[i].Name, doc.Components[i].Type)
		}
	}
}

func reversed(c []Component) []Component {
	out := append([]Component(nil), c...)
	for i, j := 0, len(out)-1; i < j; i, j = i+1, j-1 {
		out[i], out[j] = out[j], out[i]
	}
	return out
}

// ValidatePackageSBOM fault controls: the document the package carries
// must be the one PackageSBOM writes for this version and build time, with
// every component licensed.
func TestValidatePackageSBOM(t *testing.T) {
	good := mustSBOM(t, testVersion)
	reserialize := sbomMutator(t, good)
	var bom CDXBOM
	json.Unmarshal(good, &bom)
	var lib int
	for i, c := range bom.Components {
		if c.Name == "base" {
			lib = i
		}
	}
	cases := map[string][]byte{
		"not json":             []byte("not json"),
		"empty":                nil,
		"trailing data":        append(append([]byte(nil), good...), []byte("{}")...),
		"unknown field":        bytes.Replace(good, []byte(`"bomFormat"`), []byte(`"extra": 1, "bomFormat"`), 1),
		"other spec version":   reserialize(func(b *CDXBOM) { b.SpecVersion = "1.6" }),
		"other format":         reserialize(func(b *CDXBOM) { b.BOMFormat = "SPDX" }),
		"other application":    reserialize(func(b *CDXBOM) { b.Metadata.Component.Name = "Other" }),
		"other type":           reserialize(func(b *CDXBOM) { b.Metadata.Component.Type = "library" }),
		"no components":        reserialize(func(b *CDXBOM) { b.Components = nil }),
		"unlicensed component": reserialize(func(b *CDXBOM) { b.Components[lib].Licenses = nil }),
		"empty license entry":  reserialize(func(b *CDXBOM) { b.Components[lib].Licenses = []CDXLicenseChoice{{}} }),
		"unnamed component":    reserialize(func(b *CDXBOM) { b.Components[lib].Name = "" }),
		"unversioned component": reserialize(func(b *CDXBOM) {
			b.Components[lib].Version = ""
		}),
	}
	for name, data := range cases {
		if err := ValidatePackageSBOM(data, testVersion, testSource.CommitTime); err == nil {
			t.Errorf("%s: accepted", name)
		}
	}
	checkOtherBuildRefused(t, good)
	// A component of unverified origin is listed without a license, by design.
	u := reserialize(func(b *CDXBOM) {
		b.Components[lib].Name = "unverified-" + b.Components[lib].Name
		b.Components[lib].Licenses = nil
	})
	if err := ValidatePackageSBOM(u, testVersion, testSource.CommitTime); err != nil {
		t.Errorf("an unverified component without a license refused: %v", err)
	}
}

// sbomMutator re-serializes the good document with a change.
func sbomMutator(t *testing.T, good []byte) func(func(*CDXBOM)) []byte {
	t.Helper()
	reserialize := func(mutate func(*CDXBOM)) []byte {
		var bom CDXBOM
		if err := json.Unmarshal(good, &bom); err != nil {
			t.Fatal(err)
		}
		mutate(&bom)
		data, err := json.MarshalIndent(bom, "", "  ")
		if err != nil {
			t.Fatal(err)
		}
		return data
	}
	return reserialize
}

func checkOtherBuildRefused(t *testing.T, good []byte) {
	t.Helper()
	for name, call := range map[string]func() error{
		"other version": func() error { return ValidatePackageSBOM(good, "v0.6.0", testSource.CommitTime) },
		"other epoch":   func() error { return ValidatePackageSBOM(good, testVersion, testSource.CommitTime+1) },
	} {
		if err := call(); err == nil {
			t.Errorf("%s: accepted", name)
		}
	}
}

// Notices: every component with its license and texts, and the heading
// the package check reads.
func TestNotices(t *testing.T) {
	n := string(Notices(testVersion, "linux-x86_64", SortedComponents(testComponents())))
	for _, want := range []string{
		"Third-party notices of UmbraVOX v0.7.0 (linux-x86_64, strict profile)\n",
		"\nBundled shared library\n", "\nHaskell library\n", "\nC component\n",
		"  glibc 2.42-61\n", "    License: LGPL-2.1-or-later\n", "    Text:    licenses/LGPL-2.1.txt\n",
		"  base 4.22.0.0\n", "    Text:    licenses/GHC-9.14.1-LICENSE.txt\n",
		"  karamel-krmllib-prims 0.0.0\n", "    Text:    licenses/krmllib-LICENSE-APACHE.txt\n", "    Text:    licenses/krmllib-LICENSE-MIT.txt\n",
		"CycloneDX 1.5", "BUILD-INFO.json",
	} {
		if !strings.Contains(n, want) {
			t.Errorf("notices lack %q", want)
		}
	}
	if strings.Contains(n, "UmbraVox-0.7.0") {
		t.Error("the package itself is listed as a third-party component")
	}
	// A group without members has no heading.
	if strings.Contains(string(Notices(testVersion, "t", testComponents()[:1])), "Haskell library") {
		t.Error("an empty group has a heading")
	}
}

// The vendored texts are what SOURCES.txt says they are (sha256), every
// text is listed, and every entry of the license tables names texts that
// exist and are not empty: a package never ships without them.
func TestLicenseBundleIntegrity(t *testing.T) {
	root := repositoryRoot(t)
	src, listed := checkVendoredTexts(t, root)
	checkTableTexts(t, root, src, listed)
	checkWrittenBundle(t, root)
	checkBundleRefusals(t, root)
}

// checkVendoredTexts checks licenses/ against its SOURCES.txt and returns
// that file and the names it lists.
func checkVendoredTexts(t *testing.T, root string) ([]byte, map[string]bool) {
	t.Helper()
	src, err := os.ReadFile(filepath.Join(root, LicensesDir, "SOURCES.txt"))
	if err != nil {
		t.Fatal(err)
	}
	listed := checkListedDigests(t, root, src)
	if len(listed) < 20 {
		t.Fatalf("%d texts listed in SOURCES.txt", len(listed))
	}
	entries, err := filepath.Glob(filepath.Join(root, LicensesDir, "*"))
	if err != nil {
		t.Fatal(err)
	}
	for _, e := range entries {
		name := filepath.Base(e)
		if name != "SOURCES.txt" && name != "README.txt" && !listed[name] {
			t.Errorf("%s is not in SOURCES.txt", name)
		}
	}
	return src, listed
}

func checkListedDigests(t *testing.T, root string, src []byte) map[string]bool {
	t.Helper()
	line := regexp.MustCompile(`(?m)^([0-9a-f]{64})  (\S+)$`)
	listed := map[string]bool{}
	for _, m := range line.FindAllStringSubmatch(string(src), -1) {
		p := filepath.Join(root, LicensesDir, m[2])
		sum, err := fileSHA256(p)
		if err != nil {
			t.Errorf("%s: %v", m[2], err)
			continue
		}
		if sum != m[1] {
			t.Errorf("%s: sha256 %s, SOURCES.txt says %s", m[2], sum, m[1])
		}
		listed[m[2]] = true
	}
	return listed
}

// checkTableTexts: every license table entry has texts that exist and are
// recorded.
func checkTableTexts(t *testing.T, root string, src []byte, listed map[string]bool) {
	t.Helper()
	all := allLicenseEntries(t)
	seen := map[string]bool{}
	for _, e := range all {
		if len(e.Texts) == 0 || (len(e.IDs) == 0 && e.Expression == "") {
			t.Errorf("entry %+v without texts or license", e)
		}
		for _, txt := range e.Texts {
			if seen[txt.Path] {
				continue
			}
			seen[txt.Path] = true
			checkTableText(t, root, src, listed, txt)
		}
	}
	checkTreeTextsListed(t, seen)
}

func checkTreeTextsListed(t *testing.T, seen map[string]bool) {
	t.Helper()
	if !seen["csrc/krml/LICENSE-APACHE"] || !seen["csrc/fiat/LICENSE-MIT"] {
		t.Error("the krmllib and fiat texts of the tree are not in the tables")
	}
}

func checkTableText(t *testing.T, root string, src []byte, listed map[string]bool, txt licenseText) {
	t.Helper()
	data, err := os.ReadFile(filepath.Join(root, filepath.FromSlash(txt.Path)))
	if err != nil || len(data) == 0 {
		t.Errorf("text %s: %v (%d bytes)", txt.Path, err, len(data))
	}
	if strings.HasPrefix(txt.Path, LicensesDir+"/") {
		if !listed[txt.File] {
			t.Errorf("vendored text %s is not in SOURCES.txt", txt.Path)
		}
	} else if !strings.Contains(string(src), txt.Path) {
		t.Errorf("text %s taken from the tree is not recorded in SOURCES.txt", txt.Path)
	}
}

// allLicenseEntries are the entries of the license tables.
func allLicenseEntries(t *testing.T) []licenseEntry {
	t.Helper()
	var all []licenseEntry
	for _, e := range nixLicenses {
		all = append(all, e)
	}
	for _, e := range originLicenses {
		if len(e.Texts) > 0 { // "unverified" is the empty entry by design: no license to claim
			all = append(all, e)
		}
	}
	all = append(all, ghcLicense, haskellEntry(t, "network"))
	return all
}

// checkWrittenBundle checks what WriteLicenseBundle writes.
func checkWrittenBundle(t *testing.T, root string) {
	t.Helper()
	// The same texts through the writer: names are unique, the bytes written
	// are those of the source the table names (vendored or in the tree).
	source := map[string]string{}
	for _, c := range testComponents() {
		for _, txt := range c.Texts {
			source[txt.File] = txt.Path
		}
	}
	files, err := WriteLicenseBundle(root, filepath.Join(t.TempDir(), "licenses"), testComponents())
	if err != nil {
		t.Fatal(err)
	}
	names := checkBundleDigests(t, root, files, source)
	for _, want := range []string{"LGPL-2.1.txt", "GHC-9.14.1-LICENSE.txt", "krmllib-LICENSE-APACHE.txt", "krmllib-LICENSE-MIT.txt"} {
		if !names[want] {
			t.Errorf("%s not written", want)
		}
	}
}

func checkBundleDigests(t *testing.T, root string, files []LicenseFile, source map[string]string) map[string]bool {
	t.Helper()
	names := map[string]bool{}
	for _, f := range files {
		if names[f.File] {
			t.Errorf("%s written twice", f.File)
		}
		names[f.File] = true
		sum, err := fileSHA256(filepath.Join(root, filepath.FromSlash(source[f.File])))
		if err != nil || sum != f.SHA256 {
			t.Errorf("%s: digest %s, the source %s has %s (%v)", f.File, f.SHA256, source[f.File], sum, err)
		}
	}
	return names
}

// checkBundleRefusals: a missing, absent or ambiguous text is an error.
func checkBundleRefusals(t *testing.T, root string) {
	t.Helper()
	// A component naming a text that is not in the tree is an error.
	missing := testComponents()
	missing[0].Texts = []licenseText{vendored("no-such-text.txt")}
	if _, err := WriteLicenseBundle(root, filepath.Join(t.TempDir(), "licenses"), missing); err == nil {
		t.Error("a missing text accepted")
	}
	empty := testComponents()
	empty[0].Texts = nil
	if _, err := WriteLicenseBundle(root, filepath.Join(t.TempDir(), "licenses"), empty[:1]); err == nil {
		t.Error("a component without a text written")
	}
	two := testComponents()
	two[0].Texts = []licenseText{vendored("MIT.txt")}
	two[0].Texts = append(two[0].Texts, licenseText{Path: "csrc/krml/LICENSE-MIT", File: "MIT.txt"})
	if _, err := WriteLicenseBundle(root, filepath.Join(t.TempDir(), "licenses"), two[:1]); err == nil {
		t.Error("two texts named MIT.txt accepted")
	}
}

func haskellEntry(t *testing.T, pkg string) licenseEntry {
	t.Helper()
	e, err := haskellLicense(pkg)
	if err != nil {
		t.Fatal(err)
	}
	return e
}

// The repository's registry resolves to C components with a license each:
// one component per linked row of our own making (extracted C, its
// adapters, krmllib, CryptoGen), one per vendored library with a linked
// row, and none for a row compiled nowhere or a test oracle; no linked row
// is of unverified origin (which would ship without a license). The
// expectation is derived here from the registry rows by this file's own
// table, not by the implementation's switch: every origin a linked row has
// is in exactly one of the three sets below, and a linked row of any other
// origin fails here (and CComponents, which has no rule for it).
func TestRepositoryCComponents(t *testing.T) {
	root := repositoryRoot(t)
	rows, problems, err := ReadProvenance(root)
	if err != nil || len(problems) > 0 {
		t.Fatalf("registry: %v %v", err, problems)
	}
	expected, libraries := expectedCComponents(t, rows)
	comps, err := CComponents(root)
	if err != nil {
		t.Fatal(err)
	}
	if len(comps) != expected || expected < 20 {
		t.Fatalf("%d C components, the registry's linked rows give %d", len(comps), expected)
	}
	byName := checkCComponentRecords(t, comps)
	checkRuntimeComponents(t, root, byName)
	checkPackageURLs(t, comps)
	checkNoFiatAndSBOM(t, root, byName, libraries, len(comps))
}

func checkNoFiatAndSBOM(t *testing.T, root string, byName map[string]Component, libraries map[string]bool, n int) {
	t.Helper()
	if _, ok := byName["fiat-crypto"]; ok || libraries["fiat"] {
		t.Error("fiat-crypto is listed although no linked row has that origin")
	}
	sbom, err := ProvenanceComponents(root)
	if err != nil || len(sbom) != n {
		t.Fatalf("SBOM components %d %v, license index %d", len(sbom), err, n)
	}
}

// expectedCComponents counts the components the linked rows give.
func expectedCComponents(t *testing.T, rows []ProvenanceRow) (int, map[string]bool) {
	t.Helper()
	perFile := map[string]bool{"extracted": true, "adapter": true, "krmllib": true, "cryptogen": true, "unverified": true}
	perLibrary := map[string]bool{"hacl": true, "fiat": true, "mlkem-native": true}
	notAComponent := map[string]bool{"own": true} // our hand-written C: UmbraVOX itself
	expected, libraries := 0, map[string]bool{}
	for _, r := range rows {
		switch r.Role {
		case "runtime", "link-probe":
		default:
			continue
		}
		switch {
		case perFile[r.Origin]:
			expected++
		case perLibrary[r.Origin]:
			libraries[r.Origin] = true
		case notAComponent[r.Origin]:
		default:
			t.Errorf("%s:%d: linked row of origin %q is neither a component nor excluded", ProvenancePath, r.Line, r.Origin)
		}
	}
	expected += len(libraries)
	return expected, libraries
}

func checkCComponentRecords(t *testing.T, comps []Component) map[string]Component {
	t.Helper()
	byName := map[string]Component{}
	for _, c := range comps {
		if c.Group != "C component" || len(c.CDX.Licenses) == 0 || len(c.Texts) == 0 {
			t.Errorf("C component %s %s without license or text", c.CDX.Name, c.CDX.Version)
		}
		if strings.HasPrefix(c.CDX.Name, "unverified-") {
			t.Errorf("a linked C file of unverified origin: %s", c.CDX.Description)
		}
		byName[c.CDX.Name] = c
	}
	return byName
}

// checkRuntimeComponents: the expected components are there, the runtime
// files by their own hash.
func checkRuntimeComponents(t *testing.T, root string, byName map[string]Component) {
	t.Helper()
	for _, name := range []string{"hacl-star", "mlkem-native", "karamel-krmllib-prims", "cryptogen-aes256",
		"umbravox-extracted-Impl_AES256GCM_Api", "umbravox-extracted-Impl_SHA256_Api",
		"umbravox-adapter-aesgcm", "umbravox-adapter-sha256"} {
		if _, ok := byName[name]; !ok {
			t.Errorf("%s is not a component of the package", name)
		}
	}
	// The runtime AES-256-GCM/SHA-256 path: the extracted C and the adapters
	// that wrap it are each listed by the SHA-256 of their file, Apache-2.0.
	for file, name := range map[string]string{
		"csrc/extracted/Impl_AES256GCM_Api.c": "umbravox-extracted-Impl_AES256GCM_Api",
		"csrc/extracted/Impl_SHA256_Api.c":    "umbravox-extracted-Impl_SHA256_Api",
		"csrc/extracted/aesgcm.c":             "umbravox-adapter-aesgcm",
		"csrc/extracted/sha256.c":             "umbravox-adapter-sha256",
	} {
		if c, ok := byName[name]; ok { // else reported above
			checkFileComponent(t, root, c, file)
		}
	}
}

func checkPackageURLs(t *testing.T, comps []Component) {
	t.Helper()
	// The vendored libraries carry the package URL of the commit the tree
	// holds and the license recorded for them (review of the B5 fix: the
	// moved reader had dropped the package URLs). A file of our own making
	// is not an upstream package and carries none.
	for _, c := range comps {
		if _, ok := vendoredRecords[c.CDX.Name]; ok {
			checkVendoredRecord(t, c)
		} else if c.CDX.PURL != "" {
			t.Errorf("%s: package URL %q on a file of our own making", c.CDX.Name, c.CDX.PURL)
		}
	}
}

// A linked row of an origin without a component rule is an error, never a
// silent omission (review of B5, finding 1: the moved reader had dropped
// the adapters this way). pqclean and monocypher are test oracles today;
// were either linked, CComponents would stop instead of skipping it. A
// test-oracle or unused row of the same origin is not a component and is
// not an error.
// syntheticRegistry is a source tree that holds only a registry with the
// given rows (no C file: the vendored libraries need none).
func syntheticRegistry(t *testing.T, rows ...string) string {
	t.Helper()
	root := t.TempDir()
	if err := os.MkdirAll(filepath.Join(root, "csrc"), 0o755); err != nil {
		t.Fatal(err)
	}
	p := filepath.Join(root, filepath.FromSlash(ProvenancePath))
	if err := os.WriteFile(p, []byte(strings.Join(rows, "\n")+"\n"), 0o644); err != nil {
		t.Fatal(err)
	}
	return root
}

func TestCComponentsRefuseLinkedOriginWithoutRule(t *testing.T) {
	for _, origin := range []string{"pqclean", "monocypher"} {
		checkLinkedOriginRefused(t, origin)
	}
	// Not linked: no component, no error.
	root := syntheticRegistry(t,
		"csrc/a.c\tpqclean\ttest-oracle\t-\t-\toracle",
		"csrc/b.c\tmonocypher\tunused\t-\t-\tnot compiled, by design")
	comps, err := CComponents(root)
	if err != nil || len(comps) != 0 {
		t.Errorf("oracle and unused rows gave %d components, %v", len(comps), err)
	}
	// own: linked, deliberately not a component, no error.
	root = syntheticRegistry(t, "csrc/x.c\town\truntime\t-\t-\thelper")
	if comps, err = CComponents(root); err != nil || len(comps) != 0 {
		t.Errorf("an own row gave %d components, %v", len(comps), err)
	}
}

func checkLinkedOriginRefused(t *testing.T, origin string) {
	t.Helper()
	root := syntheticRegistry(t, "csrc/x.c\t"+origin+"\truntime\t-\t-\tlinked")
	_, err := CComponents(root)
	if err == nil || !strings.Contains(err.Error(), `origin "`+origin+`" has no component rule`) {
		t.Errorf("%s: a linked row accepted: %v", origin, err)
	}
	if _, err := ProvenanceComponents(root); err == nil {
		t.Errorf("%s: ProvenanceComponents accepted a linked row", origin)
	}
}

// checkFileComponent fails unless c is the component of our own C file
// file (relative to root): listed by the SHA-256 of that file alone, and
// Apache-2.0.
func checkFileComponent(t *testing.T, root string, c Component, file string) {
	t.Helper()
	sum, err := fileSHA256(filepath.Join(root, filepath.FromSlash(file)))
	if err != nil {
		t.Fatal(err)
	}
	if len(c.CDX.Hashes) != 1 || c.CDX.Hashes[0].Alg != "SHA-256" || c.CDX.Hashes[0].Content != sum {
		t.Errorf("%s: hash %+v, the file's SHA-256 is %s", c.CDX.Name, c.CDX.Hashes, sum)
	}
	if c.License != "Apache-2.0" {
		t.Errorf("%s: license %q, want Apache-2.0", c.CDX.Name, c.License)
	}
}

// vendoredRecord is what the SBOM and the license index record for a
// vendored library: the commit the tree holds as its version, its package
// URL (the correlation identifier of a vulnerability scanner) and the one
// license it is recorded under (HEAD's repository SBOM had these; the
// moved reader dropped the package URLs and nothing caught it — review of
// the B5 fix, finding 1).
type vendoredRecord struct{ version, purl, license string }

var vendoredRecords = map[string]vendoredRecord{
	"hacl-star":    {"504c298", "pkg:github/hacl-star/hacl-star@504c298", "MIT"},
	"mlkem-native": {"d2cae2be", "pkg:github/pq-code-package/mlkem-native@d2cae2be522a67bfae26100fdb520576f1b2ef90", "Apache-2.0"},
	"fiat-crypto":  {"v0.1.6", "pkg:github/mit-plv/fiat-crypto@9d0682462646bf645cba7409fa45794dee0418aa", "MIT"},
}

// checkVendoredRecord fails unless c is the component vendoredRecords names:
// a library at that commit with that package URL, recorded under that one
// license with its texts and copyright, described, and with no hash of a
// file (the registry's rows name the files).
func checkVendoredRecord(t *testing.T, c Component) {
	t.Helper()
	w, ok := vendoredRecords[c.CDX.Name]
	if !ok {
		t.Errorf("%s is not one of the vendored libraries %v", c.CDX.Name, vendoredRecords)
		return
	}
	if c.CDX.Type != "library" || c.CDX.Version != w.version {
		t.Errorf("%s: %s %s, want library %s", c.CDX.Name, c.CDX.Type, c.CDX.Version, w.version)
	}
	if c.CDX.PURL != w.purl {
		t.Errorf("%s: purl %q, want %s", c.CDX.Name, c.CDX.PURL, w.purl)
	}
	checkVendoredLicense(t, c, w.license)
}

func checkVendoredLicense(t *testing.T, c Component, license string) {
	t.Helper()
	if c.License != license || len(c.CDX.Licenses) != 1 || c.CDX.Licenses[0].License == nil || c.CDX.Licenses[0].License.ID != license {
		t.Errorf("%s: license %s (%d choices), want %s alone", c.CDX.Name, c.License, len(c.CDX.Licenses), license)
	}
	checkVendoredShape(t, c)
}

func checkVendoredShape(t *testing.T, c Component) {
	t.Helper()
	if c.Group != "C component" || len(c.Texts) == 0 || c.Copyright == "" || c.CDX.Description == "" {
		t.Errorf("%s: without group, texts, copyright or description: %+v", c.CDX.Name, c)
	}
	if len(c.CDX.Hashes) != 0 {
		t.Errorf("%s: hashes %+v, want none (the registry's rows name the files)", c.CDX.Name, c.CDX.Hashes)
	}
}

// A vendored library with a linked row is one component, whatever the
// number of its files: its record as vendoredRecords has it (version,
// package URL, one license, texts; no file hash). fiat-crypto is in the
// repository's registry only as a test oracle, so its component is
// reached here alone; the SBOM reader gives the same components.
func TestCComponentsVendoredLibraries(t *testing.T) {
	root := syntheticRegistry(t,
		"csrc/hacl/Hacl_Hash_SHA3.c\thacl\truntime\tsha3\t-\tlinked",
		"csrc/hacl/Hacl_Curve25519_51.c\thacl\truntime\tx25519\t-\tlinked",
		"csrc/mlkem-native/mlkem/src/kem.c\tmlkem-native\truntime\tmlkem768\t-\tlinked",
		"csrc/mlkem-native/mlkem/src/indcpa.c\tmlkem-native\truntime\tmlkem768\t-\tlinked",
		"csrc/fiat/curve25519_64.c\tfiat\truntime\tx25519\t-\tlinked",
		"csrc/other.c\tfiat\ttest-oracle\t-\t-\tnot linked",
	)
	comps, err := CComponents(root)
	if err != nil || len(comps) != len(vendoredRecords) {
		t.Fatalf("%d vendored libraries: %d components, %v", len(vendoredRecords), len(comps), err)
	}
	seen := map[string]bool{}
	for _, c := range comps {
		seen[c.CDX.Name] = true
		checkVendoredRecord(t, c)
	}
	for name := range vendoredRecords {
		if !seen[name] {
			t.Errorf("%s is not a component", name)
		}
	}
	checkSBOMMatchesIndex(t, root, comps)
}

// checkSBOMMatchesIndex: the SBOM and the license index list the same.
func checkSBOMMatchesIndex(t *testing.T, root string, comps []Component) {
	t.Helper()
	sbom, err := ProvenanceComponents(root)
	if err != nil || len(sbom) != len(comps) {
		t.Fatalf("SBOM components %d %v, license index %d", len(sbom), err, len(comps))
	}
	for i := range sbom {
		if !reflect.DeepEqual(sbom[i], comps[i].CDX) {
			t.Errorf("component %d differs between the SBOM and the license index: %+v vs %+v", i, sbom[i], comps[i].CDX)
		}
	}
}

// The real package's bundled libraries and the tree's C registry make a
// complete provenance (license bundle written, SBOM and notices
// consistent), the way the guest writes it; the Haskell libraries come
// from a cabal plan of the shape the dev VM writes (the real one is on the
// VM's cache disk; the guest's packaging run is the end-to-end check).
func TestRepositoryPackageProvenance(t *testing.T) {
	root := repositoryRoot(t)
	libs, err := ParseBundledLibraries(realLibraries)
	if err != nil {
		t.Fatal(err)
	}
	bundled, err := BundledComponents(libs)
	if err != nil {
		t.Fatal(err)
	}
	c, err := CComponents(root)
	if err != nil {
		t.Fatal(err)
	}
	hs := repositoryHaskellComponents(t)
	comps := append(append(bundled, hs...), c...)
	reg := mustRegistry(t, testRegistry)
	p, ref, err := WriteProvenance(root, t.TempDir(), testBinding(reg), comps, testSource.CommitTime, testToolchain())
	if err != nil {
		t.Fatal(err)
	}
	checkFullRecord(t, p, ref)
	// A second run writes byte for byte the same provenance.
	_, ref2, err := WriteProvenance(root, t.TempDir(), testBinding(reg), reversed(comps), testSource.CommitTime, testToolchain())
	if err != nil || ref2 != ref {
		t.Errorf("second run differs: %+v %v", ref2, err)
	}
	t.Logf("package of the repository: %d bundled, %d Haskell, %d C components; %d license texts", len(bundled), len(hs), len(c), ref.LicenseTexts)
}

func checkFullRecord(t *testing.T, p PackageProvenance, ref ProvenanceRef) {
	t.Helper()
	if ref.LicenseTexts < 15 || ref.SBOMSHA256 == "" || ref.NoticesSHA256 == "" {
		t.Fatalf("incomplete record %+v", ref)
	}
	if len(p.Texts) != ref.LicenseTexts {
		t.Errorf("%d texts read, %d recorded", len(p.Texts), ref.LicenseTexts)
	}
}

// repositoryHaskellComponents are those of a plan like the repository's.
func repositoryHaskellComponents(t *testing.T) []Component {
	t.Helper()
	hs, err := HaskellComponents([]byte(`{"install-plan":[
		{"id":"base-4.22.0.0-9f07","type":"pre-existing","pkg-name":"base","pkg-version":"4.22.0.0","depends":["ghc-prim-0.14.0-abc","rts-1.0.2","ghc-internal-9.1401-abc","ghc-bignum-1.3-abc"]},
		{"id":"ghc-prim-0.14.0-abc","type":"pre-existing","pkg-name":"ghc-prim","pkg-version":"0.14.0","depends":["rts-1.0.2"]},
		{"id":"rts-1.0.2","type":"pre-existing","pkg-name":"rts","pkg-version":"1.0.2"},
		{"id":"ghc-internal-9.1401-abc","type":"pre-existing","pkg-name":"ghc-internal","pkg-version":"9.1401.0.0","depends":["ghc-prim-0.14.0-abc","rts-1.0.2"]},
		{"id":"ghc-bignum-1.3-abc","type":"pre-existing","pkg-name":"ghc-bignum","pkg-version":"1.3.0.0","depends":["ghc-prim-0.14.0-abc"]},
		{"id":"network-3.2.8.0-1111","type":"pre-existing","pkg-name":"network","pkg-version":"3.2.8.0","depends":["base-4.22.0.0-9f07"]},
		{"id":"UmbraVox-0.7.0-inplace","type":"configured","pkg-name":"UmbraVox","pkg-version":"0.7.0","depends":["base-4.22.0.0-9f07","network-3.2.8.0-1111"]},
		{"id":"UmbraVox-0.7.0-inplace-umbravox","type":"configured","pkg-name":"UmbraVox","pkg-version":"0.7.0","component-name":"exe:umbravox","depends":["UmbraVox-0.7.0-inplace"]},
		{"id":"UmbraVox-0.7.0-inplace-umbravox-headless","type":"configured","pkg-name":"UmbraVox","pkg-version":"0.7.0","component-name":"exe:umbravox-headless","depends":["UmbraVox-0.7.0-inplace"]}]}`), "exe:umbravox", "exe:umbravox-headless")
	if err != nil {
		t.Fatal(err)
	}
	return hs
}

// WriteProvenance refuses an epoch that is not the source commit's time
// (the SBOM's timestamp is the build's SOURCE_DATE_EPOCH, which is that
// time) and a toolchain the record cannot carry.
func TestWriteProvenanceRefuses(t *testing.T) {
	reg := mustRegistry(t, testRegistry)
	root := repositoryRoot(t)
	if _, _, err := WriteProvenance(root, t.TempDir(), testBinding(reg), testComponents(), testSource.CommitTime+1, testToolchain()); err == nil {
		t.Error("another epoch accepted")
	}
	tc := testToolchain()
	delete(tc, "gcc")
	if _, _, err := WriteProvenance(root, t.TempDir(), testBinding(reg), testComponents(), testSource.CommitTime, tc); err == nil {
		t.Error("a toolchain without gcc accepted")
	}
	dirty := testBinding(reg)
	dirty.Source.Dirty = true
	if _, _, err := WriteProvenance(root, t.TempDir(), dirty, testComponents(), testSource.CommitTime, testToolchain()); err == nil {
		t.Error("a dirty source without a digest accepted")
	}
	if _, err := ReadPackageDir(t.TempDir()); err == nil {
		t.Error("an empty directory read as a package")
	}
}
