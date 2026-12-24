// SPDX-License-Identifier: Apache-2.0
package dist

import (
	"archive/tar"
	"bytes"
	"compress/gzip"
	"crypto/sha256"
	"debug/elf"
	"encoding/binary"
	"encoding/hex"
	"encoding/json"
	"os"
	"path/filepath"
	"runtime"
	"strings"
	"testing"
)

const testVersion = "v0.7.0"

// The build a test package belongs to: a source identity with the shape
// the binding checks (40-hex commit and tree, commit time) and the
// registry of testRegistry.
var (
	testCommit = strings.Repeat("0", 39) + "1"
	testTree   = strings.Repeat("a", 40)
	testSource = Source{Commit: testCommit, Tree: testTree, CommitTime: 1797655550}
)

func testToolchain() map[string]string {
	return map[string]string{"ghc": "9.14.1", "cabal": "3.16.0.0", "gcc": "15.2.0", "glibc": "glibc-2.42-61", "vm_system": "/nix/store/" + strings.Repeat("b", 32) + "-nixos-system"}
}

func testBinding(reg *Registry) Binding {
	return bindingOf(testVersion, reg.Required()[0], testSource, reg)
}

// testComponents is a package's third-party components: a bundled library
// (vendored text), a GHC boot library (vendored text) and krmllib (a text
// taken from the tree), from the real tables.
func testComponents() []Component {
	glibc, err := BundledComponents([]BundledLibrary{{SHA256: strings.Repeat("c", 64), Name: "libc.so.6",
		StorePath: "/nix/store/" + strings.Repeat("d", 32) + "-glibc-2.42-61/lib/libc.so.6"}})
	if err != nil {
		panic(err)
	}
	ghc, err := HaskellComponents([]byte(`{"install-plan":[
		{"id":"base-4.22.0.0-9f07","type":"pre-existing","pkg-name":"base","pkg-version":"4.22.0.0"},
		{"id":"UmbraVox-0.7.0-inplace","type":"configured","pkg-name":"UmbraVox","pkg-version":"0.7.0","depends":["base-4.22.0.0-9f07"]},
		{"id":"UmbraVox-0.7.0-inplace-umbravox","type":"configured","pkg-name":"UmbraVox","pkg-version":"0.7.0","component-name":"exe:umbravox","depends":["UmbraVox-0.7.0-inplace"]}]}`), "exe:umbravox")
	if err != nil {
		panic(err)
	}
	kr := Component{CDX: CDXComponent{Type: "library", Name: "karamel-krmllib-prims", Version: "0.0.0", Licenses: originLicenses["krmllib"].choices()},
		Group: "C component", License: originLicenses["krmllib"].expression(), Texts: originLicenses["krmllib"].Texts, Copyright: originLicenses["krmllib"].Copyright}
	return append(append(glibc, ghc...), kr)
}

// provenanceFixture writes the provenance of a test package the way the
// guest does (WriteProvenance) and returns its members as archive entries
// and the record the stage and the manifest carry.
func provenanceFixture(t *testing.T, reg *Registry, root string) ([]entry, ProvenanceRef) {
	t.Helper()
	return provenanceFixtureFor(t, testBinding(reg), root)
}

// provenanceFixtureFor is provenanceFixture for the package of one binding.
func provenanceFixtureFor(t *testing.T, bind Binding, root string) ([]entry, ProvenanceRef) {
	t.Helper()
	dir := t.TempDir()
	_, ref, err := WriteProvenance(repositoryRoot(t), dir, bind, testComponents(), testSource.CommitTime, testToolchain())
	if err != nil {
		t.Fatalf("provenance fixture: %v", err)
	}
	var es []entry
	add := func(rel string, body []byte) {
		mode := int64(0o644)
		es = append(es, entry{name: root + "/" + rel, typ: tar.TypeReg, mode: mode, body: body})
	}
	doc := filepath.Join(dir, "share", "doc", "umbravox")
	for _, n := range []string{"BUILD-INFO.json", "sbom.cdx.json", "THIRD-PARTY-NOTICES.txt"} {
		body, err := os.ReadFile(filepath.Join(doc, n))
		if err != nil {
			t.Fatal(err)
		}
		add("share/doc/umbravox/"+n, body)
	}
	names, err := filepath.Glob(filepath.Join(doc, "licenses", "*"))
	if err != nil || len(names) == 0 {
		t.Fatalf("provenance fixture: no license text written (%v)", err)
	}
	for _, n := range names {
		body, err := os.ReadFile(n)
		if err != nil {
			t.Fatal(err)
		}
		add(PackageLicensesDir+"/"+filepath.Base(n), body)
	}
	return es, ref
}

// repositoryRoot is the repository the tests run in (packaging/ and csrc/
// are read from it, like the registry in TestRepositoryRegistryValid).
func repositoryRoot(t *testing.T) string {
	t.Helper()
	root, err := filepath.Abs(filepath.Join("..", "..", ".."))
	if err != nil {
		t.Fatal(err)
	}
	return root
}

const testRegistry = `{
  "schema": 1, "revision": "t1", "authority": "test",
  "targets": [
    {"id": "linux-x86_64", "os": "linux", "arch": "x86_64", "abi": "glibc",
     "profile": "strict", "package": "tar.gz",
     "artifact": "umbravox-{version}-linux-x86_64-strict.tar.gz",
     "builder": "dev-vm-linux-x86_64", "roles": ["client-tui"],
     "smoke": "s", "support": "required", "status": "development"},
    {"id": "browser", "os": "browser", "arch": "wasm", "support": "research", "reason": "later"}
  ]}`

func mustRegistry(t *testing.T, s string) *Registry {
	t.Helper()
	r, err := ParseRegistry([]byte(s))
	if err != nil {
		t.Fatalf("registry: %v", err)
	}
	return r
}

// hardenedELF is a synthetic 64-bit little-endian executable for machine
// m with the hardening state the caller asks for (REV-D4): an ELF header,
// the program headers the hardening is read from and a PT_DYNAMIC array.
// pie: ET_DYN with an interpreter (otherwise ET_EXEC; a shared object is
// ET_DYN without one); relro: a PT_GNU_RELRO segment; bindNow: DT_FLAGS
// with DF_BIND_NOW (full RELRO needs both); execStack: execute on the
// GNU_STACK header. Everything else a loader wants is absent: the file
// exists only to be read by readHardening.
type elfState struct {
	pie, relro, bindNow, execStack bool
	machine                        elf.Machine
}

func hardenedELF(st elfState) []byte {
	const phentsize, phnum = 56, 4
	dynOff := 64 + phentsize*phnum
	dyn := make([]byte, 32) // Elf64_Dyn DT_FLAGS, Elf64_Dyn DT_NULL
	binary.LittleEndian.PutUint64(dyn[0:], uint64(elf.DT_FLAGS))
	if st.bindNow {
		binary.LittleEndian.PutUint64(dyn[8:], uint64(elf.DF_BIND_NOW))
	}
	typ := uint16(elf.ET_EXEC)
	if st.pie {
		typ = uint16(elf.ET_DYN)
	}
	b := make([]byte, dynOff+len(dyn))
	copy(b, "\x7fELF")
	b[4], b[5], b[6] = 2, 1, 1 // ELFCLASS64, little endian, version
	binary.LittleEndian.PutUint16(b[16:], typ)
	binary.LittleEndian.PutUint16(b[18:], uint16(st.machine))
	binary.LittleEndian.PutUint32(b[20:], 1)
	binary.LittleEndian.PutUint64(b[32:], 64)        // e_phoff
	binary.LittleEndian.PutUint16(b[52:], 64)        // e_ehsize
	binary.LittleEndian.PutUint16(b[54:], phentsize) // e_phentsize
	binary.LittleEndian.PutUint16(b[56:], phnum)     // e_phnum
	binary.LittleEndian.PutUint16(b[58:], 64)        // e_shentsize
	ph := func(i int, typ elf.ProgType, flags elf.ProgFlag, off, size uint64) {
		o := 64 + i*phentsize
		binary.LittleEndian.PutUint32(b[o:], uint32(typ))
		binary.LittleEndian.PutUint32(b[o+4:], uint32(flags))
		binary.LittleEndian.PutUint64(b[o+8:], off)
		binary.LittleEndian.PutUint64(b[o+16:], off)  // p_vaddr
		binary.LittleEndian.PutUint64(b[o+24:], off)  // p_paddr
		binary.LittleEndian.PutUint64(b[o+32:], size) // p_filesz
		binary.LittleEndian.PutUint64(b[o+40:], size) // p_memsz
		binary.LittleEndian.PutUint64(b[o+48:], 8)    // p_align
	}
	stack := elf.PF_R | elf.PF_W
	if st.execStack {
		stack |= elf.PF_X
	}
	ph(0, elf.PT_DYNAMIC, elf.PF_R|elf.PF_W, uint64(dynOff), uint64(len(dyn)))
	ph(1, elf.PT_INTERP, elf.PF_R, 0, 0)
	ph(2, elf.PT_GNU_STACK, stack, 0, 0)
	ph(3, elf.PT_GNU_RELRO, elf.PF_R, 0, 0x100)
	if !st.relro {
		binary.LittleEndian.PutUint32(b[64+3*phentsize:], uint32(elf.PT_NULL))
	}
	copy(b[dynOff:], dyn)
	return b
}

// sharedObject is the PIE form without the interpreter: what readHardening
// must refuse as "not an executable".
func sharedObject() []byte {
	b := hardenedELF(elfState{pie: true, relro: true, bindNow: true, machine: elf.EM_X86_64})
	binary.LittleEndian.PutUint32(b[64+56:], uint32(elf.PT_NULL))
	return b
}

// elfHeader is a bare 64-bit little-endian ELF header for machine m (no
// program headers: the hardening checks refuse it).
func elfHeader(m elf.Machine) []byte {
	b := make([]byte, 64)
	copy(b, "\x7fELF")
	b[4], b[5], b[6] = 2, 1, 1 // ELFCLASS64, little endian, version
	binary.LittleEndian.PutUint16(b[16:], uint16(elf.ET_EXEC))
	binary.LittleEndian.PutUint16(b[18:], uint16(m))
	binary.LittleEndian.PutUint32(b[20:], 1)
	binary.LittleEndian.PutUint16(b[52:], 64) // e_ehsize
	return b
}

// goodELF is the shipped executables' state: full RELRO, non-executable
// stack, not PIE (the documented exception).
func goodELF() []byte {
	return hardenedELF(elfState{relro: true, bindNow: true, machine: elf.EM_X86_64})
}

type entry struct {
	name string
	typ  byte
	mode int64
	body []byte
}

func goodEntries(t *testing.T, root string) []entry {
	t.Helper()
	return goodEntriesFor(t, testBinding(mustRegistry(t, testRegistry)), root)
}

// goodEntriesFor is goodEntries for the package of one binding.
func goodEntriesFor(t *testing.T, bind Binding, root string) []entry {
	t.Helper()
	es := []entry{{name: root + "/", typ: tar.TypeDir, mode: 0o755}}
	for _, m := range requiredMembers {
		e := entry{name: root + "/" + m, typ: tar.TypeReg, mode: 0o644, body: []byte("x")}
		for _, x := range elfMembers {
			if m == x {
				e.mode, e.body = 0o755, goodELF()
			}
		}
		if strings.HasPrefix(m, "bin/") {
			e.mode, e.body = 0o755, []byte("#!/bin/sh\nexec true\n")
		}
		switch m {
		case BuildInfoFile, SBOMFile, NoticesFile:
			continue // written by the provenance fixture below
		}
		es = append(es, e)
	}
	prov, _ := provenanceFixtureFor(t, bind, root)
	return append(es, prov...)
}

func writeArchive(t *testing.T, file string, es []entry) {
	t.Helper()
	var buf bytes.Buffer
	gz := gzip.NewWriter(&buf)
	tw := tar.NewWriter(gz)
	for _, e := range es {
		h := &tar.Header{Name: e.name, Typeflag: e.typ, Mode: e.mode, Size: int64(len(e.body))}
		if e.typ == tar.TypeSymlink {
			h.Linkname, h.Size = "/etc/passwd", 0
		}
		if e.typ == tar.TypeDir {
			h.Size = 0
		}
		if err := tw.WriteHeader(h); err != nil {
			t.Fatal(err)
		}
		if h.Size > 0 {
			tw.Write(e.body)
		}
	}
	tw.Close()
	gz.Close()
	if err := os.MkdirAll(filepath.Dir(file), 0o755); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(file, buf.Bytes(), 0o644); err != nil {
		t.Fatal(err)
	}
}

func TestRegistryValid(t *testing.T) {
	r := mustRegistry(t, testRegistry)
	if len(r.Required()) != 1 || r.Required()[0].ID != "linux-x86_64" {
		t.Fatalf("required = %v", r.Required())
	}
	if got := r.Research(); len(got) != 1 || got[0] != "browser" {
		t.Fatalf("research = %v", got)
	}
}

func TestRepositoryRegistryValid(t *testing.T) {
	if _, err := LoadRegistry(filepath.Join("..", "..", "..", RegistryPath)); err != nil {
		t.Fatal(err)
	}
}

// UAT-33: a target the owner qualifies as required but for which no
// qualified builder exists makes the registry (and so every build) fail.
func TestRegistryRejects(t *testing.T) {
	cases := map[string]string{
		"unqualified builder": strings.Replace(testRegistry, `"browser", "os": "browser", "arch": "wasm", "support": "research", "reason": "later"`,
			`"browser", "os": "browser", "arch": "wasm", "abi": "a", "profile": "strict", "package": "tar.gz", "artifact": "b-{version}.tar.gz", "builder": "wasm-vm", "smoke": "s", "status": "development", "support": "required"`, 1),
		"duplicate id":          strings.Replace(testRegistry, `"id": "browser"`, `"id": "linux-x86_64"`, 1),
		"research no reason":    strings.Replace(testRegistry, `, "reason": "later"`, ``, 1),
		"unknown field":         strings.Replace(testRegistry, `"schema": 1`, `"schema": 1, "skip": true`, 1),
		"unknown support":       strings.Replace(testRegistry, `"support": "research"`, `"support": "optional"`, 1),
		"development profile":   strings.Replace(testRegistry, `"profile": "strict"`, `"profile": "development"`, 1),
		"source-only package":   strings.Replace(testRegistry, `"package": "tar.gz"`, `"package": "source"`, 1),
		"no required target":    strings.Replace(testRegistry, `"support": "required"`, `"support": "research", "reason": "x"`, 1),
		"missing artifact name": strings.Replace(testRegistry, `"artifact": "umbravox-{version}-linux-x86_64-strict.tar.gz",`, ``, 1),
		"path in artifact":      strings.Replace(testRegistry, `umbravox-{version}-linux`, `../umbravox-{version}-linux`, 1),
	}
	for name, s := range cases {
		if _, err := ParseRegistry([]byte(s)); err == nil {
			t.Errorf("%s: accepted", name)
		}
	}
}

func TestCheckArchive(t *testing.T) {
	root := "umbravox-v0.7.0-linux-x86_64-strict"
	dir := t.TempDir()
	good := filepath.Join(dir, "good.tar.gz")
	writeArchive(t, good, goodEntries(t, root))
	if err := CheckArchive(good, root); err != nil {
		t.Fatalf("good archive: %v", err)
	}
	bad := map[string][]entry{
		"traversal":      append(goodEntries(t, root), entry{name: root + "/../evil", typ: tar.TypeReg, mode: 0o644, body: []byte("x")}),
		"absolute":       append(goodEntries(t, root), entry{name: "/etc/evil", typ: tar.TypeReg, mode: 0o644, body: []byte("x")}),
		"outside root":   append(goodEntries(t, root), entry{name: "other/file", typ: tar.TypeReg, mode: 0o644, body: []byte("x")}),
		"symlink":        append(goodEntries(t, root), entry{name: root + "/lib/link", typ: tar.TypeSymlink, mode: 0o777}),
		"missing member": withoutMember(goodEntries(t, root), root+"/share/doc/umbravox/INSTALL.txt"),
		"duplicate":      append(goodEntries(t, root), entry{name: root + "/bin/umbravox", typ: tar.TypeReg, mode: 0o755, body: []byte("y")}),
		"wrong arch": withELF(goodEntries(t, root), root,
			hardenedELF(elfState{relro: true, bindNow: true, machine: elf.EM_AARCH64}), 0o755),
		"not elf":            withELF(goodEntries(t, root), root, []byte("#!/bin/sh\n"), 0o755),
		"not executable":     withELF(goodEntries(t, root), root, goodELF(), 0o644),
		"no program headers": withELF(goodEntries(t, root), root, elfHeader(elf.EM_X86_64), 0o755),
		// REV-D4: full RELRO and a non-executable stack are required of every
		// executable; the fault controls cover each missing part.
		"no relro segment": withELF(goodEntries(t, root), root,
			hardenedELF(elfState{bindNow: true, machine: elf.EM_X86_64}), 0o755),
		"partial relro (no bind now)": withELF(goodEntries(t, root), root,
			hardenedELF(elfState{relro: true, machine: elf.EM_X86_64}), 0o755),
		"executable stack": withELF(goodEntries(t, root), root,
			hardenedELF(elfState{relro: true, bindNow: true, execStack: true, machine: elf.EM_X86_64}), 0o755),
		"shared object (DYN, no interpreter)": withELF(goodEntries(t, root), root, sharedObject(), 0o755),
		"headless without relro": withMember(goodEntries(t, root), root+"/libexec/umbravox-headless",
			hardenedELF(elfState{machine: elf.EM_X86_64}), 0o755),
		"wrong root (mix)": goodEntries(t, "umbravox-v0.6.0-linux-x86_64-strict"),
		"launcher not executable": withMember(goodEntries(t, root), root+"/bin/umbravox-headless",
			[]byte("#!/bin/sh\nexec true\n"), 0o644),
		"launcher not sh": withMember(goodEntries(t, root), root+"/bin/umbravox",
			[]byte("#!/bin/bash\nexec true\n"), 0o755),
		"launcher empty": withMember(goodEntries(t, root), root+"/bin/umbravox", nil, 0o755),
		"extra bin file not a script": append(goodEntries(t, root),
			entry{name: root + "/bin/tool", typ: tar.TypeReg, mode: 0o755, body: []byte("x")}),
		// Review R08/R12: the provenance members must be present, consistent
		// in themselves (digests against the bytes beside them) and a valid
		// document; the binding to the build is judged by InspectPackage
		// (TestInspectPackage).
		"no BUILD-INFO.json":         withoutMember(goodEntries(t, root), root+"/"+BuildInfoFile),
		"no SBOM":                    withoutMember(goodEntries(t, root), root+"/"+SBOMFile),
		"no notices":                 withoutMember(goodEntries(t, root), root+"/"+NoticesFile),
		"no license texts":           withoutPrefix(goodEntries(t, root), root+"/"+PackageLicensesDir+"/"),
		"no SBOM content":            withMember(goodEntries(t, root), root+"/"+SBOMFile, nil, 0o644),
		"status production":          withBuildInfo(t, goodEntries(t, root), root, func(b *BuildInfo) { b.Status = "PRODUCTION" }),
		"dirty build without digest": withBuildInfo(t, goodEntries(t, root), root, func(b *BuildInfo) { b.Source.Dirty = true }),
		"clean build with a digest": withBuildInfo(t, goodEntries(t, root), root, func(b *BuildInfo) {
			b.Source.DirtyDigest = strings.Repeat("d", 64)
		}),
		"short commit":            withBuildInfo(t, goodEntries(t, root), root, func(b *BuildInfo) { b.Source.Commit = "abc" }),
		"no toolchain":            withBuildInfo(t, goodEntries(t, root), root, func(b *BuildInfo) { b.Toolchain = nil }),
		"SBOM path elsewhere":     withBuildInfo(t, goodEntries(t, root), root, func(b *BuildInfo) { b.SBOM.Path = "sbom.json" }),
		"no texts listed":         withBuildInfo(t, goodEntries(t, root), root, func(b *BuildInfo) { b.Licenses.Texts = nil }),
		"SBOM digest is not ours": withBuildInfo(t, goodEntries(t, root), root, func(b *BuildInfo) { b.SBOM.SHA256 = strings.Repeat("e", 64) }),
		"notices digest is not ours": withBuildInfo(t, goodEntries(t, root), root, func(b *BuildInfo) {
			b.Notices.SHA256 = strings.Repeat("e", 64)
		}),
		"a listed text's digest is wrong": withBuildInfo(t, goodEntries(t, root), root, func(b *BuildInfo) {
			b.Licenses.Texts[0].SHA256 = strings.Repeat("e", 64)
		}),
		"a listed text is missing": withoutMember(goodEntries(t, root),
			root+"/"+PackageLicensesDir+"/LGPL-2.1.txt"),
		"a text is not listed": withBuildInfo(t, goodEntries(t, root), root, func(b *BuildInfo) {
			b.Licenses.Texts = b.Licenses.Texts[1:]
		}),
		"the SBOM is not JSON": withMember(withBuildInfo(t, goodEntries(t, root), root, func(b *BuildInfo) {
			b.SBOM.SHA256 = sha256Hex([]byte("not json"))
		}), root+"/"+SBOMFile, []byte("not json"), 0o644),
		"the SBOM names another version": withMember(withBuildInfo(t, goodEntries(t, root), root, func(b *BuildInfo) {
			b.SBOM.SHA256 = sha256Hex(mustSBOM(t, "v0.6.0"))
		}), root+"/"+SBOMFile, mustSBOM(t, "v0.6.0"), 0o644),
		"the SBOM has another timestamp": withMember(withBuildInfo(t, goodEntries(t, root), root, func(b *BuildInfo) {
			b.SBOM.SHA256 = sha256Hex(mustSBOMAt(t, testSource.CommitTime+1))
		}), root+"/"+SBOMFile, mustSBOMAt(t, testSource.CommitTime+1), 0o644),
		"the notices do not name a text": withMember(withBuildInfo(t, goodEntries(t, root), root, func(b *BuildInfo) {
			b.Notices.SHA256 = sha256Hex([]byte("UmbraVOX v0.7.0 (linux-x86_64, strict profile)\nLicense: LGPL-2.1-or-later\n"))
		}), root+"/"+NoticesFile, []byte("UmbraVOX v0.7.0 (linux-x86_64, strict profile)\nLicense: LGPL-2.1-or-later\n"), 0o644),
	}
	for name, es := range bad {
		f := filepath.Join(dir, strings.ReplaceAll(name, " ", "-")+".tar.gz")
		writeArchive(t, f, es)
		if err := CheckArchive(f, root); err == nil {
			t.Errorf("%s: accepted", name)
		}
	}
	if err := os.WriteFile(filepath.Join(dir, "corrupt.tar.gz"), []byte("not gzip"), 0o644); err != nil {
		t.Fatal(err)
	}
	if err := CheckArchive(filepath.Join(dir, "corrupt.tar.gz"), root); err == nil {
		t.Error("corrupt archive accepted")
	}
}

// TestInspectArchive: the hardening read from the archive (REV-D4). A PIE
// executable with full RELRO passes and is recorded as pie=true; the
// shipped state (not PIE, full RELRO) passes as pie=false. Both executables
// are judged.
func TestInspectArchive(t *testing.T) {
	root := "umbravox-v0.7.0-linux-x86_64-strict"
	dir := t.TempDir()
	file := filepath.Join(dir, "good.tar.gz")
	writeArchive(t, file, goodEntries(t, root))
	h, err := InspectArchive(file, root)
	if err != nil {
		t.Fatalf("good archive: %v", err)
	}
	want := map[string]ELFHardening{
		"libexec/umbravox":          {PIE: false, RELRO: RelroFull, NX: true},
		"libexec/umbravox-headless": {PIE: false, RELRO: RelroFull, NX: true},
	}
	if len(h) != len(want) {
		t.Fatalf("measured %v, want %v", h, want)
	}
	for m, w := range want {
		if h[m] != w {
			t.Errorf("%s: measured %+v, want %+v", m, h[m], w)
		}
	}
	if err := ValidateHardening(want, h); err != nil {
		t.Errorf("record equal to the measurement refused: %v", err)
	}
	checkPIEArchive(t, file, root)
	checkHardeningRecords(t, want)
}

// checkPIEArchive: a PIE build is accepted and recorded.
func checkPIEArchive(t *testing.T, file, root string) {
	t.Helper()
	// A PIE build (if the toolchain ever links one) is accepted and recorded.
	pie := withMember(goodEntries(t, root), root+"/libexec/umbravox",
		hardenedELF(elfState{pie: true, relro: true, bindNow: true, machine: elf.EM_X86_64}), 0o755)
	writeArchive(t, file, pie)
	h, err := InspectArchive(file, root)
	if err != nil {
		t.Fatalf("PIE archive: %v", err)
	}
	if !h["libexec/umbravox"].PIE || h["libexec/umbravox-headless"].PIE {
		t.Errorf("PIE not read as measured: %+v", h)
	}
}

func checkHardeningRecords(t *testing.T, want map[string]ELFHardening) {
	t.Helper()
	// The record must say exactly what the bytes say.
	for name, rec := range map[string]map[string]ELFHardening{
		"nil":            nil,
		"empty":          {},
		"claims PIE":     {"libexec/umbravox": {PIE: true, RELRO: RelroFull, NX: true}, "libexec/umbravox-headless": {RELRO: RelroFull, NX: true}},
		"claims partial": {"libexec/umbravox": {RELRO: RelroPartial, NX: true}, "libexec/umbravox-headless": {RELRO: RelroFull, NX: true}},
		"claims no nx":   {"libexec/umbravox": {RELRO: RelroFull}, "libexec/umbravox-headless": {RELRO: RelroFull, NX: true}},
		"one executable": {"libexec/umbravox": {RELRO: RelroFull, NX: true}},
		"foreign member": {"libexec/umbravox": {RELRO: RelroFull, NX: true}, "libexec/umbravox-headless": {RELRO: RelroFull, NX: true}, "libexec/other": {RELRO: RelroFull, NX: true}},
	} {
		if err := ValidateHardening(rec, want); err == nil {
			t.Errorf("%s: accepted", name)
		}
	}
	if err := ValidateHardening(want, nil); err == nil {
		t.Error("no measurement accepted")
	}
}

// TestHardeningRealELF runs the reader on a real ELF: this test binary.
// It checks only that the program headers parse and the RELRO verdict is
// one of the three states (the toolchain that built Go decides which).
func TestHardeningRealELF(t *testing.T) {
	if runtime.GOOS != "linux" {
		t.Skip("ELF executables are Linux")
	}
	self, err := os.Executable()
	if err != nil {
		t.Skip(err)
	}
	data, err := os.ReadFile(self)
	if err != nil {
		t.Skip(err)
	}
	ef, err := elf.NewFile(bytes.NewReader(data))
	if err != nil {
		t.Skip("test binary is not ELF: ", err)
	}
	defer ef.Close()
	hd, err := readHardening(ef, data)
	if err != nil {
		t.Fatalf("this test binary: %v", err)
	}
	switch hd.RELRO {
	case RelroFull, RelroPartial, RelroNone:
	default:
		t.Fatalf("RELRO %q is not a state", hd.RELRO)
	}
	if !hd.NX {
		t.Logf("test binary has an executable stack (%+v)", hd)
	}
}

func withELF(es []entry, root string, body []byte, mode int64) []entry {
	for i := range es {
		if es[i].name == root+"/libexec/umbravox" {
			es[i].body, es[i].mode = body, mode
		}
	}
	return es
}

// withMember replaces the body and mode of the entry named name.
func withMember(es []entry, name string, body []byte, mode int64) []entry {
	for i := range es {
		if es[i].name == name {
			es[i].body, es[i].mode = body, mode
		}
	}
	return es
}

func stageGood(t *testing.T, stage, token string, mutate func(*StageFile)) {
	t.Helper()
	reg := mustRegistry(t, testRegistry)
	tg := reg.Required()[0]
	writeArchive(t, filepath.Join(stage, tg.ID, tg.ArtifactName(testVersion)), goodEntries(t, tg.RootDir(testVersion)))
	writeStage(t, stage, token, mutate)
}

// writeStage writes the stage record of the good stage, mutated by mutate.
func writeStage(t *testing.T, stage, token string, mutate func(*StageFile)) {
	t.Helper()
	reg := mustRegistry(t, testRegistry)
	tg := reg.Required()[0]
	dir := filepath.Join(stage, tg.ID)
	_, ref := provenanceFixture(t, reg, tg.RootDir(testVersion))
	sf := StageFile{
		RunToken: token, Target: tg.ID, Artifact: tg.ArtifactName(testVersion),
		Version: testVersion, Profile: "strict",
		VersionLine: "umbravox v0.7.0 profile=strict build=standard",
		Smoke:       "PASS", SmokeChecks: []string{"version"},
		Toolchain: map[string]string{"ghc": "9"},
		Hardening: map[string]ELFHardening{
			"libexec/umbravox":          {RELRO: RelroFull, NX: true},
			"libexec/umbravox-headless": {RELRO: RelroFull, NX: true},
		},
		Provenance: &ref,
	}
	if mutate != nil {
		mutate(&sf)
	}
	data, _ := json.Marshal(sf)
	if err := os.WriteFile(filepath.Join(dir, "stage.json"), data, 0o644); err != nil {
		t.Fatal(err)
	}
}

func TestValidateStage(t *testing.T) {
	reg := mustRegistry(t, testRegistry)
	stage := t.TempDir()
	stageGood(t, stage, "tok", nil)
	arts, err := ValidateStage(stage, reg, "tok", testVersion, testSource)
	if err != nil || len(arts) != 1 {
		t.Fatalf("good stage: %v %v", arts, err)
	}
	if arts[0].Provenance.LicenseTexts == 0 || arts[0].Provenance.SBOMSHA256 == "" {
		t.Fatalf("the artifact carries no provenance: %+v", arts[0].Provenance)
	}
	bad := map[string]func(string){
		"stale token":     func(s string) { stageGood(t, s, "old", nil) },
		"smoke failed":    func(s string) { stageGood(t, s, "tok", func(f *StageFile) { f.Smoke = "FAIL" }) },
		"no smoke checks": func(s string) { stageGood(t, s, "tok", func(f *StageFile) { f.SmokeChecks = nil }) },
		// REV-D4: the stage record must carry the hardening the archive shows.
		"no hardening record": func(s string) { stageGood(t, s, "tok", func(f *StageFile) { f.Hardening = nil }) },
		"hardening record claims PIE": func(s string) {
			stageGood(t, s, "tok", func(f *StageFile) {
				f.Hardening["libexec/umbravox"] = ELFHardening{PIE: true, RELRO: RelroFull, NX: true}
			})
		},
		"hardening record claims partial RELRO": func(s string) {
			stageGood(t, s, "tok", func(f *StageFile) {
				f.Hardening["libexec/umbravox-headless"] = ELFHardening{RELRO: RelroPartial, NX: true}
			})
		},
		"hardening record lacks the headless executable": func(s string) {
			stageGood(t, s, "tok", func(f *StageFile) { delete(f.Hardening, "libexec/umbravox-headless") })
		},
		// Review R08/R12: the stage record must carry the provenance the
		// package holds, and the package must name this build's source.
		"no provenance record": func(s string) { stageGood(t, s, "tok", func(f *StageFile) { f.Provenance = nil }) },
		"other SBOM in the record": func(s string) {
			stageGood(t, s, "tok", func(f *StageFile) { f.Provenance.SBOMSHA256 = strings.Repeat("e", 64) })
		},
		"one text fewer in the record": func(s string) {
			stageGood(t, s, "tok", func(f *StageFile) { f.Provenance.LicenseTexts-- })
		},
		"package names another source": func(s string) {
			reg := mustRegistry(t, testRegistry)
			tg := reg.Required()[0]
			root := tg.RootDir(testVersion)
			writeArchive(t, filepath.Join(s, tg.ID, tg.ArtifactName(testVersion)), withBuildInfo(t, goodEntries(t, root), root, func(b *BuildInfo) { b.Source.Commit = strings.Repeat("f", 40) }))
			writeStage(t, s, "tok", nil)
		},
		"package names another registry": func(s string) {
			reg := mustRegistry(t, testRegistry)
			tg := reg.Required()[0]
			root := tg.RootDir(testVersion)
			writeArchive(t, filepath.Join(s, tg.ID, tg.ArtifactName(testVersion)), withBuildInfo(t, goodEntries(t, root), root, func(b *BuildInfo) { b.Registry.SHA256 = strings.Repeat("e", 64) }))
			writeStage(t, s, "tok", nil)
		},
		"archive without RELRO under a full record": func(s string) {
			reg := mustRegistry(t, testRegistry)
			tg := reg.Required()[0]
			writeArchive(t, filepath.Join(s, tg.ID, tg.ArtifactName(testVersion)), withMember(goodEntries(t, tg.RootDir(testVersion)),
				tg.RootDir(testVersion)+"/libexec/umbravox", hardenedELF(elfState{machine: elf.EM_X86_64}), 0o755))
			writeStage(t, s, "tok", nil)
		},
		"development build": func(s string) {
			stageGood(t, s, "tok", func(f *StageFile) { f.VersionLine = "umbravox v0.7.0 profile=development" })
		},
		"wrong version":  func(s string) { stageGood(t, s, "tok", func(f *StageFile) { f.Version = "v0.6.0" }) },
		"missing target": func(s string) {},
		"extra target": func(s string) {
			stageGood(t, s, "tok", nil)
			os.MkdirAll(filepath.Join(s, "macos"), 0o755)
		},
		"extra file": func(s string) {
			stageGood(t, s, "tok", nil)
			os.WriteFile(filepath.Join(s, "linux-x86_64", "old.tar.gz"), []byte("x"), 0o644)
		},
		"partial archive": func(s string) {
			stageGood(t, s, "tok", nil)
			p := filepath.Join(s, "linux-x86_64", "umbravox-v0.7.0-linux-x86_64-strict.tar.gz")
			data, _ := os.ReadFile(p)
			os.WriteFile(p, data[:len(data)/2], 0o644)
		},
		"symlinked archive": func(s string) {
			stageGood(t, s, "tok", nil)
			p := filepath.Join(s, "linux-x86_64", "umbravox-v0.7.0-linux-x86_64-strict.tar.gz")
			os.Rename(p, p+".real")
			os.Symlink(p+".real", p)
		},
	}
	for name, setup := range bad {
		s := t.TempDir()
		setup(s)
		if _, err := ValidateStage(s, reg, "tok", testVersion, testSource); err == nil {
			t.Errorf("%s: accepted", name)
		}
	}
}

func TestFinalizeAndVerify(t *testing.T) {
	reg := mustRegistry(t, testRegistry)
	root := t.TempDir()
	stage := filepath.Join(root, "stage")
	stageGood(t, stage, "tok", nil)
	arts, err := ValidateStage(stage, reg, "tok", testVersion, testSource)
	if err != nil {
		t.Fatal(err)
	}
	src := testSource
	m := NewManifest("tok", testVersion, src, reg)
	if err := Finalize(root, m, arts); err != nil {
		t.Fatalf("finalize: %v", err)
	}
	if _, err := Verify(root, reg, src); err != nil {
		t.Fatalf("verify: %v", err)
	}
	checkStaleRefused(t, root, reg)
	checkManifestProvenance(t, root, reg, arts)
	if _, err := Verify(root, mustRegistry(t, strings.Replace(testRegistry, `"t1"`, `"t2"`, 1)), src); err == nil {
		t.Error("changed registry accepted")
	}
	// A second finalisation never overwrites an existing dist/.
	if err := Finalize(root, NewManifest("tok2", testVersion, src, reg), arts); err == nil {
		t.Error("finalize over existing dist/ accepted")
	}
	checkDistTampering(t, root, reg)
}

// checkStaleRefused: another commit or a changed tree.
func checkStaleRefused(t *testing.T, root string, reg *Registry) {
	t.Helper()
	// Stale source, dirty tree, changed registry.
	if _, err := Verify(root, reg, Source{Commit: strings.Repeat("f", 40), Tree: testTree, CommitTime: testSource.CommitTime}); err == nil {
		t.Error("other commit accepted")
	}
	if _, err := Verify(root, reg, Source{Commit: testCommit, Tree: testTree, CommitTime: testSource.CommitTime, Dirty: true, DirtyDigest: strings.Repeat("d", 64)}); err == nil {
		t.Error("changed working tree accepted")
	}
}

func checkManifestProvenance(t *testing.T, root string, reg *Registry, arts []Artifact) {
	t.Helper()
	src := testSource
	// Review R08/R12: the manifest's provenance record must be what the
	// package holds.
	manifestPath := filepath.Join(root, "dist", "BUILD-MANIFEST.json")
	data, _ := os.ReadFile(manifestPath)
	var m2 Manifest
	json.Unmarshal(data, &m2)
	m2.Targets[0].Provenance.NoticesSHA256 = strings.Repeat("e", 64)
	data, _ = json.MarshalIndent(m2, "", "  ")
	os.WriteFile(manifestPath, append(data, '\n'), 0o644)
	if _, err := Verify(root, reg, src); err == nil {
		t.Error("a manifest with another provenance record accepted")
	}
	m2.Targets[0].Provenance = arts[0].Provenance
	data, _ = json.MarshalIndent(m2, "", "  ")
	os.WriteFile(manifestPath, append(data, '\n'), 0o644)
	if _, err := Verify(root, reg, src); err != nil {
		t.Errorf("the manifest with the package's record refused: %v", err)
	}
}

func checkDistTampering(t *testing.T, root string, reg *Registry) {
	t.Helper()
	src := testSource
	pkg := filepath.Join(root, "dist", "linux-x86_64", "umbravox-v0.7.0-linux-x86_64-strict.tar.gz")
	os.WriteFile(filepath.Join(root, "dist", "linux-x86_64", "extra.bin"), []byte("x"), 0o644)
	if _, err := Verify(root, reg, src); err == nil {
		t.Error("extra file accepted")
	}
	os.Remove(filepath.Join(root, "dist", "linux-x86_64", "extra.bin"))
	f, _ := os.OpenFile(pkg, os.O_APPEND|os.O_WRONLY, 0)
	f.Write([]byte{0})
	f.Close()
	if _, err := Verify(root, reg, src); err == nil {
		t.Error("tampered package accepted")
	}
}

func TestQuarantine(t *testing.T) {
	root := t.TempDir()
	os.MkdirAll(filepath.Join(root, "dist", "x"), 0o755)
	os.MkdirAll(filepath.Join(root, "dist.partial-abc"), 0o755)
	if err := Quarantine(root); err != nil {
		t.Fatal(err)
	}
	if _, err := os.Stat(filepath.Join(root, "dist")); !os.IsNotExist(err) {
		t.Error("dist/ still present after quarantine")
	}
	if _, err := os.Stat(filepath.Join(root, "dist.partial-abc")); !os.IsNotExist(err) {
		t.Error("partial directory left behind")
	}
	if _, err := os.Stat(filepath.Join(root, "build", "dist-previous", "PREVIOUS-NOT-CURRENT.txt")); err != nil {
		t.Error("previous generation not marked")
	}
	if _, err := Verify(root, mustRegistry(t, testRegistry), Source{}); err == nil {
		t.Error("verify passed without a current dist/")
	}
}

// withBuildInfo replaces BUILD-INFO.json with the result of mutate on the
// good record (the digests are not recomputed: a changed field that the
// check reads is the fault under test).
func withBuildInfo(t *testing.T, es []entry, root string, mutate func(*BuildInfo)) []entry {
	t.Helper()
	for i := range es {
		if es[i].name != root+"/"+BuildInfoFile {
			continue
		}
		bi, err := parseBuildInfo(es[i].body)
		if err != nil {
			t.Fatal(err)
		}
		mutate(&bi)
		data, err := json.MarshalIndent(bi, "", "  ")
		if err != nil {
			t.Fatal(err)
		}
		es[i].body = append(data, '\n')
		return es
	}
	t.Fatalf("no %s in the entries", BuildInfoFile)
	return nil
}

// withoutMember drops the entry named name.
func withoutMember(es []entry, name string) []entry {
	out := es[:0]
	for _, e := range es {
		if e.name != name {
			out = append(out, e)
		}
	}
	return out
}

// withoutPrefix drops every entry whose name has the prefix p.
func withoutPrefix(es []entry, p string) []entry {
	out := es[:0]
	for _, e := range es {
		if !strings.HasPrefix(e.name, p) {
			out = append(out, e)
		}
	}
	return out
}

func sha256Hex(b []byte) string {
	s := sha256.Sum256(b)
	return hex.EncodeToString(s[:])
}

func mustSBOM(t *testing.T, version string) []byte {
	t.Helper()
	b, err := PackageSBOM(version, testSource.CommitTime, testComponents())
	if err != nil {
		t.Fatal(err)
	}
	return b
}

func mustSBOMAt(t *testing.T, epoch int64) []byte {
	t.Helper()
	b, err := PackageSBOM(testVersion, epoch, testComponents())
	if err != nil {
		t.Fatal(err)
	}
	return b
}

// TestInspectPackage: the package bound to its build (review R08). The
// good package is accepted and its provenance recorded as the fixture's;
// a package whose BUILD-INFO.json names another version, target, profile,
// source, dirty state, commit time or registry is refused.
func TestInspectPackage(t *testing.T) {
	reg := mustRegistry(t, testRegistry)
	root := reg.Required()[0].RootDir(testVersion)
	dir := t.TempDir()
	file := filepath.Join(dir, "good.tar.gz")
	_, ref := provenanceFixture(t, reg, root)
	writeArchive(t, file, goodEntries(t, root))
	info, err := InspectPackage(file, root, testBinding(reg))
	if err != nil {
		t.Fatalf("good package: %v", err)
	}
	if info.Provenance != ref || len(info.Hardening) != 2 {
		t.Fatalf("measured %+v, want %+v", info, ref)
	}
	bad := map[string]Binding{
		"version":       {Version: "v0.6.0", Target: "linux-x86_64", Profile: "strict", Source: testSource, Registry: testBinding(reg).Registry},
		"target":        {Version: testVersion, Target: "linux-aarch64", Profile: "strict", Source: testSource, Registry: testBinding(reg).Registry},
		"profile":       {Version: testVersion, Target: "linux-x86_64", Profile: "development", Source: testSource, Registry: testBinding(reg).Registry},
		"commit":        {Version: testVersion, Target: "linux-x86_64", Profile: "strict", Source: Source{Commit: strings.Repeat("f", 40), Tree: testTree, CommitTime: testSource.CommitTime}, Registry: testBinding(reg).Registry},
		"tree":          {Version: testVersion, Target: "linux-x86_64", Profile: "strict", Source: Source{Commit: testCommit, Tree: strings.Repeat("f", 40), CommitTime: testSource.CommitTime}, Registry: testBinding(reg).Registry},
		"dirty":         {Version: testVersion, Target: "linux-x86_64", Profile: "strict", Source: Source{Commit: testCommit, Tree: testTree, CommitTime: testSource.CommitTime, Dirty: true, DirtyDigest: strings.Repeat("d", 64)}, Registry: testBinding(reg).Registry},
		"commit time":   {Version: testVersion, Target: "linux-x86_64", Profile: "strict", Source: Source{Commit: testCommit, Tree: testTree, CommitTime: testSource.CommitTime + 1}, Registry: testBinding(reg).Registry},
		"registry":      {Version: testVersion, Target: "linux-x86_64", Profile: "strict", Source: testSource, Registry: RegistryRef{Revision: "t1", SHA256: strings.Repeat("e", 64)}},
		"registry rev":  {Version: testVersion, Target: "linux-x86_64", Profile: "strict", Source: testSource, Registry: RegistryRef{Revision: "t2", SHA256: testBinding(reg).Registry.SHA256}},
		"registry path": {Version: testVersion, Target: "linux-x86_64", Profile: "strict", Source: testSource, Registry: RegistryRef{Path: "packaging/other.json", Revision: testBinding(reg).Registry.Revision, SHA256: testBinding(reg).Registry.SHA256}},
		"no source":     {Version: testVersion, Target: "linux-x86_64", Profile: "strict"},
	}
	for name, want := range bad {
		if _, err := InspectPackage(file, root, want); err == nil {
			t.Errorf("%s: accepted", name)
		}
	}
	// Without a binding (InspectArchive) the package is judged on its own
	// terms only; a broken record is still refused (TestInspectPackageRecordFaults).
	if _, err := InspectArchive(file, root); err != nil {
		t.Fatalf("good package on its own terms: %v", err)
	}
}

// A package whose every member is present but whose BUILD-INFO.json is at
// fault is refused for the record's fault, by name, both against the
// build's binding and (where the fault is the record's own) without one:
// a source commit that is not a git object name; a registry path that is
// not the build's (the registry is bound by its path as well as by its
// revision and digest — review of the B5 fix, note 2: the path was written
// but never compared), which only the binding can tell, since the record
// is complete in itself; and no registry path at all, which is the
// record's own fault. (Before, the "broken record" case was an archive of
// the provenance members alone, refused for a missing executable whatever
// the record said.)
func TestInspectPackageRecordFaults(t *testing.T) {
	reg := mustRegistry(t, testRegistry)
	root := reg.Required()[0].RootDir(testVersion)
	file := filepath.Join(t.TempDir(), "fault.tar.gz")
	for name, c := range map[string]struct {
		mutate  func(*BuildInfo)
		binding string // a word of the refusal against the binding
		self    string // a word of the refusal without a binding; "" = accepted
	}{
		"source commit not an object name": {mutate: func(b *BuildInfo) { b.Source.Commit = "short" }, binding: "source commit", self: "source commit"},
		"another registry path":            {mutate: func(b *BuildInfo) { b.Registry.Path = "packaging/other-targets.json" }, binding: "packaging/other-targets.json"},
		"no registry path":                 {mutate: func(b *BuildInfo) { b.Registry.Path = "" }, binding: "registry path", self: "registry path"},
	} {
		writeArchive(t, file, withBuildInfo(t, goodEntries(t, root), root, c.mutate))
		checkRecordRefusal(t, reg, file, root, name, c.binding, c.self)
	}
}

// checkRecordRefusal: against the binding the refusal names binding; without
// one it names self, or the package is accepted if self is empty.
func checkRecordRefusal(t *testing.T, reg *Registry, file, root, name, binding, self string) {
	t.Helper()
	if _, err := InspectPackage(file, root, testBinding(reg)); err == nil || !strings.Contains(err.Error(), binding) {
		t.Errorf("%s: against the build's binding %v, want a refusal naming %q", name, err, binding)
	}
	_, err := InspectArchive(file, root)
	switch {
	case self == "" && err != nil:
		t.Errorf("%s: refused without a binding, which cannot tell: %v", name, err)
	case self != "" && (err == nil || !strings.Contains(err.Error(), self)):
		t.Errorf("%s: without a binding %v, want a refusal naming %q", name, err, self)
	}
}
