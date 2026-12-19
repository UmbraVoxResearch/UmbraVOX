// SPDX-License-Identifier: Apache-2.0
package dist

import (
	"archive/tar"
	"bytes"
	"compress/gzip"
	"debug/elf"
	"encoding/binary"
	"encoding/json"
	"os"
	"path/filepath"
	"runtime"
	"strings"
	"testing"
)

const testVersion = "v0.7.0"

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

func goodEntries(root string) []entry {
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
		es = append(es, e)
	}
	return es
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
	writeArchive(t, good, goodEntries(root))
	if err := CheckArchive(good, root); err != nil {
		t.Fatalf("good archive: %v", err)
	}
	bad := map[string][]entry{
		"traversal":      append(goodEntries(root), entry{name: root + "/../evil", typ: tar.TypeReg, mode: 0o644, body: []byte("x")}),
		"absolute":       append(goodEntries(root), entry{name: "/etc/evil", typ: tar.TypeReg, mode: 0o644, body: []byte("x")}),
		"outside root":   append(goodEntries(root), entry{name: "other/file", typ: tar.TypeReg, mode: 0o644, body: []byte("x")}),
		"symlink":        append(goodEntries(root), entry{name: root + "/lib/link", typ: tar.TypeSymlink, mode: 0o777}),
		"missing member": goodEntries(root)[:len(goodEntries(root))-1],
		"duplicate":      append(goodEntries(root), entry{name: root + "/bin/umbravox", typ: tar.TypeReg, mode: 0o755, body: []byte("y")}),
		"wrong arch": withELF(goodEntries(root), root,
			hardenedELF(elfState{relro: true, bindNow: true, machine: elf.EM_AARCH64}), 0o755),
		"not elf":            withELF(goodEntries(root), root, []byte("#!/bin/sh\n"), 0o755),
		"not executable":     withELF(goodEntries(root), root, goodELF(), 0o644),
		"no program headers": withELF(goodEntries(root), root, elfHeader(elf.EM_X86_64), 0o755),
		// REV-D4: full RELRO and a non-executable stack are required of every
		// executable; the fault controls cover each missing part.
		"no relro segment": withELF(goodEntries(root), root,
			hardenedELF(elfState{bindNow: true, machine: elf.EM_X86_64}), 0o755),
		"partial relro (no bind now)": withELF(goodEntries(root), root,
			hardenedELF(elfState{relro: true, machine: elf.EM_X86_64}), 0o755),
		"executable stack": withELF(goodEntries(root), root,
			hardenedELF(elfState{relro: true, bindNow: true, execStack: true, machine: elf.EM_X86_64}), 0o755),
		"shared object (DYN, no interpreter)": withELF(goodEntries(root), root, sharedObject(), 0o755),
		"headless without relro": withMember(goodEntries(root), root+"/libexec/umbravox-headless",
			hardenedELF(elfState{machine: elf.EM_X86_64}), 0o755),
		"wrong root (mix)": goodEntries("umbravox-v0.6.0-linux-x86_64-strict"),
		"launcher not executable": withMember(goodEntries(root), root+"/bin/umbravox-headless",
			[]byte("#!/bin/sh\nexec true\n"), 0o644),
		"launcher not sh": withMember(goodEntries(root), root+"/bin/umbravox",
			[]byte("#!/bin/bash\nexec true\n"), 0o755),
		"launcher empty": withMember(goodEntries(root), root+"/bin/umbravox", nil, 0o755),
		"extra bin file not a script": append(goodEntries(root),
			entry{name: root + "/bin/tool", typ: tar.TypeReg, mode: 0o755, body: []byte("x")}),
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
	writeArchive(t, file, goodEntries(root))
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
	// A PIE build (if the toolchain ever links one) is accepted and recorded.
	pie := withMember(goodEntries(root), root+"/libexec/umbravox",
		hardenedELF(elfState{pie: true, relro: true, bindNow: true, machine: elf.EM_X86_64}), 0o755)
	writeArchive(t, file, pie)
	h, err = InspectArchive(file, root)
	if err != nil {
		t.Fatalf("PIE archive: %v", err)
	}
	if !h["libexec/umbravox"].PIE || h["libexec/umbravox-headless"].PIE {
		t.Errorf("PIE not read as measured: %+v", h)
	}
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
	writeArchive(t, filepath.Join(stage, tg.ID, tg.ArtifactName(testVersion)), goodEntries(tg.RootDir(testVersion)))
	writeStage(t, stage, token, mutate)
}

// writeStage writes the stage record of the good stage, mutated by mutate.
func writeStage(t *testing.T, stage, token string, mutate func(*StageFile)) {
	t.Helper()
	reg := mustRegistry(t, testRegistry)
	tg := reg.Required()[0]
	dir := filepath.Join(stage, tg.ID)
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
	arts, err := ValidateStage(stage, reg, "tok", testVersion)
	if err != nil || len(arts) != 1 {
		t.Fatalf("good stage: %v %v", arts, err)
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
		"archive without RELRO under a full record": func(s string) {
			reg := mustRegistry(t, testRegistry)
			tg := reg.Required()[0]
			writeArchive(t, filepath.Join(s, tg.ID, tg.ArtifactName(testVersion)), withMember(goodEntries(tg.RootDir(testVersion)),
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
		if _, err := ValidateStage(s, reg, "tok", testVersion); err == nil {
			t.Errorf("%s: accepted", name)
		}
	}
}

func TestFinalizeAndVerify(t *testing.T) {
	reg := mustRegistry(t, testRegistry)
	root := t.TempDir()
	stage := filepath.Join(root, "stage")
	stageGood(t, stage, "tok", nil)
	arts, err := ValidateStage(stage, reg, "tok", testVersion)
	if err != nil {
		t.Fatal(err)
	}
	src := Source{Commit: "c1", Tree: "t1"}
	m := NewManifest("tok", testVersion, src, reg)
	if err := Finalize(root, m, arts); err != nil {
		t.Fatalf("finalize: %v", err)
	}
	if _, err := Verify(root, reg, src); err != nil {
		t.Fatalf("verify: %v", err)
	}
	// Stale source, dirty tree, changed registry.
	if _, err := Verify(root, reg, Source{Commit: "c2"}); err == nil {
		t.Error("other commit accepted")
	}
	if _, err := Verify(root, reg, Source{Commit: "c1", Dirty: true, DirtyDigest: "d"}); err == nil {
		t.Error("changed working tree accepted")
	}
	if _, err := Verify(root, mustRegistry(t, strings.Replace(testRegistry, `"t1"`, `"t2"`, 1)), src); err == nil {
		t.Error("changed registry accepted")
	}
	// A second finalisation never overwrites an existing dist/.
	if err := Finalize(root, NewManifest("tok2", testVersion, src, reg), arts); err == nil {
		t.Error("finalize over existing dist/ accepted")
	}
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
