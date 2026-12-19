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

// elfHeader is a minimal 64-bit little-endian ELF header for machine m.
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
				e.mode, e.body = 0o755, elfHeader(elf.EM_X86_64)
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
		"traversal":        append(goodEntries(root), entry{name: root + "/../evil", typ: tar.TypeReg, mode: 0o644, body: []byte("x")}),
		"absolute":         append(goodEntries(root), entry{name: "/etc/evil", typ: tar.TypeReg, mode: 0o644, body: []byte("x")}),
		"outside root":     append(goodEntries(root), entry{name: "other/file", typ: tar.TypeReg, mode: 0o644, body: []byte("x")}),
		"symlink":          append(goodEntries(root), entry{name: root + "/lib/link", typ: tar.TypeSymlink, mode: 0o777}),
		"missing member":   goodEntries(root)[:len(goodEntries(root))-1],
		"duplicate":        append(goodEntries(root), entry{name: root + "/bin/umbravox", typ: tar.TypeReg, mode: 0o755, body: []byte("y")}),
		"wrong arch":       withELF(goodEntries(root), root, elfHeader(elf.EM_AARCH64), 0o755),
		"not elf":          withELF(goodEntries(root), root, []byte("#!/bin/sh\n"), 0o755),
		"not executable":   withELF(goodEntries(root), root, elfHeader(elf.EM_X86_64), 0o644),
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
	dir := filepath.Join(stage, tg.ID)
	writeArchive(t, filepath.Join(dir, tg.ArtifactName(testVersion)), goodEntries(tg.RootDir(testVersion)))
	sf := StageFile{
		RunToken: token, Target: tg.ID, Artifact: tg.ArtifactName(testVersion),
		Version: testVersion, Profile: "strict",
		VersionLine: "umbravox v0.7.0 profile=strict build=standard",
		Smoke:       "PASS", SmokeChecks: []string{"version"},
		Toolchain: map[string]string{"ghc": "9"},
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
