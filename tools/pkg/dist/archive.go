// SPDX-License-Identifier: Apache-2.0
package dist

import (
	"archive/tar"
	"bytes"
	"compress/gzip"
	"debug/elf"
	"encoding/binary"
	"errors"
	"fmt"
	"io"
	"os"
	"path"
	"slices"
	"strings"
)

// Bounds on what a package may hold; a package outside them is rejected.
const (
	maxArchiveBytes = 512 << 20 // compressed
	maxEntryBytes   = 256 << 20
	maxEntries      = 4096
)

// requiredMembers must exist in every Linux package (relative to its root).
var requiredMembers = []string{
	"bin/umbravox",
	"bin/umbravox-headless",
	"libexec/umbravox",
	"libexec/umbravox-headless",
	"lib/ld-linux-x86-64.so.2",
	"share/doc/umbravox/LICENSE",
	"share/doc/umbravox/NOTICE",
	"share/doc/umbravox/INSTALL.txt",
	"share/doc/umbravox/USER-GUIDE.md",
	"share/doc/umbravox/STATUS.txt",
	"share/doc/umbravox/HARDENING.txt",
	"share/doc/umbravox/BUNDLED-LIBRARIES.txt",
	"share/doc/umbravox/BUILD-INFO.json",
	"share/doc/umbravox/sbom.cdx.json",
	"share/doc/umbravox/THIRD-PARTY-NOTICES.txt",
}

// elfMembers must be 64-bit x86-64 ELF executables.
var elfMembers = []string{"libexec/umbravox", "libexec/umbravox-headless"}

// RELRO states of an executable's ELF, as checksec names them.
const (
	RelroFull    = "full"    // GNU_RELRO segment and BIND_NOW: the GOT is resolved at start and read-only
	RelroPartial = "partial" // GNU_RELRO segment without BIND_NOW: the PLT slots stay writable
	RelroNone    = "none"    // no GNU_RELRO segment
)

// ELFHardening is what an executable's ELF says about it (owner decision
// REV-D4, review R11). Full RELRO and a non-executable stack are required
// of every shipped executable; PIE is recorded, not required: the pinned
// GHC 9.14.1 ships its static libraries as position-dependent code, so the
// statically linked executables cannot be PIE (documented exception,
// doc/RELEASES.md "Package hardening"; the record shows pie=false).
type ELFHardening struct {
	PIE   bool   `json:"pie"`
	RELRO string `json:"relro"`
	NX    bool   `json:"nx"`
}

// The launchers under bin/ are executable POSIX sh scripts (owner decision
// REV-D4: they locate the package through their real path and remove every
// LD_* variable before starting the bundled loader; the guest's installed
// smoke test exercises that, here only the form is checked).
var launcherShebang = []byte("#!/bin/sh\n")

// PackageInfo is what the host reads from a package.
type PackageInfo struct {
	// Hardening of each executable, read from its ELF (REV-D4).
	Hardening map[string]ELFHardening
	// ProvenanceRef of the package's SBOM, notices and license texts
	// (review R08/R12), as its BUILD-INFO.json and the bytes beside it show.
	Provenance ProvenanceRef
}

// CheckArchive inspects a package without extracting it: every entry lies
// under root/, is a regular file or directory (no links, devices or fifos),
// has a clean relative name, the required members exist, the executables
// are x86-64 ELF with full RELRO and a non-executable stack (owner
// decision REV-D4), and the provenance members are consistent in
// themselves (the digests in BUILD-INFO.json match the bytes beside it).
// It never writes to disk.
func CheckArchive(file, root string) error {
	_, err := InspectArchive(file, root)
	return err
}

// InspectArchive is CheckArchive that also returns the hardening read from
// each executable's ELF (see ELFHardening), keyed by the member's name.
func InspectArchive(file, root string) (map[string]ELFHardening, error) {
	info, err := inspect(file, root)
	if err != nil {
		return nil, err
	}
	_, err = info.provenance.checkSelf()
	return info.hardening, err
}

// InspectPackage is InspectArchive that also binds the package to the
// build it must belong to: BUILD-INFO.json must name want's version,
// target, profile, source identity and registry (checkBinding).
func InspectPackage(file, root string, want Binding) (PackageInfo, error) {
	var out PackageInfo
	ins, err := inspect(file, root)
	if err != nil {
		return out, err
	}
	out.Hardening = ins.hardening
	out.Provenance, err = ins.provenance.Validate(want)
	return out, err
}

type inspected struct {
	hardening  map[string]ELFHardening
	provenance PackageProvenance
}

func inspect(file, root string) (inspected, error) {
	var out inspected
	if err := checkArchiveFile(file); err != nil {
		return out, err
	}
	f, err := os.Open(file)
	if err != nil {
		return out, err
	}
	defer f.Close()
	gz, err := gzip.NewReader(f)
	if err != nil {
		return out, fmt.Errorf("%s: %w", file, err)
	}
	defer gz.Close()
	seen, err := scanTar(tar.NewReader(gz), root, &out)
	if err != nil {
		return out, fmt.Errorf("%s: %w", file, err)
	}
	for _, m := range requiredMembers {
		if _, ok := seen[m]; !ok {
			return out, fmt.Errorf("%s: required member %s missing", file, m)
		}
	}
	return out, nil
}

// checkArchiveFile refuses anything but a regular file within the size
// bounds.
func checkArchiveFile(file string) error {
	st, err := os.Lstat(file)
	if err != nil {
		return err
	}
	if !st.Mode().IsRegular() {
		return fmt.Errorf("%s: not a regular file", file)
	}
	if st.Size() == 0 || st.Size() > maxArchiveBytes {
		return fmt.Errorf("%s: size %d out of bounds", file, st.Size())
	}
	return nil
}

func scanTar(tr *tar.Reader, root string, out *inspected) (map[string]bool, error) {
	seen := map[string]bool{}
	out.hardening = map[string]ELFHardening{}
	out.provenance = PackageProvenance{Texts: map[string][]byte{}}
	for n := 0; ; n++ {
		if n > maxEntries {
			return nil, errors.New("too many entries")
		}
		h, err := tr.Next()
		if err == io.EOF {
			return seen, nil
		}
		if err != nil {
			return nil, err
		}
		if err := scanEntry(tr, h, root, seen, out); err != nil {
			return nil, err
		}
	}
}

// scanEntry checks one entry and marks its name as seen.
func scanEntry(tr *tar.Reader, h *tar.Header, root string, seen map[string]bool, out *inspected) error {
	rel, err := memberName(h.Name, root)
	if err != nil {
		return err
	}
	if seen[rel] {
		return fmt.Errorf("duplicate entry %s", h.Name)
	}
	if err := checkEntry(tr, h, rel, out.hardening); err != nil {
		return err
	}
	if err := readProvenanceMember(tr, h, rel, &out.provenance); err != nil {
		return err
	}
	seen[rel] = true
	return nil
}

// isProvenanceMember reports whether rel is one of the package's
// provenance members (BUILD-INFO.json, the SBOM, the notices, a license
// text); the directory entries are left to checkEntry.
func isProvenanceMember(rel string) bool {
	return rel == BuildInfoFile || rel == SBOMFile || rel == NoticesFile || strings.HasPrefix(rel, PackageLicensesDir+"/")
}

// readProvenanceMember keeps the bytes of a provenance member (the
// entry's type and size were checked by checkEntry).
func readProvenanceMember(tr *tar.Reader, h *tar.Header, rel string, p *PackageProvenance) error {
	if !isProvenanceMember(rel) || h.Typeflag != tar.TypeReg {
		return nil
	}
	body, err := io.ReadAll(io.LimitReader(tr, maxEntryBytes+1))
	if err != nil {
		return fmt.Errorf("entry %s: unreadable: %w", h.Name, err)
	}
	return p.addMember(h.Name, rel, body)
}

// addMember keeps the body of the provenance member rel (the entry name).
func (p *PackageProvenance) addMember(entry, rel string, body []byte) error {
	switch rel {
	case BuildInfoFile:
		info, err := parseBuildInfo(body)
		p.Info = info
		if err != nil {
			return fmt.Errorf("entry %s: %w", entry, err)
		}
	case SBOMFile:
		p.SBOM = body
	case NoticesFile:
		p.Notices = body
	default:
		name := strings.TrimPrefix(rel, PackageLicensesDir+"/")
		if _, dup := p.Texts[name]; dup {
			return fmt.Errorf("entry %s: listed twice", entry)
		}
		p.Texts[name] = body
	}
	return nil
}

// memberName returns the entry's name relative to root, rejecting
// absolute, unclean, traversing or foreign names.
func memberName(name, root string) (string, error) {
	trimmed := strings.TrimSuffix(name, "/")
	if !safeEntryName(trimmed) {
		return "", fmt.Errorf("unsafe entry name %q", name)
	}
	if trimmed == root {
		return ".", nil
	}
	if !strings.HasPrefix(trimmed, root+"/") {
		return "", fmt.Errorf("entry %q outside %s/", name, root)
	}
	return strings.TrimPrefix(trimmed, root+"/"), nil
}

// safeEntryName reports whether an entry name is relative, clean, without a
// backslash and without "." or ".." parts.
func safeEntryName(trimmed string) bool {
	if trimmed == "" || path.IsAbs(trimmed) || path.Clean(trimmed) != trimmed ||
		strings.Contains(trimmed, "\\") {
		return false
	}
	for _, part := range strings.Split(trimmed, "/") {
		if part == ".." || part == "." {
			return false
		}
	}
	return true
}

func checkEntry(tr *tar.Reader, h *tar.Header, rel string, hardened map[string]ELFHardening) error {
	switch h.Typeflag {
	case tar.TypeDir:
		return nil
	case tar.TypeReg:
	default:
		return fmt.Errorf("entry %s: type %q not allowed (regular files and directories only)", h.Name, h.Typeflag)
	}
	if h.Size < 0 || h.Size > maxEntryBytes {
		return fmt.Errorf("entry %s: size %d out of bounds", h.Name, h.Size)
	}
	if slices.Contains(elfMembers, rel) {
		hd, err := checkELF(tr, h)
		if err != nil {
			return err
		}
		hardened[rel] = hd
		return nil
	}
	if strings.HasPrefix(rel, "bin/") {
		return checkLauncher(tr, h)
	}
	return nil
}

func checkLauncher(r io.Reader, h *tar.Header) error {
	if h.Mode&0o111 == 0 {
		return fmt.Errorf("entry %s: launcher not executable", h.Name)
	}
	head := make([]byte, len(launcherShebang))
	if _, err := io.ReadFull(r, head); err != nil {
		return fmt.Errorf("entry %s: launcher unreadable: %w", h.Name, err)
	}
	if !bytes.Equal(head, launcherShebang) {
		return fmt.Errorf("entry %s: launcher is not a %q script", h.Name, launcherShebang)
	}
	return nil
}

// checkELF returns the executable's hardening, refusing anything but a
// 64-bit x86-64 executable with full RELRO and a non-executable stack.
func checkELF(r io.Reader, h *tar.Header) (ELFHardening, error) {
	if h.Mode&0o111 == 0 {
		return ELFHardening{}, fmt.Errorf("entry %s: not executable", h.Name)
	}
	data, err := io.ReadAll(io.LimitReader(r, maxEntryBytes+1))
	if err != nil {
		return ELFHardening{}, err
	}
	ef, err := elf.NewFile(bytes.NewReader(data))
	if err != nil {
		return ELFHardening{}, fmt.Errorf("entry %s: not ELF: %w", h.Name, err)
	}
	defer ef.Close()
	if ef.Class != elf.ELFCLASS64 || ef.Machine != elf.EM_X86_64 {
		return ELFHardening{}, fmt.Errorf("entry %s: %v %v, want ELFCLASS64 EM_X86_64", h.Name, ef.Class, ef.Machine)
	}
	hd, err := readHardening(ef, data)
	if err != nil {
		return ELFHardening{}, fmt.Errorf("entry %s: %w", h.Name, err)
	}
	if err := requireHardened(h.Name, hd); err != nil {
		return ELFHardening{}, err
	}
	return hd, nil
}

// requireHardened demands full RELRO and a non-executable stack.
func requireHardened(entry string, hd ELFHardening) error {
	if hd.RELRO != RelroFull {
		return fmt.Errorf("entry %s: %s RELRO, want full (GNU_RELRO segment and BIND_NOW; owner decision REV-D4)", entry, hd.RELRO)
	}
	if !hd.NX {
		return fmt.Errorf("entry %s: no non-executable stack (GNU_STACK header without execute; owner decision REV-D4)", entry)
	}
	return nil
}

// readHardening reads what the ELF headers say about an executable, the
// way the loader reads them: PIE is ET_DYN with an interpreter (a shared
// library is ET_DYN without one); RELRO is the GNU_RELRO segment, full only
// with BIND_NOW (DT_BIND_NOW, or the flag in DT_FLAGS or DT_FLAGS_1, read
// from the PT_DYNAMIC segment, not from a section header, which a stripped
// file need not keep); the stack is non-executable when the GNU_STACK
// header carries no execute flag (no header: the kernel's default, which
// this does not trust).
func readHardening(ef *elf.File, data []byte) (ELFHardening, error) {
	var hd ELFHardening
	segs, err := readSegments(ef, data)
	if err != nil {
		return hd, err
	}
	switch ef.Type {
	case elf.ET_EXEC:
		hd.PIE = false
	case elf.ET_DYN:
		if !segs.interp {
			return hd, errors.New("ET_DYN without an interpreter: a shared object, not an executable")
		}
		hd.PIE = true
	default:
		return hd, fmt.Errorf("ELF type %v is not an executable", ef.Type)
	}
	hd.RELRO = segs.relroLevel()
	hd.NX = segs.nx
	return hd, nil
}

// elfSegments is what the program headers say.
type elfSegments struct {
	relro, interp, nx, bindNow bool
}

func readSegments(ef *elf.File, data []byte) (elfSegments, error) {
	var s elfSegments
	for _, p := range ef.Progs {
		switch p.Type {
		case elf.PT_GNU_RELRO:
			s.relro = true
		case elf.PT_INTERP:
			s.interp = true
		case elf.PT_GNU_STACK:
			s.nx = p.Flags&elf.PF_X == 0
		case elf.PT_DYNAMIC:
			var err error
			if s.bindNow, err = dynamicBindsNow(ef.ByteOrder, data, p); err != nil {
				return s, err
			}
		}
	}
	return s, nil
}

func (s elfSegments) relroLevel() string {
	switch {
	case !s.relro:
		return RelroNone
	case s.bindNow:
		return RelroFull
	}
	return RelroPartial
}

// dynamicBindsNow walks the Elf64_Dyn array of the PT_DYNAMIC segment
// until DT_NULL and reports whether the loader binds everything at start.
func dynamicBindsNow(order binary.ByteOrder, data []byte, p *elf.Prog) (bool, error) {
	if p.Filesz%16 != 0 || p.Off+p.Filesz > uint64(len(data)) {
		return false, errors.New("PT_DYNAMIC segment out of bounds or not a multiple of the entry size")
	}
	for off := p.Off; off < p.Off+p.Filesz; off += 16 {
		tag := elf.DynTag(order.Uint64(data[off:]))
		val := order.Uint64(data[off+8:])
		switch {
		case tag == elf.DT_NULL:
			return false, nil
		case tag == elf.DT_BIND_NOW,
			tag == elf.DT_FLAGS && val&uint64(elf.DF_BIND_NOW) != 0,
			tag == elf.DT_FLAGS_1 && val&uint64(elf.DF_1_NOW) != 0:
			return true, nil
		}
	}
	return false, errors.New("PT_DYNAMIC segment has no DT_NULL entry")
}

// ValidateHardening refuses a hardening record (the stage's or the
// manifest's) whose hardening of the executables is missing or differs
// from what the archive's ELF says: the guest's readelf verdict
// (scripts/dist-package-linux.sh) and the host's own read of the same
// bytes must agree, so neither can claim a state the package does not
// have (owner decision REV-D4: full RELRO required, PIE recorded).
func ValidateHardening(recorded, measured map[string]ELFHardening) error {
	for _, m := range elfMembers {
		h, ok := measured[m]
		if !ok {
			return fmt.Errorf("no hardening measured for %s", m)
		}
		r, ok := recorded[m]
		if !ok {
			return fmt.Errorf("the hardening record lacks the hardening of %s (measured pie=%v relro=%s nx=%v)", m, h.PIE, h.RELRO, h.NX)
		}
		if r != h {
			return fmt.Errorf("the hardening record's entry for %s (pie=%v relro=%s nx=%v) differs from the archive's ELF (pie=%v relro=%s nx=%v)",
				m, r.PIE, r.RELRO, r.NX, h.PIE, h.RELRO, h.NX)
		}
	}
	for m := range recorded {
		if _, ok := measured[m]; !ok {
			return fmt.Errorf("the hardening record names %s, which is not an executable of the package", m)
		}
	}
	return nil
}

// sameHardening reports whether two records agree exactly.
func sameHardening(a, b map[string]ELFHardening) bool {
	if len(a) != len(b) {
		return false
	}
	for k, v := range a {
		if w, ok := b[k]; !ok || v != w {
			return false
		}
	}
	return true
}
