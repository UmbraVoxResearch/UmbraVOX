// SPDX-License-Identifier: Apache-2.0
package dist

import (
	"archive/tar"
	"bytes"
	"compress/gzip"
	"debug/elf"
	"errors"
	"fmt"
	"io"
	"os"
	"path"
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
	"share/doc/umbravox/STATUS.txt",
	"share/doc/umbravox/BUNDLED-LIBRARIES.txt",
}

// elfMembers must be 64-bit x86-64 ELF executables.
var elfMembers = []string{"libexec/umbravox", "libexec/umbravox-headless"}

// The launchers under bin/ are executable POSIX sh scripts (owner decision
// REV-D4: they locate the package through their real path and remove every
// LD_* variable before starting the bundled loader; the guest's installed
// smoke test exercises that, here only the form is checked).
var launcherShebang = []byte("#!/bin/sh\n")

// CheckArchive inspects a package without extracting it: every entry lies
// under root/, is a regular file or directory (no links, devices or fifos),
// has a clean relative name, the required members exist and the
// executables are x86-64 ELF. It never writes to disk.
func CheckArchive(file, root string) error {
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
	f, err := os.Open(file)
	if err != nil {
		return err
	}
	defer f.Close()
	gz, err := gzip.NewReader(f)
	if err != nil {
		return fmt.Errorf("%s: %w", file, err)
	}
	defer gz.Close()
	seen, err := scanTar(tar.NewReader(gz), root)
	if err != nil {
		return fmt.Errorf("%s: %w", file, err)
	}
	for _, m := range requiredMembers {
		if _, ok := seen[m]; !ok {
			return fmt.Errorf("%s: required member %s missing", file, m)
		}
	}
	return nil
}

func scanTar(tr *tar.Reader, root string) (map[string]bool, error) {
	seen := map[string]bool{}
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
		rel, err := memberName(h.Name, root)
		if err != nil {
			return nil, err
		}
		if seen[rel] {
			return nil, fmt.Errorf("duplicate entry %s", h.Name)
		}
		if err := checkEntry(tr, h, rel); err != nil {
			return nil, err
		}
		seen[rel] = true
	}
}

// memberName returns the entry's name relative to root, rejecting
// absolute, unclean, traversing or foreign names.
func memberName(name, root string) (string, error) {
	trimmed := strings.TrimSuffix(name, "/")
	if trimmed == "" || path.IsAbs(trimmed) || path.Clean(trimmed) != trimmed ||
		strings.Contains(trimmed, "\\") {
		return "", fmt.Errorf("unsafe entry name %q", name)
	}
	for _, part := range strings.Split(trimmed, "/") {
		if part == ".." || part == "." {
			return "", fmt.Errorf("unsafe entry name %q", name)
		}
	}
	if trimmed == root {
		return ".", nil
	}
	if !strings.HasPrefix(trimmed, root+"/") {
		return "", fmt.Errorf("entry %q outside %s/", name, root)
	}
	return strings.TrimPrefix(trimmed, root+"/"), nil
}

func checkEntry(tr *tar.Reader, h *tar.Header, rel string) error {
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
	for _, m := range elfMembers {
		if rel == m {
			return checkELF(tr, h)
		}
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

func checkELF(r io.Reader, h *tar.Header) error {
	if h.Mode&0o111 == 0 {
		return fmt.Errorf("entry %s: not executable", h.Name)
	}
	data, err := io.ReadAll(io.LimitReader(r, maxEntryBytes+1))
	if err != nil {
		return err
	}
	ef, err := elf.NewFile(bytes.NewReader(data))
	if err != nil {
		return fmt.Errorf("entry %s: not ELF: %w", h.Name, err)
	}
	defer ef.Close()
	if ef.Class != elf.ELFCLASS64 || ef.Machine != elf.EM_X86_64 {
		return fmt.Errorf("entry %s: %v %v, want ELFCLASS64 EM_X86_64", h.Name, ef.Class, ef.Machine)
	}
	return nil
}
