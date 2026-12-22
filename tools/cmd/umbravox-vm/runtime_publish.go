// SPDX-License-Identifier: Apache-2.0
package main

import (
	"fmt"
	"io/fs"
	"os"
	"path/filepath"
)

func publishRuntime(src, dst string) error {
	// The guest may write arbitrary filesystem entries. Reject symlinks and
	// special files before inspecting or chmod'ing nested output paths.
	if err := rejectNonregular(src); err != nil {
		return err
	}
	if err := makeExecutable(src, "bin/umbravox", "lib/ld-linux-x86-64.so.2"); err != nil {
		return err
	}
	if err := openDirectories(src); err != nil {
		return err
	}
	return os.Rename(src, dst)
}

func rejectNonregular(src string) error {
	return filepath.WalkDir(src, func(path string, d fs.DirEntry, err error) error {
		if err != nil {
			return err
		}
		if !d.IsDir() && !d.Type().IsRegular() {
			return fmt.Errorf("nonregular runtime entry: %s", path)
		}
		return nil
	})
}

// makeExecutable requires the named non-empty files and sets them 0755.
// genext2fs copies the host modes into the app disk, which the runtime VM
// mounts read-only, so the executable and its dynamic loader have to be
// executable here. The guest's chmod only ever worked on a read-write mount:
// with a 0600 loader every start failed ("setsid: failed to execute
// /app/bin/umbravox", exit 126; first real run, M40.74).
func makeExecutable(src string, names ...string) error {
	for _, name := range names {
		p := filepath.Join(src, name)
		info, err := os.Lstat(p)
		if err != nil || !info.Mode().IsRegular() || info.Size() == 0 {
			return fmt.Errorf("missing or invalid runtime file: %s", p)
		}
		if err := os.Chmod(p, 0755); err != nil {
			return err
		}
	}
	return nil
}

// openDirectories makes directories traversable, libraries readable: the
// bundle leaves the output share with the guest's 0700/0600 umask.
func openDirectories(src string) error {
	return filepath.WalkDir(src, func(path string, d fs.DirEntry, err error) error {
		if err != nil {
			return err
		}
		if d.IsDir() {
			return os.Chmod(path, 0755)
		}
		return nil
	})
}
