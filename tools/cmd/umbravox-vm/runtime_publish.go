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
	if err := filepath.WalkDir(src, func(path string, d fs.DirEntry, err error) error {
		if err != nil {
			return err
		}
		if !d.IsDir() && !d.Type().IsRegular() {
			return fmt.Errorf("nonregular runtime entry: %s", path)
		}
		return nil
	}); err != nil {
		return err
	}
	for _, name := range []string{"bin/umbravox", "lib/ld-linux-x86-64.so.2"} {
		p := filepath.Join(src, name)
		info, err := os.Lstat(p)
		if err != nil || !info.Mode().IsRegular() || info.Size() == 0 {
			return fmt.Errorf("missing or invalid runtime file: %s", p)
		}
	}
	if err := os.Chmod(filepath.Join(src, "bin", "umbravox"), 0755); err != nil {
		return err
	}
	return os.Rename(src, dst)
}
