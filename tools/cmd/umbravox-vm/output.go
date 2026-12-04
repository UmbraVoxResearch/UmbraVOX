// SPDX-License-Identifier: Apache-2.0
package main

import (
	"fmt"
	"os"
	"path/filepath"
)

// freshVMOutput rotates the previous output rather than reusing evidence.
// The uv checkout lock must be held across creation, execution and consumption.
func freshVMOutput(path string) error {
	if _, err := os.Lstat(path); err == nil {
		history := filepath.Join(filepath.Dir(path), "vm-output-history")
		if err := os.MkdirAll(history, 0700); err != nil {
			return err
		}
		dir, err := os.MkdirTemp(history, "run-")
		if err != nil {
			return err
		}
		if err := os.Rename(path, filepath.Join(dir, "output")); err != nil {
			return fmt.Errorf("archive prior output: %w", err)
		}
	} else if !os.IsNotExist(err) {
		return err
	}
	return os.Mkdir(path, 0700)
}
