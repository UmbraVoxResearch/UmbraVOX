// SPDX-License-Identifier: Apache-2.0
package main

import (
	"fmt"
	"os"
	"path/filepath"
	"sort"
	"time"
)

// outputHistoryKept bounds build/vm-output-history. Rotated outputs are kept
// for diagnosis, not forever: one day of runs had accumulated 131 of them.
const outputHistoryKept = 20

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
		pruneOutputHistory(history)
	} else if !os.IsNotExist(err) {
		return err
	}
	return os.Mkdir(path, 0700)
}

// pruneOutputHistory removes the oldest rotated outputs beyond
// outputHistoryKept, newest first by modification time.
func pruneOutputHistory(history string) {
	entries, err := os.ReadDir(history)
	if err != nil || len(entries) <= outputHistoryKept {
		return
	}
	type rotated struct {
		name string
		mod  time.Time
	}
	var runs []rotated
	for _, e := range entries {
		if !e.IsDir() {
			continue
		}
		info, err := e.Info()
		if err != nil {
			continue
		}
		runs = append(runs, rotated{e.Name(), info.ModTime()})
	}
	if len(runs) <= outputHistoryKept {
		return
	}
	sort.Slice(runs, func(i, j int) bool { return runs[i].mod.After(runs[j].mod) })
	for _, r := range runs[outputHistoryKept:] {
		os.RemoveAll(filepath.Join(history, r.name))
	}
}
