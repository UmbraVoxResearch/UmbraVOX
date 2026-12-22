// SPDX-License-Identifier: Apache-2.0
package main

import (
	"fmt"
	"os"
	"os/exec"
	"path/filepath"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/log"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/repo"
)

// runClean handles: uv clean [--all] [--nix-gc]
func runClean(args []string) int {
	for _, a := range args {
		if a != "--all" {
			log.Fail(tag, "Unsupported clean option: "+a)
			return 2
		}
	}
	root, err := repo.Root()
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	// Do not delete user data. --all is build-only, including downloaded images.
	dirs := []string{"dist-newstyle", "build/tools", "build/go", "build/runtime", "build/vm-output", "build/vm-output-history"}
	if len(args) > 0 {
		dirs = []string{"dist-newstyle", "build"}
	}
	if err := makeModuleCacheWritable(root); err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	for _, d := range dirs {
		if err := os.RemoveAll(filepath.Join(root, d)); err != nil {
			log.Fail(tag, fmt.Sprintf("clean %s: %v", d, err))
			return 1
		}
	}
	log.OK(tag, "Build artifacts cleaned; user data preserved")
	return 0
}

// makeModuleCacheWritable lets the read-only Go module cache be removed.
func makeModuleCacheWritable(root string) error {
	mod := filepath.Join(root, "build/go/mod")
	if _, err := os.Stat(mod); err != nil {
		return nil
	}
	return exec.Command("chmod", "-R", "u+w", mod).Run()
}
