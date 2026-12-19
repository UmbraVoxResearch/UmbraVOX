// SPDX-License-Identifier: Apache-2.0
package disk

import (
	"os"
	"path/filepath"
	"testing"
)

// A git worktree keeps no repository: its .git is a file naming a directory
// of the main checkout, which the builder guest does not have. The exported
// tree must then carry no .git at all, so nix reads it as a path flake.
func TestPlainFlakeTree_WorktreePointerIsRemoved(t *testing.T) {
	wt := t.TempDir()
	pointer := filepath.Join(wt, ".git")
	if err := os.WriteFile(pointer, []byte("gitdir: /main/.git/worktrees/wt\n"), 0o644); err != nil {
		t.Fatal(err)
	}
	removed, err := PlainFlakeTree(wt)
	if err != nil || !removed {
		t.Fatalf("worktree pointer: removed=%v err=%v", removed, err)
	}
	if _, err := os.Lstat(pointer); !os.IsNotExist(err) {
		t.Fatalf("the pointer is still there (%v)", err)
	}
	// A tree without .git (the second call, or an export that never had one)
	// is left alone and reports nothing removed.
	if removed, err := PlainFlakeTree(wt); err != nil || removed {
		t.Fatalf("without .git: removed=%v err=%v", removed, err)
	}
}

// The main checkout's .git is the repository itself: it stays, and the
// builder keeps reading the export as a Git tree.
func TestPlainFlakeTree_RepositoryDirectoryStays(t *testing.T) {
	repo := t.TempDir()
	gitDir := filepath.Join(repo, ".git", "objects")
	if err := os.MkdirAll(gitDir, 0o755); err != nil {
		t.Fatal(err)
	}
	removed, err := PlainFlakeTree(repo)
	if err != nil || removed {
		t.Fatalf("repository: removed=%v err=%v", removed, err)
	}
	if fi, err := os.Stat(gitDir); err != nil || !fi.IsDir() {
		t.Fatalf("the repository's .git was not kept (%v)", err)
	}
}
