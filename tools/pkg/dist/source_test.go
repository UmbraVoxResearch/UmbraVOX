// SPDX-License-Identifier: Apache-2.0
package dist

import (
	"crypto/sha256"
	"encoding/hex"
	"os"
	"os/exec"
	"path/filepath"
	"testing"
)

func sourceRepo(t *testing.T) string {
	t.Helper()
	t.Setenv("GIT_CONFIG_GLOBAL", "/dev/null")
	t.Setenv("GIT_CONFIG_NOSYSTEM", "1")
	root := t.TempDir()
	writeSource(t, root, ".gitignore", "ignored\n", 0o644)
	writeSource(t, root, "a", "one\n", 0o644)
	for _, args := range [][]string{{"init", "-q"}, {"add", "-A"},
		{"-c", "user.name=t", "-c", "user.email=t@invalid", "commit", "-q", "-m", "c"}} {
		if out, err := exec.Command("git", append([]string{"-C", root}, args...)...).CombinedOutput(); err != nil {
			t.Fatalf("git %v: %v: %s", args, err, out)
		}
	}
	return root
}

func writeSource(t *testing.T, root, name, body string, mode os.FileMode) {
	t.Helper()
	p := filepath.Join(root, name)
	if err := os.WriteFile(p, []byte(body), mode); err != nil {
		t.Fatal(err)
	}
	if err := os.Chmod(p, mode); err != nil {
		t.Fatal(err)
	}
}

func identity(t *testing.T, root string) Source {
	t.Helper()
	s, err := SourceIdentity(root)
	if err != nil {
		t.Fatal(err)
	}
	return s
}

// The digest of a dirty tree covers what is in its untracked files, not only
// their names: otherwise a build stays "current" after such a file changed.
func TestDigestCoversUntrackedFiles(t *testing.T) {
	root := sourceRepo(t)
	writeSource(t, root, "new file\nodd", "one", 0o644)
	before := identity(t, root).DirtyDigest
	writeSource(t, root, "new file\nodd", "two", 0o644)
	if after := identity(t, root).DirtyDigest; after == before {
		t.Error("a change inside an untracked file leaves the digest")
	}
	writeSource(t, root, "new file\nodd", "one", 0o755)
	if after := identity(t, root).DirtyDigest; after == before {
		t.Error("an untracked file made executable leaves the digest")
	}
	writeSource(t, root, "new file\nodd", "one", 0o644)
	if after := identity(t, root).DirtyDigest; after != before {
		t.Error("the same untracked content gives another digest")
	}
}

func TestDigestCoversUntrackedLinks(t *testing.T) {
	root := sourceRepo(t)
	link := filepath.Join(root, "link")
	if err := os.Symlink("a", link); err != nil {
		t.Fatal(err)
	}
	before := identity(t, root).DirtyDigest
	if err := os.Remove(link); err != nil {
		t.Fatal(err)
	}
	if err := os.Symlink(".gitignore", link); err != nil {
		t.Fatal(err)
	}
	if identity(t, root).DirtyDigest == before {
		t.Error("a retargeted untracked link leaves the digest")
	}
}

// A clean tree has no digest, ignored files do not make one, and a tree
// with only tracked changes keeps the digest it had before untracked
// content was added to it.
func TestDigestUnchangedWithoutUntrackedFiles(t *testing.T) {
	root := sourceRepo(t)
	writeSource(t, root, "ignored", "x", 0o644)
	if s := identity(t, root); s.Dirty || s.DirtyDigest != "" {
		t.Errorf("clean tree: %+v", s)
	}
	writeSource(t, root, "a", "two\n", 0o644)
	status, err := git(root, "status", "--porcelain=v1", "--untracked-files=all")
	if err != nil {
		t.Fatal(err)
	}
	diff, err := git(root, "diff", "HEAD", "--binary")
	if err != nil {
		t.Fatal(err)
	}
	want := sha256.Sum256([]byte(status + "\n" + diff))
	if got := identity(t, root).DirtyDigest; got != hex.EncodeToString(want[:]) {
		t.Errorf("tracked-only digest changed: %s", got)
	}
}

// An untracked entry that cannot be hashed (a nested repository) is an
// error, never a digest that leaves it out.
func TestDigestRefusesWhatItCannotHash(t *testing.T) {
	root := sourceRepo(t)
	if out, err := exec.Command("git", "-C", root, "init", "-q", "nested").CombinedOutput(); err != nil {
		t.Fatalf("git init: %v: %s", err, out)
	}
	writeSource(t, root, "nested/f", "x", 0o644)
	if s, err := SourceIdentity(root); err == nil {
		t.Errorf("no error for a nested repository: %+v", s)
	}
}
