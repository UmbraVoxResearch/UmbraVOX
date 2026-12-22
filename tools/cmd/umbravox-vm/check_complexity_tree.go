// SPDX-License-Identifier: Apache-2.0
package main

import (
	"fmt"
	"go/parser"
	"go/token"
	"io/fs"
	"os"
	"path/filepath"
	"strings"
)

// gocyclo passes over some things without a word: directories it skips, a
// directory it cannot list, a symbolic link to a directory, and functions
// marked to be ignored.  A tree with any of these has not been checked.

// uncheckedGo lists what under dir gocyclo would not judge.  A directory or
// Go file that cannot be read or parsed, and a tree without a Go file, are
// errors.
func uncheckedGo(dir string) ([]string, error) {
	w := &goTree{root: dir}
	if err := filepath.WalkDir(dir, w.visit); err != nil {
		return nil, err
	}
	if w.files == 0 {
		return nil, fmt.Errorf("no .go file in %s", dir)
	}
	return w.found, nil
}

type goTree struct {
	root  string
	files int
	found []string
}

func (w *goTree) visit(path string, d fs.DirEntry, err error) error {
	switch {
	case err != nil:
		return err
	case d.IsDir():
		return nil
	case d.Type()&fs.ModeSymlink != 0 && isDirectory(path):
		w.found = append(w.found, "  "+path+": symbolic link to a directory, which gocyclo does not follow")
		return nil
	case !strings.HasSuffix(path, ".go"):
		return nil
	}
	w.files++
	return w.check(path)
}

// check reports a Go file in a skipped directory, and every ignore comment.
func (w *goTree) check(path string) error {
	if w.skipped(path) {
		w.found = append(w.found, "  "+path+": in a directory gocyclo skips")
	}
	fset := token.NewFileSet()
	file, err := parser.ParseFile(fset, path, nil, parser.ParseComments)
	if err != nil {
		return err
	}
	for _, group := range file.Comments {
		for _, c := range group.List {
			if strings.HasPrefix(c.Text, "//gocyclo:ignore") {
				w.found = append(w.found, fmt.Sprintf("  %s: //gocyclo:ignore is not allowed", fset.Position(c.Pos())))
			}
		}
	}
	return nil
}

// skipped mirrors gocyclo's rule for directories below the root.
func (w *goTree) skipped(path string) bool {
	rel, err := filepath.Rel(w.root, filepath.Dir(path))
	if err != nil {
		return true
	}
	for _, name := range strings.Split(rel, string(filepath.Separator)) {
		if skippedDirName(name) {
			return true
		}
	}
	return false
}

func skippedDirName(name string) bool {
	return name == "testdata" || name == "vendor" || strings.HasPrefix(name, "_") ||
		strings.HasPrefix(name, ".") && name != "."
}

func isDirectory(path string) bool {
	fi, err := os.Stat(path)
	// A link that leads nowhere cannot be judged either.
	return err != nil || fi.IsDir()
}
