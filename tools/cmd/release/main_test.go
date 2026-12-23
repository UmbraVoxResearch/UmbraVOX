// SPDX-License-Identifier: Apache-2.0

package main

import (
	"archive/tar"
	"compress/gzip"
	"io"
	"os"
	"path/filepath"
	"testing"
)

// The linux bundle holds the link umbravox -> run-umbravox.sh.
func TestCreateTarGzKeepsSymlinks(t *testing.T) {
	dir := t.TempDir()
	stage := filepath.Join(dir, "pkg")
	writeFile(filepath.Join(stage, "run-umbravox.sh"), "#!/bin/sh\necho ok\n")
	must0(os.Symlink("run-umbravox.sh", filepath.Join(stage, "umbravox")))
	artifact := filepath.Join(dir, "pkg.tar.gz")

	createTarGz(stage, artifact)

	hdr := tarHeaders(t, artifact)["pkg/umbravox"]
	if hdr == nil || hdr.Typeflag != tar.TypeSymlink || hdr.Linkname != "run-umbravox.sh" || hdr.Size != 0 {
		t.Fatalf("pkg/umbravox: want a symlink to run-umbravox.sh, got %+v", hdr)
	}
}

func tarHeaders(t *testing.T, artifact string) map[string]*tar.Header {
	t.Helper()
	f := must(os.Open(artifact))
	defer f.Close()
	tr := tar.NewReader(must(gzip.NewReader(f)))
	headers := map[string]*tar.Header{}
	for {
		h, err := tr.Next()
		if err == io.EOF {
			return headers
		}
		if err != nil {
			t.Fatal(err)
		}
		headers[h.Name] = h
	}
}

// A link that leaves the packed tree is refused and leaves no archive.
func TestArchivesRefuseOutsideSymlinks(t *testing.T) {
	dir := t.TempDir()
	writeFile(filepath.Join(dir, "secret"), "outside")
	for name, target := range map[string]string{
		"parent":          "../secret",
		"absolute":        filepath.Join(dir, "secret"),
		"absolute inside": filepath.Join(dir, "absolute inside", "file"),
		"out and back":    "../../" + filepath.Base(dir) + "/out and back/file",
		"dangling":        "nothing",
		"through a link":  "up/secret",
	} {
		stage := filepath.Join(dir, name)
		writeFile(filepath.Join(stage, "file"), "inside")
		must0(os.Symlink("..", filepath.Join(stage, "up")))
		if name != "through a link" {
			must0(os.Remove(filepath.Join(stage, "up")))
		}
		must0(os.Symlink(target, filepath.Join(stage, "link")))
		for kind, pack := range map[string]func(string, string) error{"tar": writeTarGz, "zip": writeZip} {
			artifact := stage + "." + kind
			if err := pack(stage, artifact); err == nil {
				t.Errorf("%s %s: accepted", kind, name)
			}
			if _, err := os.Stat(artifact); err == nil {
				t.Errorf("%s %s: artifact left behind", kind, name)
			}
		}
	}
}
