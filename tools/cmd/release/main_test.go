// SPDX-License-Identifier: Apache-2.0

package main

import (
	"archive/tar"
	"compress/gzip"
	"io"
	"os"
	"os/exec"
	"path/filepath"
	"strings"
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

const childEnv = "UMBRAVOX_RELEASE_TEST_TARGET"

func TestMain(m *testing.M) {
	if target := os.Getenv(childEnv); target != "" {
		os.Args = []string{"release", target}
		main()
		return
	}
	os.Exit(m.Run())
}

// The binary targets run cabal; on a host they are refused.  Tests run on one.
func TestCabalTargetsRefusedOnHost(t *testing.T) {
	for _, target := range []string{"linux", "appimage", "freebsd", "openbsd", "netbsd", "illumos", "linux-arm64", "all"} {
		root := t.TempDir()
		marker := filepath.Join(root, "ran")
		for _, name := range []string{"cabal", "patchelf", "file", "ldd", "git"} {
			writeFile(filepath.Join(root, "bin", name), "#!/bin/sh\necho "+name+" >>'"+marker+"'\n")
			must0(os.Chmod(filepath.Join(root, "bin", name), 0o755))
		}
		cmd := exec.Command(os.Args[0])
		cmd.Dir = root
		cmd.Env = []string{childEnv + "=" + target, "PATH=" + filepath.Join(root, "bin"), "UMBRAVOX_ROOT=" + root,
			"UMBRAVOX_ALLOW_DIRTY_RELEASE=1", "UMBRAVOX_ALLOW_UNTAGGED_RELEASE=1"}

		out, err := cmd.CombinedOutput()

		if ran, _ := os.ReadFile(marker); strings.Contains(string(ran), "cabal") {
			t.Errorf("%s: cabal ran on the host", target)
		}
		if err == nil || !strings.Contains(string(out), "host nix store is never touched") {
			t.Errorf("%s: no refusal (%v): %s", target, err, out)
		}
		if _, err := os.Stat(filepath.Join(root, "build", "releases")); err == nil {
			t.Errorf("%s: started packaging", target)
		}
	}
}
