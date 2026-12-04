// SPDX-License-Identifier: Apache-2.0
package main

import (
	"bytes"
	"compress/gzip"
	"os"
	"path/filepath"
	"testing"
)

func TestFreshVMOutput(t *testing.T) {
	p := filepath.Join(t.TempDir(), "vm-output")
	if err := freshVMOutput(p); err != nil {
		t.Fatal(err)
	}
	status := filepath.Join(p, "vm-exec-status")
	if err := os.WriteFile(status, []byte("0"), 0600); err != nil {
		t.Fatal(err)
	}
	if err := freshVMOutput(p); err != nil {
		t.Fatal(err)
	}
	if _, err := os.Stat(status); !os.IsNotExist(err) {
		t.Fatalf("stale status: %v", err)
	}
	matches, err := filepath.Glob(filepath.Join(filepath.Dir(p), "vm-output-history", "run-*", "output", "vm-exec-status"))
	if err != nil || len(matches) != 1 {
		t.Fatalf("archive: %v %v", matches, err)
	}
}
func TestPublishRuntime(t *testing.T) {
	dir := t.TempDir()
	src := filepath.Join(dir, "source")
	dst := filepath.Join(dir, "dest")
	if err := os.MkdirAll(filepath.Join(src, "bin"), 0700); err != nil {
		t.Fatal(err)
	}
	if err := publishRuntime(src, dst); err == nil {
		t.Fatal("missing bundle passed")
	}
	for _, name := range []string{"bin/umbravox", "lib/ld-linux-x86-64.so.2"} {
		p := filepath.Join(src, name)
		if err := os.MkdirAll(filepath.Dir(p), 0700); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(p, []byte("fixture"), 0600); err != nil {
			t.Fatal(err)
		}
	}
	if err := publishRuntime(src, dst); err != nil {
		t.Fatal(err)
	}
	if _, err := os.Stat(filepath.Join(dst, "bin/umbravox")); err != nil {
		t.Fatal(err)
	}
	if err := publishRuntime(src, dst); err == nil {
		t.Fatal("missing source passed")
	}
}
func TestBlockedReleaseAndTests(t *testing.T) {
	for name, code := range map[string]int{"pre-release": checkPreRelease(), "release": runRelease([]string{"linux"}), "ephemeral": runTest([]string{"ephemeral"}), "deferred": runTest([]string{"deferred"}), "e2e": runE2E(nil), "port": runRun([]string{"--port", "8080"}), "unknown-build": runBuild([]string{"--bogus"})} {
		if code == 0 {
			t.Errorf("%s passed", name)
		}
	}
}
func TestAtomicGzip(t *testing.T) {
	dir := t.TempDir()
	src := filepath.Join(dir, "input.gz")
	dst := filepath.Join(dir, "image")
	var b bytes.Buffer
	w := gzip.NewWriter(&b)
	w.Write([]byte("image"))
	w.Close()
	if err := os.WriteFile(src, b.Bytes(), 0600); err != nil {
		t.Fatal(err)
	}
	if err := decompressGzip(src, dst); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(src, b.Bytes()[:b.Len()-4], 0600); err != nil {
		t.Fatal(err)
	}
	if err := decompressGzip(src, dst); err == nil {
		t.Fatal("truncated gzip passed")
	}
	got, err := os.ReadFile(dst)
	if err != nil || string(got) != "image" {
		t.Fatalf("existing destination altered: %q %v", got, err)
	}
}

func TestPublishRuntimeRejectsSymlink(t *testing.T) {
	dir := t.TempDir()
	src := filepath.Join(dir, "source")
	if err := os.Mkdir(src, 0700); err != nil {
		t.Fatal(err)
	}
	if err := os.Symlink(dir, filepath.Join(src, "bin")); err != nil {
		t.Skip(err)
	}
	if err := publishRuntime(src, filepath.Join(dir, "dest")); err == nil {
		t.Fatal("symlink directory accepted")
	}
}
