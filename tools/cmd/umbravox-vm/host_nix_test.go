// SPDX-License-Identifier: Apache-2.0
package main

import (
	"os"
	"path/filepath"
	"testing"
)

// The host nix store is never touched (AGENTS.md): both commands that would
// run nix on the host refuse, and say what to do in a VM.
func TestSignalUpdateRefusesHostNix(t *testing.T) {
	ran := filepath.Join(t.TempDir(), "ran")
	fakeNix(t, ran, "nix-prefetch-url")
	var code int
	out := captureOutput(t, func() { code = vmSignalUpdate(t.TempDir()) })
	if code != 1 {
		t.Errorf("exit status %d", code)
	}
	wantAll(t, out, []string{"host nix store", "inside a VM", "nix/signal-server.json"})
	if _, err := os.Stat(ran); err == nil {
		t.Error("nix ran on the host")
	}
}

func TestKyberOracleIsNotBuiltOnTheHost(t *testing.T) {
	dir := t.TempDir()
	ran := filepath.Join(dir, "ran")
	fakeNix(t, ran, "nix-build")
	img := filepath.Join(dir, "kyber-oracle.raw")
	var ok bool
	out := captureOutput(t, func() { ok = cachedKyberOracle(img) })
	if ok {
		t.Error("a missing oracle image passed")
	}
	wantAll(t, out, []string{"host nix store", "builder VM", "vm-kyber-oracle.nix", img})
	if _, err := os.Stat(ran); err == nil {
		t.Error("nix ran on the host")
	}
	if err := os.WriteFile(img, []byte("image"), 0o644); err != nil {
		t.Fatal(err)
	}
	if !cachedKyberOracle(img) {
		t.Error("a cached oracle image refused")
	}
}

// fakeNix puts a tool alone on PATH that records that it ran.
func fakeNix(t *testing.T, ran, name string) {
	t.Helper()
	dir := t.TempDir()
	script := "#!/bin/sh\n: > '" + ran + "'\n"
	if err := os.WriteFile(filepath.Join(dir, name), []byte(script), 0o755); err != nil {
		t.Fatal(err)
	}
	t.Setenv("PATH", dir)
}
