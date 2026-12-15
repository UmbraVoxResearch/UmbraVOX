// SPDX-License-Identifier: Apache-2.0
package main

import (
	"crypto/sha256"
	"encoding/hex"
	"os"
	"path/filepath"
	"strings"
	"testing"
)

func fiatTree(t *testing.T, files map[string]string, sums string) string {
	t.Helper()
	root := t.TempDir()
	dir := filepath.Join(root, fiatDir)
	if err := os.MkdirAll(dir, 0o755); err != nil {
		t.Fatal(err)
	}
	for n, c := range files {
		if err := os.WriteFile(filepath.Join(dir, n), []byte(c), 0o644); err != nil {
			t.Fatal(err)
		}
	}
	if sums != "" {
		if err := os.WriteFile(filepath.Join(root, fiatSums), []byte(sums), 0o644); err != nil {
			t.Fatal(err)
		}
	}
	return root
}

func sumLine(name, content string) string {
	h := sha256.Sum256([]byte(content))
	return hex.EncodeToString(h[:]) + "  " + name + "\n"
}

func TestFiatVendorPinnedPasses(t *testing.T) {
	root := fiatTree(t, map[string]string{"curve25519_64.c": "int x;\n"}, sumLine("curve25519_64.c", "int x;\n"))
	rows := []provRow{{Path: "csrc/fiat/curve25519_64.c", Origin: "fiat", Line: 1}}
	p, err := fiatVendorProblems(root, rows)
	if err != nil || len(p) != 0 {
		t.Fatalf("want no problem, got %v %v", p, err)
	}
}

func TestFiatVendorFailsClosed(t *testing.T) {
	cases := []struct {
		name, want string
		files      map[string]string
		sums       string
		rows       []provRow
	}{
		{"edited file", "not the pinned", map[string]string{"curve25519_64.c": "int y;\n"}, sumLine("curve25519_64.c", "int x;\n"), nil},
		{"unpinned C file", "is not pinned", map[string]string{"curve25519_64.c": "int x;\n", "extra.c": "int z;\n"}, sumLine("curve25519_64.c", "int x;\n"), nil},
		{"missing sums", "is missing", map[string]string{"curve25519_64.c": "int x;\n"}, "", nil},
		{"listed file absent", "cannot be read", map[string]string{}, sumLine("curve25519_64.c", "int x;\n"), nil},
		{"malformed sums", "malformed", map[string]string{}, "nonsense\n", nil},
		{"fiat row elsewhere", "not under", map[string]string{"a.c": "1"}, sumLine("a.c", "1"), []provRow{{Path: "csrc/hacl/x.c", Origin: "fiat", Line: 3}}},
	}
	for _, c := range cases {
		root := fiatTree(t, c.files, c.sums)
		p, err := fiatVendorProblems(root, c.rows)
		if err != nil {
			t.Fatalf("%s: %v", c.name, err)
		}
		if !strings.Contains(strings.Join(p, "\n"), c.want) {
			t.Errorf("%s: want a problem containing %q, got %v", c.name, c.want, p)
		}
	}
}
