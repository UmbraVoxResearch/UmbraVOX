// SPDX-License-Identifier: Apache-2.0
package vmctl

import (
	"context"
	"errors"
	"os"
	"path/filepath"
	"testing"
)

func TestGuestStatus(t *testing.T) {
	for _, tc := range []struct {
		name, contents string
		missing, bad   bool
		want           int
	}{
		{name: "pass", contents: "0\n"}, {name: "fail", contents: "7\n", want: 7},
		{name: "missing", missing: true, bad: true}, {name: "empty", bad: true},
		{name: "negative", contents: "-1", bad: true}, {name: "overflow", contents: "256", bad: true},
		{name: "multiple", contents: "0\n1", bad: true}, {name: "invalid", contents: "PASS", bad: true},
		{name: "huge", contents: "9999999999999999999999", bad: true},
	} {
		t.Run(tc.name, func(t *testing.T) {
			p := filepath.Join(t.TempDir(), "status")
			if !tc.missing {
				if err := os.WriteFile(p, []byte(tc.contents), 0600); err != nil {
					t.Fatal(err)
				}
			}
			got, err := ReadGuestStatus(context.Background(), p, nil)
			if (err != nil) != tc.bad || (!tc.bad && got != tc.want) {
				t.Fatalf("got %d, %v", got, err)
			}
		})
	}
}
func TestGuestStatusInterruptedAndStale(t *testing.T) {
	p := filepath.Join(t.TempDir(), "status")
	if err := os.WriteFile(p, []byte("0\n"), 0600); err != nil {
		t.Fatal(err)
	}
	ctx, cancel := context.WithCancel(context.Background())
	cancel()
	if _, err := ReadGuestStatus(ctx, p, nil); err == nil {
		t.Fatal("cancelled VM passed")
	}
	if _, err := ReadGuestStatus(context.Background(), p, errors.New("crash")); err == nil {
		t.Fatal("crashed VM passed")
	}
	if err := ClearGuestStatus(p); err != nil {
		t.Fatal(err)
	}
	if _, err := ReadGuestStatus(context.Background(), p, nil); err == nil {
		t.Fatal("stale status passed")
	}
	if err := ClearGuestStatus(p); err != nil {
		t.Fatal(err)
	}
}

func TestGuestStatusRejectsSymlinkAndOversize(t *testing.T) {
	dir := t.TempDir()
	target := filepath.Join(dir, "target")
	path := filepath.Join(dir, "status")
	if err := os.WriteFile(target, []byte("0\n"), 0600); err != nil {
		t.Fatal(err)
	}
	if err := os.Symlink(target, path); err != nil {
		t.Skip(err)
	}
	if _, err := ReadGuestStatus(context.Background(), path, nil); err == nil {
		t.Fatal("symlink accepted")
	}
	if err := os.Remove(path); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(path, []byte("00000000000000000000000"), 0600); err != nil {
		t.Fatal(err)
	}
	if _, err := ReadGuestStatus(context.Background(), path, nil); err == nil {
		t.Fatal("oversize accepted")
	}
}
