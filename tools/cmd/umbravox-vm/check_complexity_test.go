// SPDX-License-Identifier: Apache-2.0
package main

import (
	"os"
	"path/filepath"
	"strings"
	"testing"
)

const fakeFinding = "12 main run /x/main.go:35:1"

// fakeGocyclo puts a gocyclo with the given shell body alone on PATH.
func fakeGocyclo(t *testing.T, body string) {
	t.Helper()
	dir := t.TempDir()
	if body != "" {
		script := "#!/bin/sh\n" + body + "\n"
		if err := os.WriteFile(filepath.Join(dir, "gocyclo"), []byte(script), 0o755); err != nil {
			t.Fatal(err)
		}
	}
	t.Setenv("PATH", dir)
}

func TestGocycloFindings(t *testing.T) {
	fakeGocyclo(t, `[ "$1 $2 $3" = "-over 8 /d" ] || exit 9
printf '`+fakeFinding+`\n9 dist (*T[K, V]).f /x/a.go:1:1\n'; exit 1`)
	got, err := gocycloFindings("/d")
	if err != nil || len(got) != 2 || got[0] != fakeFinding {
		t.Fatalf("got %q, %v", got, err)
	}
	fakeGocyclo(t, "exit 0")
	if got, err := gocycloFindings("/d"); err != nil || len(got) != 0 {
		t.Fatalf("clean: got %q, %v", got, err)
	}
}

// Nothing but a clean answer or a list with exit 1 is an answer.
func TestGocycloFailsClosed(t *testing.T) {
	for name, c := range map[string]struct{ body, want string }{
		"missing":                 {"", "not on PATH"},
		"usage":                   {"exit 2", "gocyclo failed"},
		"parse error":             {"echo 'gocyclo: a.go:1:1: expected package' >&2; exit 1", "expected package"},
		"unreadable path":         {"echo 'gocyclo: could not get file info' >&2; exit 0", "could not get file info"},
		"error beside findings":   {"echo '" + fakeFinding + "'; echo oops >&2; exit 1", "oops"},
		"exit 1 without findings": {"exit 1", "gocyclo failed"},
		"exit 0 with findings":    {"echo '" + fakeFinding + "'", "exited 0"},
		"other status":            {"echo '" + fakeFinding + "'; exit 3", "gocyclo failed"},
		"not a finding":           {"echo 'Average: 3'; exit 1", "unexpected gocyclo output"},
		"killed":                  {"kill -9 $$", "gocyclo failed"},
	} {
		t.Run(name, func(t *testing.T) {
			fakeGocyclo(t, c.body)
			if _, err := gocycloFindings("/d"); err == nil || !strings.Contains(err.Error(), c.want) {
				t.Errorf("error %v, want one holding %q", err, c.want)
			}
			var ok bool
			out := captureOutput(t, func() { ok = goComplexity(goDir(t, "package a\n")) })
			if ok || !strings.Contains(out, "Go complexity cannot be checked") {
				t.Errorf("ok=%v, output %q", ok, out)
			}
		})
	}
}

// goDir is a tree of one Go file.
func goDir(t *testing.T, source string) string {
	t.Helper()
	dir := t.TempDir()
	writeFiles(t, dir, map[string]string{"a.go": source})
	return dir
}

func TestGoComplexityVerdict(t *testing.T) {
	for _, c := range []struct {
		name, gocyclo string
		ok            bool
		want          []string
	}{
		{"finding", "echo '" + fakeFinding + "'; exit 1", false,
			[]string{"Go functions with complexity > 8:", fakeFinding}},
		{"clean", "exit 0", true, []string{"no function over 8"}},
	} {
		t.Run(c.name, func(t *testing.T) {
			fakeGocyclo(t, c.gocyclo)
			var ok bool
			out := captureOutput(t, func() { ok = goComplexity(goDir(t, "package a\n")) })
			if ok != c.ok {
				t.Errorf("ok=%v", ok)
			}
			wantAll(t, out, c.want)
		})
	}
}

// What gocyclo passes over without a word fails the check, although gocyclo
// itself answers clean.
func TestGoComplexityRefusesUncheckedCode(t *testing.T) {
	ignored := "package a\n\n//gocyclo:ignore\nfunc f() {}\n"
	for name, c := range map[string]struct {
		files map[string]string
		want  string
	}{
		"ignore comment":   {map[string]string{"a.go": ignored}, "//gocyclo:ignore is not allowed"},
		"ignore in a body": {map[string]string{"a.go": "package a\n\nfunc f() {\n\t//gocyclo:ignore\n}\n"}, "not allowed"},
		"testdata":         {map[string]string{"a.go": "package a\n", "p/testdata/b.go": "package b\n"}, "gocyclo skips"},
		"vendor":           {map[string]string{"vendor/b.go": "package b\n"}, "gocyclo skips"},
		"underscore":       {map[string]string{"_old/b.go": "package b\n"}, "gocyclo skips"},
		"dot":              {map[string]string{".old/b.go": "package b\n"}, "gocyclo skips"},
		"not Go":           {map[string]string{"a.go": "not go"}, "cannot be checked"},
		"no Go file":       {map[string]string{"a.txt": "x"}, "no .go file"},
	} {
		t.Run(name, func(t *testing.T) {
			dir := t.TempDir()
			writeFiles(t, dir, c.files)
			refused(t, dir, c.want)
		})
	}
}

func TestGoComplexityRefusesUnreadableCode(t *testing.T) {
	for name, c := range map[string]struct {
		spoil func(dir string) error
		want  string
	}{
		"linked directory": {func(d string) error { return os.Symlink(os.TempDir(), filepath.Join(d, "l")) }, "symbolic link"},
		"dangling link":    {func(d string) error { return os.Symlink("/nonexistent", filepath.Join(d, "l.go")) }, "symbolic link"},
		"closed directory": {func(d string) error { return os.Mkdir(filepath.Join(d, "p"), 0) }, "permission denied"},
		"closed file":      {func(d string) error { return os.WriteFile(filepath.Join(d, "b.go"), nil, 0) }, "permission denied"},
	} {
		t.Run(name, func(t *testing.T) {
			if os.Geteuid() == 0 && c.want == "permission denied" {
				t.Skip("root reads everything")
			}
			dir := goDir(t, "package a\n")
			if err := c.spoil(dir); err != nil {
				t.Fatal(err)
			}
			refused(t, dir, c.want)
		})
	}
}

func refused(t *testing.T, dir, want string) {
	t.Helper()
	fakeGocyclo(t, "exit 0")
	var ok bool
	out := captureOutput(t, func() { ok = goComplexity(dir) })
	if ok || !strings.Contains(out, want) {
		t.Errorf("ok=%v, output %q, want %q", ok, out, want)
	}
}

func wantAll(t *testing.T, out string, want []string) {
	t.Helper()
	for _, w := range want {
		if !strings.Contains(out, w) {
			t.Errorf("output lacks %q: %s", w, out)
		}
	}
}

// hostFixture is a tree with one generated C file and one long shell function;
// gocyclo is faked, bash and the tools the scripts call stay on PATH.
func hostFixture(t *testing.T, cSource, gocyclo string) string {
	t.Helper()
	root := t.TempDir()
	writeFiles(t, root, map[string]string{
		"tools/a.go":         "package a\n",
		"csrc/generated/a.c": cSource,
		"scripts/long.sh":    "long() {\n" + strings.Repeat(":\n", 101) + "}\n",
	})
	path := os.Getenv("PATH")
	fakeGocyclo(t, gocyclo)
	t.Setenv("PATH", os.Getenv("PATH")+string(os.PathListSeparator)+path)
	return root
}

func TestHostComplexity(t *testing.T) {
	for _, c := range []struct {
		name, cSource, gocyclo string
		code                   int
		want, absent           []string
	}{
		{"clean", "int x;\n", "exit 0", 0,
			[]string{"Generated C: no branches", "Shell functions > 100 lines", "long() (101 lines)", "Complexity: passed\n"}, nil},
		{"branch", "if (x) y();\nif(z) w();\n", "exit 0", 1,
			[]string{"Generated C contains branches", "a.c: 2 branch(es)"}, []string{"Complexity: passed", "Shell functions"}},
		{"go finding", "int x;\n", "echo '" + fakeFinding + "'; exit 1", 1,
			[]string{fakeFinding}, []string{"Generated C", "Complexity: passed"}},
		{"go broken", "int x;\n", "exit 2", 1,
			[]string{"Go complexity cannot be checked"}, []string{"Complexity: passed"}},
	} {
		t.Run(c.name, func(t *testing.T) {
			root := hostFixture(t, c.cSource, c.gocyclo)
			var code int
			out := captureOutput(t, func() { code = hostComplexity(root) })
			if code != c.code {
				t.Errorf("exit %d, want %d: %s", code, c.code, out)
			}
			wantAll(t, out, c.want)
			for _, w := range c.absent {
				if strings.Contains(out, w) {
					t.Errorf("output holds %q: %s", w, out)
				}
			}
		})
	}
}
