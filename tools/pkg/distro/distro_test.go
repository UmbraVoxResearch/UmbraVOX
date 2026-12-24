// SPDX-License-Identifier: Apache-2.0

package distro

import (
	"crypto/sha512"
	"encoding/hex"
	"net/http"
	"net/http/httptest"
	"os"
	"os/exec"
	"path/filepath"
	"slices"
	"strings"
	"testing"
)

func sum(b string) string {
	h := sha512.Sum512([]byte(b))
	return hex.EncodeToString(h[:])
}

func TestPin(t *testing.T) {
	if len(ImageSHA) != 128 || !strings.HasPrefix(ImageURL, "https://cloud.debian.org/") ||
		strings.Contains(ImageURL, "/latest/") {
		t.Errorf("pin: %d %s", len(ImageSHA), ImageURL)
	}
}

// A download with another digest leaves nothing; a changed file on disk is
// refused, not fetched over; a good one is not fetched again.
func TestFetch(t *testing.T) {
	gets := 0
	srv := httptest.NewTLSServer(http.HandlerFunc(func(w http.ResponseWriter, _ *http.Request) {
		gets++
		_, _ = w.Write([]byte("image"))
	}))
	defer srv.Close()
	dest := filepath.Join(t.TempDir(), "d", "img")
	if _, err := fetch(srv.Client(), srv.URL, dest, sum("other")); err == nil {
		t.Error("a wrong digest passed")
	}
	if left, _ := filepath.Glob(dest + "*"); left != nil {
		t.Errorf("left %v", left)
	}
	for range 2 {
		if _, err := fetch(srv.Client(), srv.URL, dest, sum("image")); err != nil {
			t.Fatal(err)
		}
	}
	if gets != 2 {
		t.Errorf("%d requests", gets)
	}
	refusals(t, srv, dest, &gets)
}

func refusals(t *testing.T, srv *httptest.Server, dest string, gets *int) {
	t.Helper()
	if err := os.WriteFile(dest, []byte("changed"), 0o644); err != nil {
		t.Fatal(err)
	}
	if _, err := fetch(srv.Client(), srv.URL, dest, sum("image")); err == nil || *gets != 2 {
		t.Errorf("a changed image: %v, %d requests", err, *gets)
	}
	if _, err := fetch(srv.Client(), "http://example.invalid/x", dest, sum("image")); err == nil {
		t.Error("http accepted")
	}
}

func TestQEMUArgs(t *testing.T) {
	args := QEMUArgs("o.qcow2", "p.ext2", "l.sock", "t.sock")
	for _, pair := range [][2]string{{"-nic", "none"}, {"-cpu", "Nehalem"}} {
		i := slices.Index(args, pair[0])
		if i < 0 || args[i+1] != pair[1] {
			t.Errorf("no %v", pair)
		}
	}
	all := strings.Join(args, " ")
	if strings.Contains(all, "netdev") || !strings.Contains(all, "readonly=on,file=p.ext2") {
		t.Error(all)
	}
}

func TestFacts(t *testing.T) {
	f := Facts("echo DR x\r\n\x1b[?2004l\rDR kernel 6.1\r\nDR map /a b\r\nDR map /c\r\n")
	if len(f) != 2 || f["kernel"][0] != "6.1" || len(f["map"]) != 2 || f["map"][0] != "/a b" {
		t.Errorf("%v", f)
	}
}

func TestJudgments(t *testing.T) {
	maps := []string{"/h/p/lib/libc.so.6", "/h/p/lib/ld-linux-x86-64.so.2"}
	if CheckMaps(maps, "/h/p") != nil || CheckMaps(nil, "/h/p") == nil ||
		CheckMaps(append(maps, "/usr/lib/x86_64-linux-gnu/libz.so.1"), "/h/p") == nil ||
		CheckMaps(append(maps, "/h/px/lib.so"), "/h/p") == nil {
		t.Error("CheckMaps")
	}
}

func TestWrittenJudgment(t *testing.T) {
	ok := []string{"/h", "/h/.umbravox", "/h/.umbravox/identity.store"}
	if CheckWritten(ok, "/h") != nil || CheckWritten(ok[:2], "/h") == nil ||
		CheckWritten(append(ok, "/tmp/x"), "/h") == nil || CheckWritten(append(ok, "/h/.umbravoxx"), "/h") == nil {
		t.Error("CheckWritten")
	}
}

func TestGuestScript(t *testing.T) {
	if out, err := exec.Command("bash", "-n", "guest.sh").CombinedOutput(); err != nil || len(Script) == 0 {
		t.Errorf("%v %s", err, out)
	}
}
