// SPDX-License-Identifier: Apache-2.0

package testnet

import (
	"encoding/base64"
	"io"
	"net"
	"os"
	"os/exec"
	"path/filepath"
	"strings"
	"sync"
	"testing"
	"time"
)

// fakeStation is a station whose terminal is a pipe: what is typed is
// collected, and echoed to the screen.
func fakeStation(t *testing.T, guest func(string) (string, error)) (*StudyStation, func() string) {
	t.Helper()
	ours, theirs := net.Pipe()
	term := &Term{conn: ours, Screen: NewScreen(10, 40), closed: make(chan struct{})}
	var mu sync.Mutex
	var got strings.Builder
	go func() {
		buf := make([]byte, 256)
		for {
			n, err := theirs.Read(buf)
			mu.Lock()
			got.Write(buf[:n])
			mu.Unlock()
			_, _ = term.Screen.Write(buf[:n])
			if err == io.EOF || err != nil {
				return
			}
		}
	}()
	t.Cleanup(func() { _ = ours.Close(); _ = theirs.Close() })
	return &StudyStation{Term: term, Guest: guest}, func() string {
		time.Sleep(20 * time.Millisecond)
		mu.Lock()
		defer mu.Unlock()
		return got.String()
	}
}

func TestStudyKeys(t *testing.T) {
	for name, want := range map[string]string{
		"Enter": "\r", "esc": "\x1b", "Shift-Tab": "\x1b[Z", "F1": "\x1bOP", "f5": "\x1b[15~",
		"f10": "\x1b[21~", "Ctrl-X": "\x18", "ctrl-n": KeyCtrlN, "Backspace": "\x7f", "PgDn": "\x1b[6~",
	} {
		if got, err := StudyKey(name); err != nil || got != want {
			t.Errorf("%s: %q %v", name, got, err)
		}
	}
	for _, bad := range []string{"", "f11", "ctrl-1", "ctrl-", "a", "\x1b"} {
		if _, err := StudyKey(bad); err == nil {
			t.Errorf("%q accepted", bad)
		}
	}
}

func TestStudyRequest(t *testing.T) {
	a, args, err := ParseStudyRequest([]byte("paste\x00line one\nline two\x00"))
	if err != nil || a != "paste" || len(args) != 1 || args[0] != "line one\nline two" {
		t.Errorf("%q %q %v", a, args, err)
	}
	if _, _, err := ParseStudyRequest(nil); err == nil {
		t.Error("an empty request was accepted")
	}
}

func TestStudyRefusals(t *testing.T) {
	ran := 0
	st, typed := fakeStation(t, func(string) (string, error) { ran++; return "", nil })
	s := &StudyServer{Stations: map[string]*StudyStation{"p1": st}, Settle: time.Millisecond}
	for _, c := range [][]string{
		{"p1", "exec", "id"}, {"p1", "sh"}, {"p2", "screen"}, {"p1", "screen", "x"},
		{"p1", "type", "a\x1b[A"}, {"p1", "type", "a\n"}, {"p1", "paste", "a\x1b[201~b"},
		{"p1", "key", "enter", "nokey"}, {"p1", "click", "41", "1"}, {"p1", "wait", "0"},
		{"p1", "cat", "home/../etc/passwd"}, {"p1", "cat", "/etc/passwd"}, {"p1", "ls", "data"},
		{"p1", "put", "home/$(id)", "x"}, {"p1", "persona", "sam"}, {"p1", "net", "down"},
		{"p1", "resize", "80", "24; id"}, {"lab", "reboot"},
	} {
		if _, err := s.Handle(c[0], c[1], c[2:]); err == nil {
			t.Errorf("%q accepted", c)
		}
	}
	if got := typed(); got != "" || ran != 0 {
		t.Errorf("a refused request reached the client: %q, %d scripts", got, ran)
	}
}

func TestStudyScreenAndKeys(t *testing.T) {
	st, typed := fakeStation(t, nil)
	s := &StudyServer{Stations: map[string]*StudyStation{"p1": st}, Settle: time.Millisecond}
	_, _ = st.Term.Screen.Write([]byte("plain \x1b[7mchosen\x1b[0m \x1b[45mtab\x1b[0m\x1b[?25l"))
	out, err := s.Handle("p1", "screen", nil)
	for _, want := range []string{"40x10", "cursor row 1 col 17 (hidden)", "  1|plain chosen tab",
		`highlighted: row 1 col 7 "chosen"`, `highlighted: row 1 col 14 "tab"`} {
		if err != nil || !strings.Contains(out, want) {
			t.Errorf("screen lacks %q: %q %v", want, out, err)
		}
	}
	if again, _ := s.Handle("p1", "screen", nil); again != out {
		t.Error("reading the screen changed it")
	}
	if _, err := s.Handle("p1", "paste", []string{"a\nb"}); err != nil {
		t.Fatal(err)
	}
	if _, err := s.Handle("p1", "key", []string{"tab", "enter"}); err != nil {
		t.Fatal(err)
	}
	if got := typed(); got != PasteStart+"a\rb"+PasteEnd+"\t\r" {
		t.Errorf("sent %q", got)
	}
}

func TestStudyFilesAndClipboard(t *testing.T) {
	var scripts []string
	st, typed := fakeStation(t, func(s string) (string, error) {
		scripts = append(scripts, s)
		return base64.StdEncoding.EncodeToString([]byte("umbravox://card#abc\n")), nil
	})
	other := &StudyStation{Guest: st.Guest}
	s := &StudyServer{Stations: map[string]*StudyStation{"p1": st, "q1": other}, Settle: time.Millisecond}
	if _, err := s.Handle("p1", "copy", []string{"shared/card.txt", "q1"}); err != nil {
		t.Fatal(err)
	}
	if len(scripts) != 2 || !strings.Contains(scripts[1], "> '/root/card.txt'") {
		t.Errorf("copy ran %q", scripts)
	}
	if _, err := s.Handle("p1", "paste-file", []string{"home/from-dana.txt"}); err != nil {
		t.Fatal(err)
	}
	if got := typed(); got != PasteStart+"umbravox://card#abc"+PasteEnd {
		t.Errorf("sent %q", got)
	}
}

func TestStudyClipboardAndScripts(t *testing.T) {
	got, err := Clipboard("x\x1b]52;c;aGk=\ay")
	if err != nil || got != "hi" {
		t.Errorf("clipboard %q %v", got, err)
	}
	if _, err := Clipboard("nothing"); err == nil {
		t.Error("an empty clipboard passed")
	}
	for _, script := range []string{StudyPersonaScript("dana", "sam"), StudyWriteScript("/root/a", []byte("'"))} {
		if out, err := exec.Command("bash", "-n", "-c", script).CombinedOutput(); err != nil {
			t.Errorf("bash -n: %v %s", err, out)
		}
	}
}

func studySh(dir string, args ...string) (string, int) {
	cmd := exec.Command("bash", append([]string{"../../../scripts/dev/study.sh"}, args...)...)
	cmd.Env = append(os.Environ(), "STUDY_RPC_DIR="+dir, "STUDY_TIMEOUT=20")
	out, _ := cmd.CombinedOutput()
	return string(out), cmd.ProcessState.ExitCode()
}

// serving starts a server and returns where its result arrives.
func serving(t *testing.T, s *StudyServer) <-chan string {
	ended := make(chan string)
	go func() {
		why, err := s.Serve(time.Now().Add(time.Minute), func() error { return nil })
		if err != nil {
			why = err.Error()
		}
		ended <- why
	}()
	for i := 0; i < 100; i++ {
		if _, err := os.Stat(filepath.Join(s.Dir, StudyAlive)); err == nil {
			break
		}
		time.Sleep(50 * time.Millisecond)
	}
	return ended
}

func scriptAnswers(t *testing.T, dir string) {
	t.Helper()
	for _, c := range []struct {
		args []string
		rc   int
		want string
	}{
		{[]string{"p1", "type", "hello there"}, 0, "|hello there"},
		{[]string{"p1", "key", "nokey"}, 1, "unknown key"},
		{[]string{"p1", "exec", "id"}, 2, "unknown action"},
	} {
		if out, rc := studySh(dir, c.args...); rc != c.rc || !strings.Contains(out, c.want) {
			t.Errorf("%q: %d %q", c.args, rc, out)
		}
	}
}

// The script and the server agree, and the script refuses what is not an
// action and a lab that does not run.
func TestStudyRoundTrip(t *testing.T) {
	dir := t.TempDir()
	if out, rc := studySh(dir, "p1", "screen"); rc != 3 || !strings.Contains(out, "not running") {
		t.Errorf("no lab: %d %q", rc, out)
	}
	st, typed := fakeStation(t, nil)
	s := &StudyServer{Dir: dir, LogDir: t.TempDir(), Settle: time.Millisecond,
		Stations: map[string]*StudyStation{"p1": st}}
	ended := serving(t, s)
	scriptAnswers(t, dir)
	if _, rc := studySh(dir, "lab", "stop"); rc != 0 {
		t.Errorf("stop: %d", rc)
	}
	if why := <-ended; why != "stop file" || typed() != "hello there" {
		t.Errorf("ended: %s, typed %q", why, typed())
	}
	log, err := os.ReadFile(filepath.Join(s.LogDir, "p1", "session.log"))
	if err != nil || !strings.Contains(string(log), `request "type" ["hello there"]`) {
		t.Errorf("session log: %v %q", err, log)
	}
}
