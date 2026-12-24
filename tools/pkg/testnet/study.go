// SPDX-License-Identifier: Apache-2.0

package testnet

// The agent usability run (owner decisions D22-11, D22-44): the requests an
// agent makes of a client of the `study` scenario, through files. A request
// is <dir>/<queue>/<id>.req (the action and its arguments, NUL-separated),
// its answer <id>.resp ("OK" or "ERR" on the first line). Only the actions
// below exist; none runs a command the caller wrote.

import (
	"encoding/base64"
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"regexp"
	"strconv"
	"strings"
	"time"
	"unicode"
)

// StudyLab is the queue of the actions on the network itself.
const StudyLab = "lab"

// StudyAlive is the server's heartbeat file and StudyStop the file that ends
// the run, both in the request directory (scripts/dev/study.sh).
const (
	StudyAlive = "alive"
	StudyStop  = "stop"
)

// StudyStation is one client of the study.
type StudyStation struct {
	Term *Term
	// Guest runs a script on the client's VM and returns its output; an
	// exit status other than 0 is an error.
	Guest func(script string) (string, error)
	// Exited returns the client program's exit status, or "" while it runs.
	Exited func() string
	// Partner allows the moderator's actions on a partner station.
	Partner bool
	Persona string // the partner identity that runs now
	shown   string // the screen text last shown, the base of "wait"
}

// StudyServer answers the requests of a run.
type StudyServer struct {
	Dir      string // the request directory
	LogDir   string // <LogDir>/<queue>/session.log
	Stations map[string]*StudyStation
	// Lab runs an action on the network ("cut", "uncut").
	Lab func(action string) error
	// Settle is how long the output must be quiet before a screen is read
	// (zero: one second).
	Settle time.Duration
}

var studyKeys = map[string]string{
	"enter": KeyEnter, "esc": KeyEsc, "tab": KeyTab, "shift-tab": "\x1b[Z", "space": " ",
	"up": KeyUp, "down": KeyDown, "left": KeyLeft, "right": KeyRight,
	"backspace": "\x7f", "delete": "\x1b[3~", "home": "\x1b[H", "end": "\x1b[F",
	"pgup": "\x1b[5~", "pgdn": "\x1b[6~",
	"f1": "\x1bOP", "f2": KeyF2, "f3": KeyF3, "f4": KeyF4, "f5": KeyF5,
	"f6": "\x1b[17~", "f7": "\x1b[18~", "f8": "\x1b[19~", "f9": "\x1b[20~", "f10": "\x1b[21~",
}

// StudyKey is what a terminal sends for a key name: the names above and
// ctrl-a to ctrl-z, in any case.
func StudyKey(name string) (string, error) {
	n := strings.ToLower(name)
	if k, ok := studyKeys[n]; ok {
		return k, nil
	}
	if l, ok := strings.CutPrefix(n, "ctrl-"); ok && len(l) == 1 && l[0] >= 'a' && l[0] <= 'z' {
		return string(rune(l[0] - 'a' + 1)), nil
	}
	return "", fmt.Errorf("unknown key %q", name)
}

type studyAction struct {
	min, max int // arguments
	run      func(s *StudyServer, st *StudyStation, args []string) (string, error)
}

var studyActions map[string]studyAction

func init() {
	studyActions = map[string]studyAction{
		"screen":          {0, 0, (*StudyServer).actScreen},
		"type":            {1, 1, (*StudyServer).actType},
		"key":             {1, 40, (*StudyServer).actKey},
		"paste":           {1, 1, (*StudyServer).actPaste},
		"paste-file":      {1, 1, (*StudyServer).actPasteFile},
		"paste-clipboard": {0, 0, (*StudyServer).actPasteClipboard},
		"clipboard":       {0, 0, (*StudyServer).actClipboard},
		"click":           {2, 2, (*StudyServer).actClick},
		"wait":            {1, 1, (*StudyServer).actWait},
		"relaunch":        {0, 0, (*StudyServer).actRelaunch},
		"resize":          {2, 2, (*StudyServer).actResize},
		"ls":              {1, 1, (*StudyServer).actLs},
		"cat":             {1, 1, (*StudyServer).actCat},
		"put":             {2, 2, (*StudyServer).actPut},
		"copy":            {2, 2, (*StudyServer).actCopy},
		"persona":         {1, 1, (*StudyServer).actPersona},
		"net":             {1, 1, (*StudyServer).actNet},
	}
}

// ParseStudyRequest splits a request file into its action and arguments.
func ParseStudyRequest(data []byte) (string, []string, error) {
	f := strings.Split(strings.TrimSuffix(string(data), "\x00"), "\x00")
	if f[0] == "" {
		return "", nil, errors.New("empty request")
	}
	return f[0], f[1:], nil
}

// Handle answers one request of a queue.
func (s *StudyServer) Handle(queue, action string, args []string) (string, error) {
	if queue == StudyLab {
		return s.lab(action, args)
	}
	st, ok := s.Stations[queue]
	if !ok {
		return "", fmt.Errorf("unknown client %q", queue)
	}
	a, ok := studyActions[action]
	if !ok {
		return "", fmt.Errorf("unknown action %q", action)
	}
	if len(args) < a.min || len(args) > a.max {
		return "", fmt.Errorf("%s takes %d to %d arguments, got %d", action, a.min, a.max, len(args))
	}
	return a.run(s, st, args)
}

func (s *StudyServer) lab(action string, args []string) (string, error) {
	if len(args) != 0 || action != "cut" && action != "uncut" {
		return "", fmt.Errorf("unknown lab action %q (cut, uncut, stop)", action)
	}
	return action + " done", s.Lab(action)
}

// look waits until the output is quiet (at most max) and renders.
func (s *StudyServer) look(st *StudyStation, max time.Duration) string {
	quiet := s.Settle
	if quiet == 0 {
		quiet = time.Second
	}
	st.Term.Settle(quiet, max)
	return render(st)
}

func render(st *StudyStation) string {
	v := st.Term.Screen.View()
	st.shown = v.Text
	app := "running"
	if st.Exited != nil && st.Exited() != "" {
		app = "exited with status " + st.Exited() + " (relaunch starts it again)"
	}
	cursor := fmt.Sprintf("row %d col %d", v.CursorRow, v.CursorCol)
	if v.CursorHidden {
		cursor += " (hidden)"
	}
	var b strings.Builder
	fmt.Fprintf(&b, "screen %dx%d (cols x rows; empty rows left out)  cursor %s  app: %s\n", v.Cols, v.Rows, cursor, app)
	for i, l := range strings.Split(v.Text, "\n") {
		if strings.TrimSpace(l) != "" {
			fmt.Fprintf(&b, "%3d|%s\n", i+1, l)
		}
	}
	for _, h := range v.Highlights {
		fmt.Fprintf(&b, "highlighted: row %d col %d %q\n", h.Row, h.Col, h.Text)
	}
	return b.String()
}

func (s *StudyServer) actScreen(st *StudyStation, _ []string) (string, error) { return render(st), nil }

// typedTimeout: the client redraws for every character it takes.
func typedTimeout(n int) time.Duration { return time.Duration(3*n+30) * time.Second }

func plainText(s string, lines bool) error {
	for _, r := range s {
		if unicode.IsControl(r) && !(lines && (r == '\n' || r == '\r' || r == '\t')) {
			return fmt.Errorf("control character %U: press keys with the key action", r)
		}
	}
	return nil
}

func (s *StudyServer) actType(st *StudyStation, args []string) (string, error) {
	if err := plainText(args[0], false); err != nil {
		return "", err
	}
	if err := st.Term.TypeText(args[0]); err != nil {
		return "", err
	}
	return s.look(st, typedTimeout(len(args[0]))), nil
}

// actKey presses the keys in order; an unknown name presses none.
func (s *StudyServer) actKey(st *StudyStation, args []string) (string, error) {
	keys := make([]string, len(args))
	for i, name := range args {
		k, err := StudyKey(name)
		if err != nil {
			return "", err
		}
		keys[i] = k
	}
	if err := st.Term.Type(keys...); err != nil {
		return "", err
	}
	return s.look(st, 60*time.Second), nil
}

func (s *StudyServer) paste(st *StudyStation, text string) (string, error) {
	if err := plainText(text, true); err != nil {
		return "", err
	}
	text = strings.ReplaceAll(strings.ReplaceAll(text, "\r\n", "\r"), "\n", "\r")
	if err := st.Term.Paste(text); err != nil {
		return "", err
	}
	return s.look(st, typedTimeout(len(text))), nil
}

func (s *StudyServer) actPaste(st *StudyStation, args []string) (string, error) {
	return s.paste(st, args[0])
}

// actPasteFile: the user selects a file's text and pastes it.
func (s *StudyServer) actPasteFile(st *StudyStation, args []string) (string, error) {
	data, err := readFile(st, args[0])
	if err != nil {
		return "", err
	}
	return s.paste(st, strings.TrimRight(string(data), "\n"))
}

var osc52 = regexp.MustCompile("\x1b\\]52;c;([A-Za-z0-9+/=]*)\x07")

// Clipboard is what the client last sent to its terminal's clipboard.
func Clipboard(raw string) (string, error) {
	m := osc52.FindAllStringSubmatch(raw, -1)
	if m == nil {
		return "", errors.New("the clipboard is empty")
	}
	b, err := base64.StdEncoding.DecodeString(m[len(m)-1][1])
	return string(b), err
}

func (s *StudyServer) actClipboard(st *StudyStation, _ []string) (string, error) {
	return Clipboard(st.Term.Screen.Raw())
}

func (s *StudyServer) actPasteClipboard(st *StudyStation, _ []string) (string, error) {
	text, err := Clipboard(st.Term.Screen.Raw())
	if err != nil {
		return "", err
	}
	return s.paste(st, text)
}

func numbers(args []string, low, high []int) ([]int, error) {
	out := make([]int, len(args))
	for i, a := range args {
		n, err := strconv.Atoi(a)
		if err != nil || n < low[i] || n > high[i] {
			return nil, fmt.Errorf("%q is not a number from %d to %d", a, low[i], high[i])
		}
		out[i] = n
	}
	return out, nil
}

func (s *StudyServer) actClick(st *StudyStation, args []string) (string, error) {
	v := st.Term.Screen.View()
	n, err := numbers(args, []int{1, 1}, []int{v.Cols, v.Rows})
	if err != nil {
		return "", err
	}
	if err := st.Term.ClickAt(n[0], n[1]); err != nil {
		return "", err
	}
	return s.look(st, 60*time.Second), nil
}

// actWait returns when the screen differs from the one last shown.
func (s *StudyServer) actWait(st *StudyStation, args []string) (string, error) {
	n, err := numbers(args, []int{1}, []int{600})
	if err != nil {
		return "", err
	}
	base := st.shown
	err = st.Term.WaitFor("a change", time.Duration(n[0])*time.Second,
		func(screen string) bool { return screen != base })
	if errors.Is(err, ErrTimeout) {
		return "no change\n" + render(st), nil
	}
	if err != nil {
		return "", err
	}
	return "changed\n" + s.look(st, 10*time.Second), nil
}

func sizeScript(rows, cols int) string {
	return fmt.Sprintf("stty -F /dev/hvc0 rows %d cols %d", rows, cols)
}

// actRelaunch quits the client, if it runs, and starts it again in the
// window's size.
func (s *StudyServer) actRelaunch(st *StudyStation, _ []string) (string, error) {
	v := st.Term.Screen.View()
	st.Term.Screen.Reset()
	script := "app_stop\nrm -f /output/app-exit\napp_start\nsleep 1\n" + sizeScript(v.Rows, v.Cols)
	if _, err := st.Guest(script); err != nil {
		return "", err
	}
	return s.look(st, 60*time.Second), nil
}

func (s *StudyServer) actResize(st *StudyStation, args []string) (string, error) {
	n, err := numbers(args, []int{40, 10}, []int{300, 100})
	if err != nil {
		return "", err
	}
	st.Term.Screen.Resize(n[1], n[0])
	if _, err := st.Guest(sizeScript(n[1], n[0])); err != nil {
		return "", err
	}
	return s.look(st, 60*time.Second), nil
}

// studyFolders are the two places of a client that files are exchanged in:
// the user's home and where the client saves what it shares.
var studyFolders = map[string]string{"home": "/root", "shared": "/work/data/shared"}

var studyFile = regexp.MustCompile(`^[A-Za-z0-9][A-Za-z0-9._-]{0,127}$`)

// studyPath maps "folder/name" to a path in the client's VM.
func studyPath(p string) (path, name string, err error) {
	folder, name, _ := strings.Cut(p, "/")
	dir, ok := studyFolders[folder]
	if !ok || !studyFile.MatchString(name) {
		return "", "", fmt.Errorf("%q is not home/<name> or shared/<name>", p)
	}
	return dir + "/" + name, name, nil
}

func readFile(st *StudyStation, p string) ([]byte, error) {
	path, _, err := studyPath(p)
	if err != nil {
		return nil, err
	}
	out, err := st.Guest("base64 -w0 " + ShellQuote(path))
	if err != nil {
		return nil, err
	}
	return base64.StdEncoding.DecodeString(strings.TrimSpace(out))
}

func writeFile(st *StudyStation, path string, data []byte) error {
	_, err := st.Guest(StudyWriteScript(path, data))
	return err
}

// StudyWriteScript writes data to path in a client's VM.
func StudyWriteScript(path string, data []byte) string {
	return "printf %s " + ShellQuote(base64.StdEncoding.EncodeToString(data)) +
		" | base64 -d > " + ShellQuote(path)
}

func (s *StudyServer) actLs(st *StudyStation, args []string) (string, error) {
	dir, ok := studyFolders[args[0]]
	if !ok {
		return "", fmt.Errorf("%q is not home or shared", args[0])
	}
	return st.Guest(fmt.Sprintf("if [ -d %[1]s ]; then ls -1 %[1]s; fi", dir))
}

func (s *StudyServer) actCat(st *StudyStation, args []string) (string, error) {
	data, err := readFile(st, args[0])
	return string(data), err
}

func (s *StudyServer) actPut(st *StudyStation, args []string) (string, error) {
	path, _, err := studyPath(args[0])
	if err != nil {
		return "", err
	}
	return "written", writeFile(st, path, []byte(args[1]+"\n"))
}

// actCopy hands a file to another client's home: the out-of-band channel.
func (s *StudyServer) actCopy(st *StudyStation, args []string) (string, error) {
	to, ok := s.Stations[args[1]]
	if !ok {
		return "", fmt.Errorf("unknown client %q", args[1])
	}
	_, name, err := studyPath(args[0])
	if err != nil {
		return "", err
	}
	data, err := readFile(st, args[0])
	if err != nil {
		return "", err
	}
	return "copied to " + args[1] + " home/" + name, writeFile(to, studyFolders["home"]+"/"+name, data)
}

var personaName = regexp.MustCompile(`^[a-z][a-z0-9]{0,15}$`)

// StudyPersonaScript stops the partner's client, puts the identity from
// away and brings in to's: a new one starts with from's configuration only.
// app_stop comes before set -e: its last pkill finds nothing to kill.
func StudyPersonaScript(from, to string) string {
	return fmt.Sprintf(`app_stop
set -e
mkdir -p /work/personas
rm -rf /work/personas/%[1]s
cp -a /work/data /work/personas/%[1]s
find /work/data -mindepth 1 -delete
if [ -d /work/personas/%[2]s ]; then
	cp -a /work/personas/%[2]s/. /work/data/
else
	cp -a /work/personas/%[1]s/config /work/data/
fi
rm -f /output/app-exit
app_start`, from, to)
}

func (s *StudyServer) actPersona(st *StudyStation, args []string) (string, error) {
	to := args[0]
	if !st.Partner || !personaName.MatchString(to) || to == st.Persona {
		return "", fmt.Errorf("persona: a partner station and another lower-case name (now %q)", st.Persona)
	}
	st.Term.Screen.Reset()
	if _, err := st.Guest(StudyPersonaScript(st.Persona, to)); err != nil {
		return "", err
	}
	st.Persona = to
	return s.look(st, 60*time.Second), nil
}

func (s *StudyServer) actNet(st *StudyStation, args []string) (string, error) {
	if !st.Partner || args[0] != "up" && args[0] != "down" {
		return "", errors.New("net up|down, on a partner station")
	}
	script := `i=$(ls /sys/class/net | grep -v '^lo$' | head -1); ip link set "$i" ` + args[0]
	if args[0] == "up" {
		script += ` && ip route replace default via $(ip -4 -o addr show "$i" |` +
			` awk '{split($4,a,"."); print a[1]"."a[2]"."a[3]".1"; exit}')`
	}
	if _, err := st.Guest(script); err != nil {
		return "", err
	}
	return "network " + args[0], nil
}

// queues are the request directories of the server.
func (s *StudyServer) queues() []string {
	q := []string{StudyLab}
	for n := range s.Stations {
		q = append(q, n)
	}
	return q
}

// Serve answers requests, one at a time per queue, until the stop file, the
// deadline or a failed check. It returns why it ended.
func (s *StudyServer) Serve(deadline time.Time, check func() error) (string, error) {
	for _, q := range s.queues() {
		for _, d := range []string{filepath.Join(s.Dir, q), filepath.Join(s.LogDir, q)} {
			if err := os.MkdirAll(d, 0o755); err != nil {
				return "", err
			}
		}
	}
	done, ended := make(chan struct{}), make(chan struct{})
	for _, q := range s.queues() {
		go func() {
			s.serveQueue(q, done)
			ended <- struct{}{}
		}()
	}
	why, err := s.watch(deadline, check)
	_ = os.Remove(filepath.Join(s.Dir, StudyAlive))
	close(done)
	for range s.queues() {
		<-ended
	}
	return why, err
}

// watch keeps the heartbeat until the run is over.
func (s *StudyServer) watch(deadline time.Time, check func() error) (string, error) {
	for {
		beat := []byte(time.Now().Format(time.RFC3339))
		if err := os.WriteFile(filepath.Join(s.Dir, StudyAlive), beat, 0o644); err != nil {
			return "", err
		}
		if _, err := os.Stat(filepath.Join(s.Dir, StudyStop)); err == nil {
			return "stop file", nil
		}
		if time.Now().After(deadline) {
			return "deadline", nil
		}
		if err := check(); err != nil {
			return "", err
		}
		time.Sleep(500 * time.Millisecond)
	}
}

func (s *StudyServer) serveQueue(q string, done <-chan struct{}) {
	for {
		select {
		case <-done:
			return
		case <-time.After(100 * time.Millisecond):
		}
		reqs, _ := filepath.Glob(filepath.Join(s.Dir, q, "*.req")) // sorted
		if len(reqs) > 0 {
			s.answer(q, reqs[0])
		}
	}
}

// answer handles one request file, logs it and writes the response.
func (s *StudyServer) answer(q, req string) {
	data, err := os.ReadFile(req)
	_ = os.Remove(req)
	var action, body string
	var args []string
	if err == nil {
		action, args, err = ParseStudyRequest(data)
	}
	s.record(q, fmt.Sprintf("request %q %q", action, args))
	if err == nil {
		body, err = s.Handle(q, action, args)
	}
	resp := "OK\n" + body
	if err != nil {
		resp = "ERR\n" + err.Error() + "\n"
	}
	s.record(q, "answer "+resp)
	base := strings.TrimSuffix(req, ".req")
	if err := os.WriteFile(base+".tmp2", []byte(resp), 0o644); err == nil {
		_ = os.Rename(base+".tmp2", base+".resp")
	}
}

// record appends to the queue's session log (the evidence of the run).
func (s *StudyServer) record(q, entry string) {
	f, err := os.OpenFile(filepath.Join(s.LogDir, q, "session.log"), os.O_APPEND|os.O_CREATE|os.O_WRONLY, 0o644)
	if err != nil {
		return
	}
	defer f.Close()
	fmt.Fprintf(f, "%s %s\n", time.Now().Format(time.RFC3339Nano), strings.TrimRight(entry, "\n"))
}
