// SPDX-License-Identifier: Apache-2.0

package testnet

import (
	"context"
	"errors"
	"fmt"
	"net"
	"os"
	"os/exec"
	"path/filepath"
	"strconv"
	"strings"
	"sync"
	"time"
)

// VM is one running QEMU process of a run.
type VM struct {
	Name  string
	Files VMFiles
	cmd   *exec.Cmd
	done  chan struct{}
	err   error
	mu    sync.Mutex
	seq   int
}

// StartVM launches qemu-system-x86_64 with args; its own stdout and stderr go
// to <output>/qemu.log. It returns at once; Exited reports the end.
func StartVM(ctx context.Context, name string, f VMFiles, args []string) (*VM, error) {
	logf, err := os.Create(filepath.Join(f.Output, "qemu.log"))
	if err != nil {
		return nil, err
	}
	cmd := exec.CommandContext(ctx, "qemu-system-x86_64", args...)
	cmd.Stdout, cmd.Stderr = logf, logf
	if err := cmd.Start(); err != nil {
		logf.Close()
		return nil, fmt.Errorf("start %s: %w", name, err)
	}
	vm := &VM{Name: name, Files: f, cmd: cmd, done: make(chan struct{})}
	go func() {
		vm.err = cmd.Wait()
		logf.Close()
		close(vm.done)
	}()
	return vm, nil
}

// Exited reports whether the QEMU process has ended.
func (vm *VM) Exited() bool {
	select {
	case <-vm.done:
		return true
	default:
		return false
	}
}

// WaitFile waits until the guest has written name in its output share. It
// fails when the deadline passes or the VM ends first.
func (vm *VM) WaitFile(name string, timeout time.Duration) error {
	deadline := time.Now().Add(timeout)
	p := filepath.Join(vm.Files.Output, name)
	for time.Now().Before(deadline) {
		if _, err := os.Stat(p); err == nil {
			return nil
		}
		if vm.Exited() {
			return fmt.Errorf("%s: VM ended before writing %s (%v)", vm.Name, name, vm.err)
		}
		time.Sleep(250 * time.Millisecond)
	}
	return fmt.Errorf("%s: no %s after %s", vm.Name, name, timeout)
}

// WaitReady waits until the guest's role script has written "ready" in
// its output share. A role that ended first (its exit status and the last
// lines of its log: a failed installation, a missing console) is an
// error at once, not a wait until the deadline; so is a VM that ended.
func (vm *VM) WaitReady(timeout time.Duration) error {
	deadline := time.Now().Add(timeout)
	ready := filepath.Join(vm.Files.Output, "ready")
	for {
		if _, err := os.Stat(ready); err == nil {
			return nil
		}
		if st, err := os.ReadFile(filepath.Join(vm.Files.Output, "role-exit")); err == nil {
			lg, _ := os.ReadFile(filepath.Join(vm.Files.Output, "role.log"))
			return fmt.Errorf("%s: the role ended with status %s before it was ready: %s", vm.Name, strings.TrimSpace(string(st)), LastLines(string(lg), 8))
		}
		if vm.Exited() {
			return fmt.Errorf("%s: VM ended before it was ready (%v)", vm.Name, vm.err)
		}
		if time.Now().After(deadline) {
			return fmt.Errorf("%s: not ready after %s", vm.Name, timeout)
		}
		time.Sleep(250 * time.Millisecond)
	}
}

// Ctl runs a bash script in the guest through the control channel and
// returns its exit status and output. A script that does not finish in
// time, or a VM that ends, is an error, never a status.
func (vm *VM) Ctl(script string, timeout time.Duration) (int, string, error) {
	vm.mu.Lock()
	vm.seq++
	n := vm.seq
	vm.mu.Unlock()
	dir := filepath.Join(vm.Files.Output, "ctl")
	if err := os.MkdirAll(dir, 0o755); err != nil {
		return 0, "", err
	}
	base := filepath.Join(dir, strconv.Itoa(n))
	if err := os.WriteFile(base+".tmp", []byte(script), 0o644); err != nil {
		return 0, "", err
	}
	if err := os.Rename(base+".tmp", base+".sh"); err != nil {
		return 0, "", err
	}
	if err := vm.WaitFile(filepath.Join("ctl", strconv.Itoa(n)+".done"), timeout); err != nil {
		return 0, "", fmt.Errorf("control script %d: %w", n, err)
	}
	st, err := os.ReadFile(base + ".done")
	if err != nil {
		return 0, "", err
	}
	rc, err := strconv.Atoi(strings.TrimSpace(string(st)))
	if err != nil {
		return 0, "", fmt.Errorf("control script %d: bad status %q", n, st)
	}
	out, _ := os.ReadFile(base + ".out")
	return rc, string(out), nil
}

// LastLines returns the last n lines of a control script's output, joined
// with " | " (the end of a step's detail).
func LastLines(s string, n int) string {
	l := strings.Split(strings.TrimRight(s, "\n"), "\n")
	if len(l) > n {
		l = l[len(l)-n:]
	}
	return strings.Join(l, " | ")
}

// RefusedCtl judges the result of a control script that must not succeed
// (expectCtlFails): rc and out are what Ctl returned once the script ran,
// want is the text the refusal itself prints. A script that did not run as
// intended is not a refusal: exit 0; 126 or 127 (not executable, command
// not found); 128 or more (killed by a signal, or out of range); or a
// failure whose output does not show want (it failed for another reason).
// Ctl's own error (a timeout, a lost share, a VM that ended: no status at
// all) is the caller's failure and never comes here: a check that could
// not run is never a passed refusal (review of B9, 2026-12-19: a script
// that timed out or never ran was recorded as a passed refusal).
func RefusedCtl(rc int, out, want string) error {
	switch {
	case rc == 0:
		return fmt.Errorf("exit 0, expected a failure: %s", LastLines(out, 4))
	case rc >= 126:
		return fmt.Errorf("exit %d: the script itself did not run (126 not executable, 127 not found, 128 or more killed): %s", rc, LastLines(out, 4))
	case !strings.Contains(out, want):
		return fmt.Errorf("exit %d, but not the expected failure %q: %s", rc, want, LastLines(out, 4))
	}
	return nil
}

// Stop asks the guest to end (the control file "stop"), waits for QEMU to
// exit and kills it after the grace period. It reports whether the VM ended
// on its own.
func (vm *VM) Stop(grace time.Duration) bool {
	if vm.Exited() {
		return true
	}
	_ = os.MkdirAll(filepath.Join(vm.Files.Output, "ctl"), 0o755)
	_ = os.WriteFile(filepath.Join(vm.Files.Output, "ctl", "stop"), nil, 0o644)
	select {
	case <-vm.done:
		return true
	case <-time.After(grace):
		_ = vm.cmd.Process.Kill()
		<-vm.done
		return false
	}
}

// Term is the harness end of a client's console (its virtio console).
type Term struct {
	conn   net.Conn
	Screen *Screen
	closed chan struct{}

	// Strict: the client is the installed strict package, whose Identity
	// menu offers two items fewer than the development build (IdentityMenu).
	Strict bool

	// arrivals is when (milliseconds since the connection) and how much
	// the client wrote: the cost of its redraws on the emulated serial
	// line (WriteTiming).
	timesMu sync.Mutex
	times   []arrival
	started time.Time
}

type arrival struct {
	ms, n int
}

// DialTerm connects to a client's terminal socket, retrying until QEMU has
// created it, and starts copying the output into a screen.
func DialTerm(path string, rows, cols int, timeout time.Duration) (*Term, error) {
	deadline := time.Now().Add(timeout)
	var conn net.Conn
	var err error
	for {
		conn, err = net.Dial("unix", path)
		if err == nil {
			break
		}
		if time.Now().After(deadline) {
			return nil, fmt.Errorf("terminal %s: %w", path, err)
		}
		time.Sleep(200 * time.Millisecond)
	}
	t := &Term{conn: conn, Screen: NewScreen(rows, cols), closed: make(chan struct{}), started: time.Now()}
	go func() {
		buf := make([]byte, 4096)
		for {
			n, err := conn.Read(buf)
			if n > 0 {
				_, _ = t.Screen.Write(buf[:n])
				t.timesMu.Lock()
				t.times = append(t.times, arrival{int(time.Since(t.started) / time.Millisecond), n})
				t.timesMu.Unlock()
			}
			if err != nil {
				close(t.closed)
				return
			}
		}
	}()
	return t, nil
}

// Send types keys into the terminal.
func (t *Term) Send(keys string) error {
	_, err := t.conn.Write([]byte(keys))
	return err
}

// ErrTimeout marks a wait that did not see what it waited for.
var ErrTimeout = errors.New("timed out")

// WaitFor waits until cond holds for the screen text.
func (t *Term) WaitFor(what string, timeout time.Duration, cond func(screen string) bool) error {
	deadline := time.Now().Add(timeout)
	for {
		if cond(t.Screen.Text()) {
			return nil
		}
		if time.Now().After(deadline) {
			return fmt.Errorf("%w waiting for %s; the status line shows %q", ErrTimeout, what, t.Screen.StatusLine())
		}
		select {
		case <-t.closed:
			if cond(t.Screen.Text()) {
				return nil
			}
			return fmt.Errorf("terminal closed waiting for %s; the status line shows %q", what, t.Screen.StatusLine())
		case <-time.After(200 * time.Millisecond):
		}
	}
}

// WaitText waits until the screen shows text.
func (t *Term) WaitText(text string, timeout time.Duration) error {
	return t.WaitFor(strconv.Quote(text), timeout, func(s string) bool { return strings.Contains(s, text) })
}

// Close ends the connection.
func (t *Term) Close() { _ = t.conn.Close() }

// WriteTiming writes when the client's output arrived (milliseconds since
// the connection, bytes per read, one line each) to path: a full redraw
// of the client's screen is about 10 KB, so the gaps between bursts are
// what a redraw costs, and a steady trickle is the serial line's speed.
func (t *Term) WriteTiming(path string) error {
	t.timesMu.Lock()
	defer t.timesMu.Unlock()
	var b strings.Builder
	for _, a := range t.times {
		fmt.Fprintf(&b, "%d\t%d\n", a.ms, a.n)
	}
	return os.WriteFile(path, []byte(b.String()), 0o644)
}

// Keys the TUI understands.
const (
	KeyEnter = "\r"
	KeyEsc   = "\x1b"
	KeyTab   = "\t"
	KeyUp    = "\x1b[A"
	KeyDown  = "\x1b[B"
	KeyRight = "\x1b[C"
	KeyLeft  = "\x1b[D"
)
