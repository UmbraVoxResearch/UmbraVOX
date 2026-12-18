// SPDX-License-Identifier: Apache-2.0

package testnet

import (
	"fmt"
	"regexp"
	"strings"
	"time"
)

// Keys of the client's TUI (src/UmbraVox/TUI/Input.hs).
const (
	KeyF2    = "\x1bOQ"
	KeyF3    = "\x1bOR"
	KeyCtrlN = "\x0e"
	KeyCtrlQ = "\x11"
)

// Preferences menu items (menuTabItems MenuPrefs).
const MenuSettings = 0

// Identity menu items (src/UmbraVox/TUI/Types.hs, menuTabItems MenuIdentity).
const (
	MenuAddContact       = 4
	MenuVerifyContact    = 5
	MenuCreateInvitation = 7
)

// Type sends keys one at a time with a short pause, so that escape
// sequences and characters reach the TUI's reader as separate events.
func (t *Term) Type(keys ...string) error {
	for _, k := range keys {
		if err := t.Send(k); err != nil {
			return err
		}
		time.Sleep(60 * time.Millisecond)
	}
	return nil
}

// TypeText sends text character by character.
func (t *Term) TypeText(s string) error {
	for _, r := range s {
		if err := t.Send(string(r)); err != nil {
			return err
		}
		time.Sleep(4 * time.Millisecond)
	}
	return nil
}

// Startup answers the launch prompts of a client: the passphrase of the
// identity store (asked twice when the store is new, once to unlock it)
// and the storage question of builds before 2026-12-18 (answered no;
// since then nothing is asked at start). It
// returns when the main screen shows. Before a restart on the same
// terminal, reset the screen (Screen.Reset) so the old main screen does not
// count.
func (t *Term) Startup(passphrase string, timeout time.Duration) error {
	if err := t.WaitText("Identity store passphrase", timeout); err != nil {
		return err
	}
	if err := t.Send(passphrase + "\r"); err != nil {
		return err
	}
	deadline := time.Now().Add(timeout)
	confirmed, answered := false, false
	for time.Now().Before(deadline) {
		s := t.Screen.Text()
		if strings.Contains(s, "F3 Identity") {
			return nil
		}
		if !confirmed && strings.Contains(s, "Enter the same passphrase again") {
			time.Sleep(200 * time.Millisecond)
			if err := t.Send(passphrase + "\r"); err != nil {
				return err
			}
			confirmed = true
		}
		if !answered && strings.Contains(s, "Enable persistent storage?") {
			if err := t.Send("n\r"); err != nil {
				return err
			}
			answered = true
		}
		time.Sleep(200 * time.Millisecond)
	}
	return fmt.Errorf("%w waiting for the main screen", ErrTimeout)
}

var bootstrapEntry = regexp.MustCompile(`DHT bootstrap entry: ([0-9.]+:[0-9]+#[0-9a-f]{64})`)

// ReadBootstrapEntry returns the DHT bootstrap entry (host:port#key) a
// bootstrap node prints at launch and shows in its status line.
func ReadBootstrapEntry(text string) (string, error) {
	m := bootstrapEntry.FindStringSubmatch(text)
	if m == nil {
		return "", fmt.Errorf("no DHT bootstrap entry")
	}
	return m[1], nil
}

var relayEntry = regexp.MustCompile(`Relay entry: ([0-9.]+:[0-9]+#[0-9a-f]{64})\b`)

// ReadRelayEntry returns the entry a public relay node prints at start
// ("Relay entry: host:port#key"); a placeholder host is not an entry.
func ReadRelayEntry(text string) (string, error) {
	m := relayEntry.FindStringSubmatch(text)
	if m == nil {
		return "", fmt.Errorf("no relay entry")
	}
	return m[1], nil
}

var groupRun = regexp.MustCompile(`[0-9a-f]{4}(?::[0-9a-f]{4})+`)

// ReadFingerprint returns the full fingerprint the identity panel shows
// under "Fingerprint (for invitations):" (sixteen groups).
func ReadFingerprint(screen string) (string, error) {
	lines := strings.Split(screen, "\n")
	for i, l := range lines {
		if !strings.Contains(l, "Fingerprint (for invitations):") {
			continue
		}
		var groups []string
		for _, next := range lines[i+1:] {
			m := groupRun.FindString(next)
			if m == "" {
				break
			}
			groups = append(groups, strings.Split(m, ":")...)
			if len(groups) >= 16 {
				break
			}
		}
		if len(groups) != 16 {
			return "", fmt.Errorf("fingerprint: %d groups on screen", len(groups))
		}
		return strings.Join(groups, ":"), nil
	}
	return "", fmt.Errorf("fingerprint: no fingerprint panel on screen")
}

const invitePrefix = "umbravox://invite#"

// ReadInvitation returns the invitation URI of the invitation overlay. The
// overlay wraps the URI; every wrapped row starts at the column of the
// prefix (the wrap keeps the indent), so the hex digits are read from that
// column down until a row has none.
func ReadInvitation(screen string) (string, error) {
	lines := strings.Split(screen, "\n")
	for i, l := range lines {
		rs := []rune(l)
		col := strings.Index(l, invitePrefix)
		if col < 0 {
			continue
		}
		col = len([]rune(l[:col]))
		var b strings.Builder
		b.WriteString(hexRun(rs[col+len(invitePrefix):]))
		for _, next := range lines[i+1:] {
			nr := []rune(next)
			if len(nr) <= col {
				break
			}
			h := hexRun(nr[col:])
			if h == "" {
				break
			}
			b.WriteString(h)
		}
		hex := b.String()
		if len(hex) < 64 || len(hex)%2 != 0 {
			return "", fmt.Errorf("invitation: %d hex digits on screen", len(hex))
		}
		return invitePrefix + hex, nil
	}
	return "", fmt.Errorf("invitation: no URI on screen")
}

func hexRun(rs []rune) string {
	n := 0
	for n < len(rs) && (rs[n] >= '0' && rs[n] <= '9' || rs[n] >= 'a' && rs[n] <= 'f') {
		n++
	}
	return string(rs[:n])
}

// IdentityMenu opens the Identity menu and activates item index.
func (t *Term) IdentityMenu(index int) error { return t.menu(KeyF3, index) }

// PrefsMenu opens the Preferences menu and activates item index.
func (t *Term) PrefsMenu(index int) error { return t.menu(KeyF2, index) }

// Click finds text on the screen and clicks its middle with the left
// button (SGR mouse reporting, 1-based coordinates, as the TUI enables).
func (t *Term) Click(text string) error {
	row, col, ok := FindText(t.Screen.Text(), text)
	if !ok {
		return fmt.Errorf("%q not on screen", text)
	}
	x, y := col+len([]rune(text))/2+1, row+1
	return t.Type(fmt.Sprintf("\x1b[<0;%d;%dM", x, y), fmt.Sprintf("\x1b[<0;%d;%dm", x, y))
}

// FindText returns the 0-based row and column (in runes) of the first
// occurrence of text on a screen.
func FindText(screen, text string) (row, col int, ok bool) {
	for r, l := range strings.Split(screen, "\n") {
		if i := strings.Index(l, text); i >= 0 {
			return r, len([]rune(l[:i])), true
		}
	}
	return 0, 0, false
}

func (t *Term) menu(key string, index int) error {
	keys := []string{key}
	for i := 0; i < index; i++ {
		keys = append(keys, KeyDown)
	}
	keys = append(keys, KeyEnter)
	return t.Type(keys...)
}

// Prompt waits for a prompt whose title contains title, types value and
// submits it.
func (t *Term) Prompt(title, value string) error {
	if err := t.WaitText(title, 15*time.Second); err != nil {
		return err
	}
	if err := t.TypeText(value); err != nil {
		return err
	}
	return t.Type(KeyEnter)
}
