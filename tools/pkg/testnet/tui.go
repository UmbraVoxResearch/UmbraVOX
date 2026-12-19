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
	KeyF5    = "\x1b[15~" // xterm's F5 (Input.hs reads ESC [ 15 ~): the Privacy panel
	KeyCtrlN = "\x0e"
	KeyCtrlQ = "\x11"
)

// Preferences menu items (menuTabItems MenuPrefs).
const MenuSettings = 0

// Identity menu items (src/UmbraVox/TUI/Types.hs, allMenuEntries
// MenuIdentity).  Development profile: every item is offered (the Lock
// item of WF-09 moved the lower three down by one on 2026-12-19).  Strict
// profile: menuTabEntries leaves out the key export and import items
// (CapIdentityExport is not allowed there), so the items below them are
// two lower.  TestMenuItemsMatchSource reads both lists from the source
// and fails when one moves again.
const (
	MenuAddContact       = 5
	MenuVerifyContact    = 6
	MenuCreateInvitation = 8

	MenuAddContactStrict       = 3
	MenuVerifyContactStrict    = 4
	MenuCreateInvitationStrict = 6
)

// identityMenu is the Identity menu's index of each item the harness
// opens, by the client's profile (Term.Strict).  A label that is not here
// is an error, never a key press on another item.
var identityMenu = map[bool]map[string]int{
	false: {"Add Contact": MenuAddContact, "Verify Contact": MenuVerifyContact, "Create Invitation": MenuCreateInvitation},
	true:  {"Add Contact": MenuAddContactStrict, "Verify Contact": MenuVerifyContactStrict, "Create Invitation": MenuCreateInvitationStrict},
}

// Type sends keys one at a time with a short pause, so that escape
// sequences and characters reach the TUI's reader as separate events.
// A lone Esc is followed by Settle: the TUI's reader (Input.hs readKey)
// takes an ESC as a sequence start whenever another byte is already
// waiting, and it reads keys in a loop that sleeps 250 ms when nothing
// is waiting, so an Esc sent 60 ms before the next escape sequence was
// swallowed with it (the Browse dialog never reopened in the lan run of
// 2026-12-19). Only when the screen has settled is the next key sent.
func (t *Term) Type(keys ...string) error {
	for _, k := range keys {
		if err := t.Send(k); err != nil {
			return err
		}
		if k == KeyEsc {
			t.Settle(400*time.Millisecond, 15*time.Second)
			continue
		}
		time.Sleep(60 * time.Millisecond)
	}
	return nil
}

// Settle returns when the client's output has stopped for quiet (it has
// finished redrawing what the last key made it change), or at timeout.
func (t *Term) Settle(quiet, timeout time.Duration) {
	deadline := time.Now().Add(timeout)
	last, changed := t.Screen.RawLen(), time.Now()
	for time.Now().Before(deadline) {
		time.Sleep(100 * time.Millisecond)
		if n := t.Screen.RawLen(); n != last {
			last, changed = n, time.Now()
			continue
		}
		if time.Since(changed) >= quiet {
			return
		}
	}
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

// CardURI is a contact card as the client writes it: the prefix and the
// hex of the signed card (at most 512 bytes; Identity/Card.hs).
type CardURI struct{ URI, Hex string }

var cardURI = regexp.MustCompile(`umbravox://card#([0-9a-f]+)`)

// ReadCardURI returns the first contact card (umbravox://card#<hex>) in
// text, as the client's terminal output or screen shows it. A run of hex
// that is cut short (an odd count, or under the card's minimum of the
// magic, version, two keys, token, counts and signature, 144 bytes) is
// not a card.
func ReadCardURI(text string) (CardURI, error) {
	m := cardURI.FindStringSubmatch(text)
	if m == nil {
		return CardURI{}, fmt.Errorf("no contact card")
	}
	if len(m[1]) < 2*144 || len(m[1]) > 1024 || len(m[1])%2 != 0 {
		return CardURI{}, fmt.Errorf("contact card with %d hex digits", len(m[1]))
	}
	return CardURI{URI: m[0], Hex: m[1]}, nil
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

// IdentityMenu opens the Identity menu and activates the item of label in
// the client's profile: the installed strict package offers two items
// fewer than the development build (the `manual` run of 2026-12-19 on the
// installed package opened "Remove contact" at the development index of
// "Add contact").  A label the harness does not know for the profile is
// an error.
func (t *Term) IdentityMenu(label string) error {
	ix, ok := identityMenu[t.Strict][label]
	if !ok {
		return fmt.Errorf("%q is not an Identity menu item the harness knows for the strict=%t profile", label, t.Strict)
	}
	return t.menu(KeyF3, ix)
}

// PrefsMenu opens the Preferences menu and activates item index.
func (t *Term) PrefsMenu(index int) error { return t.menu(KeyF2, index) }

// Click finds text on the screen and clicks its middle with the left
// button (SGR mouse reporting, 1-based coordinates, as the TUI enables).
func (t *Term) Click(text string) error {
	row, col, ok := FindText(t.Screen.Text(), text)
	if !ok {
		return fmt.Errorf("%q not on screen", text)
	}
	return t.ClickAt(col+len([]rune(text))/2+1, row+1)
}

// ClickAt clicks a 1-based terminal column and row (the client's mouse
// coordinates, Types.hs KeyMouseLeft).
func (t *Term) ClickAt(x, y int) error {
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
// submits it. The client redraws its whole screen for every character
// typed into a prompt (Render.hs: the prompt's buffer is part of the
// render token), which costs it about a second a character on the
// emulated serial line: Prompt waits until the client has consumed the
// value (its output stopped) before it submits, so a long value is not
// cut short by a submit the caller then times out on.
func (t *Term) Prompt(title, value string) error {
	if err := t.WaitText(title, 15*time.Second); err != nil {
		return err
	}
	if err := t.TypeText(value); err != nil {
		return err
	}
	t.Settle(3*time.Second, time.Duration(3*(len(value)+4))*time.Second+30*time.Second)
	return t.Type(KeyEnter)
}

// OpenPrivacy opens the Privacy panel (F5) and waits for it.
func (t *Term) OpenPrivacy() error {
	if err := t.Type(KeyF5); err != nil {
		return err
	}
	return t.WaitText("Privacy settings", 15*time.Second)
}

// PanelSetting brings the Privacy panel's line that starts with marker to
// show want (the panel's own value, e.g. "[1] Requests:  " with "CARD", or
// "[l] LAN  " with "ON "): the key is pressed only when the value differs,
// since the panel's keys toggle (a second press would undo the change).
// The panel stays open.
func (t *Term) PanelSetting(marker, want, key string) error {
	if !strings.Contains(t.Screen.Text(), marker+want) {
		if err := t.Type(key); err != nil {
			return err
		}
	}
	return t.WaitText(marker+want, 15*time.Second)
}

// The Privacy panel's lines (Dialog.hs, privacyOverlayLines): the two
// settings by number, the DHT and LAN switches by letter.
const (
	// " [n] " ++ name padded to 12 ++ value padded to 5 (panelSetting):
	// "Requests:" padded to 12 leaves three spaces before the value.
	PanelRequests = "[1] Requests:   "
	PanelDHT      = "[d] DHT  "
	PanelLAN      = "[l] LAN  "
)
