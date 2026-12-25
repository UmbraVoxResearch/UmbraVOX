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
	KeyF4    = "\x1bOS"
	KeyF5    = "\x1b[15~" // xterm's F5 (Input.hs reads ESC [ 15 ~): the Privacy panel
	KeyCtrlN = "\x0e"
	KeyCtrlQ = "\x11"
)

// Preferences menu items (menuTabItems MenuPrefs).
const MenuSettings = 0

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

// Startup answers the launch prompts of a client: the display name of a
// new store (left empty), the passphrase of the
// identity store (asked twice when the store is new, once to unlock it)
// and the storage question of builds before 2026-12-18 (answered no;
// since then nothing is asked at start). It
// returns when the main screen shows. Before a restart on the same
// terminal, reset the screen (Screen.Reset) so the old main screen does not
// count.
func (t *Term) Startup(passphrase string, timeout time.Duration) error {
	return t.StartupNamed("", passphrase, timeout)
}

// StartupNamed is Startup with the display name a new store is given.
func (t *Term) StartupNamed(name, passphrase string, timeout time.Duration) error {
	if err := t.answerName(name, timeout); err != nil {
		return err
	}
	if err := t.WaitText("Identity store passphrase", timeout); err != nil {
		return err
	}
	if err := t.Send(passphrase + "\r"); err != nil {
		return err
	}
	deadline := time.Now().Add(timeout)
	var prompts startupPrompts
	for time.Now().Before(deadline) {
		s := t.Screen.Text()
		if strings.Contains(s, "F3 Identity") {
			return nil
		}
		if err := prompts.answer(t, s, passphrase); err != nil {
			return err
		}
		time.Sleep(200 * time.Millisecond)
	}
	return fmt.Errorf("%w waiting for the main screen", ErrTimeout)
}

// RequestsPromptText ends the first start's question (TUI/FirstStart.hs).
const RequestsPromptText = "change this later (F5). [y/N]"

// NamePromptText is the first start's name prompt (Main.hs promptName).
const NamePromptText = "Display name (leave empty"

// answerName waits for the first prompt and, when a new store asks for the
// display name, types name (empty: the client picks one).
func (t *Term) answerName(name string, timeout time.Duration) error {
	deadline := time.Now().Add(timeout)
	for time.Now().Before(deadline) {
		s := t.Screen.Text()
		if strings.Contains(s, "Identity store passphrase") {
			return nil
		}
		if strings.Contains(s, NamePromptText) {
			return t.Send(name + "\r")
		}
		time.Sleep(200 * time.Millisecond)
	}
	return fmt.Errorf("%w waiting for the first prompt", ErrTimeout)
}

// startupPrompts is which of the further launch prompts were answered.
type startupPrompts struct{ confirmed, answered, requests bool }

func (p *startupPrompts) answer(t *Term, screen, passphrase string) error {
	if !p.confirmed && strings.Contains(screen, "Enter the same passphrase again") {
		time.Sleep(200 * time.Millisecond)
		if err := t.Send(passphrase + "\r"); err != nil {
			return err
		}
		p.confirmed = true
	}
	// A new store is asked about contact requests; the scenarios turn
	// them on in the Privacy panel, so the answer is the default.
	if err := sendOnce(t, &p.requests, screen, RequestsPromptText, "\r"); err != nil {
		return err
	}
	return sendOnce(t, &p.answered, screen, "Enable persistent storage?", "n\r")
}

// sendOnce types reply the first time the screen shows prompt.
func sendOnce(t *Term, done *bool, screen, prompt, reply string) error {
	if *done || !strings.Contains(screen, prompt) {
		return nil
	}
	if err := t.Send(reply); err != nil {
		return err
	}
	*done = true
	return nil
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

// CardURI is a contact card as the client writes it: the link and its
// base64url payload (doc/URI-FORMAT.md).
type CardURI struct{ URI, Payload string }

var cardURI = regexp.MustCompile(`umbravox://card#([A-Za-z0-9_-]+)`)

// minCardChars is below the shortest card (card version 2: 162 bytes).
const minCardChars = 216

// ReadCardURI returns the first contact card link in text.
func ReadCardURI(text string) (CardURI, error) {
	m := cardURI.FindStringSubmatch(text)
	if m == nil {
		return CardURI{}, fmt.Errorf("no contact card")
	}
	if len(m[1]) < minCardChars || len(m[1])%4 == 1 {
		return CardURI{}, fmt.Errorf("contact card of %d characters", len(m[1]))
	}
	return CardURI{URI: m[0], Payload: m[1]}, nil
}

var groupRun = regexp.MustCompile(`[0-9a-f]{4}(?::[0-9a-f]{4})+`)

// ReadFingerprint returns the full fingerprint the identity panel shows
// under "Your fingerprint:" (sixteen groups).
func ReadFingerprint(screen string) (string, error) {
	lines := strings.Split(screen, "\n")
	for i, l := range lines {
		if !strings.Contains(l, "Your fingerprint:") {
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
	return t.WaitText("Privacy and Connectivity", 15*time.Second)
}

// PanelSetting brings the Privacy panel's line that starts with marker to
// show want (the panel's own value, e.g. "[1] Requests:  " with "CARD", or
// "[l] Find Nearby: " with "ON "): the key is pressed only when the value differs,
// since the panel's keys toggle (a second press would undo the change).
// The panel stays open.
func (t *Term) PanelSetting(marker, want, key string) error {
	shows := func(screen string) bool { return PanelShows(screen, marker, want) }
	if !shows(t.Screen.Text()) {
		if err := t.Type(key); err != nil {
			return err
		}
	}
	return t.WaitFor(fmt.Sprintf("%q in the Privacy panel", marker+want), 15*time.Second, shows)
}

// PanelShows reports whether the screen holds the panel line that starts
// with marker showing want. Runs of spaces count as one: a row longer than
// the dialog is wrapped by words, which drops the column padding.
func PanelShows(screen, marker, want string) bool {
	squash := func(s string) string { return strings.Join(strings.Fields(s), " ") }
	return strings.Contains(squash(screen), squash(marker+want))
}

// The Privacy panel's lines (Dialog.hs, privacyOverlayLines): the two
// settings by number, the DHT and LAN switches by letter.
const (
	// " [n] " ++ name padded to 12 ++ value padded to 5 (panelSetting):
	// "Requests:" padded to 12 leaves three spaces before the value.
	PanelRequests = "[1] Requests:   "
	PanelDHT      = "[d] Internet discovery: "
	PanelLAN      = "[l] Find Nearby: "
)
