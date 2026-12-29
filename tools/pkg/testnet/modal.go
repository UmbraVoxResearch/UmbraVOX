// SPDX-License-Identifier: Apache-2.0

package testnet

import (
	"fmt"
	"regexp"
	"slices"
	"strconv"
	"strings"
	"time"
)

// The contact screens are button dialogs (src/UmbraVox/TUI/Modal.hs): a
// box with a fixed title, body lines and buttons "[ Label ]", with none
// selected when it opens.  Tab selects the next button, which is then
// drawn "*[ Label ]*"; Enter runs the selected one.

// maxButtonTabs bounds the walk over a dialog's buttons (a list screen has
// at most a button per entry and a few more).
const maxButtonTabs = 24

// boxTop is the start of a dialog's top border as the client draws it
// (Dialog.hs: corner, rule, space, title, space, rule).  The closing rule
// keeps a title from matching a longer one that starts with it.
func boxTop(title string) string { return "\u250c\u2500 " + title + " \u2500" }

// selected is a button's label as drawn when the keyboard is on it.
func selected(label string) string { return "*[ " + label + " ]*" }

// ModalBody returns the rows inside the box titled title, trimmed, or
// false when that box is not on the screen.  Only the box's own columns
// are read: the panes beside it hold other text.
func ModalBody(screen, title string) ([]string, bool) {
	lines := strings.Split(screen, "\n")
	row, col, ok := FindText(screen, boxTop(title))
	if !ok {
		return nil, false
	}
	end := strings.IndexRune(string([]rune(lines[row])[col:]), '\u2510')
	if end < 0 {
		return nil, false
	}
	width := len([]rune(string([]rune(lines[row])[col:])[:end]))
	var body []string
	for _, l := range lines[row+1:] {
		rs := []rune(l)
		if len(rs) < col+width || rs[col] == '\u2514' {
			break
		}
		body = append(body, strings.TrimSpace(string(rs[col+1:col+width])))
	}
	return body, true
}

// rowsAfter returns the body rows below the first row that starts with
// header.
func rowsAfter(body []string, header string) ([]string, bool) {
	for i, l := range body {
		if strings.HasPrefix(l, header) {
			return body[i+1:], true
		}
	}
	return nil, false
}

// WaitModal waits for the box titled title to hold want in one of its rows.
func (t *Term) WaitModal(title, want string, timeout time.Duration) error {
	return t.WaitFor(fmt.Sprintf("%q in the %q dialog", want, title), timeout, func(s string) bool {
		body, ok := ModalBody(s, title)
		return ok && strings.Contains(strings.Join(body, "\n"), want)
	})
}

// SelectButton moves the keyboard to the button label of the dialog titled
// title and confirms that it is drawn selected.  It never presses Enter.
func (t *Term) SelectButton(title, label string) error {
	if err := t.WaitText(boxTop(title), 15*time.Second); err != nil {
		return err
	}
	for i := 0; ; i++ {
		body, _ := ModalBody(t.Screen.Text(), title)
		if strings.Contains(strings.Join(body, "\n"), selected(label)) {
			return nil
		}
		if i == maxButtonTabs {
			return fmt.Errorf("no button %q in the %q dialog", label, title)
		}
		if err := t.Type(KeyTab); err != nil {
			return err
		}
		t.Settle(300*time.Millisecond, 10*time.Second)
	}
}

// Press selects the button label of the dialog titled title and runs it.
// Enter is sent only once the button is seen selected.
func (t *Term) Press(title, label string) error {
	if err := t.SelectButton(title, label); err != nil {
		return err
	}
	return t.Type(KeyEnter)
}

// ContactsMenu opens the Contacts menu (F4) and activates the item of
// label.  A label the harness does not know is an error, never a key press
// on another item.
func (t *Term) ContactsMenu(label string) error {
	ix, ok := contactsMenu[label]
	if !ok {
		return fmt.Errorf("%q is not a Contacts menu item the harness knows", label)
	}
	return t.menu(KeyF4, ix)
}

// contactsMenu is the Contacts menu's index of each item the harness opens
// (Types.hs allMenuEntries MenuContacts; the same in every profile).
var contactsMenu = map[string]int{
	"Invite Someone": 0, "Connection": 3, "Add Contact": 5, "Find Nearby": 6, "Contact Requests": 7, "Manage Contacts": 8,
	"Remove Contact": 10, "Reconnect Contacts": 11,
	"Blocked Contacts": 9,
}

// ShareMyCard opens the Identity menu (F3) and activates "Share My Card",
// the user's own contact card.  The items above it differ with the build
// profile, so its place is read from the open menu.
func (t *Term) ShareMyCard() error {
	if err := t.Type(KeyF3); err != nil {
		return err
	}
	down := -1
	err := t.WaitFor("the Identity menu", 15*time.Second, func(s string) bool {
		first, _, ok1 := FindText(s, identityAnchorItem)
		row, _, ok2 := FindText(s, shareItem)
		down = row - first + 1
		return ok1 && ok2 && down > 0
	})
	if err != nil {
		return err
	}
	keys := make([]string, 0, down+1)
	for i := 0; i < down; i++ {
		keys = append(keys, KeyDown)
	}
	return t.Type(append(keys, KeyEnter)...)
}

const (
	identityAnchorItem = "Edit Display Name" // the item after "My Identity"
	shareItem          = "Share My Card"
)

var unticked = regexp.MustCompile(`^\[ \] (\d+) `)

// UntickedAddresses returns the numbers of the local addresses the open
// Contact Card preview lists unticked.
func UntickedAddresses(screen string) []string {
	body, _ := ModalBody(screen, "Contact Card")
	var out []string
	for _, l := range body {
		if m := unticked.FindStringSubmatch(l); m != nil {
			out = append(out, m[1])
		}
	}
	return out
}

// TickLocalAddresses ticks every local address of the open Contact Card
// preview, as a user who trusts them does: an unticked one is never dialled.
func (t *Term) TickLocalAddresses() error {
	for _, n := range UntickedAddresses(t.Screen.Text()) {
		if err := t.Press("Contact Card", "Tick "+n); err != nil {
			return err
		}
		if err := t.WaitModal("Contact Card", "[x] "+n+" ", 15*time.Second); err != nil {
			return err
		}
	}
	return nil
}

// ModalFingerprint returns the full fingerprint the dialog titled title
// shows in the two rows below header.
func ModalFingerprint(screen, title, header string) (string, error) {
	body, _ := ModalBody(screen, title)
	rows, ok := rowsAfter(body, header)
	if !ok || len(rows) < 2 {
		return "", fmt.Errorf("fingerprint: no %q in the %q dialog", header, title)
	}
	var groups []string
	for _, r := range rows[:2] {
		if m := groupRun.FindString(r); m != "" {
			groups = append(groups, strings.Split(m, ":")...)
		}
	}
	if len(groups) != 16 {
		return "", fmt.Errorf("fingerprint: %d groups in the %q dialog", len(groups), title)
	}
	return strings.Join(groups, ":"), nil
}

const safetyHeader = "Safety number (you both see the same):"

var digitRow = regexp.MustCompile(`^\d{1,5}( \d{1,5})*$`)

// SafetyNumber returns the 60 digits of the Verify Contact dialog.
func SafetyNumber(screen string) (string, error) {
	body, _ := ModalBody(screen, "Verify Contact")
	rows, ok := rowsAfter(body, safetyHeader)
	if !ok {
		return "", fmt.Errorf("safety number: not on screen")
	}
	var digits strings.Builder
	for _, r := range rows {
		if !digitRow.MatchString(r) {
			break
		}
		digits.WriteString(strings.ReplaceAll(r, " ", ""))
	}
	if digits.Len() != 60 {
		return "", fmt.Errorf("safety number: %d digits on screen", digits.Len())
	}
	return digits.String(), nil
}

var linkPartHeader = regexp.MustCompile(`^Link, part (\d+) of (\d+) `)

// LinkPart returns one page of the Share My Card link: its number, the
// number of pages and the link characters shown below the header.
func LinkPart(screen string) (part, parts int, text string, err error) {
	body, _ := ModalBody(screen, "Share My Card")
	for i, l := range body {
		m := linkPartHeader.FindStringSubmatch(l)
		if m == nil {
			continue
		}
		part, _ = strconv.Atoi(m[1])
		parts, _ = strconv.Atoi(m[2])
		for _, r := range body[i+1:] {
			if r == "" {
				break
			}
			text += r
		}
		return part, parts, text, nil
	}
	return 0, 0, "", fmt.Errorf("link: no page on screen")
}

// ReadShare reads every page of the open Share My Card dialog and
// returns the joined link.
func (t *Term) ReadShare() (string, error) {
	var link strings.Builder
	for want := 1; ; want++ {
		text, parts, err := t.waitLinkPart(want)
		if err != nil {
			return "", err
		}
		link.WriteString(text)
		if want >= parts {
			return wholeCardLink(link.String())
		}
		if err := t.Press("Share My Card", "Next"); err != nil {
			return "", err
		}
	}
}

// waitLinkPart waits for page want of the link.
func (t *Term) waitLinkPart(want int) (text string, parts int, err error) {
	err = t.WaitFor(fmt.Sprintf("part %d of the link", want), 30*time.Second, func(s string) bool {
		p, n, txt, e := LinkPart(s)
		text, parts = txt, n
		return e == nil && p == want && txt != ""
	})
	return text, parts, err
}

// wholeCardLink accepts the joined pages only as one card link and nothing
// else.
func wholeCardLink(link string) (string, error) {
	c, err := ReadCardURI(link)
	if err != nil {
		return "", err
	}
	if c.URI != link {
		return "", fmt.Errorf("link: text beyond the card link: %q", link)
	}
	return c.URI, nil
}

// The status lines the two discovery switches report (RuntimeSettings.hs,
// RuntimeCommand.hs).
const (
	StatusLANOn  = "Find Nearby ON"
	StatusLANOff = "Find Nearby OFF"
	StatusDHTOn  = "Internet discovery ON,"
	StatusDHTOff = "Internet discovery OFF"
)

// NearbyListing is what the F4 > Find Nearby dialog lists: it names peers
// by random ID only, so the address is read from each peer's View.  It
// opens the dialog, views the listed peers in turn and reports whether one
// is at addr ("ip port N").  A dialog that does not say Find Nearby is on
// is an error, never an empty list.  Every dialog is closed afterwards.
func (t *Term) NearbyListing(addr string) (bool, error) {
	for n := 1; ; n++ {
		if err := t.ContactsMenu("Find Nearby"); err != nil {
			return false, err
		}
		if err := t.WaitModal("Find Nearby", "Find Nearby is on. Found: ", 15*time.Second); err != nil {
			return false, err
		}
		t.Settle(500*time.Millisecond, 10*time.Second)
		body, _ := ModalBody(t.Screen.Text(), "Find Nearby")
		label := "View " + strconv.Itoa(n)
		if !strings.Contains(strings.Join(body, "\n"), "[ "+label+" ]") {
			return false, t.Type(KeyEsc)
		}
		view, err := t.viewNearby(label)
		if err != nil {
			return false, err
		}
		if slices.Contains(view, "At: "+addr) {
			return true, nil
		}
	}
}

// NearbyText is the F4 > Find Nearby dialog's words with the wrapping
// removed: why it is off, or what it found. The dialog is closed afterwards.
func (t *Term) NearbyText() (string, error) {
	if err := t.ContactsMenu("Find Nearby"); err != nil {
		return "", err
	}
	if err := t.WaitModal("Find Nearby", "Find Nearby ", 15*time.Second); err != nil {
		return "", err
	}
	t.Settle(500*time.Millisecond, 10*time.Second)
	body, _ := ModalBody(t.Screen.Text(), "Find Nearby")
	return strings.Join(strings.Fields(strings.Join(body, " ")), " "), t.Type(KeyEsc)
}

// viewNearby opens a listed peer's View, reads it and closes it.
func (t *Term) viewNearby(label string) ([]string, error) {
	if err := t.Press("Find Nearby", label); err != nil {
		return nil, err
	}
	if err := t.WaitModal("Nearby User", "At: ", 15*time.Second); err != nil {
		return nil, err
	}
	view, _ := ModalBody(t.Screen.Text(), "Nearby User")
	return view, t.Type(KeyEsc)
}

// The findable switch (D22-06): its panel row (RuntimeFindable.hs warns
// first) and what the row says once a node has listed this one.
const (
	PanelFindable  = "[a] Findable  "
	FindableListed = "ON, announced since"
)

// SwitchFindableOn turns findable on as a user does: Privacy panel, a, the
// warning, Switch on. The panel is closed afterwards.
func (t *Term) SwitchFindableOn() error {
	if err := t.OpenPrivacy(); err != nil {
		return err
	}
	if err := t.Type("a"); err != nil {
		return err
	}
	if err := t.WaitModal("Findable", "Make this device a findable DHT node?", 15*time.Second); err != nil {
		return err
	}
	if err := t.Press("Findable", "Switch on"); err != nil {
		return err
	}
	if err := t.WaitText("Findable on: asking nodes", 15*time.Second); err != nil {
		return err
	}
	return t.Type(KeyEsc)
}

// WaitListed reopens the Privacy panel until its findable row says a node
// has listed this one.
func (t *Term) WaitListed(timeout time.Duration) error {
	deadline := time.Now().Add(timeout)
	for {
		if err := t.OpenPrivacy(); err != nil {
			return err
		}
		t.Settle(500*time.Millisecond, 10*time.Second)
		listed := PanelShows(t.Screen.Text(), PanelFindable, FindableListed)
		row := findableRow(t.Screen.Text())
		if err := t.Type(KeyEsc); err != nil {
			return err
		}
		if listed {
			return nil
		}
		if time.Now().After(deadline) {
			return fmt.Errorf("not listed by any node: the panel shows %q", row)
		}
		time.Sleep(10 * time.Second)
	}
}

// findableRow is the panel's findable row as shown, for a failure's text.
func findableRow(screen string) string {
	for _, l := range strings.Split(screen, "\n") {
		if strings.Contains(l, "Findable") {
			return strings.Join(strings.Fields(l), " ")
		}
	}
	return ""
}

// OpenDiscovery opens Settings on its Discovery tab (F2, Settings, Right
// until the relays row shows).
func (t *Term) OpenDiscovery() error {
	if err := t.PrefsMenu(MenuSettings); err != nil {
		return err
	}
	if err := t.WaitText("Preferences", 15*time.Second); err != nil {
		return err
	}
	for i := 0; i < 6 && !strings.Contains(t.Screen.Text(), relaysRow); i++ {
		if err := t.Type(KeyRight); err != nil {
			return err
		}
		t.Settle(300*time.Millisecond, 10*time.Second)
	}
	return t.WaitText(relaysRow, 15*time.Second)
}

const (
	relaysRow    = "7. Relays:"
	relaysPrompt = "host:port#key, comma-separated"
)

// SaveRelays confirms the relays setting as it is (Settings, Discovery, 7,
// Enter on the shown list): the client then tells every contact with an
// open session which relays it waits at.
func (t *Term) SaveRelays() error {
	if err := t.OpenDiscovery(); err != nil {
		return err
	}
	if err := t.Type("7"); err != nil {
		return err
	}
	if err := t.WaitText(relaysPrompt, 15*time.Second); err != nil {
		return err
	}
	if err := t.Type(KeyEnter); err != nil {
		return err
	}
	return t.WaitText("relay(s) configured and applied", 30*time.Second)
}

// LogMarkScript remembers the length of the client's event log, so a later
// WaitLogScript reads only what follows.
const LogMarkScript = "wc -l < /work/data/umbravox.log > /run/tn-log.mark"

// NoLogScript waits seconds in the client VM and then requires that no line
// of the event log after the mark matches pattern. A log that cannot be read
// fails.
func NoLogScript(pattern string, seconds int) string {
	return fmt.Sprintf(`sleep %d
test -s /work/data/umbravox.log || exit 2
new=$(tail -n +$(($(cat /run/tn-log.mark) + 1)) /work/data/umbravox.log) || exit 2
! printf '%%s\n' "$new" | grep -E %s`, seconds, ShellQuote(pattern))
}

// WaitLogScript waits (in the client VM) for a line of the event log after
// the mark that matches the extended regular expression pattern.
func WaitLogScript(pattern string, seconds int) string {
	return fmt.Sprintf(`for i in $(seq 1 %d); do
    tail -n +$(($(cat /run/tn-log.mark) + 1)) /work/data/umbravox.log | grep -E %s && exit 0
    sleep 2
done
tail -n 20 /work/data/umbravox.log
exit 1`, (seconds+1)/2, ShellQuote(pattern))
}

var conversationRow = regexp.MustCompile(`(?m)^[^0-9]*([0-9]+)\. .*$`)

// ConversationNumber is the number of the row that holds want in the list of
// New Conversation; its button is "Chat <number>".
func ConversationNumber(screen, want string) (string, bool) {
	body, _ := ModalBody(screen, "New Conversation")
	for _, m := range conversationRow.FindAllStringSubmatch(strings.Join(body, "\n"), -1) {
		if strings.Contains(m[0], want) {
			return m[1], true
		}
	}
	return "", false
}
