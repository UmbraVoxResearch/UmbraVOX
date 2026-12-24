// SPDX-License-Identifier: Apache-2.0

// Package testnet drives the MVP-09 integration test network
// (doc/recovery/TESTNET.md): the topology of the VMs, their role scripts,
// their QEMU command lines and a minimal terminal emulator that reads the
// client's screen from its serial line.
package testnet

import (
	"strconv"
	"strings"
	"sync"
	"unicode/utf8"
)

// Screen is a minimal VT100/xterm screen: enough for the client's TUI, which
// positions the cursor (CUP), erases (ED, EL), sets attributes (SGR, ignored
// here) and toggles cursor visibility and mouse reporting (ignored). Every
// other escape sequence is consumed and ignored, so unknown output can never
// leave the parser in the middle of a sequence.
type Screen struct {
	mu         sync.Mutex
	rows, cols int
	cells      [][]rune
	r, c       int // cursor, 0-based
	savedR     int
	savedC     int
	reverse    bool // SGR 7: what is written now is highlighted
	background bool // SGR 4x/10x: the same, by a background colour
	hidden     bool // the cursor is hidden (?25l)
	state      int
	params     []byte
	pending    []byte // an incomplete UTF-8 sequence
	raw        strings.Builder
	rawLimit   int
}

const (
	stGround = iota
	stEsc
	stCSI
	stOSC
	stOSCEsc
	stCharset
)

// NewScreen returns a blank screen of the given size.
func NewScreen(rows, cols int) *Screen {
	// The client redraws its whole screen (about 10 KB) for every key: a
	// scenario that types cards produces tens of
	// megabytes, and the raw stream is where a dialog title that the
	// rendered screen cannot show (the contact card) is read from. The
	// 4 MB of the first runs cut the stream before the card (2026-12-19).
	s := &Screen{rows: rows, cols: cols, rawLimit: 256 << 20}
	s.cells = make([][]rune, rows)
	for i := range s.cells {
		s.cells[i] = blankRow(cols)
	}
	return s
}

// highlightBit marks a cell written in reverse video or on a background
// colour; it is above every code point and is stripped from the text.
const highlightBit rune = 1 << 30

func rowText(row []rune) string {
	out := make([]rune, len(row))
	for i, r := range row {
		out[i] = r &^ highlightBit
	}
	return string(out)
}

func blankRow(cols int) []rune {
	row := make([]rune, cols)
	for i := range row {
		row[i] = ' '
	}
	return row
}

// Write feeds terminal output to the screen. It never fails.
func (s *Screen) Write(p []byte) (int, error) {
	s.mu.Lock()
	defer s.mu.Unlock()
	if s.raw.Len() < s.rawLimit {
		s.raw.Write(p)
	}
	buf := append(s.pending, p...)
	s.pending = nil
	for i := 0; i < len(buf); {
		b := buf[i]
		if s.state != stGround || b < 0x80 {
			s.byteIn(b)
			i++
			continue
		}
		if !utf8.FullRune(buf[i:]) {
			s.pending = append([]byte(nil), buf[i:]...)
			break
		}
		r, n := utf8.DecodeRune(buf[i:])
		s.put(r)
		i += n
	}
	return len(p), nil
}

func (s *Screen) byteIn(b byte) {
	switch s.state {
	case stGround:
		s.groundByte(b)
	case stEsc:
		s.escByte(b)
	case stCharset:
		s.state = stGround
	case stOSC:
		s.oscByte(b)
	case stOSCEsc:
		s.state = stGround
	case stCSI:
		s.csiByte(b)
	}
}

func (s *Screen) groundByte(b byte) {
	switch b {
	case 0x1b:
		s.state = stEsc
	case '\r':
		s.c = 0
	case '\n', 0x0b, 0x0c:
		s.lineFeed()
	case '\b':
		s.c = max(s.c-1, 0)
	case '\t':
		s.c = min((s.c/8+1)*8, s.cols-1)
	default:
		if b >= 0x20 && b != 0x7f {
			s.put(rune(b))
		}
	}
}

// escByte takes the byte after ESC.
func (s *Screen) escByte(b byte) {
	switch b {
	case '[':
		s.state, s.params = stCSI, s.params[:0]
	case ']':
		s.state = stOSC
	case '(', ')', '*', '+':
		s.state = stCharset
	case '7':
		s.savedR, s.savedC, s.state = s.r, s.c, stGround
	case '8':
		s.r, s.c, s.state = s.savedR, s.savedC, stGround
	case 'c':
		s.clearAll()
		s.r, s.c, s.state = 0, 0, stGround
	default:
		s.state = stGround
	}
}

func (s *Screen) oscByte(b byte) {
	switch b {
	case 0x07:
		s.state = stGround
	case 0x1b:
		s.state = stOSCEsc
	}
}

func (s *Screen) csiByte(b byte) {
	if b >= 0x40 && b <= 0x7e {
		s.csi(b)
		s.state = stGround
	} else if len(s.params) < 64 {
		s.params = append(s.params, b)
	}
}

func (s *Screen) nums(def int) []int {
	p := strings.TrimLeft(string(s.params), "?>=")
	if p == "" {
		return []int{def}
	}
	var out []int
	for _, f := range strings.Split(p, ";") {
		n, err := strconv.Atoi(f)
		if err != nil || f == "" {
			n = def
		}
		out = append(out, n)
	}
	return out
}

func (s *Screen) csi(final byte) {
	if len(s.params) > 0 && s.params[0] == '?' {
		s.privateMode(final) // cursor visibility; mouse and paste are ignored
		return
	}
	n := s.nums(0)
	switch final {
	case 'm':
		s.sgr(n)
	case 'J':
		s.eraseDisplay(n[0])
	case 'K':
		s.eraseInLine(n[0])
	case 's':
		s.savedR, s.savedC = s.r, s.c
	case 'u':
		s.r, s.c = s.savedR, s.savedC
	default:
		s.moveCursor(final, n)
	}
}

func (s *Screen) privateMode(final byte) {
	if string(s.params) == "?25" {
		s.hidden = final == 'l'
	}
}

// sgr keeps only what highlights: reverse video and background colours.
func (s *Screen) sgr(n []int) {
	for _, v := range n {
		switch {
		case v == 0:
			s.reverse, s.background = false, false
		case v == 7 || v == 27:
			s.reverse = v == 7
		case v >= 40 && v <= 49:
			s.background = v <= 47
		}
	}
}

// moveCursor handles the cursor movements; every other final byte is ignored.
func (s *Screen) moveCursor(final byte, n []int) {
	one := func(i int) int {
		if i < len(n) && n[i] > 0 {
			return n[i]
		}
		return 1
	}
	switch final {
	case 'H', 'f':
		s.r, s.c = clamp(one(0)-1, s.rows), clamp(one(1)-1, s.cols)
	case 'G':
		s.c = clamp(one(0)-1, s.cols)
	case 'd':
		s.r = clamp(one(0)-1, s.rows)
	default:
		s.moveBy(final, one(0))
	}
}

// moveBy handles CUU, CUD, CUF and CUB.
func (s *Screen) moveBy(final byte, n int) {
	switch final {
	case 'A':
		s.r = clamp(s.r-n, s.rows)
	case 'B':
		s.r = clamp(s.r+n, s.rows)
	case 'C':
		s.c = clamp(s.c+n, s.cols)
	case 'D':
		s.c = clamp(s.c-n, s.cols)
	}
}

// eraseDisplay is ED.
func (s *Screen) eraseDisplay(mode int) {
	switch mode {
	case 0:
		s.eraseLine(s.r, s.c, s.cols)
		for r := s.r + 1; r < s.rows; r++ {
			s.cells[r] = blankRow(s.cols)
		}
	case 1:
		for r := 0; r < s.r; r++ {
			s.cells[r] = blankRow(s.cols)
		}
		s.eraseLine(s.r, 0, s.c+1)
	default:
		s.clearAll()
	}
}

// eraseInLine is EL.
func (s *Screen) eraseInLine(mode int) {
	switch mode {
	case 0:
		s.eraseLine(s.r, s.c, s.cols)
	case 1:
		s.eraseLine(s.r, 0, s.c+1)
	default:
		s.eraseLine(s.r, 0, s.cols)
	}
}

func clamp(v, limit int) int {
	if v < 0 {
		return 0
	}
	if v >= limit {
		return limit - 1
	}
	return v
}

func (s *Screen) eraseLine(r, from, to int) {
	for c := max(from, 0); c < min(to, s.cols); c++ {
		s.cells[r][c] = ' '
	}
}

func (s *Screen) clearAll() {
	for r := range s.cells {
		s.cells[r] = blankRow(s.cols)
	}
}

func (s *Screen) lineFeed() {
	if s.r == s.rows-1 {
		copy(s.cells, s.cells[1:])
		s.cells[s.rows-1] = blankRow(s.cols)
		return
	}
	s.r++
}

func (s *Screen) put(r rune) {
	if s.c >= s.cols {
		s.c = 0
		s.lineFeed()
	}
	if s.reverse || s.background {
		r |= highlightBit
	}
	s.cells[s.r][s.c] = r
	s.c++
}

// Text returns the screen as lines with trailing spaces removed.
func (s *Screen) Text() string {
	s.mu.Lock()
	defer s.mu.Unlock()
	lines := make([]string, s.rows)
	for i, row := range s.cells {
		lines[i] = strings.TrimRight(rowText(row), " ")
	}
	return strings.Join(lines, "\n")
}

// StatusLine returns the last row of the screen, the client's status line:
// what a wait that timed out last saw there.
func (s *Screen) StatusLine() string {
	s.mu.Lock()
	defer s.mu.Unlock()
	if len(s.cells) == 0 {
		return ""
	}
	return strings.TrimSpace(rowText(s.cells[len(s.cells)-1]))
}

// Contains reports whether the current screen shows text on one line.
func (s *Screen) Contains(text string) bool {
	return strings.Contains(s.Text(), text)
}

// Joined returns the screen with every line's content concatenated after
// trimming, so text the TUI wrapped over several rows of one box can be
// searched as one string (used for a contact card link).
func (s *Screen) Joined() string {
	var b strings.Builder
	for _, l := range strings.Split(s.Text(), "\n") {
		b.WriteString(strings.TrimSpace(strings.Trim(strings.TrimSpace(l), "│|")))
	}
	return b.String()
}

// Reset blanks the screen and homes the cursor, keeping the raw output.
// Used before a client restarts on the same terminal, so that the previous
// run's screen cannot satisfy a wait of the new run.
func (s *Screen) Reset() {
	s.mu.Lock()
	defer s.mu.Unlock()
	s.clearAll()
	s.r, s.c, s.savedR, s.savedC = 0, 0, 0, 0
	s.reverse, s.background, s.hidden = false, false, false
	s.state, s.params, s.pending = stGround, nil, nil
}

// Span is a highlighted run of one row (1-based row and first column).
type Span struct {
	Row, Col int
	Text     string
}

// View is one consistent look at the screen; taking it changes nothing.
type View struct {
	Rows, Cols           int
	Text                 string
	CursorRow, CursorCol int // 1-based
	CursorHidden         bool
	Highlights           []Span
}

// View returns the screen, its cursor and its highlighted runs.
func (s *Screen) View() View {
	s.mu.Lock()
	defer s.mu.Unlock()
	v := View{Rows: s.rows, Cols: s.cols, CursorRow: s.r + 1, CursorCol: min(s.c, s.cols-1) + 1, CursorHidden: s.hidden}
	lines := make([]string, s.rows)
	for i, row := range s.cells {
		lines[i] = strings.TrimRight(rowText(row), " ")
		v.Highlights = appendSpans(v.Highlights, i+1, row)
	}
	v.Text = strings.Join(lines, "\n")
	return v
}

func appendSpans(spans []Span, n int, row []rune) []Span {
	for c := 0; c < len(row); c++ {
		from := c
		for c < len(row) && row[c]&highlightBit != 0 {
			c++
		}
		if c == from {
			continue
		}
		if t := strings.TrimSpace(rowText(row[from:c])); t != "" {
			spans = append(spans, Span{n, from + 1, t})
		}
	}
	return spans
}

// Resize changes the size, keeping what fits (the client redraws).
func (s *Screen) Resize(rows, cols int) {
	s.mu.Lock()
	defer s.mu.Unlock()
	cells := make([][]rune, rows)
	for i := range cells {
		cells[i] = blankRow(cols)
		if i < s.rows {
			copy(cells[i], s.cells[i])
		}
	}
	s.cells, s.rows, s.cols = cells, rows, cols
	s.r, s.c = clamp(s.r, rows), clamp(s.c, cols)
}

// RawLen returns the length of the raw output so far: a mark for RawSince.
func (s *Screen) RawLen() int {
	s.mu.Lock()
	defer s.mu.Unlock()
	return s.raw.Len()
}

// RawSince returns the raw output after a mark taken with RawLen.
func (s *Screen) RawSince(mark int) string {
	s.mu.Lock()
	defer s.mu.Unlock()
	r := s.raw.String()
	if mark < 0 || mark > len(r) {
		return ""
	}
	return r[mark:]
}

// Raw returns the output received so far (the rawLimit of NewScreen: 256 MB).
func (s *Screen) Raw() string {
	s.mu.Lock()
	defer s.mu.Unlock()
	return s.raw.String()
}
