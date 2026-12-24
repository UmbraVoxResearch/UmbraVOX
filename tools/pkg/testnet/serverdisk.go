// SPDX-License-Identifier: Apache-2.0

package testnet

// The search of a server role's disk (UAT-26): what a relay or a starting
// node keeps after it served two clients.

import (
	"encoding/hex"
	"fmt"
	"regexp"
	"strings"
)

// Needle is a string that must be on no file of a server, matched without
// regard to case. Raw needles are bytes given as hex.
type Needle struct {
	Label, Text string
	Raw         bool
}

// FingerprintNeedles are the written forms of a fingerprint given as the
// colon-grouped text of the identity panel: that text, the plain hex, the
// eight digits statuses show and the 32 bytes themselves.
func FingerprintNeedles(who, fp string) ([]Needle, error) {
	plain := strings.ReplaceAll(fp, ":", "")
	if b, err := hex.DecodeString(plain); err != nil || len(b) != 32 {
		return nil, fmt.Errorf("%s: %q is not a full fingerprint", who, fp)
	}
	return []Needle{
		{who + "'s fingerprint as shown", fp, false},
		{who + "'s fingerprint in hex", plain, false},
		{who + "'s short fingerprint", plain[:8], false},
		{who + "'s fingerprint bytes", plain, true},
	}, nil
}

var needleText = regexp.MustCompile(`^[A-Za-z0-9 :._-]{6,}$`)

// pattern is the grep argument of the needle.
func (n Needle) pattern() (string, error) {
	if !needleText.MatchString(n.Text) {
		return "", fmt.Errorf("%s: %q cannot be searched for", n.Label, n.Text)
	}
	if !n.Raw {
		return "-F -i -e " + ShellQuote(n.Text), nil
	}
	b, err := hex.DecodeString(n.Text)
	if err != nil || len(b) == 0 {
		return "", fmt.Errorf("%s: not hex", n.Label)
	}
	var p strings.Builder
	for _, c := range b {
		fmt.Fprintf(&p, `\x%02x`, c)
	}
	return "-P -e " + ShellQuote(p.String()), nil
}

// serverTrees are the writable trees of a test VM; the journal is dumped
// into /run so the same search reads it. /output (the harness's share) is
// not the server's disk.
const serverTrees = "/work /tmp /var /root /home /etc /run /dev/shm"

// ServerDiskScript fails when any needle is in a file or the journal of the
// VM. Controls: a planted marker is found in four trees and in the journal,
// planted bytes are found by the byte search, and productText is found in
// productFile, a file the product wrote (an empty text: the file's own
// first 32 bytes). The files, the event names of the log and the log lines
// naming peers go to /output/server-disk.txt.
func ServerDiskScript(mark, productFile, productText string, peers []string, needles []Needle) (string, error) {
	if !uatWord.MatchString(mark) || len(needles) == 0 {
		return "", fmt.Errorf("bad control marker %q or no needle", mark)
	}
	var b strings.Builder
	fmt.Fprintf(&b, `find_() { LC_ALL=C grep -r -a -l -D skip "$@" %s 2>/dev/null; true; }
for d in /work/data /var/log /tmp /run; do printf '%%s\n' %s > "$d/.tn-control" || exit 1; done
logger %s || exit 1
journalctl --sync
journalctl -a --no-pager > /run/tn-journal.txt || { echo "control: no journal"; exit 1; }
hits=$(find_ -F -e %s)
for f in /work/data/.tn-control /var/log/.tn-control /tmp/.tn-control /run/.tn-control /run/tn-journal.txt; do
    printf '%%s\n' "$hits" | grep -qx "$f" || { echo "control: the planted marker is not found in $f"; exit 1; }
done
printf '\000\377\021\356tn' > /tmp/.tn-bytes
find_ -P -e '\x00\xff\x11\xee' | grep -qx /tmp/.tn-bytes || { echo "control: the byte search finds nothing"; exit 1; }
rm -f /work/data/.tn-control /var/log/.tn-control /tmp/.tn-control /run/.tn-control /tmp/.tn-bytes
want=%s
[ -n "$want" ] || want=$(head -c 32 %s)
[ -n "$want" ] && find_ -F -e "$want" | grep -qx %s || { echo "control: the product's own file %s is not found by the search"; exit 1; }
{ echo "== files under /work/data"; find /work/data -type f -printf '%%s %%p\n'
  echo "== event names in the log"; grep -o '\] [a-z_]*\.[a-z_.]*' /work/data/umbravox.log 2>/dev/null | sort | uniq -c
  echo "== lines naming a client address"
`, serverTrees, ShellQuote(mark), ShellQuote(mark), ShellQuote(mark), ShellQuote(productText),
		ShellQuote(productFile), ShellQuote(productFile), productFile)
	for _, p := range peers {
		fmt.Fprintf(&b, "  grep -a -h -F -e %s /work/data/umbravox.log /run/tn-journal.txt 2>/dev/null | head -8\n", ShellQuote(p))
	}
	b.WriteString("} > /output/server-disk.txt\nbad=0\n")
	for _, n := range needles {
		p, err := n.pattern()
		if err != nil {
			return "", err
		}
		fmt.Fprintf(&b, "h=$(find_ %s); [ -z \"$h\" ] || { echo %s; echo \"$h\"; bad=1; }\n",
			p, ShellQuote("on disk: "+n.Label+" in"))
	}
	b.WriteString("[ $bad = 0 ] && echo 'nothing found; controls passed'\nexit $bad\n")
	return b.String(), nil
}
