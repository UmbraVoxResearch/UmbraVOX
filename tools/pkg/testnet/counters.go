// SPDX-License-Identifier: Apache-2.0

package testnet

import (
	"fmt"
	"regexp"
	"strings"
)

// nftIdent is a plain identifier nft accepts as a chain name: a lower-case
// letter, then lower-case letters, digits and hyphens.
var nftIdent = regexp.MustCompile(`^[a-z][a-z0-9-]*$`)

// nftRule is one match expression of a counter rule: nft's own words,
// numbers and dots; nothing that could end the rule or the script (no
// semicolon, newline, quote, brace or backslash).
var nftRule = regexp.MustCompile(`^[a-zA-Z0-9 .=-]+$`)

// CounterScript returns the control script that counts, in the bridge
// family chain chain of table tn on the network VM, the packets that enter
// the bridge from client's port and match rules (nftables match
// expressions, one rule with a counter each). The table and the chain are
// made when missing and the chain is flushed first, so a counter starts at
// zero however often the script runs. The chain name must be a plain
// identifier that is not a word of nft's grammar (a keyword is a syntax
// error there, and a quoted name is refused as well; 2026-12-19).
func CounterScript(chain, client string, rules ...string) (string, error) {
	if !nftIdent.MatchString(chain) || nftKeywords[chain] {
		return "", fmt.Errorf("bad nft chain name %q", chain)
	}
	if !ident(client, 8) {
		return "", fmt.Errorf("bad client name %q", client)
	}
	if len(rules) == 0 {
		return "", fmt.Errorf("no rule for chain %s", chain)
	}
	var b strings.Builder
	fmt.Fprintf(&b, "nft list table bridge %s >/dev/null 2>&1 || nft add table bridge %s\n", tnTable, tnTable)
	fmt.Fprintf(&b, "nft list chain bridge %s %s >/dev/null 2>&1 || nft add chain bridge %s %s '{ type filter hook prerouting priority 0; policy accept; }'\n",
		tnTable, chain, tnTable, chain)
	fmt.Fprintf(&b, "nft flush chain bridge %s %s\n", tnTable, chain)
	for _, rule := range rules {
		if !nftRule.MatchString(rule) {
			return "", fmt.Errorf("bad nft rule %q", rule)
		}
		fmt.Fprintf(&b, "nft add rule bridge %s %s iifname \"$(cat /run/tn/nic-%s)\" %s counter\n", tnTable, chain, client, rule)
	}
	return b.String(), nil
}

// CountScript returns the control script that lists a counter chain; the
// harness sums its rules' counters (ChainCounts).
func CountScript(chain string) (string, error) {
	if !nftIdent.MatchString(chain) || nftKeywords[chain] {
		return "", fmt.Errorf("bad nft chain name %q", chain)
	}
	return fmt.Sprintf("nft list chain bridge %s %s", tnTable, chain), nil
}

var counterRe = regexp.MustCompile(`counter packets ([0-9]+)`)

// ChainCounts sums the packet counters in the output of CountScript.
func ChainCounts(out string) (int, error) {
	total, n := 0, 0
	for _, m := range counterRe.FindAllStringSubmatch(out, -1) {
		v := 0
		if _, err := fmt.Sscanf(m[1], "%d", &v); err != nil {
			return 0, err
		}
		total += v
		n++
	}
	if n == 0 {
		return 0, fmt.Errorf("no counter in the chain")
	}
	return total, nil
}

// ChainRuleCounts returns the packet counter of each rule of a chain
// listing, in the order the rules were added (a chain with rules that
// overlap sums to more than ChainCounts would; it is for a breakdown).
func ChainRuleCounts(out string) ([]int, error) {
	var counts []int
	for _, m := range counterRe.FindAllStringSubmatch(out, -1) {
		v := 0
		if _, err := fmt.Sscanf(m[1], "%d", &v); err != nil {
			return nil, err
		}
		counts = append(counts, v)
	}
	if len(counts) == 0 {
		return nil, fmt.Errorf("no counter in the chain")
	}
	return counts, nil
}
