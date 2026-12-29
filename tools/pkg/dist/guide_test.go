// SPDX-License-Identifier: Apache-2.0
package dist

import (
	"os"
	"regexp"
	"strings"
	"testing"
)

// Switches that are not option keys, with where each is read.
var guideSwitches = map[string]string{
	"data": "src/UmbraVox/App/Options.hs", "config": "src/UmbraVox/App/Options.hs",
	"version": "app/umbravox/Main.hs", "help": "app/umbravox/Main.hs",
	"role": "app/umbravox/Main.hs", "host": "src/UmbraVox/Runtime/RelayNode.hs",
	"port": "src/UmbraVox/Runtime/RelayNode.hs", "key-file": "src/UmbraVox/Runtime/RelayNode.hs",
	"list": "src/UmbraVox/Runtime/BootstrapSign.hs",
}

func readRepo(t *testing.T, p string) string {
	b, err := os.ReadFile("../../../" + p)
	if err != nil {
		t.Fatal(err)
	}
	return string(b)
}

func captures(pattern, text string) []string {
	out := []string{}
	for _, m := range regexp.MustCompile(pattern).FindAllStringSubmatch(text, -1) {
		out = append(out, m[1])
	}
	return out
}

// guideNames is every option the guide names: switches, and configuration
// keys on indented "key = value" lines or in code spans.
func guideNames(guide string) []string {
	names := []string{}
	for _, n := range captures(`(?:^|[\s\x60])--([a-z][a-z-]*)`, guide) {
		if _, ok := guideSwitches[n]; !ok {
			names = append(names, strings.ReplaceAll(n, "-", "_"))
		}
	}
	for _, re := range []string{`(?m)^    ([a-z_]+) = `, "\x60([a-z_]+) = [^\x60]*\x60", "\x60([a-z]+_[a-z_]+)\x60"} {
		names = append(names, captures(re, guide)...)
	}
	return names
}

// The option names USER-GUIDE.md gives are ones the program reads (UAT-32).
func TestUserGuideOptionNames(t *testing.T) {
	for name, file := range guideSwitches {
		if !strings.Contains(readRepo(t, file), `"--`+name+`"`) {
			t.Errorf("--%s is not read by %s", name, file)
		}
	}
	known := map[string]bool{"key": true} // "key = value", the line format
	for _, k := range captures(`(?:(?:str|int|flag|oneOf)Key|OptionKey) "([a-z_]+)"`, readRepo(t, "src/UmbraVox/App/Options.hs")) {
		known[k] = true
	}
	names := guideNames(readRepo(t, "doc/USER-GUIDE.md"))
	if len(names) < 8 {
		t.Fatalf("only %d option names found in the guide", len(names))
	}
	for _, n := range names {
		if !known[n] {
			t.Errorf("USER-GUIDE.md names %q, which is no option", n)
		}
	}
}
