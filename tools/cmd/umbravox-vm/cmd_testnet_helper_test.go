// SPDX-License-Identifier: Apache-2.0
package main

import (
	"os"
	"path/filepath"
	"strings"
	"testing"
)

// The helper scenarios are registered and valid; only the restart one lets a
// VM reboot.
func TestHelperScenarios(t *testing.T) {
	for _, n := range []string{"helper", "address-change", "one-helper"} {
		sc, ok := tnScenarios[n]
		if !ok {
			t.Fatalf("%s is not registered", n)
		}
		if err := sc.topo.Validate(); err != nil {
			t.Errorf("%s: %v", n, err)
		}
		if sc.reboots != (n == "helper") {
			t.Errorf("%s: reboots = %v", n, sc.reboots)
		}
	}
}

func repoText(t *testing.T, path string) string {
	t.Helper()
	b, err := os.ReadFile(filepath.Join("..", "..", "..", path))
	if err != nil {
		t.Fatal(err)
	}
	return string(b)
}

// What h1 runs is what the guide says, and the unit keeps its restrictions.
func TestHelperGuideAndUnit(t *testing.T) {
	guide := repoText(t, "doc/RUN-A-HELPER.md")
	for _, want := range []string{helperUserCmd, helperDirCmd, helperCodeCmd,
		"relay_key_file = " + helperData + "/relay.key", "systemctl enable --now " + helperUnit} {
		if !strings.Contains(guide, want) {
			t.Errorf("the guide lacks %q", want)
		}
	}
	unit := repoText(t, "packaging/linux-x86_64/umbravox-helper.service")
	for _, want := range []string{"User=umbravox", "NoNewPrivileges=yes", "ProtectSystem=strict",
		"PrivateTmp=yes", "StateDirectory=umbravox-helper", "MemoryMax=", "LimitNOFILE=",
		"Restart=always", "WantedBy=multi-user.target"} {
		if !strings.Contains(unit, "\n"+want) {
			t.Errorf("the unit lacks %q", want)
		}
	}
}

func TestEntryCodeIsTakenFromTheOutput(t *testing.T) {
	got, err := entryCode("review notice\numbravox://entry#abc_-1\n")
	if err != nil || got != "umbravox://entry#abc_-1" {
		t.Fatalf("%q %v", got, err)
	}
	if _, err := entryCode("relay: key file must be mode 0600\n"); err == nil {
		t.Fatal("an output without a code was accepted")
	}
}
