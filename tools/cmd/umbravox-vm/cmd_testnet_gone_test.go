// SPDX-License-Identifier: Apache-2.0
package main

import (
	"net"
	"slices"
	"strings"
	"testing"
)

func TestGoneScenario(t *testing.T) {
	sc, ok := tnScenarios["all-servers-gone"]
	if !ok {
		t.Fatal("all-servers-gone is not registered")
	}
	if err := sc.topo.Validate(); err != nil {
		t.Fatal(err)
	}
	if !strings.Contains(readdressScript, goneMovedTo+"/24") {
		t.Error("the address change does not name the new address")
	}
	checkGoneClients(t, sc)
}

// checkGoneClients: server and helpers in three public networks; no app at boot.
func checkGoneClients(t *testing.T, sc tnScenario) {
	t.Helper()
	nets := map[string]bool{}
	for _, c := range sc.topo.Clients {
		if c.Name[0] == 'h' || c.Name[0] == 'r' {
			ip := net.ParseIP(sc.topo.Address(c)).To4()
			if ip == nil || ip.IsPrivate() {
				t.Errorf("%s has no public address", c.Name)
				continue
			}
			nets[ip.Mask(net.CIDRMask(16, 32)).String()] = true
		}
		if o := sc.clients(c); o.StartApp {
			t.Errorf("%s starts at boot", c.Name)
		}
	}
	if len(nets) != 3 {
		t.Errorf("the server and the helpers are in %d networks, not 3", len(nets))
	}
}

func TestGoneStrangers(t *testing.T) {
	got := goneStrangers(map[string]int{"11.1.0.10:7855": 1, "10.77.8.10:7853": 2, "11.1.0.100:1": 1},
		[]string{"11.1.0.10"})
	if want := []string{"10.77.8.10:7853", "11.1.0.100:1"}; !slices.Equal(got, want) {
		t.Fatalf("%v", got)
	}
}

func TestNotDialledAgain(t *testing.T) {
	tnClientAddr["r1"], tnClientAddr["r2"] = "14.1.0.10", "15.1.0.10"
	before := map[string]int{"14.1.0.10:30000": 1, "15.1.0.10:30001": 2}
	now := map[string]int{"14.1.0.10:30000": 2, "15.1.0.10:30001": 2}
	if got := notDialledAgain(before, now, "r1", "r2"); got != "r2" {
		t.Fatalf("%q", got)
	}
	now["15.1.0.10:30001"] = 3
	if got := notDialledAgain(before, now, "r1", "r2"); got != "" {
		t.Fatalf("%q", got)
	}
}
