// SPDX-License-Identifier: Apache-2.0
package main

import (
	"slices"
	"strings"
	"testing"
)

func gateNames(gates []checkGate) []string {
	var out []string
	for _, g := range gates {
		out = append(out, g.name)
	}
	return out
}

// The full run is pinned: a gate that is removed, reordered or added without
// this list changing fails here.
func TestCheckFullRunIsEveryGateInOrder(t *testing.T) {
	want := strings.Fields("lint format license complexity warning-gate isa-baseline " +
		"generated-headers generated-drift extracted-drift provenance workflows " +
		"mvp-reachability assurance oracle-assurance sbom dist")
	if got := gateNames(fullRunGates("")); !slices.Equal(got, want) {
		t.Fatalf("full run = %v, want %v", got, want)
	}
}

// timesInAGroup counts, per gate name, how often the two groups run it.
func timesInAGroup() map[string]int {
	n := map[string]int{}
	for _, group := range []string{checkGroupBuilt, checkGroupOther} {
		for _, name := range gateNames(fullRunGates(group)) {
			n[name]++
		}
	}
	return n
}

// Every gate is in exactly one group, except pre-release, which is in no run.
func TestCheckGroupsPartitionTheGates(t *testing.T) {
	grouped := timesInAGroup()
	seen := map[string]bool{}
	for _, g := range checkGates {
		if seen[g.name] {
			t.Errorf("gate %s has two rows", g.name)
		}
		seen[g.name] = true
		want := 1
		if g.name == "pre-release" {
			want = 0
		}
		if grouped[g.name] != want {
			t.Errorf("gate %s is in %d groups, want %d", g.name, grouped[g.name], want)
		}
		if g.needsBuild && g.group != checkGroupBuilt {
			t.Errorf("gate %s reads what a build left and is not in group %s", g.name, checkGroupBuilt)
		}
		if g.run == nil {
			t.Errorf("gate %s has nothing to run", g.name)
		}
	}
}

// What reads dist/ or the build's objects, and what is report-only, is pinned.
func TestCheckGateProperties(t *testing.T) {
	var needs, report []string
	for _, g := range checkGates {
		if g.needsBuild {
			needs = append(needs, g.name)
		}
		if g.reportOnly != "" {
			report = append(report, g.name)
		}
	}
	if !slices.Equal(needs, []string{"isa-baseline", "dist"}) {
		t.Errorf("gates that need the build: %v", needs)
	}
	if !slices.Equal(report, []string{"generated-drift"}) {
		t.Errorf("report-only gates: %v", report)
	}
}

func TestCheckRunGatesVerdict(t *testing.T) {
	var ran []string
	fake := func(name string, code int, reportOnly string) checkGate {
		return checkGate{name: name, reportOnly: reportOnly, run: func(bool) int {
			ran = append(ran, name)
			return code
		}}
	}
	if c := runGates([]checkGate{fake("a", 3, ""), fake("b", 0, "")}, false); c != 3 {
		t.Errorf("a red gate before a green one: exit %d, want 3", c)
	}
	if !slices.Equal(ran, []string{"a", "b"}) {
		t.Errorf("ran %v: a failure must not stop the run", ran)
	}
	if c := runGates([]checkGate{fake("r", 1, "report-only")}, false); c != 0 {
		t.Errorf("a report-only failure: exit %d, want 0", c)
	}
}

func TestParseCheckArgs(t *testing.T) {
	ok := map[string]checkRequest{
		"":                    {},
		"lint":                {gate: "lint"},
		"--group 1":           {group: "1"},
		"--group 2 --direct":  {group: "2"},
		"license --fix":       {gate: "license", fix: true},
		"--fix --direct dist": {gate: "dist", fix: true},
	}
	for line, want := range ok {
		got, err := parseCheckArgs(strings.Fields(line))
		if err != nil || got != want {
			t.Errorf("%q: %+v, %v; want %+v", line, got, err, want)
		}
	}
	for _, line := range []string{"--group", "--group 3", "--group all", "lint --group 1"} {
		if _, err := parseCheckArgs(strings.Fields(line)); err == nil {
			t.Errorf("%q was accepted", line)
		}
	}
	if c := runCheck([]string{"no-such-gate"}); c != 2 {
		t.Errorf("unknown gate: exit %d, want 2", c)
	}
}
