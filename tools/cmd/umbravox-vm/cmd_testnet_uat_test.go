// SPDX-License-Identifier: Apache-2.0
package main

import (
	"os"
	"regexp"
	"testing"
)

// The UAT scenarios are registered, valid, within 60 minutes and 3 VMs.
func TestUATScenarios(t *testing.T) {
	for _, n := range []string{"uat", "uat-relay"} {
		sc, ok := tnScenarios[n]
		if !ok {
			t.Fatalf("%s is not registered", n)
		}
		if err := sc.topo.Validate(); err != nil {
			t.Errorf("%s: %v", n, err)
		}
		if len(sc.topo.Clients) > 3 || sc.deadline.Minutes() > 60 {
			t.Errorf("%s: %d VMs, %s", n, len(sc.topo.Clients), sc.deadline)
		}
	}
}

// No check is recorded only when it fails: a step's error is never wrapped
// in an `if err != nil` branch that records it and nothing on success.
func TestUATStepsAreRecordedBothWays(t *testing.T) {
	src, err := os.ReadFile("cmd_testnet_uat.go")
	if err != nil {
		t.Fatal(err)
	}
	if regexp.MustCompile(`if err != nil \{\n\t+r\.(step|check)\(`).Match(src) {
		t.Error("a step is recorded on failure only")
	}
}
