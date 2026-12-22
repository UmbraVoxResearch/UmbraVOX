// SPDX-License-Identifier: Apache-2.0
package dist

import (
	"slices"
	"testing"
)

// Rows and names that come from maps are listed in the same order every time.
func TestSecondBuildOnlyRowsAreOrdered(t *testing.T) {
	var second []Artifact
	for _, id := range []string{"f", "b", "e", "a", "d", "c"} {
		second = append(second, Artifact{Target: id})
	}
	for range 50 {
		rows, _ := CompareArtifacts(nil, second)
		var got []string
		for _, r := range rows {
			got = append(got, r.Target)
		}
		if want := []string{"a", "b", "c", "d", "e", "f"}; !slices.Equal(got, want) {
			t.Fatalf("rows in order %v", got)
		}
	}
}

func TestMissingFieldsAreOrdered(t *testing.T) {
	want := []string{"abi", "arch", "artifact", "builder", "os", "package", "profile", "smoke", "status"}
	for range 50 {
		if got := (Target{}).missingFields(); !slices.Equal(got, want) {
			t.Fatalf("names in order %v", got)
		}
	}
}
