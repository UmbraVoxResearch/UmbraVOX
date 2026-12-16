// SPDX-License-Identifier: Apache-2.0
package main

import (
	"os"
	"path/filepath"
	"testing"
)

const shardFixture = `# comment
[crypto] scope=mvp deadline=1200
sha256

[groups] scope=post-mvp deadline=300
chat-groups
`

func TestParseShardHeaders(t *testing.T) {
	shards, err := parseShardHeaders(shardFixture)
	if err != nil {
		t.Fatal(err)
	}
	want := []testShard{{"crypto", "mvp", 1200}, {"groups", "post-mvp", 300}}
	if len(shards) != len(want) {
		t.Fatalf("got %v", shards)
	}
	for i := range want {
		if shards[i] != want[i] {
			t.Errorf("shard %d: got %v, want %v", i, shards[i], want[i])
		}
	}
}

func TestParseShardHeadersFailsClosed(t *testing.T) {
	for name, text := range map[string]string{
		"no shards":     "# only a comment\nsha256\n",
		"bad scope":     "[a] scope=maybe deadline=10\n",
		"zero deadline": "[a] scope=mvp deadline=0\n",
		"no deadline":   "[a] scope=mvp\n",
		"empty name":    "[] scope=mvp deadline=10\n",
		"duplicate":     "[a] scope=mvp deadline=10\nx\n[a] scope=mvp deadline=10\ny\n",
	} {
		if _, err := parseShardHeaders(text); err == nil {
			t.Errorf("%s: accepted", name)
		}
	}
}

func TestShardResults(t *testing.T) {
	shards := []testShard{{"a", "mvp", 10}, {"b", "mvp", 10}, {"c", "post-mvp", 10}, {"d", "mvp", 10}}
	vmLog := `SHARD-RUN 41
SHARD-RESULT a scope=mvp rc=0 secs=3 limit=10
SHARD-RESULT d scope=mvp rc=0 secs=3 limit=10
SHARD-RUN 42
SHARD-BUILD ok secs=20
SHARD-RESULT a scope=mvp rc=0 secs=5 limit=10
SHARD-RESULT b scope=mvp rc=124 secs=10 limit=10
SHARD-RESULT c scope=post-mvp rc=1 secs=4 limit=10
`
	got := shardResults(shards, vmLog, "42")
	want := map[string]string{"a": "passed", "b": "timed out", "c": "failed", "d": "not run"}
	for _, r := range got {
		if r.Status != want[r.Shard.Name] {
			t.Errorf("%s: got %q, want %q", r.Shard.Name, r.Status, want[r.Shard.Name])
		}
	}
	all, mvp := shardVerdict(got)
	if all || mvp {
		t.Errorf("verdict all=%v mvp=%v, want false false", all, mvp)
	}
}

// A log from an earlier run (another nonce, or none) counts for nothing.
func TestShardResultsIgnoreOtherRuns(t *testing.T) {
	shards := []testShard{{"a", "mvp", 10}}
	stale := "SHARD-RUN 1\nSHARD-RESULT a scope=mvp rc=0 secs=1 limit=10\n"
	for _, nonce := range []string{"2", ""} {
		if r := shardResults(shards, stale, nonce); r[0].Status != "not run" {
			t.Errorf("nonce %q: got %q, want not run", nonce, r[0].Status)
		}
	}
	noMarker := "SHARD-RESULT a scope=mvp rc=0 secs=1 limit=10\n"
	if r := shardResults(shards, noMarker, "2"); r[0].Status != "not run" {
		t.Errorf("no marker: got %q, want not run", r[0].Status)
	}
}

func TestShardVerdictPostMVPOnly(t *testing.T) {
	results := []shardResult{
		{Shard: testShard{"a", "mvp", 10}, Status: "passed"},
		{Shard: testShard{"g", "post-mvp", 10}, Status: "failed"},
	}
	all, mvp := shardVerdict(results)
	if all || !mvp {
		t.Errorf("verdict all=%v mvp=%v, want false true", all, mvp)
	}
}

// The committed shard file parses (the test binary checks its suites).
func TestRepositoryShardFileParses(t *testing.T) {
	text, err := os.ReadFile(filepath.Join("..", "..", "..", "test", "shards.txt"))
	if err != nil {
		t.Fatal(err)
	}
	if _, err := parseShardHeaders(string(text)); err != nil {
		t.Fatal(err)
	}
}
