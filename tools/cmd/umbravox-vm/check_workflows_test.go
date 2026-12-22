// SPDX-License-Identifier: Apache-2.0
package main

import (
	"slices"
	"strings"
	"testing"
)

func TestWorkflowFileProblems(t *testing.T) {
	const notAllowed = " not allowed (only release tags, seed upload and workflow_dispatch; owner decision 2026-12-15)"
	const unquoted = ": unquoted value contains \": \" (YAML error; GitHub then fails a run on every push): quote it"
	const unfiltered = "w.yml: push trigger without a tags (or allowed branches) filter runs on every push"
	branch := func(file, b string) string {
		return file + ": push to branch \"" + b + "\" not allowed (only publish-seed.yml may push-trigger on \"seed-upload-*\")"
	}
	for _, c := range []struct {
		name, file, data string
		want             []string
	}{
		{"dispatch only", "w.yml", "on:\n  workflow_dispatch:\njobs:\n  a: b\n", nil},
		{"release tags", "w.yml", "on:\n  push:\n    tags:\n      - 'v[0-9]*'\n", nil},
		{"inline tags", "w.yml", "on: # why\n  push:\n    tags: [\"v[0-9]+\", 'v[0-9]-*']\n", nil},
		{"seed branch", "publish-seed.yml", "on:\n  push:\n    branches:\n      - \"seed-upload-*\"\n", nil},
		{"other events", "w.yml", "on:\n  pull_request:\n    branches: [main]\n  schedule:\n    - cron: x\n", []string{
			"w.yml:2: trigger \"pull_request\"" + notAllowed, "w.yml:4: trigger \"schedule\"" + notAllowed}},
		{"no on block", "w.yml", "name: a: b\n", []string{"w.yml:1" + unquoted, "w.yml: no top-level on: block"}},
		{"inline on", "w.yml", "on: [push]\n", []string{"w.yml:1: inline on: \"[push]\"; write the triggers as a block so they can be checked"}},
		{"quoted on key", "w.yml", "\"on\":\n  push:\n", []string{"w.yml:1: inline on: \"\\\"on\\\":\"; write the triggers as a block so they can be checked"}},
		{"push without filter", "w.yml", "on:\n  push:\n", []string{unfiltered}},
		{"bad filter, tag, branch", "w.yml", "on:\n  push:\n    paths:\n      - a\n    tags:\n      - x*\n    branches: [main, seed-upload-*]\n", []string{
			"w.yml: push filter \"paths\" not allowed (tags only)",
			"w.yml: push tag pattern \"x*\" is not a release tag pattern (v[0-9]...)",
			branch("w.yml", "main"), branch("w.yml", "seed-upload-*")}},
		{"seed file, other branch", "publish-seed.yml", "on:\n  push:\n    branches:\n      - main\n", []string{branch("publish-seed.yml", "main")}},
		{"block scalars are skipped", "w.yml", "on:\n  workflow_dispatch:\nrun: |\n  a: b: c\n\n  d: e: f\nx: >-\n  g: h: i\ny: j: k\n# z: a: b\n- n: s: t\n", []string{
			"w.yml:9" + unquoted, "w.yml:11" + unquoted}},
		{"keys after the block", "w.yml", "on:\n  workflow_dispatch:\n# c\n\njobs:\n  pull_request:\n", nil},
	} {
		if got := workflowFileProblems(c.file, c.data); !slices.Equal(got, c.want) {
			t.Errorf("%s:\n got: %q\nwant: %q", c.name, got, c.want)
		}
	}
}

func TestYAMLPlainValueProblem(t *testing.T) {
	for line, want := range map[string]bool{"name: a: b": true, "- name: ends:": true, "name: 'a: b'": false, "name: a # b: c": false, "a b: c: d": false} {
		if got := yamlPlainValueProblem(line); got != want {
			t.Errorf("%q: %v", line, got)
		}
	}
}

func TestWorkflowProblemsCountsYAMLFiles(t *testing.T) {
	root := t.TempDir()
	if _, _, err := workflowProblems(root); err == nil {
		t.Error("a missing directory is no error")
	}
	writeFiles(t, root, map[string]string{".github/workflows/b.yaml": "x\n", ".github/workflows/a.yml": "y\n", ".github/workflows/c.txt": "z\n"})
	got, n, err := workflowProblems(root)
	if err != nil || n != 2 || len(got) != 2 || !strings.HasPrefix(got[0], "a.yml") {
		t.Errorf("n=%d err=%v %q", n, err, got)
	}
}

// Triggers that the gate does not read are refused: only lines indented by
// two spaces are taken for triggers, so a block indented otherwise would hide
// pull_request or schedule.
func TestWorkflowTriggerIndent(t *testing.T) {
	const want = ": triggers must be indented by two spaces, otherwise they cannot be checked"
	for data, line := range map[string]string{
		"on:\n    pull_request:\n    schedule:\n      - cron: x\njobs:\n": "w.yml:2",
		"on:\n\n  # c\n pull_request:\n":                                  "w.yml:4",
		"on:\n   workflow_dispatch:\n":                                    "w.yml:2",
	} {
		if got := workflowFileProblems("w.yml", data); !slices.Equal(got, []string{line + want}) {
			t.Errorf("%q: %q", data, got)
		}
	}
}
