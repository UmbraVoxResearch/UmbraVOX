// SPDX-License-Identifier: Apache-2.0
package main

import (
	"fmt"
	"os"
	"path/filepath"
	"sort"
	"strings"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/log"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/repo"
)

// Workflow gate (2026-12-15).  Owner decision of 2026-12-15: hosted CI runs
// only for release tags (or by hand).  An invalid workflow file defeats that:
// GitHub cannot read its triggers and records a failed run on every push
// (ci-nightly.yml did so from 011f9ca1 until this gate, because a step name
// held an unquoted ": ").  The tools have no YAML library (no external
// dependencies), so the gate checks the failure class that occurred and the
// trigger policy itself, both fail-closed:
//
//   - a plain (unquoted) single-line value containing ": " or ending in ":"
//     is a YAML error ("mapping values are not allowed here");
//   - the top-level "on:" block may only name workflow_dispatch, or push
//     restricted to tags (vX.Y.Z...); push to branches is allowed only for
//     publish-seed.yml (seed-upload-*, AGENTS.md); pull_request, schedule and
//     every other event are refused.

var workflowBranchPushAllowed = map[string]string{
	"publish-seed.yml": "seed-upload-*",
}

func checkWorkflows() int {
	log.Info(tag, "Checking GitHub workflow files (parseable values; triggers: release tags, seed upload, manual only)...")
	root, err := repo.Root()
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	problems, n, err := workflowProblems(root)
	if err != nil {
		log.Fail(tag, "Workflow check cannot be performed: "+err.Error())
		return 1
	}
	if n == 0 {
		log.Fail(tag, "Workflow check: no workflow file found in .github/workflows (nothing checked is not a pass)")
		return 1
	}
	if len(problems) > 0 {
		for _, p := range problems {
			fmt.Fprintf(os.Stderr, "  %s\n", p)
		}
		log.Fail(tag, fmt.Sprintf("Workflows: %d problem(s)", len(problems)))
		return 1
	}
	log.OK(tag, fmt.Sprintf("Workflows: passed (%d files; triggers limited to release tags, seed upload and manual dispatch)", n))
	return 0
}

func workflowProblems(root string) ([]string, int, error) {
	dir := filepath.Join(root, ".github", "workflows")
	entries, err := os.ReadDir(dir)
	if err != nil {
		return nil, 0, err
	}
	var problems []string
	n := 0
	var names []string
	for _, e := range entries {
		if !e.IsDir() && (strings.HasSuffix(e.Name(), ".yml") || strings.HasSuffix(e.Name(), ".yaml")) {
			names = append(names, e.Name())
		}
	}
	sort.Strings(names)
	for _, name := range names {
		data, err := os.ReadFile(filepath.Join(dir, name))
		if err != nil {
			return nil, 0, err
		}
		n++
		problems = append(problems, workflowFileProblems(name, string(data))...)
	}
	return problems, n, nil
}

// yamlPlainValueProblem reports a block-mapping line whose unquoted value
// YAML cannot parse.  Lines inside block scalars (| or >) are skipped by the
// caller.
func yamlPlainValueProblem(line string) bool {
	t := strings.TrimSpace(line)
	t = strings.TrimPrefix(t, "- ")
	i := strings.Index(t, ": ")
	if i <= 0 || strings.ContainsAny(t[:i], " \"'{[") {
		return false
	}
	v := strings.TrimSpace(t[i+2:])
	if j := strings.Index(v, " #"); j >= 0 {
		v = strings.TrimSpace(v[:j])
	}
	if v == "" || strings.HasPrefix(v, "#") {
		return false
	}
	switch v[0] {
	case '"', '\'', '|', '>', '[', '{', '&', '*', '!':
		return false
	}
	return strings.Contains(v, ": ") || strings.HasSuffix(v, ":")
}

func workflowFileProblems(name, data string) []string {
	var problems []string
	lines := strings.Split(data, "\n")
	blockIndent := -1 // indentation of the key that opened a block scalar
	for i, line := range lines {
		indent := len(line) - len(strings.TrimLeft(line, " "))
		t := strings.TrimSpace(line)
		if blockIndent >= 0 {
			if t == "" || indent > blockIndent {
				continue
			}
			blockIndent = -1
		}
		if t == "" || strings.HasPrefix(t, "#") {
			continue
		}
		if yamlPlainValueProblem(line) {
			problems = append(problems, fmt.Sprintf("%s:%d: unquoted value contains \": \" (YAML error; GitHub then fails a run on every push): quote it", name, i+1))
		}
		if strings.HasSuffix(t, "|") || strings.HasSuffix(t, ">") || strings.HasSuffix(t, "|-") || strings.HasSuffix(t, ">-") {
			blockIndent = indent
		}
	}

	// The top-level "on:" block.
	start := -1
	for i, line := range lines {
		if line == "on:" || strings.HasPrefix(line, "on:") || line == "\"on\":" || line == "true:" {
			start = i
			break
		}
	}
	if start < 0 {
		return append(problems, fmt.Sprintf("%s: no top-level on: block", name))
	}
	if rest := strings.TrimSpace(strings.TrimPrefix(lines[start], "on:")); rest != "" && !strings.HasPrefix(rest, "#") {
		return append(problems, fmt.Sprintf("%s:%d: inline on: %q; write the triggers as a block so they can be checked", name, start+1, rest))
	}
	event := ""
	pushKeys := map[string]bool{}
	pushBranches := []string{}
	pushTags := []string{}
	listKey := ""
	for i := start + 1; i < len(lines); i++ {
		line := lines[i]
		t := strings.TrimSpace(line)
		if t == "" || strings.HasPrefix(t, "#") {
			continue
		}
		indent := len(line) - len(strings.TrimLeft(line, " "))
		if indent == 0 {
			break
		}
		if indent == 2 {
			event = strings.TrimSuffix(strings.Fields(t)[0], ":")
			switch event {
			case "workflow_dispatch", "push":
			default:
				problems = append(problems, fmt.Sprintf("%s:%d: trigger %q not allowed (only release tags, seed upload and workflow_dispatch; owner decision 2026-12-15)", name, i+1, event))
			}
			continue
		}
		if event != "push" {
			continue
		}
		if strings.HasPrefix(t, "- ") {
			v := strings.Trim(strings.TrimSpace(strings.TrimPrefix(t, "- ")), "\"'")
			switch listKey {
			case "tags":
				pushTags = append(pushTags, v)
			case "branches":
				pushBranches = append(pushBranches, v)
			}
			continue
		}
		k := strings.TrimSuffix(strings.Fields(t)[0], ":")
		pushKeys[k] = true
		listKey = k
		if inline := strings.TrimSpace(strings.TrimPrefix(t, k+":")); strings.HasPrefix(inline, "[") {
			for _, v := range strings.Split(strings.Trim(inline, "[]"), ",") {
				v = strings.Trim(strings.TrimSpace(v), "\"'")
				if k == "tags" {
					pushTags = append(pushTags, v)
				} else if k == "branches" {
					pushBranches = append(pushBranches, v)
				}
			}
		}
	}
	if pushKeys["push"] || len(pushKeys) > 0 || len(pushTags) > 0 || len(pushBranches) > 0 {
		for k := range pushKeys {
			if k != "tags" && k != "branches" {
				problems = append(problems, fmt.Sprintf("%s: push filter %q not allowed (tags only)", name, k))
			}
		}
		for _, tg := range pushTags {
			if !strings.HasPrefix(tg, "v[0-9]") {
				problems = append(problems, fmt.Sprintf("%s: push tag pattern %q is not a release tag pattern (v[0-9]...)", name, tg))
			}
		}
		allowed, ok := workflowBranchPushAllowed[name]
		for _, b := range pushBranches {
			if !ok || b != allowed {
				problems = append(problems, fmt.Sprintf("%s: push to branch %q not allowed (only %s may push-trigger on %q)", name, b, "publish-seed.yml", "seed-upload-*"))
			}
		}
	}
	if strings.Contains(data, "\n  push:") && len(pushTags) == 0 && len(pushBranches) == 0 {
		problems = append(problems, fmt.Sprintf("%s: push trigger without a tags (or allowed branches) filter runs on every push", name))
	}
	return problems
}
