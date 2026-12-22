// SPDX-License-Identifier: Apache-2.0
package main

import (
	"bufio"
	"bytes"
	"fmt"
	"os"
	"path/filepath"
	"strconv"
	"strings"
	"time"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/log"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/qemu"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/repo"
)

// The required group runs as shards (owner decision 2026-12-16): each shard
// of test/shards.txt is its own test process under its own deadline
// (scripts/test-shards.sh, in the dev VM).  The test binary checks that the
// shards cover the required group exactly once; this side reads the shard
// headers to size the VM deadline and to report every shard as passed,
// failed, timed out or not run.  `./uv test required` still runs the whole
// group in one process.

// shardBuildAllowance is the part of the VM deadline left for booting and
// building before the first shard starts (a cold test build is ~15 min).
const shardBuildAllowance = 30 * time.Minute

type testShard struct {
	Name     string
	Scope    string // "mvp" or "post-mvp"
	Deadline int    // seconds
}

type shardResult struct {
	Shard  testShard
	Status string // passed, failed, timed out, not run
	RC     int
	Secs   int
}

// parseShardHeaders reads the [name] scope=... deadline=... headers of the
// shard file.  Suite lines are the test binary's to check.
func parseShardHeaders(text string) ([]testShard, error) {
	var shards []testShard
	seen := map[string]bool{}
	for i, raw := range strings.Split(text, "\n") {
		line := strings.TrimSpace(raw)
		if !strings.HasPrefix(line, "[") {
			continue
		}
		sh, err := parseShardHeader(line)
		if err != nil {
			return nil, fmt.Errorf("test/shards.txt:%d: %v", i+1, err)
		}
		if seen[sh.Name] {
			return nil, fmt.Errorf("test/shards.txt:%d: duplicate shard %q", i+1, sh.Name)
		}
		seen[sh.Name] = true
		shards = append(shards, sh)
	}
	if len(shards) == 0 {
		return nil, fmt.Errorf("test/shards.txt: no shards")
	}
	return shards, nil
}

func parseShardHeader(line string) (testShard, error) {
	bad := fmt.Errorf(`want "[name] scope=mvp|post-mvp deadline=<seconds>", got %q`, line)
	f := strings.Fields(line)
	if len(f) != 3 || len(f[0]) < 3 || !strings.HasSuffix(f[0], "]") {
		return testShard{}, bad
	}
	scope, n, ok := shardSettings(f[1], f[2])
	if !ok {
		return testShard{}, bad
	}
	return testShard{Name: f[0][1 : len(f[0])-1], Scope: scope, Deadline: n}, nil
}

// shardSettings reads the scope= and deadline= fields of a header.
func shardSettings(scopeField, deadlineField string) (string, int, bool) {
	scope, okS := strings.CutPrefix(scopeField, "scope=")
	secs, okD := strings.CutPrefix(deadlineField, "deadline=")
	n, err := strconv.Atoi(secs)
	known := scope == "mvp" || scope == "post-mvp"
	return scope, n, okS && okD && err == nil && n > 0 && known
}

// shardResults matches the SHARD-RESULT lines that follow this run's
// "SHARD-RUN <nonce>" marker in the VM log to the shards; a shard without
// one did not run (so a log left by an earlier run counts for nothing).
// rc 124 or 137 is timeout(1)'s.
func shardResults(shards []testShard, vmLog, nonce string) []shardResult {
	found := shardResultLines(vmLog, nonce)
	out := make([]shardResult, 0, len(shards))
	for _, sh := range shards {
		r, ok := found[sh.Name]
		r.Shard = sh
		if !ok {
			r.RC = -1
		}
		r.Status = shardStatus(ok, r.RC)
		out = append(out, r)
	}
	return out
}

// shardResultLines reads this run's SHARD-RESULT lines by shard name.
func shardResultLines(vmLog, nonce string) map[string]shardResult {
	found := map[string]shardResult{}
	sc := bufio.NewScanner(strings.NewReader(vmLog))
	sc.Buffer(make([]byte, 1024*1024), 1024*1024)
	inRun := false
	for sc.Scan() {
		f := strings.Fields(sc.Text())
		if len(f) == 2 && f[0] == "SHARD-RUN" {
			inRun = f[1] == nonce
			continue
		}
		if !inRun {
			continue
		}
		if name, r, ok := shardResultLine(f); ok {
			found[name] = r
		}
	}
	return found
}

// shardResultLine reads "SHARD-RESULT name scope=.. rc=N secs=N ..." fields.
func shardResultLine(f []string) (string, shardResult, bool) {
	if len(f) < 5 || f[0] != "SHARD-RESULT" {
		return "", shardResult{}, false
	}
	rc, err1 := strconv.Atoi(strings.TrimPrefix(f[3], "rc="))
	secs, err2 := strconv.Atoi(strings.TrimPrefix(f[4], "secs="))
	return f[1], shardResult{RC: rc, Secs: secs}, err1 == nil && err2 == nil
}

func shardStatus(ran bool, rc int) string {
	switch {
	case !ran:
		return "not run"
	case rc == 0:
		return "passed"
	case rc == 124 || rc == 137:
		return "timed out"
	}
	return "failed"
}

// shardVerdict prints the table and returns whether every shard passed,
// and whether every mvp shard passed.
func shardVerdict(results []shardResult) (all, mvp bool) {
	all, mvp = true, true
	fmt.Println()
	fmt.Printf("%-14s %-9s %-10s %s\n", "SHARD", "SCOPE", "RESULT", "SECONDS (LIMIT)")
	for _, r := range results {
		secs := "-"
		if r.Status != "not run" {
			secs = strconv.Itoa(r.Secs)
		}
		fmt.Printf("%-14s %-9s %-10s %s (%d)\n", r.Shard.Name, r.Shard.Scope, r.Status, secs, r.Shard.Deadline)
		if r.Status != "passed" {
			all = false
			if r.Shard.Scope == "mvp" {
				mvp = false
			}
		}
	}
	return all, mvp
}

// runTestShards is `./uv test` with no suite argument.
func runTestShards() int {
	root, err := repo.Root()
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	shards, err := loadShards(root)
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	deadline := shardVMDeadline(shards)
	log.Info(tag, fmt.Sprintf("required group as %d shards, each its own process (VM deadline %s)",
		len(shards), deadline.Round(time.Minute)))
	nonce := strconv.FormatInt(time.Now().UnixNano(), 10)
	code := execInVM("bash scripts/test-shards.sh "+nonce, qemu.ProfileDev, deadline)
	return shardRunOutcome(root, shards, nonce, code)
}

// loadShards reads the shard headers of test/shards.txt.
func loadShards(root string) ([]testShard, error) {
	text, err := os.ReadFile(filepath.Join(root, "test", "shards.txt"))
	if err != nil {
		return nil, fmt.Errorf("cannot read test/shards.txt: %v", err)
	}
	return parseShardHeaders(string(text))
}

// shardVMDeadline is the build allowance plus every shard's deadline and 30 s.
func shardVMDeadline(shards []testShard) time.Duration {
	deadline := shardBuildAllowance
	for _, sh := range shards {
		deadline += time.Duration(sh.Deadline+30) * time.Second
	}
	return deadline
}

// shardRunOutcome prints the table of the finished VM job (exit status code)
// from its log and returns the gate's exit status.
func shardRunOutcome(root string, shards []testShard, nonce string, code int) int {
	vmLog, err := os.ReadFile(filepath.Join(root, "build", "vm-output", "vm-exec.log"))
	if err != nil {
		log.Fail(tag, fmt.Sprintf("cannot read the VM log: %v", err))
		return 1
	}
	all, mvp := shardVerdict(shardResults(shards, string(vmLog), nonce))
	if bytes.Contains(vmLog, []byte("SHARD-BUILD failed")) {
		log.Fail(tag, "the build before the shards failed or drew a GHC warning (zero-warning rule, M40.71b); its full log is build/vm-output/cabal-build.log, no shard ran")
	}
	if all && code == 0 {
		log.OK(tag, "required group: every shard passed")
		return 0
	}
	switch {
	case all:
		log.Fail(tag, fmt.Sprintf("required group: FAILED (every shard passed, but the VM job exited %d)", code))
	case mvp:
		log.Fail(tag, "required group: FAILED (every mvp shard passed; a post-mvp shard did not)")
	default:
		log.Fail(tag, "required group: FAILED")
	}
	if code == 0 {
		code = 1
	}
	return code
}
