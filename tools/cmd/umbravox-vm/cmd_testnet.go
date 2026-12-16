// SPDX-License-Identifier: Apache-2.0
package main

// ./uv vm testnet <scenario>: the MVP-09 integration test network
// (doc/recovery/TESTNET.md; owner decision 2026-12-16: separate VMs without
// root on the host, and a DNS server image that serves only the test VMs).
//
// Every VM boots from a qcow2 overlay of the test-network image
// (./uv vm build-testnet-image). The network VM bridges the LANs, runs the
// NAT routers and the test-only DNS server; the client VMs run the client
// from build/runtime/ on ttyS1, which the harness drives. The links are QEMU
// stream sockets under build/vm/tmp/tn/: no TAP device, no host network.
//
// Every step of a scenario is reported as passed, failed or not run; the
// command fails unless every step passed (fail closed).

import (
	"context"
	"fmt"
	"os"
	"os/signal"
	"path/filepath"
	"sort"
	"strings"
	"syscall"
	"time"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/disk"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/log"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/repo"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/testnet"
	"github.com/UmbraVoxResearch/vmctl"
)

type tnStep struct {
	name   string
	status string // passed, failed, not run
	detail string
}

type tnRun struct {
	repoRoot string
	topo     testnet.Topology
	tmp      string // build/vm/tmp/tn
	out      string // build/vm-output/testnet/<scenario>
	net      *testnet.VM
	clients  map[string]*testnet.VM
	terms    map[string]*testnet.Term
	steps    []tnStep
	failed   bool
}

type tnScenario struct {
	topo     testnet.Topology
	clients  func(c testnet.Client) testnet.ClientOptions
	needApp  bool
	run      func(r *tnRun)
	deadline time.Duration
}

var tnScenarios = map[string]tnScenario{
	"net-smoke": {
		topo: testnet.Topology{
			LANs: []testnet.LAN{{Name: "a", Index: 1}, {Name: "b", Index: 2, NAT: true}, {Name: "c", Index: 3, NAT: true}},
			Clients: []testnet.Client{
				{Name: "a1", LAN: "a", Host: 10}, {Name: "a2", LAN: "a", Host: 11},
				{Name: "b1", LAN: "b", Host: 10}, {Name: "c1", LAN: "c", Host: 10},
			},
		},
		clients:  func(testnet.Client) testnet.ClientOptions { return testnet.ClientOptions{} },
		run:      tnNetSmoke,
		deadline: 15 * time.Minute,
	},
}

func vmTestnet(args []string) int {
	if len(args) != 1 {
		names := make([]string, 0, len(tnScenarios))
		for n := range tnScenarios {
			names = append(names, n)
		}
		sort.Strings(names)
		fmt.Fprintf(os.Stderr, "Usage: ./uv vm testnet <scenario>\nScenarios: %s\n", strings.Join(names, ", "))
		return 2
	}
	sc, ok := tnScenarios[args[0]]
	if !ok {
		log.Fail(tag, fmt.Sprintf("unknown test-network scenario %q", args[0]))
		return 2
	}
	repoRoot, err := repo.Root()
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	if err := sc.topo.Validate(); err != nil {
		log.Fail(tag, "topology: "+err.Error())
		return 1
	}
	image := filepath.Join(repoRoot, "build", "vm", "testnet-image", "nixos.img")
	if _, err := os.Stat(image); err != nil {
		log.Fail(tag, "No test-network image; run ./uv vm build-testnet-image first.")
		return 1
	}
	bundle := filepath.Join(repoRoot, "build", "runtime")
	if _, err := os.Stat(filepath.Join(bundle, "bin", "umbravox")); err != nil {
		log.Fail(tag, "No client bundle in build/runtime; run ./uv build first.")
		return 1
	}
	vmTmp := filepath.Join(repoRoot, "build", "vm", "tmp")
	if err := prepareTmpDir(vmTmp); err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	r := &tnRun{
		repoRoot: repoRoot, topo: sc.topo,
		tmp:     filepath.Join(vmTmp, "tn"),
		out:     filepath.Join(repoRoot, "build", "vm-output", "testnet", args[0]),
		clients: map[string]*testnet.VM{}, terms: map[string]*testnet.Term{},
	}
	if err := os.RemoveAll(r.out); err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	for _, d := range []string{r.tmp, r.out} {
		if err := os.MkdirAll(d, 0o755); err != nil {
			log.Fail(tag, err.Error())
			return 1
		}
	}
	ctx, cancel := context.WithTimeout(context.Background(), sc.deadline)
	defer cancel()
	sig := make(chan os.Signal, 1)
	signal.Notify(sig, os.Interrupt, syscall.SIGTERM)
	go func() {
		if _, ok := <-sig; ok {
			log.Warn(tag, "interrupted: stopping the test network")
			cancel()
		}
	}()
	defer signal.Stop(sig)

	log.Warn(tag, "Test network: built clients (build/runtime), not the installed package")
	if r.start(ctx, image, bundle, sc) {
		sc.run(r)
	}
	r.stopAll()
	return r.report(args[0])
}

func (r *tnRun) step(name string, err error) bool {
	if err != nil {
		r.steps = append(r.steps, tnStep{name, "failed", err.Error()})
		r.failed = true
		log.Fail(tag, name+": "+err.Error())
		return false
	}
	r.steps = append(r.steps, tnStep{name, "passed", ""})
	log.Info(tag, "passed: "+name)
	return true
}

func (r *tnRun) notRun(names ...string) {
	for _, n := range names {
		r.steps = append(r.steps, tnStep{n, "not run", ""})
	}
}

func (r *tnRun) vmFiles(name string) (testnet.VMFiles, error) {
	out := filepath.Join(r.out, name)
	if err := os.MkdirAll(out, 0o755); err != nil {
		return testnet.VMFiles{}, err
	}
	return testnet.VMFiles{
		Config:   filepath.Join(r.tmp, name+".cfg.ext2"),
		App:      filepath.Join(r.tmp, "app.ext2"),
		Output:   out,
		Console:  filepath.Join(out, "console.log"),
		TUI:      filepath.Join(r.tmp, name+".tui"),
		LinkSock: testnet.LinkSocket(r.tmp, name),
	}, nil
}

// configDisk writes the role script and the VM's name into an ext2 image.
func (r *tnRun) configDisk(name, script, path string) error {
	dir := filepath.Join(r.tmp, name+".cfg")
	if err := os.MkdirAll(dir, 0o755); err != nil {
		return err
	}
	if err := os.WriteFile(filepath.Join(dir, "role.sh"), []byte(script), 0o644); err != nil {
		return err
	}
	if err := os.WriteFile(filepath.Join(dir, "name"), []byte(name+"\n"), 0o644); err != nil {
		return err
	}
	return (&vmctl.DiskManager{}).CreateSourceDisk(dir, path, 1024)
}

func (r *tnRun) start(ctx context.Context, image, bundle string, sc tnScenario) bool {
	base, err := filepath.EvalSymlinks(image)
	if err != nil {
		return r.step("prepare", err)
	}
	if err := (&vmctl.DiskManager{}).CreateAppDisk(bundle, filepath.Join(r.tmp, "app.ext2")); err != nil {
		return r.step("prepare", fmt.Errorf("application disk: %w", err))
	}
	netScript, err := testnet.NetworkScript(r.topo)
	if err != nil {
		return r.step("prepare", err)
	}
	f, err := r.vmFiles("net")
	if err != nil {
		return r.step("prepare", err)
	}
	if err := r.configDisk("net", netScript, f.Config); err != nil {
		return r.step("prepare", err)
	}
	ov, err := disk.CreateOverlay(base, r.tmp)
	if err != nil {
		return r.step("prepare", err)
	}
	f.Overlay = ov.Path
	r.net, err = testnet.StartVM(ctx, "net", f, testnet.NetworkArgs(r.topo, f, testnet.Resources{MemoryMB: 512, Cores: 1}, r.tmp))
	if err != nil {
		return r.step("start network VM", err)
	}
	for i, c := range r.topo.Clients {
		cf, err := r.vmFiles(c.Name)
		if err != nil {
			return r.step("prepare", err)
		}
		script, err := testnet.ClientScript(r.topo, c, sc.clients(c))
		if err != nil {
			return r.step("prepare", err)
		}
		if err := r.configDisk(c.Name, script, cf.Config); err != nil {
			return r.step("prepare", err)
		}
		ov, err := disk.CreateOverlay(base, r.tmp)
		if err != nil {
			return r.step("prepare", err)
		}
		cf.Overlay = ov.Path
		vm, err := testnet.StartVM(ctx, c.Name, cf, testnet.ClientArgs(i, cf, testnet.Resources{MemoryMB: 768, Cores: 1}))
		if err != nil {
			return r.step("start "+c.Name, err)
		}
		r.clients[c.Name] = vm
	}
	if !r.step("network VM ready", r.net.WaitFile("ready", 5*time.Minute)) {
		return false
	}
	for _, c := range r.topo.Clients {
		if !r.step(c.Name+" ready", r.clients[c.Name].WaitFile("ready", 5*time.Minute)) {
			return false
		}
	}
	return true
}

func (r *tnRun) stopAll() {
	for _, t := range r.terms {
		t.Close()
	}
	for _, c := range r.topo.Clients {
		if vm := r.clients[c.Name]; vm != nil && !vm.Stop(60*time.Second) {
			log.Warn(tag, c.Name+": did not power off; killed")
		}
	}
	if r.net != nil && !r.net.Stop(60*time.Second) {
		log.Warn(tag, "network VM did not power off; killed")
	}
}

func (r *tnRun) report(scenario string) int {
	fmt.Printf("\nTest network %s (outputs: %s)\n", scenario, r.out)
	pass := 0
	for _, s := range r.steps {
		line := fmt.Sprintf("  %-8s %s", s.status, s.name)
		if s.detail != "" {
			line += ": " + s.detail
		}
		fmt.Println(line)
		if s.status == "passed" {
			pass++
		}
	}
	if len(r.steps) == 0 || r.failed || pass != len(r.steps) {
		log.Fail(tag, fmt.Sprintf("test network %s: %d of %d steps passed", scenario, pass, len(r.steps)))
		return 1
	}
	log.Info(tag, fmt.Sprintf("test network %s: all %d steps passed", scenario, pass))
	return 0
}

// expectCtl runs a control script on a VM and checks its exit status.
func (r *tnRun) expectCtl(vm *testnet.VM, name, script string, wantRC int, timeout time.Duration) bool {
	rc, out, err := vm.Ctl(script, timeout)
	if err == nil && rc != wantRC {
		err = fmt.Errorf("exit %d, expected %d: %s", rc, wantRC, strings.TrimSpace(lastLines(out, 4)))
	}
	return r.step(name, err)
}

func lastLines(s string, n int) string {
	l := strings.Split(strings.TrimRight(s, "\n"), "\n")
	if len(l) > n {
		l = l[len(l)-n:]
	}
	return strings.Join(l, " | ")
}

// tnNetSmoke checks the network itself, without the client: reachability
// within a LAN and through the NATs, isolation of the NAT LANs, and the
// test-only DNS server (the TXT record, a refused foreign name, NXDOMAIN in
// the zone).
func tnNetSmoke(r *tnRun) {
	a1, a2, b1, c1 := r.clients["a1"], r.clients["a2"], r.clients["b1"], r.clients["c1"]
	ping := func(addr string) string { return "ping -c 2 -W 2 " + addr + " >/dev/null" }
	t := 30 * time.Second
	r.expectCtl(a1, "a1 reaches a2 on LAN a", ping("10.77.1.11"), 0, t)
	r.expectCtl(a2, "a2 reaches the DNS server", ping(testnet.DNSAddr), 0, t)
	r.expectCtl(b1, "b1 reaches the WAN through NAT b", ping(testnet.DNSAddr), 0, t)
	r.expectCtl(c1, "c1 reaches the WAN through NAT c", ping(testnet.DNSAddr), 0, t)
	r.expectCtl(b1, "b1 cannot reach c1's private address", ping("10.77.3.10"), 1, t)
	r.expectCtl(a1, "a1 cannot reach b1's private address", ping("10.77.2.10"), 1, t)

	record := "umbravox-dht=203.0.113.200:7853#" + strings.Repeat("ab", 32)
	conf := fmt.Sprintf("txt-record=%s,\"%s\"\n", testnet.DHTRecord, record)
	if err := os.WriteFile(filepath.Join(r.net.Files.Output, "dns.conf"), []byte(conf), 0o644); err != nil {
		r.step("write the DNS record", err)
		return
	}
	r.expectCtl(r.net, "DNS server reloads the record", "dns_reload && sleep 1", 0, t)
	drill := func(q string) string {
		return "drill -Q " + q + " @" + testnet.DNSAddr
	}
	r.expectCtl(a1, "a1 resolves the DHT TXT record", drill("TXT "+testnet.DHTRecord)+" | grep -F '"+record+"'", 0, t)
	r.expectCtl(b1, "b1 resolves the DHT TXT record through NAT b", drill("TXT "+testnet.DHTRecord)+" | grep -F '"+record+"'", 0, t)
	r.expectCtl(a1, "a foreign name is refused",
		"drill TXT example.com @"+testnet.DNSAddr+" | grep -q 'rcode: REFUSED'", 0, t)
	r.expectCtl(a1, "an unknown name in the zone is NXDOMAIN",
		"drill TXT nothing."+testnet.Zone+" @"+testnet.DNSAddr+" | grep -q 'rcode: NXDOMAIN'", 0, t)
	r.expectCtl(a1, "the client resolver is the test DNS server",
		"grep -qx 'nameserver "+testnet.DNSAddr+"' /etc/resolv.conf", 0, t)
}
