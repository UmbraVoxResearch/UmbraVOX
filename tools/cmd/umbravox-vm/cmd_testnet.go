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
	"regexp"
	"sort"
	"strconv"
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
	// AT-06: two clients on one LAN exchange invitations, verify each
	// other and connect by full fingerprint through the invitation's
	// endpoint, with the DHT and the rendezvous service off; text both
	// ways; a contact pinned to another identity at the same endpoint is
	// refused.
	"manual": {
		topo: testnet.Topology{
			LANs:    []testnet.LAN{{Name: "a", Index: 1}},
			Clients: []testnet.Client{{Name: "a1", LAN: "a", Host: 10}, {Name: "a2", LAN: "a", Host: 11}},
		},
		clients:  tnAppClient,
		needApp:  true,
		run:      tnManual,
		deadline: 20 * time.Minute,
	},
	// AT-05: two clients on one LAN find each other by mDNS (Browse lists
	// the other's address); a2 turns mDNS off in Settings, after which the
	// network VM counts no mDNS packet from a2's port, and a1's list drops
	// a2 after the eviction time.
	"lan": {
		topo: testnet.Topology{
			LANs:    []testnet.LAN{{Name: "a", Index: 1}},
			Clients: []testnet.Client{{Name: "a1", LAN: "a", Host: 10}, {Name: "a2", LAN: "a", Host: 11}},
		},
		clients:  tnAppClient,
		needApp:  true,
		run:      tnLAN,
		deadline: 20 * time.Minute,
	},
	// AT-13: an independent DHT on three routed networks, no rendezvous
	// service. s1 is the bootstrap node (dht_bootstrap_node = on): its
	// entry is the same after a restart (owner decision 2026-12-16, key in
	// the identity store) and is published in the test DNS zone; u1 and u2
	// find it there (dht_bootstrap_dns), pair up, then u1 moves to
	// a new address and restarts (churn): u2 reaches it only through its
	// DHT presence record, because the invitation's address is gone.
	"dht": {
		topo: testnet.Topology{
			LANs: []testnet.LAN{{Name: "a", Index: 1}, {Name: "d", Index: 4}, {Name: "e", Index: 5}},
			Clients: []testnet.Client{
				{Name: "s1", LAN: "a", Host: 10}, {Name: "u1", LAN: "d", Host: 10},
				{Name: "u2", LAN: "e", Host: 10},
			},
		},
		clients:  tnDHTClient,
		needApp:  true,
		run:      tnDHT,
		deadline: 40 * time.Minute,
	},
	// AT-07 (T04): b1 behind NAT B and c1 behind NAT C, no DHT. r1 on the
	// routed LAN a is a public relay (`umbravox relay`). b1 and c1 use it
	// (relays), pair through invitations, which name the relay
	// (version 3), and b1 reaches c1 by fingerprint: c1's invitation
	// address is behind NAT C, so only the relay carries the session. Then
	// b1 restarts in Penumbra (was Private mode) and reaches c1 again, through the relay it
	// keeps for c1, with no direct attempt.
	"nat": {
		topo: testnet.Topology{
			LANs: []testnet.LAN{{Name: "a", Index: 1}, {Name: "b", Index: 2, NAT: true}, {Name: "c", Index: 3, NAT: true}},
			Clients: []testnet.Client{
				{Name: "r1", LAN: "a", Host: 10}, {Name: "b1", LAN: "b", Host: 10},
				{Name: "c1", LAN: "c", Host: 10},
			},
		},
		clients:  tnNATClient,
		needApp:  true,
		run:      tnNAT,
		deadline: 40 * time.Minute,
	},
}

// tnNATClient: r1 runs the public relay at boot; b1 and c1 are started by
// the scenario once r1's entry is known.
func tnNATClient(c testnet.Client) testnet.ClientOptions {
	o := tnAppClient(c)
	if c.Name == "r1" {
		o.Args = []string{"relay", "--data", "/work/data", "--key-file", "/work/data/relay.key", "--host", tnClientAddr["r1"]}
		return o
	}
	o.StartApp = false
	return o
}

// tnDHTClient: every client runs the DHT; s1 as the bootstrap node, started
// at boot; u1 and u2 bootstrap from the test DNS zone and are started by
// the scenario once the record exists.
func tnDHTClient(c testnet.Client) testnet.ClientOptions {
	o := tnAppClient(c)
	o.Config["dht"] = "on"
	if c.Name == "s1" {
		o.Config["dht_bootstrap_node"] = "on"
		return o
	}
	o.Config["dht_bootstrap_dns"] = testnet.Zone
	o.StartApp = false
	return o
}

// tnAppClient starts the client at boot, advertising its LAN address.
func tnAppClient(c testnet.Client) testnet.ClientOptions {
	return testnet.ClientOptions{
		Rows: tnRows, Cols: tnCols, StartApp: true,
		Config: map[string]string{"advertised_endpoint": tnClientAddr[c.Name] + ":7853"},
		Args:   []string{"--data", "/work/data"},
	}
}

const tnRows, tnCols = 40, 132

// tnClientAddr is filled from the topology before the clients start.
var tnClientAddr = map[string]string{}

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

	for _, c := range sc.topo.Clients {
		tnClientAddr[c.Name] = sc.topo.Address(c)
	}
	log.Warn(tag, "Test network: built clients (build/runtime, development profile), not the installed strict package")
	if r.start(ctx, image, bundle, sc) {
		sc.run(r)
	}
	r.stopAll()
	r.cleanup()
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

// configDisk writes the role script and the VM's name into an ext2 image; a
// copy of the script goes to the VM's output directory, as the record of
// what the VM ran.
func (r *tnRun) configDisk(name, script, path string) error {
	dir := filepath.Join(r.tmp, name+".cfg")
	if err := os.MkdirAll(dir, 0o755); err != nil {
		return err
	}
	if err := os.WriteFile(filepath.Join(dir, "role.sh"), []byte(script), 0o644); err != nil {
		return err
	}
	if err := os.WriteFile(filepath.Join(r.out, name, "role.sh"), []byte(script), 0o644); err != nil {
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

// cleanup removes the per-run disks and sockets of the stopped VMs (the
// overlays, the configuration and application disks, the link and terminal
// sockets). The role scripts stay under <tmp>/<vm>.cfg and in each VM's
// output directory; the next VM command sweeps build/vm/tmp anyway.
func (r *tnRun) cleanup() {
	for _, p := range []string{"vm-overlay.*.qcow2", "*.cfg.ext2", "app.ext2", "*.tui", "*.link"} {
		matches, err := filepath.Glob(filepath.Join(r.tmp, p))
		if err != nil {
			continue
		}
		for _, m := range matches {
			if err := os.Remove(m); err != nil {
				log.Warn(tag, fmt.Sprintf("could not remove %s: %v", m, err))
			}
		}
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

// term connects to a client's terminal (once) and keeps it for the run.
func (r *tnRun) term(name string) (*testnet.Term, error) {
	if t, ok := r.terms[name]; ok {
		return t, nil
	}
	vm := r.clients[name]
	if vm == nil {
		return nil, fmt.Errorf("no client %s", name)
	}
	t, err := testnet.DialTerm(vm.Files.TUI, tnRows, tnCols, 60*time.Second)
	if err != nil {
		return nil, err
	}
	r.terms[name] = t
	return t, nil
}

// dumpScreens writes every client's current screen and raw output to its
// output directory (after a failure, and at the end of every run).
func (r *tnRun) dumpScreens() {
	for name, t := range r.terms {
		dir := filepath.Join(r.out, name)
		_ = os.WriteFile(filepath.Join(dir, "screen.txt"), []byte(t.Screen.Text()+"\n"), 0o644)
		_ = os.WriteFile(filepath.Join(dir, "terminal.raw"), []byte(t.Screen.Raw()), 0o644)
	}
}

const tnPass = "umbravox testnet passphrase seven random words here"

// launch connects to a client's terminal and answers its launch prompts.
func (r *tnRun) launch(n string) bool {
	t, err := r.term(n)
	if !r.step(n+" terminal", err) {
		return false
	}
	return r.step(n+" launch (identity store passphrase)", t.Startup(tnPass, 3*time.Minute))
}

// fingerprint reads the full fingerprint a client's identity panel shows.
func (r *tnRun) fingerprint(n string) (string, bool) {
	var fp string
	err := r.terms[n].WaitFor("the full fingerprint", 30*time.Second, func(s string) bool {
		f, e := testnet.ReadFingerprint(s)
		fp = f
		return e == nil
	})
	return fp, r.step(n+" shows its full fingerprint", err)
}

// pairUp: each side invites the other, adds the other's invitation and
// verifies the other's full fingerprint.
func (r *tnRun) pairUp(x, y string, fps map[string]string) bool {
	invite := func(from, to string) bool {
		t := r.terms[from]
		if !r.step(from+" opens Create Invitation", t.IdentityMenu(testnet.MenuCreateInvitation)) {
			return false
		}
		if !r.step(from+" creates an invitation for "+to, t.Prompt("Create invitation", fps[to])) {
			return false
		}
		var uri string
		err := t.WaitFor("the invitation URI", 30*time.Second, func(s string) bool {
			u, e := testnet.ReadInvitation(s)
			uri = u
			return e == nil
		})
		if !r.step(from+" shows the invitation", err) {
			return false
		}
		_ = t.Type(testnet.KeyEsc)
		dst := r.terms[to]
		if !r.step(to+" opens Add Contact", dst.IdentityMenu(testnet.MenuAddContact)) {
			return false
		}
		if !r.step(to+" adds "+from+"'s invitation", dst.Prompt("Add contact", uri)) {
			return false
		}
		return r.step(to+" reports the contact added", dst.WaitText("Contact added", 30*time.Second))
	}
	if !invite(x, y) || !invite(y, x) {
		return false
	}
	for _, p := range [][2]string{{x, y}, {y, x}} {
		t := r.terms[p[0]]
		if !r.step(p[0]+" opens Verify Contact", t.IdentityMenu(testnet.MenuVerifyContact)) {
			return false
		}
		if !r.step(p[0]+" verifies "+p[1], t.Prompt("Verify contact", fps[p[1]])) {
			return false
		}
		if !r.step(p[0]+" reports "+p[1]+" verified", t.WaitText("Contact verified", 30*time.Second)) {
			return false
		}
	}
	return true
}

// connectAndChat: from connects to to by full fingerprint, then text goes
// both ways.
func (r *tnRun) connectAndChat(from, to, fp string) bool {
	tf, tt := r.terms[from], r.terms[to]
	if !r.step(from+" opens the connect prompt", tf.Type(testnet.KeyCtrlN, "2")) {
		return false
	}
	if !r.step(from+" connects to "+to+" by fingerprint", tf.Prompt("host[:port]", fp)) {
		return false
	}
	if !r.step(from+" is connected to "+to, tf.WaitText("Connected #", 90*time.Second)) {
		return false
	}
	if !r.step(from+" sends text", tnSay(tf, "hello from "+from)) {
		return false
	}
	if !r.step(to+" receives "+from+"'s text", tt.WaitText("hello from "+from, 30*time.Second)) {
		return false
	}
	if !r.step(to+" replies", tnSay(tt, "reply from "+to)) {
		return false
	}
	return r.step(from+" receives "+to+"'s reply", tf.WaitText("reply from "+to, 30*time.Second))
}

// tnManual is the AT-06 journey (see the scenario table): no DHT, no
// rendezvous, so a2 can reach a1 only through the endpoint of a1's
// invitation, through the pinned handshake.
func tnManual(r *tnRun) {
	defer r.dumpScreens()
	fps := map[string]string{}
	for _, n := range []string{"a1", "a2"} {
		if !r.launch(n) {
			return
		}
	}
	for _, n := range []string{"a1", "a2"} {
		fp, ok := r.fingerprint(n)
		if !ok {
			return
		}
		fps[n] = fp
	}
	if !r.pairUp("a1", "a2", fps) {
		return
	}
	r.connectAndChat("a2", "a1", fps["a1"])
}

// readEntry waits for the bootstrap entry on the screen or in the output
// after mark.
func (r *tnRun) readEntry(n string, mark int) (string, error) {
	t := r.terms[n]
	var entry string
	err := t.WaitFor("the DHT bootstrap entry", 90*time.Second, func(s string) bool {
		e, err := testnet.ReadBootstrapEntry(s + "\n" + t.Screen.RawSince(mark))
		entry = e
		return err == nil
	})
	return entry, err
}

// restartApp stops a client's application and starts it again on the same
// terminal (the identity store stays), after the shell lines in pre.
func (r *tnRun) restartApp(n, pre string) bool {
	t := r.terms[n]
	t.Screen.Reset()
	if !r.expectCtl(r.clients[n], n+" restarts the client", "app_stop\n"+pre+"\napp_start", 0, 60*time.Second) {
		return false
	}
	return r.step(n+" unlocks its identity store", t.Startup(tnPass, 3*time.Minute))
}

// tnDHT is the AT-13 journey (see the scenario table).
func tnDHT(r *tnRun) {
	defer r.dumpScreens()
	s1addr := tnClientAddr["s1"]
	if !r.launch("s1") {
		return
	}
	entry, err := r.readEntry("s1", 0)
	if !r.step("s1 shows its DHT bootstrap entry", err) {
		return
	}
	if !r.step("the entry names s1's address and the DHT port", tnExpectPrefix(entry, s1addr+":7854#")) {
		return
	}
	mark := r.terms["s1"].Screen.RawLen()
	if !r.restartApp("s1", "") {
		return
	}
	again, err := r.readEntry("s1", mark)
	if !r.step("s1 shows an entry after the restart", err) {
		return
	}
	if !r.step("s1 keeps its DHT key across the restart", tnExpectEqual(again, entry)) {
		return
	}
	conf := fmt.Sprintf("txt-record=%s,\"umbravox-dht=%s\"\n", testnet.DHTRecord, entry)
	if !r.step("write the DNS record", os.WriteFile(filepath.Join(r.net.Files.Output, "dns.conf"), []byte(conf), 0o644)) {
		return
	}
	if !r.expectCtl(r.net, "DNS server serves the entry", "dns_reload && sleep 1", 0, 30*time.Second) {
		return
	}
	for _, n := range []string{"u1", "u2"} {
		if !r.expectCtl(r.clients[n], n+" starts the client", "app_start", 0, 30*time.Second) {
			return
		}
		if !r.launch(n) {
			return
		}
		raw := r.terms[n].Screen.Raw()
		if strings.Contains(raw, "DHT start failed") {
			r.step(n+" joins the DHT through the DNS record", fmt.Errorf("%s", lastLines(raw[strings.Index(raw, "DHT start failed"):], 1)))
			return
		}
		if !r.step(n+" joins the DHT through the DNS record", tnExpectContains(raw, "DHT participation enabled")) {
			return
		}
	}
	fps := map[string]string{}
	for _, n := range []string{"u1", "u2"} {
		fp, ok := r.fingerprint(n)
		if !ok {
			return
		}
		fps[n] = fp
	}
	if !r.pairUp("u1", "u2", fps) {
		return
	}
	// Churn: u1 moves from .10 to .20 and restarts, advertising the new
	// address; the address in its invitation is gone.
	oldAddr := tnClientAddr["u1"]
	l := strings.TrimSuffix(oldAddr, ".10")
	newAddr := l + ".20"
	move := strings.Join([]string{
		`i=$(ls /sys/class/net | grep -v '^lo$' | head -1)`,
		"ip addr add " + newAddr + "/24 dev \"$i\"",
		"ip addr del " + oldAddr + "/24 dev \"$i\"",
		"ip route replace default via " + l + ".1",
		"conf_set advertised_endpoint " + newAddr + ":7853",
	}, "\n")
	if !r.restartApp("u1", move) {
		return
	}
	if !r.expectCtl(r.clients["u2"], "u2 cannot reach u1's old address", "ping -c 2 -W 2 "+oldAddr+" >/dev/null", 1, 30*time.Second) {
		return
	}
	// The restarted u1 announces at its first maintenance round; give the
	// record a moment to be stored before u2 looks it up.
	time.Sleep(20 * time.Second)
	r.connectAndChat("u2", "u1", fps["u1"])
}

func tnExpectPrefix(s, prefix string) error {
	if !strings.HasPrefix(s, prefix) {
		return fmt.Errorf("%q does not start with %q", s, prefix)
	}
	return nil
}

func tnExpectEqual(got, want string) error {
	if got != want {
		return fmt.Errorf("got %q, expected %q", got, want)
	}
	return nil
}

func tnExpectContains(s, sub string) error {
	if !strings.Contains(s, sub) {
		return fmt.Errorf("%q not seen", sub)
	}
	return nil
}

// tnSay focuses the chat pane (Tab from the contact pane) and sends text.
func tnSay(t *testnet.Term, text string) error {
	if err := t.Type(testnet.KeyTab); err != nil {
		return err
	}
	if err := t.TypeText(text); err != nil {
		return err
	}
	return t.Type(testnet.KeyEnter)
}

// mdnsCounter is the network VM's count of mDNS packets (UDP 5353) that
// entered the bridge from one client's port.
const mdnsCounterSetup = `nft add table bridge tn
nft add chain bridge tn pre '{ type filter hook prerouting priority 0; policy accept; }'
nft add rule bridge tn pre iifname "$(cat /run/tn/nic-%s)" ip protocol udp udp dport 5353 counter`

func (r *tnRun) mdnsCount() (int, error) {
	rc, out, err := r.net.Ctl("nft list chain bridge tn pre", 30*time.Second)
	if err != nil {
		return 0, err
	}
	if rc != 0 {
		return 0, fmt.Errorf("nft exit %d: %s", rc, lastLines(out, 2))
	}
	m := regexp.MustCompile(`counter packets ([0-9]+)`).FindStringSubmatch(out)
	if m == nil {
		return 0, fmt.Errorf("no counter in %q", lastLines(out, 3))
	}
	return strconv.Atoi(m[1])
}

// browseShows opens Browse on a client and waits until it lists addr as
// found by mDNS (want) or no longer lists it (!want), reopening the dialog
// to refresh it.
func (r *tnRun) browseShows(n, addr string, want bool, timeout time.Duration) error {
	t := r.terms[n]
	deadline := time.Now().Add(timeout)
	for {
		_ = t.Type(testnet.KeyEsc)
		if err := t.Click("[ Browse ]"); err != nil {
			return err
		}
		err := t.WaitText("Discovered peers", 15*time.Second)
		if err == nil {
			listed := false
			for _, l := range strings.Split(t.Screen.Text(), "\n") {
				if strings.Contains(l, addr) && strings.Contains(l, "[mDNS]") {
					listed = true
				}
			}
			if listed == want {
				_ = t.Type(testnet.KeyEsc)
				return nil
			}
		}
		if time.Now().After(deadline) {
			_ = t.Type(testnet.KeyEsc)
			if err != nil {
				return err
			}
			if want {
				return fmt.Errorf("%s does not list %s", n, addr)
			}
			return fmt.Errorf("%s still lists %s", n, addr)
		}
		time.Sleep(5 * time.Second)
	}
}

// tnLAN is the AT-05 journey (see the scenario table).
func tnLAN(r *tnRun) {
	defer r.dumpScreens()
	for _, n := range []string{"a1", "a2"} {
		if !r.launch(n) {
			return
		}
	}
	a1addr, a2addr := tnClientAddr["a1"], tnClientAddr["a2"]
	if !r.step("a1 finds a2 by mDNS", r.browseShows("a1", a2addr, true, 60*time.Second)) {
		return
	}
	if !r.step("a2 finds a1 by mDNS", r.browseShows("a2", a1addr, true, 60*time.Second)) {
		return
	}
	if !r.expectCtl(r.net, "count a2's mDNS packets", fmt.Sprintf(mdnsCounterSetup, "a2"), 0, 30*time.Second) {
		return
	}
	time.Sleep(25 * time.Second) // the announce interval is 10 s
	before, err := r.mdnsCount()
	if err == nil && before == 0 {
		err = fmt.Errorf("no mDNS packet from a2 in 25 s with mDNS on (the counter does not work)")
	}
	if !r.step("a2 sends mDNS while it is on (control)", err) {
		return
	}
	t2 := r.terms["a2"]
	if !r.step("a2 opens Settings", t2.PrefsMenu(testnet.MenuSettings)) {
		return
	}
	if !r.step("a2 Settings shows mDNS on", t2.WaitText("3. mDNS (LAN):    [ON]", 15*time.Second)) {
		return
	}
	if !r.step("a2 turns mDNS off", t2.Type("3")) {
		return
	}
	if !r.step("a2 reports mDNS disabled", t2.WaitText("mDNS disabled and applied", 15*time.Second)) {
		return
	}
	_ = t2.Type(testnet.KeyEsc)
	time.Sleep(2 * time.Second)
	start, err := r.mdnsCount()
	if !r.step("read the counter", err) {
		return
	}
	time.Sleep(40 * time.Second)
	end, err := r.mdnsCount()
	if err == nil && end != start {
		err = fmt.Errorf("%d mDNS packets from a2 in 40 s after it turned mDNS off", end-start)
	}
	if !r.step("a2 sends no mDNS with mDNS off", err) {
		return
	}
	r.step("a1 drops a2 after the eviction time", r.browseShows("a1", a2addr, false, 60*time.Second))
}

// tnNAT is the AT-07 journey (see the scenario table).
func tnNAT(r *tnRun) {
	defer r.dumpScreens()
	t, err := r.term("r1")
	if !r.step("r1 terminal", err) {
		return
	}
	var entry string
	err = t.WaitFor("the relay entry", 90*time.Second, func(s string) bool {
		e, e2 := testnet.ReadRelayEntry(s + "\n" + t.Screen.Raw())
		entry = e
		return e2 == nil
	})
	if !r.step("r1 shows its relay entry", err) {
		return
	}
	if !r.step("the entry names r1's address and the relay port", tnExpectPrefix(entry, tnClientAddr["r1"]+":7855#")) {
		return
	}
	// The NATs: no direct route between b1 and c1, both reach r1.
	if !r.expectCtl(r.clients["b1"], "b1 cannot reach c1's address (NAT C)", "ping -c 2 -W 2 "+tnClientAddr["c1"]+" >/dev/null", 1, 30*time.Second) {
		return
	}
	for _, n := range []string{"b1", "c1"} {
		if !r.expectCtl(r.clients[n], n+" reaches the relay", "ping -c 2 -W 2 "+tnClientAddr["r1"]+" >/dev/null", 0, 30*time.Second) {
			return
		}
	}
	relays := "conf_set relays '" + entry + "'"
	for _, n := range []string{"b1", "c1"} {
		if !r.expectCtl(r.clients[n], n+" starts the client with the relay", relays+"\napp_start", 0, 30*time.Second) {
			return
		}
		if !r.launch(n) {
			return
		}
	}
	fps := map[string]string{}
	for _, n := range []string{"b1", "c1"} {
		fp, ok := r.fingerprint(n)
		if !ok {
			return
		}
		fps[n] = fp
	}
	if !r.pairUp("b1", "c1", fps) {
		return
	}
	if !r.relayChat("b1", "c1", fps["c1"], "fast") {
		return
	}
	// Relay-only (MVP-S08): b1 restarts with relay_only = on; it may reach
	// c1 only through a relay it keeps for c1 (from c1's invitation or relay
	// notice).
	if !r.restartApp("b1", "conf_set relay_only on") {
		return
	}
	r.relayChat("b1", "c1", fps["c1"], "penumbra")
}

// relayChat: from connects to to by fingerprint and must be connected
// through a relay; then text goes both ways.
func (r *tnRun) relayChat(from, to, fp, tag string) bool {
	tf, tt := r.terms[from], r.terms[to]
	if !r.step(tag+": "+from+" opens the connect prompt", tf.Type(testnet.KeyCtrlN, "2")) {
		return false
	}
	if !r.step(tag+": "+from+" connects to "+to+" by fingerprint", tf.Prompt("host[:port]", fp)) {
		return false
	}
	// The direct attempt at c1's invitation address times out first.
	if !r.step(tag+": "+from+" is connected to "+to+" through the relay", tf.WaitText("via relay", 180*time.Second)) {
		return false
	}
	if !r.step(tag+": "+from+" sends text", tnSay(tf, tag+" hello from "+from)) {
		return false
	}
	if !r.step(tag+": "+to+" receives "+from+"'s text", tt.WaitText(tag+" hello from "+from, 30*time.Second)) {
		return false
	}
	if !r.step(tag+": "+to+" replies", tnSay(tt, tag+" reply from "+to)) {
		return false
	}
	return r.step(tag+": "+from+" receives "+to+"'s reply", tf.WaitText(tag+" reply from "+to, 30*time.Second))
}
