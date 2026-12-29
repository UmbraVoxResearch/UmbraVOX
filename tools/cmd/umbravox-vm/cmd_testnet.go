// SPDX-License-Identifier: Apache-2.0
package main

// ./uv vm testnet <scenario>: the MVP-09 integration test network
// (doc/recovery/TESTNET.md; owner decision 2026-12-16: separate VMs without
// root on the host, and a DNS server image that serves only the test VMs).
//
// Every VM boots from a qcow2 overlay of the test-network image
// (./uv vm build-testnet-image). The network VM bridges the LANs, runs the
// NAT routers and the test-only DNS server; the client VMs install the
// distributable the harness verified in dist/ (tools/pkg/dist.OpenVerified,
// the `./uv check dist` gate: no run without a current, untampered dist/ of
// this checkout; never the built clients of build/runtime) from the package
// disk and run the installed strict package on a virtio console (hvc0),
// which the harness drives. The links are QEMU stream sockets under
// build/vm/tmp/tn/: no TAP device, no host network.
//
// Every step of a scenario is reported as passed, failed or not run; the
// command fails unless every step passed (fail closed).

import (
	"context"
	"encoding/json"
	"fmt"
	"os"
	"os/signal"
	"path/filepath"
	"slices"
	"sort"
	"strconv"
	"strings"
	"syscall"
	"time"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/disk"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/dist"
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
	tmp      string             // build/vm/tmp/tn
	out      string             // build/vm-output/testnet/<scenario>
	pkg      dist.InstallRecord // the dist/ package every client VM installs
	net      *testnet.VM
	clients  map[string]*testnet.VM
	terms    map[string]*testnet.Term
	names    map[string]string // display name a client's new store is given
	captured string            // client whose link is captured, or none
	links    []string          // clients whose links are captured as link-<name>.pcap
	nonce    string            // makes this run's text markers unique
	steps    []tnStep
	failed   bool
}

type tnScenario struct {
	topo     testnet.Topology
	clients  func(c testnet.Client) testnet.ClientOptions
	run      func(r *tnRun)
	deadline time.Duration
	capture  string   // the client whose link QEMU writes to <out>/link.pcap
	links    []string // clients written to <out>/link-<name>.pcap (UAT-18)
	reboots  bool     // the clients are power cut: QEMU does not exit on a reboot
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
	// AT-06: two clients on one LAN become accepted, verified contacts (a
	// contact card request, its acceptance and both verifications; pairUp),
	// then a restarted a2 opens its chat with a1 through the address a1's
	// card gave, with the DHT, LAN and the rendezvous service off; text
	// both ways; another identity at a1's pinned endpoint is refused.
	"manual": {
		topo: testnet.Topology{
			LANs:    []testnet.LAN{{Name: "a", Index: 1}},
			Clients: []testnet.Client{{Name: "a1", LAN: "a", Host: 10}, {Name: "a2", LAN: "a", Host: 11}},
		},
		clients:  tnAppClient,
		run:      tnManual,
		deadline: 20 * time.Minute,
	},
	// AT-05: the LAN switch is off by default (owner decision 2026-12-17):
	// a2 announces nothing before the opt-in; after a1 and a2 turn it on
	// in Settings, each lists the other in F4 > Find Nearby (its address);
	// a2 turns it off, after which the network VM counts no mDNS packet
	// from a2's port and a1's list drops a2 after the eviction time.
	// The clients are started by the scenario under a2's mDNS counter,
	// so "nothing before the opt-in" counts from the first byte of the
	// launch (tnCountedClient).
	"lan": {
		topo: testnet.Topology{
			LANs:    []testnet.LAN{{Name: "a", Index: 1}},
			Clients: []testnet.Client{{Name: "a1", LAN: "a", Host: 10}, {Name: "a2", LAN: "a", Host: 11}},
		},
		clients:  tnCountedClient,
		run:      tnLAN,
		deadline: 20 * time.Minute,
	},
	// L22-17, A108 (cmd_testnet_nearby.go): Find Nearby's consent is per
	// network. a1 has a NIC on LAN a and one on LAN b, one up at a time,
	// and a tun interface; a2 is its peer on a.
	"nearby": {
		topo: testnet.Topology{
			LANs:    []testnet.LAN{{Name: "a", Index: 1}, {Name: "b", Index: 2}},
			Clients: []testnet.Client{{Name: "a1", LAN: "a", Host: 10, Second: "b"}, {Name: "a2", LAN: "a", Host: 11}},
		},
		clients:  tnAppClient,
		run:      tnNearby,
		deadline: 45 * time.Minute,
	},
	// AT-13: an independent DHT on three routed networks, no rendezvous
	// service. s1 is the bootstrap node (dht_bootstrap_node = on): its
	// entry is the same after a restart (owner decision 2026-12-16, key in
	// the identity store) and is published in the test DNS zone; u1 and u2
	// find it there (dht_bootstrap_dns) and allow card requests (requests =
	// card, so the pairing below needs no panel change that would stop
	// their DHT). A record is published only with DHT nodes in 3 networks
	// besides the publisher's (N2): u1 first has only s1's and shows "not
	// published: need 3 other networks"; with s2 (LAN f) and u2 running it
	// publishes; it stays held while s2 and u2 are ordinary clients and goes
	// out once both are findable (D22-06). They pair up (pairUp), then u1 moves to a new address and
	// restarts (churn): u2 reaches it only through its DHT presence
	// record, because the address in its card is gone.
	"dht": {
		topo: testnet.Topology{
			LANs: []testnet.LAN{{Name: "a", Index: 1}, {Name: "d", Index: 4}, {Name: "e", Index: 5}, {Name: "f", Index: 6}},
			Clients: []testnet.Client{
				{Name: "s1", LAN: "a", Host: 10}, {Name: "u1", LAN: "d", Host: 10},
				{Name: "u2", LAN: "e", Host: 10}, {Name: "s2", LAN: "f", Host: 10},
			},
		},
		clients:  tnDHTClient,
		run:      tnDHT,
		deadline: 60 * time.Minute,
		// UAT-18: the publisher's link and the starting node's (the
		// direct-store control).
		links: []string{"u1", "s1"},
	},
	// UAT-21 (cmd_testnet_manifest.go): u1 has the DHT on and no node at
	// all (no dht_bootstrap, no DNS record); it imports a signed list naming
	// s1 through the menus, restarts, then adds s3 by hand. s2 is a
	// findable node only s1 knows; s3 is named by no list u1 accepts.
	"manifest": {
		topo: testnet.Topology{
			LANs: []testnet.LAN{{Name: "a", Index: 1}, {Name: "d", Index: 4}, {Name: "e", Index: 5}, {Name: "f", Index: 6}},
			Clients: []testnet.Client{
				{Name: "u1", LAN: "a", Host: 10}, {Name: "s1", LAN: "d", Host: 10},
				{Name: "s2", LAN: "e", Host: 10}, {Name: "s3", LAN: "f", Host: 10},
			},
		},
		clients:  tnManifestClient,
		run:      tnManifest,
		deadline: 40 * time.Minute,
	},
	// AT-07 (T04): b1 behind NAT B and c1 behind NAT C, no DHT. r1 on the
	// routed LAN a is a public relay (`umbravox relay`). b1 and c1 use it
	// (relays) and allow card requests (requests = card); they pair up
	// (pairUp: b1's card request to c1, which only the relay carries). A
	// card names no relay, so both then save their relays setting again,
	// which tells the open contact. b1 restarts and reaches c1: the
	// address in c1's card is behind NAT C, so only the relay carries the
	// session. Then b1 restarts in relay-only (the
	// relay_only option) and reaches c1 again, through the relay it
	// configured, with no direct attempt.
	"nat": {
		topo: testnet.Topology{
			// The relays have public-looking addresses in two networks: one
			// extends to no private address and to none of its own.
			LANs: []testnet.LAN{
				{Name: "a", Index: 1, Prefix: "11.1.0"}, {Name: "b", Index: 2, NAT: true},
				{Name: "c", Index: 3, NAT: true}, {Name: "s", Index: 4, Prefix: "14.1.0"},
			},
			Clients: []testnet.Client{
				{Name: "r1", LAN: "a", Host: 10}, {Name: "b1", LAN: "b", Host: 10},
				{Name: "c1", LAN: "c", Host: 10}, {Name: "r2", LAN: "s", Host: 10},
				{Name: "b2", LAN: "b", Host: 11},
			},
		},
		clients:  tnNATClient,
		run:      tnNAT,
		deadline: 40 * time.Minute,
	},
	// AT-16: the journey matrix on one network (tnJourneys): the first
	// launch sends nothing; the LAN journey (opt-in, discovery, opt-out
	// without a packet); the DHT journey (opt-in through the DNS record, a
	// card record published through s1 and the findable s2 and s3 in three
	// networks,
	// remembered across a restart, a remembered opt-out); the manual
	// journey with every service down.
	"journeys": {
		topo: testnet.Topology{
			LANs: []testnet.LAN{{Name: "a", Index: 1}, {Name: "d", Index: 4}, {Name: "f", Index: 6}, {Name: "g", Index: 7}},
			Clients: []testnet.Client{
				{Name: "a1", LAN: "a", Host: 10}, {Name: "a2", LAN: "a", Host: 11},
				{Name: "s1", LAN: "d", Host: 10}, {Name: "s2", LAN: "f", Host: 10},
				{Name: "s3", LAN: "g", Host: 10},
			},
		},
		clients:  tnJourneyClient,
		run:      tnJourneys,
		deadline: 75 * time.Minute,
	},
	// AT-10 (the installed-package probe, cmd_testnet_at10.go): on the
	// package a1 installed from dist/ (strict profile): the CLI surface,
	// the headless node's refusals, core files forbidden, the node not
	// dumpable (as nobody, with a control), the disk writes of a first
	// launch (with a control), logging off, the launcher through a link
	// with LD_* set.
	"at-10": {
		topo: testnet.Topology{
			LANs:    []testnet.LAN{{Name: "a", Index: 1}},
			Clients: []testnet.Client{{Name: "a1", LAN: "a", Host: 10}},
		},
		clients:  tnAT10Client,
		run:      tnAT10,
		deadline: 15 * time.Minute,
	},
}

// tnCountedClient is tnAppClient with the client not started at boot: the
// scenario starts it (app_start) after the network VM's counter for its
// port is up, so a "sends nothing" or "announces nothing" step counts the
// client's whole first launch from its first byte. A counter installed
// after the launch measured only what followed it (review of B9).
func tnCountedClient(c testnet.Client) testnet.ClientOptions {
	o := tnAppClient(c)
	o.StartApp = false
	return o
}

// tnJourneyClient: s1 is the bootstrap node the DHT opt-in bootstraps
// from, started at boot; a1 and a2 start as plain clients whose DHT
// opt-in (the Privacy panel) finds s1's entry in the test DNS zone. They
// are not started at boot: the scenario starts them under a1's packet
// counter (J1), so the count is their first launch from its first byte.
func tnJourneyClient(c testnet.Client) testnet.ClientOptions {
	if c.Name == "s1" {
		return tnBootstrapNode(c)
	}
	if c.Name == "s2" || c.Name == "s3" {
		return tnDHTClient(c)
	}
	o := tnCountedClient(c)
	o.Config["dht_bootstrap_dns"] = testnet.Zone
	return o
}

// tnBootstrapNode: the client runs the DHT as the bootstrap node from boot.
func tnBootstrapNode(c testnet.Client) testnet.ClientOptions {
	o := tnAppClient(c)
	o.Config["dht"] = "on"
	o.Config["dht_bootstrap_node"] = "on"
	return o
}

// tnNATClient: r1 runs a public relay at boot, r2 from its configuration
// file once the scenario has written it; b1, b2 and c1 are
// started by the scenario once their entries are known. They allow card requests (requests
// = card, a run-only option), so the pairing needs no panel change.
func tnNATClient(c testnet.Client) testnet.ClientOptions {
	o := tnAppClient(c)
	if c.Name == "r2" { // run by the scenario from its configuration file
		o.Args = []string{"relay", "--data", operatorRelayDir}
		o.StartApp = false
		return o
	}
	if c.Name == "r1" {
		o.Args = []string{"relay", "--data", "/work/data", "--key-file", "/work/data/relay.key", "--host", tnClientAddr[c.Name]}
		delete(o.Config, "identity_store") // the relay's key is its key file
		return o
	}
	o.Config["requests"] = "card"
	o.StartApp = false
	return o
}

// tnDHTClient: every client runs the DHT; s1 as the bootstrap node, started
// at boot; u1 and u2 bootstrap from the test DNS zone, allow card requests
// (requests = card) and are started by the scenario once the record exists.
func tnDHTClient(c testnet.Client) testnet.ClientOptions {
	if c.Name == "s1" {
		return tnBootstrapNode(c)
	}
	o := tnAppClient(c)
	o.Config["dht"] = "on"
	o.Config["dht_bootstrap_dns"] = testnet.Zone
	o.Config["requests"] = "card"
	o.StartApp = false
	return o
}

// tnAppClient starts the client at boot, advertising its LAN address.
// The identity store is configured explicitly (/work/data/identity.store;
// the strict profile would default it to <data>/identity.store): the
// scenarios restart clients and expect the same identity.
func tnAppClient(c testnet.Client) testnet.ClientOptions {
	return testnet.ClientOptions{
		Rows: tnRows, Cols: tnCols, StartApp: true,
		Config: map[string]string{
			"advertised_endpoint": tnClientAddr[c.Name] + ":7853",
			"identity_store":      "/work/data/identity.store",
		},
		Args: []string{"--data", "/work/data"},
	}
}

const tnRows, tnCols = 40, 132

// tnClientAddr is filled from the topology before the clients start.
var tnClientAddr = map[string]string{}

func vmTestnet(args []string) int {
	sc, repoRoot, image, code := tnPrepare(args)
	if code != 0 {
		return code
	}
	// The clients run the installed dist/ package of this checkout, never
	// a built bundle: the verification is `./uv check dist` (the same
	// code), so a missing, stale or tampered dist/ refuses the run before
	// any VM starts.
	pkg, err := dist.OpenVerified(repoRoot, dist.InstallTarget)
	if err != nil {
		log.Fail(tag, "no installed package to run: "+err.Error()+" (./uv build produces dist/; ./uv check dist verifies it)")
		return 1
	}
	r, err := newTnRun(repoRoot, sc.topo, args[0])
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	// The package disk: the build's manifest and sums and the package, the
	// verified bytes; the record of what runs goes to the run's output.
	stage := filepath.Join(r.tmp, "pkg")
	if r.pkg, err = pkg.Stage(stage); err != nil {
		log.Fail(tag, "staging the package: "+err.Error())
		return 1
	}
	if err := r.recordPackage(); err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	log.Info(tag, tnPackageLine(r.pkg))
	ctx, release := tnContext(sc.deadline)
	defer release()

	r.captured, r.links = sc.capture, sc.links
	tnSetAddresses(sc.topo)
	if r.start(ctx, image, stage, sc) {
		sc.run(r)
	}
	r.stopAll()
	r.cleanup()
	return r.report(args[0])
}

// tnPrepare resolves the scenario, the checkout and the test-network image;
// a non-zero code is the exit status of the refusal.
func tnPrepare(args []string) (sc tnScenario, repoRoot, image string, code int) {
	sc, ok := tnLookup(args)
	if !ok {
		return sc, "", "", 2
	}
	repoRoot, err := repo.Root()
	if err != nil {
		log.Fail(tag, err.Error())
		return sc, "", "", 1
	}
	if err := sc.topo.Validate(); err != nil {
		log.Fail(tag, "topology: "+err.Error())
		return sc, "", "", 1
	}
	image = filepath.Join(repoRoot, "build", "vm", "testnet-image", "nixos.img")
	if _, err := os.Stat(image); err != nil {
		log.Fail(tag, "No test-network image; run ./uv vm build-testnet-image first.")
		return sc, "", "", 1
	}
	return sc, repoRoot, image, 0
}

// tnLookup names the scenario of the command line.
func tnLookup(args []string) (tnScenario, bool) {
	if len(args) != 1 {
		names := make([]string, 0, len(tnScenarios))
		for n := range tnScenarios {
			names = append(names, n)
		}
		sort.Strings(names)
		fmt.Fprintf(os.Stderr, "Usage: ./uv vm testnet <scenario>\nScenarios: %s\n", strings.Join(names, ", "))
		return tnScenario{}, false
	}
	sc, ok := tnScenarios[args[0]]
	if !ok {
		log.Fail(tag, fmt.Sprintf("unknown test-network scenario %q", args[0]))
	}
	return sc, ok
}

// newTnRun sets up the directories of a run: a fresh output directory and
// the run's scratch under build/vm/tmp.
func newTnRun(repoRoot string, topo testnet.Topology, scenario string) (*tnRun, error) {
	vmTmp := filepath.Join(repoRoot, "build", "vm", "tmp")
	if err := prepareTmpDir(vmTmp); err != nil {
		return nil, err
	}
	r := &tnRun{
		repoRoot: repoRoot, topo: topo,
		tmp:     filepath.Join(vmTmp, "tn"),
		out:     filepath.Join(repoRoot, "build", "vm-output", "testnet", scenario),
		clients: map[string]*testnet.VM{}, terms: map[string]*testnet.Term{},
		names: map[string]string{}, nonce: tnNonce(),
	}
	if err := os.RemoveAll(r.out); err != nil {
		return nil, err
	}
	for _, d := range []string{r.tmp, r.out} {
		if err := os.MkdirAll(d, 0o755); err != nil {
			return nil, err
		}
	}
	return r, nil
}

// tnNonce is six characters that differ from run to run.
func tnNonce() string {
	s := "000000" + strconv.FormatInt(time.Now().UnixNano(), 36)
	return s[len(s)-6:]
}

// capturePath is the capture of the run's captured client, outside every
// VM's share.
func (r *tnRun) capturePath() string { return filepath.Join(r.out, "link.pcap") }

// captureFor is where client's link is captured, or empty.
func (r *tnRun) captureFor(client string) string {
	if client == r.captured {
		return r.capturePath()
	}
	if slices.Contains(r.links, client) {
		return r.linkPath(client)
	}
	return ""
}

// linkPath is the capture of one of the run's linked clients.
func (r *tnRun) linkPath(client string) string { return filepath.Join(r.out, "link-"+client+".pcap") }

// recordPackage writes what the clients install to the run's output.
func (r *tnRun) recordPackage() error {
	data, err := json.MarshalIndent(r.pkg, "", "  ")
	if err != nil {
		return fmt.Errorf("encoding the package record: %w", err)
	}
	return os.WriteFile(filepath.Join(r.out, "installed-package.json"), append(data, '\n'), 0o644)
}

// tnContext is the run's context: it ends at the deadline or on an
// interrupt. release frees it.
func tnContext(deadline time.Duration) (context.Context, func()) {
	ctx, cancel := context.WithTimeout(context.Background(), deadline)
	sig := make(chan os.Signal, 1)
	signal.Notify(sig, os.Interrupt, syscall.SIGTERM)
	go func() {
		if _, ok := <-sig; ok {
			log.Warn(tag, "interrupted: stopping the test network")
			cancel()
		}
	}()
	return ctx, func() {
		signal.Stop(sig)
		cancel()
	}
}

func tnSetAddresses(topo testnet.Topology) {
	for _, c := range topo.Clients {
		tnClientAddr[c.Name] = topo.Address(c)
	}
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

// check records a step that does not end the scenario when it fails: what
// follows still runs and is reported, so one defect does not hide the
// results behind it. The run fails as for any other failed step.
func (r *tnRun) check(name string, err error) {
	if err != nil {
		r.steps = append(r.steps, tnStep{name, "failed", err.Error()})
		r.failed = true
		log.Fail(tag, name+": "+err.Error())
		return
	}
	r.steps = append(r.steps, tnStep{name, "passed", ""})
	log.Info(tag, "passed: "+name)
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

// tnPackageLine names the package the clients install, as the log and the
// summary state it.
func tnPackageLine(rec dist.InstallRecord) string {
	return fmt.Sprintf("Installed package: dist/%s  sha256 %s  %s  (%s; manifest %s, run %s of %s, dirty=%v, target %s, profile %s)",
		rec.Artifact, rec.SHA256, rec.VersionLine, rec.Status, rec.ManifestSHA256,
		rec.RunToken, rec.Source.Commit, rec.Source.Dirty, rec.Target, rec.Profile)
}

func (r *tnRun) start(ctx context.Context, image, stage string, sc tnScenario) bool {
	base, err := filepath.EvalSymlinks(image)
	if err != nil {
		return r.step("prepare", err)
	}
	if err := (&vmctl.DiskManager{}).CreateAppDisk(stage, filepath.Join(r.tmp, "app.ext2")); err != nil {
		return r.step("prepare", fmt.Errorf("package disk: %w", err))
	}
	if !r.bootVMs(ctx, base, sc) {
		return false
	}
	if !r.step("network VM ready", r.net.WaitReady(5*time.Minute)) {
		return false
	}
	for _, c := range r.topo.Clients {
		if !r.step(c.Name+" ready", r.clients[c.Name].WaitReady(5*time.Minute)) {
			return false
		}
		if !r.step(c.Name+" installed the verified package", r.installed(c.Name)) {
			return false
		}
	}
	return true
}

// bootVMs boots the network VM, then the client VMs.
func (r *tnRun) bootVMs(ctx context.Context, base string, sc tnScenario) bool {
	if !r.startNetwork(ctx, base) {
		return false
	}
	for i, c := range r.topo.Clients {
		if !r.startClient(ctx, base, i, c, sc) {
			return false
		}
	}
	return true
}

// startNetwork boots the network VM; a failure is recorded as a step.
func (r *tnRun) startNetwork(ctx context.Context, base string) bool {
	netScript, err := testnet.NetworkScript(r.topo)
	if err != nil {
		return r.step("prepare", err)
	}
	f, err := r.prepareVM(base, "net", netScript)
	if err != nil {
		return r.step("prepare", err)
	}
	r.net, err = testnet.StartVM(ctx, "net", f, testnet.NetworkArgs(r.topo, f, testnet.Resources{MemoryMB: 512, Cores: 1}, r.tmp))
	if err != nil {
		return r.step("start network VM", err)
	}
	return true
}

// prepareVM makes the configuration disk and the overlay of one VM.
func (r *tnRun) prepareVM(base, name, script string) (testnet.VMFiles, error) {
	f, err := r.vmFiles(name)
	if err != nil {
		return f, err
	}
	if err := r.configDisk(name, script, f.Config); err != nil {
		return f, err
	}
	ov, err := disk.CreateOverlay(base, r.tmp)
	if err != nil {
		return f, err
	}
	f.Overlay = ov.Path
	return f, nil
}

// startClient boots the i-th client VM and connects its terminal; a failure
// is recorded as a step.
func (r *tnRun) startClient(ctx context.Context, base string, i int, c testnet.Client, sc tnScenario) bool {
	cf, err := r.vmFiles(c.Name)
	if err != nil {
		return r.step("prepare", err)
	}
	co := sc.clients(c)
	co.Package = testnet.Package{Target: r.pkg.Target, File: filepath.Base(r.pkg.Artifact), Root: r.pkg.RootDir, SHA256: r.pkg.SHA256}
	script, err := testnet.ClientScript(r.topo, c, co)
	if err != nil {
		return r.step("prepare", err)
	}
	cf, err = r.prepareVM(base, c.Name, script)
	if err != nil {
		return r.step("prepare", err)
	}
	cf.Capture = r.captureFor(c.Name)
	r.secondLink(&cf, c)
	cf.Reboots = sc.reboots
	vm, err := testnet.StartVM(ctx, c.Name, cf, testnet.ClientArgs(i, cf, testnet.Resources{MemoryMB: 768, Cores: 1}))
	if err != nil {
		return r.step("start "+c.Name, err)
	}
	r.clients[c.Name] = vm
	// The terminal socket waits for this connection before the guest
	// boots (ClientArgs: wait=on): every byte the client writes to
	// console from its first prompt on reaches the harness.
	rows, cols := co.Rows, co.Cols
	if rows <= 0 || cols <= 0 {
		rows, cols = tnRows, tnCols
	}
	t, err := testnet.DialTerm(cf.TUI, rows, cols, 60*time.Second)
	if err != nil {
		return r.step(c.Name+" terminal", err)
	}
	r.terms[c.Name] = t
	return true
}

// secondLink gives a client with two NICs its second link, and captures
// both.
func (r *tnRun) secondLink(f *testnet.VMFiles, c testnet.Client) {
	if c.Second == "" {
		return
	}
	f.LinkSock2 = testnet.LinkSocket(r.tmp, c.Name+"-b")
	f.Capture, f.Capture2 = r.linkPath(c.Name), r.linkPath(c.Name+"-b")
}

// installed checks what a client VM reports of the package it installed:
// the digest its sha256sum computed and the version line its installed
// launcher printed must be those of the verified package, so the bytes
// that run are the bytes dist/ holds.
func (r *tnRun) installed(name string) error {
	dir := filepath.Join(r.out, name)
	got, err := os.ReadFile(filepath.Join(dir, "installed-sha256.txt"))
	if err != nil {
		return fmt.Errorf("no installed-sha256.txt: %w", err)
	}
	want := fmt.Sprintf("%s  %s\n", r.pkg.SHA256, r.pkg.Artifact)
	if string(got) != want {
		return fmt.Errorf("the VM installed %q, the verified package is %q", strings.TrimSpace(string(got)), strings.TrimSuffix(want, "\n"))
	}
	ver, err := os.ReadFile(filepath.Join(dir, "installed-version.txt"))
	if err != nil {
		return fmt.Errorf("no installed-version.txt: %w", err)
	}
	if v := strings.TrimSpace(string(ver)); v != r.pkg.VersionLine {
		return fmt.Errorf("the installed package reports %q, the manifest records %q", v, r.pkg.VersionLine)
	}
	return nil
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
	fmt.Println("  " + tnPackageLine(r.pkg))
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
		err = fmt.Errorf("exit %d, expected %d: %s", rc, wantRC, strings.TrimSpace(testnet.LastLines(out, 4)))
	}
	return r.step(name, err)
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
		if b, err := os.ReadFile(filepath.Join(dir, "app-exit")); err == nil {
			log.Info(tag, fmt.Sprintf("%s: the client exited with status %s", name, strings.TrimSpace(string(b))))
		}
		_ = os.WriteFile(filepath.Join(dir, "screen.txt"), []byte(t.Screen.Text()+"\n"), 0o644)
		_ = os.WriteFile(filepath.Join(dir, "terminal.raw"), []byte(t.Screen.Raw()), 0o644)
		_ = t.WriteTiming(filepath.Join(dir, "terminal.timing"))
	}
}

const tnPass = "umbravox testnet passphrase seven random words here"

// launch connects to a client's terminal and answers its launch prompts.
func (r *tnRun) launch(n string) bool {
	t, err := r.term(n)
	if !r.step(n+" terminal", err) {
		return false
	}
	return r.step(n+" launch (identity store passphrase)", t.StartupNamed(r.names[n], tnPass, 3*time.Minute))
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

// tnManual is the AT-06 journey (see the scenario table): no DHT, no LAN,
// no rendezvous, so a2 reaches a1 only through the endpoint of a1's
// card, through the pinned handshake. A different identity at a1's
// address is then refused: a1 is replaced by a fresh identity at the same
// address, and a2's pinned dial to a1 fails (the new identity has no knock
// entry for a2 and refuses the connection; a2 gets no session).
func tnManual(r *tnRun) {
	defer r.dumpScreens()
	if !r.launchAll("a1", "a2") {
		return
	}
	fps, ok := r.fingerprints("a1", "a2")
	if !ok {
		return
	}
	if !r.pairUnverified("a2", "a1", fps) || !r.verifyBoth("a2", "a1", fps) {
		return
	}
	if !r.connectAndChat("a2", "a1", fps["a1"]) || !r.reinstall("a2", fps["a2"]) {
		return
	}
	if !r.otherFolder("a2", fps, "a1") {
		return
	}
	tnOtherIdentityRefused(r, fps["a1"])
}

// launchAll launches each client in turn.
func (r *tnRun) launchAll(names ...string) bool {
	for _, n := range names {
		if !r.launch(n) {
			return false
		}
	}
	return true
}

// fingerprints reads the full fingerprint of each client.
func (r *tnRun) fingerprints(names ...string) (map[string]string, bool) {
	fps := map[string]string{}
	for _, n := range names {
		fp, ok := r.fingerprint(n)
		if !ok {
			return nil, false
		}
		fps[n] = fp
	}
	return fps, true
}

// tnOtherIdentityRefused: a1 becomes another identity (a new identity
// store) at the same address; a2 still pins a1's fingerprint there.
func tnOtherIdentityRefused(r *tnRun, pinned string) {
	if !r.restartApp("a1", "rm -f /work/data/identity.store") {
		return
	}
	if !r.step("a1's replacement is another identity", r.fingerprintDiffers("a1", pinned)) {
		return
	}
	if !r.restartApp("a2", "") {
		return
	}
	t2 := r.terms["a2"]
	if !r.step("a2 dials a1's pinned address", openChat(t2, pinned)) {
		return
	}
	err := t2.WaitFor("the refused dial", 90*time.Second, tnDialRefused)
	if !r.step("a2's dial to the other identity fails", err) {
		return
	}
	// A passing check is a recorded step too: the status line (the last
	// lines of the screen) must not show a session with the other identity.
	if !r.step("a2's status line shows no session with the other identity",
		tnExpectLacks(testnet.LastLines(t2.Screen.Text(), 3), "Connected #")) {
		return
	}
	r.step("the other identity refused the connection without a contact's knock",
		r.terms["a1"].WaitText("Refused a connection without a contact's knock", 30*time.Second))
}

func tnDialRefused(s string) bool {
	return strings.Contains(s, "did not connect") || strings.Contains(s, "Failed:")
}

// fingerprintDiffers reports whether n's identity panel shows a full
// fingerprint other than old.
func (r *tnRun) fingerprintDiffers(n, old string) error {
	fp, err := testnet.ReadFingerprint(r.terms[n].Screen.Text())
	if err != nil {
		return err
	}
	if fp == old {
		return fmt.Errorf("the fingerprint did not change")
	}
	return nil
}

func tnExpectLacks(s, sub string) error {
	if strings.Contains(s, sub) {
		return fmt.Errorf("%q is on screen", sub)
	}
	return nil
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
	entry, ok := r.bootstrapEntry()
	if !ok {
		return
	}
	if !r.step("the entry names s1's address and the DHT port", tnExpectPrefix(entry, s1addr+":7854#")) {
		return
	}
	if !r.entrySurvivesRestart(entry) {
		return
	}
	if !r.publishEntry(entry) {
		return
	}
	r.serverNames("u1", "u2")
	if !r.tooSmallThenPublished() {
		return
	}
	fps, ok := r.fingerprints("u1", "u2")
	if !ok {
		return
	}
	if !r.pairUp("u1", "u2", fps) {
		return
	}
	r.churnThenSearch(fps)
}

// churnThenSearch: after the churn's session, what the nodes keep (UAT-26).
func (r *tnRun) churnThenSearch(fps map[string]string) bool {
	return tnChurn(r, fps["u1"]) && r.dhtServersHoldNothing(fps) && r.dhtWireClean(fps)
}

// bootstrapEntry launches s1 and reads the DHT bootstrap entry it shows.
func (r *tnRun) bootstrapEntry() (string, bool) {
	if !r.launch("s1") {
		return "", false
	}
	entry, err := r.readEntry("s1", 0)
	return entry, r.step("s1 shows its DHT bootstrap entry", err)
}

// entrySurvivesRestart: s1 shows the same entry after a restart.
func (r *tnRun) entrySurvivesRestart(entry string) bool {
	mark := r.terms["s1"].Screen.RawLen()
	if !r.restartApp("s1", "") {
		return false
	}
	again, err := r.readEntry("s1", mark)
	if !r.step("s1 shows an entry after the restart", err) {
		return false
	}
	return r.step("s1 keeps its DHT key across the restart", tnExpectEqual(again, entry))
}

// joinDHT starts and launches each client, which joins the DHT through the
// DNS record.
func (r *tnRun) joinDHT(names ...string) bool {
	for _, n := range names {
		if !r.expectCtl(r.clients[n], n+" starts the client", "app_start", 0, 30*time.Second) {
			return false
		}
		if !r.launch(n) {
			return false
		}
		raw := r.terms[n].Screen.Raw()
		if strings.Contains(raw, "DHT start failed") {
			r.step(n+" joins the DHT through the DNS record", fmt.Errorf("%s", testnet.LastLines(raw[strings.Index(raw, "DHT start failed"):], 1)))
			return false
		}
		if !r.step(n+" joins the DHT through the DNS record", tnExpectContains(raw, "DHT participation enabled")) {
			return false
		}
	}
	return true
}

// tnChurn: u1 moves from .10 to .20 and restarts, advertising the new
// address; the address in its card is gone. u2 restarts too, so no session
// from before the move is left to be reused.
func tnChurn(r *tnRun, u1fp string) bool {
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
	mark := r.terms["u1"].Screen.RawLen()
	if !r.restartApp("u1", move+"\n"+testnet.LogMarkScript) {
		return false
	}
	if !r.expectCtl(r.clients["u2"], "u2 cannot reach u1's old address", "ping -c 2 -W 2 "+oldAddr+" >/dev/null", 1, 30*time.Second) {
		return false
	}
	// The restarted u1 publishes at its first round, or at a later tick
	// once it knows nodes in enough networks; then u2 can look it up.
	if !r.waitLog("u1", "u1 publishes again after the move", `presence\.card\.announce`) {
		return false
	}
	if !r.step("u1's DHT runs after the restart", tnExpectContains(r.terms["u1"].Screen.RawSince(mark), "DHT participation enabled")) {
		return false
	}
	return r.connectAndChat("u2", "u1", u1fp)
}

// publishEntry writes the DHT TXT record with the bootstrap entry and
// reloads the test DNS server.
func (r *tnRun) publishEntry(entry string) bool {
	conf := fmt.Sprintf("txt-record=%s,\"umbravox-dht=%s\"\n", testnet.DHTRecord, entry)
	if !r.step("write the DNS record", os.WriteFile(filepath.Join(r.net.Files.Output, "dns.conf"), []byte(conf), 0o644)) {
		return false
	}
	return r.expectCtl(r.net, "DNS server serves the entry", "dns_reload && sleep 1", 0, 30*time.Second)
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
	// The composer takes text only with the chat pane focused. The focus
	// is not shown and Tab cycles it (ContactPane, ChatPane, IdentityPane,
	// where Enter opens My Identity: a Tab here opened its passphrase
	// prompt on 2026-12-19); a click anywhere in the chat region focuses
	// it (Input.hs handleChatRegionClick). The formatting toolbar sits on
	// the top border of the composer: two rows below it is the composer.
	if err := focusComposer(t); err != nil {
		return err
	}
	if err := t.TypeText(text); err != nil {
		return err
	}
	t.Settle(500*time.Millisecond, 20*time.Second)
	if !strings.Contains(t.Screen.Text(), text) {
		return fmt.Errorf("the composer does not show %q", text)
	}
	return t.Type(testnet.KeyEnter)
}

// focusComposer clicks into the message box (see tnSay).
func focusComposer(t *testnet.Term) error {
	row, col, ok := testnet.FindText(t.Screen.Text(), "[ Bold ]")
	if !ok {
		return fmt.Errorf("the composer is not on screen")
	}
	return t.ClickAt(col+5, row+3)
}

// The network VM's packet counters (nftables, bridge family, prerouting
// on a client's bridge port; testnet.CounterScript): mDNS packets (UDP
// 5353) from one client's port in the chain "pre"; every TCP and UDP
// packet from it in "pkts" (a first launch that must send nothing; ICMP,
// which only the guest's own kernel answers with, is not counted).
const (
	mdnsChain    = "pre"
	packetsChain = "pkts"
)

func mdnsCounter(client string) string {
	s, err := testnet.CounterScript(mdnsChain, client, "ip protocol udp udp dport 5353")
	if err != nil {
		panic(err)
	}
	return s
}

func packetCounter(client string) string {
	s, err := testnet.CounterScript(packetsChain, client, "ip protocol tcp", "ip protocol udp")
	if err != nil {
		panic(err)
	}
	return s
}

// portsChain counts the same client's packets by destination port, for the
// breakdown of a counter that should have stayed at zero (DNS and NTP are
// what a guest system asks for by itself; 7853-7855 are the client's).
const (
	portsChain   = "ports"
	portDNS      = "ip protocol udp udp dport 53"
	portNTP      = "ip protocol udp udp dport 123"
	portMDNS     = "ip protocol udp udp dport 5353"
	portDNSTCP   = "ip protocol tcp tcp dport 53"
	portListener = "ip protocol tcp tcp dport 7853"
	portDHT      = "ip protocol tcp tcp dport 7854"
	portRelay    = "ip protocol tcp tcp dport 7855"
)

var portRules = []string{portDNS, portNTP, portMDNS, portDNSTCP, portListener, portDHT, portRelay}

// portCounters sets up the per-port counters of a client.
func portCounters(client string) string {
	s, err := testnet.CounterScript(portsChain, client, portRules...)
	if err != nil {
		panic(err)
	}
	return s
}

// portReport returns the per-port counters of the network VM as one line.
func (r *tnRun) portReport() string {
	script, err := testnet.CountScript(portsChain)
	if err != nil {
		return err.Error()
	}
	rc, out, err := r.net.Ctl(script, 30*time.Second)
	if err != nil || rc != 0 {
		return fmt.Sprintf("nft exit %d: %v %s", rc, err, testnet.LastLines(out, 2))
	}
	counts, err := testnet.ChainRuleCounts(out)
	if err != nil {
		return err.Error()
	}
	var b strings.Builder
	for i, c := range counts {
		if i < len(portRules) {
			fmt.Fprintf(&b, "%s=%d ", portRules[i], c)
		} else {
			fmt.Fprintf(&b, "rule%d=%d ", i, c)
		}
	}
	return strings.TrimSpace(b.String())
}

// countStep is the step on a counter chain: nothing counted (the claim
// of a client that must send nothing) or something counted (the control
// that shows the counter works).
func (r *tnRun) countStep(chain, name string, nonzero bool) bool {
	n, err := r.chainCount(chain)
	if err == nil {
		switch {
		case nonzero && n == 0:
			err = fmt.Errorf("no packet counted (the counter does not work)")
		case !nonzero && n != 0:
			err = fmt.Errorf("%d packets counted (%s)", n, r.portReport())
		}
	}
	return r.step(name, err)
}

// chainCount sums the packet counters of the chain's rules.
func (r *tnRun) chainCount(chain string) (int, error) {
	script, err := testnet.CountScript(chain)
	if err != nil {
		return 0, err
	}
	rc, out, err := r.net.Ctl(script, 30*time.Second)
	if err != nil {
		return 0, err
	}
	if rc != 0 {
		return 0, fmt.Errorf("nft exit %d: %s", rc, testnet.LastLines(out, 2))
	}
	n, err := testnet.ChainCounts(out)
	if err != nil {
		return 0, fmt.Errorf("%w in %q", err, testnet.LastLines(out, 3))
	}
	return n, nil
}

// nearbyShows waits until F4 > Find Nearby on client n lists the peer at
// addr (want) or no longer lists it (!want). The dialog names peers by
// random ID, so the address is read from each listed peer's View.
func (r *tnRun) nearbyShows(n, addr string, want bool, timeout time.Duration) error {
	at := strings.Replace(addr, ":", " port ", 1)
	if !strings.Contains(at, " port ") {
		at += " port " + tnListenPort
	}
	deadline := time.Now().Add(timeout)
	for {
		listed, err := r.terms[n].NearbyListing(at)
		if err == nil && listed == want {
			return nil
		}
		if time.Now().After(deadline) {
			return listFailure(n, addr, want, err)
		}
		time.Sleep(5 * time.Second)
	}
}

// listFailure is the error of a list that never came to show what was
// wanted: the last read's error, or what the list shows.
func listFailure(n, addr string, want bool, err error) error {
	if err != nil {
		return err
	}
	if want {
		return fmt.Errorf("%s does not list %s", n, addr)
	}
	return fmt.Errorf("%s still lists %s", n, addr)
}

// tnListenPort is the clients' listen port (their advertised_endpoint).
const tnListenPort = "7853"

// lanSwitch turns the LAN (mDNS) switch of client n on or off in Settings
// (F2, Settings, Simple tab, item 3) and waits for the status that says it
// was applied; the dialog is closed afterwards.
func (r *tnRun) lanSwitch(n string, on bool) error {
	t := r.terms[n]
	if err := t.PrefsMenu(testnet.MenuSettings); err != nil {
		return err
	}
	from, to := "[OFF]", "[ON]"
	if !on {
		from, to = "[ON]", "[OFF]"
	}
	if err := t.WaitText("3. Find Nearby:   "+from, 15*time.Second); err != nil {
		return err
	}
	if err := t.Type("3"); err != nil {
		return err
	}
	if err := t.WaitText("3. Find Nearby:   "+to, 15*time.Second); err != nil {
		return err
	}
	status := testnet.StatusLANOn
	if !on {
		status = testnet.StatusLANOff
	}
	if err := t.WaitText(status, 15*time.Second); err != nil {
		return err
	}
	return t.Type(testnet.KeyEsc)
}

// lanOn / lanOff as steps.
func (r *tnRun) lanOn(n string) bool {
	return r.step(n+" turns the LAN switch on in Settings", r.lanSwitch(n, true))
}
func (r *tnRun) lanOff(n string) bool {
	return r.step(n+" turns the LAN switch off in Settings", r.lanSwitch(n, false))
}

// mdnsQuiet asserts that the mDNS counter of client n does not move in
// dur seconds (the counter must have been set up before).
func (r *tnRun) mdnsQuiet(n string, dur time.Duration) error {
	start, err := r.chainCount(mdnsChain)
	if err != nil {
		return err
	}
	time.Sleep(dur)
	end, err := r.chainCount(mdnsChain)
	if err != nil {
		return err
	}
	if end != start {
		return fmt.Errorf("%d mDNS packets from %s in %s", end-start, n, dur)
	}
	return nil
}

// tnLAN is the AT-05 journey (see the scenario table).
func tnLAN(r *tnRun) {
	defer r.dumpScreens()
	// The counter goes up before the clients start (the scenario starts
	// them): "no mDNS before the opt-in" counts a2's whole first launch
	// from its first byte, the start itself included.
	if !r.expectCtl(r.net, "count a2's mDNS packets", mdnsCounter("a2"), 0, 30*time.Second) {
		return
	}
	for _, n := range []string{"a1", "a2"} {
		if !r.expectCtl(r.clients[n], n+" starts the client", "app_start", 0, 30*time.Second) {
			return
		}
		if !r.launch(n) {
			return
		}
	}
	a1addr, a2addr := tnClientAddr["a1"], tnClientAddr["a2"]
	// The switch is off by default: nothing is announced before the opt-in.
	if !r.step("a2 sends no mDNS before the LAN switch is turned on (the default)", r.mdnsQuiet("a2", 25*time.Second)) {
		return
	}
	if !r.lanOnAll("a1", "a2") {
		return
	}
	if !r.findThenPair(a1addr, a2addr) {
		return
	}
	tnLANOptOut(r, a2addr)
}

// lanOnAll / lanOffAll turn each client's LAN switch on or off.
func (r *tnRun) lanOnAll(names ...string) bool {
	for _, n := range names {
		if !r.lanOn(n) {
			return false
		}
	}
	return true
}

func (r *tnRun) lanOffAll(names ...string) bool {
	for _, n := range names {
		if !r.lanOff(n) {
			return false
		}
	}
	return true
}

// findEachOther: a1 and a2 list each other in F4 > Find Nearby; when ends the step
// names.
func (r *tnRun) findEachOther(when, a1addr, a2addr string) bool {
	if !r.step("a1 finds a2 by mDNS"+when, r.nearbyShows("a1", a2addr, true, 60*time.Second)) {
		return false
	}
	return r.step("a2 finds a1 by mDNS"+when, r.nearbyShows("a2", a1addr, true, 60*time.Second))
}

// findThenPair: the two list each other, then pair from Find Nearby.
func (r *tnRun) findThenPair(a1addr, a2addr string) bool {
	return r.findEachOther("", a1addr, a2addr) && r.nearbyPairAndChat()
}

// tnLANOptOut: a2 announces while on (the control), then turns the switch
// off, sends nothing and is dropped by a1.
func tnLANOptOut(r *tnRun, a2addr string) {
	time.Sleep(25 * time.Second) // the announce interval is 10 s
	if !r.countStep(mdnsChain, "a2 sends mDNS with the LAN switch on (control)", true) {
		return
	}
	if !r.lanOff("a2") {
		return
	}
	time.Sleep(2 * time.Second)
	if !r.step("a2 sends no mDNS with the LAN switch off", r.mdnsQuiet("a2", 40*time.Second)) {
		return
	}
	r.step("a1 drops a2 after the eviction time", r.nearbyShows("a1", a2addr, false, 60*time.Second))
}

// tnNAT is the AT-07 journey (see the scenario table).
func tnNAT(r *tnRun) {
	defer r.dumpScreens()
	entry, second, ok := r.natStart()
	if !ok {
		return
	}
	fps, ok := r.fingerprints("b1", "c1")
	if !ok {
		return
	}
	if !r.pairUp("b1", "c1", fps) {
		return
	}
	if !r.fastRelayChat("b1", "c1", fps["c1"]) ||
		!r.step("fast: the chat goes through two helpers", r.terms["b1"].WaitText(uiTwoHelpers, time.Minute)) {
		return
	}
	// Relay-only (MVP-S08): b1 restarts with relay_only = on; it may reach
	// c1 only through a relay it keeps for c1 (from c1's relay notice).
	if !r.restartApp("b1", "conf_set relay_only on") {
		return
	}
	r.relayOnlyThenLoad(entry, second, fps)
}

// relayOnlyThenLoad: the relay-only chat and search, the relay failures, the
// second relay and the second client behind NAT b; each needs the one before.
func (r *tnRun) relayOnlyThenLoad(entry, second string, fps map[string]string) {
	_ = r.penumbraThenSearch(fps) && r.relayFailures(entry, fps) && r.relayFailover(entry, second, fps) &&
		r.secondBehindNAT(entry+","+second, fps)
}

// natStart reads both relay entries, starts the count of r1's own
// connections and starts b1 and c1 with both relays configured.
func (r *tnRun) natStart() (string, string, bool) {
	if !r.operatorRelay("r2") {
		return "", "", false
	}
	entry, ok := r.relayEntry()
	second, ok2 := r.relayEntryOf("r2")
	if !ok || !ok2 || !r.relayDialsNobody() {
		return "", "", false
	}
	r.serverNames("b1", "c1")
	return entry, second, r.natsSeparate() && r.startWithRelay(entry+","+second, "b1", "c1")
}

// penumbraThenSearch: after the relay-only chat, what the relay keeps
// (UAT-26).
func (r *tnRun) penumbraThenSearch(fps map[string]string) bool {
	return r.relayChat("b1", "c1", fps["c1"], "penumbra") && r.relayHoldsNothing(fps)
}

// relayEntry reads the relay entry r1 shows.
func (r *tnRun) relayEntry() (string, bool) { return r.relayEntryOf("r1") }

// relayEntryOf reads the relay entry client n shows.
func (r *tnRun) relayEntryOf(n string) (string, bool) {
	t, err := r.term(n)
	if !r.step(n+" terminal", err) {
		return "", false
	}
	var entry string
	err = t.WaitFor("the relay entry", 90*time.Second, func(s string) bool {
		e, e2 := testnet.ReadRelayEntry(s + "\n" + t.Screen.Raw())
		entry = e
		return e2 == nil
	})
	if !r.step(n+" shows its relay entry", err) {
		return "", false
	}
	return entry, r.step("the entry names "+n+"'s address and the relay port", tnExpectPrefix(entry, tnClientAddr[n]+":7855#"))
}

// natsSeparate: the NATs leave no direct route between b1 and c1, and both
// reach r1.
func (r *tnRun) natsSeparate() bool {
	if !r.expectCtl(r.clients["b1"], "b1 cannot reach c1's address (NAT C)", "ping -c 2 -W 2 "+tnClientAddr["c1"]+" >/dev/null", 1, 30*time.Second) {
		return false
	}
	for _, n := range []string{"b1", "c1"} {
		if !r.expectCtl(r.clients[n], n+" reaches the relay", "ping -c 2 -W 2 "+tnClientAddr["r1"]+" >/dev/null", 0, 30*time.Second) {
			return false
		}
	}
	return true
}

// startWithRelay starts and launches each client with the relay configured.
func (r *tnRun) startWithRelay(entry string, names ...string) bool {
	for _, n := range names {
		if !r.startUnlaunched(entry, n) || !r.launch(n) {
			return false
		}
	}
	return true
}

// startUnlaunched starts the client with the relay configured and leaves it
// at its first prompt.
func (r *tnRun) startUnlaunched(entry, n string) bool {
	return r.expectCtl(r.clients[n], n+" starts the client with the relay",
		"conf_set relays '"+entry+"'\napp_start", 0, 30*time.Second)
}

// expectCtlFails runs a control script that must not succeed and must say
// so: its failure is the expected one only when the output shows want
// (testnet.RefusedCtl). A script that did not run (Ctl's error: a timeout,
// a stuck share, a VM that ended) fails the step: a check that could not
// run is never a refusal (fail closed; the review of B9 found a timed-out
// or never-run check recorded as passed).
func (r *tnRun) expectCtlFails(vm *testnet.VM, name, script, want string, timeout time.Duration) bool {
	rc, out, err := vm.Ctl(script, timeout)
	if err != nil {
		return r.step(name, err)
	}
	return r.step(name, testnet.RefusedCtl(rc, out, want))
}

// drillSendError is ldns drill's own text when no server answers a query
// (journeys run 3 of 2026-12-19, the DNS server stopped: "Error: error
// sending query: Could not send or receive, because of network error",
// exit 1).
const drillSendError = "error sending query"

// dhtSwitch turns the DHT switch of client n on or off in the Privacy
// panel (F5, d) and waits for the status; the panel is closed afterwards.
func (r *tnRun) dhtSwitch(n string, on bool) error {
	t := r.terms[n]
	if err := t.OpenPrivacy(); err != nil {
		return err
	}
	want, status := "ON ", testnet.StatusDHTOn
	if !on {
		want, status = "OFF", testnet.StatusDHTOff
	}
	if err := t.PanelSetting(testnet.PanelDHT, want, "d"); err != nil {
		return err
	}
	if err := t.WaitText(status, 30*time.Second); err != nil {
		return err
	}
	return t.Type(testnet.KeyEsc)
}

// rawSince waits a moment after a restart and returns the client's raw
// terminal output since mark (what the start printed, before the TUI).
func (r *tnRun) rawSince(n string, mark int) string {
	time.Sleep(3 * time.Second)
	return r.terms[n].Screen.RawSince(mark)
}

// tnJourneys is the AT-16 journey matrix on one network (see the scenario
// table). Nothing of it is a substitute for the dedicated scenarios: each
// journey here is the shortest form that shows the journey's own claim.
func tnJourneys(r *tnRun) {
	defer r.dumpScreens()
	entry, ok := r.bootstrapEntry()
	if !ok {
		return
	}
	if !r.journeyNodes(entry) {
		return
	}
	// J1, the first launch: every switch is off by default, so nothing
	// leaves the client (UAT-01/02: no discovery, bootstrap or relay
	// before consent; AT-16: first-launch egress). a1's counters go up
	// on its bridge port before its client is started, and the harness
	// starts it (StartApp off for these clients), so the count is a1's
	// whole first launch from its first byte: the start before and after
	// the passphrase, the main screen, and 30 s after a2's launch. Only
	// a1's port is counted (s1's and a2's traffic is not), and the guest
	// runs no name or time service of its own (nix/vm-testnet.nix). The
	// review of B9: a counter installed after the launch measured only
	// what followed it, and the start-up burst it exists to catch was
	// outside it.
	if !r.expectCtl(r.net, "count a1's TCP and UDP packets", packetCounter("a1")+"\n"+portCounters("a1"), 0, 30*time.Second) {
		return
	}
	for _, n := range []string{"a1", "a2"} {
		if !r.expectCtl(r.clients[n], n+" starts the client", "app_start", 0, 30*time.Second) {
			return
		}
		if !r.launch(n) {
			return
		}
	}
	time.Sleep(30 * time.Second)
	if !r.countStep(packetsChain, "a1's first launch sends nothing (no consent given; counted from its start to 30 s after a2's launch)", false) {
		return
	}
	tnServiceJourneys(r)
	// UAT-05: s2 and s3 are the pair no journey has made contacts; lan has
	// no spare pair.
	r.unansweredRequest("s2", "s3")
}

// journeyNodes starts s2 and s3 and switches them findable, so that with s1
// there are DHT nodes in three networks to publish through.
func (r *tnRun) journeyNodes(entry string) bool {
	return r.publishWithNodes(entry, "s2", "s3") && r.makeFindable("s2", "s3")
}

// tnServiceJourneys runs J2 to J4; a journey that fails ends the scenario.
func tnServiceJourneys(r *tnRun) {
	_ = tnJourneyLAN(r) && tnJourneyDHT(r) && tnJourneyManual(r)
}

// tnJourneyLAN is J2, the LAN journey: opt-in, discovery, opt-out without a
// packet.
func tnJourneyLAN(r *tnRun) bool {
	if !r.expectCtl(r.net, "count a2's mDNS packets", mdnsCounter("a2"), 0, 30*time.Second) {
		return false
	}
	if !r.lanOnAll("a1", "a2") {
		return false
	}
	if !r.findEachOther(" after the LAN opt-in", tnClientAddr["a1"], tnClientAddr["a2"]) {
		return false
	}
	time.Sleep(25 * time.Second)
	if !r.countStep(mdnsChain, "a2 announces with the LAN switch on (control)", true) {
		return false
	}
	if !r.lanOffAll("a1", "a2") {
		return false
	}
	time.Sleep(2 * time.Second)
	return r.step("a2 sends no mDNS after the LAN opt-out", r.mdnsQuiet("a2", 40*time.Second))
}

// tnJourneyDHT is J3, the DHT journey: the opt-in bootstraps from the DNS
// record; the opt-in and a later opt-out are remembered across restarts
// (AT-16: remembered opt-in), with the LAN switch off throughout.
func tnJourneyDHT(r *tnRun) bool {
	if !r.publishJourney("a1") {
		return false
	}
	mark := r.terms["a1"].Screen.RawLen()
	if !r.restartApp("a1", "") {
		return false
	}
	if !r.step("a1's DHT opt-in is remembered across a restart (no key pressed)",
		tnExpectContains(r.rawSince("a1", mark), "DHT participation enabled")) {
		return false
	}
	if !r.step("a1 turns the DHT off in the Privacy panel", r.dhtSwitch("a1", false)) {
		return false
	}
	mark = r.terms["a1"].Screen.RawLen()
	if !r.restartApp("a1", "") {
		return false
	}
	if err := tnExpectLacks(r.rawSince("a1", mark), "DHT participation enabled"); err != nil {
		r.step("a1's DHT opt-out is remembered across a restart", err)
		return false
	}
	r.step("a1's DHT opt-out is remembered across a restart", nil)
	return true
}

// tnJourneyManual is J4, the manual journey with every service down: the DNS
// server is stopped, no DHT, no LAN, no rendezvous; a card's endpoint
// and the pinned handshake are enough.
func tnJourneyManual(r *tnRun) bool {
	if !r.expectCtl(r.net, "the DNS server is stopped", "dns_stop", 0, 30*time.Second) {
		return false
	}
	if !r.expectCtlFails(r.clients["a2"], "a2 cannot resolve the test zone (the DNS server is down)",
		"drill -Q TXT "+testnet.DHTRecord+" @"+testnet.DNSAddr, drillSendError, 30*time.Second) {
		return false
	}
	fps, ok := r.fingerprints("a1", "a2")
	if !ok {
		return false
	}
	if !r.pairUp("a2", "a1", fps) {
		return false
	}
	return r.connectAndChat("a2", "a1", fps["a1"])
}

// relayChat: from opens its chat with to (restarted first in the fast
// run, so no session is left) and must be connected through a relay; then
// text goes both ways.
func (r *tnRun) relayChat(from, to, fp, tag string) bool {
	return r.relayConnect(from, to, fp, tag) && r.exchange(tag+": ", tag+" ", from, to, r.terms[to])
}

// relayConnect is the part of relayChat before the texts.
func (r *tnRun) relayConnect(from, to, fp, tag string) bool {
	if tag == "fast" && !r.restartApp(from, "") {
		return false
	}
	tf := r.terms[from]
	// The direct attempt at the address in c1's card times out first.
	return r.step(tag+": "+from+" opens its chat with "+to, openChat(tf, fp)) &&
		r.step(tag+": "+from+" is connected to "+to+" through the relay", tf.WaitText("via relay", 180*time.Second))
}
