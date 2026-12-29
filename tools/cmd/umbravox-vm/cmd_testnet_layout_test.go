// SPDX-License-Identifier: Apache-2.0
package main

import (
	"bytes"
	"encoding/base64"
	"os"
	"os/exec"
	"path/filepath"
	"strings"
	"testing"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/testnet"
)

// N2: a record is published only with DHT nodes in at least 3 networks
// other than the publisher's own.  In the scenarios where a client
// publishes, the other DHT clients must span them.
func TestPublishersHaveThreeOtherNetworks(t *testing.T) {
	for _, c := range []struct {
		scenario   string
		publishers []string
	}{{"dht", []string{"u1", "u2"}}, {"journeys", []string{"a1"}}} {
		sc := tnScenarios[c.scenario]
		for _, p := range c.publishers {
			own, ok := sc.topo.Client(p)
			if !ok {
				t.Fatalf("%s: no client %s", c.scenario, p)
			}
			if n := len(dhtNetworks(sc, own.LAN)); n < 3 {
				t.Errorf("%s: %s sees DHT nodes in %d other networks, 3 are needed", c.scenario, p, n)
			}
		}
	}
}

// dhtNetworks are the LANs but own that hold a client with the DHT on.
func dhtNetworks(sc tnScenario, own string) map[string]bool {
	lans := map[string]bool{}
	for _, cl := range sc.topo.Clients {
		if cl.LAN != own && sc.clients(cl).Config["dht"] == "on" {
			lans[cl.LAN] = true
		}
	}
	return lans
}

// UAT-18 reads the publisher's and the starting node's links, the study keeps
// the participant's and all-servers-gone reads who was dialled; no other
// scenario captures links.
func TestOnlyDHTHasLinkCaptures(t *testing.T) {
	for n, sc := range tnScenarios {
		want := map[string]string{"dht": "u1,s1", "study": "p1",
			"all-servers-gone": "r1,r2,b1,c1,d1"}[n]
		if got := strings.Join(sc.links, ","); got != want {
			t.Errorf("%s captures %q, expected %q", n, got, want)
		}
	}
}

// The manifest scenario's dialogs and messages are the product's.
func TestManifestTitles(t *testing.T) {
	var src []byte
	for _, f := range []string{"BootstrapScreen.hs", "BootstrapImport.hs", "BootstrapView.hs", "Diagnostics.hs", "Dialog.hs"} {
		b, err := os.ReadFile(filepath.Join("../../../src/UmbraVox/TUI", f))
		if err != nil {
			t.Fatal(err)
		}
		src = append(src, b...)
	}
	for _, s := range []string{bootMain, bootPreview, bootRefused, bootLists, bootList, bootImport, diagnostics,
		badSignature, "Import Link", "Trust and Import", "Add Node", `"Add node"`, "List imported", "Node added"} {
		if !strings.Contains(string(src), s) {
			t.Errorf("%q is not in the product", s)
		}
	}
}

// The study lab (not a candidate scenario): the participant's client is
// started by it, with no identity and no request scope.
func TestStudyScenario(t *testing.T) {
	sc, ok := tnScenarios["study"]
	if !ok {
		t.Fatal("study is not registered")
	}
	if err := sc.topo.Validate(); err != nil {
		t.Fatal(err)
	}
	if sc.deadline <= studyServeFor || sc.capture != "" {
		t.Errorf("deadline %s, capture %q", sc.deadline, sc.capture)
	}
	participantStartsBlank(t, sc)
}

func participantStartsBlank(t *testing.T, sc tnScenario) {
	t.Helper()
	tnSetAddresses(sc.topo)
	p1, _ := sc.topo.Client("p1")
	o := sc.clients(p1)
	if o.StartApp || len(o.Config) != 1 || o.Config["advertised_endpoint"] == "" {
		t.Errorf("the participant's client: started %t, config %v", o.StartApp, o.Config)
	}
}

func TestRecordFrames(t *testing.T) {
	reqs := []testnet.Request{{Src: "a", Dst: "b", Size: 300}, {Src: "a", Dst: "c", Size: 100},
		{Src: "c", Dst: "b", Size: 299}}
	if got := recordFrames(reqs, "a"); len(got) != 1 {
		t.Fatalf("frames %v", got)
	}
	if n, err := oneSize(recordFrames(reqs, "a")); err != nil || n != 300 {
		t.Errorf("size %d %v", n, err)
	}
	if _, err := oneSize(reqs); err == nil {
		t.Error("two lengths accepted")
	}
	if storedByOthers(reqs, 299, "a") != nil || storedByOthers(reqs, 299, "c") == nil {
		t.Error("the control accepts or misses the wrong request")
	}
}

func TestForgedLists(t *testing.T) {
	enc := func(b byte) string {
		return "umbravox://bootstrap#" + base64.RawURLEncoding.EncodeToString(bytes.Repeat([]byte{b}, 200))
	}
	got, err := forge(enc(1), enc(2))
	want := append(bytes.Repeat([]byte{1}, 136), bytes.Repeat([]byte{2}, 64)...)
	if err != nil || got != "umbravox://bootstrap#"+base64.RawURLEncoding.EncodeToString(want) {
		t.Errorf("forge: %v %v", got, err)
	}
	if c, err := tamper(enc(1)); err != nil || c == enc(1) || len(c) != len(enc(1)) {
		t.Errorf("tamper: %v %v", c, err)
	}
}

// The nearby scenario: a1 has two links, both captured; its counters and
// forged packets are shell; the words it waits for are the product's.
func TestNearbyScenario(t *testing.T) {
	sc, ok := tnScenarios["nearby"]
	if !ok {
		t.Fatal("nearby is not registered")
	}
	a1, _ := sc.topo.Client("a1")
	if sc.topo.Validate() != nil || a1.Second != "b" {
		t.Error("topology")
	}
	r := &tnRun{tmp: "t", out: "o"}
	f := testnet.VMFiles{}
	r.secondLink(&f, a1)
	if f.LinkSock2 == "" || f.Capture == "" || f.Capture2 == "" || f.Capture == f.Capture2 {
		t.Errorf("links %+v", f)
	}
}

// a1's counters are shell.
func TestNearbyCountScript(t *testing.T) {
	if out, err := exec.Command("bash", "-n", "-c", nbCountScript()).CombinedOutput(); err != nil {
		t.Errorf("bash -n: %v %s", err, out)
	}
}

// The words the nearby steps wait for are the product's.
func TestNearbyTexts(t *testing.T) {
	src := tuiSource(t)
	lan, err := os.ReadFile("../../../src/UmbraVox/App/LanConsent.hs")
	if err != nil {
		t.Fatal(err)
	}
	for _, s := range []string{"Find Nearby is off on this network: turn it on here", " is a VPN (point-to-point) link"} {
		if !strings.Contains(string(lan), s) {
			t.Errorf("%q is not in the product", s)
		}
	}
	for _, s := range []string{`" [o] "`, `"Go online"`, `"Go offline"`, `"     On " ++`, nbNoNode, `"` + bootMain + `"`} {
		if !strings.Contains(src, s) {
			t.Errorf("%q is not in the product", s)
		}
	}
}

// What a capture shows is judged: the address, a new ID, nothing elsewhere.
func TestNearbyOnNetwork(t *testing.T) {
	s := nbSide{name: "A", addr: "10.77.1.10"}
	ok := []testnet.Announcement{{Src: s.addr, ID: "x"}, {Src: s.addr, ID: "x"}}
	if _, err := onNetwork(ok, nil, s, map[string]bool{}); err != nil {
		t.Error(err)
	}
	for name, c := range map[string]struct {
		sent, other []testnet.Announcement
		seen        map[string]bool
	}{
		"old ID":  {ok, nil, map[string]bool{"x": true}},
		"other":   {ok, ok, nil},
		"address": {[]testnet.Announcement{{Src: "10.0.0.1", ID: "x"}}, nil, nil},
		"no ID":   {[]testnet.Announcement{{Src: s.addr}}, nil, nil},
		"two IDs": {append(ok, testnet.Announcement{Src: s.addr, ID: "y"}), nil, nil},
	} {
		if _, err := onNetwork(c.sent, c.other, s, c.seen); err == nil {
			t.Errorf("%s accepted", name)
		}
	}
}
