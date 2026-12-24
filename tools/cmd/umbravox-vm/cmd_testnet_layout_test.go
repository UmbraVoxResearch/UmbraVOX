// SPDX-License-Identifier: Apache-2.0
package main

import (
	"bytes"
	"encoding/base64"
	"os"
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

// UAT-18 reads the publisher's and the starting node's links; no other
// scenario captures them.
func TestOnlyDHTHasLinkCaptures(t *testing.T) {
	for n, sc := range tnScenarios {
		want := ""
		if n == "dht" {
			want = "u1,s1"
		}
		if got := strings.Join(sc.links, ","); got != want {
			t.Errorf("%s captures %q, expected %q", n, got, want)
		}
	}
}

// The manifest scenario's dialogs and messages are the product's.
func TestManifestTitles(t *testing.T) {
	var src []byte
	for _, f := range []string{"BootstrapScreen.hs", "BootstrapImport.hs", "BootstrapView.hs", "Diagnostics.hs"} {
		b, err := os.ReadFile(filepath.Join("../../../src/UmbraVox/TUI", f))
		if err != nil {
			t.Fatal(err)
		}
		src = append(src, b...)
	}
	for _, s := range []string{bootMain, bootPreview, bootRefused, bootLists, bootList, bootImport, diagnostics,
		badSignature, "Import Link", "Trust and Import", "Add Node", "Add node: ", "List imported", "Node added"} {
		if !strings.Contains(string(src), s) {
			t.Errorf("%q is not in the product", s)
		}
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
