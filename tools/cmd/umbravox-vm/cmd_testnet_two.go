// SPDX-License-Identifier: Apache-2.0

package main

import (
	"fmt"
	"time"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/testnet"
)

// uiTwoHelpers is beside the name of a chat through two relays.
const uiTwoHelpers = "[2 helpers]"

// uiAnsweredHelped is there on the side that was dialled through a relay.
const uiAnsweredHelped = "[helper]"

func init() {
	tnScenarios["two-helpers"] = tnScenario{
		topo:     twoHelpersTopology(),
		clients:  tnNATClient,
		run:      tnTwoHelpers,
		deadline: 40 * time.Minute,
	}
}

// twoHelpersTopology: the two relays need public-looking addresses in two
// networks, because a relay extends to no private one and to none of its own.
func twoHelpersTopology() testnet.Topology {
	return testnet.Topology{
		LANs: []testnet.LAN{
			{Name: "r", Index: 1, Prefix: "11.1.0"}, {Name: "s", Index: 2, Prefix: "14.1.0"},
			{Name: "b", Index: 3, NAT: true}, {Name: "c", Index: 4, NAT: true},
		},
		Clients: []testnet.Client{
			{Name: "r1", LAN: "r", Host: 10}, {Name: "r2", LAN: "s", Host: 10},
			{Name: "b1", LAN: "b", Host: 10}, {Name: "c1", LAN: "c", Host: 10},
		},
	}
}

// tnTwoHelpers: b1 has r1 only and c1 has r2 only; b1's card request and the
// chat after it reach c1 through both.
func tnTwoHelpers(r *tnRun) {
	defer r.dumpScreens()
	if !r.operatorRelay("r2") {
		return
	}
	if !r.startEachWithOwnRelay() {
		return
	}
	fps, ok := r.fingerprints("b1", "c1")
	if !ok || !r.pairUp("b1", "c1", fps) || !r.fastRelayChat("b1", "c1", fps["c1"]) {
		return
	}
	if !r.step("b1 shows two helpers", r.terms["b1"].WaitText(uiTwoHelpers, time.Minute)) {
		return
	}
	r.dialsOnly("b1", "r1", "r2")
	r.dialsOnly("c1", "r2", "r1")
}

func relayChain(client string) string { return "relays" + client }

// countRelayDials counts the connections that leave client's NAT to r1 and to
// r2: what the relays see.  Each NAT has one client.
func (r *tnRun) countRelayDials(client, lan string) bool {
	script, err := testnet.CounterScript(relayChain(client), testnet.OutsidePort(lan),
		testnet.RuleDial(tnClientAddr["r1"]), testnet.RuleDial(tnClientAddr["r2"]))
	return r.step("the script that counts "+client+"'s relays", err) &&
		r.expectCtl(r.net, "count the relays "+client+" connects to", script, 0, 30*time.Second)
}

// dialsOnly: client has connected to its own relay (the control) and never to
// the other person's, which therefore has not seen its address.
func (r *tnRun) dialsOnly(client, own, other string) {
	counts, err := r.ruleCounts(relayChain(client))
	if err == nil {
		err = dialled(counts, own == "r1", own == "r2")
	}
	r.step(fmt.Sprintf("%s has connected to its relay %s and never to %s", client, own, other), err)
}

// startEachWithOwnRelay starts b1 with r1's relay and c1 with r2's.
func (r *tnRun) startEachWithOwnRelay() bool {
	first, ok := r.relayEntry()
	if !ok {
		return false
	}
	second, ok := r.relayEntryOf("r2")
	return ok && r.natsSeparate() && r.countRelayDials("b1", "b") && r.countRelayDials("c1", "c") &&
		r.startWithRelay(first, "b1") && r.startWithRelay(second, "c1")
}
