// SPDX-License-Identifier: Apache-2.0
package main

import "testing"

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
