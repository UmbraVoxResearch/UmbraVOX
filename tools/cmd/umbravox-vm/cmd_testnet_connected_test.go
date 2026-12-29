// SPDX-License-Identifier: Apache-2.0
package main

import (
	"testing"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/testnet"
)

func TestConnectedAndGone(t *testing.T) {
	for name, c := range map[string]struct {
		screen          string
		connected, gone bool
	}{
		"dialled":       {" ▸ sunny ○\n Connected #2 to 3dcd13aa", true, false},
		"was called":    {" ▸ sunny [R] ●\n Session #1 with sunny (relayed)", true, false},
		"nothing yet":   {" ▸ sunny ○\n Session #1 with sunny", false, false},
		"reconnecting":  {" ▸ sunny ○\n*** [Reconnecting...]", false, true},
		"waiting":       {" ▸ sunny ○\n*** [Waiting for sunny to be online]", false, true},
		"mark and loss": {" ▸ sunny ●\n*** [Reconnecting...]", false, true},
		"ended":         {" ▸ sunny ○\n*** [Peer disconnected]", false, true},
	} {
		if tnConnected(c.screen) != c.connected || tnPeerGone(c.screen) != c.gone {
			t.Errorf("%s: connected %v, gone %v", name, tnConnected(c.screen), tnPeerGone(c.screen))
		}
	}
	for _, mark := range []string{"[1 helper]", "[2 helpers]", "[helper]"} {
		if !tnRelayed("── sunny " + mark + "┤") {
			t.Errorf("the mark %s of a relayed chat is not read", mark)
		}
	}
	if tnRelayed("── sunny ┤") {
		t.Error("a chat without a mark is read as relayed")
	}
	r2 := tnClientAddr["r2"]
	if _, err := testnet.CounterScript("uat-relayout", "r1", "ip daddr ne "+r2+" "+testnet.RuleSYN,
		"ip daddr "+r2+" tcp dport ne 7855 "+testnet.RuleSYN); err != nil {
		t.Error(err)
	}
}
