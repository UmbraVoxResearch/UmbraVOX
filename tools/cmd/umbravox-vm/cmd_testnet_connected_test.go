// SPDX-License-Identifier: Apache-2.0
package main

import "testing"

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
	if !tnRelayed("── sunny [1 helper]┤") || tnRelayed("── sunny ┤") {
		t.Error("the mark of a relayed chat is not read")
	}
}
