// SPDX-License-Identifier: Apache-2.0

package testnet

import (
	"bytes"
	"encoding/binary"
	"os"
	"strings"
	"testing"
)

func udpFrame(mac byte, port uint16, payload []byte) []byte {
	f := make([]byte, etherHeader+28)
	copy(f[6:12], []byte{0x52, 0x54, 0, 0x77, 0x10, mac})
	binary.BigEndian.PutUint16(f[12:], etherIPv4)
	ip := f[etherHeader:]
	ip[0], ip[9] = 0x45, 17
	copy(ip[12:16], []byte{10, 77, 1, 10})
	binary.BigEndian.PutUint16(ip[22:], port)
	return append(f, payload...)
}

func TestMDNSFrom(t *testing.T) {
	var id [32]byte
	id[0] = 0xab
	msg := NearbyAnnouncement(id, 9999)
	packets := []Packet{
		{Frame: udpFrame(0, mdnsUDPPort, msg)}, {Frame: udpFrame(1, mdnsUDPPort, msg)},
		{Frame: udpFrame(0, 9, msg)}, {Frame: udpFrame(0, mdnsUDPPort, nil)},
	}
	got := MDNSFrom(packets, MAC(0, false))
	if len(got) != 2 || got[0].Src != "10.77.1.10" || !strings.HasPrefix(got[0].ID, "ab00") || got[1].ID != "" {
		t.Errorf("announcements %+v", got)
	}
	if n := SentBy(packets, MAC(0, false)); n != 3 {
		t.Errorf("sent %d", n)
	}
}

// The forged announcement is one the product's parser takes: the records and
// names it requires.
func TestNearbyAnnouncement(t *testing.T) {
	var id [32]byte
	msg := NearbyAnnouncement(id, 9999)
	if !bytes.Contains(msg, dnsName("_umbravox", "_tcp", "local")) || len(msg) > 1500 {
		t.Errorf("message %x", msg)
	}
	src, err := os.ReadFile("../../../src/UmbraVox/Network/MDNS.hs")
	if err != nil {
		t.Fatal(err)
	}
	for _, s := range []string{`header 0 0x8400 0 3 0 0`, `33 0x8001 120 srvRData`, `16 0x8001 120 txtRData`,
		`take 30 (toHex (BS.take 15 pubkey))`} {
		if !strings.Contains(string(src), s) {
			t.Errorf("MDNS.hs lacks %q", s)
		}
	}
	if PrintfBytes([]byte{0, 10, 255}) != `\x00\x0a\xff` {
		t.Error("PrintfBytes")
	}
}

func TestSecondLink(t *testing.T) {
	topo := Topology{
		LANs:    []LAN{{Name: "a", Index: 1}, {Name: "b", Index: 2}},
		Clients: []Client{{Name: "a1", LAN: "a", Host: 10, Second: "b"}},
	}
	script, err := NetworkScript(topo)
	if err != nil || !strings.Contains(script, "/run/tn/nic-a1-b") || !strings.Contains(script, MAC(128, true)) {
		t.Errorf("network script: %v", err)
	}
	if s := topo.pickNIC(topo.Clients[0]); !strings.Contains(s, MAC(128, false)) || !strings.Contains(s, `"$j" down`) {
		t.Errorf("client NICs: %s", s)
	}
	args := strings.Join(ClientArgs(0, VMFiles{LinkSock: "x", LinkSock2: "y", Capture: "c", Capture2: "d"},
		Resources{MemoryMB: 1, Cores: 1}), " ")
	for _, want := range []string{"netdev=l1,mac=" + MAC(128, false), "netdev=l0,file=c", "netdev=l1,file=d"} {
		if !strings.Contains(args, want) {
			t.Errorf("args lack %q", want)
		}
	}
}

func TestSecondLANValidated(t *testing.T) {
	topo := Topology{
		LANs:    []LAN{{Name: "a", Index: 1}},
		Clients: []Client{{Name: "a1", LAN: "a", Host: 10}},
	}
	for _, second := range []string{"a", "z"} {
		topo.Clients[0].Second = second
		if topo.Validate() == nil {
			t.Errorf("second LAN %q accepted", second)
		}
	}
}
