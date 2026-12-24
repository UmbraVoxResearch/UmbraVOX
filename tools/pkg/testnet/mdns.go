// SPDX-License-Identifier: Apache-2.0

package testnet

// mDNS in a link's capture, and a forged Find Nearby announcement: test
// network instruments only.

import (
	"encoding/binary"
	"encoding/hex"
	"net"
	"regexp"
	"strings"
)

const mdnsUDPPort = 5353

// Announcement is one mDNS frame a client's NIC sent.
type Announcement struct {
	Src string // IPv4 source
	ID  string // the 64 hex characters of the TXT id, or empty
}

var nearbyID = regexp.MustCompile(`id=([0-9a-f]{64})`)

// SentBy counts the frames of the capture the NIC with that MAC sent.
func SentBy(packets []Packet, mac string) int {
	n := 0
	for _, p := range packets {
		if from(p, mac) {
			n++
		}
	}
	return n
}

func from(p Packet, mac string) bool {
	return len(p.Frame) >= etherHeader && net.HardwareAddr(p.Frame[6:12]).String() == mac
}

// MDNSFrom lists the IPv4 UDP frames to port 5353 that the NIC with that
// MAC sent, in capture order.
func MDNSFrom(packets []Packet, mac string) []Announcement {
	var out []Announcement
	for _, p := range packets {
		if a, ok := mdnsFrame(p); ok && from(p, mac) {
			out = append(out, a)
		}
	}
	return out
}

func mdnsFrame(p Packet) (Announcement, bool) {
	f := p.Frame
	if len(f) < etherHeader+28 || binary.BigEndian.Uint16(f[12:]) != etherIPv4 {
		return Announcement{}, false
	}
	ip := f[etherHeader:]
	ihl := int(ip[0]&15) * 4
	if ip[9] != 17 || ihl < 20 || len(ip) < ihl+8 || binary.BigEndian.Uint16(ip[ihl+2:]) != mdnsUDPPort {
		return Announcement{}, false
	}
	a := Announcement{Src: ipText(ip[12:16])}
	if m := nearbyID.FindSubmatch(ip[ihl+8:]); m != nil {
		a.ID = string(m[1])
	}
	return a, true
}

// NearbyAnnouncement is the DNS-SD announcement the client sends
// (Network/MDNS.hs buildAnnouncement) for a 32-byte ID and a port.
func NearbyAnnouncement(id [32]byte, port uint16) []byte {
	full := hex.EncodeToString(id[:])
	inst := full[:30]
	service := []string{"_umbravox", "_tcp", "local"}
	named := append([]string{inst}, service...)
	srv := binary.BigEndian.AppendUint16([]byte{0, 0, 0, 0}, port)
	srv = append(srv, dnsName(inst, "local")...)
	txt := "id=" + full
	msg := []byte{0, 0, 0x84, 0, 0, 0, 0, 3, 0, 0, 0, 0}
	msg = dnsRecord(msg, service, 12, 0x0001, dnsName(named...))
	msg = dnsRecord(msg, named, 33, 0x8001, srv)
	return dnsRecord(msg, named, 16, 0x8001, append([]byte{byte(len(txt))}, txt...))
}

func dnsName(labels ...string) []byte {
	var b []byte
	for _, l := range labels {
		b = append(append(b, byte(len(l))), l...)
	}
	return append(b, 0)
}

func dnsRecord(msg []byte, name []string, kind, class uint16, data []byte) []byte {
	msg = append(msg, dnsName(name...)...)
	msg = binary.BigEndian.AppendUint16(msg, kind)
	msg = binary.BigEndian.AppendUint16(msg, class)
	msg = binary.BigEndian.AppendUint32(msg, 120)
	msg = binary.BigEndian.AppendUint16(msg, uint16(len(data)))
	return append(msg, data...)
}

// PrintfBytes is b as the format of a shell printf.
func PrintfBytes(b []byte) string {
	var s strings.Builder
	for _, c := range b {
		s.WriteString(`\x` + hex.EncodeToString([]byte{c}))
	}
	return s.String()
}
