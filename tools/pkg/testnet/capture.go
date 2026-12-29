// SPDX-License-Identifier: Apache-2.0

package testnet

// Reading the pcap file of a link (VMFiles.Capture, QEMU filter-dump): a
// test-network instrument only.

import (
	"bytes"
	"encoding/binary"
	"fmt"
	"os"
	"sort"
)

const (
	pcapHeader   = 24
	pcapRecord   = 16
	pcapMagic    = 0xa1b2c3d4
	etherHeader  = 14
	etherIPv4    = 0x0800
	protoTCP     = 6
	linkEthernet = 1
)

// Packet is one captured frame; the TCP fields are set for IPv4/TCP only.
type Packet struct {
	Frame            []byte
	Src, Dst         string
	SrcPort, DstPort int
	Seq              uint32
	Syn, Ack         bool
	Payload          []byte
}

// ReadCapture parses the pcap file at path.
func ReadCapture(path string) ([]Packet, error) {
	data, err := os.ReadFile(path)
	if err != nil {
		return nil, err
	}
	return ParseCapture(data)
}

// ParseCapture parses an Ethernet pcap file. A record still being written
// at the end is left out; a frame the capture cut short is an error, since
// a search would miss what was cut.
func ParseCapture(data []byte) ([]Packet, error) {
	order, err := pcapOrder(data)
	if err != nil {
		return nil, err
	}
	var out []Packet
	for rest := data[pcapHeader:]; len(rest) >= pcapRecord; {
		n, orig := int(order.Uint32(rest[8:])), int(order.Uint32(rest[12:]))
		if n != orig {
			return nil, fmt.Errorf("capture: a frame of %d bytes was cut to %d", orig, n)
		}
		if len(rest)-pcapRecord < n {
			break
		}
		out = append(out, parseFrame(rest[pcapRecord:pcapRecord+n]))
		rest = rest[pcapRecord+n:]
	}
	return out, nil
}

func pcapOrder(data []byte) (binary.ByteOrder, error) {
	if len(data) < pcapHeader {
		return nil, fmt.Errorf("capture: no pcap header")
	}
	for _, o := range []binary.ByteOrder{binary.LittleEndian, binary.BigEndian} {
		if o.Uint32(data) == pcapMagic && o.Uint32(data[20:]) == linkEthernet {
			return o, nil
		}
	}
	return nil, fmt.Errorf("capture: not an Ethernet pcap file")
}

func parseFrame(f []byte) Packet {
	p := Packet{Frame: f}
	if len(f) < etherHeader+20 || binary.BigEndian.Uint16(f[12:]) != etherIPv4 {
		return p
	}
	ip := f[etherHeader:]
	tcp, ok := tcpSegment(ip)
	if !ok {
		return p
	}
	off := int(tcp[12]>>4) * 4
	if off < 20 || off > len(tcp) {
		return p
	}
	p.Src, p.Dst = ipText(ip[12:16]), ipText(ip[16:20])
	p.SrcPort, p.DstPort = int(binary.BigEndian.Uint16(tcp)), int(binary.BigEndian.Uint16(tcp[2:]))
	p.Seq, p.Payload = binary.BigEndian.Uint32(tcp[4:]), tcp[off:]
	p.Syn, p.Ack = tcp[13]&0x02 != 0, tcp[13]&0x10 != 0
	return p
}

// tcpSegment is the TCP part of an IPv4 packet, without the frame's padding.
func tcpSegment(ip []byte) ([]byte, bool) {
	ihl, total := int(ip[0]&15)*4, int(binary.BigEndian.Uint16(ip[2:]))
	if ip[9] != protoTCP || total > len(ip) || ihl < 20 || total < ihl+20 {
		return nil, false
	}
	return ip[ihl:total], true
}

func ipText(b []byte) string { return fmt.Sprintf("%d.%d.%d.%d", b[0], b[1], b[2], b[3]) }

// PayloadBytes counts the TCP payload sent from src to dst, where port is
// the port at either end.
func PayloadBytes(packets []Packet, src, dst string, port int) int {
	n := 0
	for _, p := range packets {
		if p.Src == src && p.Dst == dst && (p.SrcPort == port || p.DstPort == port) {
			n += len(p.Payload)
		}
	}
	return n
}

// Openings counts, per "address:port", the TCP connections src tried to
// open: its SYN packets without ACK.
func Openings(packets []Packet, src string) map[string]int {
	out := map[string]int{}
	for _, p := range packets {
		if p.Src == src && p.Syn && !p.Ack {
			out[fmt.Sprintf("%s:%d", p.Dst, p.DstPort)]++
		}
	}
	return out
}

// Streams puts the payload of each TCP direction together in sequence
// order, so that a string split across segments is found.
func Streams(packets []Packet) [][]byte {
	flows := map[string][]Packet{}
	for _, p := range packets {
		if len(p.Payload) > 0 {
			k := fmt.Sprintf("%s:%d>%s:%d", p.Src, p.SrcPort, p.Dst, p.DstPort)
			flows[k] = append(flows[k], p)
		}
	}
	out := make([][]byte, 0, len(flows))
	for _, f := range flows {
		out = append(out, stream(f))
	}
	return out
}

// stream orders one direction by sequence number (wrapping) and drops what
// a retransmission repeats. A gap (a segment not captured) is closed up.
func stream(f []Packet) []byte {
	first := f[0].Seq
	at := func(p Packet) int32 { return int32(p.Seq - first) }
	sort.SliceStable(f, func(i, j int) bool { return at(f[i]) < at(f[j]) })
	var b []byte
	end := at(f[0])
	for _, p := range f {
		skip := end - at(p)
		if skip < 0 {
			skip = 0
		}
		if int(skip) < len(p.Payload) {
			b = append(b, p.Payload[skip:]...)
			end = at(p) + int32(len(p.Payload))
		}
	}
	return b
}

// Holds reports whether needle is in any frame or TCP stream.
func Holds(packets []Packet, needle string) bool {
	n := []byte(needle)
	for _, p := range packets {
		if bytes.Contains(p.Frame, n) {
			return true
		}
	}
	for _, s := range Streams(packets) {
		if bytes.Contains(s, n) {
			return true
		}
	}
	return false
}
