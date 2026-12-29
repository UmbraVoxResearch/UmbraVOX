// SPDX-License-Identifier: Apache-2.0

package testnet

import (
	"encoding/binary"
	"strings"
	"testing"
)

func testFrame(seq uint32, payload string) []byte {
	f := make([]byte, etherHeader+40, etherHeader+40+len(payload))
	binary.BigEndian.PutUint16(f[12:], etherIPv4)
	ip := f[etherHeader:]
	ip[0], ip[9] = 0x45, protoTCP
	binary.BigEndian.PutUint16(ip[2:], uint16(40+len(payload)))
	copy(ip[12:], []byte{10, 0, 0, 1, 10, 0, 0, 2})
	binary.BigEndian.PutUint16(ip[20:], 5000)
	binary.BigEndian.PutUint16(ip[22:], 7855)
	binary.BigEndian.PutUint32(ip[24:], seq)
	ip[32] = 0x50
	return append(f, payload...)
}

func testPcap(frames ...[]byte) []byte {
	le := binary.LittleEndian
	out := make([]byte, pcapHeader)
	le.PutUint32(out, pcapMagic)
	le.PutUint32(out[20:], linkEthernet)
	for _, f := range frames {
		h := make([]byte, pcapRecord)
		le.PutUint32(h[8:], uint32(len(f)))
		le.PutUint32(h[12:], uint32(len(f)))
		out = append(append(out, h...), f...)
	}
	return out
}

// A string split across segments that arrive out of order, repeated and
// across the sequence number's wrap is found; an absent one is not.
func TestCaptureFindsSplitStrings(t *testing.T) {
	// The first segment holds 4 bytes and ends at sequence number 0.
	data := testPcap(testFrame(0, "cret wo"), testFrame(^uint32(0)-3, "a se"), testFrame(^uint32(0)-3, "a se"),
		testFrame(7, "rd"))
	p, err := ParseCapture(data)
	if err != nil || len(p) != 4 {
		t.Fatalf("%d packets, %v", len(p), err)
	}
	if !Holds(p, "a secret word") || Holds(p, "a secret sword") || Holds(p, "sese") {
		t.Errorf("streams %q", Streams(p))
	}
	if n := PayloadBytes(p, "10.0.0.1", "10.0.0.2", 7855); n != 17 {
		t.Errorf("payload %d", n)
	}
	if PayloadBytes(p, "10.0.0.2", "10.0.0.1", 7855) != 0 {
		t.Error("counted the wrong direction")
	}
}

func TestCaptureRefuses(t *testing.T) {
	if _, err := ParseCapture([]byte("not a capture, much too odd to be one")); err == nil {
		t.Error("a file that is no capture was read")
	}
	cut := testPcap(testFrame(0, "abcdef"))
	binary.LittleEndian.PutUint32(cut[pcapHeader+12:], 9999)
	if _, err := ParseCapture(cut); err == nil {
		t.Error("a cut frame was accepted")
	}
	whole := testPcap(testFrame(0, "abcdef"))
	if p, err := ParseCapture(whole[:len(whole)-1]); err != nil || len(p) != 0 {
		t.Errorf("a record being written: %d, %v", len(p), err)
	}
}

func TestCaptureArgsAndPaste(t *testing.T) {
	has := func(a []string) bool { return strings.Contains(strings.Join(a, " "), "filter-dump") }
	if has(ClientArgs(0, VMFiles{}, Resources{})) || !has(ClientArgs(0, VMFiles{Capture: "/x"}, Resources{})) {
		t.Error("the capture argument follows VMFiles.Capture")
	}
	if _, err := PlainSendScript("10.0.0.1", 1, "a b; reboot"); err == nil {
		t.Error("a probe that is no plain word was scripted")
	}
}

func TestOpenings(t *testing.T) {
	packets := []Packet{
		{Src: "a", Dst: "b", DstPort: 7, Syn: true},
		{Src: "a", Dst: "b", DstPort: 7, Syn: true},
		{Src: "a", Dst: "c", DstPort: 8, Syn: true, Ack: true},
		{Src: "a", Dst: "c", DstPort: 8, Ack: true},
		{Src: "b", Dst: "a", DstPort: 9, Syn: true},
	}
	got := Openings(packets, "a")
	if len(got) != 1 || got["b:7"] != 2 {
		t.Fatalf("openings %v", got)
	}
}
