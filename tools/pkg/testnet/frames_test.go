// SPDX-License-Identifier: Apache-2.0

package testnet

import (
	"encoding/binary"
	"os/exec"
	"reflect"
	"strings"
	"testing"
)

func frame(n int) []byte {
	b := make([]byte, 4+n)
	binary.BigEndian.PutUint32(b, uint32(n))
	return b
}

// The handshake frame of each connection is dropped, a frame split over two
// segments is put together, a new SYN starts a new connection.
func TestRequests(t *testing.T) {
	data := append(append(frame(96), frame(200)...), frame(50)...)
	seg := func(seq uint32, b []byte) Packet {
		return Packet{Src: "a", Dst: "b", SrcPort: 5, DstPort: 7854, Seq: seq, Payload: b}
	}
	syn := func(seq uint32) Packet {
		return Packet{Src: "a", Dst: "b", SrcPort: 5, DstPort: 7854, Seq: seq, Syn: true}
	}
	p := []Packet{
		syn(9), seg(10, data[:110]), seg(120, data[110:]),
		syn(5000), seg(5001, append(frame(96), frame(77)...)), seg(5182, frame(300)[:20]),
		{Src: "b", Dst: "a", SrcPort: 7854, DstPort: 5, Payload: frame(999)},
	}
	got, err := Requests(p, 7854)
	if err != nil {
		t.Fatal(err)
	}
	want := []Request{{"a", "b", 200}, {"a", "b", 50}, {"a", "b", 77}}
	if !reflect.DeepEqual(got, want) {
		t.Fatalf("got %v, want %v", got, want)
	}
	if _, err := Requests([]Packet{seg(1, []byte{0xff, 0xff, 0xff, 0xff})}, 7854); err == nil {
		t.Fatal("an impossible length is accepted")
	}
}

func TestServerDiskScript(t *testing.T) {
	fp := strings.TrimSuffix(strings.Repeat("ab12:", 16), ":")
	ns, err := FingerprintNeedles("b1", fp)
	if err != nil || len(ns) != 4 {
		t.Fatalf("needles: %v %v", ns, err)
	}
	s, err := ServerDiskScript("tncontrol1", "/work/data/relay.key", "", []string{"10.77.2.10"}, ns)
	if err != nil {
		t.Fatal(err)
	}
	if out, err := exec.Command("bash", "-n", "-c", s).CombinedOutput(); err != nil {
		t.Fatalf("syntax: %v %s", err, out)
	}
	for _, want := range []string{`\xab\x12`, "exit $bad", "tn-journal.txt"} {
		if !strings.Contains(s, want) {
			t.Errorf("script lacks %q", want)
		}
	}
}

func TestServerDiskRefusals(t *testing.T) {
	if _, err := FingerprintNeedles("b1", "ab12"); err == nil {
		t.Error("a short fingerprint is accepted")
	}
	if _, err := ServerDiskScript("tncontrol1", "f", "x", nil, []Needle{{"q", "a'b;cdefg", false}}); err == nil {
		t.Error("a quote is accepted in a needle")
	}
}
