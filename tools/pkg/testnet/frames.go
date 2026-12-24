// SPDX-License-Identifier: Apache-2.0

package testnet

// The requests of a captured link's DHT connections, by size: the content is
// encrypted, the length of each frame is not (a 4-byte big-endian length,
// then the Noise ciphertext; src/UmbraVox/Network/DHT/Transport.hs).

import (
	"encoding/binary"
	"fmt"
)

// maxFrame bounds a frame's length; anything else means the stream was not
// split where its frames are.
const maxFrame = 1 << 16

// Request is one frame sent to the listening port after the handshake: the
// ciphertext's length, which is the message's length plus a constant.
type Request struct {
	Src, Dst string
	Size     int
}

// Requests returns the frames of every connection towards port, without
// each connection's first (the Noise handshake). A frame still incomplete at
// the end of the capture is left out.
func Requests(packets []Packet, port int) ([]Request, error) {
	var out []Request
	for _, flow := range connections(packets, port) {
		src, dst := flow[0].Src, flow[0].Dst
		sizes, err := frameSizes(stream(flow))
		if err != nil {
			return nil, fmt.Errorf("%s to %s: %w", src, dst, err)
		}
		for i, n := range sizes {
			if i > 0 {
				out = append(out, Request{src, dst, n})
			}
		}
	}
	return out, nil
}

// connections groups the data packets towards port by TCP connection; a SYN
// with a new sequence number starts another one on the same ports.
func connections(packets []Packet, port int) [][]Packet {
	var out [][]Packet
	open := map[string]int{}
	syn := map[string]uint32{}
	for _, p := range packets {
		if p.DstPort != port {
			continue
		}
		k := fmt.Sprintf("%s:%d>%s", p.Src, p.SrcPort, p.Dst)
		if p.Syn {
			if seq, seen := syn[k]; !seen || seq != p.Seq {
				delete(open, k)
				syn[k] = p.Seq
			}
			continue
		}
		if len(p.Payload) == 0 {
			continue
		}
		i, ok := open[k]
		if !ok {
			i = len(out)
			open[k] = i
			out = append(out, nil)
		}
		out[i] = append(out[i], p)
	}
	return out
}

func frameSizes(b []byte) ([]int, error) {
	var out []int
	for len(b) >= 4 {
		n := int(binary.BigEndian.Uint32(b))
		if n <= 0 || n >= maxFrame {
			return nil, fmt.Errorf("frame length %d", n)
		}
		if len(b)-4 < n {
			break
		}
		out = append(out, n)
		b = b[4+n:]
	}
	return out, nil
}
