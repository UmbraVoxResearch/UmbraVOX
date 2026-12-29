// SPDX-License-Identifier: Apache-2.0

package pqratchet

import (
	"bytes"
	"crypto/sha256"
	"encoding/binary"
	"errors"
	"fmt"
)

// seeded is a fixed, repeatable source (not for real keys). It records draws.
type seeded struct {
	seed  string
	count uint32
	log   []Draw
}

func (s *seeded) Read(label string, n int) ([]byte, error) {
	var out []byte
	for len(out) < n {
		s.count++
		in := binary.BigEndian.AppendUint32([]byte(s.seed+"|"+label+"|"), s.count)
		sum := sha256.Sum256(in)
		out = append(out, sum[:]...)
	}
	s.log = append(s.log, Draw{Label: label, Value: out[:n]})
	return out[:n], nil
}

func (s *seeded) take() []Draw {
	d := s.log
	s.log = nil
	return d
}

func seededConfig(name string) (Config, error) {
	s := &seeded{seed: "config|" + name}
	var v [6]Hex
	for i := range v {
		b, err := s.Read(fmt.Sprint(i), keySize)
		if err != nil {
			return Config{}, err
		}
		v[i] = b
	}
	return Config{
		SessionSecret: v[0], TranscriptHash: v[1], InitiatorSecret: v[2],
		PrekeySecret: v[3], InitiatorID: v[4], ResponderID: v[5],
	}, nil
}

type recorder struct {
	run  runner
	rand [2]*seeded
	v    Vector
	err  error
}

func newRecorder(name string) (*recorder, error) {
	cfg, err := seededConfig(name)
	if err != nil {
		return nil, err
	}
	r := &recorder{v: Vector{Name: name, Config: cfg}}
	r.rand = [2]*seeded{{seed: name + "|0"}, {seed: name + "|1"}}
	r.run.side[0], r.run.side[1], err = Pair(cfg, r.rand[0], r.rand[1])
	return r, err
}

func (r *recorder) do(want Event) {
	if r.err != nil {
		return
	}
	got, err := r.run.apply(want)
	if err != nil {
		r.err = fmt.Errorf("%s: event %d: %w", r.v.Name, len(r.v.Events), err)
		return
	}
	got.Random = r.rand[want.Side].take()
	r.v.Events = append(r.v.Events, got)
}

// send skips a side that may not send yet.
func (r *recorder) send(side, size int) {
	if r.err == nil && r.run.side[side].CanSend() {
		data := bytes.Repeat([]byte{byte('a' + side)}, size)
		r.do(Event{Op: "send", Side: side, Data: data})
	}
}

func (r *recorder) deliver(side int) {
	if r.err == nil && len(r.run.queue[side]) > 0 {
		r.do(Event{Op: "recv", Side: side, Frame: r.run.queue[side][0]})
	}
}

func (r *recorder) drain(side int) {
	for r.err == nil && len(r.run.queue[side]) > 0 {
		r.deliver(side)
	}
}

// turn is one frame from a side, delivered at once.
func (r *recorder) turn(side, size int) {
	r.send(side, size)
	r.drain(1 - side)
}

func alternating(r *recorder) {
	for i := range 80 {
		r.turn(0, []int{5, 220, 221, 1500}[i%4])
		r.turn(1, 12)
	}
}

// oneSided: a burst of texts, one acknowledgement per three.
func oneSided(r *recorder) {
	for range 40 {
		r.turn(0, 40)
		r.turn(0, 40)
		r.turn(0, 40)
		r.turn(1, 23)
	}
}

// silent: a session start, then keepalive and answer only.
func silent(r *recorder) {
	for range 48 {
		r.turn(0, 6)
		r.turn(1, 6)
	}
}

// inFlight: both send before either receives, so switches cross.
func inFlight(r *recorder) {
	r.turn(0, 6)
	for i := range 60 {
		for range 1 + i%5 {
			r.send(0, 8)
		}
		for range 1 + i%3 {
			r.send(1, 8)
		}
		r.drain(1)
		r.drain(0)
	}
}

func burst(r *recorder, side, n int) {
	for range n {
		r.send(side, 4)
	}
}

// quietPeer: see TestQuietPeerJumpsTwoEpochs.
func quietPeer(r *recorder) {
	burst(r, 0, pieces)
	r.drain(1)
	burst(r, 1, 2*pieces)
	r.drain(0)
	if r.err == nil && len(r.run.side[0].pq.keys) != 3 {
		r.err = errors.New("expected three epoch keys")
	}
	burst(r, 0, pieces)
	r.drain(1)
	burst(r, 1, 1)
	r.drain(0)
}

// Generate makes the fixed vector file.
func Generate() (File, error) {
	f := File{Version: 1}
	scripts := []struct {
		name string
		play func(*recorder)
	}{{"alternating", alternating}, {"one-sided", oneSided}, {"silent", silent},
		{"in-flight", inFlight}, {"quiet-peer", quietPeer}}
	for _, s := range scripts {
		r, err := newRecorder(s.name)
		if err != nil {
			return File{}, err
		}
		s.play(r)
		if r.err != nil {
			return File{}, r.err
		}
		f.Sessions = append(f.Sessions, r.v)
	}
	return f, nil
}
