// SPDX-License-Identifier: Apache-2.0

package pqratchet

import (
	"bytes"
	"encoding/hex"
	"errors"
	"fmt"
)

// Hex is bytes written as hexadecimal in JSON.
type Hex []byte

// MarshalText implements encoding.TextMarshaler.
func (h Hex) MarshalText() ([]byte, error) { return []byte(hex.EncodeToString(h)), nil }

// UnmarshalText implements encoding.TextUnmarshaler.
func (h *Hex) UnmarshalText(t []byte) error {
	b, err := hex.DecodeString(string(t))
	*h = b
	return err
}

// Draw is one random value consumed during an event.
type Draw struct {
	Label string `json:"label"`
	Value Hex    `json:"value"`
}

// Event is a send or a receive. In a file made elsewhere only op, side, data,
// random and frame are required; the other values are compared if present.
type Event struct {
	Op         string         `json:"op"`   // "send" or "recv"
	Side       int            `json:"side"` // 0 initiator, 1 responder
	Data       Hex            `json:"data"`
	Random     []Draw         `json:"random,omitempty"`
	Frame      Hex            `json:"frame"`
	Header     Hex            `json:"header,omitempty"`
	Field      Hex            `json:"field,omitempty"`
	MessageKey Hex            `json:"messageKey,omitempty"`
	Key        Hex            `json:"frameKey,omitempty"`
	Nonce      Hex            `json:"nonce,omitempty"`
	Derived    []EpochSecrets `json:"derived,omitempty"`
}

// Vector is one session.
type Vector struct {
	Name   string  `json:"name"`
	Config Config  `json:"config"`
	Events []Event `json:"events"`
}

// File is the vector file.
type File struct {
	Version  int      `json:"version"`
	Sessions []Vector `json:"sessions"`
}

// replay hands out recorded draws, in order.
type replay struct{ draws []Draw }

func (p *replay) Read(label string, n int) ([]byte, error) {
	if len(p.draws) == 0 || p.draws[0].Label != label || len(p.draws[0].Value) != n {
		return nil, fmt.Errorf("no recorded %d-byte value %q", n, label)
	}
	v := p.draws[0].Value
	p.draws = p.draws[1:]
	return v, nil
}

type runner struct {
	side  [2]*Session
	rand  [2]*replay
	queue [2][]Hex // frames on the way to each side
}

// CheckFile replays every session and compares.
func CheckFile(f File) error {
	if f.Version != 1 || len(f.Sessions) == 0 {
		return errors.New("wrong version or no sessions")
	}
	for _, v := range f.Sessions {
		if err := checkVector(v); err != nil {
			return fmt.Errorf("session %q: %w", v.Name, err)
		}
	}
	return nil
}

func checkVector(v Vector) error {
	if len(v.Events) == 0 {
		return errors.New("no events")
	}
	run := &runner{rand: [2]*replay{{}, {}}}
	var err error
	run.side[0], run.side[1], err = Pair(v.Config, run.rand[0], run.rand[1])
	if err != nil {
		return err
	}
	for i, want := range v.Events {
		if err := run.check(want); err != nil {
			return fmt.Errorf("event %d: %w", i, err)
		}
	}
	return nil
}

func (run *runner) check(want Event) error {
	if want.Side < 0 || want.Side > 1 {
		return errors.New("bad side")
	}
	run.rand[want.Side].draws = want.Random
	got, err := run.apply(want)
	if err != nil {
		return err
	}
	if len(run.rand[want.Side].draws) != 0 {
		return errors.New("recorded random value not used")
	}
	return compare(want, got)
}

func (run *runner) apply(want Event) (Event, error) {
	s := run.side[want.Side]
	before := len(s.pq.derived)
	var got Event
	var err error
	switch want.Op {
	case "send":
		got, err = run.send(want.Side, want.Data)
	case "recv":
		got, err = run.recv(want.Side, want.Frame)
	default:
		err = errors.New("unknown op")
	}
	if err == nil && len(s.pq.derived) > before {
		got.Derived = s.pq.derived[before:]
	}
	return got, err
}

func (run *runner) send(side int, data []byte) (Event, error) {
	out, err := run.side[side].Send(data)
	if err != nil {
		return Event{}, err
	}
	run.queue[1-side] = append(run.queue[1-side], out.Frame)
	return Event{
		Op: "send", Side: side, Data: data, Frame: out.Frame, Header: out.Header,
		Field: out.Field, MessageKey: out.MessageKey, Key: out.Key, Nonce: out.Nonce,
	}, nil
}

// recv opens the frame of the file, which must be the oldest one on the way.
func (run *runner) recv(side int, frame []byte) (Event, error) {
	q := run.queue[side]
	if len(q) == 0 || !bytes.Equal(q[0], frame) {
		return Event{}, errors.New("received frame is not the next one sent")
	}
	run.queue[side] = q[1:]
	data, err := run.side[side].Receive(frame)
	return Event{Op: "recv", Side: side, Data: data, Frame: frame}, err
}

func compare(want, got Event) error {
	if !bytes.Equal(want.Data, got.Data) || !bytes.Equal(want.Frame, got.Frame) {
		return errors.New("data or frame differs")
	}
	optional := [][2]Hex{
		{want.Header, got.Header}, {want.Field, got.Field}, {want.Nonce, got.Nonce},
		{want.MessageKey, got.MessageKey}, {want.Key, got.Key},
	}
	for _, p := range optional {
		if len(p[0]) != 0 && !bytes.Equal(p[0], p[1]) {
			return errors.New("an intermediate value differs")
		}
	}
	return compareEpochs(want.Derived, got.Derived)
}

func compareEpochs(want, got []EpochSecrets) error {
	if len(want) == 0 {
		return nil
	}
	if len(want) != len(got) {
		return errors.New("number of derived epochs differs")
	}
	for i, w := range want {
		g := got[i]
		if w.Epoch != g.Epoch || !bytes.Equal(w.Root, g.Root) || !bytes.Equal(w.Key, g.Key) {
			return errors.New("epoch secrets differ")
		}
	}
	return nil
}
