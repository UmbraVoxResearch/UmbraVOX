// SPDX-License-Identifier: Apache-2.0

package pqratchet

import (
	"bytes"
	"encoding/json"
	"fmt"
	"math/rand/v2"
	"testing"
)

func mustRecorder(t *testing.T, name string) *recorder {
	t.Helper()
	r, err := newRecorder(name)
	if err != nil {
		t.Fatal(err)
	}
	return r
}

func checkAgreement(t *testing.T, r *recorder) {
	t.Helper()
	a, b := r.run.side[0].pq.derived, r.run.side[1].pq.derived
	for i := range min(len(a), len(b)) {
		if a[i].Epoch != uint32(i+1) || compareEpochs(a[i:i+1], b[i:i+1]) != nil {
			t.Fatalf("epoch %d differs", i+1)
		}
	}
}

func checkBounds(t *testing.T, r *recorder, last *[2]uint32) {
	t.Helper()
	for i, s := range r.run.side {
		l := s.pq
		if l.sendAt < last[i] {
			t.Fatal("epoch fell")
		}
		last[i] = l.sendAt
		if len(l.keys) > 3 || l.stateBytes() > 5000 {
			t.Fatalf("state: %d keys, %d bytes", len(l.keys), l.stateBytes())
		}
	}
}

func TestRandomInterleaving(t *testing.T) {
	for seed := range 40 {
		r := mustRecorder(t, fmt.Sprint("random", seed))
		rng := rand.New(rand.NewPCG(uint64(seed), 1))
		bias := 1 + rng.IntN(9)
		var last [2]uint32
		r.turn(0, 6)
		for range 1500 {
			randomStep(r, rng, bias)
			checkBounds(t, r, &last)
		}
		if r.err != nil {
			t.Fatal(r.err)
		}
		checkAgreement(t, r)
	}
}

func randomStep(r *recorder, rng *rand.Rand, bias int) {
	side := 0
	if rng.IntN(10) >= bias {
		side = 1
	}
	if rng.IntN(2) == 0 {
		r.send(side, rng.IntN(600))
		return
	}
	r.deliver(rng.IntN(2))
}

// Frames cross a switch: the responder sends ciphertext and its next key
// before it has seen epoch 1. The initiator then needs three epoch keys, and
// the responder's header epoch goes from 0 to 2.
func TestQuietPeerJumpsTwoEpochs(t *testing.T) {
	r := mustRecorder(t, "jump")
	quietPeer(r)
	if r.err != nil {
		t.Fatal(r.err)
	}
	if got := r.run.side[0].pq.floor; got != 2 {
		t.Fatal("peer epoch", got)
	}
}

type healing struct {
	made, encapsulated []int // step at which epoch i+1 used randomness
}

// note reads the draws of the last event; each side makes every second epoch.
func (h *healing) note(r *recorder, step int) {
	e := r.v.Events[len(r.v.Events)-1]
	for _, d := range e.Random {
		if d.Label == "mlkem-seed" {
			h.made = append(h.made, step)
		}
		if d.Label == "mlkem-m" {
			h.encapsulated = append(h.encapsulated, step)
		}
	}
}

// healed returns the first step after theft at which both sides have sent
// under an epoch made and encapsulated wholly after the theft.
func (h *healing) healed(theft int, sent [][2]uint32) (int, bool) {
	for i := range min(len(h.made), len(h.encapsulated)) {
		if h.made[i] <= theft || h.encapsulated[i] <= theft {
			continue
		}
		for step := theft + 1; step < len(sent); step++ {
			if min(sent[step][0], sent[step][1]) >= uint32(i+1) {
				return step, true
			}
		}
		return 0, false
	}
	return 0, false
}

// Alternating chat with immediate delivery; a step is one frame each way.
func TestHealingBound(t *testing.T) {
	r := mustRecorder(t, "heal")
	var h healing
	var sent [][2]uint32
	var header [2]uint32
	for step := range 200 {
		for side := range 2 {
			r.send(side, 4)
			h.note(r, step)
			header[side] = r.run.side[side].pq.sendAt
			r.drain(1 - side)
			h.note(r, step)
		}
		sent = append(sent, header)
	}
	if r.err != nil {
		t.Fatal(r.err)
	}
	worst := 0
	for theft := range 100 {
		step, ok := h.healed(theft, sent)
		if !ok {
			t.Fatal("never healed after step", theft)
		}
		worst = max(worst, step-theft)
	}
	t.Log("worst healing, frames in each direction:", worst)
	if worst > 34 {
		t.Fatal("healing bound exceeded")
	}
}

// refused sends one tampered frame at the given point of an exchange.
func refused(t *testing.T, warmup, from int, change func(field []byte)) {
	t.Helper()
	r := mustRecorder(t, "neg")
	for range warmup {
		r.turn(0, 4)
		r.turn(1, 4)
	}
	s := r.run.side[from]
	field, err := s.pq.next(s.r)
	if err != nil || r.err != nil {
		t.Fatal(err, r.err)
	}
	change(field)
	out, err := s.seal(field, []byte("x"))
	if err != nil {
		t.Fatal(err)
	}
	if _, err := r.run.side[1-from].Receive(out.Frame); err == nil {
		t.Fatal("tampered field accepted")
	}
}

func TestFieldRules(t *testing.T) {
	cases := map[string]func([]byte){
		"kind":  func(f []byte) { f[0] = kindCT },
		"epoch": func(f []byte) { f[4]++ },
		"index": func(f []byte) { f[5]++ },
		"spare": func(f []byte) { f[7] = 1 },
		"empty": func(f []byte) { clear(f) },
	}
	for name, change := range cases {
		t.Run(name, func(t *testing.T) { refused(t, 2, 0, change) })
	}
	t.Run("waiting side not empty", func(t *testing.T) {
		refused(t, 2, 1, func(f []byte) { f[0] = kindKey })
	})
	t.Run("empty after first ciphertext piece", func(t *testing.T) {
		refused(t, 10, 1, func(f []byte) { clear(f) })
	})
}

func TestCiphertextPaddingAndBadKey(t *testing.T) {
	l := newLane(true, make([]byte, keySize), make([]byte, keySize))
	in := make([]byte, pieces*pieceSize)
	in[len(in)-1] = 1
	if l.decapsulate(in) == nil {
		t.Fatal("rule 5: non-zero padding accepted")
	}
	bad := bytes.Repeat([]byte{0xff}, pieces*pieceSize)
	if l.encapsulate(bad, &seeded{seed: "bad"}) == nil {
		t.Fatal("rule 6: bad encapsulation key accepted")
	}
}

func TestEpochWindowAndLimit(t *testing.T) {
	l := newLane(true, make([]byte, keySize), make([]byte, keySize))
	if l.checkEpoch(1) == nil {
		t.Fatal("epoch not yet derived accepted")
	}
	l.keys[1], l.latest, l.floor = make([]byte, keySize), 1, 1
	if l.checkEpoch(0) == nil {
		t.Fatal("epoch fell and was accepted")
	}
	l.exchange = ^uint32(0) - 1
	if l.nextExchange(sendingKey) == nil {
		t.Fatal("rule 7: last epoch started")
	}
}

func TestEveryFlippedHeaderByteIsRefused(t *testing.T) {
	for i := range headerSize {
		r := mustRecorder(t, "flip")
		out, err := r.run.side[0].Send([]byte("x"))
		if err != nil {
			t.Fatal(err)
		}
		out.Frame[i] ^= 1
		if _, err := r.run.side[1].Receive(out.Frame); err == nil {
			t.Fatal("accepted with flipped header byte", i)
		}
	}
}

func TestFrameSizeFollowsTextClassOnly(t *testing.T) {
	want := map[int]int{0: 472, 220: 472, 221: 728, 476: 728, 477: 1240}
	r := mustRecorder(t, "size")
	for range 40 {
		for size, frame := range want {
			r.turn(0, size)
			e := r.v.Events[len(r.v.Events)-2]
			if len(e.Frame) != frame {
				t.Fatalf("text %d: frame %d, want %d", size, len(e.Frame), frame)
			}
			r.turn(1, 4)
		}
	}
	if r.err != nil {
		t.Fatal(r.err)
	}
}

func TestVectorsRoundTrip(t *testing.T) {
	f, err := Generate()
	if err != nil {
		t.Fatal(err)
	}
	b, err := json.Marshal(f)
	if err != nil {
		t.Fatal(err)
	}
	var back File
	if err := json.Unmarshal(b, &back); err != nil {
		t.Fatal(err)
	}
	if err := CheckFile(back); err != nil {
		t.Fatal(err)
	}
	back.Sessions[0].Events[0].Frame[50] ^= 1
	if CheckFile(back) == nil {
		t.Fatal("altered vector accepted")
	}
}
