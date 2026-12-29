// SPDX-License-Identifier: Apache-2.0

package pqratchet

import (
	"bytes"
	"crypto/mlkem"
	"crypto/mlkem/mlkemtest"
	"encoding/binary"
	"errors"
	"math"
)

// dkSize is the expanded decapsulation key of the other implementation.
const dkSize = 2400

type phase int

const (
	sendingKey  phase = iota // maker, sending ek pieces
	awaitingCT               // maker, collecting ct pieces
	awaitingKey              // answerer, collecting ek pieces
	sendingCT                // answerer, sending ct pieces
)

// EpochSecrets is what one side derived at the end of an epoch.
type EpochSecrets struct {
	Epoch uint32 `json:"epoch"`
	Root  Hex    `json:"root"`
	Key   Hex    `json:"key"`
}

// lane is the sparse ML-KEM exchange of one side.
type lane struct {
	exchange uint32 // epoch of the running exchange
	phase    phase
	count    int // pieces sent or received in this phase
	dk       *mlkem.DecapsulationKey768
	out      []byte // ek or ct being sent
	in       []byte // ek or ct being received
	root     []byte
	keys     map[uint32][]byte
	latest   uint32 // highest epoch derived
	sendAt   uint32 // epoch of our frames
	floor    uint32 // highest epoch seen from the peer
	derived  []EpochSecrets
}

func newLane(initiator bool, pr0, k0 []byte) *lane {
	l := &lane{exchange: 1, phase: awaitingKey, root: pr0, keys: map[uint32][]byte{0: k0}}
	if initiator {
		l.phase = sendingKey
	}
	return l
}

// checkEpoch is rules 3 and 4, before any decryption work. An epoch may rise
// by two between two frames of a quiet peer, so "by one" is not required.
func (l *lane) checkEpoch(e uint32) error {
	if e < l.floor || e > l.latest || l.keys[e] == nil {
		return errors.New("frame epoch outside the window")
	}
	return nil
}

// noteEpoch records an authenticated frame epoch; the answerer switches here.
func (l *lane) noteEpoch(e uint32) {
	l.floor = e
	l.sendAt = max(l.sendAt, e)
}

// prune erases the keys neither direction can use again (at most 3 remain).
func (l *lane) prune() {
	low := min(l.floor, l.sendAt)
	for e, k := range l.keys {
		if e < low {
			clear(k)
			delete(l.keys, e)
		}
	}
}

// startKey makes the key pair lazily, at the first piece.
func (l *lane) startKey(r Rand) error {
	seed, err := r.Read("mlkem-seed", mlkem.SeedSize)
	if err != nil {
		return err
	}
	if l.dk, err = mlkem.NewDecapsulationKey768(seed); err != nil {
		return err
	}
	l.out = l.dk.EncapsulationKey().Bytes()
	return nil
}

// next returns the field of the frame being sent and advances.
func (l *lane) next(r Rand) ([]byte, error) {
	if l.phase == awaitingCT || l.phase == awaitingKey {
		return encodeField(kindNone, 0, 0, nil), nil
	}
	kind := byte(kindCT)
	if l.phase == sendingKey {
		kind = kindKey
		if err := l.startKeyOnce(r); err != nil {
			return nil, err
		}
	}
	f := encodeField(kind, l.exchange, l.count, pieceOf(l.out, l.count))
	l.count++
	if l.count < pieces {
		return f, nil
	}
	return f, l.sentAll()
}

func (l *lane) startKeyOnce(r Rand) error {
	if l.count > 0 {
		return nil
	}
	return l.startKey(r)
}

func (l *lane) sentAll() error {
	l.count, l.out = 0, nil
	if l.phase == sendingKey {
		l.phase = awaitingCT
		return nil
	}
	return l.nextExchange(sendingKey)
}

func (l *lane) nextExchange(p phase) error {
	if l.exchange >= math.MaxUint32-1 {
		return errors.New("epoch limit: the session ends") // rule 7
	}
	l.exchange++
	l.phase, l.count = p, 0
	return nil
}

// expected says which kind the peer's next field must have (rules 1 and 2).
// In awaitingCT before the first piece an empty field is also legal, because
// the frame may have left before the peer had the whole key.
func (l *lane) expected(got byte) byte {
	switch {
	case l.phase == awaitingKey:
		return kindKey
	case l.phase == awaitingCT && (l.count > 0 || got != kindNone):
		return kindCT
	}
	return kindNone
}

func (l *lane) checkField(f []byte) error {
	kind := l.expected(f[0])
	if f[0] != kind {
		return errors.New("field kind not expected")
	}
	want := encodeField(kind, l.exchange, l.count, f[8:])
	if !bytes.Equal(f, want) {
		return errors.New("field epoch, index or spare bytes wrong")
	}
	return nil
}

// accept takes the field of an authenticated frame.
func (l *lane) accept(f []byte, r Rand) error {
	if err := l.checkField(f); err != nil {
		return err
	}
	if f[0] == kindNone {
		return nil
	}
	l.in = append(l.in, f[8:]...)
	l.count++
	if l.count < pieces {
		return nil
	}
	in := l.in
	l.in, l.count = nil, 0
	if f[0] == kindKey {
		return l.encapsulate(in, r)
	}
	return l.decapsulate(in)
}

func (l *lane) encapsulate(ek []byte, r Rand) error {
	key, err := mlkem.NewEncapsulationKey768(ek) // rule 6
	if err != nil {
		return err
	}
	m, err := r.Read("mlkem-m", keySize)
	if err != nil {
		return err
	}
	ss, ct, err := mlkemtest.Encapsulate768(key, m)
	if err != nil {
		return err
	}
	if err := l.derive(ss, ek, ct); err != nil {
		return err
	}
	l.out, l.phase = ct, sendingCT
	return nil
}

func (l *lane) decapsulate(in []byte) error {
	n := mlkem.CiphertextSize768
	if !bytes.Equal(in[n:], make([]byte, len(in)-n)) {
		return errors.New("ciphertext padding not zero") // rule 5
	}
	ct := in[:n]
	ek := l.dk.EncapsulationKey().Bytes()
	ss, err := l.dk.Decapsulate(ct)
	if err != nil {
		return err
	}
	l.dk = nil
	if err := l.derive(ss, ek, ct); err != nil {
		return err
	}
	l.sendAt = l.exchange // the maker switches at once
	return l.nextExchange(awaitingKey)
}

func (l *lane) derive(ss, ek, ct []byte) error {
	root, key, err := deriveEpoch(l.root, ss, l.exchange, ek, ct)
	if err != nil {
		return err
	}
	clear(ss)
	clear(l.root)
	l.root, l.latest, l.keys[l.exchange] = root, l.exchange, key
	l.derived = append(l.derived, EpochSecrets{
		Epoch: l.exchange,
		Root:  append(Hex(nil), root...),
		Key:   append(Hex(nil), key...),
	})
	return nil
}

// stateBytes is the size of the secrets and buffers held, for the bound test.
func (l *lane) stateBytes() int {
	n := len(l.root) + len(l.out) + len(l.in) + binary.Size(l.exchange)
	for _, k := range l.keys {
		n += len(k)
	}
	if l.dk != nil {
		n += dkSize
	}
	return n
}
