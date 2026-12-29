// SPDX-License-Identifier: Apache-2.0

package pqratchet

import "errors"

// Config is what the handshake hands to both sides.
type Config struct {
	SessionSecret, TranscriptHash Hex
	// InitiatorSecret is the initiator's first ratchet secret. In the
	// product it is the X25519 identity secret (Protocol/Handshake.hs:352-353).
	InitiatorSecret, PrekeySecret Hex
	InitiatorID, ResponderID      Hex
}

// Session is one side of a chat.
type Session struct {
	c    classic
	pq   *lane
	r    Rand
	id   []byte
	dead bool
}

// Sent is a frame with the values that led to it.
type Sent struct {
	Frame, Header, Field, MessageKey, Key, Nonce []byte
}

// Pair builds both sides.
func Pair(cfg Config, initiatorRand, responderRand Rand) (a, b *Session, err error) {
	if a, err = newSide(cfg, true, initiatorRand); err != nil {
		return nil, nil, err
	}
	b, err = newSide(cfg, false, responderRand)
	return a, b, err
}

func newSide(cfg Config, initiator bool, r Rand) (*Session, error) {
	rootDR, pr0, k0, err := handshakeSplit(cfg.SessionSecret, cfg.TranscriptHash)
	if err != nil {
		return nil, err
	}
	s := &Session{pq: newLane(initiator, pr0, k0), r: r, id: cfg.ResponderID}
	if !initiator {
		s.c, err = newResponder(rootDR, cfg.PrekeySecret)
		return s, err
	}
	s.id = cfg.InitiatorID
	spk, err := newResponder(nil, cfg.PrekeySecret)
	if err != nil {
		return nil, err
	}
	s.c, err = newInitiator(rootDR, cfg.InitiatorSecret, spk.priv.PublicKey().Bytes())
	return s, err
}

// CanSend is false for the responder until it has received a frame.
func (s *Session) CanSend() bool { return !s.dead && s.c.peer != nil }

// Send seals data with the next piece. Any failure ends the session.
func (s *Session) Send(data []byte) (Sent, error) {
	if !s.CanSend() {
		return Sent{}, errors.New("cannot send")
	}
	field, err := s.pq.next(s.r)
	if err != nil {
		s.dead = true
		return Sent{}, err
	}
	out, err := s.seal(field, data)
	s.dead = err != nil
	return out, err
}

// seal is separate so tests can send a wrong field.
func (s *Session) seal(field, data []byte) (Sent, error) {
	h, mk, err := s.c.nextSend()
	if err != nil {
		return Sent{}, err
	}
	h.Epoch = s.pq.sendAt
	s.pq.prune()
	key, err := combine(s.pq.keys[h.Epoch], mk.mk, h.Epoch)
	if err != nil {
		return Sent{}, err
	}
	aead, err := gcm(key)
	if err != nil {
		return Sent{}, err
	}
	aad := h.encode()
	frame := aead.Seal(h.encode(), mk.nonce, encodePayload(s.id, field, data), aad)
	return Sent{Frame: frame, Header: aad, Field: field, MessageKey: mk.mk, Key: key, Nonce: mk.nonce}, nil
}

// Receive opens a frame. Any refusal ends the session.
func (s *Session) Receive(frame []byte) (data []byte, err error) {
	if s.dead {
		return nil, errors.New("session ended")
	}
	data, err = s.receive(frame)
	s.dead = err != nil
	return data, err
}

func (s *Session) receive(frame []byte) ([]byte, error) {
	h, box, err := decodeFrame(frame)
	if err != nil {
		return nil, err
	}
	if err := s.pq.checkEpoch(h.Epoch); err != nil {
		return nil, err
	}
	plain, next, err := s.open(h, box)
	if err != nil {
		return nil, err
	}
	_, field, data, err := decodePayload(plain)
	if err != nil {
		return nil, err
	}
	s.c = next
	s.pq.noteEpoch(h.Epoch)
	if err := s.pq.accept(field, s.r); err != nil {
		return nil, err
	}
	s.pq.prune()
	return data, nil
}

// open decrypts with a copy of the classical state.
func (s *Session) open(h Header, box []byte) ([]byte, classic, error) {
	next := s.c
	mk, err := next.nextRecv(h, s.r)
	if err != nil {
		return nil, next, err
	}
	key, err := combine(s.pq.keys[h.Epoch], mk.mk, h.Epoch)
	if err != nil {
		return nil, next, err
	}
	aead, err := gcm(key)
	if err != nil {
		return nil, next, err
	}
	plain, err := aead.Open(nil, mk.nonce, box, h.encode())
	return plain, next, err
}
