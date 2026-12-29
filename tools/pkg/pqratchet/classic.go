// SPDX-License-Identifier: Apache-2.0

package pqratchet

import (
	"bytes"
	"crypto/ecdh"
	"errors"
)

// Rand supplies every random value. Labels: "x25519" (32 bytes),
// "mlkem-seed" (64 bytes, d||z), "mlkem-m" (32 bytes).
type Rand interface {
	Read(label string, n int) ([]byte, error)
}

// classic is the X25519 Double Ratchet of DoubleRatchet.hs on an ordered
// channel: no skipped keys; a gap is refused.
type classic struct {
	priv                *ecdh.PrivateKey
	peer                []byte
	root, send, recv    []byte
	sendN, recvN, prevN uint32
}

func dh(priv *ecdh.PrivateKey, peer []byte) ([]byte, error) {
	pub, err := ecdh.X25519().NewPublicKey(peer)
	if err != nil {
		return nil, err
	}
	return priv.ECDH(pub) // refuses the all-zero result
}

// newInitiator: first sending chain from rootDR (DoubleRatchet.hs,
// ratchetInitAlice). The secret is the initiator's first ratchet key.
func newInitiator(rootDR, secret, peerSPK []byte) (classic, error) {
	priv, err := ecdh.X25519().NewPrivateKey(secret)
	if err != nil {
		return classic{}, err
	}
	out, err := dh(priv, peerSPK)
	if err != nil {
		return classic{}, err
	}
	root, send, err := kdfRK(rootDR, out)
	return classic{priv: priv, peer: peerSPK, root: root, send: send}, err
}

// newResponder: ratchetInitBob. It cannot send before it has received.
func newResponder(rootDR, spkSecret []byte) (classic, error) {
	priv, err := ecdh.X25519().NewPrivateKey(spkSecret)
	return classic{priv: priv, root: rootDR}, err
}

type messageKey struct {
	mk, nonce []byte
}

func (c *classic) nextSend() (Header, messageKey, error) {
	if c.peer == nil {
		return Header{}, messageKey{}, errors.New("no sending chain yet")
	}
	nonce, err := makeNonce(c.send, c.sendN)
	if err != nil {
		return Header{}, messageKey{}, err
	}
	h := Header{DH: c.priv.PublicKey().Bytes(), PrevN: c.prevN, N: c.sendN}
	next, mk := kdfCK(c.send)
	c.send, c.sendN = next, c.sendN+1
	return h, messageKey{mk: mk, nonce: nonce}, nil
}

// step is the DH ratchet on a new peer key (DoubleRatchet.hs, dhRatchet).
func (c *classic) step(h Header, r Rand) error {
	if h.PrevN != c.recvN {
		return errors.New("previous chain not complete on an ordered channel")
	}
	out, err := dh(c.priv, h.DH)
	if err != nil {
		return err
	}
	root, recv, err := kdfRK(c.root, out)
	if err != nil {
		return err
	}
	c.peer, c.recv, c.recvN = h.DH, recv, 0
	c.prevN, c.sendN = c.sendN, 0
	return c.newSending(root, r)
}

func (c *classic) newSending(root []byte, r Rand) error {
	secret, err := r.Read("x25519", keySize)
	if err != nil {
		return err
	}
	if c.priv, err = ecdh.X25519().NewPrivateKey(secret); err != nil {
		return err
	}
	out, err := dh(c.priv, c.peer)
	if err != nil {
		return err
	}
	c.root, c.send, err = kdfRK(root, out)
	return err
}

// nextRecv advances c. Callers work on a copy and keep it only if the frame
// authenticates.
func (c *classic) nextRecv(h Header, r Rand) (messageKey, error) {
	if !bytes.Equal(h.DH, c.peer) {
		if err := c.step(h, r); err != nil {
			return messageKey{}, err
		}
	}
	if c.recv == nil || h.N != c.recvN {
		return messageKey{}, errors.New("message out of order or no receiving chain")
	}
	nonce, err := makeNonce(c.recv, c.recvN)
	if err != nil {
		return messageKey{}, err
	}
	next, mk := kdfCK(c.recv)
	c.recv, c.recvN = next, c.recvN+1
	return messageKey{mk: mk, nonce: nonce}, nil
}
