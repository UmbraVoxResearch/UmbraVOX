// SPDX-License-Identifier: Apache-2.0

// Package pqratchet is an independent implementation of the combined message
// key schedule of doc/recovery/PQ-RATCHET.md, used to make and check vectors.
// It is a test oracle: it assumes an ordered, lossless channel and does not
// try to erase secrets reliably.
package pqratchet

import (
	"crypto/hkdf"
	"crypto/hmac"
	"crypto/sha256"
	"crypto/sha512"
	"encoding/binary"
)

const (
	keySize = 32

	// PQ-RATCHET.md section 4.
	infoInit  = "UmbraVox_TR_v1 init"
	infoEpoch = "UmbraVox_TR_v1 epoch"
	infoMsg   = "UmbraVox_TR_v1 msg"

	// src/UmbraVox/Crypto/Signal/DoubleRatchet.hs:200-205.
	infoRatchet = "UmbraVox_Ratchet_v1"
	infoNonce   = "UmbraVox_Nonce_v1"
)

// split cuts b into consecutive 32-byte keys (copies).
func split(b []byte) [][]byte {
	var out [][]byte
	for i := 0; i+keySize <= len(b); i += keySize {
		out = append(out, append([]byte(nil), b[i:i+keySize]...))
	}
	return out
}

// handshakeSplit yields rootDR, PR0, K0 (PQ-RATCHET.md section 4).
func handshakeSplit(secret, transcript []byte) (rootDR, pr0, k0 []byte, err error) {
	okm, err := hkdf.Key(sha256.New, secret, make([]byte, keySize), infoInit+string(transcript), 3*keySize)
	if err != nil {
		return nil, nil, nil, err
	}
	k := split(okm)
	return k[0], k[1], k[2], nil
}

// deriveEpoch yields (PRe, Ke) from PR(e-1) and the ML-KEM shared secret.
func deriveEpoch(prev, ss []byte, e uint32, ek, ct []byte) (pr, key []byte, err error) {
	hek, hct := sha256.Sum256(ek), sha256.Sum256(ct)
	info := binary.BigEndian.AppendUint64([]byte(infoEpoch), uint64(e))
	info = append(append(info, hek[:]...), hct[:]...)
	okm, err := hkdf.Key(sha256.New, ss, prev, string(info), 2*keySize)
	if err != nil {
		return nil, nil, err
	}
	k := split(okm)
	return k[0], k[1], nil
}

// combine is KDF_HYBRID: epoch key as salt, classical message key as input.
func combine(epochKey, mk []byte, e uint32) ([]byte, error) {
	info := binary.BigEndian.AppendUint32([]byte(infoMsg), e)
	return hkdf.Key(sha256.New, mk, epochKey, string(info), keySize)
}

// kdfRK: HKDF-SHA-512 (DoubleRatchet.hs:288-296).
func kdfRK(root, dh []byte) (newRoot, chain []byte, err error) {
	okm, err := hkdf.Key(sha512.New, dh, root, infoRatchet, 2*keySize)
	if err != nil {
		return nil, nil, err
	}
	k := split(okm)
	return k[0], k[1], nil
}

func hmacByte(key []byte, b byte) []byte {
	m := hmac.New(sha256.New, key)
	m.Write([]byte{b})
	return m.Sum(nil)
}

// kdfCK: HMAC-SHA-256 with 0x01 and 0x02 (DoubleRatchet.hs:304-310).
func kdfCK(chain []byte) (next, mk []byte) {
	return hmacByte(chain, 0x02), hmacByte(chain, 0x01)
}

// makeNonce: from the chain key before its step, HKDF-SHA-512 with a zero
// salt, XOR the little-endian counter, four zero bytes in front
// (DoubleRatchet.hs, makeNonce, at the end of the module).
func makeNonce(chain []byte, n uint32) ([]byte, error) {
	base, err := hkdf.Key(sha512.New, chain, make([]byte, keySize), infoNonce, 8)
	if err != nil {
		return nil, err
	}
	var ctr [8]byte
	binary.LittleEndian.PutUint64(ctr[:], uint64(n))
	nonce := make([]byte, 12)
	for i := range ctr {
		nonce[4+i] = base[i] ^ ctr[i]
	}
	return nonce, nil
}
