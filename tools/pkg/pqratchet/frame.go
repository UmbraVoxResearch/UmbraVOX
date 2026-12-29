// SPDX-License-Identifier: Apache-2.0

package pqratchet

import (
	"bytes"
	"crypto/aes"
	"crypto/cipher"
	"encoding/binary"
	"errors"
)

const (
	headerSize = 44 // DH key 32, previous chain length 4, number 4, epoch 4
	tagSize    = 16
	idSize     = 32 // src/UmbraVox/Chat/Wire.hs, senderIdSize
	innerHead  = idSize + 4
	pieceSize  = 148
	pieces     = 8
	fieldSize  = 1 + 4 + 1 + 2 + pieceSize // 156

	kindNone = 0
	kindKey  = 1
	kindCT   = 2
)

// Header is the clear header, which is also the AES-GCM associated data.
type Header struct {
	DH       []byte
	PrevN, N uint32
	Epoch    uint32
}

func (h Header) encode() []byte {
	b := append([]byte(nil), h.DH...)
	b = binary.BigEndian.AppendUint32(b, h.PrevN)
	b = binary.BigEndian.AppendUint32(b, h.N)
	return binary.BigEndian.AppendUint32(b, h.Epoch)
}

// decodeFrame splits header || ciphertext || tag.
func decodeFrame(f []byte) (Header, []byte, error) {
	if len(f) <= headerSize+tagSize {
		return Header{}, nil, errors.New("frame too short")
	}
	return Header{
		DH:    append([]byte(nil), f[:32]...),
		PrevN: binary.BigEndian.Uint32(f[32:]),
		N:     binary.BigEndian.Uint32(f[36:]),
		Epoch: binary.BigEndian.Uint32(f[40:]),
	}, f[headerSize:], nil
}

// encodeField lays out the 156 bytes. An empty field is all zeros.
func encodeField(kind byte, epoch uint32, index int, piece []byte) []byte {
	f := make([]byte, fieldSize)
	if kind == kindNone {
		return f
	}
	f[0] = kind
	binary.BigEndian.PutUint32(f[1:], epoch)
	f[5] = byte(index)
	copy(f[8:], piece)
	return f
}

// pieceOf returns piece i of data, zero filled.
func pieceOf(data []byte, i int) []byte {
	p := make([]byte, pieceSize)
	copy(p, data[min(i*pieceSize, len(data)):])
	return p
}

// paddedSize is Chat/Wire.hs paddedSize (the size classes of today).
func paddedSize(n int) int {
	switch {
	case n <= 256:
		return 256
	case n <= 512:
		return 512
	}
	return (n + 1023) / 1024 * 1024
}

// encodePayload: id || len(4) || field(156) || data || zeros.
func encodePayload(id, field, data []byte) []byte {
	out := make([]byte, fieldSize+paddedSize(innerHead+len(data)))
	n := copy(out, id)
	binary.BigEndian.PutUint32(out[n:], uint32(len(data)))
	n += 4
	n += copy(out[n:], field)
	copy(out[n:], data)
	return out
}

func decodePayload(p []byte) (id, field, data []byte, err error) {
	bad := errors.New("bad inner payload")
	if len(p) < innerHead+fieldSize {
		return nil, nil, nil, bad
	}
	n := int(binary.BigEndian.Uint32(p[idSize:]))
	rest := p[innerHead+fieldSize:]
	if n < 0 || n > len(rest) || len(p) != fieldSize+paddedSize(innerHead+n) {
		return nil, nil, nil, bad
	}
	if !bytes.Equal(rest[n:], make([]byte, len(rest)-n)) {
		return nil, nil, nil, bad
	}
	return p[:idSize], p[innerHead : innerHead+fieldSize], rest[:n], nil
}

func gcm(key []byte) (cipher.AEAD, error) {
	block, err := aes.NewCipher(key)
	if err != nil {
		return nil, err
	}
	return cipher.NewGCM(block)
}
