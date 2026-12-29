// SPDX-License-Identifier: Apache-2.0

// The text of Spec.PQRatchetKAT, made from test/vectors/pq-ratchet.json.
// The values compared with are recorded in that file.  Three inputs are not
// recorded there and are computed here: the SHA-256 of the key and of the
// ciphertext, and the ML-KEM shared secret, which by FIPS 203 Encaps is the
// first half of SHA3-512(m || SHA3-256(ek)) with the recorded m.
package main

import (
	"crypto/sha256"
	"crypto/sha3"
	"encoding/binary"
	"encoding/hex"
	"encoding/json"
	"fmt"
	"os"
	"path/filepath"
	"strings"
)

const pqKATName = "Spec.PQRatchetKAT.fst"

type pqDraw struct {
	Label string `json:"label"`
	Value string `json:"value"`
}

type pqEpoch struct {
	Epoch uint32 `json:"epoch"`
	Root  string `json:"root"`
	Key   string `json:"key"`
}

type pqEvent struct {
	Op         string    `json:"op"`
	Random     []pqDraw  `json:"random"`
	Header     string    `json:"header"`
	Field      string    `json:"field"`
	MessageKey string    `json:"messageKey"`
	FrameKey   string    `json:"frameKey"`
	Derived    []pqEpoch `json:"derived"`
}

type pqSession struct {
	Name   string            `json:"name"`
	Config map[string]string `json:"config"`
	Events []pqEvent         `json:"events"`
}

// pqData is what the module needs of the vector file.
type pqData struct {
	config map[string]string
	first  pqEvent // first send: epoch 0
	second pqEvent // first send under epoch 1
	epoch  pqEpoch // epoch 1

	m, ek, ct []byte

	keyEvent, ctEvent pqEvent // key piece 3, last ciphertext piece
	keyField, ctField []byte
	header            string // previous 3, number 2, epoch 1
}

func pqSessions(root string) (map[string]pqSession, error) {
	raw, err := os.ReadFile(filepath.Join(root, "test", "vectors", "pq-ratchet.json"))
	if err != nil {
		return nil, err
	}
	var file struct {
		Sessions []pqSession `json:"sessions"`
	}
	if err := json.Unmarshal(raw, &file); err != nil {
		return nil, err
	}
	byName := map[string]pqSession{}
	for _, s := range file.Sessions {
		byName[s.Name] = s
	}
	return byName, nil
}

func pqLoad(root string) (pqData, error) {
	sessions, err := pqSessions(root)
	if err != nil {
		return pqData{}, err
	}
	alternating, oneSided := sessions["alternating"], sessions["one-sided"]
	if len(alternating.Events) <= 58 || len(oneSided.Events) <= 84 {
		return pqData{}, fmt.Errorf("a session is missing or too short")
	}
	d := pqData{config: alternating.Config, keyEvent: alternating.Events[12],
		ctEvent: alternating.Events[58], header: oneSided.Events[84].Header}
	for _, e := range alternating.Events {
		if err := d.take(e); err != nil {
			return d, err
		}
	}
	err = d.check()
	return d, err
}

// check refuses a vector file that no longer holds what the module names.
func (d *pqData) check() error {
	d.keyField, _ = hex.DecodeString(d.keyEvent.Field)
	d.ctField, _ = hex.DecodeString(d.ctEvent.Field)
	header, _ := hex.DecodeString(d.header)
	sized := len(d.keyField) == 156 && len(d.ctField) == 156 && len(header) == 44
	if !d.complete() || !sized || !d.named(header) {
		return fmt.Errorf("the vector file lacks a value the module needs")
	}
	d.ct = d.ct[:1088]
	return nil
}

// complete says whether every event looked for was found.
func (d *pqData) complete() bool {
	return d.first.Op != "" && d.second.Op != "" && d.epoch.Epoch == 1 &&
		len(d.m) == 32 && len(d.ek) == 1184 && len(d.ct) >= 1088
}

// named says whether the three chosen frames are what their claims say.
func (d *pqData) named(header []byte) bool {
	return string(header[32:]) == "\x00\x00\x00\x03\x00\x00\x00\x02\x00\x00\x00\x01" &&
		string(d.keyField[:8]) == "\x01\x00\x00\x00\x01\x03\x00\x00" &&
		string(d.ctField[:8]) == "\x02\x00\x00\x00\x01\x07\x00\x00"
}

// take collects from one event.
func (d *pqData) take(e pqEvent) error {
	if err := d.takeEpoch(e); err != nil {
		return err
	}
	if e.Op != "send" {
		return nil
	}
	return d.takeSend(e)
}

// takeEpoch notes the first derivation of epoch 1 by the encapsulating side.
func (d *pqData) takeEpoch(e pqEvent) error {
	if len(e.Derived) == 0 || e.Derived[0].Epoch != 1 || d.epoch.Epoch != 0 {
		return nil
	}
	for _, r := range e.Random {
		if r.Label == "mlkem-m" {
			m, err := hex.DecodeString(r.Value)
			d.epoch, d.m = e.Derived[0], m
			return err
		}
	}
	return nil
}

func (d *pqData) takeSend(e pqEvent) error {
	header, err := hex.DecodeString(e.Header)
	if err != nil || len(header) != 44 {
		return fmt.Errorf("bad header")
	}
	if d.first.Op == "" {
		d.first = e
	}
	if d.second.Op == "" && binary.BigEndian.Uint32(header[40:]) == 1 {
		d.second = e
	}
	return d.takePiece(e.Field)
}

// takePiece collects the key and the ciphertext of epoch 1.
func (d *pqData) takePiece(h string) error {
	field, err := hex.DecodeString(h)
	if err != nil || len(field) != 156 {
		return fmt.Errorf("bad field")
	}
	if binary.BigEndian.Uint32(field[1:5]) != 1 {
		return nil
	}
	switch field[0] {
	case 1:
		d.ek = append(d.ek, field[8:]...)
	case 2:
		d.ct = append(d.ct, field[8:]...)
	}
	return nil
}

// pqValue is an F* definition of a byte sequence, eight bytes a line.
func pqValue(out *strings.Builder, name, h string) {
	var rows []string
	for i := 0; i < len(h); i += 16 {
		var row []string
		for j := i; j < min(i+16, len(h)); j += 2 {
			row = append(row, "0x"+h[j:j+2]+"uy")
		}
		rows = append(rows, "    "+strings.Join(row, "; "))
	}
	fmt.Fprintf(out, "let %[1]s : lbytes %[2]d =\n  let l : list FStar.UInt8.t = [\n%[3]s\n  ] in\n"+
		"  assert_norm (List.Tot.length l = %[2]d);\n  Seq.seq_of_list l\n\n",
		name, len(h)/2, strings.Join(rows, ";\n"))
}

func (d pqData) values() [][2]string {
	hek, hct := sha256.Sum256(d.ek), sha256.Sum256(d.ct)
	hashed := sha3.Sum256(d.ek)
	g := sha3.Sum512(append(append([]byte(nil), d.m...), hashed[:]...))
	return [][2]string{
		{"secret", d.config["SessionSecret"]}, {"transcript", d.config["TranscriptHash"]},
		{"mk0", d.first.MessageKey}, {"frame0", d.first.FrameKey},
		{"ss", hex.EncodeToString(g[:32])},
		{"hash_ek", hex.EncodeToString(hek[:])}, {"hash_ct", hex.EncodeToString(hct[:])},
		{"root1", d.epoch.Root}, {"key1", d.epoch.Key},
		{"mk1", d.second.MessageKey}, {"frame1", d.second.FrameKey},
		{"key_piece", hex.EncodeToString(d.keyField[8:])}, {"key_field", d.keyEvent.Field},
		{"ct_tail", hex.EncodeToString(d.ctField[8:60])}, {"ct_field", d.ctEvent.Field},
		{"dh", d.header[:64]}, {"header", d.header},
	}
}

// pqClaims are the checks: what each compares, and the F* proposition.
var pqClaims = [][2]string{
	{"Frame key of epoch 0 (split of the session secret): alternating, first send.",
		"(let (_, _, k0) = split_session secret transcript in message_key k0 0 mk0) == frame0"},
	{"Root and key of epoch 1: alternating, first derivation of epoch 1.",
		"(let (_, pr0, _) = split_session secret transcript in\n   derive_epoch_hashed pr0 ss 1 hash_ek hash_ct) == (root1, key1)"},
	{"Frame key of epoch 1: alternating, first send under epoch 1.", "message_key key1 1 mk1 == frame1"},
	{"Field with key piece 3: alternating, event 12.",
		"encode_field KeyPiece 1 3 (piece_of (Seq.append (Seq.create 444 0uy) key_piece) 3) == key_field"},
	{"Field with the last ciphertext piece: alternating, event 58.",
		"encode_field CiphertextPiece 1 7 (piece_of (Seq.append (Seq.create 1036 0uy) ct_tail) 7) == ct_field"},
	{"Header with previous 3, number 2, epoch 1: one-sided, event 84 (layout only).",
		"encode_header dh 3 2 1 == header"},
}

const pqKATHead = `(**
 * Spec.PQRatchetKAT -- Spec.PQRatchet on values of test/vectors/pq-ratchet.json
 *
 * Written by "fstar-eval --write-pq-kat" (tools/cmd/fstar-eval); do not edit.
 * A Go test there fails when this file differs from what the vector file
 * gives.
 *
 * The keys, roots, fields and header compared with are recorded in the vector
 * file.  Computed by the tool, not recorded there: ss (FIPS 203 Encaps, the
 * first half of SHA3-512(m || SHA3-256(ek))), hash_ek and hash_ct (SHA-256);
 * a wrong one fails the epoch check.
 *
 * Not covered: derive_epoch itself (F* would compute SHA-256 of the key and
 * the ciphertext), rootDR, the other pieces, the decoders.  The two field checks
 * take their piece bytes from the recorded field, put at their offset behind
 * zeros: they check the layout, the offset and the zero fill, not the bytes.
 * The header's inputs are read from the header: layout only.
 *
 * The gate runs this module with the implementation of FStar.Seq exposed
 * (UmbraVox.Tools.FStarVerify, seqExposingModules).
 *)
module Spec.PQRatchetKAT

#set-options "--z3rlimit 300 --fuel 4 --ifuel 2"

open FStar.Seq
open Spec.PQRatchet

`

// pqKAT is the whole module.
func pqKAT(root string) (string, error) {
	d, err := pqLoad(root)
	if err != nil {
		return "", fmt.Errorf("pq-ratchet vectors: %w", err)
	}
	var out strings.Builder
	out.WriteString(pqKATHead)
	for _, v := range d.values() {
		pqValue(&out, v[0], v[1])
	}
	for _, c := range pqClaims {
		fmt.Fprintf(&out, "(** %s *)\n#push-options \"--fuel 100 --ifuel 100 --z3rlimit 900000\"\n"+
			"let _ = assert_norm (%s)\n#pop-options\n\n", c[0], c[1])
	}
	return strings.TrimRight(out.String(), "\n") + "\n", nil
}

func pqKATPath(root string) string {
	return filepath.Join(root, "test", "evidence", "formal-proofs", "fstar", pqKATName)
}

func writePQKAT() int {
	if err := writeKATFile(); err != nil {
		fmt.Fprintf(os.Stderr, "ERROR: %v\n", err)
		return 1
	}
	return 0
}

func writeKATFile() error {
	root, err := repoRoot()
	if err != nil {
		return err
	}
	text, err := pqKAT(root)
	if err != nil {
		return err
	}
	return os.WriteFile(pqKATPath(root), []byte(text), 0o644)
}
