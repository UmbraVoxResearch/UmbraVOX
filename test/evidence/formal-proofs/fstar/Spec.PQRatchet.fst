(**
 * Spec.PQRatchet -- what the continuous post-quantum renewal computes
 *
 * This module states what is computed.  It does not state, and nothing in it
 * shows, that the result is secure or that a session heals after its state
 * was stolen.  The lemmas are about lengths, byte layouts, distinct inputs
 * to HKDF and arithmetic on epoch numbers.
 *
 * Inputs that are not computed here: the ML-KEM-768 shared secret, the
 * encapsulation key and the ciphertext (Spec.MLKEM768 does not define the
 * ML-KEM layer), the session secret and transcript hash of the handshake,
 * and the message key of the Double Ratchet.
 *
 * The exchange itself (which side sends which piece, the receiver's rules,
 * the set of keys held, erasure) is not modelled.  There is no mechanical
 * link to the Haskell; Spec.PQRatchetKAT evaluates a few values of
 * test/vectors/pq-ratchet.json.
 *
 * Spec.HKDF is this project's statement of RFC 5869; the HKDF the program
 * runs is HACL*'s, tied to it by test vectors only.
 *
 * Mirrors src/UmbraVox/Crypto/Signal/PQRatchet.hs.  The header has two
 * encoders with the same bytes: src/UmbraVox/Chat/Wire.hs (the wire) and
 * src/UmbraVox/Crypto/Signal/DoubleRatchet.hs (the associated data).
 * Design: doc/recovery/PQ-RATCHET.md.
 *)
module Spec.PQRatchet

#set-options "--z3rlimit 100 --fuel 1 --ifuel 1"

open FStar.Seq
open FStar.Mul

module U8 = FStar.UInt8
module MF = Spec.MessageFormat
module HKDF = Spec.HKDF

type lbytes (n:nat) = s:seq U8.t{Seq.length s = n}

(** An epoch number or a chain counter: 32 bits on the wire. *)
type u32 = n:nat{n < 4294967296}

(** -------------------------------------------------------------------- **)
(** Sizes                                                                **)
(** -------------------------------------------------------------------- **)

let piece_size : nat = 148
let piece_count : nat = 8
let field_size : nat = 156
let ek_size : nat = 1184
let ct_size : nat = 1088
let header_size : nat = 44

val size_facts : unit
  -> Lemma (piece_count * piece_size = ek_size /\
            (piece_count - 1) * piece_size + 52 = ct_size /\
            1 + 4 + 1 + 2 + piece_size = field_size /\
            32 + 4 + 4 + 4 = header_size)
let size_facts () = ()

(** -------------------------------------------------------------------- **)
(** Labels and HKDF info strings                                         **)
(** -------------------------------------------------------------------- **)

(** "UmbraVox_TR_v1 init" *)
let init_label : lbytes 19 =
  let l : list U8.t = [
    0x55uy; 0x6duy; 0x62uy; 0x72uy; 0x61uy; 0x56uy; 0x6fuy; 0x78uy;
    0x5fuy; 0x54uy; 0x52uy; 0x5fuy; 0x76uy; 0x31uy; 0x20uy;
    0x69uy; 0x6euy; 0x69uy; 0x74uy ] in
  assert_norm (List.Tot.length l = 19);
  Seq.seq_of_list l

(** "UmbraVox_TR_v1 epoch" *)
let epoch_label : lbytes 20 =
  let l : list U8.t = [
    0x55uy; 0x6duy; 0x62uy; 0x72uy; 0x61uy; 0x56uy; 0x6fuy; 0x78uy;
    0x5fuy; 0x54uy; 0x52uy; 0x5fuy; 0x76uy; 0x31uy; 0x20uy;
    0x65uy; 0x70uy; 0x6fuy; 0x63uy; 0x68uy ] in
  assert_norm (List.Tot.length l = 20);
  Seq.seq_of_list l

(** "UmbraVox_TR_v1 msg" *)
let msg_label : lbytes 18 =
  let l : list U8.t = [
    0x55uy; 0x6duy; 0x62uy; 0x72uy; 0x61uy; 0x56uy; 0x6fuy; 0x78uy;
    0x5fuy; 0x54uy; 0x52uy; 0x5fuy; 0x76uy; 0x31uy; 0x20uy;
    0x6duy; 0x73uy; 0x67uy ] in
  assert_norm (List.Tot.length l = 18);
  Seq.seq_of_list l

(** The epoch as 8 big-endian bytes; the upper four are zero. *)
let be64_epoch (e:u32) : lbytes 8 =
  Seq.append (Seq.create 4 0uy) (MF.encode_be32 e)

let init_info (transcript:lbytes 32) : lbytes 51 =
  Seq.append init_label transcript

let epoch_info (e:u32) (hash_ek:lbytes 32) (hash_ct:lbytes 32) : lbytes 92 =
  Seq.append epoch_label (Seq.append (be64_epoch e) (Seq.append hash_ek hash_ct))

let msg_info (e:u32) : lbytes 22 =
  Seq.append msg_label (MF.encode_be32 e)

(** No info string of one use is one of another use: their lengths differ. *)
val info_uses_distinct : t:lbytes 32 -> e:u32 -> hek:lbytes 32 -> hct:lbytes 32 -> e':u32
  -> Lemma ((init_info t <: seq U8.t) =!= epoch_info e hek hct /\
            (init_info t <: seq U8.t) =!= msg_info e' /\
            (epoch_info e hek hct <: seq U8.t) =!= msg_info e')
let info_uses_distinct t e hek hct e' =
  assert (Seq.length (init_info t) = 51);
  assert (Seq.length (epoch_info e hek hct) = 92);
  assert (Seq.length (msg_info e') = 22)

val msg_info_injective : e1:u32 -> e2:u32
  -> Lemma (requires msg_info e1 == msg_info e2)
           (ensures e1 = e2)
let msg_info_injective e1 e2 =
  Seq.lemma_eq_intro (Seq.slice (msg_info e1) 18 22) (MF.encode_be32 e1);
  Seq.lemma_eq_intro (Seq.slice (msg_info e2) 18 22) (MF.encode_be32 e2);
  MF.be32_roundtrip e1;
  MF.be32_roundtrip e2

val epoch_info_injective :
  e1:u32 -> k1:lbytes 32 -> c1:lbytes 32 -> e2:u32 -> k2:lbytes 32 -> c2:lbytes 32
  -> Lemma (requires epoch_info e1 k1 c1 == epoch_info e2 k2 c2)
           (ensures e1 = e2 /\ k1 == k2 /\ c1 == c2)
let epoch_info_injective e1 k1 c1 e2 k2 c2 =
  let i1 = epoch_info e1 k1 c1 in
  let i2 = epoch_info e2 k2 c2 in
  Seq.lemma_eq_intro (Seq.slice i1 24 28) (MF.encode_be32 e1);
  Seq.lemma_eq_intro (Seq.slice i2 24 28) (MF.encode_be32 e2);
  Seq.lemma_eq_intro (Seq.slice i1 28 60) k1;
  Seq.lemma_eq_intro (Seq.slice i2 28 60) k2;
  Seq.lemma_eq_intro (Seq.slice i1 60 92) c1;
  Seq.lemma_eq_intro (Seq.slice i2 60 92) c2;
  MF.be32_roundtrip e1;
  MF.be32_roundtrip e2

(** -------------------------------------------------------------------- **)
(** Key schedule (PQ-RATCHET.md section 4), HKDF-SHA-256                 **)
(** -------------------------------------------------------------------- **)

(** (rootDR, PR0, K0) from the handshake. *)
let split_session (secret:lbytes 32) (transcript:lbytes 32)
  : (lbytes 32 & lbytes 32 & lbytes 32) =
  let okm = HKDF.hkdf_sha256 (Seq.create 32 0uy) secret (init_info transcript) 96 in
  let root_dr : lbytes 32 = Seq.slice okm 0 32 in
  let pr0 : lbytes 32 = Seq.slice okm 32 64 in
  let k0 : lbytes 32 = Seq.slice okm 64 96 in
  (root_dr, pr0, k0)

(** (PRe, Ke) from PR(e-1), the shared secret and the two hashes. *)
let derive_epoch_hashed
    (previous:lbytes 32) (ss:lbytes 32) (e:u32)
    (hash_ek:lbytes 32) (hash_ct:lbytes 32)
  : (lbytes 32 & lbytes 32) =
  let okm = HKDF.hkdf_sha256 previous ss (epoch_info e hash_ek hash_ct) 64 in
  let root : lbytes 32 = Seq.slice okm 0 32 in
  let key : lbytes 32 = Seq.slice okm 32 64 in
  (root, key)

let derive_epoch
    (previous:lbytes 32) (ss:lbytes 32) (e:u32)
    (ek:lbytes 1184) (ct:lbytes 1088)
  : (lbytes 32 & lbytes 32) =
  assert_norm (pow2 61 > 1184);
  derive_epoch_hashed previous ss e (Spec.SHA256.sha256 ek) (Spec.SHA256.sha256 ct)

(** The key of a frame: the epoch key as salt, the message key as input. *)
let message_key (epoch_key:lbytes 32) (e:u32) (mk:lbytes 32) : lbytes 32 =
  HKDF.hkdf_sha256 epoch_key mk (msg_info e) 32

(** -------------------------------------------------------------------- **)
(** The 156-byte field: kind(1) epoch(4) index(1) spare(2) piece(148)    **)
(** -------------------------------------------------------------------- **)

type field_kind =
  | KeyPiece
  | CiphertextPiece

let kind_byte (k:field_kind) : U8.t =
  match k with
  | KeyPiece -> 1uy
  | CiphertextPiece -> 2uy

(** A field without a piece is all zeros. *)
let empty_field : lbytes 156 = Seq.create 156 0uy

let encode_field (k:field_kind) (e:u32) (i:nat{i < 8}) (piece:lbytes 148) : lbytes 156 =
  Seq.append (Seq.create 1 (kind_byte k))
    (Seq.append (MF.encode_be32 e)
      (Seq.append (Seq.create 1 (U8.uint_to_t i))
        (Seq.append (Seq.create 2 0uy) piece)))

(** A decoder for the layout.  The program has none: it compares the whole
    field with the one it expects.  [None] for the empty field, an unknown
    kind, an index above 7 or non-zero spare bytes. *)
let decode_field (f:lbytes 156)
  : option (field_kind & u32 & (i:nat{i < 8}) & lbytes 148) =
  let b = Seq.index f 0 in
  let i = U8.v (Seq.index f 5) in
  if (b <> 1uy && b <> 2uy) || i >= 8 || Seq.index f 6 <> 0uy || Seq.index f 7 <> 0uy
  then None
  else
    let k = if b = 1uy then KeyPiece else CiphertextPiece in
    let e : u32 = MF.decode_be32 (Seq.slice f 1 5) in
    let piece : lbytes 148 = Seq.slice f 8 156 in
    Some (k, e, i, piece)

val field_roundtrip : k:field_kind -> e:u32 -> i:nat{i < 8} -> p:lbytes 148
  -> Lemma (match decode_field (encode_field k e i p) with
            | Some (k', e', i', p') -> k' == k /\ e' == e /\ i' == i /\ p' == p
            | None -> False)
let field_roundtrip k e i p =
  let f = encode_field k e i p in
  assert (Seq.index f 0 == kind_byte k);
  assert (Seq.index f 5 == U8.uint_to_t i);
  assert (Seq.index f 6 == 0uy);
  assert (Seq.index f 7 == 0uy);
  Seq.lemma_eq_intro (Seq.slice f 1 5) (MF.encode_be32 e);
  Seq.lemma_eq_intro (Seq.slice f 8 156) p;
  MF.be32_roundtrip e

val field_never_empty : k:field_kind -> e:u32 -> i:nat{i < 8} -> p:lbytes 148
  -> Lemma (encode_field k e i p =!= empty_field)
let field_never_empty k e i p =
  assert (Seq.index (encode_field k e i p) 0 == kind_byte k);
  assert (Seq.index empty_field 0 == 0uy)

(** -------------------------------------------------------------------- **)
(** Pieces                                                               **)
(** -------------------------------------------------------------------- **)

let piece_byte (whole:seq U8.t) (i:nat) (j:nat{j < 148}) : U8.t =
  if i * 148 + j < Seq.length whole then Seq.index whole (i * 148 + j) else 0uy

(** Piece [i] of a key or ciphertext, zero filled. *)
let piece_of (whole:seq U8.t) (i:nat{i < 8}) : lbytes 148 =
  Seq.init 148 (piece_byte whole i)

val piece_index : whole:seq U8.t -> i:nat{i < 8} -> j:nat{j < 148}
  -> Lemma (Seq.index (piece_of whole i) j == piece_byte whole i j)
let piece_index whole i j =
  Seq.init_index_ 148 (piece_byte whole i) j

(** Every byte of a key or ciphertext is in the piece and place expected. *)
val pieces_cover : whole:seq U8.t{Seq.length whole <= 1184} -> n:nat{n < Seq.length whole}
  -> Lemma (n / 148 < 8 /\
            Seq.index (piece_of whole (n / 148)) (n % 148) == Seq.index whole n)
let pieces_cover whole n =
  FStar.Math.Lemmas.euclidean_division_definition n 148;
  piece_index whole (n / 148) (n % 148)

(** Rule 5: the last ciphertext piece is zero from byte 52 on. *)
val ciphertext_padding_zero : ct:lbytes 1088 -> j:nat{52 <= j /\ j < 148}
  -> Lemma (Seq.index (piece_of ct 7) j == 0uy)
let ciphertext_padding_zero ct j =
  piece_index ct 7 j

(** -------------------------------------------------------------------- **)
(** The 44-byte header: DH key(32) previous(4) number(4) epoch(4)        **)
(** -------------------------------------------------------------------- **)

let encode_header (dh:lbytes 32) (prev_n:u32) (n:u32) (e:u32) : lbytes 44 =
  Seq.append dh
    (Seq.append (MF.encode_be32 prev_n)
      (Seq.append (MF.encode_be32 n) (MF.encode_be32 e)))

let decode_header (h:lbytes 44) : (lbytes 32 & u32 & u32 & u32) =
  let prev_n : u32 = MF.decode_be32 (Seq.slice h 32 36) in
  let n : u32 = MF.decode_be32 (Seq.slice h 36 40) in
  let e : u32 = MF.decode_be32 (Seq.slice h 40 44) in
  let dh : lbytes 32 = Seq.slice h 0 32 in
  (dh, prev_n, n, e)

val header_roundtrip : dh:lbytes 32 -> prev_n:u32 -> n:u32 -> e:u32
  -> Lemma (let (dh', prev_n', n', e') = decode_header (encode_header dh prev_n n e) in
            dh' == dh /\ prev_n' == prev_n /\ n' == n /\ e' == e)
let header_roundtrip dh prev_n n e =
  let h = encode_header dh prev_n n e in
  Seq.lemma_eq_intro (Seq.slice h 0 32) dh;
  Seq.lemma_eq_intro (Seq.slice h 32 36) (MF.encode_be32 prev_n);
  Seq.lemma_eq_intro (Seq.slice h 36 40) (MF.encode_be32 n);
  Seq.lemma_eq_intro (Seq.slice h 40 44) (MF.encode_be32 e);
  MF.be32_roundtrip prev_n;
  MF.be32_roundtrip n;
  MF.be32_roundtrip e

(** -------------------------------------------------------------------- **)
(** Epoch rules, as arithmetic                                           **)
(** -------------------------------------------------------------------- **)

(** The party that started the handshake makes the key in odd epochs. *)
let first_party_makes (e:nat) : bool = e % 2 = 1

val makers_alternate : e:nat
  -> Lemma (first_party_makes (e + 1) = not (first_party_makes e))
let makers_alternate e = ()

(** Rule 7: epoch 2^32 - 1 is never started. *)
let next_exchange (x:u32) : option u32 =
  if x >= 4294967294 then None else Some (x + 1)

val next_exchange_bounds : x:u32
  -> Lemma (match next_exchange x with
            | Some y -> y = x + 1 /\ y < 4294967295
            | None -> x >= 4294967294)
let next_exchange_bounds x = ()

(** The epoch numbers of one side: highest epoch authenticated from the
    peer, epoch of its own frames, highest epoch derived. *)
type epochs = {
  ep_floor  : nat;
  ep_send   : nat;
  ep_latest : nat;
}

let epochs_ordered (s:epochs) : bool =
  s.ep_floor <= s.ep_latest && s.ep_send <= s.ep_latest

(** Rules 3 and 4.  The program also requires the key to be held. *)
let in_window (s:epochs) (e:nat) : bool =
  s.ep_floor <= e && e <= s.ep_latest

(** An authenticated frame of an epoch in the window. *)
let note_epoch (s:epochs) (e:nat{in_window s e}) : epochs =
  { s with ep_floor = e; ep_send = (if s.ep_send >= e then s.ep_send else e) }

val note_epoch_monotone : s:epochs{epochs_ordered s} -> e:nat{in_window s e}
  -> Lemma (let s' = note_epoch s e in
            epochs_ordered s' /\ s'.ep_floor >= s.ep_floor /\ s'.ep_send >= s.ep_send /\
            s'.ep_latest = s.ep_latest)
let note_epoch_monotone s e = ()

(** Keys of epochs below both the floor and the own epoch are erased.  The
    program also refuses to hold more than three; not modelled. *)
let kept (s:epochs) (e:nat) : bool =
  e >= (if s.ep_floor <= s.ep_send then s.ep_floor else s.ep_send)

val kept_covers_use : s:epochs{epochs_ordered s} -> e:nat
  -> Lemma (requires in_window s e \/ e = s.ep_send)
           (ensures kept s e)
let kept_covers_use s e = ()
