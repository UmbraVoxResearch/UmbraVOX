(**
 * Spec.MessageFormat -- Specification of the fixed 1024-byte message block
 *
 * Describes UmbraVox.Protocol.MessageFormat (packBlock / unpackBlock).
 *
 * Block: [4-byte big-endian payload length][payload][PKCS#7 style padding]
 *
 * The payload is at most 1019 bytes, so at least one padding byte is always
 * present.  Every padding byte is the padding length modulo 256.
 *
 * That module is not on the live message path (only its tests import it).
 *)
module Spec.MessageFormat

#set-options "--z3rlimit 300 --fuel 4 --ifuel 2"

open FStar.Seq
open FStar.UInt8
open FStar.Mul

(** -------------------------------------------------------------------- **)
(** Constants                                                             **)
(** -------------------------------------------------------------------- **)

let block_size : nat = 1024

(** Length header: 4-byte big-endian uint32 *)
let header_size : nat = 4

(** Maximum payload: block_size - header_size - 1 *)
let max_payload : nat = 1019

(** -------------------------------------------------------------------- **)
(** Type aliases                                                         **)
(** -------------------------------------------------------------------- **)

(** A payload that fits in one block *)
type payload = s:seq UInt8.t{Seq.length s <= max_payload}

(** A 4-byte big-endian length header *)
type length_header = s:seq UInt8.t{Seq.length s = header_size}

(** -------------------------------------------------------------------- **)
(** Big-endian uint32 codec                                              **)
(** -------------------------------------------------------------------- **)

val encode_be32 : n:nat{n < 4294967296} -> Tot length_header
let encode_be32 n =
  let b0 = UInt8.uint_to_t (n / 16777216) in
  let b1 = UInt8.uint_to_t ((n / 65536) % 256) in
  let b2 = UInt8.uint_to_t ((n / 256) % 256) in
  let b3 = UInt8.uint_to_t (n % 256) in
  Seq.upd (Seq.upd (Seq.upd (Seq.create 4 b3) 0 b0) 1 b1) 2 b2

val decode_be32 : h:length_header -> Tot nat
let decode_be32 h =
  UInt8.v (Seq.index h 0) * 16777216 + UInt8.v (Seq.index h 1) * 65536 +
  UInt8.v (Seq.index h 2) * 256 + UInt8.v (Seq.index h 3)

(** Big-endian uint32 codec round-trip. *)
val be32_roundtrip : n:nat{n < 4294967296}
    -> Lemma (decode_be32 (encode_be32 n) = n)
let be32_roundtrip n = ()

(** -------------------------------------------------------------------- **)
(** Padding                                                              **)
(** -------------------------------------------------------------------- **)

(** Number of padding bytes. *)
val pad_len : payload_len:nat{payload_len <= max_payload} -> Tot (n:nat{n >= 1})
let pad_len payload_len = block_size - header_size - payload_len

(** The padding byte: the padding length modulo 256. *)
val pad_byte : payload_len:nat{payload_len <= max_payload} -> Tot UInt8.t
let pad_byte payload_len = UInt8.uint_to_t (pad_len payload_len % 256)

(** output = header || payload || padding *)
val pad : p:payload -> Tot (seq UInt8.t)
let pad p =
  let plen = Seq.length p in
  let padding = Seq.create (pad_len plen) (pad_byte plen) in
  Seq.append (encode_be32 plen) (Seq.append p padding)

(** Unpad a block, returning Some payload if it is well-formed. *)
val unpad : block:seq UInt8.t -> Tot (option (seq UInt8.t))
let unpad block =
  if Seq.length block <> block_size then None
  else
    let plen = decode_be32 (Seq.slice block 0 header_size) in
    if plen > max_payload then None
    else if Seq.eq (Seq.slice block (header_size + plen) block_size)
                   (Seq.create (pad_len plen) (pad_byte plen))
    then Some (Seq.slice block header_size (header_size + plen))
    else None

(** -------------------------------------------------------------------- **)
(** Key invariants                                                       **)
(** -------------------------------------------------------------------- **)

(** Padded output is always a multiple of block_size. *)
val pad_alignment : p:payload
    -> Lemma (Seq.length (pad p) % block_size = 0)
let pad_alignment p = ()

(** Padded output is at least block_size bytes. *)
val pad_minimum_size : p:payload
    -> Lemma (Seq.length (pad p) >= block_size)
let pad_minimum_size p = ()

(** Round-trip: unpad(pad(p)) == Some p for every payload that fits. *)
val pad_unpad_roundtrip : p:payload
    -> Lemma (unpad (pad p) == Some p)
let pad_unpad_roundtrip p =
  let plen = Seq.length p in
  let header = encode_be32 plen in
  let padding = Seq.create (pad_len plen) (pad_byte plen) in
  let block = pad p in
  Seq.lemma_eq_intro (Seq.slice block 0 header_size) header;
  be32_roundtrip plen;
  Seq.lemma_eq_intro (Seq.slice block (header_size + plen) block_size) padding;
  Seq.lemma_eq_intro (Seq.slice block header_size (header_size + plen)) p

(** -------------------------------------------------------------------- **)
(** Correspondence to Haskell implementation                             **)
(** -------------------------------------------------------------------- **)

(**
 * +---------------+--------------------------------------------+
 * | F* definition | Haskell (UmbraVox.Protocol.MessageFormat)  |
 * +---------------+--------------------------------------------+
 * | pad           | packBlock                                  |
 * | unpad         | unpackBlock                                |
 * | block_size    | blockSize                                  |
 * | header_size   | the literal 4                              |
 * | max_payload   | maxPayload                                 |
 * | encode_be32   | putWord32BE                                |
 * | decode_be32   | getWord32BE                                |
 * +---------------+--------------------------------------------+
 *)
