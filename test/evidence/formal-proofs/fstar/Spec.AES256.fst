(**
 * Spec.AES256 -- Pure functional specification of AES-256 (FIPS 197)
 *
 * This module provides a complete specification of the AES-256 block cipher
 * as defined in FIPS 197.  It mirrors the Haskell implementation in
 * src/UmbraVox/Crypto/AES.hs.
 *
 * Module layout (M36B.10, T09):
 *   - Spec.AES256      : definitions only (this file), normalizer-evaluable
 *                        on concrete inputs (F* 2026.03 machine integers
 *                        are bounded integers with transparent .fst
 *                        implementations, so the kernel can evaluate them).
 *   - Spec.AES256KAT   : known-answer tests by [assert_norm].
 *   - Spec.AES256Props : structural properties (S-box inverses, round
 *                        inverses, encrypt/decrypt roundtrip), proved
 *                        with real lemma proofs over FStar.UInt --
 *                        planned (M36B.10), not in the tree yet.
 *
 * Byte conventions: a 32-bit word holds four bytes most significant first
 * (byte 0 = bits 31..24); the state is column-major, state[r + 4*c] is row
 * r, column c.
 *
 * Reference: FIPS 197 -- Advanced Encryption Standard (AES)
 *)
module Spec.AES256

(* Fuel 0: recursive functions are opaque to the SMT solver.  On this
   toolchain every unfolding of a machine-integer operation cascades through
   the vector-level lemmas of FStar.UInt, so the definitions are kept
   opaque and all reasoning goes through explicit lemmas; the three key
   schedule lemmas and the two MixColumns multipliers below locally
   allow one unfolding. *)
#set-options "--z3rlimit 400 --fuel 0 --ifuel 0"

open FStar.Seq
open FStar.UInt8
open FStar.UInt32
open FStar.Mul
module F = Spec.UIntFacts

(** -------------------------------------------------------------------- **)
(** AES-256 parameters                                                   **)
(** -------------------------------------------------------------------- **)

let block_size : nat = 16   (* 128-bit block *)
let key_size   : nat = 32   (* 256-bit key *)
let nk         : nat = 8    (* Key length in 32-bit words *)
let nr         : nat = 14   (* Number of rounds *)
let nb         : nat = 4    (* Block size in 32-bit words *)

(** -------------------------------------------------------------------- **)
(** FIPS 197 Section 5.1.1 -- S-box                                      **)
(** -------------------------------------------------------------------- **)

let sbox_list : list UInt8.t = [
    0x63uy; 0x7cuy; 0x77uy; 0x7buy; 0xf2uy; 0x6buy; 0x6fuy; 0xc5uy;
    0x30uy; 0x01uy; 0x67uy; 0x2buy; 0xfeuy; 0xd7uy; 0xabuy; 0x76uy;
    0xcauy; 0x82uy; 0xc9uy; 0x7duy; 0xfauy; 0x59uy; 0x47uy; 0xf0uy;
    0xaduy; 0xd4uy; 0xa2uy; 0xafuy; 0x9cuy; 0xa4uy; 0x72uy; 0xc0uy;
    0xb7uy; 0xfduy; 0x93uy; 0x26uy; 0x36uy; 0x3fuy; 0xf7uy; 0xccuy;
    0x34uy; 0xa5uy; 0xe5uy; 0xf1uy; 0x71uy; 0xd8uy; 0x31uy; 0x15uy;
    0x04uy; 0xc7uy; 0x23uy; 0xc3uy; 0x18uy; 0x96uy; 0x05uy; 0x9auy;
    0x07uy; 0x12uy; 0x80uy; 0xe2uy; 0xebuy; 0x27uy; 0xb2uy; 0x75uy;
    0x09uy; 0x83uy; 0x2cuy; 0x1auy; 0x1buy; 0x6euy; 0x5auy; 0xa0uy;
    0x52uy; 0x3buy; 0xd6uy; 0xb3uy; 0x29uy; 0xe3uy; 0x2fuy; 0x84uy;
    0x53uy; 0xd1uy; 0x00uy; 0xeduy; 0x20uy; 0xfcuy; 0xb1uy; 0x5buy;
    0x6auy; 0xcbuy; 0xbeuy; 0x39uy; 0x4auy; 0x4cuy; 0x58uy; 0xcfuy;
    0xd0uy; 0xefuy; 0xaauy; 0xfbuy; 0x43uy; 0x4duy; 0x33uy; 0x85uy;
    0x45uy; 0xf9uy; 0x02uy; 0x7fuy; 0x50uy; 0x3cuy; 0x9fuy; 0xa8uy;
    0x51uy; 0xa3uy; 0x40uy; 0x8fuy; 0x92uy; 0x9duy; 0x38uy; 0xf5uy;
    0xbcuy; 0xb6uy; 0xdauy; 0x21uy; 0x10uy; 0xffuy; 0xf3uy; 0xd2uy;
    0xcduy; 0x0cuy; 0x13uy; 0xecuy; 0x5fuy; 0x97uy; 0x44uy; 0x17uy;
    0xc4uy; 0xa7uy; 0x7euy; 0x3duy; 0x64uy; 0x5duy; 0x19uy; 0x73uy;
    0x60uy; 0x81uy; 0x4fuy; 0xdcuy; 0x22uy; 0x2auy; 0x90uy; 0x88uy;
    0x46uy; 0xeeuy; 0xb8uy; 0x14uy; 0xdeuy; 0x5euy; 0x0buy; 0xdbuy;
    0xe0uy; 0x32uy; 0x3auy; 0x0auy; 0x49uy; 0x06uy; 0x24uy; 0x5cuy;
    0xc2uy; 0xd3uy; 0xacuy; 0x62uy; 0x91uy; 0x95uy; 0xe4uy; 0x79uy;
    0xe7uy; 0xc8uy; 0x37uy; 0x6duy; 0x8duy; 0xd5uy; 0x4euy; 0xa9uy;
    0x6cuy; 0x56uy; 0xf4uy; 0xeauy; 0x65uy; 0x7auy; 0xaeuy; 0x08uy;
    0xbauy; 0x78uy; 0x25uy; 0x2euy; 0x1cuy; 0xa6uy; 0xb4uy; 0xc6uy;
    0xe8uy; 0xdduy; 0x74uy; 0x1fuy; 0x4buy; 0xbduy; 0x8buy; 0x8auy;
    0x70uy; 0x3euy; 0xb5uy; 0x66uy; 0x48uy; 0x03uy; 0xf6uy; 0x0euy;
    0x61uy; 0x35uy; 0x57uy; 0xb9uy; 0x86uy; 0xc1uy; 0x1duy; 0x9euy;
    0xe1uy; 0xf8uy; 0x98uy; 0x11uy; 0x69uy; 0xd9uy; 0x8euy; 0x94uy;
    0x9buy; 0x1euy; 0x87uy; 0xe9uy; 0xceuy; 0x55uy; 0x28uy; 0xdfuy;
    0x8cuy; 0xa1uy; 0x89uy; 0x0duy; 0xbfuy; 0xe6uy; 0x42uy; 0x68uy;
    0x41uy; 0x99uy; 0x2duy; 0x0fuy; 0xb0uy; 0x54uy; 0xbbuy; 0x16uy
  ]
let sbox_list_len : squash (List.Tot.length sbox_list = 256) = assert_norm (List.Tot.length sbox_list = 256)

let inv_sbox_list : list UInt8.t = [
    0x52uy; 0x09uy; 0x6auy; 0xd5uy; 0x30uy; 0x36uy; 0xa5uy; 0x38uy;
    0xbfuy; 0x40uy; 0xa3uy; 0x9euy; 0x81uy; 0xf3uy; 0xd7uy; 0xfbuy;
    0x7cuy; 0xe3uy; 0x39uy; 0x82uy; 0x9buy; 0x2fuy; 0xffuy; 0x87uy;
    0x34uy; 0x8euy; 0x43uy; 0x44uy; 0xc4uy; 0xdeuy; 0xe9uy; 0xcbuy;
    0x54uy; 0x7buy; 0x94uy; 0x32uy; 0xa6uy; 0xc2uy; 0x23uy; 0x3duy;
    0xeeuy; 0x4cuy; 0x95uy; 0x0buy; 0x42uy; 0xfauy; 0xc3uy; 0x4euy;
    0x08uy; 0x2euy; 0xa1uy; 0x66uy; 0x28uy; 0xd9uy; 0x24uy; 0xb2uy;
    0x76uy; 0x5buy; 0xa2uy; 0x49uy; 0x6duy; 0x8buy; 0xd1uy; 0x25uy;
    0x72uy; 0xf8uy; 0xf6uy; 0x64uy; 0x86uy; 0x68uy; 0x98uy; 0x16uy;
    0xd4uy; 0xa4uy; 0x5cuy; 0xccuy; 0x5duy; 0x65uy; 0xb6uy; 0x92uy;
    0x6cuy; 0x70uy; 0x48uy; 0x50uy; 0xfduy; 0xeduy; 0xb9uy; 0xdauy;
    0x5euy; 0x15uy; 0x46uy; 0x57uy; 0xa7uy; 0x8duy; 0x9duy; 0x84uy;
    0x90uy; 0xd8uy; 0xabuy; 0x00uy; 0x8cuy; 0xbcuy; 0xd3uy; 0x0auy;
    0xf7uy; 0xe4uy; 0x58uy; 0x05uy; 0xb8uy; 0xb3uy; 0x45uy; 0x06uy;
    0xd0uy; 0x2cuy; 0x1euy; 0x8fuy; 0xcauy; 0x3fuy; 0x0fuy; 0x02uy;
    0xc1uy; 0xafuy; 0xbduy; 0x03uy; 0x01uy; 0x13uy; 0x8auy; 0x6buy;
    0x3auy; 0x91uy; 0x11uy; 0x41uy; 0x4fuy; 0x67uy; 0xdcuy; 0xeauy;
    0x97uy; 0xf2uy; 0xcfuy; 0xceuy; 0xf0uy; 0xb4uy; 0xe6uy; 0x73uy;
    0x96uy; 0xacuy; 0x74uy; 0x22uy; 0xe7uy; 0xaduy; 0x35uy; 0x85uy;
    0xe2uy; 0xf9uy; 0x37uy; 0xe8uy; 0x1cuy; 0x75uy; 0xdfuy; 0x6euy;
    0x47uy; 0xf1uy; 0x1auy; 0x71uy; 0x1duy; 0x29uy; 0xc5uy; 0x89uy;
    0x6fuy; 0xb7uy; 0x62uy; 0x0euy; 0xaauy; 0x18uy; 0xbeuy; 0x1buy;
    0xfcuy; 0x56uy; 0x3euy; 0x4buy; 0xc6uy; 0xd2uy; 0x79uy; 0x20uy;
    0x9auy; 0xdbuy; 0xc0uy; 0xfeuy; 0x78uy; 0xcduy; 0x5auy; 0xf4uy;
    0x1fuy; 0xdduy; 0xa8uy; 0x33uy; 0x88uy; 0x07uy; 0xc7uy; 0x31uy;
    0xb1uy; 0x12uy; 0x10uy; 0x59uy; 0x27uy; 0x80uy; 0xecuy; 0x5fuy;
    0x60uy; 0x51uy; 0x7fuy; 0xa9uy; 0x19uy; 0xb5uy; 0x4auy; 0x0duy;
    0x2duy; 0xe5uy; 0x7auy; 0x9fuy; 0x93uy; 0xc9uy; 0x9cuy; 0xefuy;
    0xa0uy; 0xe0uy; 0x3buy; 0x4duy; 0xaeuy; 0x2auy; 0xf5uy; 0xb0uy;
    0xc8uy; 0xebuy; 0xbbuy; 0x3cuy; 0x83uy; 0x53uy; 0x99uy; 0x61uy;
    0x17uy; 0x2buy; 0x04uy; 0x7euy; 0xbauy; 0x77uy; 0xd6uy; 0x26uy;
    0xe1uy; 0x69uy; 0x14uy; 0x63uy; 0x55uy; 0x21uy; 0x0cuy; 0x7duy
  ]
let inv_sbox_list_len : squash (List.Tot.length inv_sbox_list = 256) = assert_norm (List.Tot.length inv_sbox_list = 256)

(** Table lookup: the [i]-th entry of [t], or the default [d] once the
    table is exhausted.  A plain recursion on the list, because that is
    what the kernel normalizer evaluates cheaply: a walk of at most 256
    cons cells per lookup.  An earlier form indexed a sequence built
    with [Seq.seq_of_list] and carrying its length in its type; the
    normalizer rebuilt and walked that sequence from the start on every
    lookup, and the full-cipher known-answer tests of Spec.AES256KAT
    (about 430 lookups per vector) stalled beyond every bound (M40.75).
    The two definitions need one unfolding of [List.Tot.length] for
    their termination and guard goals. *)
#push-options "--fuel 1 --ifuel 1"
let rec table_lookup (t : list UInt8.t) (i : nat) (d : UInt8.t)
  : Tot UInt8.t (decreases (List.Tot.length t)) =
  match t with
  | [] -> d
  | hd :: tl -> if i = 0 then hd else table_lookup tl (i - 1) d

(** Within the table, the default is never selected. *)
val table_lookup_default : t:list UInt8.t -> i:nat{i < List.Tot.length t}
  -> d1:UInt8.t -> d2:UInt8.t
  -> Lemma (table_lookup t i d1 == table_lookup t i d2)
let rec table_lookup_default t i d1 d2
  : Lemma (ensures (table_lookup t i d1 == table_lookup t i d2))
          (decreases (List.Tot.length t)) =
  match t with
  | [] -> ()
  | hd :: tl -> if i = 0 then () else table_lookup_default tl (i - 1) d1 d2
#pop-options

(** S-box lookup: the [UInt8.v b]-th entry of the 256-byte table. *)
let sub_byte (b : UInt8.t) : UInt8.t =
  table_lookup sbox_list (UInt8.v b) 0uy

(** Inverse S-box lookup *)
let inv_sub_byte (b : UInt8.t) : UInt8.t =
  table_lookup inv_sbox_list (UInt8.v b) 0uy

(** -------------------------------------------------------------------- **)
(** Word-level operations                                                **)
(** -------------------------------------------------------------------- **)

(** Encode a UInt32 as 4 big-endian bytes *)
let uint32_to_be_bytes (w : UInt32.t) : (s:seq UInt8.t{Seq.length s = 4}) =
  let l = [
    FStar.Int.Cast.uint32_to_uint8 (UInt32.shift_right w 24ul);
    FStar.Int.Cast.uint32_to_uint8 (UInt32.shift_right w 16ul);
    FStar.Int.Cast.uint32_to_uint8 (UInt32.shift_right w 8ul);
    FStar.Int.Cast.uint32_to_uint8 w
  ] in
  assert_norm (List.Tot.length l = 4);
  Seq.seq_of_list l

let be_bytes_to_uint32 (b : seq UInt8.t) (i : nat{i + 4 <= Seq.length b})
    : UInt32.t =
  let open FStar.Int.Cast in
  UInt32.logor
    (UInt32.logor
      (UInt32.shift_left (uint8_to_uint32 (Seq.index b i)) 24ul)
      (UInt32.shift_left (uint8_to_uint32 (Seq.index b (i + 1))) 16ul))
    (UInt32.logor
      (UInt32.shift_left (uint8_to_uint32 (Seq.index b (i + 2))) 8ul)
      (uint8_to_uint32 (Seq.index b (i + 3))))

(** SubWord: apply the S-box to each byte of a 32-bit word.  The bytes
    are extracted and packed with the byte operations of Spec.UIntFacts
    ([byte_k], [k = 0] the most significant byte), so that SubWord can be
    reasoned about byte by byte ([sub_word_byte]). *)
let sub_word (w : UInt32.t) : UInt32.t =
  F.word_of_bytes (sub_byte (F.byte_k w 0)) (sub_byte (F.byte_k w 1))
                   (sub_byte (F.byte_k w 2)) (sub_byte (F.byte_k w 3))

(** Byte [k] of SubWord is the substituted byte [k]. *)
val sub_word_byte : w:UInt32.t -> k:nat{k < 4}
  -> Lemma (F.byte_k (sub_word w) k == sub_byte (F.byte_k w k))
let sub_word_byte w k =
  F.word_of_bytes_byte (sub_byte (F.byte_k w 0)) (sub_byte (F.byte_k w 1))
                        (sub_byte (F.byte_k w 2)) (sub_byte (F.byte_k w 3)) k

(** RotWord: rotate a 32-bit word left by 8 bits *)
let rot_word (w : UInt32.t) : UInt32.t =
  UInt32.logor (UInt32.shift_left w 8ul)
               (UInt32.shift_right w 24ul)

(** -------------------------------------------------------------------- **)
(** Round constants (Rcon)                                               **)
(** -------------------------------------------------------------------- **)

let rcon_list : list UInt32.t = [
    0x01000000ul; 0x02000000ul; 0x04000000ul; 0x08000000ul;
    0x10000000ul; 0x20000000ul; 0x40000000ul
  ]
(** The list's length is the normalizer's computation: at SMT fuel 0 the
    solver cannot unfold [List.length] over the seven literals, but
    [assert_norm] reduces the goal to [7 = 7]. *)
let rcon_list_len : squash (List.Tot.length rcon_list = 7) =
  assert_norm (List.Tot.length rcon_list = 7)
(** The Rcon constants as a sequence, carrying its length in its type. *)
let rcon_table : (s:seq UInt32.t{Seq.length s = 7}) =
  let _ = rcon_list_len in
  Seq.seq_of_list rcon_list
val rcon_table_len : unit -> Lemma (Seq.length rcon_table = 7)
let rcon_table_len () = ()

let rcon (i : nat{i >= 1 /\ i <= 7}) : UInt32.t =
  Seq.index rcon_table (i - 1)

(** Each Rcon constant is its literal.  The normalizer indexes the
    sequence built from the list only at a literal index, so each branch
    evaluates [rcon k] for the literal [k] and the branch fact [i = k]
    carries the result to [rcon i] by congruence. *)
val rcon_lit : i:nat{1 <= i /\ i <= 7}
  -> Lemma (rcon i == (match i with
                       | 1 -> 0x01000000ul | 2 -> 0x02000000ul | 3 -> 0x04000000ul
                       | 4 -> 0x08000000ul | 5 -> 0x10000000ul | 6 -> 0x20000000ul
                       | _ -> 0x40000000ul))
let rcon_lit i =
  match i with
  | 1 -> assert_norm (rcon 1 == 0x01000000ul)
  | 2 -> assert_norm (rcon 2 == 0x02000000ul)
  | 3 -> assert_norm (rcon 3 == 0x04000000ul)
  | 4 -> assert_norm (rcon 4 == 0x08000000ul)
  | 5 -> assert_norm (rcon 5 == 0x10000000ul)
  | 6 -> assert_norm (rcon 6 == 0x20000000ul)
  | _ -> assert_norm (rcon 7 == 0x40000000ul)

(** -------------------------------------------------------------------- **)
(** FIPS 197 Section 5.2 -- Key Expansion                                **)
(** -------------------------------------------------------------------- **)

(** Expanded key schedule: 60 words (15 round keys of 4 words each) *)
type key_schedule = (s:seq UInt32.t{Seq.length s = 4 * (nr + 1)})

(** One step of the key schedule: word [i] computed from the key and the
    words [0..i-1] held in [acc].  Hoisted to top level (M36B.10) so that
    the implementation's loop can refer to it; the equations are those of
    the former inner function [build] of [aes_expand_key]. *)
val expand_step : key:seq UInt8.t{Seq.length key = key_size}
    -> i:nat{i < 4 * (nr + 1)}
    -> acc:(s:seq UInt32.t{Seq.length s = i})
    -> Tot UInt32.t
let expand_step (key : seq UInt8.t{Seq.length key = key_size})
                (i   : nat{i < 4 * (nr + 1)})
                (acc : seq UInt32.t{Seq.length acc = i})
  : UInt32.t =
  if i < nk then
    be_bytes_to_uint32 key (i * 4)
  else if i % nk = 0 then (
    (* i >= nk = 8, so i-1 >= 0 and i-nk >= 0 *)
    let prev    = Seq.index acc (i - 1) in
    let prev_nk = Seq.index acc (i - nk) in
    UInt32.logxor prev_nk
               (UInt32.logxor (sub_word (rot_word prev))
                              (rcon (i / nk)))
  ) else if i % nk = 4 then (
    let prev    = Seq.index acc (i - 1) in
    let prev_nk = Seq.index acc (i - nk) in
    UInt32.logxor prev_nk (sub_word prev)
  ) else (
    let prev    = Seq.index acc (i - 1) in
    let prev_nk = Seq.index acc (i - nk) in
    UInt32.logxor prev_nk prev
  )

(** The key-schedule loop, hoisted to top level from [aes_expand_key]
    (pure refactor, same equations as the former inner [build]).  The
    accumulator carries the length invariant as a refinement: [acc] has
    exactly [i] words at each recursive call, so F* can verify the index
    accesses in [expand_step].  [aes_expand_build key i acc] is the complete
    schedule obtained by continuing from the [i]-word prefix [acc]. *)
val aes_expand_build : key:seq UInt8.t{Seq.length key = key_size}
    -> i:nat{i <= 4 * (nr + 1)}
    -> acc:(s:seq UInt32.t{Seq.length s = i})
    -> Tot (s:seq UInt32.t{Seq.length s = 4 * (nr + 1)})
           (decreases (4 * (nr + 1) - i))
let rec aes_expand_build (key : seq UInt8.t{Seq.length key = key_size})
                         (i   : nat{i <= 4 * (nr + 1)})
                         (acc : seq UInt32.t{Seq.length acc = i})
  : (s:seq UInt32.t{Seq.length s = 4 * (nr + 1)}) =
  if i = 4 * (nr + 1) then
    acc
  else
    aes_expand_build key (i + 1) (Seq.snoc acc (expand_step key i acc))

val aes_expand_key : key:seq UInt8.t{Seq.length key = key_size}
    -> Tot key_schedule
let aes_expand_key (key : seq UInt8.t{Seq.length key = key_size})
    : key_schedule =
  aes_expand_build key 0 Seq.empty

(** The [i]-word prefix of the schedule, computed by a backward recursion.
    This is the shape the implementation's forward loop relates to: after
    writing words [0..i-1] its buffer holds exactly this prefix. *)
val aes_expand_prefix : key:seq UInt8.t{Seq.length key = key_size}
    -> i:nat{i <= 4 * (nr + 1)}
    -> Tot (s:seq UInt32.t{Seq.length s = i}) (decreases i)
let rec aes_expand_prefix (key : seq UInt8.t{Seq.length key = key_size})
                          (i   : nat{i <= 4 * (nr + 1)})
  : (s:seq UInt32.t{Seq.length s = i}) =
  if i = 0 then
    Seq.empty
  else
    let acc = aes_expand_prefix key (i - 1) in
    Seq.snoc acc (expand_step key (i - 1) acc)

(** Word [i] of the schedule as a function of the key alone. *)
val expand_word : key:seq UInt8.t{Seq.length key = key_size}
    -> i:nat{i < 4 * (nr + 1)} -> Tot UInt32.t
let expand_word (key : seq UInt8.t{Seq.length key = key_size})
                (i   : nat{i < 4 * (nr + 1)})
  : UInt32.t =
  let acc = aes_expand_prefix key i in
  expand_step key i acc

#push-options "--fuel 2"
(** The last word of the [i+1]-word prefix is word [i]. *)
val expand_word_last : key:seq UInt8.t{Seq.length key = key_size}
    -> i:nat{i < 4 * (nr + 1)}
    -> Lemma (Seq.index (aes_expand_prefix key (i + 1)) i == expand_word key i)
let expand_word_last key i = ()

(** The backward prefix recursion and the forward loop agree: starting the
    loop from the [i]-word prefix yields the full 60-word prefix, for every
    [i].  Proof by induction on the remaining words; the base case holds
    because the loop returns its accumulator unchanged at [i = 60], and the
    step is the defining equation of [aes_expand_prefix] (which snocs
    [expand_step key i acc] onto the [i]-word prefix, exactly as the loop
    does).  The statement is phrased against [aes_expand_prefix key 60]
    rather than [aes_expand_key key]: at the base case the latter is the
    loop started from the empty prefix, which is not definitionally the
    accumulator, so the induction needs the corollary below. *)
val aes_expand_prefix_correct : key:seq UInt8.t{Seq.length key = key_size}
    -> i:nat{i <= 4 * (nr + 1)}
    -> Lemma (ensures aes_expand_build key i (aes_expand_prefix key i)
                == aes_expand_prefix key (4 * (nr + 1)))
             (decreases (4 * (nr + 1) - i))
let rec aes_expand_prefix_correct key i =
  if i = 4 * (nr + 1) then
    ()
  else
    aes_expand_prefix_correct key (i + 1)

(** Hence the backward recursion computes the full key schedule. *)
val aes_expand_prefix_full : key:seq UInt8.t{Seq.length key = key_size}
    -> Lemma (aes_expand_prefix key (4 * (nr + 1)) == aes_expand_key key)
let aes_expand_prefix_full key = aes_expand_prefix_correct key 0
#pop-options

(** -------------------------------------------------------------------- **)
(** AES state: 16 bytes in column-major order                            **)
(** state[r + 4*c] = byte at row r, column c                            **)
(** -------------------------------------------------------------------- **)

type aes_state = (s:seq UInt8.t{Seq.length s = 16})

let state_get (st : aes_state) (r c : nat{r < 4 /\ c < 4}) : UInt8.t =
  Seq.index st (r + 4 * c)

(** -------------------------------------------------------------------- **)
(** FIPS 197 Section 5.1.1 -- SubBytes                                   **)
(** -------------------------------------------------------------------- **)

let sub_bytes (st : aes_state) : aes_state =
  Seq.init 16 (fun i -> sub_byte (Seq.index st i))

let inv_sub_bytes (st : aes_state) : aes_state =
  Seq.init 16 (fun i -> inv_sub_byte (Seq.index st i))

(** -------------------------------------------------------------------- **)
(** FIPS 197 Section 5.1.2 -- ShiftRows                                 **)
(** -------------------------------------------------------------------- **)

let shift_rows (st : aes_state) : aes_state =
  let l = [
    state_get st 0 0; state_get st 1 1; state_get st 2 2; state_get st 3 3;
    state_get st 0 1; state_get st 1 2; state_get st 2 3; state_get st 3 0;
    state_get st 0 2; state_get st 1 3; state_get st 2 0; state_get st 3 1;
    state_get st 0 3; state_get st 1 0; state_get st 2 1; state_get st 3 2
  ] in
  assert_norm (List.Tot.length l = 16);
  Seq.seq_of_list l

let inv_shift_rows (st : aes_state) : aes_state =
  let l = [
    state_get st 0 0; state_get st 1 3; state_get st 2 2; state_get st 3 1;
    state_get st 0 1; state_get st 1 0; state_get st 2 3; state_get st 3 2;
    state_get st 0 2; state_get st 1 1; state_get st 2 0; state_get st 3 3;
    state_get st 0 3; state_get st 1 2; state_get st 2 1; state_get st 3 0
  ] in
  assert_norm (List.Tot.length l = 16);
  Seq.seq_of_list l

(** -------------------------------------------------------------------- **)
(** FIPS 197 Section 5.1.3 -- MixColumns                                 **)
(** GF(2^8) with reduction polynomial x^8 + x^4 + x^3 + x + 1          **)
(** -------------------------------------------------------------------- **)

(** xtime: multiply by x in GF(2^8) *)
let xtime (b : UInt8.t) : UInt8.t =
  if UInt8.v b >= 0x80 then
    UInt8.logxor (UInt8.shift_left b 1ul) 0x1buy
  else
    UInt8.shift_left b 1ul

(** GF(2^8) multiplication [a * b] using repeated doubling: the
    shift-and-xor product over the bits of the FIRST argument,
      a * b = (bit 0 of a ? b : 0) xor ((a >> 1) * xtime b),
    with the four smallest multipliers as base cases.  The recursion is on
    the multiplier [a].  Every product of MixColumns and InvMixColumns
    below writes the constant first, as FIPS 197 Section 5.1.3 does
    ([{02} * s0]), so for those the recursion unfolds on a literal and
    the product is definitional; [gmul_2] and [gmul_3] state that for the
    solver.  (Before M40.76 the recursion was on the second argument and
    the base cases were keyed on it, so [gmul 2uy b] went through the
    loop on a symbolic argument and was not definitional.) *)
let rec gmul (a b : UInt8.t) : Tot UInt8.t (decreases (UInt8.v a)) =
  if UInt8.v a = 0 then 0uy
  else if UInt8.v a = 1 then b
  else if UInt8.v a = 2 then xtime b
  else if UInt8.v a = 3 then UInt8.logxor (xtime b) b
  else
    let bit = UInt8.logand a 1uy in
    let partial = if UInt8.v bit <> 0 then b else 0uy in
    UInt8.logxor partial (gmul (UInt8.shift_right a 1ul) (xtime b))

(** The multipliers of MixColumns are definitional: each is the base case
    of [gmul] on the literal multiplier, so one SMT unfolding of the
    recursion proves it, and the pattern hands the equation to every
    module that reasons about [gmul] at fuel 0. *)
#push-options "--fuel 1 --ifuel 0"
val gmul_2 : b:UInt8.t -> Lemma (gmul 2uy b == xtime b) [SMTPat (gmul 2uy b)]
let gmul_2 b = ()

val gmul_3 : b:UInt8.t -> Lemma (gmul 3uy b == UInt8.logxor (xtime b) b)
  [SMTPat (gmul 3uy b)]
let gmul_3 b = ()
#pop-options

(** Mix a single column *)
let mix_column (s0 s1 s2 s3 : UInt8.t) : (UInt8.t & UInt8.t & UInt8.t & UInt8.t) =
  ( UInt8.logxor (UInt8.logxor (gmul 2uy s0) (gmul 3uy s1))
                 (UInt8.logxor s2 s3),
    UInt8.logxor (UInt8.logxor s0 (gmul 2uy s1))
                 (UInt8.logxor (gmul 3uy s2) s3),
    UInt8.logxor (UInt8.logxor s0 s1)
                 (UInt8.logxor (gmul 2uy s2) (gmul 3uy s3)),
    UInt8.logxor (UInt8.logxor (gmul 3uy s0) s1)
                 (UInt8.logxor s2 (gmul 2uy s3)) )

let mix_columns (st : aes_state) : aes_state =
  let mix_col (c : nat{c < 4}) =
    mix_column (state_get st 0 c) (state_get st 1 c)
               (state_get st 2 c) (state_get st 3 c) in
  let (r00,r10,r20,r30) = mix_col 0 in
  let (r01,r11,r21,r31) = mix_col 1 in
  let (r02,r12,r22,r32) = mix_col 2 in
  let (r03,r13,r23,r33) = mix_col 3 in
  let l = [
    r00; r10; r20; r30;
    r01; r11; r21; r31;
    r02; r12; r22; r32;
    r03; r13; r23; r33
  ] in
  assert_norm (List.Tot.length l = 16);
  Seq.seq_of_list l

(** Inverse MixColumns *)
let inv_mix_column (s0 s1 s2 s3 : UInt8.t)
    : (UInt8.t & UInt8.t & UInt8.t & UInt8.t) =
  ( UInt8.logxor (UInt8.logxor (gmul 0x0euy s0) (gmul 0x0buy s1))
                 (UInt8.logxor (gmul 0x0duy s2) (gmul 0x09uy s3)),
    UInt8.logxor (UInt8.logxor (gmul 0x09uy s0) (gmul 0x0euy s1))
                 (UInt8.logxor (gmul 0x0buy s2) (gmul 0x0duy s3)),
    UInt8.logxor (UInt8.logxor (gmul 0x0duy s0) (gmul 0x09uy s1))
                 (UInt8.logxor (gmul 0x0euy s2) (gmul 0x0buy s3)),
    UInt8.logxor (UInt8.logxor (gmul 0x0buy s0) (gmul 0x0duy s1))
                 (UInt8.logxor (gmul 0x09uy s2) (gmul 0x0euy s3)) )

let inv_mix_columns (st : aes_state) : aes_state =
  let mix_col (c : nat{c < 4}) =
    inv_mix_column (state_get st 0 c) (state_get st 1 c)
                   (state_get st 2 c) (state_get st 3 c) in
  let (r00,r10,r20,r30) = mix_col 0 in
  let (r01,r11,r21,r31) = mix_col 1 in
  let (r02,r12,r22,r32) = mix_col 2 in
  let (r03,r13,r23,r33) = mix_col 3 in
  let l = [
    r00; r10; r20; r30;
    r01; r11; r21; r31;
    r02; r12; r22; r32;
    r03; r13; r23; r33
  ] in
  assert_norm (List.Tot.length l = 16);
  Seq.seq_of_list l

(** -------------------------------------------------------------------- **)
(** FIPS 197 Section 5.1.4 -- AddRoundKey                                **)
(** -------------------------------------------------------------------- **)

let add_round_key (ks : key_schedule) (round : nat{round <= nr})
                  (st : aes_state) : aes_state =
  Seq.init 16 (fun idx ->
    let c = idx / 4 in
    let r = idx % 4 in
    let wrd = Seq.index ks (round * 4 + c) in
    let k_byte = FStar.Int.Cast.uint32_to_uint8
                   (UInt32.shift_right wrd (UInt32.uint_to_t (8 * (3 - r)))) in
    UInt8.logxor (Seq.index st (r + 4 * c)) k_byte)

(** -------------------------------------------------------------------- **)
(** FIPS 197 Section 5.1 -- Cipher (Encryption)                          **)
(** -------------------------------------------------------------------- **)

let cipher_round (ks : key_schedule) (round : nat{round >= 1 /\ round < nr})
                 (st : aes_state) : aes_state =
  add_round_key ks round (mix_columns (shift_rows (sub_bytes st)))

(** The cipher's round loop, hoisted to top level from [cipher] (pure
    refactor): rounds [r], [r+1], ..., [nr-1] applied to [s]. *)
val cipher_rounds : ks:key_schedule -> s:aes_state -> r:nat{r >= 1}
    -> Tot aes_state (decreases (nr - r))
let rec cipher_rounds ks s r =
  if r >= nr then s
  else
    let s' = cipher_round ks r s in
    cipher_rounds ks s' (r + 1)

val cipher : ks:key_schedule -> st:aes_state -> Tot aes_state
let cipher (ks : key_schedule) (st : aes_state) : aes_state =
  let s0 = add_round_key ks 0 st in
  let s_mid = cipher_rounds ks s0 1 in
  add_round_key ks nr (shift_rows (sub_bytes s_mid))

(** -------------------------------------------------------------------- **)
(** FIPS 197 Section 5.3 -- Inverse Cipher (Decryption)                  **)
(** -------------------------------------------------------------------- **)

let inv_cipher_round (ks : key_schedule) (round : nat{round >= 1 /\ round < nr})
                     (st : aes_state) : aes_state =
  inv_mix_columns (add_round_key ks round (inv_sub_bytes (inv_shift_rows st)))

(** The inverse cipher's round loop, hoisted to top level like
    [cipher_rounds] (pure refactor): rounds [r], [r-1], ..., [1] applied
    to [s], matching FIPS 197 Section 5.3 which loops "for round = Nr-1
    step -1 downto 1". *)
val inv_cipher_rounds : ks:key_schedule -> s:aes_state -> r:nat{r >= 1 /\ r < nr}
    -> Tot aes_state (decreases r)
let rec inv_cipher_rounds ks s r =
  let s' = inv_cipher_round ks r s in
  if r <= 1 then s' else inv_cipher_rounds ks s' (r - 1)

val inv_cipher : ks:key_schedule -> st:aes_state -> Tot aes_state
let inv_cipher (ks : key_schedule) (st : aes_state) : aes_state =
  let s0 = add_round_key ks nr st in
  (* nr - 1 = 13, which satisfies 1 <= 13 < 14 = nr; 13 inverse rounds *)
  let s_mid = inv_cipher_rounds ks s0 (nr - 1) in
  (* FIPS 197 final step: InvShiftRows, InvSubBytes, AddRoundKey(0) *)
  add_round_key ks 0 (inv_sub_bytes (inv_shift_rows s_mid))

(** -------------------------------------------------------------------- **)
(** Public API                                                           **)
(** -------------------------------------------------------------------- **)

val aes_encrypt : key:seq UInt8.t{Seq.length key = key_size}
    -> plaintext:seq UInt8.t{Seq.length plaintext = block_size}
    -> Tot (ct:seq UInt8.t{Seq.length ct = block_size})
let aes_encrypt (key : seq UInt8.t{Seq.length key = key_size})
                (plaintext : seq UInt8.t{Seq.length plaintext = block_size})
    : (ct:seq UInt8.t{Seq.length ct = block_size}) =
  let ks = aes_expand_key key in
  (* cipher returns aes_state = seq UInt8.t{Seq.length s = 16} = block_size,
     the return type carries the length refinement; no hole needed. *)
  cipher ks plaintext

val aes_decrypt : key:seq UInt8.t{Seq.length key = key_size}
    -> ciphertext:seq UInt8.t{Seq.length ciphertext = block_size}
    -> Tot (pt:seq UInt8.t{Seq.length pt = block_size})
let aes_decrypt (key : seq UInt8.t{Seq.length key = key_size})
                (ciphertext : seq UInt8.t{Seq.length ciphertext = block_size})
    : (pt:seq UInt8.t{Seq.length pt = block_size}) =
  let ks = aes_expand_key key in
  (* inv_cipher returns aes_state, so length is guaranteed by the return type. *)
  inv_cipher ks ciphertext

(** Key expansion produces exactly 60 words (immediate from the type). *)
val key_expansion_length :
    key:seq UInt8.t{Seq.length key = key_size}
    -> Lemma (Seq.length (aes_expand_key key) = 4 * (nr + 1))
let key_expansion_length key = ()
