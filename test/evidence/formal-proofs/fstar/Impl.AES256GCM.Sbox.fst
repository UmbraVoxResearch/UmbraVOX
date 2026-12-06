(**
 * Impl.AES256GCM.Sbox -- constant-time AES S-box (M36B.10, T09 option c)
 *
 * The AES S-box (FIPS 197 Section 5.1.1) is the affine map of the
 * multiplicative inverse in GF(2^8) modulo x^8 + x^4 + x^3 + x + 1, with
 * 0 mapped to 0.  This implementation computes that inverse by a fixed
 * square-and-multiply chain (x^254) and applies the affine map.  There is
 * no lookup table indexed by secret data and no branch on secret data:
 * every step is a shift, xor, or a mask selected without branching.
 *
 * Correctness is established by exhaustive evaluation: [sbox_ct_table_ok]
 * is checked by F*'s kernel normalizer against the 256-entry FIPS 197
 * S-box list of the pure specification [Spec.AES256.sbox_list], and
 * [sbox_ct_correct] turns that list equality into a per-byte theorem via
 * four list lemmas over [Spec.AES256.table_lookup] (the list lookup of
 * the specification).  The proof does not depend on any algebraic argument
 * about the chain: any error in the chain, in the squaring constants or
 * in the affine map would make the 256-entry check fail.
 *
 * Fuel discipline: the module is verified at fuel 0 (machine-integer
 * operations are opaque to Z3 and all arithmetic goes through the
 * explicit lemmas of Spec.UIntFacts); only the list lemmas need to
 * unfold recursive functions and run in a small fuel-3 region.
 *
 * Byte convention: byte [k] of a word counts from the most significant
 * byte ([Spec.UIntFacts.byte_k]), as in FIPS 197; SubWord is the word of
 * the substituted bytes.
 *
 * Reference: FIPS 197 Sections 5.1.1 and 6.  Not yet independently
 * reviewed (ASSURANCE_PENDING).
 *)
module Impl.AES256GCM.Sbox

#set-options "--z3rlimit 400 --fuel 0 --ifuel 0"

open FStar.Seq
open FStar.UInt8
open FStar.UInt32
open FStar.Mul

module F = Spec.UIntFacts
module S = Spec.AES256

(** -------------------------------------------------------------------- **)
(** GF(2^8) arithmetic, branch-free                                      **)
(** -------------------------------------------------------------------- **)

(** Multiply by x: shift left one bit and reduce with 0x1b when the bit
    shifted out is 1.  The reduction term is selected with a mask instead
    of a branch. *)
let xtime_ct (b : UInt8.t) : UInt8.t =
  UInt8.logxor (UInt8.shift_left b 1ul)
               (UInt8.logand (UInt8.sub_mod 0uy (UInt8.shift_right b 7ul)) 0x1buy)

val xtime_ct_eq : b:UInt8.t -> Lemma (xtime_ct b == S.xtime b)
let xtime_ct_eq b =
  F.and_msb_mask b 0x1buy;
  F.v_logxor_0 (UInt8.shift_left b 1ul);
  if UInt8.v b >= 128 then () else ()

(** Squaring is linear over GF(2): the square of the byte with single bit
    [i] set (bit [i] is the coefficient of x^i) is [sq_basis i] = x^(2i)
    reduced modulo the polynomial, and the square of a sum is the sum of
    the squares.  The values are checked exhaustively by [sbox_ct_table_ok]
    below, so a transcription error here cannot go unnoticed. *)
let sq_basis (i : nat{i < 8}) : UInt8.t =
  match i with
  | 0 -> 0x01uy   (* 1^2                 *)
  | 1 -> 0x04uy   (* (x)^2 = x^2          *)
  | 2 -> 0x10uy   (* (x^2)^2 = x^4       *)
  | 3 -> 0x40uy   (* (x^3)^2 = x^6       *)
  | 4 -> 0x1buy   (* (x^4)^2 = x^8 = x^4+x^3+x+1 *)
  | 5 -> 0x6cuy   (* x^10 = x^6+x^5+x^3+x^2 *)
  | 6 -> 0xabuy   (* x^12 = x^7+x^5+x^3+x+1 *)
  | _ -> 0x9auy   (* x^14 = x^7+x^4+x^3+x *)

let rec sq_acc (b : UInt8.t) (i : nat{i <= 8}) (acc : UInt8.t)
  : Tot UInt8.t (decreases (8 - i)) =
  if i = 8 then acc
  else
    let bit = UInt8.logand (UInt8.shift_right b (UInt32.uint_to_t i)) 1uy in
    sq_acc b (i + 1)
      (UInt8.logxor acc (UInt8.logand (sq_basis i) (UInt8.sub_mod 0uy bit)))

let sq8 (b : UInt8.t) : UInt8.t = sq_acc b 0 0uy

(** Shift-and-xor multiplication: for each bit of [b], add the
    corresponding power of [a]; the power is kept with a mask, never with
    a branch. *)
let rec gmul8_acc (a b acc : UInt8.t) (i : nat{i <= 8})
  : Tot UInt8.t (decreases (8 - i)) =
  if i = 8 then acc
  else
    gmul8_acc (xtime_ct a) (UInt8.shift_right b 1ul)
      (UInt8.logxor acc (UInt8.logand a (UInt8.sub_mod 0uy (UInt8.logand b 1uy))))
      (i + 1)

let gmul8 (a b : UInt8.t) : UInt8.t = gmul8_acc a b 0uy 0

(** -------------------------------------------------------------------- **)
(** S-box                                                                **)
(** -------------------------------------------------------------------- **)

(** Multiplicative inverse: x^254 = x^128 * x^64 * x^32 * x^16 * x^8 * x^4
    * x^2, with each power of two obtained by squaring.  For a non-zero
    element this is the inverse because x^255 = 1; for zero it is zero. *)
let inv8 (x : UInt8.t) : UInt8.t =
  let x2   = sq8 x in
  let x4   = sq8 x2 in
  let x8   = sq8 x4 in
  let x16  = sq8 x8 in
  let x32  = sq8 x16 in
  let x64  = sq8 x32 in
  let x128 = sq8 x64 in
  let p1 = gmul8 x128 x64 in
  let p2 = gmul8 p1 x32 in
  let p3 = gmul8 p2 x16 in
  let p4 = gmul8 p3 x8 in
  let p5 = gmul8 p4 x4 in
  gmul8 p5 x2

let rotl8 (b : UInt8.t) (n : UInt32.t{1 <= UInt32.v n /\ UInt32.v n < 8}) : UInt8.t =
  UInt8.logor (UInt8.shift_left b n)
              (UInt8.shift_right b (UInt32.sub 8ul n))

(** The affine map of FIPS 197 Section 5.1.1 applied to [inv8]. *)
let sbox_ct (b : UInt8.t) : UInt8.t =
  let s = inv8 b in
  UInt8.logxor 0x63uy
    (UInt8.logxor s
      (UInt8.logxor (rotl8 s 1ul)
        (UInt8.logxor (rotl8 s 2ul)
          (UInt8.logxor (rotl8 s 3ul) (rotl8 s 4ul)))))

(** -------------------------------------------------------------------- **)
(** Exhaustive correctness check                                          **)
(** -------------------------------------------------------------------- **)

(** The byte values [i], [i+1], ..., [len-1] as a list. *)
let rec bytes_from (len : nat{len <= 256}) (i : nat{i <= len})
  : Tot (list UInt8.t) (decreases (len - i)) =
  if i = len then [] else UInt8.uint_to_t i :: bytes_from len (i + 1)

(** The S-box of this implementation at each of the 256 byte values, as a
    list: the normalizer can equate concrete lists but not two sequences
    built from different functions. *)
let sbox_ct_list : list UInt8.t = List.Tot.map sbox_ct (bytes_from 256 0)

(** The exhaustive check, by the kernel normalizer alone. *)
val sbox_ct_table_ok : unit -> Lemma (sbox_ct_list = S.sbox_list)
let sbox_ct_table_ok () = assert_norm (sbox_ct_list = S.sbox_list)

(** List lemmas: the length of [bytes_from], its lookup, and [map]
    commuting with the lookup.  These unfold recursive functions and are
    the only part of the module that needs SMT fuel. *)
#push-options "--fuel 3 --ifuel 1"
let rec bytes_from_len_aux (len : nat{len <= 256}) (start : nat{start <= len})
  : Lemma (ensures (List.Tot.length (bytes_from len start) = len - start))
          (decreases (len - start)) =
  if start = len then () else bytes_from_len_aux len (start + 1)

val bytes_from_len : len:nat{len <= 256} -> Lemma (List.Tot.length (bytes_from len 0) = len)
let bytes_from_len len = bytes_from_len_aux len 0

(* The guard [i + start < len] (not [i < length (bytes_from len start)])
    keeps [start + i < len <= 256] in the type, so that [start + i] is a
    byte value.  The length is a [requires], so that the lookup in the
    [ensures] is within bounds without a subtyping step. *)
let rec bytes_at (len : nat{len <= 256}) (start : nat{start <= len})
    (i : nat{i + start < len})
  : Lemma (requires List.Tot.length (bytes_from len start) = len - start)
          (ensures S.table_lookup (bytes_from len start) i 0uy
                   == UInt8.uint_to_t (start + i))
          (decreases (len - start)) =
  bytes_from_len_aux len (start + 1);
  if i = 0 then () else bytes_at len (start + 1) (i - 1)

val bytes_from_nth : len:nat{len <= 256} -> i:nat{i < len}
  -> Lemma (requires List.Tot.length (bytes_from len 0) = len)
           (ensures S.table_lookup (bytes_from len 0) i 0uy
                    == UInt8.uint_to_t i)
let bytes_from_nth len i = bytes_at len 0 i

(* [map] commutes with the lookup; the default of the mapped side is the
    image of the default. *)
let rec lookup_map (f : UInt8.t -> UInt8.t) (l : list UInt8.t) (i : nat) (d : UInt8.t)
  : Lemma (ensures S.table_lookup (List.Tot.map f l) i (f d)
                   == f (S.table_lookup l i d))
          (decreases (List.Tot.length l)) =
  match l with
  | [] -> ()
  | hd :: tl -> if i = 0 then () else lookup_map f tl (i - 1) d
#pop-options

val sbox_ct_list_len : unit -> Lemma (List.Tot.length sbox_ct_list = 256)
let sbox_ct_list_len () =
  List.Tot.Properties.map_lemma sbox_ct (bytes_from 256 0);
  bytes_from_len 256

(** [sbox_ct] is the FIPS 197 S-box at every byte. *)
val sbox_ct_correct : b:UInt8.t -> Lemma (sbox_ct b == S.sub_byte b)
let sbox_ct_correct b =
  sbox_ct_table_ok ();
  sbox_ct_list_len ();
  FStar.UInt.pow2_values 8;
  bytes_from_len 256;
  bytes_from_nth 256 (UInt8.v b);
  lookup_map sbox_ct (bytes_from 256 0) (UInt8.v b) 0uy;
  S.table_lookup_default S.sbox_list (UInt8.v b) 0uy (sbox_ct 0uy);
  UInt8.uv_inv b

(** -------------------------------------------------------------------- **)
(** SubWord, RotWord and Rcon, as operations on words                     **)
(** -------------------------------------------------------------------- **)

(** SubWord: the word whose bytes are the substituted bytes of [w]. *)
let sub_word_ct (w : UInt32.t) : UInt32.t =
  F.word_of_bytes (sbox_ct (F.byte_k w 0)) (sbox_ct (F.byte_k w 1))
                   (sbox_ct (F.byte_k w 2)) (sbox_ct (F.byte_k w 3))

val sub_word_ct_byte : w:UInt32.t -> k:nat{k < 4}
  -> Lemma (F.byte_k (sub_word_ct w) k == sbox_ct (F.byte_k w k))
let sub_word_ct_byte w k =
  F.word_of_bytes_byte (sbox_ct (F.byte_k w 0)) (sbox_ct (F.byte_k w 1))
                        (sbox_ct (F.byte_k w 2)) (sbox_ct (F.byte_k w 3)) k

val sub_word_ct_eq : w:UInt32.t -> Lemma (sub_word_ct w == S.sub_word w)
let sub_word_ct_eq w =
  F.w32_eq_intro (sub_word_ct w) (S.sub_word w)
    (fun k -> sub_word_ct_byte w k; sbox_ct_correct (F.byte_k w k); S.sub_word_byte w k)

(** RotWord: rotate a word left by 8 bits, as in the specification. *)
let rot_word_ct (w : UInt32.t) : UInt32.t =
  UInt32.logor (UInt32.shift_left w 8ul) (UInt32.shift_right w 24ul)

val rot_word_ct_eq : w:UInt32.t -> Lemma (rot_word_ct w == S.rot_word w)
let rot_word_ct_eq w = ()

(** Round constants Rcon[1..7] (FIPS 197 Section 5.2), by index. *)
let rcon_ct (i : nat{1 <= i /\ i <= 7}) : UInt32.t =
  match i with
  | 1 -> 0x01000000ul
  | 2 -> 0x02000000ul
  | 3 -> 0x04000000ul
  | 4 -> 0x08000000ul
  | 5 -> 0x10000000ul
  | 6 -> 0x20000000ul
  | _ -> 0x40000000ul

val rcon_ct_eq : i:nat{1 <= i /\ i <= 7} -> Lemma (rcon_ct i == S.rcon i)
let rcon_ct_eq i =
  match i with
  | 1 -> assert_norm (rcon_ct 1 == 0x01000000ul); S.rcon_lit 1
  | 2 -> assert_norm (rcon_ct 2 == 0x02000000ul); S.rcon_lit 2
  | 3 -> assert_norm (rcon_ct 3 == 0x04000000ul); S.rcon_lit 3
  | 4 -> assert_norm (rcon_ct 4 == 0x08000000ul); S.rcon_lit 4
  | 5 -> assert_norm (rcon_ct 5 == 0x10000000ul); S.rcon_lit 5
  | 6 -> assert_norm (rcon_ct 6 == 0x20000000ul); S.rcon_lit 6
  | _ -> assert_norm (rcon_ct 7 == 0x40000000ul); S.rcon_lit 7
