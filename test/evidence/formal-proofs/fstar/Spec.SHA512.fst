(**
 * Spec.SHA512 -- Pure functional specification of SHA-512 (FIPS 180-4)
 *
 * This module provides a complete specification of the SHA-512 hash function
 * as defined in FIPS 180-4.  It mirrors the Haskell implementation in
 * src/UmbraVox/Crypto/SHA512.hs.
 *
 * Reference: FIPS 180-4 Sections 4.1.3, 4.2.3, 5.1.2, 5.3.5, 6.4.2
 *)
module Spec.SHA512

#set-options "--z3rlimit 300 --fuel 4 --ifuel 2"

open FStar.Seq
open FStar.UInt8
open FStar.UInt64
open FStar.Mul

(** -------------------------------------------------------------------- **)
(** Constants                                                             **)
(** -------------------------------------------------------------------- **)

let block_size : nat = 128
let hash_size  : nat = 64
let num_rounds : nat = 80

(** FIPS 180-4, Section 5.3.5 -- Initial hash values.
    First 64 bits of the fractional parts of the square roots of the
    first 8 primes (2..19). *)
let h0_init : UInt64.t = 0x6a09e667f3bcc908uL
let h1_init : UInt64.t = 0xbb67ae8584caa73buL
let h2_init : UInt64.t = 0x3c6ef372fe94f82buL
let h3_init : UInt64.t = 0xa54ff53a5f1d36f1uL
let h4_init : UInt64.t = 0x510e527fade682d1uL
let h5_init : UInt64.t = 0x9b05688c2b3e6c1fuL
let h6_init : UInt64.t = 0x1f83d9abfb41bd6buL
let h7_init : UInt64.t = 0x5be0cd19137e2179uL

let init_hash_list = [h0_init; h1_init; h2_init; h3_init;
                   h4_init; h5_init; h6_init; h7_init]
let _ = assert_norm (List.Tot.length init_hash_list = 8)
let init_hash : seq UInt64.t = Seq.seq_of_list init_hash_list

(** FIPS 180-4, Section 4.2.3 -- Round constants.
    First 64 bits of the fractional parts of the cube roots of the
    first 80 primes (2..409). *)
let k_table_list = [
    0x428a2f98d728ae22uL; 0x7137449123ef65cduL; 0xb5c0fbcfec4d3b2fuL; 0xe9b5dba58189dbbcuL;
    0x3956c25bf348b538uL; 0x59f111f1b605d019uL; 0x923f82a4af194f9buL; 0xab1c5ed5da6d8118uL;
    0xd807aa98a3030242uL; 0x12835b0145706fbeuL; 0x243185be4ee4b28cuL; 0x550c7dc3d5ffb4e2uL;
    0x72be5d74f27b896fuL; 0x80deb1fe3b1696b1uL; 0x9bdc06a725c71235uL; 0xc19bf174cf692694uL;
    0xe49b69c19ef14ad2uL; 0xefbe4786384f25e3uL; 0x0fc19dc68b8cd5b5uL; 0x240ca1cc77ac9c65uL;
    0x2de92c6f592b0275uL; 0x4a7484aa6ea6e483uL; 0x5cb0a9dcbd41fbd4uL; 0x76f988da831153b5uL;
    0x983e5152ee66dfabuL; 0xa831c66d2db43210uL; 0xb00327c898fb213fuL; 0xbf597fc7beef0ee4uL;
    0xc6e00bf33da88fc2uL; 0xd5a79147930aa725uL; 0x06ca6351e003826fuL; 0x142929670a0e6e70uL;
    0x27b70a8546d22ffcuL; 0x2e1b21385c26c926uL; 0x4d2c6dfc5ac42aeduL; 0x53380d139d95b3dfuL;
    0x650a73548baf63deuL; 0x766a0abb3c77b2a8uL; 0x81c2c92e47edaee6uL; 0x92722c851482353buL;
    0xa2bfe8a14cf10364uL; 0xa81a664bbc423001uL; 0xc24b8b70d0f89791uL; 0xc76c51a30654be30uL;
    0xd192e819d6ef5218uL; 0xd69906245565a910uL; 0xf40e35855771202auL; 0x106aa07032bbd1b8uL;
    0x19a4c116b8d2d0c8uL; 0x1e376c085141ab53uL; 0x2748774cdf8eeb99uL; 0x34b0bcb5e19b48a8uL;
    0x391c0cb3c5c95a63uL; 0x4ed8aa4ae3418acbuL; 0x5b9cca4f7763e373uL; 0x682e6ff3d6b2b8a3uL;
    0x748f82ee5defb2fcuL; 0x78a5636f43172f60uL; 0x84c87814a1f0ab72uL; 0x8cc702081a6439ecuL;
    0x90befffa23631e28uL; 0xa4506cebde82bde9uL; 0xbef9a3f7b2c67915uL; 0xc67178f2e372532buL;
    0xca273eceea26619cuL; 0xd186b8c721c0c207uL; 0xeada7dd6cde0eb1euL; 0xf57d4f7fee6ed178uL;
    0x06f067aa72176fbauL; 0x0a637dc5a2c898a6uL; 0x113f9804bef90daeuL; 0x1b710b35131c471buL;
    0x28db77f523047d84uL; 0x32caab7b40c72493uL; 0x3c9ebe0a15c9bebcuL; 0x431d67c49c100d4cuL;
    0x4cc5d4becb3e42b6uL; 0x597f299cfc657e2auL; 0x5fcb6fab3ad6faecuL; 0x6c44198c4a475817uL
  ]
let _ = assert_norm (List.Tot.length k_table_list = 80)
let k_table : (s:seq UInt64.t{Seq.length s = 80}) =
  assert_norm (List.Tot.length k_table_list = 80);
  Seq.seq_of_list k_table_list

(** -------------------------------------------------------------------- **)
(** FIPS 180-4, Section 4.1.3 -- Logical functions                       **)
(** -------------------------------------------------------------------- **)

let ch (x y z : UInt64.t) : UInt64.t =
  UInt64.logxor (UInt64.logand x y)
                (UInt64.logand (UInt64.lognot x) z)

let maj (x y z : UInt64.t) : UInt64.t =
  UInt64.logxor (UInt64.logand x y)
    (UInt64.logxor (UInt64.logand x z)
                   (UInt64.logand y z))

(** ROTR^n(x) = (x >> n) OR (x << (64 - n)), the definition of FIPS 180-4
    Section 3.2, used by the Sigma functions below (2026-12-16; it replaced
    UInt64.rotate_right, which is the same function, proved below).  Why:
    UInt64.rotate_right does not reduce in the F* normaliser (it goes through
    FStar.UInt bit vectors), so assert_norm on a known-answer test fell to
    Z3 at every rotation; shifts and or are machine-integer primitives the
    normaliser evaluates. *)
(* Opaque to Z3, not to the normaliser: proofs see it only through
   rotr64_rotate_right, as they saw the rotation before. *)
[@@"opaque_to_smt"]
let rotr64 (x : UInt64.t) (n : UInt32.t{0 < UInt32.v n /\ UInt32.v n < 64}) : UInt64.t =
  UInt64.logor (UInt64.shift_right x n) (UInt64.shift_left x (UInt32.sub 64ul n))

(** rotr64 is UInt64.rotate_right: bit i of both sides is bit (i + 64 - n) % 64
    of x (the proof of Impl.SHA256.Core.rotr_eq). *)
val rotr64_rotate_right : x:UInt64.t -> n:UInt32.t{0 < UInt32.v n /\ UInt32.v n < 64}
  -> Lemma (rotr64 x n == UInt64.rotate_right x n)
#push-options "--fuel 1 --ifuel 1 --z3rlimit 100"
let rotr64_rotate_right x n =
  reveal_opaque (`%rotr64) rotr64;
  let a = UInt64.v x in
  let k = UInt32.v n in
  let lhs = FStar.UInt.logor #64 (FStar.UInt.shift_right #64 a k)
                                (FStar.UInt.shift_left #64 a (64 - k)) in
  let rhs = FStar.UInt.rotate_right #64 a k in
  let aux (i : nat{i < 64}) : Lemma (FStar.UInt.nth #64 lhs i = FStar.UInt.nth #64 rhs i) =
    FStar.UInt.rotate_right_lemma #64 a k i
  in
  FStar.Classical.forall_intro aux;
  FStar.UInt.nth_lemma #64 lhs rhs;
  UInt64.v_inj (rotr64 x n) (UInt64.rotate_right x n)
#pop-options

(** Big Sigma_0(x) = ROTR^28(x) XOR ROTR^34(x) XOR ROTR^39(x) *)
let bsig0 (x : UInt64.t) : UInt64.t =
  UInt64.logxor (rotr64 x 28ul)
    (UInt64.logxor (rotr64 x 34ul)
                   (rotr64 x 39ul))

(** Big Sigma_1(x) = ROTR^14(x) XOR ROTR^18(x) XOR ROTR^41(x) *)
let bsig1 (x : UInt64.t) : UInt64.t =
  UInt64.logxor (rotr64 x 14ul)
    (UInt64.logxor (rotr64 x 18ul)
                   (rotr64 x 41ul))

(** Small sigma_0(x) = ROTR^1(x) XOR ROTR^8(x) XOR SHR^7(x) *)
let ssig0 (x : UInt64.t) : UInt64.t =
  UInt64.logxor (rotr64 x 1ul)
    (UInt64.logxor (rotr64 x 8ul)
                   (UInt64.shift_right x 7ul))

(** Small sigma_1(x) = ROTR^19(x) XOR ROTR^61(x) XOR SHR^6(x) *)
let ssig1 (x : UInt64.t) : UInt64.t =
  UInt64.logxor (rotr64 x 19ul)
    (UInt64.logxor (rotr64 x 61ul)
                   (UInt64.shift_right x 6ul))

(** -------------------------------------------------------------------- **)
(** Byte encoding helpers                                                **)
(** -------------------------------------------------------------------- **)

let uint64_to_be_bytes (w : UInt64.t) : (s:seq UInt8.t{Seq.length s = 8}) =
  let l = [
    FStar.Int.Cast.uint64_to_uint8 (UInt64.shift_right w 56ul);
    FStar.Int.Cast.uint64_to_uint8 (UInt64.shift_right w 48ul);
    FStar.Int.Cast.uint64_to_uint8 (UInt64.shift_right w 40ul);
    FStar.Int.Cast.uint64_to_uint8 (UInt64.shift_right w 32ul);
    FStar.Int.Cast.uint64_to_uint8 (UInt64.shift_right w 24ul);
    FStar.Int.Cast.uint64_to_uint8 (UInt64.shift_right w 16ul);
    FStar.Int.Cast.uint64_to_uint8 (UInt64.shift_right w 8ul);
    FStar.Int.Cast.uint64_to_uint8 w
  ] in
  assert_norm (List.Tot.length l = 8);
  Seq.seq_of_list l

let be_bytes_to_uint64 (b : seq UInt8.t) (i : nat{i + 8 <= Seq.length b})
    : UInt64.t =
  let open FStar.Int.Cast in
  UInt64.logor
    (UInt64.logor
      (UInt64.logor
        (UInt64.shift_left (uint8_to_uint64 (Seq.index b i)) 56ul)
        (UInt64.shift_left (uint8_to_uint64 (Seq.index b (i + 1))) 48ul))
      (UInt64.logor
        (UInt64.shift_left (uint8_to_uint64 (Seq.index b (i + 2))) 40ul)
        (UInt64.shift_left (uint8_to_uint64 (Seq.index b (i + 3))) 32ul)))
    (UInt64.logor
      (UInt64.logor
        (UInt64.shift_left (uint8_to_uint64 (Seq.index b (i + 4))) 24ul)
        (UInt64.shift_left (uint8_to_uint64 (Seq.index b (i + 5))) 16ul))
      (UInt64.logor
        (UInt64.shift_left (uint8_to_uint64 (Seq.index b (i + 6))) 8ul)
        (uint8_to_uint64 (Seq.index b (i + 7)))))

(** -------------------------------------------------------------------- **)
(** FIPS 180-4, Section 5.1.2 -- Padding                                 **)
(**                                                                       **)
(** SHA-512 pads to 1024-bit (128-byte) blocks.  The length field is     **)
(** 128 bits; for messages < 2^64 bits the upper 64 bits are zero.       **)
(** -------------------------------------------------------------------- **)

let pad_zero_length (msg_len : nat) : nat =
  (111 - msg_len) % 128

(** mk_padded carries the exact refinement type so `pad` can delegate the
    alignment obligation to it.  The zlen precondition ensures the raw
    arithmetic holds; the refinement type on the result carries
    Seq.length padded % block_size = 0 so pad just has to supply the right zlen. *)
let mk_padded
    (msg : seq UInt8.t)
    (bit_len : UInt64.t)
    (zlen : nat{(Seq.length msg + 1 + zlen + 16) % block_size = 0})
    : Tot (padded:seq UInt8.t{
        Seq.length padded = Seq.length msg + 1 + zlen + 16 /\
        Seq.length padded % block_size = 0
      })
=
  let pad_zeros = Seq.create zlen 0uy in
  let len_hi = uint64_to_be_bytes 0uL in
  let len_lo = uint64_to_be_bytes bit_len in
  let padded = Seq.append msg
    (Seq.append (Seq.create 1 0x80uy)
      (Seq.append pad_zeros
        (Seq.append len_hi len_lo))) in
  assert_norm (Seq.length padded = Seq.length msg + 1 + zlen + 16);
  assert_norm (Seq.length padded % block_size = 0);
  padded

(** SHA-512 pads to 128-byte blocks.  The precondition Seq.length msg < pow2 61
    ensures len * 8 < pow2 61 * 8 = pow2 64, so the 64-bit bit-length lo word
    does not overflow; the upper 64 bits are zero for all practical messages. *)
val pad : msg:seq UInt8.t{Seq.length msg < pow2 61}
       -> Tot (padded:seq UInt8.t{Seq.length padded % block_size = 0})
let pad (msg : seq UInt8.t{Seq.length msg < pow2 61})
    : (padded:seq UInt8.t{Seq.length padded % block_size = 0}) =
  let len = Seq.length msg in
  (* len < pow2 61 => len * 8 < pow2 61 * 8 = pow2 64 *)
  FStar.Math.Lemmas.lemma_mult_lt_right 8 len (pow2 61);
  FStar.Math.Lemmas.pow2_plus 61 3;
  assert_norm (pow2 3 = 8);
  assert (len * 8 < pow2 64);
  let bit_len = FStar.UInt64.uint_to_t (len * 8) in
  let rem = len % block_size in
  if rem <= 111 then
    let zlen = 111 - rem in
    assert_norm ((len - rem + 128) % block_size = 0);
    mk_padded msg bit_len zlen
  else
    let zlen = 239 - rem in
    assert_norm ((len - rem + 256) % block_size = 0);
    mk_padded msg bit_len zlen

(** -------------------------------------------------------------------- **)
(** Message schedule                                                     **)
(** -------------------------------------------------------------------- **)

let initial_schedule_prefix (block : seq UInt8.t{Seq.length block = block_size})
    : (s:seq UInt64.t{Seq.length s = 16}) =
  let l = [
    be_bytes_to_uint64 block 0;
    be_bytes_to_uint64 block 8;
    be_bytes_to_uint64 block 16;
    be_bytes_to_uint64 block 24;
    be_bytes_to_uint64 block 32;
    be_bytes_to_uint64 block 40;
    be_bytes_to_uint64 block 48;
    be_bytes_to_uint64 block 56;
    be_bytes_to_uint64 block 64;
    be_bytes_to_uint64 block 72;
    be_bytes_to_uint64 block 80;
    be_bytes_to_uint64 block 88;
    be_bytes_to_uint64 block 96;
    be_bytes_to_uint64 block 104;
    be_bytes_to_uint64 block 112;
    be_bytes_to_uint64 block 120
  ] in
  assert_norm (List.Tot.length l = 16);
  Seq.seq_of_list l

val schedule_index_bounds : w:seq UInt64.t
    -> t:nat{16 <= t /\ t < 80 /\ Seq.length w = t}
    -> Lemma (
         t - 2 < Seq.length w /\
         t - 7 < Seq.length w /\
         t - 15 < Seq.length w /\
         t - 16 < Seq.length w
       )
let schedule_index_bounds w t =
  assert_norm (
    t - 2 < Seq.length w /\
    t - 7 < Seq.length w /\
    t - 15 < Seq.length w /\
    t - 16 < Seq.length w
  )

let next_schedule_word (prefix : seq UInt64.t)
                       (t : nat{16 <= t /\ t < 80 /\ Seq.length prefix = t})
    : UInt64.t =
  schedule_index_bounds prefix t;
  let w_t2  = Seq.index prefix (t - 2) in
  let w_t7  = Seq.index prefix (t - 7) in
  let w_t15 = Seq.index prefix (t - 15) in
  let w_t16 = Seq.index prefix (t - 16) in
  UInt64.add_mod (UInt64.add_mod (ssig1 w_t2) w_t7)
                 (UInt64.add_mod (ssig0 w_t15) w_t16)

let extend_schedule_prefix (prefix : seq UInt64.t)
                           (t : nat{16 <= t /\ t < 80 /\ Seq.length prefix = t})
    : (s:seq UInt64.t{Seq.length s = t + 1}) =
  let wt = next_schedule_word prefix t in
  let out = Seq.snoc prefix wt in
  assert (Seq.length out = t + 1);
  out

let extend_schedule_prefix2 (prefix : seq UInt64.t)
                            (t : nat{16 <= t /\ t <= 78 /\ Seq.length prefix = t})
    : (s:seq UInt64.t{Seq.length s = t + 2}) =
  let p1 = extend_schedule_prefix prefix t in
  let p2 = extend_schedule_prefix p1 (t + 1) in
  assert (Seq.length p2 = t + 2);
  p2

let extend_schedule_prefix4 (prefix : seq UInt64.t)
                            (t : nat{16 <= t /\ t <= 76 /\ Seq.length prefix = t})
    : (s:seq UInt64.t{Seq.length s = t + 4}) =
  let p2 = extend_schedule_prefix2 prefix t in
  let p4 = extend_schedule_prefix2 p2 (t + 2) in
  assert (Seq.length p4 = t + 4);
  p4

let schedule_prefix32 (prefix : seq UInt64.t{Seq.length prefix = 16})
    : (out:seq UInt64.t{Seq.length out = 32}) =
  let prefix4 = extend_schedule_prefix4 prefix 16 in
  let prefix8 = extend_schedule_prefix4 prefix4 20 in
  let prefix12 = extend_schedule_prefix4 prefix8 24 in
  extend_schedule_prefix4 prefix12 28

let schedule_prefix48 (prefix : seq UInt64.t{Seq.length prefix = 32})
    : (out:seq UInt64.t{Seq.length out = 48}) =
  let prefix4 = extend_schedule_prefix4 prefix 32 in
  let prefix8 = extend_schedule_prefix4 prefix4 36 in
  let prefix12 = extend_schedule_prefix4 prefix8 40 in
  extend_schedule_prefix4 prefix12 44

let schedule_prefix64 (prefix : seq UInt64.t{Seq.length prefix = 48})
    : (out:seq UInt64.t{Seq.length out = 64}) =
  let prefix4 = extend_schedule_prefix4 prefix 48 in
  let prefix8 = extend_schedule_prefix4 prefix4 52 in
  let prefix12 = extend_schedule_prefix4 prefix8 56 in
  extend_schedule_prefix4 prefix12 60

let schedule_prefix80 (prefix : seq UInt64.t{Seq.length prefix = 64})
    : (out:seq UInt64.t{Seq.length out = 80}) =
  let prefix4 = extend_schedule_prefix4 prefix 64 in
  let prefix8 = extend_schedule_prefix4 prefix4 68 in
  let prefix12 = extend_schedule_prefix4 prefix8 72 in
  extend_schedule_prefix4 prefix12 76

let schedule (block : seq UInt8.t{Seq.length block = block_size})
    : (s:seq UInt64.t{Seq.length s = 80}) =
  let p16 = initial_schedule_prefix block in
  let p32 = schedule_prefix32 p16 in
  let p48 = schedule_prefix48 p32 in
  let p64 = schedule_prefix64 p48 in
  schedule_prefix80 p64

(** -------------------------------------------------------------------- **)
(** Compression function                                                 **)
(** -------------------------------------------------------------------- **)

type hash_state = (s:seq UInt64.t{Seq.length s = 8})

let mk_hash_state (a : UInt64.t) (b : UInt64.t) (c : UInt64.t) (d : UInt64.t)
                  (e : UInt64.t) (f : UInt64.t) (g : UInt64.t) (h : UInt64.t)
    : hash_state =
  let l = [a; b; c; d; e; f; g; h] in
  assert_norm (List.Tot.length l = 8);
  Seq.seq_of_list l

let round_t1 (e : UInt64.t) (f : UInt64.t) (g : UInt64.t) (h : UInt64.t)
             (kt : UInt64.t) (wt : UInt64.t)
    : UInt64.t =
  UInt64.add_mod h
    (UInt64.add_mod (bsig1 e)
      (UInt64.add_mod (ch e f g)
        (UInt64.add_mod kt wt)))

let round_t2 (a : UInt64.t) (b : UInt64.t) (c : UInt64.t)
    : UInt64.t =
  UInt64.add_mod (bsig0 a) (maj a b c)

let round_step (wv : hash_state) (t : nat{t < 80})
               (w : seq UInt64.t{Seq.length w = 80})
    : hash_state =
  let a = Seq.index wv 0 in
  let b = Seq.index wv 1 in
  let c = Seq.index wv 2 in
  let d = Seq.index wv 3 in
  let e = Seq.index wv 4 in
  let f = Seq.index wv 5 in
  let g = Seq.index wv 6 in
  let h = Seq.index wv 7 in
  let t1 = round_t1 e f g h (Seq.index k_table t) (Seq.index w t) in
  let t2 = round_t2 a b c in
  mk_hash_state (UInt64.add_mod t1 t2) a b c
                (UInt64.add_mod d t1) e f g

let round_step2 (wv : hash_state)
                (t : nat{t <= 78 /\ t % 2 = 0})
                (w : seq UInt64.t{Seq.length w = 80})
    : hash_state =
  let wv1 = round_step wv t w in
  round_step wv1 (t + 1) w

let round_step4 (wv : hash_state)
                (t : nat{t <= 76 /\ t % 4 = 0})
                (w : seq UInt64.t{Seq.length w = 80})
    : hash_state =
  let wv2 = round_step2 wv t w in
  assert_norm (t + 2 <= 78 /\ (t + 2) % 2 = 0);
  round_step2 wv2 (t + 2) w

let rounds0_19 (wv : hash_state) (w : seq UInt64.t{Seq.length w = 80})
    : hash_state =
  let wv1 = round_step4 wv 0 w in
  let wv2 = round_step4 wv1 4 w in
  let wv3 = round_step4 wv2 8 w in
  let wv4 = round_step4 wv3 12 w in
  round_step4 wv4 16 w

let rounds20_39 (wv : hash_state) (w : seq UInt64.t{Seq.length w = 80})
    : hash_state =
  let wv1 = round_step4 wv 20 w in
  let wv2 = round_step4 wv1 24 w in
  let wv3 = round_step4 wv2 28 w in
  let wv4 = round_step4 wv3 32 w in
  round_step4 wv4 36 w

let rounds40_59 (wv : hash_state) (w : seq UInt64.t{Seq.length w = 80})
    : hash_state =
  let wv1 = round_step4 wv 40 w in
  let wv2 = round_step4 wv1 44 w in
  let wv3 = round_step4 wv2 48 w in
  let wv4 = round_step4 wv3 52 w in
  round_step4 wv4 56 w

let rounds60_79 (wv : hash_state) (w : seq UInt64.t{Seq.length w = 80})
    : hash_state =
  let wv1 = round_step4 wv 60 w in
  let wv2 = round_step4 wv1 64 w in
  let wv3 = round_step4 wv2 68 w in
  let wv4 = round_step4 wv3 72 w in
  round_step4 wv4 76 w

let rounds (wv : hash_state) (w : seq UInt64.t{Seq.length w = 80})
    : hash_state =
  let wv1 = rounds0_19 wv w in
  let wv2 = rounds20_39 wv1 w in
  let wv3 = rounds40_59 wv2 w in
  rounds60_79 wv3 w

let compress_foldback (h : hash_state) (wv : hash_state)
    : hash_state =
  mk_hash_state
    (UInt64.add_mod (Seq.index h 0) (Seq.index wv 0))
    (UInt64.add_mod (Seq.index h 1) (Seq.index wv 1))
    (UInt64.add_mod (Seq.index h 2) (Seq.index wv 2))
    (UInt64.add_mod (Seq.index h 3) (Seq.index wv 3))
    (UInt64.add_mod (Seq.index h 4) (Seq.index wv 4))
    (UInt64.add_mod (Seq.index h 5) (Seq.index wv 5))
    (UInt64.add_mod (Seq.index h 6) (Seq.index wv 6))
    (UInt64.add_mod (Seq.index h 7) (Seq.index wv 7))

let compress (h : hash_state)
             (block : seq UInt8.t{Seq.length block = block_size})
    : hash_state =
  let w = schedule block in
  let wv = rounds h w in
  compress_foldback h wv

(** -------------------------------------------------------------------- **)
(** Serialization and top-level function                                 **)
(** -------------------------------------------------------------------- **)

let bytes_of_four_words (w0 : UInt64.t) (w1 : UInt64.t)
                        (w2 : UInt64.t) (w3 : UInt64.t)
    : (s:seq UInt8.t{Seq.length s = 32}) =
  let b0 = uint64_to_be_bytes w0 in
  let b1 = uint64_to_be_bytes w1 in
  let b2 = uint64_to_be_bytes w2 in
  let b3 = uint64_to_be_bytes w3 in
  let left = Seq.append b0 b1 in
  assert_norm (Seq.length left = 16);
  let right = Seq.append b2 b3 in
  assert_norm (Seq.length right = 16);
  let out = Seq.append left right in
  assert_norm (Seq.length out = 32);
  out

let hash_to_bytes (h : hash_state) : (s:seq UInt8.t{Seq.length s = hash_size}) =
  let h0 = Seq.index h 0 in
  let h1 = Seq.index h 1 in
  let h2 = Seq.index h 2 in
  let h3 = Seq.index h 3 in
  let h4 = Seq.index h 4 in
  let h5 = Seq.index h 5 in
  let h6 = Seq.index h 6 in
  let h7 = Seq.index h 7 in
  let hi = bytes_of_four_words h0 h1 h2 h3 in
  let lo = bytes_of_four_words h4 h5 h6 h7 in
  let out = Seq.append hi lo in
  assert_norm (Seq.length out = hash_size);
  out

let first_padded_block
    (padded : seq UInt8.t{Seq.length padded >= block_size /\ Seq.length padded % block_size = 0})
    : (block:seq UInt8.t{Seq.length block = block_size}) =
  let block = Seq.slice padded 0 block_size in
  assert_norm (Seq.length block = block_size);
  block

let remaining_padded_tail
    (padded : seq UInt8.t{Seq.length padded >= block_size /\ Seq.length padded % block_size = 0})
    : (rest:seq UInt8.t{Seq.length rest % block_size = 0}) =
  let rest = Seq.slice padded block_size (Seq.length padded) in
  assert_norm (Seq.length rest % block_size = 0);
  rest

let rec process_blocks_count (h : hash_state)
                             (padded : seq UInt8.t{Seq.length padded % block_size = 0})
                             (blocks : nat{Seq.length padded = blocks * block_size})
    : Tot hash_state (decreases blocks) =
  if blocks = 0 then h
  else if blocks = 1 then
    compress h padded
  else
    let block = first_padded_block padded in
    let rest = remaining_padded_tail padded in
    assert_norm (Seq.length rest = (blocks - 1) * block_size);
    process_blocks_count (compress h block) rest (blocks - 1)

let process_blocks (h : hash_state)
                   (padded : seq UInt8.t{Seq.length padded % block_size = 0})
    : hash_state =
  let blocks = Seq.length padded / block_size in
  assert_norm (Seq.length padded = blocks * block_size);
  process_blocks_count h padded blocks

(** SHA-512: hash an arbitrary-length message to a 64-byte digest.
    The precondition msg < 2^61 bytes ensures the 64-bit lo word of the
    128-bit length field does not overflow (FIPS 180-4 §5.1.2). *)
val sha512 : msg:seq UInt8.t{Seq.length msg < pow2 61}
          -> Tot (digest:seq UInt8.t{Seq.length digest = hash_size})
let sha512 (msg : seq UInt8.t{Seq.length msg < pow2 61})
    : (digest:seq UInt8.t{Seq.length digest = hash_size}) =
  let padded = pad msg in
  let final_hash = process_blocks init_hash padded in
  hash_to_bytes final_hash

(** -------------------------------------------------------------------- **)
(** Correctness properties and lemmas                                    **)
(** -------------------------------------------------------------------- **)

val pad_length_lemma : msg:seq UInt8.t{Seq.length msg < pow2 61}
    -> Lemma (Seq.length (pad msg) % block_size = 0)
let pad_length_lemma msg = ()

(** Padding always produces at least one block *)
val pad_nonempty_lemma : msg:seq UInt8.t{Seq.length msg < pow2 61}
    -> Lemma (Seq.length (pad msg) >= block_size)
#push-options "--z3rlimit 20000"
let pad_nonempty_lemma msg =
  let len = Seq.length msg in
  let rem = len % block_size in
  if rem <= 111 then begin
    let zlen = 111 - rem in
    FStar.Math.Lemmas.lemma_mod_lt len block_size;
    assert (len >= rem);
    assert (Seq.length (pad msg) = len + 1 + zlen + 16)
  end else begin
    let zlen = 239 - rem in
    FStar.Math.Lemmas.lemma_mod_lt len block_size;
    assert (len >= rem);
    assert (Seq.length (pad msg) = len + 1 + zlen + 16)
  end
#pop-options

(** The init_hash state has exactly 8 words *)
val init_hash_length_lemma : unit
    -> Lemma (Seq.length init_hash = 8)
let init_hash_length_lemma () = ()

val sha512_output_length : msg:seq UInt8.t{Seq.length msg < pow2 61}
    -> Lemma (Seq.length (sha512 msg) = hash_size)
let sha512_output_length msg = ()

val compress_preserves_length : h:hash_state
    -> block:seq UInt8.t{Seq.length block = block_size}
    -> Lemma (Seq.length (compress h block) = 8)
let compress_preserves_length h block = ()

(** Ch satisfies the identity: Ch(x,y,z) = (x AND y) XOR (NOT x AND z) *)
val ch_identity : x:UInt64.t -> y:UInt64.t -> z:UInt64.t
    -> Lemma (ch x y z == UInt64.logxor (UInt64.logand x y)
                                        (UInt64.logand (UInt64.lognot x) z))
let ch_identity x y z = ()

(** Maj satisfies the majority identity *)
val maj_identity : x:UInt64.t -> y:UInt64.t -> z:UInt64.t
    -> Lemma (maj x y z == UInt64.logxor (UInt64.logand x y)
                (UInt64.logxor (UInt64.logand x z)
                               (UInt64.logand y z)))
let maj_identity x y z = ()

(** The schedule produces exactly 80 words *)
val schedule_length : block:seq UInt8.t{Seq.length block = block_size}
    -> Lemma (Seq.length (schedule block) = 80)
let schedule_length block = ()

(** -------------------------------------------------------------------- **)
(** FIPS 180-4 constant verification                                     **)
(**                                                                       **)
(** Verify each SHA-512 round constant (K table, Section 4.2.3) and      **)
(** initial hash value (IV, Section 5.3.5) against the specification.     **)
(** SHA-256 already verifies all 64 K values; we do the same for all 80. **)
(** -------------------------------------------------------------------- **)

(** [k_table] and [init_hash] agree with their lists index by index.  The
    checks below state [Seq.index k_table i == c] (and the same for
    [init_hash]) for each FIPS 180-4 constant.  They were [assert_norm] on
    [Seq.index] itself, but this module does not expose the implementation
    of [FStar.Seq], so the normaliser left [Seq.index] unreduced and Z3
    proved some by chance (F* survey 2026-12-16: Error 19 at the check of
    k_table index 12, "incomplete quantifiers"; Spec.SHA256 met the same on
    2026-12-15).  Now each constant is computed on the list by the
    normaliser and carried to the sequence by [lemma_seq_of_list_index];
    the statements are unchanged. *)
val k_table_at : i:nat{i < 80}
    -> Lemma (Seq.index k_table i == List.Tot.index k_table_list i)
let k_table_at i =
  assert_norm (List.Tot.length k_table_list = 80);
  FStar.Seq.Properties.lemma_seq_of_list_index k_table_list i

val init_hash_at : i:nat{i < 8}
    -> Lemma (Seq.length init_hash = 8 /\
              Seq.index init_hash i == List.Tot.index init_hash_list i)
let init_hash_at i =
  assert_norm (List.Tot.length init_hash_list = 8);
  FStar.Seq.Properties.lemma_seq_of_list_index init_hash_list i

(** IV verification -- FIPS 180-4, Section 5.3.5 *)
let _ = init_hash_at 0; assert_norm (List.Tot.index init_hash_list 0 == 0x6a09e667f3bcc908uL);
        assert (Seq.index init_hash 0 == 0x6a09e667f3bcc908uL)
let _ = init_hash_at 1; assert_norm (List.Tot.index init_hash_list 1 == 0xbb67ae8584caa73buL);
        assert (Seq.index init_hash 1 == 0xbb67ae8584caa73buL)
let _ = init_hash_at 2; assert_norm (List.Tot.index init_hash_list 2 == 0x3c6ef372fe94f82buL);
        assert (Seq.index init_hash 2 == 0x3c6ef372fe94f82buL)
let _ = init_hash_at 3; assert_norm (List.Tot.index init_hash_list 3 == 0xa54ff53a5f1d36f1uL);
        assert (Seq.index init_hash 3 == 0xa54ff53a5f1d36f1uL)
let _ = init_hash_at 4; assert_norm (List.Tot.index init_hash_list 4 == 0x510e527fade682d1uL);
        assert (Seq.index init_hash 4 == 0x510e527fade682d1uL)
let _ = init_hash_at 5; assert_norm (List.Tot.index init_hash_list 5 == 0x9b05688c2b3e6c1fuL);
        assert (Seq.index init_hash 5 == 0x9b05688c2b3e6c1fuL)
let _ = init_hash_at 6; assert_norm (List.Tot.index init_hash_list 6 == 0x1f83d9abfb41bd6buL);
        assert (Seq.index init_hash 6 == 0x1f83d9abfb41bd6buL)
let _ = init_hash_at 7; assert_norm (List.Tot.index init_hash_list 7 == 0x5be0cd19137e2179uL);
        assert (Seq.index init_hash 7 == 0x5be0cd19137e2179uL)

(** K table verification -- FIPS 180-4, Section 4.2.3 (all 80 constants) *)
let _ = k_table_at 0; assert_norm (List.Tot.index k_table_list 0 == 0x428a2f98d728ae22uL);
        assert (Seq.index k_table 0 == 0x428a2f98d728ae22uL)
let _ = k_table_at 1; assert_norm (List.Tot.index k_table_list 1 == 0x7137449123ef65cduL);
        assert (Seq.index k_table 1 == 0x7137449123ef65cduL)
let _ = k_table_at 2; assert_norm (List.Tot.index k_table_list 2 == 0xb5c0fbcfec4d3b2fuL);
        assert (Seq.index k_table 2 == 0xb5c0fbcfec4d3b2fuL)
let _ = k_table_at 3; assert_norm (List.Tot.index k_table_list 3 == 0xe9b5dba58189dbbcuL);
        assert (Seq.index k_table 3 == 0xe9b5dba58189dbbcuL)
let _ = k_table_at 4; assert_norm (List.Tot.index k_table_list 4 == 0x3956c25bf348b538uL);
        assert (Seq.index k_table 4 == 0x3956c25bf348b538uL)
let _ = k_table_at 5; assert_norm (List.Tot.index k_table_list 5 == 0x59f111f1b605d019uL);
        assert (Seq.index k_table 5 == 0x59f111f1b605d019uL)
let _ = k_table_at 6; assert_norm (List.Tot.index k_table_list 6 == 0x923f82a4af194f9buL);
        assert (Seq.index k_table 6 == 0x923f82a4af194f9buL)
let _ = k_table_at 7; assert_norm (List.Tot.index k_table_list 7 == 0xab1c5ed5da6d8118uL);
        assert (Seq.index k_table 7 == 0xab1c5ed5da6d8118uL)
let _ = k_table_at 8; assert_norm (List.Tot.index k_table_list 8 == 0xd807aa98a3030242uL);
        assert (Seq.index k_table 8 == 0xd807aa98a3030242uL)
let _ = k_table_at 9; assert_norm (List.Tot.index k_table_list 9 == 0x12835b0145706fbeuL);
        assert (Seq.index k_table 9 == 0x12835b0145706fbeuL)
let _ = k_table_at 10; assert_norm (List.Tot.index k_table_list 10 == 0x243185be4ee4b28cuL);
        assert (Seq.index k_table 10 == 0x243185be4ee4b28cuL)
let _ = k_table_at 11; assert_norm (List.Tot.index k_table_list 11 == 0x550c7dc3d5ffb4e2uL);
        assert (Seq.index k_table 11 == 0x550c7dc3d5ffb4e2uL)
let _ = k_table_at 12; assert_norm (List.Tot.index k_table_list 12 == 0x72be5d74f27b896fuL);
        assert (Seq.index k_table 12 == 0x72be5d74f27b896fuL)
let _ = k_table_at 13; assert_norm (List.Tot.index k_table_list 13 == 0x80deb1fe3b1696b1uL);
        assert (Seq.index k_table 13 == 0x80deb1fe3b1696b1uL)
let _ = k_table_at 14; assert_norm (List.Tot.index k_table_list 14 == 0x9bdc06a725c71235uL);
        assert (Seq.index k_table 14 == 0x9bdc06a725c71235uL)
let _ = k_table_at 15; assert_norm (List.Tot.index k_table_list 15 == 0xc19bf174cf692694uL);
        assert (Seq.index k_table 15 == 0xc19bf174cf692694uL)

let _ = k_table_at 16; assert_norm (List.Tot.index k_table_list 16 == 0xe49b69c19ef14ad2uL);
        assert (Seq.index k_table 16 == 0xe49b69c19ef14ad2uL)
let _ = k_table_at 17; assert_norm (List.Tot.index k_table_list 17 == 0xefbe4786384f25e3uL);
        assert (Seq.index k_table 17 == 0xefbe4786384f25e3uL)
let _ = k_table_at 18; assert_norm (List.Tot.index k_table_list 18 == 0x0fc19dc68b8cd5b5uL);
        assert (Seq.index k_table 18 == 0x0fc19dc68b8cd5b5uL)
let _ = k_table_at 19; assert_norm (List.Tot.index k_table_list 19 == 0x240ca1cc77ac9c65uL);
        assert (Seq.index k_table 19 == 0x240ca1cc77ac9c65uL)
let _ = k_table_at 20; assert_norm (List.Tot.index k_table_list 20 == 0x2de92c6f592b0275uL);
        assert (Seq.index k_table 20 == 0x2de92c6f592b0275uL)
let _ = k_table_at 21; assert_norm (List.Tot.index k_table_list 21 == 0x4a7484aa6ea6e483uL);
        assert (Seq.index k_table 21 == 0x4a7484aa6ea6e483uL)
let _ = k_table_at 22; assert_norm (List.Tot.index k_table_list 22 == 0x5cb0a9dcbd41fbd4uL);
        assert (Seq.index k_table 22 == 0x5cb0a9dcbd41fbd4uL)
let _ = k_table_at 23; assert_norm (List.Tot.index k_table_list 23 == 0x76f988da831153b5uL);
        assert (Seq.index k_table 23 == 0x76f988da831153b5uL)
let _ = k_table_at 24; assert_norm (List.Tot.index k_table_list 24 == 0x983e5152ee66dfabuL);
        assert (Seq.index k_table 24 == 0x983e5152ee66dfabuL)
let _ = k_table_at 25; assert_norm (List.Tot.index k_table_list 25 == 0xa831c66d2db43210uL);
        assert (Seq.index k_table 25 == 0xa831c66d2db43210uL)
let _ = k_table_at 26; assert_norm (List.Tot.index k_table_list 26 == 0xb00327c898fb213fuL);
        assert (Seq.index k_table 26 == 0xb00327c898fb213fuL)
let _ = k_table_at 27; assert_norm (List.Tot.index k_table_list 27 == 0xbf597fc7beef0ee4uL);
        assert (Seq.index k_table 27 == 0xbf597fc7beef0ee4uL)
let _ = k_table_at 28; assert_norm (List.Tot.index k_table_list 28 == 0xc6e00bf33da88fc2uL);
        assert (Seq.index k_table 28 == 0xc6e00bf33da88fc2uL)
let _ = k_table_at 29; assert_norm (List.Tot.index k_table_list 29 == 0xd5a79147930aa725uL);
        assert (Seq.index k_table 29 == 0xd5a79147930aa725uL)
let _ = k_table_at 30; assert_norm (List.Tot.index k_table_list 30 == 0x06ca6351e003826fuL);
        assert (Seq.index k_table 30 == 0x06ca6351e003826fuL)
let _ = k_table_at 31; assert_norm (List.Tot.index k_table_list 31 == 0x142929670a0e6e70uL);
        assert (Seq.index k_table 31 == 0x142929670a0e6e70uL)

let _ = k_table_at 32; assert_norm (List.Tot.index k_table_list 32 == 0x27b70a8546d22ffcuL);
        assert (Seq.index k_table 32 == 0x27b70a8546d22ffcuL)
let _ = k_table_at 33; assert_norm (List.Tot.index k_table_list 33 == 0x2e1b21385c26c926uL);
        assert (Seq.index k_table 33 == 0x2e1b21385c26c926uL)
let _ = k_table_at 34; assert_norm (List.Tot.index k_table_list 34 == 0x4d2c6dfc5ac42aeduL);
        assert (Seq.index k_table 34 == 0x4d2c6dfc5ac42aeduL)
let _ = k_table_at 35; assert_norm (List.Tot.index k_table_list 35 == 0x53380d139d95b3dfuL);
        assert (Seq.index k_table 35 == 0x53380d139d95b3dfuL)
let _ = k_table_at 36; assert_norm (List.Tot.index k_table_list 36 == 0x650a73548baf63deuL);
        assert (Seq.index k_table 36 == 0x650a73548baf63deuL)
let _ = k_table_at 37; assert_norm (List.Tot.index k_table_list 37 == 0x766a0abb3c77b2a8uL);
        assert (Seq.index k_table 37 == 0x766a0abb3c77b2a8uL)
let _ = k_table_at 38; assert_norm (List.Tot.index k_table_list 38 == 0x81c2c92e47edaee6uL);
        assert (Seq.index k_table 38 == 0x81c2c92e47edaee6uL)
let _ = k_table_at 39; assert_norm (List.Tot.index k_table_list 39 == 0x92722c851482353buL);
        assert (Seq.index k_table 39 == 0x92722c851482353buL)
let _ = k_table_at 40; assert_norm (List.Tot.index k_table_list 40 == 0xa2bfe8a14cf10364uL);
        assert (Seq.index k_table 40 == 0xa2bfe8a14cf10364uL)
let _ = k_table_at 41; assert_norm (List.Tot.index k_table_list 41 == 0xa81a664bbc423001uL);
        assert (Seq.index k_table 41 == 0xa81a664bbc423001uL)
let _ = k_table_at 42; assert_norm (List.Tot.index k_table_list 42 == 0xc24b8b70d0f89791uL);
        assert (Seq.index k_table 42 == 0xc24b8b70d0f89791uL)
let _ = k_table_at 43; assert_norm (List.Tot.index k_table_list 43 == 0xc76c51a30654be30uL);
        assert (Seq.index k_table 43 == 0xc76c51a30654be30uL)
let _ = k_table_at 44; assert_norm (List.Tot.index k_table_list 44 == 0xd192e819d6ef5218uL);
        assert (Seq.index k_table 44 == 0xd192e819d6ef5218uL)
let _ = k_table_at 45; assert_norm (List.Tot.index k_table_list 45 == 0xd69906245565a910uL);
        assert (Seq.index k_table 45 == 0xd69906245565a910uL)
let _ = k_table_at 46; assert_norm (List.Tot.index k_table_list 46 == 0xf40e35855771202auL);
        assert (Seq.index k_table 46 == 0xf40e35855771202auL)
let _ = k_table_at 47; assert_norm (List.Tot.index k_table_list 47 == 0x106aa07032bbd1b8uL);
        assert (Seq.index k_table 47 == 0x106aa07032bbd1b8uL)

let _ = k_table_at 48; assert_norm (List.Tot.index k_table_list 48 == 0x19a4c116b8d2d0c8uL);
        assert (Seq.index k_table 48 == 0x19a4c116b8d2d0c8uL)
let _ = k_table_at 49; assert_norm (List.Tot.index k_table_list 49 == 0x1e376c085141ab53uL);
        assert (Seq.index k_table 49 == 0x1e376c085141ab53uL)
let _ = k_table_at 50; assert_norm (List.Tot.index k_table_list 50 == 0x2748774cdf8eeb99uL);
        assert (Seq.index k_table 50 == 0x2748774cdf8eeb99uL)
let _ = k_table_at 51; assert_norm (List.Tot.index k_table_list 51 == 0x34b0bcb5e19b48a8uL);
        assert (Seq.index k_table 51 == 0x34b0bcb5e19b48a8uL)
let _ = k_table_at 52; assert_norm (List.Tot.index k_table_list 52 == 0x391c0cb3c5c95a63uL);
        assert (Seq.index k_table 52 == 0x391c0cb3c5c95a63uL)
let _ = k_table_at 53; assert_norm (List.Tot.index k_table_list 53 == 0x4ed8aa4ae3418acbuL);
        assert (Seq.index k_table 53 == 0x4ed8aa4ae3418acbuL)
let _ = k_table_at 54; assert_norm (List.Tot.index k_table_list 54 == 0x5b9cca4f7763e373uL);
        assert (Seq.index k_table 54 == 0x5b9cca4f7763e373uL)
let _ = k_table_at 55; assert_norm (List.Tot.index k_table_list 55 == 0x682e6ff3d6b2b8a3uL);
        assert (Seq.index k_table 55 == 0x682e6ff3d6b2b8a3uL)
let _ = k_table_at 56; assert_norm (List.Tot.index k_table_list 56 == 0x748f82ee5defb2fcuL);
        assert (Seq.index k_table 56 == 0x748f82ee5defb2fcuL)
let _ = k_table_at 57; assert_norm (List.Tot.index k_table_list 57 == 0x78a5636f43172f60uL);
        assert (Seq.index k_table 57 == 0x78a5636f43172f60uL)
let _ = k_table_at 58; assert_norm (List.Tot.index k_table_list 58 == 0x84c87814a1f0ab72uL);
        assert (Seq.index k_table 58 == 0x84c87814a1f0ab72uL)
let _ = k_table_at 59; assert_norm (List.Tot.index k_table_list 59 == 0x8cc702081a6439ecuL);
        assert (Seq.index k_table 59 == 0x8cc702081a6439ecuL)
let _ = k_table_at 60; assert_norm (List.Tot.index k_table_list 60 == 0x90befffa23631e28uL);
        assert (Seq.index k_table 60 == 0x90befffa23631e28uL)
let _ = k_table_at 61; assert_norm (List.Tot.index k_table_list 61 == 0xa4506cebde82bde9uL);
        assert (Seq.index k_table 61 == 0xa4506cebde82bde9uL)
let _ = k_table_at 62; assert_norm (List.Tot.index k_table_list 62 == 0xbef9a3f7b2c67915uL);
        assert (Seq.index k_table 62 == 0xbef9a3f7b2c67915uL)
let _ = k_table_at 63; assert_norm (List.Tot.index k_table_list 63 == 0xc67178f2e372532buL);
        assert (Seq.index k_table 63 == 0xc67178f2e372532buL)

let _ = k_table_at 64; assert_norm (List.Tot.index k_table_list 64 == 0xca273eceea26619cuL);
        assert (Seq.index k_table 64 == 0xca273eceea26619cuL)
let _ = k_table_at 65; assert_norm (List.Tot.index k_table_list 65 == 0xd186b8c721c0c207uL);
        assert (Seq.index k_table 65 == 0xd186b8c721c0c207uL)
let _ = k_table_at 66; assert_norm (List.Tot.index k_table_list 66 == 0xeada7dd6cde0eb1euL);
        assert (Seq.index k_table 66 == 0xeada7dd6cde0eb1euL)
let _ = k_table_at 67; assert_norm (List.Tot.index k_table_list 67 == 0xf57d4f7fee6ed178uL);
        assert (Seq.index k_table 67 == 0xf57d4f7fee6ed178uL)
let _ = k_table_at 68; assert_norm (List.Tot.index k_table_list 68 == 0x06f067aa72176fbauL);
        assert (Seq.index k_table 68 == 0x06f067aa72176fbauL)
let _ = k_table_at 69; assert_norm (List.Tot.index k_table_list 69 == 0x0a637dc5a2c898a6uL);
        assert (Seq.index k_table 69 == 0x0a637dc5a2c898a6uL)
let _ = k_table_at 70; assert_norm (List.Tot.index k_table_list 70 == 0x113f9804bef90daeuL);
        assert (Seq.index k_table 70 == 0x113f9804bef90daeuL)
let _ = k_table_at 71; assert_norm (List.Tot.index k_table_list 71 == 0x1b710b35131c471buL);
        assert (Seq.index k_table 71 == 0x1b710b35131c471buL)
let _ = k_table_at 72; assert_norm (List.Tot.index k_table_list 72 == 0x28db77f523047d84uL);
        assert (Seq.index k_table 72 == 0x28db77f523047d84uL)
let _ = k_table_at 73; assert_norm (List.Tot.index k_table_list 73 == 0x32caab7b40c72493uL);
        assert (Seq.index k_table 73 == 0x32caab7b40c72493uL)
let _ = k_table_at 74; assert_norm (List.Tot.index k_table_list 74 == 0x3c9ebe0a15c9bebcuL);
        assert (Seq.index k_table 74 == 0x3c9ebe0a15c9bebcuL)
let _ = k_table_at 75; assert_norm (List.Tot.index k_table_list 75 == 0x431d67c49c100d4cuL);
        assert (Seq.index k_table 75 == 0x431d67c49c100d4cuL)
let _ = k_table_at 76; assert_norm (List.Tot.index k_table_list 76 == 0x4cc5d4becb3e42b6uL);
        assert (Seq.index k_table 76 == 0x4cc5d4becb3e42b6uL)
let _ = k_table_at 77; assert_norm (List.Tot.index k_table_list 77 == 0x597f299cfc657e2auL);
        assert (Seq.index k_table 77 == 0x597f299cfc657e2auL)
let _ = k_table_at 78; assert_norm (List.Tot.index k_table_list 78 == 0x5fcb6fab3ad6faecuL);
        assert (Seq.index k_table 78 == 0x5fcb6fab3ad6faecuL)
let _ = k_table_at 79; assert_norm (List.Tot.index k_table_list 79 == 0x6c44198c4a475817uL);
        assert (Seq.index k_table 79 == 0x6c44198c4a475817uL)

(* The FIPS 180-2 known-answer tests are in Spec.SHA512KAT (moved 2026-12-16). *)

(** -------------------------------------------------------------------- **)
(** M6.3.3 -- Equivalence lemmas for round-state transitions             **)
(** -------------------------------------------------------------------- **)

(** Lemma 1: Round-step output is a valid 8-word state.
    hash_state = s:seq UInt64.t{Seq.length s = 8}, so the length
    constraint is guaranteed by the return type of round_step. *)
val round_step_state_bounded : wv:hash_state
    -> t:nat{t < 80}
    -> w:seq UInt64.t{Seq.length w = 80}
    -> Lemma (Seq.length (round_step wv t w) = 8)
let round_step_state_bounded wv t w = ()

(** Lemma 1b: Each element of the post-round state is 64-bit bounded.
    Follows directly from UInt64.v returning nat{n < pow2 64} by the
    machine-integer refinement type. *)
val round_step_words_64bit : wv:hash_state
    -> t:nat{t < 80}
    -> w:seq UInt64.t{Seq.length w = 80}
    -> (i:nat{i < 8})
    -> Lemma (UInt64.v (Seq.index (round_step wv t w) i) < pow2 64)
#push-options "--z3rlimit 10000"
let round_step_words_64bit wv t w i =
  (* Seq.index of hash_state returns UInt64.t.  UInt64.v has return type
     uint_t 64 = n':nat{n' < pow2 64} by definition.  Z3 closes this goal
     via the uint_t refinement axiom. *)
  ()
#pop-options

(** Lemma 2a: Schedule words for t = 0..15 are the direct big-endian
    parse of the input block's 8-byte fields.
    W[t] = be_bytes_to_uint64(block, 8*t)  for t in [0, 16). *)
(* Extending a schedule prefix keeps its earlier words: one word, two, four,
   and each 16-word chunk (the proof of Spec.SHA256, 2026-12-15).  Every
   step is a non-recursive definition, so no fuel is needed; the previous
   proof carried the index through all 64 snoc steps at fuel 4 and did not
   finish (F* survey 2026-12-16: four queries cancelled at 120 s).
   No query splitting (the gate's 2026-12-18 stall, HANDOFF section 3 item 0):
   with "--split_queries always" the one query that never returned was the
   wildcard case of initial_schedule_prefix_index below (its last query,
   found with --log_queries and replayed alone in z3-4.13.3: no result in
   240 s; the same contradiction in a lemma of its own did not finish
   either).  With "--split_queries no" every query of this region passes
   (whole module: 201 queries, none failed, 356 s).  Spec.SHA256 never
   split here.  No statement or assumption changed. *)
#push-options "--fuel 0 --ifuel 1 --split_queries no"
val extend_schedule_prefix_keeps : prefix:seq UInt64.t
    -> t:nat{16 <= t /\ t < 80 /\ Seq.length prefix = t}
    -> i:nat{i < t}
    -> Lemma (Seq.index (extend_schedule_prefix prefix t) i == Seq.index prefix i)
let extend_schedule_prefix_keeps prefix t i =
  Seq.lemma_index_app1 prefix (Seq.create 1 (next_schedule_word prefix t)) i

val extend_schedule_prefix2_keeps : prefix:seq UInt64.t
    -> t:nat{16 <= t /\ t <= 78 /\ Seq.length prefix = t}
    -> i:nat{i < t}
    -> Lemma (Seq.index (extend_schedule_prefix2 prefix t) i == Seq.index prefix i)
let extend_schedule_prefix2_keeps prefix t i =
  let p1 = extend_schedule_prefix prefix t in
  extend_schedule_prefix_keeps prefix t i;
  extend_schedule_prefix_keeps p1 (t + 1) i

val extend_schedule_prefix4_keeps : prefix:seq UInt64.t
    -> t:nat{16 <= t /\ t <= 76 /\ Seq.length prefix = t}
    -> i:nat{i < t}
    -> Lemma (Seq.index (extend_schedule_prefix4 prefix t) i == Seq.index prefix i)
let extend_schedule_prefix4_keeps prefix t i =
  let p2 = extend_schedule_prefix2 prefix t in
  extend_schedule_prefix2_keeps prefix t i;
  extend_schedule_prefix2_keeps p2 (t + 2) i

val schedule_prefix32_keeps : prefix:seq UInt64.t{Seq.length prefix = 16}
    -> i:nat{i < 16}
    -> Lemma (Seq.index (schedule_prefix32 prefix) i == Seq.index prefix i)
let schedule_prefix32_keeps prefix i =
  let p4 = extend_schedule_prefix4 prefix 16 in
  let p8 = extend_schedule_prefix4 p4 20 in
  let p12 = extend_schedule_prefix4 p8 24 in
  extend_schedule_prefix4_keeps prefix 16 i;
  extend_schedule_prefix4_keeps p4 20 i;
  extend_schedule_prefix4_keeps p8 24 i;
  extend_schedule_prefix4_keeps p12 28 i

val schedule_prefix48_keeps : prefix:seq UInt64.t{Seq.length prefix = 32}
    -> i:nat{i < 32}
    -> Lemma (Seq.index (schedule_prefix48 prefix) i == Seq.index prefix i)
let schedule_prefix48_keeps prefix i =
  let p4 = extend_schedule_prefix4 prefix 32 in
  let p8 = extend_schedule_prefix4 p4 36 in
  let p12 = extend_schedule_prefix4 p8 40 in
  extend_schedule_prefix4_keeps prefix 32 i;
  extend_schedule_prefix4_keeps p4 36 i;
  extend_schedule_prefix4_keeps p8 40 i;
  extend_schedule_prefix4_keeps p12 44 i

val schedule_prefix64_keeps : prefix:seq UInt64.t{Seq.length prefix = 48}
    -> i:nat{i < 48}
    -> Lemma (Seq.index (schedule_prefix64 prefix) i == Seq.index prefix i)
let schedule_prefix64_keeps prefix i =
  let p4 = extend_schedule_prefix4 prefix 48 in
  let p8 = extend_schedule_prefix4 p4 52 in
  let p12 = extend_schedule_prefix4 p8 56 in
  extend_schedule_prefix4_keeps prefix 48 i;
  extend_schedule_prefix4_keeps p4 52 i;
  extend_schedule_prefix4_keeps p8 56 i;
  extend_schedule_prefix4_keeps p12 60 i

val schedule_prefix80_keeps : prefix:seq UInt64.t{Seq.length prefix = 64}
    -> i:nat{i < 64}
    -> Lemma (Seq.index (schedule_prefix80 prefix) i == Seq.index prefix i)
let schedule_prefix80_keeps prefix i =
  let p4 = extend_schedule_prefix4 prefix 64 in
  let p8 = extend_schedule_prefix4 p4 68 in
  let p12 = extend_schedule_prefix4 p8 72 in
  extend_schedule_prefix4_keeps prefix 64 i;
  extend_schedule_prefix4_keeps p4 68 i;
  extend_schedule_prefix4_keeps p8 72 i;
  extend_schedule_prefix4_keeps p12 76 i

(* The initial prefix at index t, one case per index: each List.Tot.index of
   the concrete list is reduced by the normaliser, not by SMT fuel. *)
val initial_schedule_prefix_index : block:seq UInt8.t{Seq.length block = block_size}
    -> t:nat{t < 16}
    -> Lemma (Seq.index (initial_schedule_prefix block) t == be_bytes_to_uint64 block (8 * t))
let initial_schedule_prefix_index block t =
  let l = [
    be_bytes_to_uint64 block 0;
    be_bytes_to_uint64 block 8;
    be_bytes_to_uint64 block 16;
    be_bytes_to_uint64 block 24;
    be_bytes_to_uint64 block 32;
    be_bytes_to_uint64 block 40;
    be_bytes_to_uint64 block 48;
    be_bytes_to_uint64 block 56;
    be_bytes_to_uint64 block 64;
    be_bytes_to_uint64 block 72;
    be_bytes_to_uint64 block 80;
    be_bytes_to_uint64 block 88;
    be_bytes_to_uint64 block 96;
    be_bytes_to_uint64 block 104;
    be_bytes_to_uint64 block 112;
    be_bytes_to_uint64 block 120
  ] in
  assert_norm (List.Tot.length l = 16);
  assert (initial_schedule_prefix block == Seq.seq_of_list l);
  FStar.Seq.Properties.lemma_seq_of_list_index l t;
  match t with
  | 0 -> assert_norm (List.Tot.index l 0 == be_bytes_to_uint64 block 0)
  | 1 -> assert_norm (List.Tot.index l 1 == be_bytes_to_uint64 block 8)
  | 2 -> assert_norm (List.Tot.index l 2 == be_bytes_to_uint64 block 16)
  | 3 -> assert_norm (List.Tot.index l 3 == be_bytes_to_uint64 block 24)
  | 4 -> assert_norm (List.Tot.index l 4 == be_bytes_to_uint64 block 32)
  | 5 -> assert_norm (List.Tot.index l 5 == be_bytes_to_uint64 block 40)
  | 6 -> assert_norm (List.Tot.index l 6 == be_bytes_to_uint64 block 48)
  | 7 -> assert_norm (List.Tot.index l 7 == be_bytes_to_uint64 block 56)
  | 8 -> assert_norm (List.Tot.index l 8 == be_bytes_to_uint64 block 64)
  | 9 -> assert_norm (List.Tot.index l 9 == be_bytes_to_uint64 block 72)
  | 10 -> assert_norm (List.Tot.index l 10 == be_bytes_to_uint64 block 80)
  | 11 -> assert_norm (List.Tot.index l 11 == be_bytes_to_uint64 block 88)
  | 12 -> assert_norm (List.Tot.index l 12 == be_bytes_to_uint64 block 96)
  | 13 -> assert_norm (List.Tot.index l 13 == be_bytes_to_uint64 block 104)
  | 14 -> assert_norm (List.Tot.index l 14 == be_bytes_to_uint64 block 112)
  | 15 -> assert_norm (List.Tot.index l 15 == be_bytes_to_uint64 block 120)
  | _ -> ()

val schedule_low_words_spec : block:seq UInt8.t{Seq.length block = block_size}
    -> t:nat{t < 16}
    -> Lemma (Seq.index (schedule block) t = be_bytes_to_uint64 block (8 * t))
let schedule_low_words_spec block t =
  let p16 = initial_schedule_prefix block in
  let p32 = schedule_prefix32 p16 in
  let p48 = schedule_prefix48 p32 in
  let p64 = schedule_prefix64 p48 in
  schedule_prefix80_keeps p64 t;
  schedule_prefix64_keeps p48 t;
  schedule_prefix48_keeps p32 t;
  schedule_prefix32_keeps p16 t;
  initial_schedule_prefix_index block t
#pop-options

(** Recursive schedule prefix builder: extend from 16 words to n words,
    one word at a time.  Used for inductive proof of schedule_high_words_spec. *)
let rec build_schedule_prefix
    (p : seq UInt64.t{Seq.length p >= 16})
    (n : nat{Seq.length p <= n /\ n <= 80})
    : Tot (s:seq UInt64.t{Seq.length s = n}) (decreases (n - Seq.length p)) =
  if Seq.length p = n then p
  else
    let t = Seq.length p in
    let p' = extend_schedule_prefix p t in
    build_schedule_prefix p' n

(** Key lemma: build_schedule_prefix preserves all indices below the
    current prefix length.  Proved by induction on the gap. *)
val build_prefix_preserves_index :
    p:seq UInt64.t{Seq.length p >= 16}
  -> n:nat{Seq.length p <= n /\ n <= 80}
  -> i:nat{i < Seq.length p}
  -> Lemma (ensures Seq.index (build_schedule_prefix p n) i == Seq.index p i)
           (decreases (n - Seq.length p))
#push-options "--z3rlimit 10000"
let rec build_prefix_preserves_index p n i =
  if Seq.length p = n then ()
  else begin
    let t = Seq.length p in
    let p' = extend_schedule_prefix p t in
    (* extend_schedule_prefix = Seq.snoc p (next_schedule_word p t).
       For i < Seq.length p = t, Seq.index (Seq.snoc p _) i = Seq.index p i. *)
    assert (Seq.index p' i == Seq.index p i);
    build_prefix_preserves_index p' n i
  end
#pop-options

(** Corollary: for m <= n, elements below m are the same in both prefixes. *)
val build_prefix_monotone :
    p:seq UInt64.t{Seq.length p >= 16}
  -> m:nat{Seq.length p <= m /\ m <= 80}
  -> n:nat{m <= n /\ n <= 80}
  -> i:nat{i < m}
  -> Lemma (ensures Seq.index (build_schedule_prefix p n) i ==
                    Seq.index (build_schedule_prefix p m) i)
           (decreases (m - Seq.length p))
#push-options "--z3rlimit 10000"
let rec build_prefix_monotone p m n i =
  if Seq.length p = m then
    (* build_schedule_prefix p m = p, and i < m = Seq.length p *)
    build_prefix_preserves_index p n i
  else begin
    let t = Seq.length p in
    let p' = extend_schedule_prefix p t in
    build_prefix_monotone p' m n i
  end
#pop-options

(** Key lemma: the element at position t in build_schedule_prefix equals
    next_schedule_word applied to the prefix of length t.
    When build_schedule_prefix extends past t, it first sets index t to
    next_schedule_word, then further extensions preserve it. *)
val build_prefix_index_at_step :
    p:seq UInt64.t{Seq.length p >= 16}
  -> n:nat{Seq.length p <= n /\ n <= 80}
  -> t:nat{16 <= t /\ t < n /\ Seq.length p <= t}
  -> Lemma (ensures (
       let full = build_schedule_prefix p n in
       let prefix_t = build_schedule_prefix p t in
       Seq.index full t == next_schedule_word prefix_t t
     ))
     (decreases (n - Seq.length p))
#push-options "--z3rlimit 10000"
let rec build_prefix_index_at_step p n t =
  if Seq.length p = t then begin
    (* p has length t; next step adds next_schedule_word p t at index t *)
    let p' = extend_schedule_prefix p t in
    assert (Seq.index p' t == next_schedule_word p t);
    (* build_schedule_prefix p n = build_schedule_prefix p' n,
       and index t is preserved through further extensions *)
    build_prefix_preserves_index p' n t;
    (* build_schedule_prefix p t = p since Seq.length p = t *)
    assert (build_schedule_prefix p t == p)
  end else begin
    (* Seq.length p < t; extend one step and recurse *)
    let p' = extend_schedule_prefix p (Seq.length p) in
    build_prefix_index_at_step p' n t
  end
#pop-options

(** The full schedule equals build_schedule_prefix applied to the initial 16 words.
    Both compute the same sequence of extend_schedule_prefix calls in the same order
    (16->17->...->79).  With sufficient fuel F* normalises both to the same term. *)
val schedule_eq_build :
    block:seq UInt8.t{Seq.length block = block_size}
  -> Lemma (schedule block == build_schedule_prefix (initial_schedule_prefix block) 80)
#push-options "--z3rlimit 100000 --fuel 100 --ifuel 0"
let schedule_eq_build block = ()
#pop-options

(** Lemma 2b: Schedule words for t = 16..79 satisfy the recursive expansion
    formula from FIPS 180-4 Section 6.4.2:
    W[t] = sigma1(W[t-2]) + W[t-7] + sigma0(W[t-15]) + W[t-16]    (mod 2^64) *)
val schedule_high_words_spec : block:seq UInt8.t{Seq.length block = block_size}
    -> t:nat{16 <= t /\ t < 80}
    -> Lemma (
         let w = schedule block in
         Seq.index w t ==
           UInt64.add_mod
             (UInt64.add_mod (ssig1 (Seq.index w (t - 2))) (Seq.index w (t - 7)))
             (UInt64.add_mod (ssig0 (Seq.index w (t - 15))) (Seq.index w (t - 16)))
       )
#push-options "--z3rlimit 80000 --fuel 80 --ifuel 0"
let schedule_high_words_spec block t =
  let p16 = initial_schedule_prefix block in
  let w = schedule block in
  (* Step 1: schedule block == build_schedule_prefix p16 80 *)
  schedule_eq_build block;
  let built = build_schedule_prefix p16 80 in
  assert (w == built);
  (* Step 2: index t of built equals next_schedule_word (prefix of length t) t *)
  build_prefix_index_at_step p16 80 t;
  let prefix_t = build_schedule_prefix p16 t in
  assert (Seq.index built t == next_schedule_word prefix_t t);
  (* Step 3: next_schedule_word uses indices t-2, t-7, t-15, t-16 from prefix_t.
     These agree with the same indices in w by build_prefix_monotone. *)
  schedule_index_bounds prefix_t t;
  build_prefix_monotone p16 t 80 (t - 2);
  build_prefix_monotone p16 t 80 (t - 7);
  build_prefix_monotone p16 t 80 (t - 15);
  build_prefix_monotone p16 t 80 (t - 16);
  (* Now Seq.index prefix_t (t-k) == Seq.index w (t-k) for k in {2,7,15,16} *)
  assert (Seq.index prefix_t (t - 2) == Seq.index w (t - 2));
  assert (Seq.index prefix_t (t - 7) == Seq.index w (t - 7));
  assert (Seq.index prefix_t (t - 15) == Seq.index w (t - 15));
  assert (Seq.index prefix_t (t - 16) == Seq.index w (t - 16))
  (* Step 4: by definition, next_schedule_word prefix_t t =
     add_mod (add_mod (ssig1 w[t-2]) w[t-7]) (add_mod (ssig0 w[t-15]) w[t-16])
     which is exactly the goal. *)
#pop-options

(** Helper for Lemma 3, over any two states: index i of the fold-back is
    the sum of the two words at i.  Stated on abstract h and wv, so no query
    unfolds the rounds or the message schedule (the method of Spec.SHA256;
    F* survey 2026-12-16: the previous proof, over the concrete rounds,
    was cancelled at 120 s). *)
private val compress_foldback_index : h:hash_state -> wv:hash_state -> (i:nat{i < 8})
    -> Lemma (Seq.index (compress_foldback h wv) i ==
              UInt64.add_mod (Seq.index h i) (Seq.index wv i))
#push-options "--fuel 0 --ifuel 1"
let compress_foldback_index h wv i =
  let l = [UInt64.add_mod (Seq.index h 0) (Seq.index wv 0);
           UInt64.add_mod (Seq.index h 1) (Seq.index wv 1);
           UInt64.add_mod (Seq.index h 2) (Seq.index wv 2);
           UInt64.add_mod (Seq.index h 3) (Seq.index wv 3);
           UInt64.add_mod (Seq.index h 4) (Seq.index wv 4);
           UInt64.add_mod (Seq.index h 5) (Seq.index wv 5);
           UInt64.add_mod (Seq.index h 6) (Seq.index wv 6);
           UInt64.add_mod (Seq.index h 7) (Seq.index wv 7)] in
  assert_norm (List.Tot.length l = 8);
  assert (compress_foldback h wv == Seq.seq_of_list l);
  FStar.Seq.Properties.lemma_seq_of_list_index l i;
  (* one case per index, reduced by the normaliser *)
  match i with
  | 0 -> assert_norm (List.Tot.index l 0 == UInt64.add_mod (Seq.index h 0) (Seq.index wv 0))
  | 1 -> assert_norm (List.Tot.index l 1 == UInt64.add_mod (Seq.index h 1) (Seq.index wv 1))
  | 2 -> assert_norm (List.Tot.index l 2 == UInt64.add_mod (Seq.index h 2) (Seq.index wv 2))
  | 3 -> assert_norm (List.Tot.index l 3 == UInt64.add_mod (Seq.index h 3) (Seq.index wv 3))
  | 4 -> assert_norm (List.Tot.index l 4 == UInt64.add_mod (Seq.index h 4) (Seq.index wv 4))
  | 5 -> assert_norm (List.Tot.index l 5 == UInt64.add_mod (Seq.index h 5) (Seq.index wv 5))
  | 6 -> assert_norm (List.Tot.index l 6 == UInt64.add_mod (Seq.index h 6) (Seq.index wv 6))
  | 7 -> assert_norm (List.Tot.index l 7 == UInt64.add_mod (Seq.index h 7) (Seq.index wv 7))
  | _ -> ()
#pop-options

(** Lemma 3: The compression function output at each index equals
    initial-hash word + working-state word (mod 2^64).
    compress(h, block)[i] = h[i] + rounds(h, W)[i]  for each i < 8.
    compress_foldback computes add_mod component-wise. *)
val compress_is_foldback_of_rounds : h:hash_state
    -> block:seq UInt8.t{Seq.length block = block_size}
    -> (i:nat{i < 8})
    -> Lemma (
         let wv = rounds h (schedule block) in
         Seq.index (compress h block) i ==
         UInt64.add_mod (Seq.index h i) (Seq.index wv i)
       )
#push-options "--fuel 0 --ifuel 0"
let compress_is_foldback_of_rounds h block i =
  (* compress h block = compress_foldback h (rounds h (schedule block)) by
     definition; the helper gives index i of any fold-back. *)
  compress_foldback_index h (rounds h (schedule block)) i
#pop-options
