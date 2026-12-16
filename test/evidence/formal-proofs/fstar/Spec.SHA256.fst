(**
 * Spec.SHA256 -- Pure functional specification of SHA-256 (FIPS 180-4)
 *
 * This module provides a complete specification of the SHA-256 hash function
 * as defined in FIPS 180-4.  It mirrors the Haskell implementation in
 * src/UmbraVox/Crypto/SHA256.hs and states correctness lemmas.  The NIST
 * known-answer tests are in Spec.SHA256KAT.
 *
 * Reference: FIPS 180-4 Sections 4.1.2, 4.2.2, 5.1.1, 5.3.3, 6.2.2
 *)
module Spec.SHA256

#set-options "--z3rlimit 300 --fuel 4 --ifuel 2"

open FStar.Seq
open FStar.UInt8
open FStar.UInt32
open FStar.UInt64
open FStar.Mul

(** -------------------------------------------------------------------- **)
(** Constants                                                             **)
(** -------------------------------------------------------------------- **)

let block_size : nat = 64
let hash_size  : nat = 32
let num_rounds : nat = 64

(** FIPS 180-4, Section 5.3.3 -- Initial hash values.
    First 32 bits of the fractional parts of the square roots of the
    first 8 primes (2..19). *)
let h0_init : UInt32.t = 0x6a09e667ul
let h1_init : UInt32.t = 0xbb67ae85ul
let h2_init : UInt32.t = 0x3c6ef372ul
let h3_init : UInt32.t = 0xa54ff53aul
let h4_init : UInt32.t = 0x510e527ful
let h5_init : UInt32.t = 0x9b05688cul
let h6_init : UInt32.t = 0x1f83d9abul
let h7_init : UInt32.t = 0x5be0cd19ul

let init_hash_list = [h0_init; h1_init; h2_init; h3_init;
                   h4_init; h5_init; h6_init; h7_init]
let _ = assert_norm (List.Tot.length init_hash_list = 8)
let init_hash : seq UInt32.t = Seq.seq_of_list init_hash_list

(** FIPS 180-4, Section 4.2.2 -- Round constants.
    First 32 bits of the fractional parts of the cube roots of the
    first 64 primes (2..311). *)
let k_table_list = [
    0x428a2f98ul; 0x71374491ul; 0xb5c0fbcful; 0xe9b5dba5ul;
    0x3956c25bul; 0x59f111f1ul; 0x923f82a4ul; 0xab1c5ed5ul;
    0xd807aa98ul; 0x12835b01ul; 0x243185beul; 0x550c7dc3ul;
    0x72be5d74ul; 0x80deb1feul; 0x9bdc06a7ul; 0xc19bf174ul;
    0xe49b69c1ul; 0xefbe4786ul; 0x0fc19dc6ul; 0x240ca1ccul;
    0x2de92c6ful; 0x4a7484aaul; 0x5cb0a9dcul; 0x76f988daul;
    0x983e5152ul; 0xa831c66dul; 0xb00327c8ul; 0xbf597fc7ul;
    0xc6e00bf3ul; 0xd5a79147ul; 0x06ca6351ul; 0x14292967ul;
    0x27b70a85ul; 0x2e1b2138ul; 0x4d2c6dfcul; 0x53380d13ul;
    0x650a7354ul; 0x766a0abbul; 0x81c2c92eul; 0x92722c85ul;
    0xa2bfe8a1ul; 0xa81a664bul; 0xc24b8b70ul; 0xc76c51a3ul;
    0xd192e819ul; 0xd6990624ul; 0xf40e3585ul; 0x106aa070ul;
    0x19a4c116ul; 0x1e376c08ul; 0x2748774cul; 0x34b0bcb5ul;
    0x391c0cb3ul; 0x4ed8aa4aul; 0x5b9cca4ful; 0x682e6ff3ul;
    0x748f82eeul; 0x78a5636ful; 0x84c87814ul; 0x8cc70208ul;
    0x90befffaul; 0xa4506cebul; 0xbef9a3f7ul; 0xc67178f2ul
  ]
let _ = assert_norm (List.Tot.length k_table_list = 64)
let k_table : (s:seq UInt32.t{Seq.length s = 64}) =
  assert_norm (List.Tot.length k_table_list = 64);
  Seq.seq_of_list k_table_list

(** -------------------------------------------------------------------- **)
(** FIPS 180-4, Section 4.1.2 -- Logical functions                       **)
(** -------------------------------------------------------------------- **)

(** Ch(x, y, z) = (x AND y) XOR (NOT x AND z) *)
let ch (x y z : UInt32.t) : UInt32.t =
  UInt32.logxor (UInt32.logand x y)
                (UInt32.logand (UInt32.lognot x) z)

(** Maj(x, y, z) = (x AND y) XOR (x AND z) XOR (y AND z) *)
let maj (x y z : UInt32.t) : UInt32.t =
  UInt32.logxor (UInt32.logand x y)
    (UInt32.logxor (UInt32.logand x z)
                   (UInt32.logand y z))

(** ROTR^n(x) = (x >> n) OR (x << (32 - n)), the definition of FIPS 180-4
    Section 3.2, used by the Sigma functions below (2026-12-16; it replaced
    UInt32.rotate_right, which is the same function, proved below).  Why:
    UInt32.rotate_right does not reduce in the F* normaliser (it goes through
    FStar.UInt bit vectors), so assert_norm on a known-answer test fell to
    Z3 at every rotation; shifts and or are machine-integer primitives the
    normaliser evaluates. *)
(* Opaque to Z3, not to the normaliser: proofs see it only through
   rotr32_rotate_right, as they saw the rotation before. *)
[@@"opaque_to_smt"]
let rotr32 (x : UInt32.t) (n : UInt32.t{0 < UInt32.v n /\ UInt32.v n < 32}) : UInt32.t =
  UInt32.logor (UInt32.shift_right x n) (UInt32.shift_left x (UInt32.sub 32ul n))

(** rotr32 is UInt32.rotate_right: bit i of both sides is bit (i + 32 - n) % 32
    of x (the proof of Impl.SHA256.Core.rotr_eq). *)
val rotr32_rotate_right : x:UInt32.t -> n:UInt32.t{0 < UInt32.v n /\ UInt32.v n < 32}
  -> Lemma (rotr32 x n == UInt32.rotate_right x n)
#push-options "--fuel 1 --ifuel 1 --z3rlimit 100"
let rotr32_rotate_right x n =
  reveal_opaque (`%rotr32) rotr32;
  let a = UInt32.v x in
  let k = UInt32.v n in
  let lhs = FStar.UInt.logor #32 (FStar.UInt.shift_right #32 a k)
                                (FStar.UInt.shift_left #32 a (32 - k)) in
  let rhs = FStar.UInt.rotate_right #32 a k in
  let aux (i : nat{i < 32}) : Lemma (FStar.UInt.nth #32 lhs i = FStar.UInt.nth #32 rhs i) =
    FStar.UInt.rotate_right_lemma #32 a k i
  in
  FStar.Classical.forall_intro aux;
  FStar.UInt.nth_lemma #32 lhs rhs;
  UInt32.v_inj (rotr32 x n) (UInt32.rotate_right x n)
#pop-options

(** Big Sigma_0(x) = ROTR^2(x) XOR ROTR^13(x) XOR ROTR^22(x) *)
let bsig0 (x : UInt32.t) : UInt32.t =
  UInt32.logxor (rotr32 x 2ul)
    (UInt32.logxor (rotr32 x 13ul)
                   (rotr32 x 22ul))

(** Big Sigma_1(x) = ROTR^6(x) XOR ROTR^11(x) XOR ROTR^25(x) *)
let bsig1 (x : UInt32.t) : UInt32.t =
  UInt32.logxor (rotr32 x 6ul)
    (UInt32.logxor (rotr32 x 11ul)
                   (rotr32 x 25ul))

(** Small sigma_0(x) = ROTR^7(x) XOR ROTR^18(x) XOR SHR^3(x) *)
let ssig0 (x : UInt32.t) : UInt32.t =
  UInt32.logxor (rotr32 x 7ul)
    (UInt32.logxor (rotr32 x 18ul)
                   (UInt32.shift_right x 3ul))

(** Small sigma_1(x) = ROTR^17(x) XOR ROTR^19(x) XOR SHR^10(x) *)
let ssig1 (x : UInt32.t) : UInt32.t =
  UInt32.logxor (rotr32 x 17ul)
    (UInt32.logxor (rotr32 x 19ul)
                   (UInt32.shift_right x 10ul))

(** -------------------------------------------------------------------- **)
(** Byte encoding helpers                                                **)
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

(** Decode 4 big-endian bytes at offset i into a UInt32 *)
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

(** Encode a UInt64 as 8 big-endian bytes *)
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

(** -------------------------------------------------------------------- **)
(** FIPS 180-4, Section 5.1.1 -- Padding                                 **)
(** -------------------------------------------------------------------- **)

(** Compute the number of zero-padding bytes required.
    After appending 0x80, we need enough zeros so that
    (len + 1 + padLen + 8) mod 64 = 0, i.e. padLen = (55 - len) mod 64. *)
let pad_zero_length (msg_len : nat) : nat =
  let rem = msg_len % block_size in
  if rem <= 55 then 55 - rem else 119 - rem

let mk_padded
    (msg : seq UInt8.t)
    (bit_len : UInt64.t)
    (zlen : nat{(Seq.length msg + 1 + zlen + 8) % block_size = 0})
    : Tot (padded:seq UInt8.t{
        Seq.length padded = Seq.length msg + 1 + zlen + 8 /\
        Seq.length padded % block_size = 0
      })
=
  let pad_zeros = Seq.create zlen 0uy in
  let padded = Seq.append msg
    (Seq.append (Seq.create 1 0x80uy)
      (Seq.append pad_zeros
        (uint64_to_be_bytes bit_len))) in
  assert_norm (Seq.length padded = Seq.length msg + 1 + zlen + 8);
  assert_norm (Seq.length padded % block_size = 0);
  padded

(** Pad a message per FIPS 180-4 Section 5.1.1.
    Result length is a multiple of block_size (64).
    The precondition Seq.length msg < pow2 61 is a conservative bound ensuring
    the 64-bit bit-length field (FIPS 180-4 section 5.1.1) does not overflow:
    bit_len = len * 8 < pow2 61 * 8 = pow2 64. *)
val pad : msg:seq UInt8.t{Seq.length msg < pow2 61}
       -> Tot (padded:seq UInt8.t{Seq.length padded % block_size = 0})
let pad (msg : seq UInt8.t{Seq.length msg < pow2 61})
    : (padded:seq UInt8.t{Seq.length padded % block_size = 0}) =
  let len = Seq.length msg in
  (* len < pow2 61, so len * 8 < (pow2 61) * 8 = pow2 61 * pow2 3 = pow2 64 *)
  FStar.Math.Lemmas.lemma_mult_lt_right 8 len (pow2 61);
  FStar.Math.Lemmas.pow2_plus 61 3;
  assert_norm (pow2 3 = 8);
  assert (len * 8 < pow2 64);
  let bit_len = FStar.UInt64.uint_to_t (len * 8) in
  let rem = len % block_size in
  if rem <= 55 then
    let zlen = 55 - rem in
    assert_norm ((len - rem + 64) % block_size = 0);
    mk_padded msg bit_len zlen
  else
    let zlen = 119 - rem in
    assert_norm ((len - rem + 128) % block_size = 0);
    mk_padded msg bit_len zlen

(** -------------------------------------------------------------------- **)
(** FIPS 180-4, Section 6.2.2 -- Message schedule                        **)
(** -------------------------------------------------------------------- **)

(** Extract the first 16 schedule words directly from the input block. *)
let initial_schedule_prefix (block : seq UInt8.t{Seq.length block = block_size})
    : (s:seq UInt32.t{Seq.length s = 16}) =
  let l = [
    be_bytes_to_uint32 block 0;
    be_bytes_to_uint32 block 4;
    be_bytes_to_uint32 block 8;
    be_bytes_to_uint32 block 12;
    be_bytes_to_uint32 block 16;
    be_bytes_to_uint32 block 20;
    be_bytes_to_uint32 block 24;
    be_bytes_to_uint32 block 28;
    be_bytes_to_uint32 block 32;
    be_bytes_to_uint32 block 36;
    be_bytes_to_uint32 block 40;
    be_bytes_to_uint32 block 44;
    be_bytes_to_uint32 block 48;
    be_bytes_to_uint32 block 52;
    be_bytes_to_uint32 block 56;
    be_bytes_to_uint32 block 60
  ] in
  assert_norm (List.Tot.length l = 16);
  Seq.seq_of_list l

val schedule_index_bounds : prefix:seq UInt32.t
    -> t:nat{16 <= t /\ t < 64 /\ Seq.length prefix = t}
    -> Lemma (
         t - 2 < Seq.length prefix /\
         t - 7 < Seq.length prefix /\
         t - 15 < Seq.length prefix /\
         t - 16 < Seq.length prefix
       )
let schedule_index_bounds prefix t =
  assert_norm (
    t - 2 < Seq.length prefix /\
    t - 7 < Seq.length prefix /\
    t - 15 < Seq.length prefix /\
    t - 16 < Seq.length prefix
  )

(** Compute the next schedule word from the already-built prefix for 16 <= t < 64.
    W_t = ssig1(W_{t-2}) + W_{t-7}
          + ssig0(W_{t-15}) + W_{t-16}) *)
let next_schedule_word (prefix : seq UInt32.t)
                       (t : nat{16 <= t /\ t < 64 /\ Seq.length prefix = t})
    : UInt32.t =
  schedule_index_bounds prefix t;
  let w_t2  = Seq.index prefix (t - 2) in
  let w_t7  = Seq.index prefix (t - 7) in
  let w_t15 = Seq.index prefix (t - 15) in
  let w_t16 = Seq.index prefix (t - 16) in
  UInt32.add_mod (UInt32.add_mod (ssig1 w_t2) w_t7)
                 (UInt32.add_mod (ssig0 w_t15) w_t16)

(** Extend the schedule prefix by one word while keeping the exact length fact explicit. *)
let extend_schedule_prefix (prefix : seq UInt32.t)
                           (t : nat{16 <= t /\ t < 64 /\ Seq.length prefix = t})
    : (s:seq UInt32.t{Seq.length s = t + 1}) =
  let wt = next_schedule_word prefix t in
  let out = Seq.snoc prefix wt in
  assert (Seq.length out = t + 1);
  out

let extend_schedule_prefix2 (prefix : seq UInt32.t)
                            (t : nat{16 <= t /\ t <= 62 /\ Seq.length prefix = t})
    : (s:seq UInt32.t{Seq.length s = t + 2}) =
  let p1 = extend_schedule_prefix prefix t in
  let p2 = extend_schedule_prefix p1 (t + 1) in
  assert (Seq.length p2 = t + 2);
  p2

val extend_schedule_prefix2_length : prefix:seq UInt32.t
    -> t:nat{16 <= t /\ t <= 62 /\ Seq.length prefix = t}
    -> Lemma (Seq.length (extend_schedule_prefix2 prefix t) = t + 2)
let extend_schedule_prefix2_length prefix t = ()

let extend_schedule_prefix4 (prefix : seq UInt32.t)
                            (t : nat{16 <= t /\ t <= 60 /\ Seq.length prefix = t})
    : (s:seq UInt32.t{Seq.length s = t + 4}) =
  let p2 = extend_schedule_prefix2 prefix t in
  let p4 = extend_schedule_prefix2 p2 (t + 2) in
  assert (Seq.length p4 = t + 4);
  p4

val extend_schedule_prefix4_length : prefix:seq UInt32.t
    -> t:nat{16 <= t /\ t <= 60 /\ Seq.length prefix = t}
    -> Lemma (Seq.length (extend_schedule_prefix4 prefix t) = t + 4)
let extend_schedule_prefix4_length prefix t = ()

let schedule_prefix32 (prefix : seq UInt32.t{Seq.length prefix = 16})
    : (out:seq UInt32.t{Seq.length out = 32}) =
  let prefix4 = extend_schedule_prefix4 prefix 16 in
  let prefix8 = extend_schedule_prefix4 prefix4 20 in
  let prefix12 = extend_schedule_prefix4 prefix8 24 in
  extend_schedule_prefix4 prefix12 28

let schedule_prefix48 (prefix : seq UInt32.t{Seq.length prefix = 32})
    : (out:seq UInt32.t{Seq.length out = 48}) =
  let prefix4 = extend_schedule_prefix4 prefix 32 in
  let prefix8 = extend_schedule_prefix4 prefix4 36 in
  let prefix12 = extend_schedule_prefix4 prefix8 40 in
  extend_schedule_prefix4 prefix12 44

let schedule_prefix64 (prefix : seq UInt32.t{Seq.length prefix = 48})
    : (out:seq UInt32.t{Seq.length out = 64}) =
  let prefix4 = extend_schedule_prefix4 prefix 48 in
  let prefix8 = extend_schedule_prefix4 prefix4 52 in
  let prefix12 = extend_schedule_prefix4 prefix8 56 in
  extend_schedule_prefix4 prefix12 60

(** Build the full 64-word schedule with explicit 4-word chunks. *)
let schedule (block : seq UInt8.t{Seq.length block = block_size})
    : (s:seq UInt32.t{Seq.length s = 64}) =
  let p16 = initial_schedule_prefix block in
  let p32 = schedule_prefix32 p16 in
  let p48 = schedule_prefix48 p32 in
  schedule_prefix64 p48

val schedule_length : block:seq UInt8.t{Seq.length block = block_size}
    -> Lemma (Seq.length (schedule block) = 64)
let schedule_length block = ()

(** -------------------------------------------------------------------- **)
(** FIPS 180-4, Section 6.2.2 -- Compression function                    **)
(** -------------------------------------------------------------------- **)

(** A hash state is 8 UInt32 words *)
type hash_state = (s:seq UInt32.t{Seq.length s = 8})

let mk_hash_state (a : UInt32.t) (b : UInt32.t) (c : UInt32.t) (d : UInt32.t)
                  (e : UInt32.t) (f : UInt32.t) (g : UInt32.t) (h : UInt32.t)
    : hash_state =
  let l = [a; b; c; d; e; f; g; h] in
  assert_norm (List.Tot.length l = 8);
  Seq.seq_of_list l

let round_t1 (e : UInt32.t) (f : UInt32.t) (g : UInt32.t) (h : UInt32.t)
             (kt : UInt32.t) (wt : UInt32.t)
    : UInt32.t =
  UInt32.add_mod h
    (UInt32.add_mod (bsig1 e)
      (UInt32.add_mod (ch e f g)
        (UInt32.add_mod kt wt)))

let round_t2 (a : UInt32.t) (b : UInt32.t) (c : UInt32.t)
    : UInt32.t =
  UInt32.add_mod (bsig0 a) (maj a b c)

(** A single compression round step with explicit round constant and schedule word. *)
let round_step_explicit (wv : hash_state)
                        (kt : UInt32.t)
                        (wt : UInt32.t)
    : hash_state =
  let a = Seq.index wv 0 in
  let b = Seq.index wv 1 in
  let c = Seq.index wv 2 in
  let d = Seq.index wv 3 in
  let e = Seq.index wv 4 in
  let f = Seq.index wv 5 in
  let g = Seq.index wv 6 in
  let h = Seq.index wv 7 in
  let t1 = round_t1 e f g h kt wt in
  let t2 = round_t2 a b c in
  mk_hash_state (UInt32.add_mod t1 t2) a b c
                (UInt32.add_mod d t1) e f g

(** A single compression round step.
    Given working variables (a,b,c,d,e,f,g,h), round constant K_t,
    and schedule word W_t, compute the next set of working variables.

    T1 = h + bsig1(e) + ch(e,f,g) + K_t + W_t
    T2 = bsig0(a) + maj(a,b,c)
    (a',b',c',d',e',f',g',h') = (T1+T2, a, b, c, d+T1, e, f, g)  *)
let round_step (wv : hash_state) (t : nat{t < 64})
               (w : seq UInt32.t{Seq.length w = 64})
    : hash_state =
  let kt = Seq.index k_table t in
  let wt = Seq.index w t in
  round_step_explicit wv kt wt

let round_step2 (wv : hash_state)
                (t : nat{t <= 62 /\ t % 2 = 0})
                (w : seq UInt32.t{Seq.length w = 64})
    : hash_state =
  let k0 = Seq.index k_table t in
  let k1 = Seq.index k_table (t + 1) in
  let w0 = Seq.index w t in
  let w1 = Seq.index w (t + 1) in
  let wv1 = round_step_explicit wv k0 w0 in
  round_step_explicit wv1 k1 w1

val round_step2_preserves_length : wv:hash_state
    -> t:nat{t <= 62 /\ t % 2 = 0}
    -> w:seq UInt32.t{Seq.length w = 64}
    -> Lemma (Seq.length (round_step2 wv t w) = 8)
let round_step2_preserves_length wv t w = ()

let round_step4 (wv : hash_state)
                (t : nat{t <= 60 /\ t % 4 = 0})
                (w : seq UInt32.t{Seq.length w = 64})
    : hash_state =
  let wv2 = round_step2 wv t w in
  (* t <= 60 and t % 4 = 0 implies t + 2 <= 62 and (t + 2) % 2 = 0 *)
  assert (t + 2 <= 62 /\ (t + 2) % 2 = 0);
  round_step2 wv2 (t + 2) w

val round_step4_preserves_length : wv:hash_state
    -> t:nat{t <= 60 /\ t % 4 = 0}
    -> w:seq UInt32.t{Seq.length w = 64}
    -> Lemma (Seq.length (round_step4 wv t w) = 8)
let round_step4_preserves_length wv t w = ()

let rounds0_15 (wv : hash_state) (w : seq UInt32.t{Seq.length w = 64})
    : hash_state =
  let wv1 = round_step4 wv 0 w in
  let wv2 = round_step4 wv1 4 w in
  let wv3 = round_step4 wv2 8 w in
  round_step4 wv3 12 w

val rounds0_15_preserves_length : wv:hash_state -> w:seq UInt32.t{Seq.length w = 64}
    -> Lemma (Seq.length (rounds0_15 wv w) = 8)
let rounds0_15_preserves_length wv w = ()

let rounds16_31 (wv : hash_state) (w : seq UInt32.t{Seq.length w = 64})
    : hash_state =
  let wv1 = round_step4 wv 16 w in
  let wv2 = round_step4 wv1 20 w in
  let wv3 = round_step4 wv2 24 w in
  round_step4 wv3 28 w

val rounds16_31_preserves_length : wv:hash_state -> w:seq UInt32.t{Seq.length w = 64}
    -> Lemma (Seq.length (rounds16_31 wv w) = 8)
let rounds16_31_preserves_length wv w = ()

let rounds32_47 (wv : hash_state) (w : seq UInt32.t{Seq.length w = 64})
    : hash_state =
  let wv1 = round_step4 wv 32 w in
  let wv2 = round_step4 wv1 36 w in
  let wv3 = round_step4 wv2 40 w in
  round_step4 wv3 44 w

val rounds32_47_preserves_length : wv:hash_state -> w:seq UInt32.t{Seq.length w = 64}
    -> Lemma (Seq.length (rounds32_47 wv w) = 8)
let rounds32_47_preserves_length wv w = ()

let rounds48_63 (wv : hash_state) (w : seq UInt32.t{Seq.length w = 64})
    : hash_state =
  let wv1 = round_step4 wv 48 w in
  let wv2 = round_step4 wv1 52 w in
  let wv3 = round_step4 wv2 56 w in
  round_step4 wv3 60 w

val rounds48_63_preserves_length : wv:hash_state -> w:seq UInt32.t{Seq.length w = 64}
    -> Lemma (Seq.length (rounds48_63 wv w) = 8)
let rounds48_63_preserves_length wv w = ()

(** Run all 64 rounds of the compression function *)
let rounds (wv : hash_state) (w : seq UInt32.t{Seq.length w = 64})
    : hash_state =
  (** Apply rounds [0..3], [4..7], ... [60..63] exactly once in order. *)
  let wv1 = rounds0_15 wv w in
  let wv2 = rounds16_31 wv1 w in
  let wv3 = rounds32_47 wv2 w in
  rounds48_63 wv3 w

val rounds_preserves_length : wv:hash_state -> w:seq UInt32.t{Seq.length w = 64}
    -> Lemma (Seq.length (rounds wv w) = 8)
let rounds_preserves_length wv w = ()

let compress_core (h : hash_state)
                  (block : seq UInt8.t{Seq.length block = block_size})
    : hash_state =
  let w = schedule block in
  rounds h w

val compress_core_preserves_length : h:hash_state
    -> block:seq UInt8.t{Seq.length block = block_size}
    -> Lemma (Seq.length (compress_core h block) = 8)
let compress_core_preserves_length h block = ()

let compress_foldback (h : hash_state) (wv : hash_state)
    : hash_state =
  let h0 = Seq.index h 0 in
  let h1 = Seq.index h 1 in
  let h2 = Seq.index h 2 in
  let h3 = Seq.index h 3 in
  let h4 = Seq.index h 4 in
  let h5 = Seq.index h 5 in
  let h6 = Seq.index h 6 in
  let h7 = Seq.index h 7 in
  let wv0 = Seq.index wv 0 in
  let wv1 = Seq.index wv 1 in
  let wv2 = Seq.index wv 2 in
  let wv3 = Seq.index wv 3 in
  let wv4 = Seq.index wv 4 in
  let wv5 = Seq.index wv 5 in
  let wv6 = Seq.index wv 6 in
  let wv7 = Seq.index wv 7 in
  mk_hash_state
    (UInt32.add_mod h0 wv0)
    (UInt32.add_mod h1 wv1)
    (UInt32.add_mod h2 wv2)
    (UInt32.add_mod h3 wv3)
    (UInt32.add_mod h4 wv4)
    (UInt32.add_mod h5 wv5)
    (UInt32.add_mod h6 wv6)
    (UInt32.add_mod h7 wv7)

(** Compress a single 64-byte block into the hash state.
    compress(H, block) = H + rounds(H, schedule(block))
    where + is word-wise mod-2^32 addition. *)
let compress (h : hash_state)
             (block : seq UInt8.t{Seq.length block = block_size})
    : hash_state =
  let wv = compress_core h block in
  compress_foldback h wv

(** Serialize the 8-word hash state to 32 bytes (big-endian) *)
let bytes_of_four_words (w0 : UInt32.t) (w1 : UInt32.t)
                        (w2 : UInt32.t) (w3 : UInt32.t)
    : (s:seq UInt8.t{Seq.length s = 16}) =
  let b0 = uint32_to_be_bytes w0 in
  let b1 = uint32_to_be_bytes w1 in
  let b2 = uint32_to_be_bytes w2 in
  let b3 = uint32_to_be_bytes w3 in
  let left = Seq.append b0 b1 in
  assert_norm (Seq.length left = 8);
  let right = Seq.append b2 b3 in
  assert_norm (Seq.length right = 8);
  let out = Seq.append left right in
  assert_norm (Seq.length out = 16);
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

val hash_to_bytes_length : h:hash_state
    -> Lemma (Seq.length (hash_to_bytes h) = hash_size)
let hash_to_bytes_length h = ()

(** -------------------------------------------------------------------- **)
(** Top-level hash function                                              **)
(** -------------------------------------------------------------------- **)

(** Extract the first 64-byte block from non-empty padded input. *)
let first_padded_block
    (padded : seq UInt8.t{Seq.length padded >= block_size /\ Seq.length padded % block_size = 0})
    : (block:seq UInt8.t{Seq.length block = block_size}) =
  let block = Seq.slice padded 0 block_size in
  assert_norm (Seq.length block = block_size);
  block

(** Drop the first 64-byte block from padded input, leaving another block-aligned tail. *)
let remaining_padded_tail
    (padded : seq UInt8.t{Seq.length padded >= block_size /\ Seq.length padded % block_size = 0})
    : (rest:seq UInt8.t{Seq.length rest % block_size = 0}) =
  let rest = Seq.slice padded block_size (Seq.length padded) in
  assert_norm (Seq.length rest % block_size = 0);
  rest

(** Process a known number of 64-byte blocks by consuming the padded tail. *)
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

(** Process consecutive 64-byte blocks by consuming the padded tail. *)
let process_blocks (h : hash_state)
                   (padded : seq UInt8.t{Seq.length padded % block_size = 0})
    : hash_state =
  let blocks = Seq.length padded / block_size in
  assert_norm (Seq.length padded = blocks * block_size);
  process_blocks_count h padded blocks

(** SHA-256: hash an arbitrary-length message to a 32-byte digest.
    The precondition msg < 2^61 bytes ensures the 64-bit bit-length
    field in the padding does not overflow (FIPS 180-4 §5.1.1). *)
val sha256 : msg:seq UInt8.t{Seq.length msg < pow2 61}
          -> Tot (digest:seq UInt8.t{Seq.length digest = hash_size})
let sha256 (msg : seq UInt8.t{Seq.length msg < pow2 61})
    : (digest:seq UInt8.t{Seq.length digest = hash_size}) =
  let padded = pad msg in
  let final_hash = process_blocks init_hash padded in
  hash_to_bytes final_hash

(** -------------------------------------------------------------------- **)
(** Correctness properties and lemmas                                    **)
(** -------------------------------------------------------------------- **)

(** Padding output length is always a multiple of the block size *)
val pad_length_lemma : msg:seq UInt8.t{Seq.length msg < pow2 61}
    -> Lemma (Seq.length (pad msg) % block_size = 0)
let pad_length_lemma msg = ()

(** Padding always produces at least one block *)
val pad_nonempty_lemma : msg:seq UInt8.t{Seq.length msg < pow2 61}
    -> Lemma (Seq.length (pad msg) >= block_size)
#push-options "--z3rlimit 20000"
let pad_nonempty_lemma msg =
  (* pad msg branches on rem = (Seq.length msg) % block_size:
     - rem <= 55: length = len + 1 + (55 - rem) + 8 = len + 64 - rem.
       Since rem = len % 64, len >= rem, so length >= rem + 64 - rem = 64.
     - rem > 55: length = len + 1 + (119 - rem) + 8 = len + 128 - rem.
       Since len >= rem, length >= 128 - rem + rem = 128 >= 64.
     mk_padded carries the exact length in its refinement type. *)
  let len = Seq.length msg in
  let rem = len % block_size in
  if rem <= 55 then begin
    let zlen = 55 - rem in
    FStar.Math.Lemmas.lemma_mod_lt len block_size;
    assert (len >= rem);
    assert (Seq.length (pad msg) = len + 1 + zlen + 8)
  end else begin
    let zlen = 119 - rem in
    FStar.Math.Lemmas.lemma_mod_lt len block_size;
    assert (len >= rem);
    assert (Seq.length (pad msg) = len + 1 + zlen + 8)
  end
#pop-options

(** The init_hash state has exactly 8 words *)
val init_hash_length_lemma : unit
    -> Lemma (Seq.length init_hash = 8)
let init_hash_length_lemma () = ()

(** Output of sha256 is always exactly hash_size (32) bytes *)
val sha256_output_length : msg:seq UInt8.t{Seq.length msg < pow2 61}
    -> Lemma (Seq.length (sha256 msg) = hash_size)
let sha256_output_length msg = ()

(** The known-answer tests (FIPS 180-4 examples) are in Spec.SHA256KAT: they
    evaluate [sha256] with the normalizer, which needs the implementation of
    [FStar.Seq] exposed (M40.75), a configuration this module, on which
    every SHA-256 proof depends, does not use. *)

(** -------------------------------------------------------------------- **)
(** Structural properties                                                **)
(** -------------------------------------------------------------------- **)

(** The compression function preserves hash state length *)
val compress_preserves_length : h:hash_state
    -> block:seq UInt8.t{Seq.length block = block_size}
    -> Lemma (Seq.length (compress h block) = 8)
let compress_preserves_length h block = ()

(** Ch satisfies the identity: Ch(x,y,z) = (x AND y) XOR (NOT x AND z) *)
val ch_identity : x:UInt32.t -> y:UInt32.t -> z:UInt32.t
    -> Lemma (ch x y z == UInt32.logxor (UInt32.logand x y)
                                        (UInt32.logand (UInt32.lognot x) z))
let ch_identity x y z = ()

(** Maj satisfies the majority identity *)
val maj_identity : x:UInt32.t -> y:UInt32.t -> z:UInt32.t
    -> Lemma (maj x y z == UInt32.logxor (UInt32.logand x y)
                (UInt32.logxor (UInt32.logand x z)
                               (UInt32.logand y z)))
let maj_identity x y z = ()

(** -------------------------------------------------------------------- **)
(** M13.1.1 -- Round constant verification                               **)
(** -------------------------------------------------------------------- **)

(** Verify that k_table has exactly 64 entries and each entry matches its
    expected value from FIPS 180-4 Section 4.2.2, one check per constant
    (the method: [k_table_at] below). *)
val k_table_length : unit -> Lemma (Seq.length k_table = 64)
let k_table_length () = ()

(** [k_table] agrees with [k_table_list] index by index.  The 64 checks below
    state [Seq.index k_table i == c] for each FIPS 180-4 constant.  They used
    to be [assert_norm] on [Seq.index] itself, but this module does not expose
    the implementation of [FStar.Seq] (Spec.SHA256KAT does), so the normaliser
    left [Seq.index] unreduced and Z3 proved the first twelve by chance and the
    thirteenth not at all (the F* gate, 2026-12-15: Error 19 at the check of
    index 12, "incomplete quantifiers").  Now each constant is computed on the
    list by the normaliser and carried to the sequence by
    [lemma_seq_of_list_index]; the statements are unchanged. *)
val k_table_at : i:nat{i < 64}
    -> Lemma (Seq.index k_table i == List.Tot.index k_table_list i)
let k_table_at i =
  assert_norm (List.Tot.length k_table_list = 64);
  FStar.Seq.Properties.lemma_seq_of_list_index k_table_list i

(** Verify the first 16 round constants (cube roots of primes 2..53). *)
let _ = k_table_at 0; assert_norm (List.Tot.index k_table_list 0 == 0x428a2f98ul);
        assert (Seq.index k_table 0 == 0x428a2f98ul)
let _ = k_table_at 1; assert_norm (List.Tot.index k_table_list 1 == 0x71374491ul);
        assert (Seq.index k_table 1 == 0x71374491ul)
let _ = k_table_at 2; assert_norm (List.Tot.index k_table_list 2 == 0xb5c0fbcful);
        assert (Seq.index k_table 2 == 0xb5c0fbcful)
let _ = k_table_at 3; assert_norm (List.Tot.index k_table_list 3 == 0xe9b5dba5ul);
        assert (Seq.index k_table 3 == 0xe9b5dba5ul)
let _ = k_table_at 4; assert_norm (List.Tot.index k_table_list 4 == 0x3956c25bul);
        assert (Seq.index k_table 4 == 0x3956c25bul)
let _ = k_table_at 5; assert_norm (List.Tot.index k_table_list 5 == 0x59f111f1ul);
        assert (Seq.index k_table 5 == 0x59f111f1ul)
let _ = k_table_at 6; assert_norm (List.Tot.index k_table_list 6 == 0x923f82a4ul);
        assert (Seq.index k_table 6 == 0x923f82a4ul)
let _ = k_table_at 7; assert_norm (List.Tot.index k_table_list 7 == 0xab1c5ed5ul);
        assert (Seq.index k_table 7 == 0xab1c5ed5ul)
let _ = k_table_at 8; assert_norm (List.Tot.index k_table_list 8 == 0xd807aa98ul);
        assert (Seq.index k_table 8 == 0xd807aa98ul)
let _ = k_table_at 9; assert_norm (List.Tot.index k_table_list 9 == 0x12835b01ul);
        assert (Seq.index k_table 9 == 0x12835b01ul)
let _ = k_table_at 10; assert_norm (List.Tot.index k_table_list 10 == 0x243185beul);
        assert (Seq.index k_table 10 == 0x243185beul)
let _ = k_table_at 11; assert_norm (List.Tot.index k_table_list 11 == 0x550c7dc3ul);
        assert (Seq.index k_table 11 == 0x550c7dc3ul)
let _ = k_table_at 12; assert_norm (List.Tot.index k_table_list 12 == 0x72be5d74ul);
        assert (Seq.index k_table 12 == 0x72be5d74ul)
let _ = k_table_at 13; assert_norm (List.Tot.index k_table_list 13 == 0x80deb1feul);
        assert (Seq.index k_table 13 == 0x80deb1feul)
let _ = k_table_at 14; assert_norm (List.Tot.index k_table_list 14 == 0x9bdc06a7ul);
        assert (Seq.index k_table 14 == 0x9bdc06a7ul)
let _ = k_table_at 15; assert_norm (List.Tot.index k_table_list 15 == 0xc19bf174ul);
        assert (Seq.index k_table 15 == 0xc19bf174ul)

(** Verify round constants 16..31 (cube roots of primes 59..127). *)
let _ = k_table_at 16; assert_norm (List.Tot.index k_table_list 16 == 0xe49b69c1ul);
        assert (Seq.index k_table 16 == 0xe49b69c1ul)
let _ = k_table_at 17; assert_norm (List.Tot.index k_table_list 17 == 0xefbe4786ul);
        assert (Seq.index k_table 17 == 0xefbe4786ul)
let _ = k_table_at 18; assert_norm (List.Tot.index k_table_list 18 == 0x0fc19dc6ul);
        assert (Seq.index k_table 18 == 0x0fc19dc6ul)
let _ = k_table_at 19; assert_norm (List.Tot.index k_table_list 19 == 0x240ca1ccul);
        assert (Seq.index k_table 19 == 0x240ca1ccul)
let _ = k_table_at 20; assert_norm (List.Tot.index k_table_list 20 == 0x2de92c6ful);
        assert (Seq.index k_table 20 == 0x2de92c6ful)
let _ = k_table_at 21; assert_norm (List.Tot.index k_table_list 21 == 0x4a7484aaul);
        assert (Seq.index k_table 21 == 0x4a7484aaul)
let _ = k_table_at 22; assert_norm (List.Tot.index k_table_list 22 == 0x5cb0a9dcul);
        assert (Seq.index k_table 22 == 0x5cb0a9dcul)
let _ = k_table_at 23; assert_norm (List.Tot.index k_table_list 23 == 0x76f988daul);
        assert (Seq.index k_table 23 == 0x76f988daul)
let _ = k_table_at 24; assert_norm (List.Tot.index k_table_list 24 == 0x983e5152ul);
        assert (Seq.index k_table 24 == 0x983e5152ul)
let _ = k_table_at 25; assert_norm (List.Tot.index k_table_list 25 == 0xa831c66dul);
        assert (Seq.index k_table 25 == 0xa831c66dul)
let _ = k_table_at 26; assert_norm (List.Tot.index k_table_list 26 == 0xb00327c8ul);
        assert (Seq.index k_table 26 == 0xb00327c8ul)
let _ = k_table_at 27; assert_norm (List.Tot.index k_table_list 27 == 0xbf597fc7ul);
        assert (Seq.index k_table 27 == 0xbf597fc7ul)
let _ = k_table_at 28; assert_norm (List.Tot.index k_table_list 28 == 0xc6e00bf3ul);
        assert (Seq.index k_table 28 == 0xc6e00bf3ul)
let _ = k_table_at 29; assert_norm (List.Tot.index k_table_list 29 == 0xd5a79147ul);
        assert (Seq.index k_table 29 == 0xd5a79147ul)
let _ = k_table_at 30; assert_norm (List.Tot.index k_table_list 30 == 0x06ca6351ul);
        assert (Seq.index k_table 30 == 0x06ca6351ul)
let _ = k_table_at 31; assert_norm (List.Tot.index k_table_list 31 == 0x14292967ul);
        assert (Seq.index k_table 31 == 0x14292967ul)

(** Verify round constants 32..47 (cube roots of primes 131..211). *)
let _ = k_table_at 32; assert_norm (List.Tot.index k_table_list 32 == 0x27b70a85ul);
        assert (Seq.index k_table 32 == 0x27b70a85ul)
let _ = k_table_at 33; assert_norm (List.Tot.index k_table_list 33 == 0x2e1b2138ul);
        assert (Seq.index k_table 33 == 0x2e1b2138ul)
let _ = k_table_at 34; assert_norm (List.Tot.index k_table_list 34 == 0x4d2c6dfcul);
        assert (Seq.index k_table 34 == 0x4d2c6dfcul)
let _ = k_table_at 35; assert_norm (List.Tot.index k_table_list 35 == 0x53380d13ul);
        assert (Seq.index k_table 35 == 0x53380d13ul)
let _ = k_table_at 36; assert_norm (List.Tot.index k_table_list 36 == 0x650a7354ul);
        assert (Seq.index k_table 36 == 0x650a7354ul)
let _ = k_table_at 37; assert_norm (List.Tot.index k_table_list 37 == 0x766a0abbul);
        assert (Seq.index k_table 37 == 0x766a0abbul)
let _ = k_table_at 38; assert_norm (List.Tot.index k_table_list 38 == 0x81c2c92eul);
        assert (Seq.index k_table 38 == 0x81c2c92eul)
let _ = k_table_at 39; assert_norm (List.Tot.index k_table_list 39 == 0x92722c85ul);
        assert (Seq.index k_table 39 == 0x92722c85ul)
let _ = k_table_at 40; assert_norm (List.Tot.index k_table_list 40 == 0xa2bfe8a1ul);
        assert (Seq.index k_table 40 == 0xa2bfe8a1ul)
let _ = k_table_at 41; assert_norm (List.Tot.index k_table_list 41 == 0xa81a664bul);
        assert (Seq.index k_table 41 == 0xa81a664bul)
let _ = k_table_at 42; assert_norm (List.Tot.index k_table_list 42 == 0xc24b8b70ul);
        assert (Seq.index k_table 42 == 0xc24b8b70ul)
let _ = k_table_at 43; assert_norm (List.Tot.index k_table_list 43 == 0xc76c51a3ul);
        assert (Seq.index k_table 43 == 0xc76c51a3ul)
let _ = k_table_at 44; assert_norm (List.Tot.index k_table_list 44 == 0xd192e819ul);
        assert (Seq.index k_table 44 == 0xd192e819ul)
let _ = k_table_at 45; assert_norm (List.Tot.index k_table_list 45 == 0xd6990624ul);
        assert (Seq.index k_table 45 == 0xd6990624ul)
let _ = k_table_at 46; assert_norm (List.Tot.index k_table_list 46 == 0xf40e3585ul);
        assert (Seq.index k_table 46 == 0xf40e3585ul)
let _ = k_table_at 47; assert_norm (List.Tot.index k_table_list 47 == 0x106aa070ul);
        assert (Seq.index k_table 47 == 0x106aa070ul)

(** Verify round constants 48..63 (cube roots of primes 223..311). *)
let _ = k_table_at 48; assert_norm (List.Tot.index k_table_list 48 == 0x19a4c116ul);
        assert (Seq.index k_table 48 == 0x19a4c116ul)
let _ = k_table_at 49; assert_norm (List.Tot.index k_table_list 49 == 0x1e376c08ul);
        assert (Seq.index k_table 49 == 0x1e376c08ul)
let _ = k_table_at 50; assert_norm (List.Tot.index k_table_list 50 == 0x2748774cul);
        assert (Seq.index k_table 50 == 0x2748774cul)
let _ = k_table_at 51; assert_norm (List.Tot.index k_table_list 51 == 0x34b0bcb5ul);
        assert (Seq.index k_table 51 == 0x34b0bcb5ul)
let _ = k_table_at 52; assert_norm (List.Tot.index k_table_list 52 == 0x391c0cb3ul);
        assert (Seq.index k_table 52 == 0x391c0cb3ul)
let _ = k_table_at 53; assert_norm (List.Tot.index k_table_list 53 == 0x4ed8aa4aul);
        assert (Seq.index k_table 53 == 0x4ed8aa4aul)
let _ = k_table_at 54; assert_norm (List.Tot.index k_table_list 54 == 0x5b9cca4ful);
        assert (Seq.index k_table 54 == 0x5b9cca4ful)
let _ = k_table_at 55; assert_norm (List.Tot.index k_table_list 55 == 0x682e6ff3ul);
        assert (Seq.index k_table 55 == 0x682e6ff3ul)
let _ = k_table_at 56; assert_norm (List.Tot.index k_table_list 56 == 0x748f82eeul);
        assert (Seq.index k_table 56 == 0x748f82eeul)
let _ = k_table_at 57; assert_norm (List.Tot.index k_table_list 57 == 0x78a5636ful);
        assert (Seq.index k_table 57 == 0x78a5636ful)
let _ = k_table_at 58; assert_norm (List.Tot.index k_table_list 58 == 0x84c87814ul);
        assert (Seq.index k_table 58 == 0x84c87814ul)
let _ = k_table_at 59; assert_norm (List.Tot.index k_table_list 59 == 0x8cc70208ul);
        assert (Seq.index k_table 59 == 0x8cc70208ul)
let _ = k_table_at 60; assert_norm (List.Tot.index k_table_list 60 == 0x90befffaul);
        assert (Seq.index k_table 60 == 0x90befffaul)
let _ = k_table_at 61; assert_norm (List.Tot.index k_table_list 61 == 0xa4506cebul);
        assert (Seq.index k_table 61 == 0xa4506cebul)
let _ = k_table_at 62; assert_norm (List.Tot.index k_table_list 62 == 0xbef9a3f7ul);
        assert (Seq.index k_table 62 == 0xbef9a3f7ul)
let _ = k_table_at 63; assert_norm (List.Tot.index k_table_list 63 == 0xc67178f2ul);
        assert (Seq.index k_table 63 == 0xc67178f2ul)

(** -------------------------------------------------------------------- **)
(** M13.1.1 -- Bitwise properties of ch, maj, bsig, ssig                 **)
(** -------------------------------------------------------------------- **)

(** The three lemmas below had no proof term: Z3 found the bitwise facts on
    its own, or not (the F* gate, 2026-12-15: [ch_all_ones] failed with
    "incomplete quantifiers" once the round-constant checks above passed).
    Each now names the [FStar.UInt] lemmas it uses; the statements are
    unchanged. *)

(** Ch is idempotent when x selects y: Ch(0xFFFFFFFF, y, z) = y:
    logand(0xFFFFFFFF, y) = y, lognot(0xFFFFFFFF) = 0, logand(0, z) = 0,
    y XOR 0 = y. *)
val ch_all_ones : y:UInt32.t -> z:UInt32.t
    -> Lemma (ch 0xFFFFFFFFul y z == y)
let ch_all_ones y z =
  assert_norm (FStar.UInt.ones 32 == 4294967295);
  assert (UInt32.v 0xFFFFFFFFul == FStar.UInt.ones 32);
  FStar.UInt.logand_commutative #32 (FStar.UInt.ones 32) (UInt32.v y);
  FStar.UInt.logand_lemma_2 #32 (UInt32.v y);
  FStar.UInt.lognot_lemma_1 #32;
  FStar.UInt.lognot_self #32 (FStar.UInt.zero 32);
  FStar.UInt.logand_commutative #32 (FStar.UInt.zero 32) (UInt32.v z);
  FStar.UInt.logand_lemma_1 #32 (UInt32.v z);
  FStar.UInt.logxor_lemma_1 #32 (UInt32.v y);
  UInt32.v_inj (ch 0xFFFFFFFFul y z) y

(** Ch selects z when x is zero: Ch(0x00000000, y, z) = z:
    logand(0, y) = 0, lognot(0) = 0xFFFFFFFF, logand(0xFFFFFFFF, z) = z,
    0 XOR z = z. *)
val ch_all_zeros : y:UInt32.t -> z:UInt32.t
    -> Lemma (ch 0x00000000ul y z == z)
let ch_all_zeros y z =
  assert (UInt32.v 0x00000000ul == FStar.UInt.zero 32);
  FStar.UInt.logand_commutative #32 (FStar.UInt.zero 32) (UInt32.v y);
  FStar.UInt.logand_lemma_1 #32 (UInt32.v y);
  FStar.UInt.lognot_lemma_1 #32;
  FStar.UInt.logand_commutative #32 (FStar.UInt.ones 32) (UInt32.v z);
  FStar.UInt.logand_lemma_2 #32 (UInt32.v z);
  FStar.UInt.logxor_commutative #32 (FStar.UInt.zero 32) (UInt32.v z);
  FStar.UInt.logxor_lemma_1 #32 (UInt32.v z);
  UInt32.v_inj (ch 0x00000000ul y z) z

(** Maj with all equal inputs returns the input: Maj(x, x, x) = x:
    logand(x, x) = x, x XOR x = 0, x XOR 0 = x. *)
val maj_equal_inputs : x:UInt32.t
    -> Lemma (maj x x x == x)
let maj_equal_inputs x =
  FStar.UInt.logand_self #32 (UInt32.v x);
  FStar.UInt.logxor_self #32 (UInt32.v x);
  FStar.UInt.logxor_lemma_1 #32 (UInt32.v x);
  UInt32.v_inj (maj x x x) x

(** bsig0 structural identity: Big Sigma_0(x) = ROTR^2(x) XOR ROTR^13(x) XOR ROTR^22(x) *)
val bsig0_identity : x:UInt32.t
    -> Lemma (bsig0 x == UInt32.logxor (UInt32.rotate_right x 2ul)
                (UInt32.logxor (UInt32.rotate_right x 13ul)
                               (UInt32.rotate_right x 22ul)))
let bsig0_identity x = rotr32_rotate_right x 2ul; rotr32_rotate_right x 13ul; rotr32_rotate_right x 22ul

(** bsig1 structural identity: Big Sigma_1(x) = ROTR^6(x) XOR ROTR^11(x) XOR ROTR^25(x) *)
val bsig1_identity : x:UInt32.t
    -> Lemma (bsig1 x == UInt32.logxor (UInt32.rotate_right x 6ul)
                (UInt32.logxor (UInt32.rotate_right x 11ul)
                               (UInt32.rotate_right x 25ul)))
let bsig1_identity x = rotr32_rotate_right x 6ul; rotr32_rotate_right x 11ul; rotr32_rotate_right x 25ul

(** ssig0 structural identity: Small sigma_0(x) = ROTR^7(x) XOR ROTR^18(x) XOR SHR^3(x) *)
val ssig0_identity : x:UInt32.t
    -> Lemma (ssig0 x == UInt32.logxor (UInt32.rotate_right x 7ul)
                (UInt32.logxor (UInt32.rotate_right x 18ul)
                               (UInt32.shift_right x 3ul)))
let ssig0_identity x = rotr32_rotate_right x 7ul; rotr32_rotate_right x 18ul

(** ssig1 structural identity: Small sigma_1(x) = ROTR^17(x) XOR ROTR^19(x) XOR SHR^10(x) *)
val ssig1_identity : x:UInt32.t
    -> Lemma (ssig1 x == UInt32.logxor (UInt32.rotate_right x 17ul)
                (UInt32.logxor (UInt32.rotate_right x 19ul)
                               (UInt32.shift_right x 10ul)))
let ssig1_identity x = rotr32_rotate_right x 17ul; rotr32_rotate_right x 19ul

(** bsig0/bsig1/ssig0/ssig1 on zero: all rotations, shifts and xors of zero
    produce zero.  These were [assert_norm], which cannot work:
    [UInt32.rotate_right] and [UInt32.shift_right] are abstract, so the
    normaliser leaves them and Z3 gave up (the F* gate, 2026-12-15:
    [bsig0_zero] "incomplete quantifiers" after 173 s).  They now go bit by
    bit through [FStar.UInt.nth_lemma]; the statements are unchanged. *)
val uint32_rotr_zero : s:UInt32.t{UInt32.v s < 32}
    -> Lemma (UInt32.v (UInt32.rotate_right 0x00000000ul s) == 0)
let uint32_rotr_zero s =
  let r = FStar.UInt.rotate_right #32 (FStar.UInt.zero 32) (UInt32.v s) in
  let aux (i:nat{i < 32})
      : Lemma (FStar.UInt.nth #32 r i = FStar.UInt.nth #32 (FStar.UInt.zero 32) i) =
    FStar.UInt.rotate_right_lemma #32 (FStar.UInt.zero 32) (UInt32.v s) i;
    FStar.UInt.zero_nth_lemma #32 ((i + 32 - (UInt32.v s % 32)) % 32);
    FStar.UInt.zero_nth_lemma #32 i
  in
  FStar.Classical.forall_intro aux;
  FStar.UInt.nth_lemma #32 r (FStar.UInt.zero 32);
  assert (UInt32.v 0x00000000ul == FStar.UInt.zero 32);
  assert (FStar.UInt.zero 32 == 0)

val uint32_shr_zero : s:UInt32.t{UInt32.v s < 32}
    -> Lemma (UInt32.v (UInt32.shift_right 0x00000000ul s) == 0)
let uint32_shr_zero s =
  let r = FStar.UInt.shift_right #32 (FStar.UInt.zero 32) (UInt32.v s) in
  let aux (i:nat{i < 32})
      : Lemma (FStar.UInt.nth #32 r i = FStar.UInt.nth #32 (FStar.UInt.zero 32) i) =
    (if i < UInt32.v s
     then FStar.UInt.shift_right_lemma_1 #32 (FStar.UInt.zero 32) (UInt32.v s) i
     else (FStar.UInt.shift_right_lemma_2 #32 (FStar.UInt.zero 32) (UInt32.v s) i;
           FStar.UInt.zero_nth_lemma #32 (i - UInt32.v s)));
    FStar.UInt.zero_nth_lemma #32 i
  in
  FStar.Classical.forall_intro aux;
  FStar.UInt.nth_lemma #32 r (FStar.UInt.zero 32);
  assert (UInt32.v 0x00000000ul == FStar.UInt.zero 32);
  assert (FStar.UInt.zero 32 == 0)

(** xor of two words whose value is 0 has value 0.  Stated over [UInt32.v]:
    the F* gate (2026-12-15) could not use a hypothesis [a == 0x00000000ul]
    on [UInt32.t] ("incomplete quantifiers"), while facts on [UInt32.v] are
    integer facts Z3 uses directly; [UInt32.v_inj] turns the final value
    fact back into the equality the statements need. *)
val uint32_xor_zeros : a:UInt32.t -> b:UInt32.t
    -> Lemma (requires UInt32.v a == 0 /\ UInt32.v b == 0)
             (ensures UInt32.v (UInt32.logxor a b) == 0)
let uint32_xor_zeros a b =
  FStar.UInt.logxor_self #32 (FStar.UInt.zero 32);
  assert (FStar.UInt.zero 32 == 0)

(* The four lemmas run with fuel 0: [UInt32.logxor]'s result type carries
   [FStar.UInt.logxor], whose recursive definition Z3 otherwise kept
   unfolding (the F* gate, 2026-12-15: [bsig0_zero] cancelled twice, after
   863 s and 1182 s).  Each proof states the three words' values zero,
   combines them one xor at a time and concludes with [UInt32.v_inj]; the
   statements are unchanged. *)
#push-options "--fuel 0 --ifuel 0"
val bsig0_zero : unit -> Lemma (bsig0 0x00000000ul == 0x00000000ul)
let bsig0_zero () =
  let a = UInt32.rotate_right 0x00000000ul 2ul in
  let b = UInt32.rotate_right 0x00000000ul 13ul in
  let c = UInt32.rotate_right 0x00000000ul 22ul in
  rotr32_rotate_right 0x00000000ul 2ul; rotr32_rotate_right 0x00000000ul 13ul; rotr32_rotate_right 0x00000000ul 22ul;
  uint32_rotr_zero 2ul; uint32_rotr_zero 13ul; uint32_rotr_zero 22ul;
  uint32_xor_zeros b c;
  uint32_xor_zeros a (UInt32.logxor b c);
  assert (UInt32.v (bsig0 0x00000000ul) == 0);
  assert (UInt32.v 0x00000000ul == 0);
  UInt32.v_inj (bsig0 0x00000000ul) 0x00000000ul

val bsig1_zero : unit -> Lemma (bsig1 0x00000000ul == 0x00000000ul)
let bsig1_zero () =
  let a = UInt32.rotate_right 0x00000000ul 6ul in
  let b = UInt32.rotate_right 0x00000000ul 11ul in
  let c = UInt32.rotate_right 0x00000000ul 25ul in
  rotr32_rotate_right 0x00000000ul 6ul; rotr32_rotate_right 0x00000000ul 11ul; rotr32_rotate_right 0x00000000ul 25ul;
  uint32_rotr_zero 6ul; uint32_rotr_zero 11ul; uint32_rotr_zero 25ul;
  uint32_xor_zeros b c;
  uint32_xor_zeros a (UInt32.logxor b c);
  assert (UInt32.v (bsig1 0x00000000ul) == 0);
  assert (UInt32.v 0x00000000ul == 0);
  UInt32.v_inj (bsig1 0x00000000ul) 0x00000000ul

val ssig0_zero : unit -> Lemma (ssig0 0x00000000ul == 0x00000000ul)
let ssig0_zero () =
  let a = UInt32.rotate_right 0x00000000ul 7ul in
  let b = UInt32.rotate_right 0x00000000ul 18ul in
  let c = UInt32.shift_right 0x00000000ul 3ul in
  rotr32_rotate_right 0x00000000ul 7ul; rotr32_rotate_right 0x00000000ul 18ul;
  uint32_rotr_zero 7ul; uint32_rotr_zero 18ul; uint32_shr_zero 3ul;
  uint32_xor_zeros b c;
  uint32_xor_zeros a (UInt32.logxor b c);
  assert (UInt32.v (ssig0 0x00000000ul) == 0);
  assert (UInt32.v 0x00000000ul == 0);
  UInt32.v_inj (ssig0 0x00000000ul) 0x00000000ul

val ssig1_zero : unit -> Lemma (ssig1 0x00000000ul == 0x00000000ul)
let ssig1_zero () =
  let a = UInt32.rotate_right 0x00000000ul 17ul in
  let b = UInt32.rotate_right 0x00000000ul 19ul in
  let c = UInt32.shift_right 0x00000000ul 10ul in
  rotr32_rotate_right 0x00000000ul 17ul; rotr32_rotate_right 0x00000000ul 19ul;
  uint32_rotr_zero 17ul; uint32_rotr_zero 19ul; uint32_shr_zero 10ul;
  uint32_xor_zeros b c;
  uint32_xor_zeros a (UInt32.logxor b c);
  assert (UInt32.v (ssig1 0x00000000ul) == 0);
  assert (UInt32.v 0x00000000ul == 0);
  UInt32.v_inj (ssig1 0x00000000ul) 0x00000000ul
#pop-options

(** -------------------------------------------------------------------- **)
(** M13.1.1 -- Initial hash value verification                           **)
(** -------------------------------------------------------------------- **)

(** [init_hash] agrees with [init_hash_list] index by index (the method of
    [k_table_at]: [assert_norm] on [Seq.index] does not reduce here). *)
val init_hash_at : i:nat{i < 8}
    -> Lemma (requires Seq.length init_hash = 8)
             (ensures Seq.index init_hash i == List.Tot.index init_hash_list i)
let init_hash_at i =
  assert_norm (List.Tot.length init_hash_list = 8);
  FStar.Seq.Properties.lemma_seq_of_list_index init_hash_list i

(** Verify all 8 initial hash values (FIPS 180-4 Section 5.3.3). *)
let _ = init_hash_length_lemma (); init_hash_at 0; assert_norm (List.Tot.index init_hash_list 0 == 0x6a09e667ul);
        assert (Seq.index init_hash 0 == 0x6a09e667ul)
let _ = init_hash_length_lemma (); init_hash_at 1; assert_norm (List.Tot.index init_hash_list 1 == 0xbb67ae85ul);
        assert (Seq.index init_hash 1 == 0xbb67ae85ul)
let _ = init_hash_length_lemma (); init_hash_at 2; assert_norm (List.Tot.index init_hash_list 2 == 0x3c6ef372ul);
        assert (Seq.index init_hash 2 == 0x3c6ef372ul)
let _ = init_hash_length_lemma (); init_hash_at 3; assert_norm (List.Tot.index init_hash_list 3 == 0xa54ff53aul);
        assert (Seq.index init_hash 3 == 0xa54ff53aul)
let _ = init_hash_length_lemma (); init_hash_at 4; assert_norm (List.Tot.index init_hash_list 4 == 0x510e527ful);
        assert (Seq.index init_hash 4 == 0x510e527ful)
let _ = init_hash_length_lemma (); init_hash_at 5; assert_norm (List.Tot.index init_hash_list 5 == 0x9b05688cul);
        assert (Seq.index init_hash 5 == 0x9b05688cul)
let _ = init_hash_length_lemma (); init_hash_at 6; assert_norm (List.Tot.index init_hash_list 6 == 0x1f83d9abul);
        assert (Seq.index init_hash 6 == 0x1f83d9abul)
let _ = init_hash_length_lemma (); init_hash_at 7; assert_norm (List.Tot.index init_hash_list 7 == 0x5be0cd19ul);
        assert (Seq.index init_hash 7 == 0x5be0cd19ul)

(** -------------------------------------------------------------------- **)
(** M6.3.3 -- Equivalence lemmas for round-state transitions             **)
(** -------------------------------------------------------------------- **)

(** Lemma 1: Round-step output is a valid 8-word state.
    UInt32.t values inhabit [0, 2^32) by their refinement type, so
    after every round step the working variables remain 32-bit bounded.
    This is a structural property witnessed entirely by the return type
    of round_step_explicit (hash_state = s:seq UInt32.t{Seq.length s = 8}). *)
val round_step_state_bounded : wv:hash_state -> kt:UInt32.t -> wt:UInt32.t
    -> Lemma (Seq.length (round_step_explicit wv kt wt) = 8)
let round_step_state_bounded wv kt wt = ()

(** Lemma 1b: Each element of the post-round state is 32-bit bounded.
    Follows directly from UInt32.v returning nat{n < pow2 32} by the
    machine-integer refinement type. *)
val round_step_words_32bit : wv:hash_state -> kt:UInt32.t -> wt:UInt32.t
    -> (i:nat{i < 8})
    -> Lemma (UInt32.v (Seq.index (round_step_explicit wv kt wt) i) < pow2 32)
(* The bound holds for every UInt32.t by the return type of [UInt32.v]
   (uint_t 32).  Stated over a variable and proved with fuel 0, so Z3 does
   not unfold [round_step_explicit]: the previous proof, (), under rlimit
   10000, took 340 s in the F* gate (2026-12-15). *)
#push-options "--fuel 0 --ifuel 0"
val uint32_v_bound : x:UInt32.t -> Lemma (UInt32.v x < pow2 32)
let uint32_v_bound x = ()

let round_step_words_32bit wv kt wt i =
  uint32_v_bound (Seq.index (round_step_explicit wv kt wt) i)
#pop-options

(** Lemma 2a: Schedule words for t = 0..15 are the direct big-endian
    parse of the input block's 4-byte fields.
    W[t] = be_bytes_to_uint32(block, 4*t)  for t in [0, 16). *)
(* Extending a schedule prefix keeps its earlier words: one word, two, four,
   and each 16-word chunk.  Every step is a non-recursive definition, so no
   fuel is needed; the previous proof carried the index through all 48 snoc
   steps at fuel 4 and did not finish within the gate's bound (2026-12-15). *)
#push-options "--fuel 0 --ifuel 1"
val extend_schedule_prefix_keeps : prefix:seq UInt32.t
    -> t:nat{16 <= t /\ t < 64 /\ Seq.length prefix = t}
    -> i:nat{i < t}
    -> Lemma (Seq.index (extend_schedule_prefix prefix t) i == Seq.index prefix i)
let extend_schedule_prefix_keeps prefix t i =
  Seq.lemma_index_app1 prefix (Seq.create 1 (next_schedule_word prefix t)) i

val extend_schedule_prefix2_keeps : prefix:seq UInt32.t
    -> t:nat{16 <= t /\ t <= 62 /\ Seq.length prefix = t}
    -> i:nat{i < t}
    -> Lemma (Seq.index (extend_schedule_prefix2 prefix t) i == Seq.index prefix i)
let extend_schedule_prefix2_keeps prefix t i =
  let p1 = extend_schedule_prefix prefix t in
  extend_schedule_prefix_keeps prefix t i;
  extend_schedule_prefix_keeps p1 (t + 1) i

val extend_schedule_prefix4_keeps : prefix:seq UInt32.t
    -> t:nat{16 <= t /\ t <= 60 /\ Seq.length prefix = t}
    -> i:nat{i < t}
    -> Lemma (Seq.index (extend_schedule_prefix4 prefix t) i == Seq.index prefix i)
let extend_schedule_prefix4_keeps prefix t i =
  let p2 = extend_schedule_prefix2 prefix t in
  extend_schedule_prefix2_keeps prefix t i;
  extend_schedule_prefix2_keeps p2 (t + 2) i

val schedule_prefix32_keeps : prefix:seq UInt32.t{Seq.length prefix = 16}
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

val schedule_prefix48_keeps : prefix:seq UInt32.t{Seq.length prefix = 32}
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

val schedule_prefix64_keeps : prefix:seq UInt32.t{Seq.length prefix = 48}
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

(* The initial prefix at index t, one case per index: each List.Tot.index of
   the concrete list is reduced by the normaliser, not by SMT fuel. *)
val initial_schedule_prefix_index : block:seq UInt8.t{Seq.length block = block_size}
    -> t:nat{t < 16}
    -> Lemma (Seq.index (initial_schedule_prefix block) t == be_bytes_to_uint32 block (4 * t))
let initial_schedule_prefix_index block t =
  let l = [
    be_bytes_to_uint32 block 0;
    be_bytes_to_uint32 block 4;
    be_bytes_to_uint32 block 8;
    be_bytes_to_uint32 block 12;
    be_bytes_to_uint32 block 16;
    be_bytes_to_uint32 block 20;
    be_bytes_to_uint32 block 24;
    be_bytes_to_uint32 block 28;
    be_bytes_to_uint32 block 32;
    be_bytes_to_uint32 block 36;
    be_bytes_to_uint32 block 40;
    be_bytes_to_uint32 block 44;
    be_bytes_to_uint32 block 48;
    be_bytes_to_uint32 block 52;
    be_bytes_to_uint32 block 56;
    be_bytes_to_uint32 block 60
  ] in
  assert_norm (List.Tot.length l = 16);
  assert (initial_schedule_prefix block == Seq.seq_of_list l);
  FStar.Seq.Properties.lemma_seq_of_list_index l t;
  match t with
  | 0 -> assert_norm (List.Tot.index l 0 == be_bytes_to_uint32 block 0)
  | 1 -> assert_norm (List.Tot.index l 1 == be_bytes_to_uint32 block 4)
  | 2 -> assert_norm (List.Tot.index l 2 == be_bytes_to_uint32 block 8)
  | 3 -> assert_norm (List.Tot.index l 3 == be_bytes_to_uint32 block 12)
  | 4 -> assert_norm (List.Tot.index l 4 == be_bytes_to_uint32 block 16)
  | 5 -> assert_norm (List.Tot.index l 5 == be_bytes_to_uint32 block 20)
  | 6 -> assert_norm (List.Tot.index l 6 == be_bytes_to_uint32 block 24)
  | 7 -> assert_norm (List.Tot.index l 7 == be_bytes_to_uint32 block 28)
  | 8 -> assert_norm (List.Tot.index l 8 == be_bytes_to_uint32 block 32)
  | 9 -> assert_norm (List.Tot.index l 9 == be_bytes_to_uint32 block 36)
  | 10 -> assert_norm (List.Tot.index l 10 == be_bytes_to_uint32 block 40)
  | 11 -> assert_norm (List.Tot.index l 11 == be_bytes_to_uint32 block 44)
  | 12 -> assert_norm (List.Tot.index l 12 == be_bytes_to_uint32 block 48)
  | 13 -> assert_norm (List.Tot.index l 13 == be_bytes_to_uint32 block 52)
  | 14 -> assert_norm (List.Tot.index l 14 == be_bytes_to_uint32 block 56)
  | 15 -> assert_norm (List.Tot.index l 15 == be_bytes_to_uint32 block 60)
  | _ -> ()

val schedule_low_words_spec : block:seq UInt8.t{Seq.length block = block_size}
    -> t:nat{t < 16}
    -> Lemma (Seq.index (schedule block) t = be_bytes_to_uint32 block (4 * t))
let schedule_low_words_spec block t =
  let p16 = initial_schedule_prefix block in
  let p32 = schedule_prefix32 p16 in
  let p48 = schedule_prefix48 p32 in
  schedule_prefix64_keeps p48 t;
  schedule_prefix48_keeps p32 t;
  schedule_prefix32_keeps p16 t;
  initial_schedule_prefix_index block t
#pop-options

(** Build the schedule one word at a time, starting from a prefix of length n. *)
let rec schedule_step (prefix : seq UInt32.t)
                      (n : nat{16 <= n /\ n <= 64 /\ Seq.length prefix = n})
    : Tot (s:seq UInt32.t{Seq.length s = 64}) (decreases (64 - n)) =
  if n = 64 then prefix
  else
    let wt = next_schedule_word prefix n in
    let prefix' = Seq.snoc prefix wt in
    schedule_step prefix' (n + 1)

(** Snoc preserves earlier indices. *)
val snoc_index_lo : #a:Type -> s:seq a -> x:a -> i:nat{i < Seq.length s}
    -> Lemma (Seq.index (Seq.snoc s x) i == Seq.index s i)
let snoc_index_lo #a s x i =
  Seq.lemma_index_app1 s (Seq.create 1 x) i

(** Snoc gives x at the last position. *)
val snoc_index_hi : #a:Type -> s:seq a -> x:a
    -> Lemma (Seq.index (Seq.snoc s x) (Seq.length s) == x)
let snoc_index_hi #a s x =
  Seq.lemma_index_app2 s (Seq.create 1 x) (Seq.length s)

(** schedule_step preserves earlier indices from the prefix. *)
val schedule_step_preserves : prefix:seq UInt32.t
    -> n:nat{16 <= n /\ n <= 64 /\ Seq.length prefix = n}
    -> i:nat{i < n}
    -> Lemma (ensures Seq.index (schedule_step prefix n) i == Seq.index prefix i)
             (decreases (64 - n))
let rec schedule_step_preserves prefix n i =
  if n = 64 then ()
  else begin
    let wt = next_schedule_word prefix n in
    let prefix' = Seq.snoc prefix wt in
    snoc_index_lo prefix wt i;
    schedule_step_preserves prefix' (n + 1) i
  end

(** The newly-appended word at position n satisfies the FIPS formula
    relative to the final 64-word schedule produced by schedule_step. *)
val schedule_step_new_word : prefix:seq UInt32.t
    -> n:nat{16 <= n /\ n < 64 /\ Seq.length prefix = n}
    -> Lemma (
         let w = schedule_step prefix n in
         Seq.index w n ==
           UInt32.add_mod
             (UInt32.add_mod (ssig1 (Seq.index w (n - 2))) (Seq.index w (n - 7)))
             (UInt32.add_mod (ssig0 (Seq.index w (n - 15))) (Seq.index w (n - 16)))
       )
let schedule_step_new_word prefix n =
  let wt = next_schedule_word prefix n in
  let prefix' = Seq.snoc prefix wt in
  (* schedule_step prefix n = schedule_step prefix' (n+1) by definition.
     index n of the result = index n of prefix' by preservation. *)
  schedule_step_preserves prefix' (n + 1) n;
  snoc_index_hi prefix wt;
  (* Seq.index prefix' n == wt == next_schedule_word prefix n
     next_schedule_word uses indices (n-2), (n-7), (n-15), (n-16) from prefix.
     Show those indices in the final schedule equal those in prefix. *)
  schedule_step_preserves prefix' (n + 1) (n - 2);
  schedule_step_preserves prefix' (n + 1) (n - 7);
  schedule_step_preserves prefix' (n + 1) (n - 15);
  schedule_step_preserves prefix' (n + 1) (n - 16);
  snoc_index_lo prefix wt (n - 2);
  snoc_index_lo prefix wt (n - 7);
  snoc_index_lo prefix wt (n - 15);
  snoc_index_lo prefix wt (n - 16)

(** Build the prefix of the schedule up to length m, starting from prefix of length n.
    Returns the prefix of length m such that schedule_step on it gives the same
    final 64-word schedule. *)
let rec schedule_prefix_upto (prefix : seq UInt32.t)
                             (n : nat{16 <= n /\ n <= 64 /\ Seq.length prefix = n})
                             (m : nat{n <= m /\ m <= 64})
    : Tot (s:seq UInt32.t{Seq.length s = m}) (decreases (m - n)) =
  if n = m then prefix
  else
    let wt = next_schedule_word prefix n in
    let prefix' = Seq.snoc prefix wt in
    schedule_prefix_upto prefix' (n + 1) m

(** schedule_step from prefix n equals schedule_step from any extended prefix m. *)
val schedule_step_from_prefix : prefix:seq UInt32.t
    -> n:nat{16 <= n /\ n <= 64 /\ Seq.length prefix = n}
    -> m:nat{n <= m /\ m <= 64}
    -> Lemma (ensures schedule_step prefix n ==
                     schedule_step (schedule_prefix_upto prefix n m) m)
             (decreases (m - n))
let rec schedule_step_from_prefix prefix n m =
  if n = m then ()
  else begin
    let wt = next_schedule_word prefix n in
    let prefix' = Seq.snoc prefix wt in
    (* schedule_step prefix n = schedule_step prefix' (n+1) by definition *)
    (* schedule_prefix_upto prefix n m = schedule_prefix_upto prefix' (n+1) m by definition *)
    schedule_step_from_prefix prefix' (n + 1) m
  end

(** schedule_prefix_upto composes: going from n to m, then m to k,
    equals going directly from n to k. *)
val schedule_prefix_upto_compose : prefix:seq UInt32.t
    -> n:nat{16 <= n /\ n <= 64 /\ Seq.length prefix = n}
    -> m:nat{n <= m /\ m <= 64}
    -> k:nat{m <= k /\ k <= 64}
    -> Lemma (ensures schedule_prefix_upto (schedule_prefix_upto prefix n m) m k ==
                     schedule_prefix_upto prefix n k)
             (decreases (m - n))
let rec schedule_prefix_upto_compose prefix n m k =
  if n = m then ()
  else begin
    let wt = next_schedule_word prefix n in
    let prefix' = Seq.snoc prefix wt in
    schedule_prefix_upto_compose prefix' (n + 1) m k
  end

(* One extension step is schedule_prefix_upto over one word (two unfoldings);
   two and four steps follow by composition, without fuel.  They replace the
   fuel-60 proofs of the three chunk lemmas below (2026-12-15). *)
#push-options "--fuel 2 --ifuel 1"
val extend_schedule_prefix_is_upto : prefix:seq UInt32.t
    -> t:nat{16 <= t /\ t < 64 /\ Seq.length prefix = t}
    -> Lemma (extend_schedule_prefix prefix t == schedule_prefix_upto prefix t (t + 1))
let extend_schedule_prefix_is_upto prefix t = ()
#pop-options

#push-options "--fuel 0 --ifuel 1"
val extend_schedule_prefix2_is_upto : prefix:seq UInt32.t
    -> t:nat{16 <= t /\ t <= 62 /\ Seq.length prefix = t}
    -> Lemma (extend_schedule_prefix2 prefix t == schedule_prefix_upto prefix t (t + 2))
let extend_schedule_prefix2_is_upto prefix t =
  let p1 = extend_schedule_prefix prefix t in
  extend_schedule_prefix_is_upto prefix t;
  extend_schedule_prefix_is_upto p1 (t + 1);
  schedule_prefix_upto_compose prefix t (t + 1) (t + 2)

val extend_schedule_prefix4_is_upto : prefix:seq UInt32.t
    -> t:nat{16 <= t /\ t <= 60 /\ Seq.length prefix = t}
    -> Lemma (extend_schedule_prefix4 prefix t == schedule_prefix_upto prefix t (t + 4))
let extend_schedule_prefix4_is_upto prefix t =
  let p2 = extend_schedule_prefix2 prefix t in
  extend_schedule_prefix2_is_upto prefix t;
  extend_schedule_prefix2_is_upto p2 (t + 2);
  schedule_prefix_upto_compose prefix t (t + 2) (t + 4)
#pop-options

(** The chunk-based schedule_prefix32 equals schedule_step from 16 to 32. *)
val schedule_prefix32_eq : prefix:seq UInt32.t{Seq.length prefix = 16}
    -> Lemma (schedule_prefix32 prefix == schedule_prefix_upto prefix 16 32)
#push-options "--fuel 0 --ifuel 1"
let schedule_prefix32_eq prefix =
  let p4 = extend_schedule_prefix4 prefix 16 in
  let p8 = extend_schedule_prefix4 p4 20 in
  let p12 = extend_schedule_prefix4 p8 24 in
  extend_schedule_prefix4_is_upto prefix 16;
  extend_schedule_prefix4_is_upto p4 20;
  extend_schedule_prefix4_is_upto p8 24;
  extend_schedule_prefix4_is_upto p12 28;
  schedule_prefix_upto_compose prefix 16 20 24;
  schedule_prefix_upto_compose prefix 16 24 28;
  schedule_prefix_upto_compose prefix 16 28 32
#pop-options

(** The chunk-based schedule_prefix48 equals schedule_prefix_upto from 32 to 48. *)
val schedule_prefix48_eq : prefix:seq UInt32.t{Seq.length prefix = 32}
    -> Lemma (schedule_prefix48 prefix == schedule_prefix_upto prefix 32 48)
#push-options "--fuel 0 --ifuel 1"
let schedule_prefix48_eq prefix =
  let p4 = extend_schedule_prefix4 prefix 32 in
  let p8 = extend_schedule_prefix4 p4 36 in
  let p12 = extend_schedule_prefix4 p8 40 in
  extend_schedule_prefix4_is_upto prefix 32;
  extend_schedule_prefix4_is_upto p4 36;
  extend_schedule_prefix4_is_upto p8 40;
  extend_schedule_prefix4_is_upto p12 44;
  schedule_prefix_upto_compose prefix 32 36 40;
  schedule_prefix_upto_compose prefix 32 40 44;
  schedule_prefix_upto_compose prefix 32 44 48
#pop-options

(** The chunk-based schedule_prefix64 equals schedule_prefix_upto from 48 to 64. *)
val schedule_prefix64_eq : prefix:seq UInt32.t{Seq.length prefix = 48}
    -> Lemma (schedule_prefix64 prefix == schedule_prefix_upto prefix 48 64)
#push-options "--fuel 0 --ifuel 1"
let schedule_prefix64_eq prefix =
  let p4 = extend_schedule_prefix4 prefix 48 in
  let p8 = extend_schedule_prefix4 p4 52 in
  let p12 = extend_schedule_prefix4 p8 56 in
  extend_schedule_prefix4_is_upto prefix 48;
  extend_schedule_prefix4_is_upto p4 52;
  extend_schedule_prefix4_is_upto p8 56;
  extend_schedule_prefix4_is_upto p12 60;
  schedule_prefix_upto_compose prefix 48 52 56;
  schedule_prefix_upto_compose prefix 48 56 60;
  schedule_prefix_upto_compose prefix 48 60 64
#pop-options

(** The full schedule equals schedule_step starting from the initial 16 words.
    Proof: decompose both sides through schedule_prefix_upto, which is the
    step-by-step analogue of both schedule and schedule_step. *)
val schedule_eq_step : block:seq UInt8.t{Seq.length block = block_size}
    -> Lemma (schedule block == schedule_step (initial_schedule_prefix block) 16)
#push-options "--z3rlimit 40000 --fuel 2 --ifuel 0"
let schedule_eq_step block =
  let p16 = initial_schedule_prefix block in
  (* Show: schedule block == schedule_prefix_upto p16 16 64 *)
  schedule_prefix32_eq p16;
  let p32 = schedule_prefix32 p16 in
  assert (p32 == schedule_prefix_upto p16 16 32);
  schedule_prefix48_eq p32;
  let p48 = schedule_prefix48 p32 in
  (* p48 == schedule_prefix_upto p32 32 48 == schedule_prefix_upto (schedule_prefix_upto p16 16 32) 32 48 *)
  schedule_prefix_upto_compose p16 16 32 48;
  assert (p48 == schedule_prefix_upto p16 16 48);
  schedule_prefix64_eq p48;
  let p64 = schedule_prefix64 p48 in
  schedule_prefix_upto_compose p16 16 48 64;
  assert (p64 == schedule_prefix_upto p16 16 64);
  assert (schedule block == p64);
  (* Show: schedule_step p16 16 == schedule_prefix_upto p16 16 64 *)
  schedule_step_from_prefix p16 16 64;
  (* schedule_step p16 16 == schedule_step (schedule_prefix_upto p16 16 64) 64
                           == schedule_prefix_upto p16 16 64  (since schedule_step _ 64 = id) *)
  assert (schedule_step p16 16 == schedule_prefix_upto p16 16 64)
#pop-options

(** Lemma 2b: Schedule words for t = 16..63 satisfy the recursive expansion
    formula from FIPS 180-4 Section 6.2.2:
    W[t] = sigma1(W[t-2]) + W[t-7] + sigma0(W[t-15]) + W[t-16]    (mod 2^32)
    Z3-discharged via inductive snoc-preservation over schedule_step. *)
#push-options "--fuel 0 --ifuel 1"
val schedule_high_words_spec : block:seq UInt8.t{Seq.length block = block_size}
    -> t:nat{16 <= t /\ t < 64}
    -> Lemma (
         let w = schedule block in
         Seq.index w t ==
           UInt32.add_mod
             (UInt32.add_mod (ssig1 (Seq.index w (t - 2))) (Seq.index w (t - 7)))
             (UInt32.add_mod (ssig0 (Seq.index w (t - 15))) (Seq.index w (t - 16)))
       )
let schedule_high_words_spec block t =
  let p16 = initial_schedule_prefix block in
  schedule_eq_step block;
  (* schedule block == schedule_step p16 16 *)
  (* Build the prefix of length t from schedule_step *)
  let prefix_t = schedule_prefix_upto p16 16 t in
  (* schedule_step p16 16 == schedule_step prefix_t t *)
  schedule_step_from_prefix p16 16 t;
  (* Now use schedule_step_new_word on prefix_t *)
  schedule_step_new_word prefix_t t
#pop-options

(** Helper for Lemma 3, over any two states: index i of the fold-back is
    the sum of the two words at i.  Stated on abstract h and wv, so no query
    unfolds the rounds or the message schedule. *)
private val compress_foldback_index : h:hash_state -> wv:hash_state -> (i:nat{i < 8})
    -> Lemma (Seq.index (compress_foldback h wv) i ==
              UInt32.add_mod (Seq.index h i) (Seq.index wv i))
#push-options "--fuel 0 --ifuel 1"
let compress_foldback_index h wv i =
  let l = [UInt32.add_mod (Seq.index h 0) (Seq.index wv 0);
           UInt32.add_mod (Seq.index h 1) (Seq.index wv 1);
           UInt32.add_mod (Seq.index h 2) (Seq.index wv 2);
           UInt32.add_mod (Seq.index h 3) (Seq.index wv 3);
           UInt32.add_mod (Seq.index h 4) (Seq.index wv 4);
           UInt32.add_mod (Seq.index h 5) (Seq.index wv 5);
           UInt32.add_mod (Seq.index h 6) (Seq.index wv 6);
           UInt32.add_mod (Seq.index h 7) (Seq.index wv 7)] in
  assert_norm (List.Tot.length l = 8);
  assert (compress_foldback h wv == Seq.seq_of_list l);
  FStar.Seq.Properties.lemma_seq_of_list_index l i;
  (* one case per index, reduced by the normaliser *)
  match i with
  | 0 -> assert_norm (List.Tot.index l 0 == UInt32.add_mod (Seq.index h 0) (Seq.index wv 0))
  | 1 -> assert_norm (List.Tot.index l 1 == UInt32.add_mod (Seq.index h 1) (Seq.index wv 1))
  | 2 -> assert_norm (List.Tot.index l 2 == UInt32.add_mod (Seq.index h 2) (Seq.index wv 2))
  | 3 -> assert_norm (List.Tot.index l 3 == UInt32.add_mod (Seq.index h 3) (Seq.index wv 3))
  | 4 -> assert_norm (List.Tot.index l 4 == UInt32.add_mod (Seq.index h 4) (Seq.index wv 4))
  | 5 -> assert_norm (List.Tot.index l 5 == UInt32.add_mod (Seq.index h 5) (Seq.index wv 5))
  | 6 -> assert_norm (List.Tot.index l 6 == UInt32.add_mod (Seq.index h 6) (Seq.index wv 6))
  | 7 -> assert_norm (List.Tot.index l 7 == UInt32.add_mod (Seq.index h 7) (Seq.index wv 7))
  | _ -> ()
#pop-options

(** Lemma 3: The compression function output at each index equals
    initial-hash word + working-state word (mod 2^32).
    compress(h, block)[i] = h[i] + compress_core(h, block)[i]  for each i < 8.
    This witnesses that compress_foldback is the correct finalisation step.
    compress is defined as: let wv = compress_core h block in compress_foldback h wv
    and compress_foldback computes add_mod component-wise. *)
val compress_is_foldback_of_rounds : h:hash_state
    -> block:seq UInt8.t{Seq.length block = block_size}
    -> (i:nat{i < 8})
    -> Lemma (
         Seq.index (compress h block) i ==
         UInt32.add_mod (Seq.index h i) (Seq.index (compress_core h block) i)
       )
#push-options "--fuel 0 --ifuel 0"
let compress_is_foldback_of_rounds h block i =
  (* compress h block = compress_foldback h (compress_core h block) by
     definition; the helper gives index i of any fold-back, so the rounds
     and the schedule stay folded. *)
  compress_foldback_index h (compress_core h block) i
#pop-options
