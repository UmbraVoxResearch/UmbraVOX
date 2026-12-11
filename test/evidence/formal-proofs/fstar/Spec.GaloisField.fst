(**
 * Spec.GaloisField -- GF(2^128) arithmetic for GCM
 *
 * This module specifies GF(2^128) operations used by the GHASH function
 * in AES-GCM (NIST SP 800-38D).  The field is defined by the irreducible
 * polynomial x^128 + x^7 + x^2 + x + 1 (the "GCM polynomial").
 *
 * Elements are represented as pairs of UInt64 (high, low) in MSB-first
 * bit ordering, matching the Haskell implementation in
 * src/UmbraVox/Crypto/GCM.hs.
 *
 * Reference: NIST SP 800-38D, Section 6.3
 *)
module Spec.GaloisField

(* Fuel 0 by default (see Spec.AES256): recursive functions stay opaque; the
   loop proofs below locally allow the unfoldings they need. *)
#set-options "--z3rlimit 400 --fuel 0 --ifuel 0"

open FStar.Seq
open FStar.UInt8
open FStar.UInt64
open FStar.Mul
open FStar.Math.Lemmas
module U = FStar.UInt
module F = Spec.UIntFacts

(** -------------------------------------------------------------------- **)
(** GF(2^128) element representation                                     **)
(** -------------------------------------------------------------------- **)

(** A GF(2^128) element as (high 64 bits, low 64 bits).
    Bit ordering is MSB-first per the NIST specification. *)
type gf128 = UInt64.t & UInt64.t

let gf_zero : gf128 = (0uL, 0uL)

(** The reduction polynomial R = 0xe1 || 0^120.
    This encodes x^7 + x^2 + x + 1 shifted to the MSB position,
    representing the feedback when the LSB of Y is 1 during
    multiplication. *)
let r_poly : UInt64.t = 0xe100000000000000uL

(** -------------------------------------------------------------------- **)
(** Conversions between byte sequences and GF(2^128) elements            **)
(** -------------------------------------------------------------------- **)

(** Byte [k] of [w], most significant byte first ([k = 0] holds bits
    63..56) -- the same convention as [Spec.UIntFacts.byte64_k]. *)
let byte64 (w : UInt64.t) (k : nat{k < 8}) : UInt8.t =
  FStar.Int.Cast.uint64_to_uint8 (UInt64.shift_right w (UInt32.uint_to_t (8 * (7 - k))))

(** The eight bytes of [w], most significant first.  Built with [Seq.init]
    so that [Seq.init_index_] gives each byte to the SMT solver without
    unfolding, and so that the kernel normalizer can evaluate it. *)
let uint64_to_be_bytes (w : UInt64.t) : (s:seq UInt8.t{Seq.length s = 8}) =
  Seq.init 8 (fun k -> byte64 w k)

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

(** Convert a 16-byte sequence to a GF(2^128) element *)
val bs_to_gf : b:seq UInt8.t{Seq.length b = 16} -> Tot gf128
let bs_to_gf (b : seq UInt8.t{Seq.length b = 16}) : gf128 =
  (be_bytes_to_uint64 b 0, be_bytes_to_uint64 b 8)

(** Convert a GF(2^128) element to a 16-byte sequence.
    append of two 8-byte sequences has length 8+8 = 16. *)
val gf_to_bs : gf128 -> Tot (s:seq UInt8.t{Seq.length s = 16})
let gf_to_bs ((hi, lo) : gf128) : (s:seq UInt8.t{Seq.length s = 16}) =
  let hi_bytes = uint64_to_be_bytes hi in
  let lo_bytes = uint64_to_be_bytes lo in
  (* Seq.length hi_bytes = 8 and Seq.length lo_bytes = 8 by return type of
     uint64_to_be_bytes; Seq.length (append a b) = length a + length b *)
  Seq.append hi_bytes lo_bytes

(** -------------------------------------------------------------------- **)
(** GF(2^128) XOR                                                        **)
(** -------------------------------------------------------------------- **)

let gf_xor ((ah, al) : gf128) ((bh, bl) : gf128) : gf128 =
  (UInt64.logxor ah bh, UInt64.logxor al bl)

(** -------------------------------------------------------------------- **)
(** GF(2^128) multiplication (schoolbook, MSB-first per NIST)            **)
(**                                                                       **)
(** Algorithm per SP 800-38D Section 6.3:                                **)
(** For i = 0 to 127:                                                    **)
(**   if x_i = 1 then Z <- Z XOR V                                      **)
(**   if v_127 = 0 then V <- rightshift(V)                               **)
(**   else V <- rightshift(V) XOR R                                      **)
(** -------------------------------------------------------------------- **)

(** Test bit i of a GF(2^128) element (MSB-first ordering) *)
let gf_test_bit ((xh, xl) : gf128) (i : nat{i < 128}) : bool =
  if i < 64 then
    UInt64.v (UInt64.logand (UInt64.shift_right xh (UInt32.uint_to_t (63 - i)))
                            1uL) = 1
  else
    UInt64.v (UInt64.logand (UInt64.shift_right xl (UInt32.uint_to_t (127 - i)))
                            1uL) = 1

(** Right-shift a GF(2^128) element by 1 bit *)
let gf_shift_right ((yh, yl) : gf128) : gf128 =
  let nyh = UInt64.shift_right yh 1ul in
  let nyl = UInt64.logor (UInt64.shift_right yl 1ul)
              (if UInt64.v (UInt64.logand yh 1uL) = 1
               then 0x8000000000000000uL
               else 0uL) in
  (nyh, nyl)

(** Inner loop of GF(2^128) multiplication, defined at top level for proof access *)
let rec gf_mul_loop (x : gf128) (i : nat) (z : gf128) (v : gf128)
    : Tot gf128 (decreases (128 - i)) =
  if i >= 128 then z
  else
    let z' = if gf_test_bit x i then gf_xor z v else z in
    let (vh, vl) = v in
    let lsb = UInt64.v (UInt64.logand vl 1uL) = 1 in
    let v' = gf_shift_right v in
    let v'' = if lsb then
                let (vh', vl') = v' in
                (UInt64.logxor vh' r_poly, vl')
              else v' in
    gf_mul_loop x (i + 1) z' v''

val gf_mul : gf128 -> gf128 -> Tot gf128
let gf_mul (x : gf128) (y : gf128) : gf128 =
  gf_mul_loop x 0 gf_zero y

(** -------------------------------------------------------------------- **)
(** Properties of GF(2^128) operations                                   **)
(** -------------------------------------------------------------------- **)

(** XOR is commutative — follows from UInt64.logxor commutativity *)
val gf_xor_comm : a:gf128 -> b:gf128
    -> Lemma (gf_xor a b == gf_xor b a)
let gf_xor_comm (ah, al) (bh, bl) =
  UInt.logxor_commutative #64 (UInt64.v ah) (UInt64.v bh);
  UInt.logxor_commutative #64 (UInt64.v al) (UInt64.v bl)

(** XOR is associative — follows from UInt64.logxor associativity *)
val gf_xor_assoc : a:gf128 -> b:gf128 -> c:gf128
    -> Lemma (gf_xor a (gf_xor b c) == gf_xor (gf_xor a b) c)
let gf_xor_assoc (ah, al) (bh, bl) (ch, cl) =
  UInt.logxor_associative #64 (UInt64.v ah) (UInt64.v bh) (UInt64.v ch);
  UInt.logxor_associative #64 (UInt64.v al) (UInt64.v bl) (UInt64.v cl)

(** Zero is the identity for XOR — logxor a 0 = a *)
val gf_xor_zero_identity : a:gf128
    -> Lemma (gf_xor a gf_zero == a)
let gf_xor_zero_identity (ah, al) =
  UInt.logxor_lemma_1 #64 (UInt64.v ah);
  UInt.logxor_lemma_1 #64 (UInt64.v al)

(** Self-XOR yields zero — logxor a a = 0 *)
val gf_xor_self_zero : a:gf128
    -> Lemma (gf_xor a a == gf_zero)
let gf_xor_self_zero (ah, al) =
  UInt.logxor_self #64 (UInt64.v ah);
  UInt.logxor_self #64 (UInt64.v al)

(** Multiplication by zero yields zero.

    gf_mul a gf_zero = gf_mul_loop a 0 gf_zero gf_zero.
    At every iteration: v = gf_zero stays zero (shift_right of zero is zero,
    lsb is 0), and z XOR gf_zero = z, so z never changes from gf_zero. *)

(** Helper: gf_shift_right of zero is zero *)
private let gf_shift_right_zero_lemma () : Lemma (gf_shift_right gf_zero == gf_zero) =
  assert_norm (gf_shift_right gf_zero == gf_zero)

(** Helper: lsb of gf_zero's low word is 0 *)
private let gf_zero_lsb_lemma ()
    : Lemma (UInt64.v (UInt64.logand (snd gf_zero) 1uL) = 0) =
  assert_norm (UInt64.v (UInt64.logand 0uL 1uL) = 0)

(** Helper: when v = gf_zero, gf_mul_loop returns z unchanged *)
#push-options "--z3rlimit 400 --fuel 1 --ifuel 0"
private let rec gf_mul_loop_zero_v (x:gf128) (i:nat{i <= 128}) (z:gf128)
    : Lemma
      (ensures gf_mul_loop x i z gf_zero == z)
      (decreases (128 - i)) =
  if i >= 128 then ()
  else begin
    (* v = gf_zero = (0uL, 0uL):
       - z' = if gf_test_bit x i then gf_xor z gf_zero else z
         In both cases z' == z (gf_xor_zero_identity)
       - lsb = UInt64.v (logand 0uL 1uL) = 1, which is false
       - v' = gf_shift_right gf_zero = gf_zero
       - v'' = v' = gf_zero (since lsb is false)
       So: gf_mul_loop x (i+1) z gf_zero == z by IH *)
    gf_xor_zero_identity z;
    gf_shift_right_zero_lemma ();
    gf_zero_lsb_lemma ();
    gf_mul_loop_zero_v x (i + 1) z
  end
#pop-options

val gf_mul_zero : a:gf128
    -> Lemma (gf_mul a gf_zero == gf_zero)
let gf_mul_zero a =
  gf_mul_loop_zero_v a 0 gf_zero

(** Commutativity of multiplication in GF(2^128) is NOT proved here.

    [gf_mul] is defined by the NIST SP 800-38D Algorithm 6.3 loop, which is
    asymmetric in its two operands (the bits of [x] are scanned while [v]
    is shifted).  Commutativity is a theorem of the polynomial ring
    GF(2)[x]/(x^128 + x^7 + x^2 + x + 1); proving it for this loop requires
    that algebraic development and is not needed by the GCM specification
    or by the implementation refinement (which never swaps operands).  An
    earlier version of this module stated [gf_mul_comm] with an empty
    proof body, which F* cannot discharge; it has been removed rather than
    kept as an unproved claim (M36B.10 review finding). *)

(** Left-distributivity of multiplication over XOR in GF(2^128):
    gf_mul (gf_xor a b) h == gf_xor (gf_mul a h) (gf_mul b h)

    Proof by induction on the 128-iteration loop.  The key invariant:
    at each step i, the v-values are identical across all three computations
    (they depend only on h), and the z-accumulator of the combined computation
    equals the XOR of the individual z-accumulators.

    At step i: gf_test_bit (gf_xor a b) i determines whether z_ab is XORed with v.
    For a: gf_test_bit a i.  For b: gf_test_bit b i.
    Case analysis on (bit_a, bit_b):
      (0,0): none selected.  z_ab unchanged, z_a unchanged, z_b unchanged.  Invariant holds.
      (1,1): XOR bit = 0.  z_ab unchanged, z_a XOR v, z_b XOR v.
             gf_xor (gf_xor z_a v) (gf_xor z_b v) = gf_xor z_a z_b = z_ab.  Holds.
      (1,0): XOR bit = 1.  z_ab XOR v, z_a XOR v, z_b unchanged.
             gf_xor (gf_xor z_a v) z_b = gf_xor (gf_xor z_a z_b) v = gf_xor z_ab v.  Holds.
      (0,1): symmetric to (1,0). *)

(** Helper: gf_test_bit distributes over gf_xor as XOR of individual bits.
    Proof: bit [i] of [a XOR b] is [v (logand (shift_right (logxor ah bh) k) 1)]
    with [k = 63 - i]; [gf_test_bit a i] is the same expression on [ah].
    [F.v64_logxor_shift_right] pushes the XOR through the shift, then
    [F.v64_lsb_xor] through the [logand 1], and [F.xor_bit] converts the
    XOR of the two bits (each in {0,1} by [F.v64_logand_1]) into the
    statement that exactly one of them is 1. *)
#push-options "--z3rlimit 400 --fuel 1 --ifuel 0"
private val gf_test_bit_xor : a:gf128 -> b:gf128 -> i:nat{i < 128}
    -> Lemma (gf_test_bit (gf_xor a b) i = (gf_test_bit a i <> gf_test_bit b i))
private let gf_test_bit_xor (ah, al) (bh, bl) i =
  if i < 64 then
    let k = UInt32.uint_to_t (63 - i) in
    let a = UInt64.shift_right ah k in
    let b = UInt64.shift_right bh k in
    F.v64_logxor_shift_right ah bh k;
    UInt64.v_inj (UInt64.shift_right (UInt64.logxor ah bh) k) (UInt64.logxor a b);
    F.v64_lsb_xor a b;
    F.v64_logand_1 a;
    F.v64_logand_1 b;
    F.xor_bit #64 (UInt64.v (UInt64.logand a 1uL)) (UInt64.v (UInt64.logand b 1uL))
  else
    let k = UInt32.uint_to_t (127 - i) in
    let a = UInt64.shift_right al k in
    let b = UInt64.shift_right bl k in
    F.v64_logxor_shift_right al bl k;
    UInt64.v_inj (UInt64.shift_right (UInt64.logxor al bl) k) (UInt64.logxor a b);
    F.v64_lsb_xor a b;
    F.v64_logand_1 a;
    F.v64_logand_1 b;
    F.xor_bit #64 (UInt64.v (UInt64.logand a 1uL)) (UInt64.v (UInt64.logand b 1uL))
#pop-options

(** Core inductive lemma: the loop invariant for distributivity *)
#push-options "--z3rlimit 400 --fuel 1 --ifuel 0"
private let rec gf_mul_loop_distributive
    (a b : gf128) (h : gf128) (i : nat{i <= 128})
    (za zb : gf128) (v : gf128)
    : Lemma
      (ensures
        gf_mul_loop (gf_xor a b) i (gf_xor za zb) v ==
        gf_xor (gf_mul_loop a i za v) (gf_mul_loop b i zb v))
      (decreases (128 - i)) =
  if i >= 128 then ()
  else begin
    let ab = gf_xor a b in
    gf_test_bit_xor a b i;
    let bit_a = gf_test_bit a i in
    let bit_b = gf_test_bit b i in
    let bit_ab = gf_test_bit ab i in
    (* Compute next z-accumulators *)
    let za' = if bit_a then gf_xor za v else za in
    let zb' = if bit_b then gf_xor zb v else zb in
    let zab = gf_xor za zb in
    let zab' = if bit_ab then gf_xor zab v else zab in
    (* Show: zab' == gf_xor za' zb' by case analysis on (bit_a, bit_b) *)
    (* bit_ab = (bit_a <> bit_b) *)
    (if bit_a && bit_b then begin
      (* bit_ab = false. zab' = zab = gf_xor za zb.
         za' = gf_xor za v, zb' = gf_xor zb v.
         Need: gf_xor za zb == gf_xor (gf_xor za v) (gf_xor zb v)
         Chain: RHS == gf_xor za (gf_xor v (gf_xor zb v))    [assoc]
                     == gf_xor za (gf_xor (gf_xor v zb) v)    [assoc on inner]
                     == gf_xor za (gf_xor (gf_xor zb v) v)    [comm v zb]
                     == gf_xor za (gf_xor zb (gf_xor v v))    [assoc on inner]
                     == gf_xor za (gf_xor zb gf_zero)          [self-zero]
                     == gf_xor za zb                            [zero identity] *)
      gf_xor_assoc za v (gf_xor zb v);
      gf_xor_assoc v zb v;
      gf_xor_comm v zb;
      gf_xor_assoc zb v v;
      gf_xor_self_zero v;
      gf_xor_zero_identity zb
    end else if bit_a && not bit_b then begin
      (* bit_ab = true. zab' = gf_xor (gf_xor za zb) v.
         za' = gf_xor za v, zb' = zb.
         Need: gf_xor (gf_xor za zb) v == gf_xor (gf_xor za v) zb
         Chain: gf_xor (gf_xor za v) zb == gf_xor za (gf_xor v zb) [assoc]
                                         == gf_xor za (gf_xor zb v) [comm v zb]
                                         == gf_xor (gf_xor za zb) v [assoc] *)
      gf_xor_assoc za v zb;
      gf_xor_comm v zb;
      gf_xor_assoc za zb v
    end else if not bit_a && bit_b then begin
      (* bit_ab = true. zab' = gf_xor (gf_xor za zb) v.
         za' = za, zb' = gf_xor zb v.
         Need: gf_xor (gf_xor za zb) v == gf_xor za (gf_xor zb v)
         By assoc: gf_xor za (gf_xor zb v) == gf_xor (gf_xor za zb) v *)
      gf_xor_assoc za zb v
    end else begin
      (* bit_ab = false. zab' = zab = gf_xor za zb, za' = za, zb' = zb. Trivial. *)
      ()
    end);
    (* v evolves identically in all three computations *)
    let (vh, vl) = v in
    let lsb = UInt64.v (UInt64.logand vl 1uL) = 1 in
    let v' = gf_shift_right v in
    let v'' = if lsb then let (vh', vl') = v' in (UInt64.logxor vh' r_poly, vl') else v' in
    (* Recurse with updated accumulators *)
    gf_mul_loop_distributive a b h (i + 1) za' zb' v''
  end
#pop-options

val gf_mul_distributive : a:gf128 -> b:gf128 -> h:gf128
    -> Lemma (gf_mul (gf_xor a b) h == gf_xor (gf_mul a h) (gf_mul b h))
let gf_mul_distributive a b h =
  (* gf_mul x y = gf_mul_loop x 0 gf_zero y.
     Initial condition: gf_xor gf_zero gf_zero == gf_zero *)
  gf_xor_zero_identity gf_zero;
  gf_mul_loop_distributive a b h 0 gf_zero gf_zero h

(** Value of [be_bytes_to_uint64 b i]: the eight bytes it reads, most
    significant first.  Each byte is shifted into place ([F.v_sl64_byte])
    and the parts are combined with [U.logor_disjoint]: the upper part is
    a multiple of [pow2 m], the lower part is below [pow2 m], so their
    OR is their sum.  Exposed to [Spec.GCM], which uses it to prove that
    the byte-to-element conversion commutes with XOR. *)
val v_be_bytes_to_uint64 : b:seq UInt8.t -> i:nat{i + 8 <= Seq.length b}
  -> Lemma (UInt64.v (be_bytes_to_uint64 b i)
            = UInt8.v (Seq.index b i)       * 72057594037927936
            + UInt8.v (Seq.index b (i + 1)) * 281474976710656
            + UInt8.v (Seq.index b (i + 2)) * 1099511627776
            + UInt8.v (Seq.index b (i + 3)) * 4294967296
            + UInt8.v (Seq.index b (i + 4)) * 16777216
            + UInt8.v (Seq.index b (i + 5)) * 65536
            + UInt8.v (Seq.index b (i + 6)) * 256
            + UInt8.v (Seq.index b (i + 7)))
(* The inverse structure of [be_bytes_to_uint64]: the eight parts are
   pairwise disjoint, so every OR is a sum.  Each step is an explicit
   side condition: a part scaled by [pow2 s] is a multiple of every
   [pow2 m] with [m <= s] and lies below [pow2 (s + 8)]. *)
private val mod_mul_pow2 : c:nat -> m:pos -> s:nat{m <= s}
  -> Lemma ((c * pow2 s) % pow2 m == 0)
(* pow2_multiplication_modulo_lemma_1 a b c{c >= b} : (a * pow2 c) % pow2 b = 0;
   instantiate with a = c, b = m, c = s (the scale s is at least m). *)
private let mod_mul_pow2 c m s = pow2_multiplication_modulo_lemma_1 c m s

(** Two multiples of [pow2 m] add to a multiple of [pow2 m].  The last
    argument is the exponent [m], as in [mod_mul_pow2].  (Until M40.77 the
    argument was the modulus itself while every caller passed an exponent,
    so the callers asked for multiples of 48, 16 and 32, which the parts
    are not, and the proof of [v_be_bytes_to_uint64] failed cold; the
    cause was found in M40.76.) *)
private val mod_add_zero : a:nat -> b:nat -> m:pos
  -> Lemma (requires (a % pow2 m == 0 /\ b % pow2 m == 0))
           (ensures ((a + b) % pow2 m == 0))
private let mod_add_zero a b m =
  let n = pow2 m in
  lemma_mod_plus_distr_l a b n;
  lemma_mod_plus_distr_r (a % n) b n;
  small_mod (a % n + b % n) n

(** A byte scaled by [pow2 s] is below [pow2 (s + 8)]; with the exact
    slack [pow2 s] that two such parts with different scales need. *)
private val scaled_byte_bound : c:nat -> s:nat
  -> Lemma (requires (c <= pow2 8 - 1)) (ensures (c * pow2 s <= pow2 (s + 8) - pow2 s))
private let scaled_byte_bound c s = pow2_plus s 8

(** [UInt64.v] of a logor is the logor of the values (explicit projection). *)
private val v64_logor : a:UInt64.t -> b:UInt64.t
  -> Lemma (UInt64.v (UInt64.logor a b) = U.logor (UInt64.v a) (UInt64.v b))
private let v64_logor a b = let z = UInt64.logor a b in ()

let v_be_bytes_to_uint64 b i =
  let open FStar.Int.Cast in
  let b0 = Seq.index b i     in let b1 = Seq.index b (i + 1) in
  let b2 = Seq.index b (i + 2) in let b3 = Seq.index b (i + 3) in
  let b4 = Seq.index b (i + 4) in let b5 = Seq.index b (i + 5) in
  let b6 = Seq.index b (i + 6) in let b7 = Seq.index b (i + 7) in
  let x0 = UInt64.shift_left (uint8_to_uint64 b0) 56ul in
  let x1 = UInt64.shift_left (uint8_to_uint64 b1) 48ul in
  let x2 = UInt64.shift_left (uint8_to_uint64 b2) 40ul in
  let x3 = UInt64.shift_left (uint8_to_uint64 b3) 32ul in
  let x4 = UInt64.shift_left (uint8_to_uint64 b4) 24ul in
  let x5 = UInt64.shift_left (uint8_to_uint64 b5) 16ul in
  let x6 = UInt64.shift_left (uint8_to_uint64 b6) 8ul  in
  let x7 = uint8_to_uint64 b7 in
  (* the literal shift amounts are the injected integers *)
  UInt32.v_inj (UInt32.uint_to_t 56) 56ul;
  UInt32.v_inj (UInt32.uint_to_t 48) 48ul;
  UInt32.v_inj (UInt32.uint_to_t 40) 40ul;
  UInt32.v_inj (UInt32.uint_to_t 32) 32ul;
  UInt32.v_inj (UInt32.uint_to_t 24) 24ul;
  UInt32.v_inj (UInt32.uint_to_t 16) 16ul;
  UInt32.v_inj (UInt32.uint_to_t 8)  8ul;
  (* values of the parts *)
  F.v_sl64_byte b0 7; F.v_sl64_byte b1 6; F.v_sl64_byte b2 5; F.v_sl64_byte b3 4;
  F.v_sl64_byte b4 3; F.v_sl64_byte b5 2; F.v_sl64_byte b6 1; F.v_widen64 b7;
  F.pow2_byte64_positions ();
  U.pow2_values 8;
  (* each byte is below pow2 8: [U.pow2_values 8] and the size of [UInt8.t] *)
  assert (UInt8.v b0 < pow2 8 /\ UInt8.v b1 < pow2 8 /\ UInt8.v b2 < pow2 8 /\ UInt8.v b3 < pow2 8);
  assert (UInt8.v b4 < pow2 8 /\ UInt8.v b5 < pow2 8 /\ UInt8.v b6 < pow2 8);
  scaled_byte_bound (UInt8.v b0) 56; scaled_byte_bound (UInt8.v b1) 48;
  scaled_byte_bound (UInt8.v b2) 40; scaled_byte_bound (UInt8.v b3) 32;
  scaled_byte_bound (UInt8.v b4) 24; scaled_byte_bound (UInt8.v b5) 16;
  scaled_byte_bound (UInt8.v b6) 8;
  (* the ORs are sums: in each pair the upper part is a multiple of
     pow2 m and the lower part is below pow2 m ([U.logor_disjoint]);
     [v64_logor] gives the values of the pairings.  Part [x_k] is
     [b_k * pow2 (8 * k)] ([F.v_sl64_byte]), a multiple of every pow2 m
     with m <= its shift ([mod_mul_pow2]) and at most
     [pow2 (shift + 8) - pow2 shift] ([scaled_byte_bound]). *)
  let yAB   = UInt64.logor x0 x1 in
  let yCD   = UInt64.logor x2 x3 in
  let yABCD = UInt64.logor yAB yCD in
  let yEF   = UInt64.logor x4 x5 in
  let yGH   = UInt64.logor x6 x7 in
  let yEFGH = UInt64.logor yEF yGH in
  v64_logor x0 x1; v64_logor x2 x3; v64_logor x4 x5; v64_logor x6 x7;
  v64_logor yAB yCD; v64_logor yEF yGH;
  (* x0 | x1 (m = 56), x2 | x3 (m = 40), x4 | x5 (m = 24), x6 | x7 (m = 8) *)
  mod_mul_pow2 (UInt8.v b0) 56 56;
  mod_mul_pow2 (UInt8.v b2) 40 40;
  mod_mul_pow2 (UInt8.v b4) 24 24;
  mod_mul_pow2 (UInt8.v b6) 8 8;
  assert (UInt64.v x1 < pow2 56 /\ UInt64.v x3 < pow2 40
          /\ UInt64.v x5 < pow2 24 /\ UInt64.v x7 < pow2 8);
  U.logor_disjoint #64 (UInt64.v x0) (UInt64.v x1) 56;
  U.logor_disjoint #64 (UInt64.v x2) (UInt64.v x3) 40;
  U.logor_disjoint #64 (UInt64.v x4) (UInt64.v x5) 24;
  U.logor_disjoint #64 (UInt64.v x6) (UInt64.v x7) 8;
  (* yAB | yCD: yAB is a multiple of pow2 48 and yCD < pow2 48 *)
  mod_mul_pow2 (UInt8.v b0) 48 56;
  mod_mul_pow2 (UInt8.v b1) 48 48;
  mod_add_zero (UInt64.v x0) (UInt64.v x1) 48;
  assert (UInt64.v yAB % pow2 48 == 0);
  assert (UInt64.v yCD <= pow2 48 - pow2 32 /\ UInt64.v yCD < pow2 48);
  U.logor_disjoint #64 (UInt64.v yAB) (UInt64.v yCD) 48;
  (* yEF | yGH: yEF is a multiple of pow2 16 and yGH < pow2 16 *)
  mod_mul_pow2 (UInt8.v b4) 16 24;
  mod_mul_pow2 (UInt8.v b5) 16 16;
  mod_add_zero (UInt64.v x4) (UInt64.v x5) 16;
  assert (UInt64.v yEF % pow2 16 == 0);
  assert (UInt64.v yGH <= pow2 16 - 1 /\ UInt64.v yGH < pow2 16);
  U.logor_disjoint #64 (UInt64.v yEF) (UInt64.v yGH) 16;
  (* yABCD | yEFGH: yABCD is a multiple of pow2 32 and yEFGH < pow2 32 *)
  mod_mul_pow2 (UInt8.v b0) 32 56;
  mod_mul_pow2 (UInt8.v b1) 32 48;
  mod_add_zero (UInt64.v x0) (UInt64.v x1) 32;
  mod_mul_pow2 (UInt8.v b2) 32 40;
  mod_mul_pow2 (UInt8.v b3) 32 32;
  mod_add_zero (UInt64.v x2) (UInt64.v x3) 32;
  mod_add_zero (UInt64.v yAB) (UInt64.v yCD) 32;
  assert (UInt64.v yAB % pow2 32 == 0 /\ UInt64.v yCD % pow2 32 == 0
          /\ UInt64.v yABCD % pow2 32 == 0);
  assert (UInt64.v yEFGH <= pow2 32 - 1 /\ UInt64.v yEFGH < pow2 32);
  U.logor_disjoint #64 (UInt64.v yABCD) (UInt64.v yEFGH) 32;
  v64_logor yABCD yEFGH

(** Byte [k] of [uint64_to_be_bytes w] is [F.byte64_k w k] (the two
    definitions coincide; [Seq.init_index_] exposes the byte). *)
private val uint64_to_be_bytes_index : w:UInt64.t -> k:nat{k < 8}
  -> Lemma (Seq.index (uint64_to_be_bytes w) k == F.byte64_k w k)
private let uint64_to_be_bytes_index (w:UInt64.t) (k:nat{k < 8}) =
  Seq.init_index_ 8 (fun (j:nat{j < 8}) -> byte64 w j) k

(** Round-trip: bs_to_gf . gf_to_bs = id.

    [gf_to_bs (hi, lo) = append (bytes hi) (bytes lo)]; the bytes of the
    append are resolved with [Seq.lemma_index_app1/app2] and
    [uint64_to_be_bytes_index], the value of each half with
    [v_be_bytes_to_uint64], and the result matches the byte expansion of
    the word, [F.v_word64_of_bytes]. *)
val gf_bs_roundtrip : x:gf128
    -> Lemma (bs_to_gf (gf_to_bs x) == x)
let gf_bs_roundtrip (hi, lo) =
  let hi_bs = uint64_to_be_bytes hi in
  let lo_bs = uint64_to_be_bytes lo in
  let combined = Seq.append hi_bs lo_bs in
  Seq.lemma_index_app1 hi_bs lo_bs 0;
  Seq.lemma_index_app1 hi_bs lo_bs 1;
  Seq.lemma_index_app1 hi_bs lo_bs 2;
  Seq.lemma_index_app1 hi_bs lo_bs 3;
  Seq.lemma_index_app1 hi_bs lo_bs 4;
  Seq.lemma_index_app1 hi_bs lo_bs 5;
  Seq.lemma_index_app1 hi_bs lo_bs 6;
  Seq.lemma_index_app1 hi_bs lo_bs 7;
  Seq.lemma_index_app2 hi_bs lo_bs 8;
  Seq.lemma_index_app2 hi_bs lo_bs 9;
  Seq.lemma_index_app2 hi_bs lo_bs 10;
  Seq.lemma_index_app2 hi_bs lo_bs 11;
  Seq.lemma_index_app2 hi_bs lo_bs 12;
  Seq.lemma_index_app2 hi_bs lo_bs 13;
  Seq.lemma_index_app2 hi_bs lo_bs 14;
  Seq.lemma_index_app2 hi_bs lo_bs 15;
  uint64_to_be_bytes_index hi 0; uint64_to_be_bytes_index hi 1;
  uint64_to_be_bytes_index hi 2; uint64_to_be_bytes_index hi 3;
  uint64_to_be_bytes_index hi 4; uint64_to_be_bytes_index hi 5;
  uint64_to_be_bytes_index hi 6; uint64_to_be_bytes_index hi 7;
  uint64_to_be_bytes_index lo 0; uint64_to_be_bytes_index lo 1;
  uint64_to_be_bytes_index lo 2; uint64_to_be_bytes_index lo 3;
  uint64_to_be_bytes_index lo 4; uint64_to_be_bytes_index lo 5;
  uint64_to_be_bytes_index lo 6; uint64_to_be_bytes_index lo 7;
  F.v_word64_of_bytes hi;
  F.v_word64_of_bytes lo;
  v_be_bytes_to_uint64 combined 0;
  v_be_bytes_to_uint64 combined 8;
  UInt64.v_inj (be_bytes_to_uint64 combined 0) hi;
  UInt64.v_inj (be_bytes_to_uint64 combined 8) lo
