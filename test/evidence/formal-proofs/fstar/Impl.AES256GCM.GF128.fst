(**
 * Impl.AES256GCM.GF128 -- constant-time multiplication in GF(2^128)
 * (M36B.10, owner decision T09 option c).
 *
 * SP 800-38D Section 6.3 multiplication: for i = 0..127, XOR V into Z when
 * bit i of X is set, then shift V right, reducing with R = 0xe1000000...
 * when the bit shifted out is 1.  Both conditional steps are performed with
 * arithmetic masks (all ones / all zero), so there is no branch and no
 * table access that depends on secret data; only the public loop index
 * selects the half of X that is read.
 *
 * [gf_mul_ct_loop_eq] proves the loop equal, step by step, to the
 * specification's own loop [Spec.GaloisField.gf_mul_loop].
 *
 * Reference: NIST SP 800-38D Section 6.3.  Not yet independently reviewed
 * (ASSURANCE_PENDING).
 *)
module Impl.AES256GCM.GF128

#set-options "--z3rlimit 2000 --fuel 8 --ifuel 8"

open FStar.UInt64
open FStar.UInt32

module G = Spec.GaloisField
module CT = Impl.AES256GCM.CT

(** The bit of [x] selected by the loop index, as a mask.  Bit i of the
    128-bit element (MSB-first) lives in the high word for i < 64 and in
    the low word otherwise; only the loop index selects which. *)
let xbit_mask ((xh, xl) : G.gf128) (i : nat{i < 128}) : UInt64.t =
  if i < 64 then
    CT.mask64 (UInt64.shift_right xh (UInt32.uint_to_t (63 - i)))
  else
    CT.mask64 (UInt64.shift_right xl (UInt32.uint_to_t (127 - i)))

val xbit_mask_test : x:G.gf128 -> i:nat{i < 128}
  -> Lemma ((UInt64.v (CT.bit64 (xbit_mask x i)) = 1) <==> G.gf_test_bit x i)
let xbit_mask_test x i = ()

(** Right shift by one with reduction, on masks.  [carry] is bit 0 of the
    high word (it moves to the top of the low word); [red] is bit 0 of the
    low word (it selects the reduction polynomial). *)
let gf_shift_right_ct ((vh, vl) : G.gf128) : G.gf128 =
  let carry = CT.mask64 vh in
  let red   = CT.mask64 vl in
  let nyh = UInt64.shift_right vh 1ul in
  let nyl = UInt64.logor (UInt64.shift_right vl 1ul)
                           (UInt64.logand carry 0x8000000000000000uL) in
  (UInt64.logxor nyh (UInt64.logand red G.r_poly), nyl)

(** The constant-time multiplication loop. *)
val gf_mul_ct_loop : x:G.gf128 -> i:nat{i <= 128} -> z:G.gf128 -> v:G.gf128
  -> Tot G.gf128 (decreases (128 - i))
let rec gf_mul_ct_loop x i z v =
  if i >= 128 then
    z
  else
    let m = xbit_mask x i in
    let (zh, zl) = z in
    let (vh, vl) = v in
    let z' = (CT.cxor64 m zh vh, CT.cxor64 m zl vl) in
    gf_mul_ct_loop x (i + 1) z' (gf_shift_right_ct v)

(** The loop is the specification's loop at every index. *)
val gf_mul_ct_loop_eq : x:G.gf128 -> i:nat{i <= 128} -> z:G.gf128 -> v:G.gf128
  -> Lemma (ensures gf_mul_ct_loop x i z v == G.gf_mul_loop x i z v)
           (decreases (128 - i))
let rec gf_mul_ct_loop_eq x i z v =
  if i >= 128 then
    ()
  else
    let m = xbit_mask x i in
    let (zh, zl) = z in
    let (vh, vl) = v in
    xbit_mask_test x i;
    CT.cxor64_eq m zh vh;
    CT.cxor64_eq m zl vl;
    let z' = (CT.cxor64 m zh vh, CT.cxor64 m zl vl) in
    assert (z' == (if G.gf_test_bit x i then G.gf_xor z v else z));
    (* [gf_shift_right_ct v] is the specification's shift, reduced when the
       bit shifted out of the low word is 1. *)
    let v' = G.gf_shift_right v in
    let (vh', vl') = v' in
    assert (gf_shift_right_ct v ==
              (if UInt64.v (UInt64.logand vl 1uL) = 1
               then (UInt64.logxor vh' G.r_poly, vl')
               else v'));
    gf_mul_ct_loop_eq x (i + 1) z' (gf_shift_right_ct v)

let gf_mul_ct (x : G.gf128) (y : G.gf128) : G.gf128 =
  gf_mul_ct_loop x 0 G.gf_zero y

(** Top-level refinement: the constant-time product is [Spec.GaloisField.gf_mul]. *)
val gf_mul_ct_eq : x:G.gf128 -> y:G.gf128 -> Lemma (gf_mul_ct x y == G.gf_mul x y)
let gf_mul_ct_eq x y = gf_mul_ct_loop_eq x 0 G.gf_zero y
