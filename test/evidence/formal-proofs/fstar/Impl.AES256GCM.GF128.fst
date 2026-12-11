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
 * specification's own loop [Spec.GaloisField.gf_mul_loop];
 * [gf_mul_ct_eq] is the top-level refinement.
 *
 * Proof discipline: the two loops are related by induction on the index,
 * and each step is split into three lemmas so that no single query has to
 * discover the bit arithmetic and the induction together:
 * [xbit_mask_test] (the mask is set exactly when the specification tests
 * the bit), [zstep_eq] (the masked XOR is the specification's conditional
 * XOR) and [shift_ct_eq] (the masked shift is the specification's shift
 * with its reduction).  The loop lemma then only joins them and applies
 * the induction hypothesis.  As one query the step did not finish (2400 s
 * at fuel 8); with the split the whole module takes about 20 s.
 * Machine-integer facts come from the explicit lemmas of
 * [Spec.UIntFacts] and [Impl.AES256GCM.CT] (no bit-vector theory).
 *
 * Reference: NIST SP 800-38D Section 6.3.  Not yet independently reviewed
 * (ASSURANCE_PENDING).
 *)
module Impl.AES256GCM.GF128

#set-options "--z3rlimit 60 --fuel 2 --ifuel 1"

open FStar.UInt64
open FStar.UInt32

module G  = Spec.GaloisField
module CT = Impl.AES256GCM.CT
module F  = Spec.UIntFacts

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

(** The specification's conditional XOR, in the shape the loop uses. *)
val zstep_eq : x:G.gf128 -> i:nat{i < 128}
  -> zh:UInt64.t -> zl:UInt64.t -> vh:UInt64.t -> vl:UInt64.t
  -> Lemma ((CT.cxor64 (xbit_mask x i) zh vh, CT.cxor64 (xbit_mask x i) zl vl)
            == (if G.gf_test_bit x i then G.gf_xor (zh, zl) (vh, vl) else (zh, zl)))
let zstep_eq x i zh zl vh vl =
  xbit_mask_test x i;
  CT.cxor64_eq (xbit_mask x i) zh vh;
  CT.cxor64_eq (xbit_mask x i) zl vl;
  if G.gf_test_bit x i then () else ()

(** The masked shift is the specification's shift with its reduction. *)
val shift_ct_eq : vh:UInt64.t -> vl:UInt64.t
  -> Lemma (gf_shift_right_ct (vh, vl) ==
              (if UInt64.v (UInt64.logand vl 1uL) = 1
               then (UInt64.logxor (UInt64.shift_right vh 1ul) G.r_poly,
                     UInt64.logor (UInt64.shift_right vl 1ul)
                       (if UInt64.v (UInt64.logand vh 1uL) = 1
                        then 0x8000000000000000uL else 0uL))
               else G.gf_shift_right (vh, vl)))
let shift_ct_eq vh vl =
  (* [and_mask64'] is the form with the mask as the first argument, which
     is how [gf_shift_right_ct] writes both of its selections. *)
  CT.and_mask64' vh 0x8000000000000000uL;
  CT.and_mask64' vl G.r_poly;
  F.v64_logxor_0 (UInt64.shift_right vh 1ul);
  F.v64_logor_0 (UInt64.shift_right vl 1ul);
  if UInt64.v (UInt64.logand vl 1uL) = 1 then () else ();
  if UInt64.v (UInt64.logand vh 1uL) = 1 then () else ()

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
    let z' = (CT.cxor64 m zh vh, CT.cxor64 m zl vl) in
    let v'' = gf_shift_right_ct v in
    zstep_eq x i zh zl vh vl;
    shift_ct_eq vh vl;
    assert (z' == (if G.gf_test_bit x i then G.gf_xor z v else z));
    assert (v'' == (if UInt64.v (UInt64.logand vl 1uL) = 1
                    then (UInt64.logxor (UInt64.shift_right vh 1ul) G.r_poly,
                          UInt64.logor (UInt64.shift_right vl 1ul)
                            (if UInt64.v (UInt64.logand vh 1uL) = 1
                             then 0x8000000000000000uL else 0uL))
                    else G.gf_shift_right v));
    gf_mul_ct_loop_eq x (i + 1) z' v''

let gf_mul_ct (x : G.gf128) (y : G.gf128) : G.gf128 =
  gf_mul_ct_loop x 0 G.gf_zero y

(** Top-level refinement: the constant-time product is [Spec.GaloisField.gf_mul]. *)
val gf_mul_ct_eq : x:G.gf128 -> y:G.gf128 -> Lemma (gf_mul_ct x y == G.gf_mul x y)
let gf_mul_ct_eq x y = gf_mul_ct_loop_eq x 0 G.gf_zero y
