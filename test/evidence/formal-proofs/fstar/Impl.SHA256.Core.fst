(**
 * Impl.SHA256.Core -- the machine-integer SHA-256 compression step of the
 * D06-B charter extraction (FIPS 180-4, Section 6.2.2).
 *
 * Every function here is code that KaRaMeL extracts: machine integers
 * only, no sequence and no unbounded integer.  Each one is related to its
 * counterpart in [Spec.SHA256] by a lemma:
 *   [rotr]           = [UInt32.rotate_right], as shifts and an or, because
 *                      krmllib declares FStar_UInt32_rotate_right but does
 *                      not define it;
 *   [bsig0] ... [ssig1] = [S.bsig0] ... [S.ssig1];
 *   [round8]         = [S.round_step_explicit] on the eight working words
 *                      held in a record ([st8]) instead of a sequence;
 *   [add8]           = [S.compress_foldback].
 *
 * Constant time by construction: additions, rotations, shifts and bitwise
 * operations on 32-bit words; no branch and no memory access here.
 *
 * Reference: FIPS 180-4, Sections 4.1.2 and 6.2.2.  Not yet independently
 * reviewed (ASSURANCE_PENDING).
 *)
module Impl.SHA256.Core

#set-options "--z3rlimit 100 --fuel 1 --ifuel 1"

open FStar.Seq
module S   = Spec.SHA256
module U32 = FStar.UInt32
module UI  = FStar.UInt
module Cl  = FStar.Classical

(** -------------------------------------------------------------------- **)
(** Rotation                                                              **)
(** -------------------------------------------------------------------- **)

(** Rotate right by [s] bits, [0 < s < 32]. *)
inline_for_extraction
let rotr (x : U32.t) (s : U32.t{0 < U32.v s /\ U32.v s < 32}) : U32.t =
  U32.logor (U32.shift_right x s) (U32.shift_left x (U32.sub 32ul s))

(** Bit [i] (most significant first, as in [FStar.UInt.nth]) of both sides
    is bit [(i + 32 - s) % 32] of [x]. *)
val rotr_eq : x:U32.t -> s:U32.t{0 < U32.v s /\ U32.v s < 32}
  -> Lemma (rotr x s == U32.rotate_right x s)
let rotr_eq x s =
  let a = U32.v x in
  let k = U32.v s in
  let lhs = UI.logor #32 (UI.shift_right #32 a k) (UI.shift_left #32 a (32 - k)) in
  let rhs = UI.rotate_right #32 a k in
  let aux (i : nat{i < 32}) : Lemma (UI.nth #32 lhs i = UI.nth #32 rhs i) =
    UI.rotate_right_lemma #32 a k i
  in
  Cl.forall_intro aux;
  UI.nth_lemma #32 lhs rhs;
  U32.v_inj (rotr x s) (U32.rotate_right x s)

(** -------------------------------------------------------------------- **)
(** FIPS 180-4, Section 4.1.2                                             **)
(** -------------------------------------------------------------------- **)

let bsig0 (x : U32.t) : U32.t =
  U32.logxor (rotr x 2ul) (U32.logxor (rotr x 13ul) (rotr x 22ul))

let bsig1 (x : U32.t) : U32.t =
  U32.logxor (rotr x 6ul) (U32.logxor (rotr x 11ul) (rotr x 25ul))

let ssig0 (x : U32.t) : U32.t =
  U32.logxor (rotr x 7ul) (U32.logxor (rotr x 18ul) (U32.shift_right x 3ul))

let ssig1 (x : U32.t) : U32.t =
  U32.logxor (rotr x 17ul) (U32.logxor (rotr x 19ul) (U32.shift_right x 10ul))

val bsig0_eq : x:U32.t -> Lemma (bsig0 x == S.bsig0 x)
let bsig0_eq x =
  rotr_eq x 2ul; rotr_eq x 13ul; rotr_eq x 22ul;
  S.rotr32_rotate_right x 2ul; S.rotr32_rotate_right x 13ul; S.rotr32_rotate_right x 22ul

val bsig1_eq : x:U32.t -> Lemma (bsig1 x == S.bsig1 x)
let bsig1_eq x =
  rotr_eq x 6ul; rotr_eq x 11ul; rotr_eq x 25ul;
  S.rotr32_rotate_right x 6ul; S.rotr32_rotate_right x 11ul; S.rotr32_rotate_right x 25ul

val ssig0_eq : x:U32.t -> Lemma (ssig0 x == S.ssig0 x)
let ssig0_eq x =
  rotr_eq x 7ul; rotr_eq x 18ul;
  S.rotr32_rotate_right x 7ul; S.rotr32_rotate_right x 18ul

val ssig1_eq : x:U32.t -> Lemma (ssig1 x == S.ssig1 x)
let ssig1_eq x =
  rotr_eq x 17ul; rotr_eq x 19ul;
  S.rotr32_rotate_right x 17ul; S.rotr32_rotate_right x 19ul

(** One schedule word, W_t = ssig1(W_{t-2}) + W_{t-7} + ssig0(W_{t-15}) + W_{t-16}. *)
let sched_word (w2 w7 w15 w16 : U32.t) : U32.t =
  U32.add_mod (U32.add_mod (ssig1 w2) w7) (U32.add_mod (ssig0 w15) w16)

(** -------------------------------------------------------------------- **)
(** The eight working words                                               **)
(** -------------------------------------------------------------------- **)

type st8 = {
  s0 : U32.t; s1 : U32.t; s2 : U32.t; s3 : U32.t;
  s4 : U32.t; s5 : U32.t; s6 : U32.t; s7 : U32.t
}

(** The specification's view of a record: the eight words as a sequence. *)
let to_hs (s : st8) : S.hash_state =
  S.mk_hash_state s.s0 s.s1 s.s2 s.s3 s.s4 s.s5 s.s6 s.s7

#push-options "--fuel 9 --ifuel 2"
val to_hs_index : s:st8 -> Lemma (
  Seq.index (to_hs s) 0 == s.s0 /\ Seq.index (to_hs s) 1 == s.s1 /\
  Seq.index (to_hs s) 2 == s.s2 /\ Seq.index (to_hs s) 3 == s.s3 /\
  Seq.index (to_hs s) 4 == s.s4 /\ Seq.index (to_hs s) 5 == s.s5 /\
  Seq.index (to_hs s) 6 == s.s6 /\ Seq.index (to_hs s) 7 == s.s7)
let to_hs_index s =
  let l = [s.s0; s.s1; s.s2; s.s3; s.s4; s.s5; s.s6; s.s7] in
  assert_norm (List.Tot.length l = 8);
  assert (to_hs s == Seq.seq_of_list l);
  FStar.Seq.Properties.lemma_seq_of_list_index l 0;
  FStar.Seq.Properties.lemma_seq_of_list_index l 1;
  FStar.Seq.Properties.lemma_seq_of_list_index l 2;
  FStar.Seq.Properties.lemma_seq_of_list_index l 3;
  FStar.Seq.Properties.lemma_seq_of_list_index l 4;
  FStar.Seq.Properties.lemma_seq_of_list_index l 5;
  FStar.Seq.Properties.lemma_seq_of_list_index l 6;
  FStar.Seq.Properties.lemma_seq_of_list_index l 7;
  assert_norm (List.Tot.index l 0 == s.s0);
  assert_norm (List.Tot.index l 1 == s.s1);
  assert_norm (List.Tot.index l 2 == s.s2);
  assert_norm (List.Tot.index l 3 == s.s3);
  assert_norm (List.Tot.index l 4 == s.s4);
  assert_norm (List.Tot.index l 5 == s.s5);
  assert_norm (List.Tot.index l 6 == s.s6);
  assert_norm (List.Tot.index l 7 == s.s7)
#pop-options

(** Two eight-word sequences that agree at every literal index are equal. *)
val eq8 : x:seq U32.t{Seq.length x = 8} -> y:seq U32.t{Seq.length y = 8}
  -> Lemma (requires Seq.index x 0 == Seq.index y 0 /\ Seq.index x 1 == Seq.index y 1 /\
                     Seq.index x 2 == Seq.index y 2 /\ Seq.index x 3 == Seq.index y 3 /\
                     Seq.index x 4 == Seq.index y 4 /\ Seq.index x 5 == Seq.index y 5 /\
                     Seq.index x 6 == Seq.index y 6 /\ Seq.index x 7 == Seq.index y 7)
           (ensures x == y)
let eq8 x y =
  let aux (i : nat{i < 8}) : Lemma (Seq.index x i == Seq.index y i) =
    assert (i = 0 \/ i = 1 \/ i = 2 \/ i = 3 \/ i = 4 \/ i = 5 \/ i = 6 \/ i = 7)
  in
  Cl.forall_intro aux;
  Seq.lemma_eq_intro x y;
  Seq.lemma_eq_elim x y

(** One compression round (FIPS 180-4 Section 6.2.2, step 3). *)
let round8 (s : st8) (kt wt : U32.t) : st8 =
  let t1 = U32.add_mod s.s7
             (U32.add_mod (bsig1 s.s4)
               (U32.add_mod (S.ch s.s4 s.s5 s.s6) (U32.add_mod kt wt))) in
  let t2 = U32.add_mod (bsig0 s.s0) (S.maj s.s0 s.s1 s.s2) in
  { s0 = U32.add_mod t1 t2; s1 = s.s0; s2 = s.s1; s3 = s.s2;
    s4 = U32.add_mod s.s3 t1; s5 = s.s4; s6 = s.s5; s7 = s.s6 }

val round8_eq : s:st8 -> kt:U32.t -> wt:U32.t
  -> Lemma (to_hs (round8 s kt wt) == S.round_step_explicit (to_hs s) kt wt)
let round8_eq s kt wt =
  to_hs_index s;
  bsig1_eq s.s4;
  bsig0_eq s.s0

(** The final addition of the compression (FIPS 180-4 Section 6.2.2, step 4). *)
let add8 (h w : st8) : st8 =
  { s0 = U32.add_mod h.s0 w.s0; s1 = U32.add_mod h.s1 w.s1;
    s2 = U32.add_mod h.s2 w.s2; s3 = U32.add_mod h.s3 w.s3;
    s4 = U32.add_mod h.s4 w.s4; s5 = U32.add_mod h.s5 w.s5;
    s6 = U32.add_mod h.s6 w.s6; s7 = U32.add_mod h.s7 w.s7 }

val add8_eq : h:st8 -> w:st8
  -> Lemma (to_hs (add8 h w) == S.compress_foldback (to_hs h) (to_hs w))
let add8_eq h w =
  to_hs_index h;
  to_hs_index w;
  to_hs_index (add8 h w)

val sched_word_eq : w2:U32.t -> w7:U32.t -> w15:U32.t -> w16:U32.t
  -> Lemma (sched_word w2 w7 w15 w16 ==
            U32.add_mod (U32.add_mod (S.ssig1 w2) w7) (U32.add_mod (S.ssig0 w15) w16))
let sched_word_eq w2 w7 w15 w16 = ssig1_eq w2; ssig0_eq w15
