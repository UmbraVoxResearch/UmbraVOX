(**
 * Impl.SHA256.Low -- buffer-level SHA-256 compression of the D06-B charter
 * extraction: the layer KaRaMeL extracts.
 *
 * [compress_buf] compresses one 64-byte block read from any buffer at any
 * offset into an eight-word state buffer, through a 64-word schedule
 * buffer and a 64-word buffer holding the round constants.  Its
 * postcondition is [Spec.SHA256.compress].  The loops:
 *   [load_words]   the first sixteen schedule words, big-endian;
 *   [extend_words] the other 48 (the recurrence, [Impl.SHA256.SpecAux.sched]);
 *   [rounds_loop]  the 64 rounds on the working words held in a record;
 * [full_blocks] compresses consecutive blocks of a message, and
 * [store_out_loop] writes the digest.
 *
 * Code uses machine integers only: every index is a [UInt32.t].  Every
 * branch and every memory access depends on public lengths and round
 * numbers only, never on the message or the state: constant time by
 * construction (a reviewed property, not a theorem).
 *
 * Reference: FIPS 180-4, Section 6.2.2.  Not yet independently reviewed
 * (ASSURANCE_PENDING).
 *)
module Impl.SHA256.Low

#set-options "--z3rlimit 100 --fuel 1 --ifuel 1"

open FStar.HyperStack
open FStar.HyperStack.ST
open FStar.Seq
open LowStar.Buffer   (* after FStar.Seq: length, index, upd are the buffer ones *)
open FStar.Mul
module U8   = FStar.UInt8
module U32  = FStar.UInt32
module U64  = FStar.UInt64
module HST  = FStar.HyperStack.ST
module Cast = FStar.Int.Cast
module Cl   = FStar.Classical
module S    = Spec.SHA256
module C    = Impl.SHA256.Core
module A    = Impl.SHA256.SpecAux

(** -------------------------------------------------------------------- **)
(** Big-endian words                                                      **)
(** -------------------------------------------------------------------- **)

inline_for_extraction
val load_be32 (b : buffer U8.t) (i : U32.t)
  : Stack U32.t
    (requires fun h -> live h b /\ U32.v i + 4 <= length b)
    (ensures fun h0 r h1 -> h0 == h1 /\ r == S.be_bytes_to_uint32 (as_seq h0 b) (U32.v i))
let load_be32 b i =
  let b0 = index b i in
  let b1 = index b (U32.add i 1ul) in
  let b2 = index b (U32.add i 2ul) in
  let b3 = index b (U32.add i 3ul) in
  U32.logor
    (U32.logor (U32.shift_left (Cast.uint8_to_uint32 b0) 24ul)
               (U32.shift_left (Cast.uint8_to_uint32 b1) 16ul))
    (U32.logor (U32.shift_left (Cast.uint8_to_uint32 b2) 8ul)
               (Cast.uint8_to_uint32 b3))

val store_be32 (b : buffer U8.t) (o : U32.t) (w : U32.t)
  : Stack unit
    (requires fun h -> live h b /\ U32.v o + 4 <= length b)
    (ensures fun h0 _ h1 -> modifies (loc_buffer b) h0 h1 /\ live h1 b /\
       (forall (j:nat). j < length b /\ (j < U32.v o \/ U32.v o + 4 <= j) ==>
          Seq.index (as_seq h1 b) j == Seq.index (as_seq h0 b) j) /\
       Seq.index (as_seq h1 b) (U32.v o)     == Seq.index (S.uint32_to_be_bytes w) 0 /\
       Seq.index (as_seq h1 b) (U32.v o + 1) == Seq.index (S.uint32_to_be_bytes w) 1 /\
       Seq.index (as_seq h1 b) (U32.v o + 2) == Seq.index (S.uint32_to_be_bytes w) 2 /\
       Seq.index (as_seq h1 b) (U32.v o + 3) == Seq.index (S.uint32_to_be_bytes w) 3)
let store_be32 b o w =
  A.be32_index w;
  upd b o (Cast.uint32_to_uint8 (U32.shift_right w 24ul));
  upd b (U32.add o 1ul) (Cast.uint32_to_uint8 (U32.shift_right w 16ul));
  upd b (U32.add o 2ul) (Cast.uint32_to_uint8 (U32.shift_right w 8ul));
  upd b (U32.add o 3ul) (Cast.uint32_to_uint8 w)

val store_be64 (b : buffer U8.t) (o : U32.t) (w : U64.t)
  : Stack unit
    (requires fun h -> live h b /\ U32.v o + 8 <= length b)
    (ensures fun h0 _ h1 -> modifies (loc_buffer b) h0 h1 /\ live h1 b /\
       (forall (j:nat). j < length b /\ (j < U32.v o \/ U32.v o + 8 <= j) ==>
          Seq.index (as_seq h1 b) j == Seq.index (as_seq h0 b) j) /\
       (forall (k:nat). k < 8 ==>
          Seq.index (as_seq h1 b) (U32.v o + k) == Seq.index (S.uint64_to_be_bytes w) k))
let store_be64 b o w =
  A.be64_index w;
  upd b o (Cast.uint64_to_uint8 (U64.shift_right w 56ul));
  upd b (U32.add o 1ul) (Cast.uint64_to_uint8 (U64.shift_right w 48ul));
  upd b (U32.add o 2ul) (Cast.uint64_to_uint8 (U64.shift_right w 40ul));
  upd b (U32.add o 3ul) (Cast.uint64_to_uint8 (U64.shift_right w 32ul));
  upd b (U32.add o 4ul) (Cast.uint64_to_uint8 (U64.shift_right w 24ul));
  upd b (U32.add o 5ul) (Cast.uint64_to_uint8 (U64.shift_right w 16ul));
  upd b (U32.add o 6ul) (Cast.uint64_to_uint8 (U64.shift_right w 8ul));
  upd b (U32.add o 7ul) (Cast.uint64_to_uint8 w);
  let h1 = HST.get () in
  let aux (k:nat{k < 8})
    : Lemma (Seq.index (as_seq h1 b) (U32.v o + k) == Seq.index (S.uint64_to_be_bytes w) k) =
    assert (k = 0 \/ k = 1 \/ k = 2 \/ k = 3 \/ k = 4 \/ k = 5 \/ k = 6 \/ k = 7)
  in
  Cl.forall_intro aux

(** -------------------------------------------------------------------- **)
(** Message schedule                                                      **)
(** -------------------------------------------------------------------- **)

val load_words (ws : lbuffer U32.t 64) (src : buffer U8.t) (off : U32.t) (i : U32.t)
  : Stack unit
    (requires fun h -> live h ws /\ live h src /\ disjoint ws src /\
       U32.v off + 64 <= length src /\ U32.v i <= 16 /\
       (forall (j:nat). j < U32.v i ==>
          Seq.index (as_seq h ws) j == S.be_bytes_to_uint32 (as_seq h src) (U32.v off + 4 * j)))
    (ensures fun h0 _ h1 -> modifies (loc_buffer ws) h0 h1 /\ live h1 ws /\
       (forall (j:nat). j < 16 ==>
          Seq.index (as_seq h1 ws) j == S.be_bytes_to_uint32 (as_seq h0 src) (U32.v off + 4 * j)))
    (decreases (16 - U32.v i))
let rec load_words ws src off i =
  if U32.eq i 16ul then ()
  else begin
    let w = load_be32 src (U32.add off (U32.mul 4ul i)) in
    upd ws i w;
    load_words ws src off (U32.add i 1ul)
  end

(** A word read at [off + 4 j] of [src] is word [j] of the block at [off]. *)
val be_slice : src:seq U8.t -> off:nat{off + 64 <= Seq.length src} -> j:nat{j < 16}
  -> Lemma (S.be_bytes_to_uint32 (Seq.slice src off (off + 64)) (4 * j) ==
            S.be_bytes_to_uint32 src (off + 4 * j))
let be_slice src off j = ()

val sched16 : ws:seq U32.t{Seq.length ws = 64} -> src:seq U8.t
  -> off:nat{off + 64 <= Seq.length src}
  -> Lemma (requires forall (j:nat). j < 16 ==>
                       Seq.index ws j == S.be_bytes_to_uint32 src (off + 4 * j))
           (ensures Seq.slice ws 0 16 == A.sched (Seq.slice src off (off + 64)) 16)
let sched16 ws src off =
  let b = Seq.slice src off (off + 64) in
  let aux (j:nat{j < 16})
    : Lemma (Seq.index (Seq.slice ws 0 16) j == Seq.index (A.sched b 16) j) =
    A.initial_index b j;
    be_slice src off j
  in
  Cl.forall_intro aux;
  Seq.lemma_eq_intro (Seq.slice ws 0 16) (A.sched b 16);
  Seq.lemma_eq_elim (Seq.slice ws 0 16) (A.sched b 16)

val slice_upd_snoc : s:seq U32.t -> d:nat{d < Seq.length s} -> x:U32.t
  -> Lemma (Seq.slice (Seq.upd s d x) 0 (d + 1) == Seq.snoc (Seq.slice s 0 d) x)
let slice_upd_snoc s d x =
  Seq.lemma_eq_intro (Seq.slice (Seq.upd s d x) 0 (d + 1)) (Seq.snoc (Seq.slice s 0 d) x);
  Seq.lemma_eq_elim (Seq.slice (Seq.upd s d x) 0 (d + 1)) (Seq.snoc (Seq.slice s 0 d) x)

val extend_words (ws : lbuffer U32.t 64)
                 (b : Ghost.erased (s:seq U8.t{Seq.length s = 64})) (t : U32.t)
  : Stack unit
    (requires fun h -> live h ws /\ 16 <= U32.v t /\ U32.v t <= 64 /\
       Seq.slice (as_seq h ws) 0 (U32.v t) == A.sched (Ghost.reveal b) (U32.v t))
    (ensures fun h0 _ h1 -> modifies (loc_buffer ws) h0 h1 /\ live h1 ws /\
       as_seq h1 ws == A.sched (Ghost.reveal b) 64)
    (decreases (64 - U32.v t))
let rec extend_words ws b t =
  let h0 = HST.get () in
  if U32.eq t 64ul then
    A.slice_all (as_seq h0 ws)
  else begin
    let p = Ghost.hide (A.sched (Ghost.reveal b) (U32.v t)) in
    let w2  = index ws (U32.sub t 2ul) in
    let w7  = index ws (U32.sub t 7ul) in
    let w15 = index ws (U32.sub t 15ul) in
    let w16 = index ws (U32.sub t 16ul) in
    assert (w2  == Seq.index (Ghost.reveal p) (U32.v t - 2));
    assert (w7  == Seq.index (Ghost.reveal p) (U32.v t - 7));
    assert (w15 == Seq.index (Ghost.reveal p) (U32.v t - 15));
    assert (w16 == Seq.index (Ghost.reveal p) (U32.v t - 16));
    let wt = C.sched_word w2 w7 w15 w16 in
    C.sched_word_eq w2 w7 w15 w16;
    A.sched_snoc (Ghost.reveal b) (U32.v t);
    upd ws t wt;
    slice_upd_snoc (as_seq h0 ws) (U32.v t) wt;
    extend_words ws b (U32.add t 1ul)
  end

(** -------------------------------------------------------------------- **)
(** Rounds and compression                                                **)
(** -------------------------------------------------------------------- **)

val rounds_loop (kb : lbuffer U32.t 64) (ws : lbuffer U32.t 64) (s : C.st8) (t : U32.t)
  : Stack C.st8
    (requires fun h -> live h kb /\ live h ws /\ U32.v t <= 64 /\ as_seq h kb == S.k_table)
    (ensures fun h0 r h1 -> h0 == h1 /\
       C.to_hs r == A.rounds_from (C.to_hs s) (as_seq h0 ws) (U32.v t))
    (decreases (64 - U32.v t))
let rec rounds_loop kb ws s t =
  if U32.eq t 64ul then s
  else begin
    let kt = index kb t in
    let wt = index ws t in
    C.round8_eq s kt wt;
    rounds_loop kb ws (C.round8 s kt wt) (U32.add t 1ul)
  end

val load_st (st : lbuffer U32.t 8)
  : Stack C.st8
    (requires fun h -> live h st)
    (ensures fun h0 r h1 -> h0 == h1 /\ C.to_hs r == as_seq h0 st)
let load_st st =
  let a = index st 0ul in
  let b = index st 1ul in
  let c = index st 2ul in
  let d = index st 3ul in
  let e = index st 4ul in
  let f = index st 5ul in
  let g = index st 6ul in
  let hh = index st 7ul in
  let r = { C.s0 = a; C.s1 = b; C.s2 = c; C.s3 = d;
            C.s4 = e; C.s5 = f; C.s6 = g; C.s7 = hh } in
  let h = HST.get () in
  C.to_hs_index r;
  C.eq8 (C.to_hs r) (as_seq h st);
  r

val store_st (st : lbuffer U32.t 8) (s : C.st8)
  : Stack unit
    (requires fun h -> live h st)
    (ensures fun h0 _ h1 -> modifies (loc_buffer st) h0 h1 /\ live h1 st /\
       as_seq h1 st == C.to_hs s)
let store_st st s =
  upd st 0ul s.C.s0;
  upd st 1ul s.C.s1;
  upd st 2ul s.C.s2;
  upd st 3ul s.C.s3;
  upd st 4ul s.C.s4;
  upd st 5ul s.C.s5;
  upd st 6ul s.C.s6;
  upd st 7ul s.C.s7;
  let h = HST.get () in
  C.to_hs_index s;
  C.eq8 (as_seq h st) (C.to_hs s)

(** Compress the 64 bytes of [src] at [off] into the state [st].  The proof
    is a chain of equalities, stated step by step; the definitions of the
    specification's compression are not needed and are hidden from it. *)
#push-options "--z3rlimit 200 --split_queries always --using_facts_from '* -Spec.SHA256.compress -Spec.SHA256.compress_foldback -Spec.SHA256.rounds -Spec.SHA256.schedule'"
val compress_buf (st : lbuffer U32.t 8) (kb : lbuffer U32.t 64) (ws : lbuffer U32.t 64)
                 (src : buffer U8.t) (off : U32.t)
  : Stack unit
    (requires fun h -> live h st /\ live h kb /\ live h ws /\ live h src /\
       disjoint st kb /\ disjoint st ws /\ disjoint kb ws /\
       disjoint src st /\ disjoint src ws /\
       U32.v off + 64 <= length src /\ as_seq h kb == S.k_table)
    (ensures fun h0 _ h1 ->
       modifies (loc_union (loc_buffer st) (loc_buffer ws)) h0 h1 /\
       live h1 st /\ live h1 ws /\
       as_seq h1 st == S.compress (as_seq h0 st)
                         (Seq.slice (as_seq h0 src) (U32.v off) (U32.v off + 64)))
let compress_buf st kb ws src off =
  let h0 = HST.get () in
  let b : Ghost.erased (s:seq U8.t{Seq.length s = 64}) =
    Ghost.hide (Seq.slice (as_seq h0 src) (U32.v off) (U32.v off + 64)) in
  load_words ws src off 0ul;
  let h1 = HST.get () in
  sched16 (as_seq h1 ws) (as_seq h0 src) (U32.v off);
  extend_words ws b 16ul;
  let h2 = HST.get () in
  assert (modifies (loc_buffer ws) h0 h2);
  assert (as_seq h2 st == as_seq h0 st);
  assert (as_seq h2 kb == S.k_table);
  assert (as_seq h2 ws == A.sched (Ghost.reveal b) 64);
  let s = load_st st in
  assert (C.to_hs s == as_seq h0 st);
  let r = rounds_loop kb ws s 0ul in
  assert (C.to_hs r == A.rounds_from (as_seq h0 st) (A.sched (Ghost.reveal b) 64) 0);
  let s' = C.add8 s r in
  C.add8_eq s r;
  A.compress_eq (as_seq h0 st) (Ghost.reveal b);
  assert (C.to_hs s' == S.compress (as_seq h0 st) (Ghost.reveal b));
  let h3 = HST.get () in
  assert (modifies (loc_buffer ws) h0 h3);
  store_st st s';
  let h4 = HST.get () in
  (* the postcondition, conjunct by conjunct (run 3: proving it as one
     query after [store_st] ran out of resources) *)
  assert (as_seq h4 st == C.to_hs s');
  assert (Seq.slice (as_seq h0 src) (U32.v off) (U32.v off + 64) == Ghost.reveal b);
  assert (as_seq h4 st == S.compress (as_seq h0 st)
                            (Seq.slice (as_seq h0 src) (U32.v off) (U32.v off + 64)));
  assert (modifies (loc_buffer st) h3 h4);
  modifies_trans (loc_buffer ws) h0 h3 (loc_buffer st) h4;
  assert (modifies (loc_union (loc_buffer ws) (loc_buffer st)) h0 h4);
  loc_union_comm (loc_buffer ws) (loc_buffer st);
  assert (live h4 st /\ live h4 ws)
#pop-options

(** -------------------------------------------------------------------- **)
(** Consecutive blocks                                                    **)
(** -------------------------------------------------------------------- **)

(** Compress blocks [i] to [nb - 1] of [msg] into [st]: afterwards [st]
    holds the first [nb] blocks folded into [hi]. *)
val full_blocks (st : lbuffer U32.t 8) (kb : lbuffer U32.t 64) (ws : lbuffer U32.t 64)
                (msg : buffer U8.t) (hi : Ghost.erased S.hash_state) (i nb : U32.t)
  : Stack unit
    (requires fun h -> live h st /\ live h kb /\ live h ws /\ live h msg /\
       disjoint st kb /\ disjoint st ws /\ disjoint kb ws /\
       disjoint msg st /\ disjoint msg ws /\
       U32.v i <= U32.v nb /\ 64 * U32.v nb <= length msg /\
       as_seq h kb == S.k_table /\
       as_seq h st == A.blocks (Ghost.reveal hi) (Seq.slice (as_seq h msg) 0 (64 * U32.v i)))
    (ensures fun h0 _ h1 ->
       modifies (loc_union (loc_buffer st) (loc_buffer ws)) h0 h1 /\
       live h1 st /\ live h1 ws /\
       as_seq h1 st == A.blocks (Ghost.reveal hi) (Seq.slice (as_seq h0 msg) 0 (64 * U32.v nb)))
    (decreases (U32.v nb - U32.v i))
#push-options "--split_queries always"
let rec full_blocks st kb ws msg hi i nb =
  if U32.eq i nb then ()
  else begin
    let h0 = HST.get () in
    (* the nonlinear facts, explicitly (run 4: Z3 did not find them) *)
    FStar.Math.Lemmas.lemma_mult_le_left 64 (U32.v i + 1) (U32.v nb);
    assert (64 * U32.v i + 64 <= length msg);
    assert (64 * U32.v i < pow2 32);
    let off = U32.mul i 64ul in
    assert (U32.v off = 64 * U32.v i);
    FStar.Math.Lemmas.cancel_mul_mod (U32.v i) 64;
    assert ((64 * U32.v i) % 64 = 0);
    let a : Ghost.erased (s:seq U8.t{Seq.length s % 64 = 0}) =
      Ghost.hide (Seq.slice (as_seq h0 msg) 0 (64 * U32.v i)) in
    let b : Ghost.erased (s:seq U8.t{Seq.length s = 64}) =
      Ghost.hide (Seq.slice (as_seq h0 msg) (64 * U32.v i) (64 * U32.v i + 64)) in
    compress_buf st kb ws msg off;
    let h1 = HST.get () in
    assert (as_seq h1 st == S.compress (A.blocks (Ghost.reveal hi) (Ghost.reveal a))
                                       (Ghost.reveal b));
    A.slice_snoc_block (as_seq h0 msg) (64 * U32.v i);
    A.blocks_snoc (Ghost.reveal hi) (Ghost.reveal a) (Ghost.reveal b);
    assert (as_seq h1 st == A.blocks (Ghost.reveal hi)
                              (Seq.slice (as_seq h0 msg) 0 (64 * U32.v i + 64)));
    assert (as_seq h1 msg == as_seq h0 msg);
    assert (as_seq h1 kb == S.k_table);
    assert (64 * (U32.v i + 1) = 64 * U32.v i + 64);
    full_blocks st kb ws msg hi (U32.add i 1ul) nb
  end
#pop-options

(** -------------------------------------------------------------------- **)
(** Digest                                                                **)
(** -------------------------------------------------------------------- **)

(** One step of [store_out_loop]'s invariant, on sequences: the quantifier
    reasoning in a query of its own (run 5: inside the loop the queries ran
    out of resources, in run 4 the same loop took 0.1 s). *)
val store_out_step : o0:seq U8.t{Seq.length o0 = 32} -> o1:seq U8.t{Seq.length o1 = 32}
  -> hb:seq U8.t{Seq.length hb = 32} -> bw:seq U8.t{Seq.length bw = 4} -> i:nat{i < 8}
  -> Lemma (requires
             (forall (j:nat). j < 4 * i ==> Seq.index o0 j == Seq.index hb j) /\
             (forall (j:nat). j < 32 /\ (j < 4 * i \/ 4 * i + 4 <= j) ==>
                Seq.index o1 j == Seq.index o0 j) /\
             Seq.index o1 (4 * i)     == Seq.index bw 0 /\
             Seq.index o1 (4 * i + 1) == Seq.index bw 1 /\
             Seq.index o1 (4 * i + 2) == Seq.index bw 2 /\
             Seq.index o1 (4 * i + 3) == Seq.index bw 3 /\
             Seq.index hb (4 * i)     == Seq.index bw 0 /\
             Seq.index hb (4 * i + 1) == Seq.index bw 1 /\
             Seq.index hb (4 * i + 2) == Seq.index bw 2 /\
             Seq.index hb (4 * i + 3) == Seq.index bw 3)
           (ensures forall (j:nat). j < 4 * (i + 1) ==> Seq.index o1 j == Seq.index hb j)
let store_out_step o0 o1 hb bw i =
  let aux (j:nat{j < 4 * (i + 1)}) : Lemma (Seq.index o1 j == Seq.index hb j) =
    if j < 4 * i then ()
    else assert (j = 4 * i \/ j = 4 * i + 1 \/ j = 4 * i + 2 \/ j = 4 * i + 3)
  in
  FStar.Classical.forall_intro aux

#push-options "--split_queries always"
val store_out_loop (out : lbuffer U8.t 32) (st : lbuffer U32.t 8) (i : U32.t)
  : Stack unit
    (requires fun h -> live h out /\ live h st /\ disjoint out st /\ U32.v i <= 8 /\
       (forall (j:nat). j < 4 * U32.v i ==>
          Seq.index (as_seq h out) j == Seq.index (S.hash_to_bytes (as_seq h st)) j))
    (ensures fun h0 _ h1 -> modifies (loc_buffer out) h0 h1 /\ live h1 out /\
       as_seq h1 out == S.hash_to_bytes (as_seq h0 st))
    (decreases (8 - U32.v i))
let rec store_out_loop out st i =
  let h0 = HST.get () in
  if U32.eq i 8ul then begin
    Seq.lemma_eq_intro (as_seq h0 out) (S.hash_to_bytes (as_seq h0 st));
    Seq.lemma_eq_elim (as_seq h0 out) (S.hash_to_bytes (as_seq h0 st))
  end else begin
    assert (U32.v i < 8);
    let w = index st i in
    let hb : Ghost.erased (s:seq U8.t{Seq.length s = 32}) =
      Ghost.hide (S.hash_to_bytes (as_seq h0 st)) in
    assert (w == Seq.index (as_seq h0 st) (U32.v i));
    A.hash_to_bytes_index (as_seq h0 st) (U32.v i) 0;
    A.hash_to_bytes_index (as_seq h0 st) (U32.v i) 1;
    A.hash_to_bytes_index (as_seq h0 st) (U32.v i) 2;
    A.hash_to_bytes_index (as_seq h0 st) (U32.v i) 3;
    store_be32 out (U32.mul 4ul i) w;
    let h1 = HST.get () in
    store_out_step (as_seq h0 out) (as_seq h1 out) (Ghost.reveal hb)
                   (S.uint32_to_be_bytes w) (U32.v i);
    assert (as_seq h1 st == as_seq h0 st);
    store_out_loop out st (U32.add i 1ul)
  end
#pop-options
