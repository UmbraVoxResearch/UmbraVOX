(**
 * Impl.AES256GCM.Low -- buffer-level AES-256 of the M36B.10 Low*
 * AES-256-GCM (owner decision T09, option c): the key schedule written
 * into a 60-word buffer, the cipher reading its round keys from that
 * buffer, and the load and store of a 16-byte block.
 *
 * This is the layer KaRaMeL extracts, so its code uses machine integers
 * and buffers only: every index, shift amount and selector is a
 * [UInt32.t]; the unbounded indices of the pure modules appear in lemmas
 * alone.  The pure modules supply the meaning.  [Impl.AES256GCM.AES]
 * proves its transforms equal to [Spec.AES256] on the four-word state;
 * here the state is loaded from and stored into buffers and the round
 * keys are read from the schedule buffer instead of a sequence, and each
 * entry point states its result in terms of [Spec.AES256]:
 * [expand_key_buf] writes [aes_expand_key] and [encrypt_block_buf]
 * writes [cipher].
 *
 * Proof discipline (that of [Impl.AES256GCM.Buf] and
 * [Impl.AES256GCM.SpecAux]).
 * 1. Code first, meaning second: a machine-integer selector
 *    ([word_sel], [byte_at_u32], [rcon32]) is defined on [UInt32.t] and
 *    related to the pure definition by one small lemma.
 * 2. A loop's postcondition is [as_seq h1 b == image k (as_seq h0 b)]
 *    for a pure [image] built with [put] (bytes, from [Buf]) or [putw]
 *    (words, here); the loop body is one unfolding on each side and one
 *    composition lemma whose body calls no induction hypothesis.
 * 3. A loop that reads what earlier iterations wrote carries a
 *    continuation invariant: from index [i] on, the buffer will hold the
 *    schedule continued from its own first [i] words ([expand_from]).
 *
 * Reference: FIPS 197 Sections 5.1 and 5.2.  Not yet independently
 * reviewed (ASSURANCE_PENDING).  Not yet extracted: no C code calls
 * these functions and the runtime AES-GCM path is unchanged.
 *)
module Impl.AES256GCM.Low

#set-options "--z3rlimit 100 --fuel 2 --ifuel 1"

open FStar.HyperStack
open FStar.HyperStack.ST
open LowStar.Buffer
open FStar.Seq
open FStar.UInt8
open FStar.UInt32
open FStar.Mul
module U32 = FStar.UInt32
module HST = FStar.HyperStack.ST
module P  = FStar.Seq.Properties
module S  = Spec.AES256
module F  = Spec.UIntFacts
module A  = Impl.AES256GCM.AES
module SB = Impl.AES256GCM.Sbox
module B  = Impl.AES256GCM.Buf
open Impl.AES256GCM.AES

(** -------------------------------------------------------------------- **)
(** Machine-integer selectors                                             **)
(** -------------------------------------------------------------------- **)

(** Word [c] of the state. *)
let word_sel (st : A.state4) (c : UInt32.t) : UInt32.t =
  if c = 0ul then st.A.w0 else if c = 1ul then st.A.w1
  else if c = 2ul then st.A.w2 else st.A.w3

val word_sel_eq : st:A.state4 -> c:UInt32.t{v c < 4}
  -> Lemma (word_sel st c == A.col st (v c))
let word_sel_eq st c =
  if c = 0ul then () else if c = 1ul then () else if c = 2ul then ()

(** Byte [r] of the word [w], most significant byte first. *)
let byte_at_u32 (w : UInt32.t) (r : UInt32.t{v r < 4}) : UInt8.t =
  FStar.Int.Cast.uint32_to_uint8 (UInt32.shift_right w (U32.mul (U32.sub 3ul r) 8ul))

val byte_at_u32_eq : w:UInt32.t -> r:UInt32.t{v r < 4}
  -> Lemma (byte_at_u32 w r == F.byte_k w (v r))
let byte_at_u32_eq w r =
  U32.v_inj (U32.mul (U32.sub 3ul r) 8ul) (UInt32.uint_to_t (8 * (3 - v r)))

(** The round constant Rcon[q] for [q] in [1 .. 7] (FIPS 197 Section 5.2). *)
let rcon32 (q : UInt32.t) : UInt32.t =
  if q = 1ul then 0x01000000ul else if q = 2ul then 0x02000000ul
  else if q = 3ul then 0x04000000ul else if q = 4ul then 0x08000000ul
  else if q = 5ul then 0x10000000ul else if q = 6ul then 0x20000000ul
  else if q = 7ul then 0x40000000ul else 0ul

val rcon32_eq : q:UInt32.t{1 <= v q /\ v q <= 7} -> Lemma (rcon32 q == S.rcon (v q))
let rcon32_eq q =
  if q = 1ul then S.rcon_lit 1 else if q = 2ul then S.rcon_lit 2
  else if q = 3ul then S.rcon_lit 3 else if q = 4ul then S.rcon_lit 4
  else if q = 5ul then S.rcon_lit 5 else if q = 6ul then S.rcon_lit 6
  else S.rcon_lit 7

(** -------------------------------------------------------------------- **)
(** Word writes: the image of storing words into a buffer                **)
(** -------------------------------------------------------------------- **)

(** [putw s d r]: [s] with the words of [r] written from index [d] -- the
    word counterpart of [B.put]. *)
let rec putw (s : seq UInt32.t) (d : nat{d <= Seq.length s})
             (r : seq UInt32.t{d + Seq.length r <= Seq.length s})
  : Tot (t:seq UInt32.t{Seq.length t = Seq.length s}) (decreases (Seq.length r)) =
  if Seq.length r = 0 then
    s
  else
    (Seq.lemma_len_slice r 1 (Seq.length r);
     Seq.lemma_len_upd d (Seq.index r 0) s;
     putw (Seq.upd s d (Seq.index r 0)) (d + 1) (Seq.slice r 1 (Seq.length r)))

val putw_nil : s:seq UInt32.t -> d:nat{d <= Seq.length s}
  -> Lemma (putw s d Seq.empty == s)
let putw_nil s d = ()

(** One word followed by more: the equation every word loop uses. *)
val putw_cons : s:seq UInt32.t -> d:nat -> x:UInt32.t
  -> r:seq UInt32.t{d + 1 + Seq.length r <= Seq.length s}
  -> Lemma (putw s d (Seq.append (Seq.create 1 x) r) ==
            putw (Seq.upd s d x) (d + 1) r)
let putw_cons s d x r =
  let c = Seq.create 1 x in
  Seq.lemma_create_len 1 x;
  Seq.lemma_len_append c r;
  Seq.lemma_len_upd d x s;
  P.index_cons_l x r;
  P.append_slices c r;
  Seq.lemma_eq_elim r
    (Seq.slice (Seq.append c r) (Seq.length c) (Seq.length c + Seq.length r))

(** The first [d + 1] words after one update: the first [d] words, then
    the new word. *)
val slice_upd_snocw : s:seq UInt32.t -> d:nat{d < Seq.length s} -> x:UInt32.t
  -> Lemma (Seq.slice (Seq.upd s d x) 0 (d + 1) == P.snoc (Seq.slice s 0 d) x)
let slice_upd_snocw s d x =
  let s' = Seq.upd s d x in
  let a = Seq.slice s 0 d in
  let c = Seq.create 1 x in
  let aux (k:nat{k < d + 1})
    : Lemma (Seq.index (Seq.slice s' 0 (d + 1)) k == Seq.index (Seq.append a c) k) =
    Seq.lemma_len_slice s 0 d;
    Seq.lemma_create_len 1 x;
    Seq.lemma_index_slice s' 0 (d + 1) k;
    if k < d then (
      Seq.lemma_index_upd2 s d x k;
      Seq.lemma_index_app1 a c k
    ) else (
      Seq.lemma_index_upd1 s d x;
      Seq.lemma_index_app2 a c d;
      Seq.lemma_index_create 1 x 0
    )
  in
  FStar.Classical.forall_intro aux;
  Seq.lemma_len_slice s 0 d;
  Seq.lemma_len_upd d x s;
  Seq.lemma_len_slice s' 0 (d + 1);
  Seq.lemma_create_len 1 x;
  Seq.lemma_len_append a c;
  Seq.lemma_eq_intro (Seq.slice s' 0 (d + 1)) (P.snoc a x)

(** [putw] is the library's [replace_subseq]. *)
val putw_replace_subseq : s:seq UInt32.t -> d:nat{d <= Seq.length s}
  -> r:seq UInt32.t{d + Seq.length r <= Seq.length s}
  -> Lemma (ensures putw s d r == P.replace_subseq s d (d + Seq.length r) r)
           (decreases (Seq.length r))
let rec putw_replace_subseq s d r =
  let n = Seq.length r in
  Seq.lemma_len_slice s 0 d;
  Seq.lemma_len_slice s (d + n) (Seq.length s);
  if n = 0 then (
    Seq.lemma_empty r;
    P.slice_is_empty s d;
    Seq.append_empty_l (Seq.slice s d (Seq.length s));
    P.lemma_split s d
  ) else
    let x  = Seq.index r 0 in
    let s' = Seq.upd s d x in
    let r' = Seq.slice r 1 n in
    let a  = Seq.slice s 0 d in
    let c  = Seq.create 1 x in
    let t  = Seq.slice s (d + n) (Seq.length s) in
    Seq.lemma_len_slice r 1 n;
    Seq.lemma_len_upd d x s;
    slice_upd_snocw s d x;
    P.slice_upd s (d + n) (Seq.length s) d x;
    P.slice_length r;
    P.cons_index_slice r 0 n 1;
    putw_replace_subseq s' (d + 1) r';
    Seq.append_assoc c r' t;
    Seq.append_assoc a c (Seq.append r' t)

(** A whole buffer overwritten is the new content. *)
val putw_all : s:seq UInt32.t -> r:seq UInt32.t{Seq.length r = Seq.length s}
  -> Lemma (putw s 0 r == r)
let putw_all s r =
  putw_replace_subseq s 0 r;
  Seq.lemma_len_slice s 0 0;
  P.slice_is_empty s 0;
  Seq.lemma_len_slice s (Seq.length s) (Seq.length s);
  P.slice_is_empty s (Seq.length s);
  Seq.append_empty_l (Seq.append r (Seq.slice s (Seq.length s) (Seq.length s)));
  Seq.append_empty_r r

val put_all : s:seq UInt8.t -> r:seq UInt8.t{Seq.length r = Seq.length s}
  -> Lemma (B.put s 0 r == r)
let put_all s r =
  B.put_replace_subseq s 0 r;
  Seq.lemma_len_slice s 0 0;
  P.slice_is_empty s 0;
  Seq.lemma_len_slice s (Seq.length s) (Seq.length s);
  P.slice_is_empty s (Seq.length s);
  Seq.append_empty_l (Seq.append r (Seq.slice s (Seq.length s) (Seq.length s)));
  Seq.append_empty_r r

(** -------------------------------------------------------------------- **)
(** Load and store of a block                                             **)
(** -------------------------------------------------------------------- **)

val to_seq_len : st:A.state4 -> Lemma (Seq.length (A.to_seq st) = 16)
let to_seq_len st = Seq.lemma_init_len 16 (fun i -> A.byte_at st (i % 4) (i / 4))

(** The block as the specification's state. *)
val load_state (src : lbuffer UInt8.t 16) : ST A.state4
  (requires fun h -> live h src)
  (ensures fun h0 st h1 -> h1 == h0 /\ live h1 src /\
     A.to_seq st == as_seq h0 src)
let load_state src =
  let b0 = LowStar.Buffer.index src 0ul in
  let b1 = LowStar.Buffer.index src 1ul in
  let b2 = LowStar.Buffer.index src 2ul in
  let b3 = LowStar.Buffer.index src 3ul in
  let b4 = LowStar.Buffer.index src 4ul in
  let b5 = LowStar.Buffer.index src 5ul in
  let b6 = LowStar.Buffer.index src 6ul in
  let b7 = LowStar.Buffer.index src 7ul in
  let b8 = LowStar.Buffer.index src 8ul in
  let b9 = LowStar.Buffer.index src 9ul in
  let b10 = LowStar.Buffer.index src 10ul in
  let b11 = LowStar.Buffer.index src 11ul in
  let b12 = LowStar.Buffer.index src 12ul in
  let b13 = LowStar.Buffer.index src 13ul in
  let b14 = LowStar.Buffer.index src 14ul in
  let b15 = LowStar.Buffer.index src 15ul in
  let st =
    { w0 = F.word_of_bytes b0 b1 b2 b3;
      w1 = F.word_of_bytes b4 b5 b6 b7;
      w2 = F.word_of_bytes b8 b9 b10 b11;
      w3 = F.word_of_bytes b12 b13 b14 b15 } in
  let h1 = HST.get () in
  A.to_seq_of_seq (as_seq h1 src);
  st

val store_state_loop (dst : lbuffer UInt8.t 16) (st : A.state4) (d : UInt32.t)
  : ST unit
    (requires fun h -> live h dst /\ v d <= 16)
    (ensures fun h0 _ h1 ->
      live h1 dst /\ modifies (loc_buffer dst) h0 h1 /\
      as_seq h1 dst == B.put (as_seq h0 dst) (v d) (Seq.slice (A.to_seq st) (v d) 16))
    (decreases (16 - v d))
let rec store_state_loop dst st d =
  if U32.gte d 16ul then (
    let h0 = HST.get () in
    length_as_seq h0 dst;
    P.slice_is_empty (A.to_seq st) (v d);
    B.put_nil (as_seq h0 dst) (v d)
  ) else
    let h0 = HST.get () in
    let x = byte_at_u32 (word_sel st (U32.div d 4ul)) (U32.rem d 4ul) in
    word_sel_eq st (U32.div d 4ul);
    byte_at_u32_eq (word_sel st (U32.div d 4ul)) (U32.rem d 4ul);
    A.index_to_seq st (v d);
    LowStar.Buffer.upd' dst d x;
    let h1 = HST.get () in
    length_as_seq h0 dst;
    Seq.lemma_len_upd (v d) x (as_seq h0 dst);
    g_upd_seq_as_seq dst (Seq.upd (as_seq h0 dst) (v d) x) h0;
    store_state_loop dst st (U32.add d 1ul);
    let h2 = HST.get () in
    loc_includes_refl (loc_buffer dst);
    modifies_trans_linear (loc_buffer dst) (loc_buffer dst) h0 h1 h2;
    P.cons_index_slice (A.to_seq st) (v d) 16 (v d + 1);
    B.put_cons (as_seq h0 dst) (v d) x (Seq.slice (A.to_seq st) (v d + 1) 16)

(** Store the state: the buffer then holds [to_seq st]. *)
val store_state (dst : lbuffer UInt8.t 16) (st : A.state4)
  : ST unit
    (requires fun h -> live h dst)
    (ensures fun h0 _ h1 ->
      live h1 dst /\ modifies (loc_buffer dst) h0 h1 /\ as_seq h1 dst == A.to_seq st)
let store_state dst st =
  let h0 = HST.get () in
  length_as_seq h0 dst;
  to_seq_len st;
  store_state_loop dst st 0ul;
  put_all (as_seq h0 dst) (A.to_seq st)

(** -------------------------------------------------------------------- **)
(** The cipher with its round keys in a buffer                            **)
(** -------------------------------------------------------------------- **)

val add_round_key_buf (rk : lbuffer UInt32.t 60) (round : UInt32.t) (st : A.state4)
  : ST A.state4
    (requires fun h -> live h rk /\ v round <= 14)
    (ensures fun h0 st' h1 -> h1 == h0 /\ live h1 rk /\
       st' == A.add_round_key_ct (as_seq h0 rk) (v round) st)
let add_round_key_buf rk round st =
  let r4 = U32.mul round 4ul in
  { w0 = UInt32.logxor st.A.w0 (LowStar.Buffer.index rk r4);
    w1 = UInt32.logxor st.A.w1 (LowStar.Buffer.index rk (U32.add r4 1ul));
    w2 = UInt32.logxor st.A.w2 (LowStar.Buffer.index rk (U32.add r4 2ul));
    w3 = UInt32.logxor st.A.w3 (LowStar.Buffer.index rk (U32.add r4 3ul)) }

(** One round: SubBytes, ShiftRows, MixColumns, AddRoundKey. *)
val cipher_round_buf (rk : lbuffer UInt32.t 60) (round : UInt32.t) (st : A.state4)
  : ST A.state4
    (requires fun h -> live h rk /\ 1 <= v round /\ v round < 14)
    (ensures fun h0 st' h1 -> h1 == h0 /\ live h1 rk /\
       st' == A.cipher_round_ct (as_seq h0 rk) (v round) st)
let cipher_round_buf rk round st =
  add_round_key_buf rk round (A.mix_columns_ct (A.shift_rows_ct (A.sub_bytes_ct st)))

(** Rounds [r .. 13].  The recursion needs one SMT unfolding per step, so
    the loop lives in its own fuel region. *)
#push-options "--fuel 2 --ifuel 0"
val cipher_rounds_buf (rk : lbuffer UInt32.t 60) (st : A.state4) (r : UInt32.t)
  : ST A.state4
    (requires fun h -> live h rk /\ 1 <= v r)
    (ensures fun h0 st' h1 -> h1 == h0 /\ live h1 rk /\
       st' == A.cipher_rounds_ct (as_seq h0 rk) st (v r))
    (decreases (14 - v r))
let rec cipher_rounds_buf rk st r =
  if U32.gte r 14ul then
    st
  else
    let st' = cipher_round_buf rk r st in
    let h1 = HST.get () in
    assert (A.cipher_rounds_ct (as_seq h1 rk) st (v r)
            == A.cipher_rounds_ct (as_seq h1 rk) st' (v r + 1));
    cipher_rounds_buf rk st' (U32.add r 1ul)
#pop-options

(** FIPS 197 Section 5.1 Cipher, round keys read from [rk]. *)
val cipher_buf (rk : lbuffer UInt32.t 60) (st : A.state4) : ST A.state4
  (requires fun h -> live h rk)
  (ensures fun h0 st' h1 -> h1 == h0 /\ live h1 rk /\
     st' == A.cipher_ct (as_seq h0 rk) st /\
     A.to_seq st' == S.cipher (as_seq h0 rk) (A.to_seq st))
let cipher_buf rk st =
  let s0 = add_round_key_buf rk 0ul st in
  let s_mid = cipher_rounds_buf rk s0 1ul in
  let out = add_round_key_buf rk 14ul (A.shift_rows_ct (A.sub_bytes_ct s_mid)) in
  let h1 = HST.get () in
  A.cipher_ct_to_seq (as_seq h1 rk) st;
  out

#push-options "--fuel 0 --ifuel 0"
(** Encrypt one block: [dst] receives [cipher rk src].  [dst] must not
    overlap [rk] or [src]. *)
val encrypt_block_buf (rk : lbuffer UInt32.t 60) (src : lbuffer UInt8.t 16)
                      (dst : lbuffer UInt8.t 16)
  : ST unit
    (requires fun h -> live h rk /\ live h src /\ live h dst /\
                       loc_disjoint (loc_buffer dst) (loc_buffer src) /\
                       loc_disjoint (loc_buffer dst) (loc_buffer rk))
    (ensures fun h0 _ h1 ->
      live h1 rk /\ live h1 src /\ live h1 dst /\
      modifies (loc_buffer dst) h0 h1 /\
      as_seq h1 dst == S.cipher (as_seq h0 rk) (as_seq h0 src))
let encrypt_block_buf rk src dst =
  let h0 = HST.get () in
  let st = load_state src in
  let out = cipher_buf rk st in
  store_state dst out;
  let h1 = HST.get () in
  loc_disjoint_sym (loc_buffer dst) (loc_buffer src);
  loc_disjoint_sym (loc_buffer dst) (loc_buffer rk);
  modifies_buffer_elim src (loc_buffer dst) h0 h1;
  modifies_buffer_elim rk (loc_buffer dst) h0 h1
#pop-options

(** -------------------------------------------------------------------- **)
(** Key expansion into a buffer                                           **)
(** -------------------------------------------------------------------- **)

(** One word of the schedule, read from the key buffer and from the words
    already in the schedule buffer. *)
val expand_word_buf (key : lbuffer UInt8.t 32) (rk : lbuffer UInt32.t 60) (i : UInt32.t)
  : ST UInt32.t
    (requires fun h -> live h key /\ live h rk /\ v i < 60)
    (ensures fun h0 x h1 -> h1 == h0 /\ live h1 key /\ live h1 rk /\
       x == S.expand_step (as_seq h0 key) (v i) (Seq.slice (as_seq h0 rk) 0 (v i)))
let expand_word_buf key rk i =
  let h0 = HST.get () in
  length_as_seq h0 key;
  length_as_seq h0 rk;
  if U32.lt i 8ul then
    let j = U32.mul i 4ul in
    let b0 = LowStar.Buffer.index key j in
    let b1 = LowStar.Buffer.index key (U32.add j 1ul) in
    let b2 = LowStar.Buffer.index key (U32.add j 2ul) in
    let b3 = LowStar.Buffer.index key (U32.add j 3ul) in
    A.word_of_bytes_be (as_seq h0 key) (v i * 4);
    F.word_of_bytes b0 b1 b2 b3
  else
    let prev_nk = LowStar.Buffer.index rk (U32.sub i 8ul) in
    let prev = LowStar.Buffer.index rk (U32.sub i 1ul) in
    Seq.lemma_len_slice (as_seq h0 rk) 0 (v i);
    Seq.lemma_index_slice (as_seq h0 rk) 0 (v i) (v i - 8);
    Seq.lemma_index_slice (as_seq h0 rk) 0 (v i) (v i - 1);
    let r = U32.rem i 8ul in
    if r = 0ul then (
      let q = U32.div i 8ul in
      rcon32_eq q;
      SB.rot_word_ct_eq prev;
      SB.sub_word_ct_eq (SB.rot_word_ct prev);
      UInt32.logxor prev_nk
        (UInt32.logxor (SB.sub_word_ct (SB.rot_word_ct prev)) (rcon32 q))
    ) else if r = 4ul then (
      SB.sub_word_ct_eq prev;
      UInt32.logxor prev_nk (SB.sub_word_ct prev)
    ) else
      UInt32.logxor prev_nk prev

(** The image of the expansion loop: from index [i] on, [w] receives the
    schedule continued from its own first [i] words. *)
let expand_from (key : seq UInt8.t{Seq.length key = 32}) (i : nat{i <= 60})
                (w : seq UInt32.t{Seq.length w = 60})
  : (s:seq UInt32.t{Seq.length s = 60}) =
  putw w i (Seq.slice (S.aes_expand_build key i (Seq.slice w 0 i)) i 60)

val snoc_index_lo : #a:Type -> s:seq a -> x:a -> i:nat{i < Seq.length s}
  -> Lemma (Seq.index (Seq.snoc s x) i == Seq.index s i)
let snoc_index_lo #a s x i = Seq.lemma_index_app1 s (Seq.create 1 x) i

(** A schedule continuation keeps the words of the accumulator it starts
    from. *)
#push-options "--fuel 2 --ifuel 0"
val expand_build_prefix : key:seq UInt8.t{Seq.length key = 32} -> j:nat{j <= 60}
  -> acc:seq UInt32.t{Seq.length acc = j} -> k:nat{k < j}
  -> Lemma (ensures Seq.index (S.aes_expand_build key j acc) k == Seq.index acc k)
           (decreases (60 - j))
let rec expand_build_prefix key j acc k =
  if j = 60 then
    ()
  else
    let acc' = Seq.snoc acc (S.expand_step key j acc) in
    assert (S.aes_expand_build key j acc == S.aes_expand_build key (j + 1) acc');
    expand_build_prefix key (j + 1) acc' k
#pop-options

(** Word [i] of the continuation is the step from the prefix. *)
val expand_build_index : key:seq UInt8.t{Seq.length key = 32} -> i:nat{i < 60}
  -> acc:seq UInt32.t{Seq.length acc = i}
  -> Lemma (Seq.index (S.aes_expand_build key i acc) i == S.expand_step key i acc)
let expand_build_index key i acc =
  let x = S.expand_step key i acc in
  let acc' = Seq.snoc acc x in
  assert (S.aes_expand_build key i acc == S.aes_expand_build key (i + 1) acc');
  if i + 1 = 60 then () else expand_build_prefix key (i + 1) acc' i;
  Seq.lemma_index_app2 acc (Seq.create 1 x) (Seq.length acc)

(** One step of the image: writing word [i] and continuing from [i + 1]
    is continuing from [i]. *)
val expand_from_step : key:seq UInt8.t{Seq.length key = 32} -> i:nat{i < 60}
  -> w:seq UInt32.t{Seq.length w = 60}
  -> x:UInt32.t{x == S.expand_step key i (Seq.slice w 0 i)}
  -> Lemma (expand_from key (i + 1) (Seq.upd w i x) == expand_from key i w)
let expand_from_step key i w x =
  let acc = Seq.slice w 0 i in
  let wi = Seq.upd w i x in
  slice_upd_snocw w i x;
  expand_build_index key i acc;
  P.cons_index_slice (S.aes_expand_build key i acc) i 60 (i + 1);
  putw_cons w i x (Seq.slice (S.aes_expand_build key i acc) (i + 1) 60)

val expand_loop (key : lbuffer UInt8.t 32) (rk : lbuffer UInt32.t 60) (i : UInt32.t)
  : ST unit
    (requires fun h -> live h key /\ live h rk /\
                       loc_disjoint (loc_buffer rk) (loc_buffer key) /\ v i <= 60)
    (ensures fun h0 _ h1 ->
      live h1 key /\ live h1 rk /\ modifies (loc_buffer rk) h0 h1 /\
      as_seq h1 rk == expand_from (as_seq h0 key) (v i) (as_seq h0 rk))
    (decreases (60 - v i))
let rec expand_loop key rk i =
  if U32.gte i 60ul then (
    let h0 = HST.get () in
    length_as_seq h0 key;
    length_as_seq h0 rk;
    P.slice_is_empty (S.aes_expand_build (as_seq h0 key) (v i) (Seq.slice (as_seq h0 rk) 0 (v i))) (v i);
    putw_nil (as_seq h0 rk) (v i)
  ) else
    let h0 = HST.get () in
    let x = expand_word_buf key rk i in
    LowStar.Buffer.upd' rk i x;
    let h1 = HST.get () in
    length_as_seq h0 rk;
    Seq.lemma_len_upd (v i) x (as_seq h0 rk);
    g_upd_seq_as_seq rk (Seq.upd (as_seq h0 rk) (v i) x) h0;
    loc_disjoint_sym (loc_buffer rk) (loc_buffer key);
    modifies_buffer_elim key (loc_buffer rk) h0 h1;
    expand_loop key rk (U32.add i 1ul);
    let h2 = HST.get () in
    loc_includes_refl (loc_buffer rk);
    modifies_trans_linear (loc_buffer rk) (loc_buffer rk) h0 h1 h2;
    expand_from_step (as_seq h0 key) (v i) (as_seq h0 rk) x

(** Expand the key into [rk]: [rk] then holds [aes_expand_key key]. *)
val expand_key_buf (key : lbuffer UInt8.t 32) (rk : lbuffer UInt32.t 60)
  : ST unit
    (requires fun h -> live h key /\ live h rk /\
                       loc_disjoint (loc_buffer rk) (loc_buffer key))
    (ensures fun h0 _ h1 ->
      live h1 key /\ live h1 rk /\ modifies (loc_buffer rk) h0 h1 /\
      as_seq h1 rk == S.aes_expand_key (as_seq h0 key))
let expand_key_buf key rk =
  let h0 = HST.get () in
  length_as_seq h0 key;
  length_as_seq h0 rk;
  expand_loop key rk 0ul;
  P.slice_is_empty (as_seq h0 rk) 0;
  P.slice_length (S.aes_expand_key (as_seq h0 key));
  putw_all (as_seq h0 rk) (Seq.slice (S.aes_expand_key (as_seq h0 key)) 0 60)

#push-options "--fuel 0 --ifuel 0"
(** Expand the key and encrypt one block: the specification's
    [aes_encrypt].  [rk] receives the schedule. *)
val aes256_encrypt_block (key : lbuffer UInt8.t 32) (rk : lbuffer UInt32.t 60)
                         (src : lbuffer UInt8.t 16) (dst : lbuffer UInt8.t 16)
  : ST unit
    (requires fun h -> live h key /\ live h rk /\ live h src /\ live h dst /\
                       loc_disjoint (loc_buffer rk) (loc_buffer key) /\
                       loc_disjoint (loc_buffer rk) (loc_buffer src) /\
                       loc_disjoint (loc_buffer dst) (loc_buffer key) /\
                       loc_disjoint (loc_buffer dst) (loc_buffer src) /\
                       loc_disjoint (loc_buffer dst) (loc_buffer rk))
    (ensures fun h0 _ h1 ->
      live h1 key /\ live h1 rk /\ live h1 src /\ live h1 dst /\
      modifies (loc_union (loc_buffer rk) (loc_buffer dst)) h0 h1 /\
      as_seq h1 dst == S.aes_encrypt (as_seq h0 key) (as_seq h0 src))
let aes256_encrypt_block key rk src dst =
  let h0 = HST.get () in
  expand_key_buf key rk;
  let h1 = HST.get () in
  loc_disjoint_sym (loc_buffer rk) (loc_buffer key);
  loc_disjoint_sym (loc_buffer rk) (loc_buffer src);
  modifies_buffer_elim src (loc_buffer rk) h0 h1;
  modifies_buffer_elim key (loc_buffer rk) h0 h1;
  modifies_buffer_elim dst (loc_buffer rk) h0 h1;
  encrypt_block_buf rk src dst;
  let h2 = HST.get () in
  loc_disjoint_sym (loc_buffer dst) (loc_buffer key);
  modifies_buffer_elim key (loc_buffer dst) h1 h2;
  modifies_buffer_elim src (loc_buffer dst) h1 h2;
  loc_includes_refl (loc_buffer rk);
  loc_includes_refl (loc_buffer dst);
  loc_includes_union_l (loc_buffer rk) (loc_buffer dst) (loc_buffer rk);
  loc_includes_union_l (loc_buffer rk) (loc_buffer dst) (loc_buffer dst);
  modifies_loc_includes (loc_union (loc_buffer rk) (loc_buffer dst)) h1 h2 (loc_buffer dst);
  modifies_trans_linear (loc_buffer rk) (loc_union (loc_buffer rk) (loc_buffer dst)) h0 h1 h2
#pop-options
