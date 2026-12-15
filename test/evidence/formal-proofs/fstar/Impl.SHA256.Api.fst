(**
 * Impl.SHA256.Api -- the public surface of the verified SHA-256 (D06-B
 * charter extraction): one function, [sha256], whose postcondition is
 * [Spec.SHA256.sha256] of the first [len] bytes of [msg].
 *
 * KaRaMeL extracts this module as the API of one bundle
 * ([scripts/fstar-extract.sh]): the [Impl.SHA256.*] modules and the
 * [Spec.*] definitions the code reaches are bundled into it as private
 * (static) code, so [Impl_SHA256_Api_sha256] is the only entry point of
 * the extracted C.
 *
 * The function hashes the full 64-byte blocks of the message where they
 * are, then builds the one or two padding blocks (FIPS 180-4 Section
 * 5.1.1) in a 128-byte buffer and hashes them.  The caller supplies
 * the scratch space that holds message-derived data -- the state (8
 * words), the schedule (64 words) and the padding (128 bytes) -- so that
 * it can wipe it; the round constants (64 words, public) are on the
 * stack of this function.  Every branch and every memory access depends
 * on [len] only (public), never on the bytes of the message.
 *
 * Messages are at most 2^32 - 1 bytes long ([len] is a [UInt32.t]).
 *
 * Reference: FIPS 180-4.  Not yet independently reviewed
 * (ASSURANCE_PENDING).
 *)
module Impl.SHA256.Api

#set-options "--z3rlimit 200 --fuel 1 --ifuel 1"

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
module A    = Impl.SHA256.SpecAux
module L    = Impl.SHA256.Low
module C    = Impl.SHA256.Core

(** -------------------------------------------------------------------- **)
(** Constants                                                             **)
(** -------------------------------------------------------------------- **)

(** FIPS 180-4 Section 5.3.3, as a literal so that KaRaMeL emits an array
    initializer; [iv_list_eq] ties it to the specification. *)
inline_for_extraction noextract
let iv_list : list U32.t = [
    0x6a09e667ul; 0xbb67ae85ul; 0x3c6ef372ul; 0xa54ff53aul;
    0x510e527ful; 0x9b05688cul; 0x1f83d9abul; 0x5be0cd19ul ]

(** FIPS 180-4 Section 4.2.2; [k_list_eq] ties it to the specification. *)
inline_for_extraction noextract
let k_list : list U32.t = [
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
    0x90befffaul; 0xa4506cebul; 0xbef9a3f7ul; 0xc67178f2ul ]

val iv_list_eq : unit -> Lemma (Seq.seq_of_list iv_list == S.init_hash /\
                                List.Tot.length iv_list = 8)
let iv_list_eq () =
  assert_norm (iv_list == S.init_hash_list);
  assert_norm (List.Tot.length iv_list = 8)

val k_list_eq : unit -> Lemma (Seq.seq_of_list k_list == S.k_table /\
                               List.Tot.length k_list = 64)
let k_list_eq () =
  assert_norm (k_list == S.k_table_list);
  assert_norm (List.Tot.length k_list = 64)

(** -------------------------------------------------------------------- **)
(** The padding blocks                                                    **)
(** -------------------------------------------------------------------- **)

(** What the code writes into the 128-byte buffer is [A.pad_tail]: [l1] is
    the buffer after the remaining message bytes are copied to its front,
    [l3] after 0x80 is written behind them and the bit length at [e]. *)
#push-options "--z3rlimit 400"
val tail_eq : src:seq U8.t -> q:nat -> rl:nat{rl < 64 /\ q + rl <= Seq.length src}
  -> l1:seq U8.t{Seq.length l1 = 128} -> l3:seq U8.t{Seq.length l3 = 128}
  -> bl:U64.t -> e:nat
  -> Lemma (requires
             e = (if rl <= 55 then 56 else 120) /\
             Seq.slice l1 0 rl == Seq.slice src q (q + rl) /\
             Seq.slice l1 rl 128 == Seq.slice (Seq.create 128 0uy) rl 128 /\
             (forall (j:nat). j < 128 /\ (j < e \/ e + 8 <= j) /\ j <> rl ==>
                Seq.index l3 j == Seq.index l1 j) /\
             Seq.index l3 rl == 0x80uy /\
             (forall (k:nat). k < 8 ==>
                Seq.index l3 (e + k) == Seq.index (S.uint64_to_be_bytes bl) k))
           (ensures Seq.slice l3 0 (e + 8) == A.pad_tail (Seq.slice src q (q + rl)) bl)
let tail_eq src q rl l1 l3 bl e =
  let r = Seq.slice src q (q + rl) in
  let t = A.pad_tail r bl in
  let n = e + 8 in
  let aux (j:nat{j < n}) : Lemma (Seq.index (Seq.slice l3 0 n) j == Seq.index t j) =
    if j < rl then begin
      assert (Seq.index l3 j == Seq.index l1 j);
      assert (Seq.index (Seq.slice l1 0 rl) j == Seq.index l1 j);
      assert (Seq.index r j == Seq.index src (q + j))
    end
    else if j = rl then ()
    else if j < e then begin
      assert (Seq.index l3 j == Seq.index l1 j);
      assert (Seq.index (Seq.slice l1 rl 128) (j - rl) == Seq.index l1 j);
      assert (Seq.index (Seq.slice (Seq.create 128 0uy) rl 128) (j - rl) == 0uy)
    end
    else assert (Seq.index l3 (e + (j - e)) == Seq.index (S.uint64_to_be_bytes bl) (j - e))
  in
  Cl.forall_intro aux;
  Seq.lemma_eq_intro (Seq.slice l3 0 n) t;
  Seq.lemma_eq_elim (Seq.slice l3 0 n) t
#pop-options

(** -------------------------------------------------------------------- **)
(** SHA-256                                                               **)
(** -------------------------------------------------------------------- **)

(** The initial hash value as working words. *)
inline_for_extraction noextract
let iv8 : C.st8 = {
  C.s0 = 0x6a09e667ul; C.s1 = 0xbb67ae85ul; C.s2 = 0x3c6ef372ul; C.s3 = 0xa54ff53aul;
  C.s4 = 0x510e527ful; C.s5 = 0x9b05688cul; C.s6 = 0x1f83d9abul; C.s7 = 0x5be0cd19ul }

#push-options "--fuel 9 --ifuel 2"
val iv8_eq : unit -> Lemma (C.to_hs iv8 == S.init_hash /\ Seq.length S.init_hash = 8)
let iv8_eq () =
  C.to_hs_index iv8;
  iv_list_eq ();
  FStar.Seq.Properties.lemma_seq_of_list_index iv_list 0;
  FStar.Seq.Properties.lemma_seq_of_list_index iv_list 1;
  FStar.Seq.Properties.lemma_seq_of_list_index iv_list 2;
  FStar.Seq.Properties.lemma_seq_of_list_index iv_list 3;
  FStar.Seq.Properties.lemma_seq_of_list_index iv_list 4;
  FStar.Seq.Properties.lemma_seq_of_list_index iv_list 5;
  FStar.Seq.Properties.lemma_seq_of_list_index iv_list 6;
  FStar.Seq.Properties.lemma_seq_of_list_index iv_list 7;
  C.eq8 (C.to_hs iv8) S.init_hash
#pop-options

(* [pad_last], [pad_blocks], [bit_len] and [sha256_kb] are private:
   KaRaMeL emits them as static functions, so [sha256] is the only entry
   point of the extracted C (the first extraction, 2026-12-15, exported
   all five).

   The proof of [sha256] is split into three functions so that every
   query is small: run 2 of the drafts (2026-12-14) proved the single
   function in one query only in part (two of its split queries took
   440 s and 1680 s, one failed after 1489 s).  The compression facts of
   Spec.SHA256 are hidden from these queries: nothing here unfolds
   [S.compress]. *)

(** [pad_last msg q rem last bl]: writes the padding blocks of the [rem]
    bytes of [msg] at offset [q] (FIPS 180-4 Section 5.1.1) into [last],
    which is zero on entry; [bl] is the message length in bits. *)
#push-options "--z3rlimit 400 --using_facts_from '* -Spec.SHA256.compress -Spec.SHA256.compress_foldback -Spec.SHA256.rounds -Spec.SHA256.schedule'"
private val pad_last (msg : buffer U8.t) (q rem : U32.t) (last : lbuffer U8.t 128) (bl : U64.t)
  : Stack unit
    (requires fun h -> live h msg /\ live h last /\ disjoint msg last /\
       U32.v rem < 64 /\ U32.v q + U32.v rem <= length msg /\
       as_seq h last == Seq.create 128 0uy)
    (ensures fun h0 _ h1 -> modifies (loc_buffer last) h0 h1 /\ live h1 last /\
       Seq.slice (as_seq h1 last) 0 (if U32.v rem <= 55 then 64 else 128) ==
         A.pad_tail (Seq.slice (as_seq h0 msg) (U32.v q) (U32.v q + U32.v rem)) bl)
private let pad_last msg q rem last bl =
  let h0 = HST.get () in
  blit msg q last 0ul rem;
  let hb = HST.get () in
  assert (Seq.slice (as_seq hb last) 0 (U32.v rem) ==
          Seq.slice (as_seq h0 msg) (U32.v q) (U32.v q + U32.v rem));
  assert (Seq.slice (as_seq hb last) (U32.v rem) 128 ==
          Seq.slice (Seq.create 128 0uy) (U32.v rem) 128);
  upd last rem 0x80uy;
  let hu = HST.get () in
  assert (Seq.index (as_seq hu last) (U32.v rem) == 0x80uy);
  assert (forall (j:nat). j < 128 /\ j <> U32.v rem ==>
            Seq.index (as_seq hu last) j == Seq.index (as_seq hb last) j);
  if U32.lte rem 55ul then begin
    L.store_be64 last 56ul bl;
    let h3 = HST.get () in
    tail_eq (as_seq h0 msg) (U32.v q) (U32.v rem) (as_seq hb last) (as_seq h3 last) bl 56
  end else begin
    L.store_be64 last 120ul bl;
    let h3 = HST.get () in
    tail_eq (as_seq h0 msg) (U32.v q) (U32.v rem) (as_seq hb last) (as_seq h3 last) bl 120
  end
#pop-options

(** [pad_blocks st kb ws last two]: hashes the first 64 bytes of [last]
    into [st], and the next 64 too if [two]. *)
#push-options "--z3rlimit 400 --using_facts_from '* -Spec.SHA256.compress -Spec.SHA256.compress_foldback -Spec.SHA256.rounds -Spec.SHA256.schedule'"
private val pad_blocks (st : lbuffer U32.t 8) (kb : lbuffer U32.t 64) (ws : lbuffer U32.t 64)
               (last : lbuffer U8.t 128) (two : bool)
  : Stack unit
    (requires fun h -> live h st /\ live h kb /\ live h ws /\ live h last /\
       disjoint st kb /\ disjoint st ws /\ disjoint kb ws /\
       disjoint last st /\ disjoint last ws /\
       as_seq h kb == S.k_table)
    (ensures fun h0 _ h1 ->
       modifies (loc_union (loc_buffer st) (loc_buffer ws)) h0 h1 /\ live h1 st /\
       as_seq h1 st == A.blocks (as_seq h0 st)
                         (Seq.slice (as_seq h0 last) 0 (if two then 128 else 64)))
private let pad_blocks st kb ws last two =
  let h0 = HST.get () in
  let b0 : Ghost.erased (s:seq U8.t{Seq.length s = 64}) =
    Ghost.hide (Seq.slice (as_seq h0 last) 0 64) in
  A.blocks_one (as_seq h0 st) (Ghost.reveal b0);
  L.compress_buf st kb ws last 0ul;
  let h1 = HST.get () in
  assert (as_seq h1 st == A.blocks (as_seq h0 st) (Ghost.reveal b0));
  if two then begin
    let b1 : Ghost.erased (s:seq U8.t{Seq.length s = 64}) =
      Ghost.hide (Seq.slice (as_seq h0 last) 64 128) in
    Seq.lemma_eq_intro (Seq.slice (as_seq h0 last) 0 128)
                       (Seq.append (Ghost.reveal b0) (Ghost.reveal b1));
    A.blocks_snoc (as_seq h0 st) (Ghost.reveal b0) (Ghost.reveal b1);
    assert (as_seq h1 last == as_seq h0 last);
    assert (as_seq h1 kb == S.k_table);
    L.compress_buf st kb ws last 64ul
  end
#pop-options

(** The digest equation: the state after the full blocks of [m] and then
    its padding blocks is [S.process_blocks S.init_hash (S.pad m)].  One
    query per step (run 3: as one query it ran out of resources after
    719 s; split, every step took under a minute). *)
#push-options "--z3rlimit 400 --split_queries always"
val final_eq : m:seq U8.t{A.len32_ok (Seq.length m)} -> hq:S.hash_state
  -> Lemma (requires hq == A.blocks S.init_hash
                             (Seq.slice m 0 (Seq.length m - Seq.length m % 64)))
           (ensures  S.process_blocks S.init_hash (S.pad m) ==
                     A.blocks hq (A.pad_tail
                       (Seq.slice m (Seq.length m - Seq.length m % 64) (Seq.length m))
                       (U64.uint_to_t (Seq.length m * 8))))
let final_eq m hq =
  S.init_hash_length_lemma ();
  let len = Seq.length m in
  let q = len - len % 64 in
  FStar.Math.Lemmas.euclidean_division_definition len 64;
  FStar.Math.Lemmas.cancel_mul_mod (len / 64) 64;
  assert (q % 64 = 0);
  FStar.Math.Lemmas.lemma_mult_lt_right 8 len (pow2 32);
  assert (len * 8 < pow2 64);
  let r = Seq.slice m q len in
  assert (Seq.length r = len % 64);
  let t = A.pad_tail r (U64.uint_to_t (len * 8)) in
  assert (Seq.length t % 64 = 0);
  A.pad_split m;
  A.blocks_append S.init_hash (Seq.slice m 0 q) t;
  A.process_blocks_eq S.init_hash (S.pad m)
#pop-options

(** [S.sha256], unfolded once, in a query of its own. *)
val sha256_def : m:seq U8.t{Seq.length m < pow2 61}
  -> Lemma (S.sha256 m == S.hash_to_bytes (S.process_blocks S.init_hash (S.pad m)))
let sha256_def m = ()

(** [S.sha256] of [m], given the state after its padded blocks. *)
val digest_eq : m:seq U8.t{A.len32_ok (Seq.length m)} -> hs:S.hash_state
  -> o:seq U8.t
  -> Lemma (requires hs == S.process_blocks S.init_hash (S.pad m) /\
                     o == S.hash_to_bytes hs)
           (ensures o == S.sha256 m)
let digest_eq m hs o = sha256_def m

(** The message length in bits, [8 len] (below 2^35, no overflow). *)
#push-options "--z3rlimit 100"
private val bit_len : len:U32.t
  -> Pure U64.t (requires True)
       (ensures fun bl -> U64.v bl = U32.v len * 8 /\ bl == U64.uint_to_t (U32.v len * 8))
private let bit_len len =
  FStar.Math.Lemmas.pow2_lt_compat 64 35;
  FStar.Math.Lemmas.pow2_plus 32 3;
  assert_norm (pow2 3 = 8);
  FStar.Math.Lemmas.lemma_mult_lt_right 8 (U32.v len) (pow2 32);
  let bl = U64.mul (Cast.uint32_to_uint64 len) 8uL in
  U64.uv_inv bl;
  bl
#pop-options

(** The digest, with the round constants in [kb], supplied by [sha256].
    No stack frame: run 7 proved every step of the single function except
    its postcondition after [pop_frame] (canceled after 644 s), where the
    frame and the digest were one query.  The bit length and the digest
    equation are separate ([bit_len], [digest_eq]): in run 8 a step of this
    function crashed Z3 4.13.3 (internal assertion in its arithmetic
    solver, lar_solver.cpp:1066) after 80 steps had been proved. *)
#push-options "--z3rlimit 400 --split_queries always"
private val sha256_kb (msg : buffer U8.t) (len : U32.t) (out : lbuffer U8.t 32)
              (st : lbuffer U32.t 8) (ws : lbuffer U32.t 64) (last : lbuffer U8.t 128)
              (kb : lbuffer U32.t 64)
  : Stack unit
    (requires fun h -> live h msg /\ live h out /\ live h st /\ live h ws /\ live h last /\
       live h kb /\
       disjoint msg out /\ disjoint msg st /\ disjoint msg ws /\ disjoint msg last /\
       disjoint out st /\ disjoint out ws /\ disjoint out last /\
       disjoint st ws /\ disjoint st last /\ disjoint ws last /\
       disjoint kb msg /\ disjoint kb out /\ disjoint kb st /\ disjoint kb ws /\
       disjoint kb last /\
       as_seq h kb == S.k_table /\
       U32.v len <= length msg)
    (ensures fun h0 _ h1 ->
       modifies (loc_union (loc_buffer out)
                 (loc_union (loc_buffer st) (loc_union (loc_buffer ws) (loc_buffer last)))) h0 h1 /\
       A.len32_ok (U32.v len) /\
       as_seq h1 out == S.sha256 (Seq.slice (as_seq h0 msg) 0 (U32.v len)))
private let sha256_kb msg len out st ws last kb =
  let hin = HST.get () in
  A.len32_facts (U32.v len);
  let m : Ghost.erased (s:seq U8.t{A.len32_ok (Seq.length s)}) =
    Ghost.hide (Seq.slice (as_seq hin msg) 0 (U32.v len)) in
  iv8_eq ();
  L.store_st st iv8;
  fill last 0uy 128ul;
  let h0 = HST.get () in
  A.slice_all (as_seq h0 last);
  assert (as_seq h0 last == Seq.create 128 0uy);
  assert (as_seq h0 st == S.init_hash);
  assert (as_seq h0 kb == S.k_table);
  assert (as_seq h0 msg == as_seq hin msg);
  assert (Seq.slice (as_seq h0 msg) 0 0 `Seq.equal` Seq.empty);
  (* the full blocks, in place *)
  let nb = U32.div len 64ul in
  let q = U32.mul nb 64ul in
  let rem = U32.sub len q in
  FStar.Math.Lemmas.euclidean_division_definition (U32.v len) 64;
  assert (U32.v q = U32.v len - U32.v len % 64 /\ U32.v rem = U32.v len % 64);
  L.full_blocks st kb ws msg (Ghost.hide S.init_hash) 0ul nb;
  let h1 = HST.get () in
  let hq : Ghost.erased S.hash_state = Ghost.hide (as_seq h1 st) in
  FStar.Seq.Properties.slice_slice (as_seq h0 msg) 0 (U32.v len) 0 (U32.v q);
  FStar.Seq.Properties.slice_slice (as_seq h0 msg) 0 (U32.v len) (U32.v q) (U32.v len);
  final_eq (Ghost.reveal m) (Ghost.reveal hq);
  (* the padding blocks *)
  let bl = bit_len len in
  pad_last msg q rem last bl;
  let h2 = HST.get () in
  assert (as_seq h2 kb == S.k_table);
  assert (as_seq h2 st == Ghost.reveal hq);
  pad_blocks st kb ws last (U32.gt rem 55ul);
  let h4 = HST.get () in
  assert (as_seq h4 st == S.process_blocks S.init_hash (S.pad (Ghost.reveal m)));
  L.store_out_loop out st 0ul;
  let h5 = HST.get () in
  digest_eq (Ghost.reveal m) (as_seq h4 st) (as_seq h5 out)
#pop-options

(** [sha256 msg len out st ws last]: [out] receives the SHA-256 digest of
    the first [len] bytes of [msg].  [st], [ws] and [last] are scratch
    space supplied by the caller (who wipes it: it holds data derived from
    the message, which may be secret, for instance an HMAC key block); its
    contents on entry do not matter.  The round constants (public) are on
    the stack of this function. *)
val sha256 (msg : buffer U8.t) (len : U32.t) (out : lbuffer U8.t 32)
           (st : lbuffer U32.t 8) (ws : lbuffer U32.t 64) (last : lbuffer U8.t 128)
  : Stack unit
    (requires fun h -> live h msg /\ live h out /\ live h st /\ live h ws /\ live h last /\
       disjoint msg out /\ disjoint msg st /\ disjoint msg ws /\ disjoint msg last /\
       disjoint out st /\ disjoint out ws /\ disjoint out last /\
       disjoint st ws /\ disjoint st last /\ disjoint ws last /\
       U32.v len <= length msg)
    (ensures fun h0 _ h1 ->
       modifies (loc_union (loc_buffer out)
                 (loc_union (loc_buffer st) (loc_union (loc_buffer ws) (loc_buffer last)))) h0 h1 /\
       A.len32_ok (U32.v len) /\
       as_seq h1 out == S.sha256 (Seq.slice (as_seq h0 msg) 0 (U32.v len)))
let sha256 msg len out st ws last =
  k_list_eq ();
  push_frame ();
  let kb = alloca_of_list k_list in
  sha256_kb msg len out st ws last kb;
  pop_frame ()
