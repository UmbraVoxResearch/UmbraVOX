module Impl.AES256GCM.GCM

#set-options "--z3rlimit 200 --fuel 1 --ifuel 1"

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
module G  = Spec.GCM
module GF = Spec.GaloisField
module S  = Spec.AES256
module SA = Impl.AES256GCM.SpecAux
module GF128 = Impl.AES256GCM.GF128
module L  = Impl.AES256GCM.Low
module B  = Impl.AES256GCM.Buf

(** -------------------------------------------------------------------- **)
(** Counter increment                                                     **)
(** -------------------------------------------------------------------- **)

(** The definition of [G.incr32], which that module hides from the SMT
    solver, restated verbatim: same arithmetic, visible here. *)
let incr32_form (cb : seq UInt8.t{Seq.length cb = 16})
    : (s:seq UInt8.t{Seq.length s = 16}) =
  let prefix = Seq.slice cb 0 12 in
  let ctr_bytes = Seq.slice cb 12 16 in
  let ctr = UInt32.v (
    UInt32.logor
      (UInt32.logor
        (UInt32.shift_left (FStar.Int.Cast.uint8_to_uint32 (Seq.index ctr_bytes 0)) 24ul)
        (UInt32.shift_left (FStar.Int.Cast.uint8_to_uint32 (Seq.index ctr_bytes 1)) 16ul))
      (UInt32.logor
        (UInt32.shift_left (FStar.Int.Cast.uint8_to_uint32 (Seq.index ctr_bytes 2)) 8ul)
        (FStar.Int.Cast.uint8_to_uint32 (Seq.index ctr_bytes 3)))) in
  let new_ctr = FStar.UInt32.uint_to_t ((ctr + 1) % pow2 32) in
  let new_ctr_list = [
      FStar.Int.Cast.uint32_to_uint8 (UInt32.shift_right new_ctr 24ul);
      FStar.Int.Cast.uint32_to_uint8 (UInt32.shift_right new_ctr 16ul);
      FStar.Int.Cast.uint32_to_uint8 (UInt32.shift_right new_ctr 8ul);
      FStar.Int.Cast.uint32_to_uint8 new_ctr
    ] in
  let _ = assert_norm (List.Tot.length new_ctr_list = 4) in
  let new_ctr_bytes : (s:seq UInt8.t{Seq.length s = 4}) =
    Seq.seq_of_list new_ctr_list in
  (* Proof: Seq.length prefix = 12 (from Seq.slice of length-16 sequence at 0..12)
            Seq.length new_ctr_bytes = 4 (from seq_of_list of 4-element list)
            Seq.length (append prefix new_ctr_bytes) = 12 + 4 = 16
            by Seq.lemma_len_append.  Z3 can close this arithmetic goal
            given the length refinements in scope. *)
  Seq.append prefix new_ctr_bytes

(** The hidden definition is its visible twin: both sides reduce to the
    same normal form, which [assert_norm] hands to the solver. *)
val incr32_eq (cb : seq UInt8.t{Seq.length cb = 16})
  : Lemma (G.incr32 cb == incr32_form cb)
let incr32_eq cb = assert_norm (G.incr32 cb == incr32_form cb)

(** The counter word of a block: bytes 12..15, most significant first. *)
let ctr32 (s : seq UInt8.t{Seq.length s = 16}) : UInt32.t =
  let open FStar.Int.Cast in
  UInt32.logor
    (UInt32.logor
       (UInt32.shift_left (uint8_to_uint32 (Seq.index s 12)) 24ul)
       (UInt32.shift_left (uint8_to_uint32 (Seq.index s 13)) 16ul))
    (UInt32.logor
       (UInt32.shift_left (uint8_to_uint32 (Seq.index s 14)) 8ul)
       (uint8_to_uint32 (Seq.index s 15)))

(** Plus one, modulo 2^32. *)
let ctr32_succ (s : seq UInt8.t{Seq.length s = 16}) : UInt32.t =
  UInt32.add_mod (ctr32 s) 1ul

(** Byte [k] of a word, most significant first. *)
let byte_of (w : UInt32.t) (k : UInt32.t{v k < 4}) : UInt8.t =
  let open FStar.Int.Cast in
  if k = 0ul then uint32_to_uint8 (UInt32.shift_right w 24ul)
  else if k = 1ul then uint32_to_uint8 (UInt32.shift_right w 16ul)
  else if k = 2ul then uint32_to_uint8 (UInt32.shift_right w 8ul)
  else uint32_to_uint8 w

(** Replacing the last four bytes is appending them to the prefix. *)
val upd4_tail : s:seq UInt8.t{Seq.length s = 16} -> c0:UInt8.t -> c1:UInt8.t
  -> c2:UInt8.t -> c3:UInt8.t
  -> Lemma (Seq.append (Seq.slice s 0 12) (Seq.seq_of_list [c0; c1; c2; c3]) ==
            Seq.upd (Seq.upd (Seq.upd (Seq.upd s 12 c0) 13 c1) 14 c2) 15 c3)
let upd4_tail s c0 c1 c2 c3 =
  let u1 = Seq.upd s 12 c0 in
  let u2 = Seq.upd u1 13 c1 in
  let u3 = Seq.upd u2 14 c2 in
  let r  = Seq.upd u3 15 c3 in
  let a  = Seq.slice s 0 12 in
  let l  = Seq.seq_of_list [c0; c1; c2; c3] in
  Seq.lemma_len_slice s 0 12;
  assert_norm (Seq.length (Seq.seq_of_list [c0; c1; c2; c3]) = 4);
  Seq.lemma_len_upd 12 c0 s;
  Seq.lemma_len_upd 13 c1 u1;
  Seq.lemma_len_upd 14 c2 u2;
  Seq.lemma_len_upd 15 c3 u3;
  Seq.lemma_len_append a l;
  let aux (i:nat{i < 16})
    : Lemma (Seq.index (Seq.append a l) i == Seq.index r i) =
    Seq.lemma_len_slice s 0 12;
    if i < 12 then (
      Seq.lemma_index_app1 a l i;
      Seq.lemma_index_slice s 0 12 i;
      Seq.lemma_index_upd2 u3 15 c3 i;
      Seq.lemma_index_upd2 u2 14 c2 i;
      Seq.lemma_index_upd2 u1 13 c1 i;
      Seq.lemma_index_upd2 s 12 c0 i
    ) else (
      Seq.lemma_index_app2 a l i;
      if i = 12 then (
        Seq.lemma_index_upd2 u3 15 c3 i;
        Seq.lemma_index_upd2 u2 14 c2 i;
        Seq.lemma_index_upd2 u1 13 c1 i;
        Seq.lemma_index_upd1 s 12 c0
      ) else if i = 13 then (
        Seq.lemma_index_upd2 u3 15 c3 i;
        Seq.lemma_index_upd2 u2 14 c2 i;
        Seq.lemma_index_upd1 u1 13 c1
      ) else if i = 14 then (
        Seq.lemma_index_upd2 u3 15 c3 i;
        Seq.lemma_index_upd1 u2 14 c2
      ) else (
        Seq.lemma_index_upd1 u3 15 c3
      );
      P.lemma_seq_of_list_index [c0; c1; c2; c3] (i - 12)
    )
  in
  FStar.Classical.forall_intro aux;
  Seq.lemma_eq_intro (Seq.append a l) r

(** The twin on an update chain: the form the code writes. *)
val incr32_form_upd : s:seq UInt8.t{Seq.length s = 16}
  -> Lemma (incr32_form s ==
            Seq.upd (Seq.upd (Seq.upd (Seq.upd s 12 (byte_of (ctr32_succ s) 0ul))
                                 13 (byte_of (ctr32_succ s) 1ul))
                            14 (byte_of (ctr32_succ s) 2ul))
                    15 (byte_of (ctr32_succ s) 3ul))
let incr32_form_upd s =
  upd4_tail s (byte_of (ctr32_succ s) 0ul) (byte_of (ctr32_succ s) 1ul)
             (byte_of (ctr32_succ s) 2ul) (byte_of (ctr32_succ s) 3ul);
  Seq.lemma_index_slice s 12 16 0;
  Seq.lemma_index_slice s 12 16 1;
  Seq.lemma_index_slice s 12 16 2;
  Seq.lemma_index_slice s 12 16 3;
  UInt32.v_inj (UInt32.add_mod (ctr32 s) 1ul)
               (UInt32.uint_to_t ((UInt32.v (ctr32 s) + 1) % pow2 32))

(** Increment the counter block in place. *)
val incr32_buf (cb : lbuffer UInt8.t 16) : ST unit
  (requires fun h -> live h cb)
  (ensures fun h0 _ h1 ->
     live h1 cb /\ modifies (loc_buffer cb) h0 h1 /\
     as_seq h1 cb == G.incr32 (as_seq h0 cb))
let incr32_buf cb =
  let h0 = HST.get () in
  let b12 = LowStar.Buffer.index cb 12ul in
  let b13 = LowStar.Buffer.index cb 13ul in
  let b14 = LowStar.Buffer.index cb 14ul in
  let b15 = LowStar.Buffer.index cb 15ul in
  let open FStar.Int.Cast in
  let ctr =
    UInt32.logor
      (UInt32.logor
         (UInt32.shift_left (uint8_to_uint32 b12) 24ul)
         (UInt32.shift_left (uint8_to_uint32 b13) 16ul))
      (UInt32.logor
         (UInt32.shift_left (uint8_to_uint32 b14) 8ul)
         (uint8_to_uint32 b15)) in
  let w = UInt32.add_mod ctr 1ul in
  let c0 = uint32_to_uint8 (UInt32.shift_right w 24ul) in
  let c1 = uint32_to_uint8 (UInt32.shift_right w 16ul) in
  let c2 = uint32_to_uint8 (UInt32.shift_right w 8ul) in
  let c3 = uint32_to_uint8 w in
  LowStar.Buffer.upd' cb 12ul c0;
  let h1 = HST.get () in
  length_as_seq h0 cb;
  g_upd_seq_as_seq cb (Seq.upd (as_seq h0 cb) 12 c0) h0;
  LowStar.Buffer.upd' cb 13ul c1;
  let h2 = HST.get () in
  length_as_seq h1 cb;
  g_upd_seq_as_seq cb (Seq.upd (as_seq h1 cb) 13 c1) h1;
  LowStar.Buffer.upd' cb 14ul c2;
  let h3 = HST.get () in
  length_as_seq h2 cb;
  g_upd_seq_as_seq cb (Seq.upd (as_seq h2 cb) 14 c2) h2;
  LowStar.Buffer.upd' cb 15ul c3;
  let h4 = HST.get () in
  length_as_seq h3 cb;
  g_upd_seq_as_seq cb (Seq.upd (as_seq h3 cb) 15 c3) h3;
  incr32_eq (as_seq h0 cb);
  incr32_form_upd (as_seq h0 cb);
  loc_includes_refl (loc_buffer cb);
  modifies_trans_linear (loc_buffer cb) (loc_buffer cb) h0 h1 h2;
  modifies_trans_linear (loc_buffer cb) (loc_buffer cb) h0 h2 h3;
  modifies_trans_linear (loc_buffer cb) (loc_buffer cb) h0 h3 h4
(** -------------------------------------------------------------------- **)
(** GHASH                                                                **)
(** -------------------------------------------------------------------- **)

(** Inside a run of whole blocks one more step stays inside the run. *)
val mod16_lt_step : off:nat -> n:nat{off < n /\ off % 16 = 0 /\ n % 16 = 0}
  -> Lemma (off + 16 <= n)
let mod16_lt_step off n = ()

(** Eight bytes at [off], most significant first: the arithmetic of
    [GF.be_bytes_to_uint64] on the bytes the code reads. *)
val load64_be (b : buffer UInt8.t) (off : UInt32.t) : ST UInt64.t
  (requires fun h -> live h b /\
                     v off + 8 <= LowStar.Buffer.length b /\ v off + 8 <= pow2 32)
  (ensures fun h0 x h1 -> h1 == h0 /\ live h1 b /\
     x == GF.be_bytes_to_uint64 (as_seq h0 b) (v off))
let load64_be b off =
  let b0 = LowStar.Buffer.index b off in
  let b1 = LowStar.Buffer.index b (U32.add off 1ul) in
  let b2 = LowStar.Buffer.index b (U32.add off 2ul) in
  let b3 = LowStar.Buffer.index b (U32.add off 3ul) in
  let b4 = LowStar.Buffer.index b (U32.add off 4ul) in
  let b5 = LowStar.Buffer.index b (U32.add off 5ul) in
  let b6 = LowStar.Buffer.index b (U32.add off 6ul) in
  let b7 = LowStar.Buffer.index b (U32.add off 7ul) in
  let open FStar.Int.Cast in
  UInt64.logor
    (UInt64.logor
       (UInt64.logor (UInt64.shift_left (uint8_to_uint64 b0) 56ul)
                     (UInt64.shift_left (uint8_to_uint64 b1) 48ul))
       (UInt64.logor (UInt64.shift_left (uint8_to_uint64 b2) 40ul)
                     (UInt64.shift_left (uint8_to_uint64 b3) 32ul)))
    (UInt64.logor
       (UInt64.logor (UInt64.shift_left (uint8_to_uint64 b4) 24ul)
                     (UInt64.shift_left (uint8_to_uint64 b5) 16ul))
       (UInt64.logor (UInt64.shift_left (uint8_to_uint64 b6) 8ul)
                     (uint8_to_uint64 b7)))

(** A block of the input is the field element of its bytes. *)
val bs_to_gf_slice (input : seq UInt8.t) (off : nat)
  (o16 : nat{o16 = off + 16 /\ o16 <= Seq.length input})
  : Lemma (GF.bs_to_gf (Seq.slice input off o16) ==
           (GF.be_bytes_to_uint64 input off, GF.be_bytes_to_uint64 input (off + 8)))
let bs_to_gf_slice input off o16 =
  Seq.lemma_len_slice input off o16;
  Seq.lemma_index_slice input off o16 0;
  Seq.lemma_index_slice input off o16 1;
  Seq.lemma_index_slice input off o16 2;
  Seq.lemma_index_slice input off o16 3;
  Seq.lemma_index_slice input off o16 4;
  Seq.lemma_index_slice input off o16 5;
  Seq.lemma_index_slice input off o16 6;
  Seq.lemma_index_slice input off o16 7;
  Seq.lemma_index_slice input off o16 8;
  Seq.lemma_index_slice input off o16 9;
  Seq.lemma_index_slice input off o16 10;
  Seq.lemma_index_slice input off o16 11;
  Seq.lemma_index_slice input off o16 12;
  Seq.lemma_index_slice input off o16 13;
  Seq.lemma_index_slice input off o16 14;
  Seq.lemma_index_slice input off o16 15

(** One GHASH step: the 16 bytes at [off]. *)
val ghash_step (h : GF.gf128) (y : GF.gf128) (b : buffer UInt8.t) (off : UInt32.t)
  : ST GF.gf128
  (requires fun hh -> live hh b /\ v off + 16 <= LowStar.Buffer.length b /\
                     v off + 16 <= pow2 32)
  (ensures fun h0 y1 h1 -> h1 == h0 /\ live h1 b /\
     y1 == GF.gf_mul (GF.gf_xor y (GF.bs_to_gf (Seq.slice (as_seq h0 b) (v off) (v off + 16)))) h)
let ghash_step h y b off =
  let hi = load64_be b off in
  let lo = load64_be b (U32.add off 8ul) in
  let h0 = HST.get () in
  length_as_seq h0 b;
  bs_to_gf_slice (as_seq h0 b) (v off) (v off + 16);
  GF128.gf_mul_ct_eq (GF.gf_xor y (hi, lo)) h;
  GF128.gf_mul_ct (GF.gf_xor y (hi, lo)) h

(** GHASH over the first [len] bytes of [b] from [off] on: the loop of
    the specification on that part of the buffer's content.  The
    function writes nothing. *)
val ghash_buf (h : GF.gf128) (b : buffer UInt8.t) (len : UInt32.t) (off : UInt32.t)
              (y : GF.gf128)
  : ST GF.gf128
  (requires fun hh -> live hh b /\ v len <= LowStar.Buffer.length b /\
                      v len % 16 = 0 /\ v off <= v len /\ v off % 16 = 0)
  (ensures fun h0 y1 h1 -> h1 == h0 /\ live h1 b /\
     y1 == G.ghash_loop h (Seq.slice (as_seq h0 b) 0 (v len)) (v off) y)
  (decreases (v len - v off))
let rec ghash_buf h b len off y =
  if U32.gte off len then (
    let h0 = HST.get () in
    length_as_seq h0 b;
    Seq.lemma_len_slice (as_seq h0 b) 0 (v len);
    y
  ) else
    let h0 = HST.get () in
    length_as_seq h0 b;
    Seq.lemma_len_slice (as_seq h0 b) 0 (v len);
    mod16_lt_step (v off) (v len);
    SA.ghash_loop_step h (Seq.slice (as_seq h0 b) 0 (v len)) (v off) y;
    let y1 = ghash_step h y b off in
    let h1 = HST.get () in
    P.slice_slice (as_seq h0 b) 0 (v len) (v off) (v off + 16);
    ghash_buf h b len (U32.add off 16ul) y1

(** -------------------------------------------------------------------- **)
(** Padding                                                               **)
(** -------------------------------------------------------------------- **)

(** A non-empty constant sequence is its first element, then the rest. *)
val create_cons (n : nat{1 <= n}) (x : UInt8.t)
  : Lemma (Seq.create n x == Seq.append (Seq.create 1 x) (Seq.create (n - 1) x))
let create_cons n x =
  let aux (i : nat{i < n})
    : Lemma (Seq.index (Seq.create n x) i ==
             Seq.index (Seq.append (Seq.create 1 x) (Seq.create (n - 1) x)) i) =
    Seq.lemma_index_create n x i;
    Seq.lemma_create_len 1 x;
    if i = 0 then
      (Seq.lemma_index_app1 (Seq.create 1 x) (Seq.create (n - 1) x) 0;
       Seq.lemma_index_create 1 x 0)
    else
      (Seq.lemma_index_app2 (Seq.create 1 x) (Seq.create (n - 1) x) i;
       Seq.lemma_index_create (n - 1) x (i - 1))
  in
  FStar.Classical.forall_intro aux;
  Seq.lemma_create_len n x;
  Seq.lemma_create_len 1 x;
  Seq.lemma_create_len (n - 1) x;
  Seq.lemma_len_append (Seq.create 1 x) (Seq.create (n - 1) x);
  Seq.lemma_eq_intro (Seq.create n x) (Seq.append (Seq.create 1 x) (Seq.create (n - 1) x))

(** Writing nothing at an offset leaves the sequence. *)
val put_create_nil (s : seq UInt8.t) (d : nat{d <= Seq.length s})
  : Lemma (B.put s d (Seq.create 0 0uy) == s)
let put_create_nil s d =
  Seq.lemma_create_len 0 0uy;
  Seq.lemma_empty (Seq.create 0 0uy);
  B.put_nil s d

(** Zeros over [n] bytes from [off]. *)
val zero_loop (b : buffer UInt8.t) (off : UInt32.t) (n : UInt32.t) : ST unit
  (requires fun h -> live h b /\ v off + v n <= LowStar.Buffer.length b /\
                     v off + v n <= pow2 32)
  (ensures fun h0 _ h1 ->
    live h1 b /\ modifies (loc_buffer b) h0 h1 /\
    as_seq h1 b == B.put (as_seq h0 b) (v off) (Seq.create (v n) 0uy))
  (decreases (v n))
let rec zero_loop b off n =
  if n = 0ul then (
    let h0 = HST.get () in
    length_as_seq h0 b;
    put_create_nil (as_seq h0 b) (v off)
  ) else
    let h0 = HST.get () in
    LowStar.Buffer.upd' b off 0uy;
    let h1 = HST.get () in
    length_as_seq h0 b;
    Seq.lemma_len_upd (v off) 0uy (as_seq h0 b);
    g_upd_seq_as_seq b (Seq.upd (as_seq h0 b) (v off) 0uy) h0;
    zero_loop b (U32.add off 1ul) (U32.sub n 1ul);
    let h2 = HST.get () in
    loc_includes_refl (loc_buffer b);
    modifies_trans_linear (loc_buffer b) (loc_buffer b) h0 h1 h2;
    create_cons (v n) 0uy;
    B.put_cons (as_seq h0 b) (v off) 0uy (Seq.create (v n - 1) 0uy)

(** A cut of a constant sequence is the constant sequence. *)
val slice_create (n : nat) (k : nat) (m : nat{k <= m /\ m <= n}) (x : UInt8.t)
  : Lemma (Seq.slice (Seq.create n x) k m == Seq.create (m - k) x)
let slice_create n k m x =
  let aux (i : nat{i < m - k})
    : Lemma (Seq.index (Seq.slice (Seq.create n x) k m) i == Seq.index (Seq.create (m - k) x) i) =
    Seq.lemma_index_slice (Seq.create n x) k m i;
    Seq.lemma_index_create n x (k + i);
    Seq.lemma_index_create (m - k) x i
  in
  FStar.Classical.forall_intro aux;
  Seq.lemma_len_slice (Seq.create n x) k m;
  Seq.lemma_create_len (m - k) x;
  Seq.lemma_eq_intro (Seq.slice (Seq.create n x) k m) (Seq.create (m - k) x)

(** The final partial block, zero-padded in a zeroed block. *)
val padded_block_eq (a : seq UInt8.t)
  (full r : nat{r <> 0 /\ r < 16 /\ full + r = Seq.length a /\ full % 16 = 0})
  : Lemma (Seq.append (Seq.slice a full (full + r)) (Seq.create (16 - r) 0uy) ==
           B.put (Seq.create 16 0uy) 0 (Seq.slice a full (full + r)))
let padded_block_eq a full r =
  let t = Seq.slice a full (full + r) in
  Seq.lemma_len_slice a full (full + r);
  B.put_replace_subseq (Seq.create 16 0uy) 0 t;
  Seq.lemma_len_slice (Seq.create 16 0uy) 0 0;
  P.slice_is_empty (Seq.create 16 0uy) 0;
  Seq.append_empty_l (Seq.append t (Seq.slice (Seq.create 16 0uy) (Seq.length t) 16));
  slice_create 16 (Seq.length t) 16 0uy

(** A sequence is its first [i] bytes, then the rest. *)
val split_at (s : seq UInt8.t) (i : nat{i <= Seq.length s})
  : Lemma (Seq.append (Seq.slice s 0 i) (Seq.slice s i (Seq.length s)) == s)
let split_at s i =
  let aux (k : nat{k < Seq.length s})
    : Lemma (Seq.index (Seq.append (Seq.slice s 0 i) (Seq.slice s i (Seq.length s))) k ==
             Seq.index s k) =
    Seq.lemma_len_slice s 0 i;
    Seq.lemma_len_slice s i (Seq.length s);
    if k < i then
      (Seq.lemma_index_app1 (Seq.slice s 0 i) (Seq.slice s i (Seq.length s)) k;
       Seq.lemma_index_slice s 0 i k)
    else
      (Seq.lemma_index_app2 (Seq.slice s 0 i) (Seq.slice s i (Seq.length s)) k;
       Seq.lemma_index_slice s i (Seq.length s) (k - i))
  in
  FStar.Classical.forall_intro aux;
  Seq.lemma_len_slice s 0 i;
  Seq.lemma_len_slice s i (Seq.length s);
  Seq.lemma_len_append (Seq.slice s 0 i) (Seq.slice s i (Seq.length s));
  Seq.lemma_eq_intro (Seq.append (Seq.slice s 0 i) (Seq.slice s i (Seq.length s))) s

(** The padded input, split at its last whole block. *)
val pad_to_16_split (a : seq UInt8.t)
  (full r : nat{r <> 0 /\ r < 16 /\ full + r = Seq.length a /\ full % 16 = 0})
  : Lemma (G.pad_to_16 a ==
           Seq.append (Seq.slice a 0 full)
             (B.put (Seq.create 16 0uy) 0 (Seq.slice a full (full + r))))
let pad_to_16_split a full r =
  SA.pad_to_16_partial a;
  split_at a full;
  Seq.append_assoc (Seq.slice a 0 full) (Seq.slice a full (Seq.length a))
    (Seq.create (16 - Seq.length a % 16) 0uy);
  padded_block_eq a full r

(** GHASH over the first [len] bytes of [b], the last partial block
    zero-padded in the scratch block [blk]: the loop of the
    specification over the padded input, from zero. *)
val ghash_pad (h : GF.gf128) (b : buffer UInt8.t) (len : UInt32.t)
              (blk : lbuffer UInt8.t 16) (y : GF.gf128)
  : ST GF.gf128
  (requires fun hh -> live hh b /\ live hh blk /\
                      loc_disjoint (loc_buffer blk) (loc_buffer b) /\
                      v len <= LowStar.Buffer.length b)
  (ensures fun h0 y1 h1 ->
     live h1 b /\ live h1 blk /\ modifies (loc_buffer blk) h0 h1 /\
     y1 == G.ghash_loop h (G.pad_to_16 (Seq.slice (as_seq h0 b) 0 (v len))) 0 y)
let ghash_pad h b len blk y =
  let full = U32.sub len (U32.rem len 16ul) in
  let r = U32.rem len 16ul in
  let y1 = ghash_buf h b full 0ul y in
  let h0 = HST.get () in
  length_as_seq h0 b;
  if r = 0ul then (
    Seq.lemma_len_slice (as_seq h0 b) 0 (v len);
    SA.pad_to_16_multiple (Seq.slice (as_seq h0 b) 0 (v len));
    y1
  ) else (
    zero_loop blk 0ul 16ul;
    let hz = HST.get () in
    loc_disjoint_sym (loc_buffer blk) (loc_buffer b);
    modifies_buffer_elim b (loc_buffer blk) h0 hz;
    B.copy_loop b full blk 0ul r;
    let hc = HST.get () in
    modifies_buffer_elim b (loc_buffer blk) hz hc;
    modifies_trans_linear (loc_buffer blk) (loc_buffer blk) h0 hz hc;
    let y2 = ghash_buf h blk 16ul 0ul y1 in
    length_as_seq hz blk;
    Seq.lemma_create_len 16 0uy;
    L.put_all (as_seq h0 blk) (Seq.create 16 0uy);
    length_as_seq hc blk;
    Seq.lemma_len_slice (as_seq hz b) (v full) (v full + v r);
    SA.slice_full (as_seq hc blk);
    P.slice_slice (as_seq h0 b) 0 (v len) 0 (v full);
    P.slice_slice (as_seq h0 b) 0 (v len) (v full) (v full + v r);
    pad_to_16_split (Seq.slice (as_seq h0 b) 0 (v len)) (v full) (v r);
    SA.ghash_append h (Seq.slice (as_seq h0 b) 0 (v full))
      (B.put (Seq.create 16 0uy) 0 (Seq.slice (as_seq h0 b) (v full) (v full + v r))) y;
    y2
  )

(** -------------------------------------------------------------------- **)
(** Counter mode, on sequences                                            **)
(** -------------------------------------------------------------------- **)

(** A write of [r] at [d], cut to [d + |r|] bytes: the prefix, then [r]. *)
val slice_put_app (s : seq UInt8.t) (d : nat{d <= Seq.length s})
  (r : seq UInt8.t{d + Seq.length r <= Seq.length s})
  : Lemma (Seq.slice (B.put s d r) 0 (d + Seq.length r) == Seq.append (Seq.slice s 0 d) r)
let slice_put_app s d r =
  B.put_replace_subseq s d r;
  Seq.append_assoc (Seq.slice s 0 d) r (Seq.slice s (d + Seq.length r) (Seq.length s));
  P.append_slices (Seq.append (Seq.slice s 0 d) r) (Seq.slice s (d + Seq.length r) (Seq.length s));
  Seq.lemma_len_slice s 0 d;
  Seq.lemma_len_append (Seq.slice s 0 d) r;
  SA.slice_full (Seq.append (Seq.slice s 0 d) r)

(** -------------------------------------------------------------------- **)
(** Stored words                                                          **)
(** -------------------------------------------------------------------- **)

(** A write that reaches the end of the sequence: the prefix, then what
    is written. *)
val put_app (s : seq UInt8.t) (d : nat{d <= Seq.length s})
  (r : seq UInt8.t{d + Seq.length r = Seq.length s})
  : Lemma (B.put s d r == Seq.append (Seq.slice s 0 d) r)
let put_app s d r =
  B.put_replace_subseq s d r;
  Seq.lemma_len_slice s 0 0;
  P.slice_is_empty s 0;
  Seq.lemma_len_slice s (d + Seq.length r) (Seq.length s);
  P.slice_is_empty s (d + Seq.length r);
  Seq.append_empty_l (Seq.append r (Seq.slice s (d + Seq.length r) (Seq.length s)));
  Seq.append_empty_r r

(** The bytes of [w] from [k] on, most significant first, written at
    [off + k]. *)
val store64_loop (b : buffer UInt8.t) (off : UInt32.t) (w : UInt64.t) (k : UInt32.t)
  : ST unit
  (requires fun h -> live h b /\ v off + 8 <= LowStar.Buffer.length b /\
                     v off + 8 <= pow2 32 /\ v k <= 8)
  (ensures fun h0 _ h1 ->
    live h1 b /\ modifies (loc_buffer b) h0 h1 /\
    as_seq h1 b == B.put (as_seq h0 b) (v off + v k)
                      (Seq.slice (GF.uint64_to_be_bytes w) (v k) 8))
  (decreases (8 - v k))
let rec store64_loop b off w k =
  if U32.gte k 8ul then (
    let h0 = HST.get () in
    length_as_seq h0 b;
    P.slice_is_empty (GF.uint64_to_be_bytes w) (v k);
    B.put_nil (as_seq h0 b) (v off + v k)
  ) else
    let h0 = HST.get () in
    let x = GF.byte64 w (v k) in
    Seq.init_index_ 8 (fun (j : nat{j < 8}) -> GF.byte64 w j) (v k);
    LowStar.Buffer.upd' b (U32.add off k) x;
    let h1 = HST.get () in
    length_as_seq h0 b;
    Seq.lemma_len_upd (v off + v k) x (as_seq h0 b);
    g_upd_seq_as_seq b (Seq.upd (as_seq h0 b) (v off + v k) x) h0;
    store64_loop b off w (U32.add k 1ul);
    let h2 = HST.get () in
    loc_includes_refl (loc_buffer b);
    modifies_trans_linear (loc_buffer b) (loc_buffer b) h0 h1 h2;
    P.cons_index_slice (GF.uint64_to_be_bytes w) (v k) 8 (v k + 1);
    B.put_cons (as_seq h0 b) (v off + v k) x (Seq.slice (GF.uint64_to_be_bytes w) (v k + 1) 8)

(** The eight bytes of [w], most significant first, at [off]. *)
val store64_be (b : buffer UInt8.t) (off : UInt32.t) (w : UInt64.t) : ST unit
  (requires fun h -> live h b /\ v off + 8 <= LowStar.Buffer.length b /\
                     v off + 8 <= pow2 32)
  (ensures fun h0 _ h1 ->
    live h1 b /\ modifies (loc_buffer b) h0 h1 /\
    as_seq h1 b == B.put (as_seq h0 b) (v off) (GF.uint64_to_be_bytes w))
let store64_be b off w =
  let h0 = HST.get () in
  store64_loop b off w 0ul;
  SA.slice_full (GF.uint64_to_be_bytes w)

(** Two words, most significant first: the whole block. *)
val store128_be (blk : lbuffer UInt8.t 16) (hi : UInt64.t) (lo : UInt64.t) : ST unit
  (requires fun h -> live h blk)
  (ensures fun h0 _ h1 ->
    live h1 blk /\ modifies (loc_buffer blk) h0 h1 /\
    as_seq h1 blk == Seq.append (GF.uint64_to_be_bytes hi) (GF.uint64_to_be_bytes lo))
let store128_be blk hi lo =
  let h0 = HST.get () in
  length_as_seq h0 blk;
  store64_be blk 0ul hi;
  let h1 = HST.get () in
  store64_be blk 8ul lo;
  let h2 = HST.get () in
  modifies_trans_linear (loc_buffer blk) (loc_buffer blk) h0 h1 h2;
  length_as_seq h1 blk;
  put_app (as_seq h1 blk) 8 (GF.uint64_to_be_bytes lo);
  slice_put_app (as_seq h0 blk) 0 (GF.uint64_to_be_bytes hi);
  Seq.lemma_len_slice (as_seq h0 blk) 0 0;
  P.slice_is_empty (as_seq h0 blk) 0;
  Seq.append_empty_l (GF.uint64_to_be_bytes hi)
(** A sequence cut three ways. *)
val slice3 (s : seq UInt8.t) (i j k : nat{i <= j /\ j <= k /\ k <= Seq.length s})
  : Lemma (Seq.slice s i k == Seq.append (Seq.slice s i j) (Seq.slice s j k))
let slice3 s i j k =
  let aux (m : nat{m < k - i})
    : Lemma (Seq.index (Seq.slice s i k) m ==
             Seq.index (Seq.append (Seq.slice s i j) (Seq.slice s j k)) m) =
    Seq.lemma_len_slice s i j;
    Seq.lemma_len_slice s j k;
    Seq.lemma_index_slice s i k m;
    if m < j - i then
      (Seq.lemma_index_app1 (Seq.slice s i j) (Seq.slice s j k) m;
       Seq.lemma_index_slice s i j m)
    else
      (Seq.lemma_index_app2 (Seq.slice s i j) (Seq.slice s j k) m;
       Seq.lemma_index_slice s j k (m - (j - i)))
  in
  FStar.Classical.forall_intro aux;
  Seq.lemma_len_slice s i k;
  Seq.lemma_len_slice s i j;
  Seq.lemma_len_slice s j k;
  Seq.lemma_len_append (Seq.slice s i j) (Seq.slice s j k);
  Seq.lemma_eq_intro (Seq.slice s i k) (Seq.append (Seq.slice s i j) (Seq.slice s j k))


(** -------------------------------------------------------------------- **)
(** The initial counter block                                            **)
(** -------------------------------------------------------------------- **)

(** One byte written at [d] is an update at [d]. *)
val put_upd1 (s : seq UInt8.t) (d : nat{d < Seq.length s}) (x : UInt8.t)
  : Lemma (B.put s d (Seq.create 1 x) == Seq.upd s d x)
let put_upd1 s d x =
  Seq.append_empty_r (Seq.create 1 x);
  Seq.lemma_create_len 0 0uy;
  Seq.lemma_empty (Seq.create 0 0uy);
  B.put_cons s d x (Seq.create 0 0uy);
  put_create_nil (Seq.upd s d x) (d + 1)

(** The last four bytes of the initial counter block. *)
val j0_tail_eq : unit -> Lemma (Seq.seq_of_list [0uy; 0uy; 0uy; 1uy] ==
                        Seq.append (Seq.create 3 0uy) (Seq.create 1 1uy))
#push-options "--fuel 9 --ifuel 3"
let j0_tail_eq () =
  let _ = assert_norm (List.Tot.length [0uy; 0uy; 0uy; 1uy] = 4) in
  let aux (i : nat{i < 4})
    : Lemma (Seq.index (Seq.seq_of_list [0uy; 0uy; 0uy; 1uy]) i ==
             Seq.index (Seq.append (Seq.create 3 0uy) (Seq.create 1 1uy)) i) =
    if i = 0 then
      (P.lemma_seq_of_list_index [0uy; 0uy; 0uy; 1uy] 0;
       Seq.lemma_index_app1 (Seq.create 3 0uy) (Seq.create 1 1uy) 0;
       Seq.lemma_index_create 3 0uy 0)
    else if i = 1 then
      (P.lemma_seq_of_list_index [0uy; 0uy; 0uy; 1uy] 1;
       Seq.lemma_index_app1 (Seq.create 3 0uy) (Seq.create 1 1uy) 1;
       Seq.lemma_index_create 3 0uy 1)
    else if i = 2 then
      (P.lemma_seq_of_list_index [0uy; 0uy; 0uy; 1uy] 2;
       Seq.lemma_index_app1 (Seq.create 3 0uy) (Seq.create 1 1uy) 2;
       Seq.lemma_index_create 3 0uy 2)
    else
      (P.lemma_seq_of_list_index [0uy; 0uy; 0uy; 1uy] 3;
       Seq.lemma_index_app2 (Seq.create 3 0uy) (Seq.create 1 1uy) 3;
       Seq.lemma_index_create 1 1uy 0)
  in
  FStar.Classical.forall_intro aux;
  Seq.lemma_len_append (Seq.create 3 0uy) (Seq.create 1 1uy);
  Seq.lemma_create_len 3 0uy;
  Seq.lemma_create_len 1 1uy;
  Seq.lemma_eq_intro (Seq.seq_of_list [0uy; 0uy; 0uy; 1uy])
    (Seq.append (Seq.create 3 0uy) (Seq.create 1 1uy))
#pop-options

(** The initial counter block, built in a scratch block: the nonce, then
    four zero bytes, then the one. *)
val make_j0_put (s : seq UInt8.t{Seq.length s = 16}) (n : seq UInt8.t{Seq.length n = 12})
  : Lemma (G.make_j0 n ==
           B.put (B.put (B.put s 0 n) 12 (Seq.create 4 0uy)) 15 (Seq.create 1 1uy))
let make_j0_put s n =
  let s1 = B.put s 0 n in
  let s2 = B.put s1 12 (Seq.create 4 0uy) in
  B.put_replace_subseq s 0 n;
  Seq.lemma_len_slice s 0 0;
  P.slice_is_empty s 0;
  Seq.append_empty_l (Seq.append n (Seq.slice s 12 16));
  slice_put_app s 0 n;
  Seq.append_empty_l n;
  put_app s1 12 (Seq.create 4 0uy);
  slice3 s2 0 12 15;
  SA.append_slices_eq n (Seq.create 4 0uy) 0 3;
  slice_create 4 0 3 0uy;
  put_app s2 15 (Seq.create 1 1uy);
  Seq.append_assoc n (Seq.create 3 0uy) (Seq.create 1 1uy);
  j0_tail_eq ()

(** The initial counter block in [cb]: the nonce, then [0, 0, 0, 1]. *)
val make_j0_buf (nonce : lbuffer UInt8.t 12) (cb : lbuffer UInt8.t 16) : ST unit
  (requires fun h -> live h nonce /\ live h cb /\
                     loc_disjoint (loc_buffer cb) (loc_buffer nonce))
  (ensures fun h0 _ h1 ->
     live h1 nonce /\ live h1 cb /\ modifies (loc_buffer cb) h0 h1 /\
     as_seq h1 cb == G.make_j0 (as_seq h0 nonce))
let make_j0_buf nonce cb =
  let h0 = HST.get () in
  length_as_seq h0 cb;
  length_as_seq h0 nonce;
  B.copy_loop nonce 0ul cb 0ul 12ul;
  let h1 = HST.get () in
  zero_loop cb 12ul 4ul;
  let h2 = HST.get () in
  LowStar.Buffer.upd' cb 15ul 1uy;
  let h3 = HST.get () in
  length_as_seq h2 cb;
  Seq.lemma_len_upd 15 1uy (as_seq h2 cb);
  g_upd_seq_as_seq cb (Seq.upd (as_seq h2 cb) 15 1uy) h2;
  loc_includes_refl (loc_buffer cb);
  modifies_trans_linear (loc_buffer cb) (loc_buffer cb) h0 h1 h2;
  modifies_trans_linear (loc_buffer cb) (loc_buffer cb) h0 h2 h3;
  SA.slice_full (as_seq h0 nonce);
  make_j0_put (as_seq h0 cb) (as_seq h0 nonce);
  put_upd1 (as_seq h2 cb) 15 1uy

(** -------------------------------------------------------------------- **)
(** Counter mode, on buffers                                              **)
(** -------------------------------------------------------------------- **)

(** The bytes of one block of counter mode: what is left, or sixteen. *)
let blk_len (rem : nat) : nat = if rem < 16 then rem else 16

(** One block of GCTR, full or the final partial one. *)
val gctr_from_step (encrypt : G.aes_encrypt_fn_full) (pt : seq UInt8.t)
  (cb : seq UInt8.t{Seq.length cb = 16}) (off : nat{off < Seq.length pt})
  : Lemma (SA.gctr_from encrypt pt cb off ==
           Seq.append
             (G.xor_bytes (Seq.slice pt off (off + blk_len (Seq.length pt - off)))
                          (Seq.slice (encrypt cb) 0 (blk_len (Seq.length pt - off))))
             (SA.gctr_from encrypt pt (G.incr32 cb) (off + blk_len (Seq.length pt - off))))
let gctr_from_step encrypt pt cb off =
  Seq.lemma_len_slice pt off (off + blk_len (Seq.length pt - off))

(** The step of the counter-mode loop as an equation on sequences: the
    buffer after one block is written, then the output from the end of
    that block, is the buffer before, then the output of the
    specification from [off]. *)
val gctr_step_shape (encrypt : G.aes_encrypt_fn_full) (pt : seq UInt8.t)
  (ct0 : seq UInt8.t{Seq.length pt <= Seq.length ct0})
  (cb : seq UInt8.t{Seq.length cb = 16}) (off : nat{off < Seq.length pt})
  : Lemma (
    Seq.append
      (Seq.slice
         (B.put ct0 off
            (G.xor_bytes (Seq.slice pt off (off + blk_len (Seq.length pt - off)))
                         (Seq.slice (encrypt cb) 0 (blk_len (Seq.length pt - off)))))
         0 (off + blk_len (Seq.length pt - off)))
      (SA.gctr_from encrypt pt (G.incr32 cb) (off + blk_len (Seq.length pt - off)))
    == Seq.append (Seq.slice ct0 0 off) (SA.gctr_from encrypt pt cb off))
let gctr_step_shape encrypt pt ct0 cb off =
  Seq.lemma_len_slice pt off (off + blk_len (Seq.length pt - off));
  Seq.lemma_len_slice (encrypt cb) 0 (blk_len (Seq.length pt - off));
  slice_put_app ct0 off
    (G.xor_bytes (Seq.slice pt off (off + blk_len (Seq.length pt - off)))
                 (Seq.slice (encrypt cb) 0 (blk_len (Seq.length pt - off))));
  gctr_from_step encrypt pt cb off;
  Seq.append_assoc (Seq.slice ct0 0 off)
    (G.xor_bytes (Seq.slice pt off (off + blk_len (Seq.length pt - off)))
                 (Seq.slice (encrypt cb) 0 (blk_len (Seq.length pt - off))))
    (SA.gctr_from encrypt pt (G.incr32 cb) (off + blk_len (Seq.length pt - off)))

(** Counter mode over the first [len] bytes from [off]: [ct] receives
    what the specification produces from [off] on; the bytes before
    [off] are those [ct] held on entry.  [cb] holds the counter block
    for [off] on entry and is incremented in place; [ks] is scratch. *)
val gctr_buf (rk : lbuffer UInt32.t 60) (pt : buffer UInt8.t) (ct : buffer UInt8.t)
             (len : UInt32.t) (off : UInt32.t) (cb : lbuffer UInt8.t 16)
             (ks : lbuffer UInt8.t 16)
  : ST unit
  (requires fun h -> live h rk /\ live h pt /\ live h ct /\ live h cb /\ live h ks /\
     loc_disjoint (loc_buffer ct) (loc_buffer pt) /\
     loc_disjoint (loc_buffer ct) (loc_buffer cb) /\
     loc_disjoint (loc_buffer ct) (loc_buffer ks) /\
     loc_disjoint (loc_buffer cb) (loc_buffer pt) /\
     loc_disjoint (loc_buffer cb) (loc_buffer ks) /\
     loc_disjoint (loc_buffer cb) (loc_buffer rk) /\
     loc_disjoint (loc_buffer ks) (loc_buffer pt) /\
     loc_disjoint (loc_buffer ks) (loc_buffer rk) /\
     loc_disjoint (loc_buffer ct) (loc_buffer rk) /\
     v len <= LowStar.Buffer.length pt /\ v len <= LowStar.Buffer.length ct /\
     v off <= v len)
  (ensures fun h0 _ h1 ->
     live h1 rk /\ live h1 pt /\ live h1 ct /\ live h1 cb /\ live h1 ks /\
     modifies (loc_union (loc_buffer ct)
                 (loc_union (loc_buffer cb) (loc_buffer ks))) h0 h1 /\
     Seq.slice (as_seq h1 ct) 0 (v len) ==
       Seq.append (Seq.slice (as_seq h0 ct) 0 (v off))
         (SA.gctr_from (S.cipher (as_seq h0 rk))
            (Seq.slice (as_seq h0 pt) 0 (v len)) (as_seq h0 cb) (v off)))
  (decreases (v len - v off))
let rec gctr_buf rk pt ct len off cb ks =
  if U32.gte off len then (
    let h0 = HST.get () in
    length_as_seq h0 ct;
    length_as_seq h0 pt;
    Seq.lemma_len_slice (as_seq h0 ct) 0 (v off);
    Seq.lemma_len_slice (as_seq h0 pt) 0 (v len);
    Seq.append_empty_r (Seq.slice (as_seq h0 ct) 0 (v off));
    ()
  ) else
    let rem = U32.sub len off in
    let n = if U32.lt rem 16ul then rem else 16ul in
    let h0 = HST.get () in
    length_as_seq h0 ct;
    length_as_seq h0 pt;
    length_as_seq h0 cb;
    Seq.lemma_len_slice (as_seq h0 pt) 0 (v len);
    loc_disjoint_sym (loc_buffer cb) (loc_buffer ks);
    L.encrypt_block_buf rk cb ks;
    let h1 = HST.get () in
    loc_disjoint_sym (loc_buffer ks) (loc_buffer pt);
    loc_disjoint_sym (loc_buffer ks) (loc_buffer cb);
    loc_disjoint_sym (loc_buffer ks) (loc_buffer ct);
    modifies_buffer_elim pt (loc_buffer ks) h0 h1;
    modifies_buffer_elim cb (loc_buffer ks) h0 h1;
    modifies_buffer_elim ct (loc_buffer ks) h0 h1;
    B.xor_loop ks 0ul pt off ct off n;
    let h2 = HST.get () in
    loc_disjoint_sym (loc_buffer ct) (loc_buffer cb);
    modifies_buffer_elim cb (loc_buffer ct) h1 h2;
    incr32_buf cb;
    let h3 = HST.get () in
    gctr_buf rk pt ct len (U32.add off n) cb ks;
    let h4 = HST.get () in
    loc_disjoint_sym (loc_buffer cb) (loc_buffer pt);
    modifies_buffer_elim pt (loc_buffer ct) h1 h2;
    modifies_buffer_elim pt (loc_buffer cb) h2 h3;
    SA.slice_full (S.cipher (as_seq h0 rk) (as_seq h0 cb));
    gctr_step_shape (S.cipher (as_seq h0 rk))
      (Seq.slice (as_seq h0 pt) 0 (v len)) (as_seq h0 ct) (as_seq h0 cb) (v off);
    P.slice_slice (as_seq h0 pt) 0 (v len) (v off) (v off + v n);
    loc_includes_refl (loc_buffer ks);
    loc_includes_refl (loc_buffer ct);
    loc_includes_refl (loc_buffer cb);
    loc_includes_refl (loc_union (loc_buffer cb) (loc_buffer ks));
    loc_includes_union_l (loc_buffer ct) (loc_union (loc_buffer cb) (loc_buffer ks)) (loc_buffer ct);
    loc_includes_union_l (loc_buffer cb) (loc_buffer ks) (loc_buffer cb);
    loc_includes_union_l (loc_buffer cb) (loc_buffer ks) (loc_buffer ks);
    loc_includes_union_l (loc_buffer ct) (loc_union (loc_buffer cb) (loc_buffer ks)) (loc_union (loc_buffer cb) (loc_buffer ks));
    modifies_loc_includes (loc_union (loc_buffer ct) (loc_union (loc_buffer cb) (loc_buffer ks))) h0 h1 (loc_buffer ks);
    modifies_loc_includes (loc_union (loc_buffer ct) (loc_union (loc_buffer cb) (loc_buffer ks))) h1 h2 (loc_buffer ct);
    modifies_loc_includes (loc_union (loc_buffer cb) (loc_buffer ks)) h2 h3 (loc_buffer cb);
    modifies_loc_includes (loc_union (loc_buffer ct) (loc_union (loc_buffer cb) (loc_buffer ks))) h2 h3 (loc_union (loc_buffer cb) (loc_buffer ks));
    modifies_trans_linear (loc_union (loc_buffer ct) (loc_union (loc_buffer cb) (loc_buffer ks)))
      (loc_union (loc_buffer ct) (loc_union (loc_buffer cb) (loc_buffer ks))) h0 h1 h2;
    modifies_trans_linear (loc_union (loc_buffer ct) (loc_union (loc_buffer cb) (loc_buffer ks)))
      (loc_union (loc_buffer ct) (loc_union (loc_buffer cb) (loc_buffer ks))) h0 h2 h3;
    modifies_trans_linear (loc_union (loc_buffer ct) (loc_union (loc_buffer cb) (loc_buffer ks)))
      (loc_union (loc_buffer ct) (loc_union (loc_buffer cb) (loc_buffer ks))) h0 h3 h4
