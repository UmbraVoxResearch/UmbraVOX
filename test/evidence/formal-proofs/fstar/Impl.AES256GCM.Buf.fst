(**
 * Impl.AES256GCM.Buf -- generic verified buffer loops of the M36B.10 Low*
 * AES-256-GCM (owner decision T09, option c).
 *
 * [put s d r] is the pure image of writing the bytes [r] at offset [d] of
 * [s].  Every loop in this module has a postcondition of the form
 * [as_seq h1 dst == put (as_seq h0 dst) d (slice (as_seq h0 src) ...)], so
 * that loops compose by plain equational reasoning; [put_replace_subseq]
 * relates [put] to [FStar.Seq.Properties.replace_subseq].
 *
 * Proof discipline: the recursion of [put] is the loop, byte by byte, so
 * each loop lemma is one unfolding ([put_cons]) and the induction
 * hypothesis.  The sequence facts come from the standard library
 * ([FStar.Seq.Properties]); the two that are missing there ([init_cons],
 * [slice_upd_snoc]) are proved pointwise.  Offsets grow with the
 * bounds-respecting [UInt32.add] and [UInt32.sub], so no modular
 * arithmetic is needed.
 *
 * Reference: none (implementation support).  Not yet independently
 * reviewed (ASSURANCE_PENDING).
 *)
module Impl.AES256GCM.Buf

#set-options "--z3rlimit 100 --fuel 2 --ifuel 1"

open FStar.HyperStack
open FStar.HyperStack.ST
open LowStar.Buffer
open FStar.Seq
open FStar.UInt8
open FStar.UInt32
module U32 = FStar.UInt32
module HST = FStar.HyperStack.ST
module G = Spec.GCM
module P = FStar.Seq.Properties

(** -------------------------------------------------------------------- **)
(** The pure image of a write                                             **)
(** -------------------------------------------------------------------- **)

(** [put s d r]: [s] with the bytes of [r] written from offset [d]. *)
let rec put (s : seq UInt8.t) (d : nat{d <= Seq.length s})
            (r : seq UInt8.t{d + Seq.length r <= Seq.length s})
  : Tot (t:seq UInt8.t{Seq.length t = Seq.length s})
        (decreases (Seq.length r)) =
  if Seq.length r = 0 then
    s
  else
    (Seq.lemma_len_slice r 1 (Seq.length r);
     Seq.lemma_len_upd d (Seq.index r 0) s;
     put (Seq.upd s d (Seq.index r 0)) (d + 1) (Seq.slice r 1 (Seq.length r)))

val put_nil : s:seq UInt8.t -> d:nat{d <= Seq.length s}
  -> Lemma (put s d Seq.empty == s)
let put_nil s d = ()

(** One byte followed by more: the equation every loop uses. *)
val put_cons : s:seq UInt8.t -> d:nat -> x:UInt8.t
  -> r:seq UInt8.t{d + 1 + Seq.length r <= Seq.length s}
  -> Lemma (put s d (Seq.append (Seq.create 1 x) r) ==
            put (Seq.upd s d x) (d + 1) r)
let put_cons s d x r =
  let c = Seq.create 1 x in
  Seq.lemma_create_len 1 x;
  Seq.lemma_len_append c r;
  Seq.lemma_len_upd d x s;
  P.index_cons_l x r;
  P.append_slices c r;
  Seq.lemma_eq_elim r
    (Seq.slice (Seq.append c r) (Seq.length c) (Seq.length c + Seq.length r))

(** -------------------------------------------------------------------- **)
(** Sequence facts                                                        **)
(** -------------------------------------------------------------------- **)

(** Two pointwise-equal inits are equal. *)
val init_ext : n:nat -> f:(i:nat{i < n} -> Tot UInt8.t)
  -> g:(i:nat{i < n} -> Tot UInt8.t)
  -> Lemma (requires (forall (i:nat{i < n}). f i == g i))
           (ensures Seq.init n f == Seq.init n g)
let init_ext n f g =
  let aux (i:nat{i < n})
    : Lemma (Seq.index (Seq.init n f) i == Seq.index (Seq.init n g) i) =
    Seq.init_index_ n f i;
    Seq.init_index_ n g i
  in
  FStar.Classical.forall_intro aux;
  Seq.lemma_init_len n f;
  Seq.lemma_init_len n g;
  Seq.lemma_eq_intro (Seq.init n f) (Seq.init n g)

(** The first element of an init, then the rest. *)
val init_cons : n:pos -> f:(i:nat{i < n} -> Tot UInt8.t)
  -> Lemma (Seq.init n f ==
            Seq.append (Seq.create 1 (f 0)) (Seq.init (n - 1) (fun i -> f (i + 1))))
let init_cons n f =
  let c = Seq.create 1 (f 0) in
  let r = Seq.init (n - 1) (fun i -> f (i + 1)) in
  let aux (k:nat{k < n})
    : Lemma (Seq.index (Seq.init n f) k == Seq.index (Seq.append c r) k) =
    Seq.init_index_ n f k;
    Seq.lemma_create_len 1 (f 0);
    Seq.lemma_len_append c r;
    if k = 0 then (
      Seq.lemma_index_app1 c r 0;
      Seq.lemma_index_create 1 (f 0) 0
    ) else (
      Seq.init_index_ (n - 1) (fun i -> f (i + 1)) (k - 1);
      Seq.lemma_index_app2 c r k
    )
  in
  FStar.Classical.forall_intro aux;
  Seq.lemma_create_len 1 (f 0);
  Seq.lemma_init_len n f;
  Seq.lemma_init_len (n - 1) (fun i -> f (i + 1));
  Seq.lemma_len_append c r;
  Seq.lemma_eq_intro (Seq.init n f) (Seq.append c r)

(** The first [d + 1] bytes after one update: the first [d] bytes, then
    the new byte. *)
val slice_upd_snoc : s:seq UInt8.t -> d:nat{d < Seq.length s} -> v:UInt8.t
  -> Lemma (Seq.slice (Seq.upd s d v) 0 (d + 1) == P.snoc (Seq.slice s 0 d) v)
let slice_upd_snoc s d v =
  let s' = Seq.upd s d v in
  let a = Seq.slice s 0 d in
  let c = Seq.create 1 v in
  let aux (k:nat{k < d + 1})
    : Lemma (Seq.index (Seq.slice s' 0 (d + 1)) k == Seq.index (Seq.append a c) k) =
    Seq.lemma_len_slice s 0 d;
    Seq.lemma_create_len 1 v;
    Seq.lemma_index_slice s' 0 (d + 1) k;
    if k < d then (
      Seq.lemma_index_upd2 s d v k;
      Seq.lemma_index_app1 a c k
    ) else (
      Seq.lemma_index_upd1 s d v;
      Seq.lemma_index_app2 a c d;
      Seq.lemma_index_create 1 v 0
    )
  in
  FStar.Classical.forall_intro aux;
  Seq.lemma_len_slice s 0 d;
  Seq.lemma_len_upd d v s;
  Seq.lemma_len_slice s' 0 (d + 1);
  Seq.lemma_create_len 1 v;
  Seq.lemma_len_append a c;
  Seq.lemma_eq_intro (Seq.slice s' 0 (d + 1)) (P.snoc a v)

(** [put] is the library's [replace_subseq]. *)
val put_replace_subseq : s:seq UInt8.t -> d:nat{d <= Seq.length s}
  -> r:seq UInt8.t{d + Seq.length r <= Seq.length s}
  -> Lemma (ensures put s d r == P.replace_subseq s d (d + Seq.length r) r)
           (decreases (Seq.length r))
let rec put_replace_subseq s d r =
  let n = Seq.length r in
  Seq.lemma_len_slice s 0 d;
  Seq.lemma_len_slice s (d + n) (Seq.length s);
  if n = 0 then (
    Seq.lemma_empty r;
    P.slice_is_empty s d;
    Seq.append_empty_l (Seq.slice s d (Seq.length s));
    P.lemma_split s d
  ) else
    let v  = Seq.index r 0 in
    let s' = Seq.upd s d v in
    let r' = Seq.slice r 1 n in
    let a  = Seq.slice s 0 d in
    let c  = Seq.create 1 v in
    let x  = Seq.slice s (d + n) (Seq.length s) in
    Seq.lemma_len_slice r 1 n;
    Seq.lemma_len_upd d v s;
    slice_upd_snoc s d v;
    P.slice_upd s (d + n) (Seq.length s) d v;
    P.slice_length r;
    P.cons_index_slice r 0 n 1;
    put_replace_subseq s' (d + 1) r';
    Seq.append_assoc c r' x;
    Seq.append_assoc a c (Seq.append r' x)

(** One step of the XOR of two equal-length inputs. *)
val xor_bytes_slice_cons : sg:seq UInt8.t -> i:nat -> kg:seq UInt8.t -> j:nat -> n:pos
  -> Lemma (requires i + n <= Seq.length sg /\ j + n <= Seq.length kg)
           (ensures G.xor_bytes (Seq.slice sg i (i + n)) (Seq.slice kg j (j + n)) ==
                     Seq.append
                       (Seq.create 1 (UInt8.logxor (Seq.index sg i) (Seq.index kg j)))
                       (G.xor_bytes (Seq.slice sg (i + 1) (i + n))
                                    (Seq.slice kg (j + 1) (j + n))))
let xor_bytes_slice_cons sg i kg j n =
  let a  = Seq.slice sg i (i + n) in
  let b  = Seq.slice kg j (j + n) in
  let a' = Seq.slice sg (i + 1) (i + n) in
  let b' = Seq.slice kg (j + 1) (j + n) in
  let c  = UInt8.logxor (Seq.index sg i) (Seq.index kg j) in
  let x  = G.xor_bytes a b in
  let x' = G.xor_bytes a' b' in
  let aux (k:nat{k < n})
    : Lemma (Seq.index x k == Seq.index (Seq.append (Seq.create 1 c) x') k) =
    if k = 0 then (
      Seq.lemma_create_len 1 c;
      Seq.lemma_len_append (Seq.create 1 c) x';
      Seq.lemma_index_slice sg i (i + n) 0;
      Seq.lemma_index_slice kg j (j + n) 0;
      Seq.lemma_index_app1 (Seq.create 1 c) x' 0;
      Seq.lemma_index_create 1 c 0
    ) else (
      Seq.lemma_create_len 1 c;
      Seq.lemma_len_append (Seq.create 1 c) x';
      Seq.lemma_len_slice sg i (i + n);
      Seq.lemma_len_slice sg (i + 1) (i + n);
      Seq.lemma_len_slice kg j (j + n);
      Seq.lemma_len_slice kg (j + 1) (j + n);
      Seq.lemma_index_slice sg i (i + n) k;
      Seq.lemma_index_slice kg j (j + n) k;
      Seq.lemma_index_slice sg (i + 1) (i + n) (k - 1);
      Seq.lemma_index_slice kg (j + 1) (j + n) (k - 1);
      Seq.lemma_index_app2 (Seq.create 1 c) x' k
    )
  in
  FStar.Classical.forall_intro aux;
  Seq.lemma_len_slice sg i (i + n);
  Seq.lemma_len_slice kg j (j + n);
  Seq.lemma_len_slice sg (i + 1) (i + n);
  Seq.lemma_len_slice kg (j + 1) (j + n);
  Seq.lemma_create_len 1 c;
  Seq.lemma_len_append (Seq.create 1 c) x';
  Seq.lemma_eq_intro x (Seq.append (Seq.create 1 c) x')

(** The XOR of two empty inputs is empty. *)
val xor_bytes_nil : unit -> Lemma (G.xor_bytes (Seq.empty #UInt8.t) (Seq.empty #UInt8.t) == Seq.empty #UInt8.t)
let xor_bytes_nil () =
  Seq.lemma_init_len (Seq.length (Seq.empty #UInt8.t))
    (fun k -> UInt8.logxor (Seq.index (Seq.empty #UInt8.t) k) (Seq.index (Seq.empty #UInt8.t) k));
  Seq.lemma_eq_intro (G.xor_bytes (Seq.empty #UInt8.t) (Seq.empty #UInt8.t)) (Seq.empty #UInt8.t)

(** -------------------------------------------------------------------- **)
(** Loops                                                                **)
(** -------------------------------------------------------------------- **)

(** Copy [n] bytes: [dst[doff .. doff + n)] receives [src[soff .. soff + n)].
    The buffers must not overlap. *)
val copy_loop (src : buffer UInt8.t) (soff : UInt32.t)
              (dst : buffer UInt8.t) (doff : UInt32.t) (n : UInt32.t)
  : ST unit
    (requires fun h -> live h src /\ live h dst /\
                       loc_disjoint (loc_buffer dst) (loc_buffer src) /\
                       v soff + v n <= LowStar.Buffer.length src /\
                       v doff + v n <= LowStar.Buffer.length dst)
    (ensures fun h0 _ h1 ->
      live h1 src /\ live h1 dst /\ modifies (loc_buffer dst) h0 h1 /\
      as_seq h1 dst == put (as_seq h0 dst) (v doff)
                        (Seq.slice (as_seq h0 src) (v soff) (v soff + v n)))
    (decreases (v n))
let rec copy_loop src soff dst doff n =
  if n = 0ul then (
    let h0 = HST.get () in
    length_as_seq h0 src;
    P.slice_is_empty (as_seq h0 src) (v soff);
    put_nil (as_seq h0 dst) (v doff)
  ) else
    let h0 = HST.get () in
    let x = LowStar.Buffer.index src soff in
    LowStar.Buffer.upd' dst doff x;
    let h1 = HST.get () in
    length_as_seq h0 dst;
    Seq.lemma_len_upd (v doff) x (as_seq h0 dst);
    g_upd_seq_as_seq dst (Seq.upd (as_seq h0 dst) (v doff) x) h0;
    loc_disjoint_sym (loc_buffer dst) (loc_buffer src);
    modifies_buffer_elim src (loc_buffer dst) h0 h1;
    copy_loop src (U32.add soff 1ul) dst (U32.add doff 1ul) (U32.sub n 1ul);
    let h2 = HST.get () in
    loc_includes_refl (loc_buffer dst);
    modifies_trans_linear (loc_buffer dst) (loc_buffer dst) h0 h1 h2;
    length_as_seq h0 src;
    P.cons_index_slice (as_seq h0 src) (v soff) (v soff + v n) (v soff + 1);
    put_cons (as_seq h0 dst) (v doff) x
             (Seq.slice (as_seq h0 src) (v soff + 1) (v soff + v n))

(** XOR of [n] bytes: [dst[doff + k]] receives [src[soff + k]] XOR
    [ks[koff + k]] for [k < n].  The destination must not overlap the two
    sources; the sources may overlap each other. *)
val xor_loop (ks : lbuffer UInt8.t 16) (koff : UInt32.t)
             (src : buffer UInt8.t) (soff : UInt32.t)
             (dst : buffer UInt8.t) (doff : UInt32.t) (n : UInt32.t)
  : ST unit
    (requires fun h -> live h ks /\ live h src /\ live h dst /\
                       loc_disjoint (loc_buffer dst) (loc_buffer src) /\
                       loc_disjoint (loc_buffer dst) (loc_buffer ks) /\
                       v koff + v n <= 16 /\
                       v soff + v n <= LowStar.Buffer.length src /\
                       v doff + v n <= LowStar.Buffer.length dst)
    (ensures fun h0 _ h1 ->
      live h1 ks /\ live h1 src /\ live h1 dst /\
      modifies (loc_buffer dst) h0 h1 /\
      as_seq h1 dst ==
        put (as_seq h0 dst) (v doff)
          (G.xor_bytes (Seq.slice (as_seq h0 src) (v soff) (v soff + v n))
                       (Seq.slice (as_seq h0 ks) (v koff) (v koff + v n))))
    (decreases (v n))
let rec xor_loop ks koff src soff dst doff n =
  if n = 0ul then (
    let h0 = HST.get () in
    length_as_seq h0 ks;
    length_as_seq h0 src;
    P.slice_is_empty (as_seq h0 ks) (v koff);
    P.slice_is_empty (as_seq h0 src) (v soff);
    xor_bytes_nil ();
    put_nil (as_seq h0 dst) (v doff)
  ) else
    let h0 = HST.get () in
    let x = LowStar.Buffer.index src soff in
    let k = LowStar.Buffer.index ks koff in
    LowStar.Buffer.upd' dst doff (UInt8.logxor x k);
    let h1 = HST.get () in
    length_as_seq h0 dst;
    Seq.lemma_len_upd (v doff) (UInt8.logxor x k) (as_seq h0 dst);
    g_upd_seq_as_seq dst (Seq.upd (as_seq h0 dst) (v doff) (UInt8.logxor x k)) h0;
    loc_disjoint_sym (loc_buffer dst) (loc_buffer src);
    loc_disjoint_sym (loc_buffer dst) (loc_buffer ks);
    modifies_buffer_elim src (loc_buffer dst) h0 h1;
    modifies_buffer_elim ks (loc_buffer dst) h0 h1;
    xor_loop ks (U32.add koff 1ul) src (U32.add soff 1ul)
             dst (U32.add doff 1ul) (U32.sub n 1ul);
    let h2 = HST.get () in
    loc_includes_refl (loc_buffer dst);
    modifies_trans_linear (loc_buffer dst) (loc_buffer dst) h0 h1 h2;
    length_as_seq h0 ks;
    length_as_seq h0 src;
    Seq.lemma_len_slice (as_seq h0 src) (v soff + 1) (v soff + v n);
    Seq.lemma_len_slice (as_seq h0 ks) (v koff + 1) (v koff + v n);
    xor_bytes_slice_cons (as_seq h0 src) (v soff) (as_seq h0 ks) (v koff) (v n);
    put_cons (as_seq h0 dst) (v doff) (UInt8.logxor x k)
             (G.xor_bytes (Seq.slice (as_seq h0 src) (v soff + 1) (v soff + v n))
                          (Seq.slice (as_seq h0 ks) (v koff + 1) (v koff + v n)))
