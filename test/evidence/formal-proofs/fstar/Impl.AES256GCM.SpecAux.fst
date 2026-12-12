(**
 * Impl.AES256GCM.SpecAux -- auxiliary lemmas about the pure GCM
 * specification (M36B.10).
 *
 * Nothing here changes [Spec.GCM]; every lemma is a proved consequence of
 * it.  The buffer-level implementation in [Impl.AES256GCM.Low] processes
 * its inputs in segments (padded AAD, padded ciphertext, length block),
 * so it needs GHASH to decompose along concatenations, and its GCTR loop
 * has the shape of [gctr_from], which is proved equal to [Spec.GCM.gctr].
 * The last lemmas state the tag, encryption and decryption in that shape.
 *
 * Proof discipline (M40.82).  A lemma call is a costly hypothesis for F*.
 * A verification condition that needs one is first sent without the lemma
 * facts, then with everything, and if that retry is not decided, conjunct
 * by conjunct without the lemma facts again.  So no verification
 * condition here holds more than a few lemma calls, and none needs
 * modular arithmetic to be well typed: an inductive proof is a recursive
 * lemma whose body only calls small lemmas that each produce one fact,
 * and a composition lemma whose hypotheses are those facts and whose body
 * needs no lemma at all.
 *
 * The counter increment.  [Spec.GCM.incr32] is hidden from the SMT
 * solver (M40.82): its definition carries nonlinear arithmetic that made
 * every counter-mode goal of this file fail at every resource limit
 * tried.  No lemma here needs the definition; each treats the counter
 * blocks as opaque values of sixteen bytes.
 *
 * Flags in the file: [rlimit 40] from [slice_head_tail] on, [fuel 2],
 * [ifuel 1].  No query needs to be split.
 *
 * Reference: NIST SP 800-38D Sections 6.4, 6.5, 7.1.  Not yet
 * independently reviewed (ASSURANCE_PENDING).
 *)
module Impl.AES256GCM.SpecAux

#set-options "--z3rlimit 200 --fuel 2 --ifuel 1"

open FStar.Seq
open FStar.UInt8
open FStar.Mul

module G  = Spec.GCM
module GF = Spec.GaloisField
module P  = FStar.Seq.Properties

(** -------------------------------------------------------------------- **)
(** Sequence helpers                                                     **)
(** -------------------------------------------------------------------- **)

val slice_full : s:seq UInt8.t -> Lemma (Seq.slice s 0 (Seq.length s) == s)
let slice_full s =
  let aux (i : nat{i < Seq.length s})
    : Lemma (Seq.index (Seq.slice s 0 (Seq.length s)) i == Seq.index s i) =
    Seq.lemma_index_slice s 0 (Seq.length s) i
  in
  FStar.Classical.forall_intro aux;
  Seq.lemma_len_slice s 0 (Seq.length s);
  Seq.lemma_eq_intro (Seq.slice s 0 (Seq.length s)) s

(** The two halves of a concatenation: the first [length a] bytes are
    [a], and byte [length a + i] onwards is [slice b i j]. *)
val append_slices_eq : a:seq UInt8.t -> b:seq UInt8.t
  -> i:nat -> j:nat{i <= j /\ j <= Seq.length b}
  -> Lemma (Seq.slice (Seq.append a b) 0 (Seq.length a) == a /\
            Seq.slice (Seq.append a b) (Seq.length a + i) (Seq.length a + j)
              == Seq.slice b i j)
let append_slices_eq a b i j =
  P.append_slices a b;
  Seq.lemma_eq_elim a (Seq.slice (Seq.append a b) 0 (Seq.length a));
  Seq.lemma_eq_elim (Seq.slice b i j)
    (Seq.slice (Seq.append a b) (Seq.length a + i) (Seq.length a + j))

#push-options "--z3rlimit 40"

(** The first 16 bytes of a slice and the rest of it, both written as
    slices of the underlying sequence. *)
val slice_head_tail : s:seq UInt8.t -> i:nat
  -> j:nat{i <= j /\ j <= Seq.length s /\ 16 <= j - i}
  -> Lemma (Seq.slice (Seq.slice s i j) 0 16 == Seq.slice s i (i + 16) /\
            Seq.slice (Seq.slice s i j) 16 (Seq.length (Seq.slice s i j))
              == Seq.slice s (i + 16) j)
let slice_head_tail s i j =
  Seq.lemma_len_slice s i j;
  P.slice_slice s i j 0 16;
  P.slice_slice s i j 16 (Seq.length (Seq.slice s i j))

(** -------------------------------------------------------------------- **)
(** Multiples of a block                                                 **)
(** -------------------------------------------------------------------- **)

(** A positive multiple of 16 is at least one whole block. *)
val mod16_pos : m:nat{m > 0 /\ m % 16 = 0} -> Lemma (m >= 16)
let mod16_pos m = ()

(** A block removed from the end leaves a multiple of 16. *)
val mod16_down : n:nat{16 <= n /\ n % 16 = 0} -> Lemma ((n - 16) % 16 = 0)
let mod16_down n = ()

(** The difference of two multiples of 16 is a multiple of 16. *)
val mod16_sub : n:nat -> off:nat{off <= n}
  -> Lemma (requires n % 16 = 0 /\ off % 16 = 0)
           (ensures (n - off) % 16 = 0)
let mod16_sub n off = ()

(** A block in front of a multiple of 16 keeps it a multiple of 16
    (in both operand orders, so that a goal need not reorder them). *)
val mod16_cons16 : m:nat{m % 16 = 0}
  -> Lemma ((16 + m) % 16 = 0 /\ (m + 16) % 16 = 0)
let mod16_cons16 m = ()

(** -------------------------------------------------------------------- **)
(** GHASH                                                                **)
(** -------------------------------------------------------------------- **)

(** One step of the GHASH loop. *)
val ghash_loop_step : h:GF.gf128
  -> input:(s:seq UInt8.t{Seq.length s % 16 = 0})
  -> off:nat{off < Seq.length input /\ off % 16 = 0}
  -> y:GF.gf128
  -> Lemma (G.ghash_loop h input off y ==
            G.ghash_loop h input (off + 16)
              (GF.gf_mul (GF.gf_xor y (GF.bs_to_gf (Seq.slice input off (off + 16)))) h))
let ghash_loop_step h input off y = ()

(** A single 16-byte block. *)
val ghash_loop_block : h:GF.gf128 -> b:(s:seq UInt8.t{Seq.length s = 16})
  -> y:GF.gf128
  -> Lemma (G.ghash_loop h b 0 y == GF.gf_mul (GF.gf_xor y (GF.bs_to_gf b)) h)
let ghash_loop_block h b y =
  slice_full b;
  ghash_loop_step h b 0 y

(** The end of the input: no block is left, the suffix is empty, and both
    loops return [y]. *)
val ghash_loop_end : h:GF.gf128
  -> input:(s:seq UInt8.t{Seq.length s % 16 = 0})
  -> off:nat{off = Seq.length input}
  -> y:GF.gf128
  -> Lemma (G.ghash_loop h input off y ==
            G.ghash_loop h (Seq.slice input off (Seq.length input)) 0 y)
let ghash_loop_end h input off y =
  Seq.lemma_len_slice input off (Seq.length input)

(** One step at the start of the suffix is one step with the block at
    [off]: the first 16 bytes of the suffix are that block. *)
val ghash_loop_step_head : h:GF.gf128
  -> suffix:(s:seq UInt8.t{Seq.length s % 16 = 0 /\ 16 <= Seq.length s})
  -> head:(s:seq UInt8.t{Seq.length s = 16})
  -> y:GF.gf128
  -> Lemma (requires Seq.slice suffix 0 16 == head)
           (ensures G.ghash_loop h suffix 0 y ==
                     G.ghash_loop h suffix 16
                       (GF.gf_mul (GF.gf_xor y (GF.bs_to_gf head)) h))
let ghash_loop_step_head h suffix head y =
  ghash_loop_step h suffix 0 y

(** Two loops from 0 over equal tails give the same result. *)
val ghash_loop_tail_eq : h:GF.gf128 -> a:(s:seq UInt8.t{Seq.length s % 16 = 0})
  -> b:(s:seq UInt8.t{Seq.length s % 16 = 0}) -> y:GF.gf128
  -> Lemma (requires a == b)
           (ensures G.ghash_loop h a 0 y == G.ghash_loop h b 0 y)
let ghash_loop_tail_eq h a b y = ()

(** The inductive step of [ghash_loop_slice], as pure equational
    reasoning: [suffix] is the input from [off] and [tail] the input from
    [off + 16]; one step on the input and one step on the suffix lead to
    the same accumulator [y1], and both induction hypotheses end at the
    same loop over [tail]. *)
val ghash_loop_slice_step : h:GF.gf128
  -> input:(s:seq UInt8.t{Seq.length s % 16 = 0})
  -> suffix:(s:seq UInt8.t{Seq.length s % 16 = 0 /\ 16 <= Seq.length s})
  -> tail:(s:seq UInt8.t{Seq.length s % 16 = 0})
  -> off:nat{off % 16 = 0}
  -> off16:nat{off16 = off + 16 /\ off16 % 16 = 0 /\ off16 <= Seq.length input}
  -> y:GF.gf128 -> y1:GF.gf128
  -> ih1:(unit -> Lemma (G.ghash_loop h input off16 y1 == G.ghash_loop h tail 0 y1))
  -> ih2:(unit -> Lemma (G.ghash_loop h suffix 16 y1 == G.ghash_loop h tail 0 y1))
  -> Lemma (requires G.ghash_loop h input off y == G.ghash_loop h input off16 y1 /\
                      G.ghash_loop h suffix 0 y == G.ghash_loop h suffix 16 y1)
           (ensures G.ghash_loop h input off y == G.ghash_loop h suffix 0 y)
let ghash_loop_slice_step h input suffix tail off off16 y y1 ih1 ih2 =
  ih1 ();
  ih2 ();
  ()

(** The loop from [off] equals the loop from 0 on the suffix.  Proof by
    induction on the remaining length.  Both the input from [off + 16]
    and the suffix from 16 have that much less left, and their tails are
    the same sequence. *)
val ghash_loop_slice : h:GF.gf128
  -> input:(s:seq UInt8.t{Seq.length s % 16 = 0})
  -> off:nat{off <= Seq.length input /\ off % 16 = 0}
  -> y:GF.gf128
  -> Lemma (ensures G.ghash_loop h input off y ==
            G.ghash_loop h (Seq.slice input off (Seq.length input)) 0 y)
           (decreases (Seq.length input - off))
let rec ghash_loop_slice h input off y =
  if off = Seq.length input then
    ghash_loop_end h input off y
  else (
    Seq.lemma_len_slice input off (Seq.length input);
    Seq.lemma_len_slice input (off + 16) (Seq.length input);
    Seq.lemma_len_slice input off (off + 16);
    mod16_sub (Seq.length input) off;
    mod16_pos (Seq.length input - off);
    mod16_cons16 off;
    slice_head_tail input off (Seq.length input);
    ghash_loop_step h input off y;
    ghash_loop_step_head h (Seq.slice input off (Seq.length input))
      (Seq.slice input off (off + 16)) y;
    ghash_loop_slice_step h input (Seq.slice input off (Seq.length input))
      (Seq.slice input (off + 16) (Seq.length input)) off (off + 16) y
      (GF.gf_mul (GF.gf_xor y (GF.bs_to_gf (Seq.slice input off (off + 16)))) h)
      (fun _ -> ghash_loop_slice h input (off + 16)
                  (GF.gf_mul (GF.gf_xor y (GF.bs_to_gf (Seq.slice input off (off + 16)))) h))
      (fun _ -> (
        ghash_loop_slice h (Seq.slice input off (Seq.length input)) 16
          (GF.gf_mul (GF.gf_xor y (GF.bs_to_gf (Seq.slice input off (off + 16)))) h);
        ghash_loop_tail_eq h
          (Seq.slice (Seq.slice input off (Seq.length input)) 16
             (Seq.length (Seq.slice input off (Seq.length input))))
          (Seq.slice input (off + 16) (Seq.length input))
          (GF.gf_mul (GF.gf_xor y (GF.bs_to_gf (Seq.slice input off (off + 16)))) h)
      ))
  )

(** GHASH over a 16-byte block followed by more data. *)
val ghash_append_block : h:GF.gf128 -> a:(s:seq UInt8.t{Seq.length s = 16})
  -> b:(s:seq UInt8.t{Seq.length s % 16 = 0}) -> y:GF.gf128
  -> Lemma (G.ghash_loop h (Seq.append a b) 0 y ==
            G.ghash_loop h b 0 (G.ghash_loop h a 0 y))
let ghash_append_block h a b y =
  let ab = Seq.append a b in
  Seq.lemma_len_append a b;
  mod16_cons16 (Seq.length b);
  append_slices_eq a b 0 (Seq.length b);
  slice_full b;
  ghash_loop_step h ab 0 y;
  ghash_loop_slice h ab 16 (GF.gf_mul (GF.gf_xor y (GF.bs_to_gf a)) h);
  ghash_loop_block h a y

(** GHASH over a concatenation: the loop over [a ++ b] from 0 is the loop
    over [b] from 0, started at the result of the loop over [a].  Proof by
    induction on [a], peeling one block off the end. *)
val ghash_append : h:GF.gf128 -> a:(s:seq UInt8.t{Seq.length s % 16 = 0})
  -> b:(s:seq UInt8.t{Seq.length s % 16 = 0}) -> y:GF.gf128
  -> Lemma (ensures G.ghash_loop h (Seq.append a b) 0 y ==
            G.ghash_loop h b 0 (G.ghash_loop h a 0 y))
           (decreases (Seq.length a))
let rec ghash_append h a b y =
  let n = Seq.length a in
  if n = 0 then (
    Seq.lemma_empty a;
    Seq.append_empty_l b
  ) else
    let a' = Seq.slice a 0 (n - 16) in
    let a1 = Seq.slice a (n - 16) n in
    mod16_pos n;
    mod16_down n;
    Seq.lemma_len_slice a 0 (n - 16);
    Seq.lemma_len_slice a (n - 16) n;
    Seq.lemma_len_append a1 b;
    P.lemma_split a (n - 16);
    Seq.append_assoc a' a1 b;
    ghash_append h a' (Seq.append a1 b) y;
    ghash_append_block h a1 b (G.ghash_loop h a' 0 y);
    ghash_append h a' a1 y

(** The three segments of the GCM hash input: the loop over
    [a ++ b ++ l] with one 16-byte block [l] last. *)
val ghash_three : h:GF.gf128
  -> a:(s:seq UInt8.t{Seq.length s % 16 = 0})
  -> b:(s:seq UInt8.t{Seq.length s % 16 = 0})
  -> l:(s:seq UInt8.t{Seq.length s = 16})
  -> Lemma (G.ghash_loop h (Seq.append a (Seq.append b l)) 0 GF.gf_zero ==
            GF.gf_mul (GF.gf_xor (G.ghash_loop h b 0 (G.ghash h a))
                                 (GF.bs_to_gf l))
                      h)
let ghash_three h a b l =
  Seq.lemma_len_append b l;
  Seq.lemma_len_append a (Seq.append b l);
  mod16_cons16 (Seq.length b);
  ghash_append h a (Seq.append b l) GF.gf_zero;
  ghash_append h b l (G.ghash h a);
  ghash_loop_block h l (G.ghash_loop h b 0 (G.ghash h a))

(** -------------------------------------------------------------------- **)
(** GCTR                                                                 **)
(** -------------------------------------------------------------------- **)

(** Loop-shaped form of GCTR: block [off..off+n) of [pt] XORed with the
    first [n] bytes of [encrypt cb], then continued with [incr32 cb]. *)
let rec gctr_from (encrypt : G.aes_encrypt_fn_full) (pt : seq UInt8.t)
  (cb : seq UInt8.t{Seq.length cb = 16}) (off : nat{off <= Seq.length pt})
  : Tot (seq UInt8.t) (decreases (Seq.length pt - off)) =
  if off >= Seq.length pt then
    Seq.empty
  else
    let n = if Seq.length pt - off < 16 then Seq.length pt - off else 16 in
    let blk = Seq.slice pt off (off + n) in
    let ks = encrypt cb in
    Seq.lemma_len_slice pt off (off + n);
    Seq.lemma_len_slice ks 0 n;
    Seq.append (G.xor_bytes blk (Seq.slice ks 0 n))
               (gctr_from encrypt pt (G.incr32 cb) (off + n))

(** End of the input: no block, no output. *)
val gctr_concat_nil : encrypt:G.aes_encrypt_fn_full -> pt:seq UInt8.t
  -> cb:(s:seq UInt8.t{Seq.length s = 16}) -> off:nat{off = Seq.length pt}
  -> Lemma (gctr_from encrypt pt cb off ==
            G.concat_blocks
              (G.gctr_process encrypt (G.split_blocks (Seq.slice pt off (Seq.length pt))) cb))
let gctr_concat_nil encrypt pt cb off =
  Seq.lemma_len_slice pt off (Seq.length pt);
  G.split_blocks_nil (Seq.slice pt off (Seq.length pt))

(** The last block, of at most 16 bytes. *)
val gctr_concat_one : encrypt:G.aes_encrypt_fn_full -> pt:seq UInt8.t
  -> cb:(s:seq UInt8.t{Seq.length s = 16})
  -> off:nat{off < Seq.length pt /\ Seq.length pt - off <= 16}
  -> Lemma (gctr_from encrypt pt cb off ==
            G.concat_blocks
              (G.gctr_process encrypt (G.split_blocks (Seq.slice pt off (Seq.length pt))) cb))
let gctr_concat_one encrypt pt cb off =
  let whole = Seq.slice pt off (Seq.length pt) in
  Seq.lemma_len_slice pt off (Seq.length pt);
  G.split_blocks_single whole;
  G.gctr_process_cons encrypt whole [] cb;
  G.gctr_process_nil encrypt (G.incr32 cb);
  G.concat_blocks_singleton
    (G.xor_bytes whole (Seq.slice (encrypt cb) 0 (Seq.length whole)));
  Seq.append_empty_r (G.xor_bytes whole (Seq.slice (encrypt cb) 0 (Seq.length whole)))

(** One step of the loop while a whole block is left: the block at [off]
    XORed with the keystream, then the loop from [off + 16] with
    [incr32 cb]. *)
val gctr_from_cons : encrypt:G.aes_encrypt_fn_full -> pt:seq UInt8.t
  -> cb:(s:seq UInt8.t{Seq.length s = 16})
  -> off:nat{off + 16 < Seq.length pt}
  -> first:(s:seq UInt8.t{Seq.length s = 16})
  -> Lemma (requires first == Seq.slice pt off (off + 16))
           (ensures gctr_from encrypt pt cb off ==
                    Seq.append (G.xor_bytes first (Seq.slice (encrypt cb) 0 16))
                               (gctr_from encrypt pt (G.incr32 cb) (off + 16)))
let gctr_from_cons encrypt pt cb off first =
  Seq.lemma_len_slice pt off (off + 16)

(** The specification's fold over a suffix of more than one block: the
    first block XORed with the keystream, then the fold over the rest
    with [incr32 cb]. *)
val gctr_split_cons : encrypt:G.aes_encrypt_fn_full
  -> whole:(s:seq UInt8.t{16 < Seq.length s})
  -> first:(s:seq UInt8.t{Seq.length s = 16}) -> rest:seq UInt8.t
  -> cb:(s:seq UInt8.t{Seq.length s = 16})
  -> Lemma (requires Seq.slice whole 0 16 == first /\
                      Seq.slice whole 16 (Seq.length whole) == rest)
           (ensures G.gctr_process encrypt (G.split_blocks whole) cb ==
                    G.xor_bytes first (Seq.slice (encrypt cb) 0 16) ::
                      G.gctr_process encrypt (G.split_blocks rest) (G.incr32 cb))
let gctr_split_cons encrypt whole first rest cb =
  Seq.lemma_len_slice whole 16 (Seq.length whole);
  G.split_blocks_cons whole;
  G.split_blocks_nonempty rest;
  G.gctr_process_cons encrypt first (G.split_blocks rest) cb;
  ()

(** The inductive step of [gctr_from_concat], as pure equational
    reasoning: the loop produces the first block and then [rest_ct], and
    the specification's fold produces the same two things. *)
val gctr_concat_step : encrypt:G.aes_encrypt_fn_full -> pt:seq UInt8.t
  -> cb:(s:seq UInt8.t{Seq.length s = 16})
  -> off:nat{off + 16 <= Seq.length pt} -> first:(s:seq UInt8.t{Seq.length s = 16})
  -> rest:seq UInt8.t -> rest_ct:seq UInt8.t
  -> ih:(unit -> Lemma (gctr_from encrypt pt (G.incr32 cb) (off + 16) == rest_ct))
  -> Lemma (requires
        gctr_from encrypt pt cb off ==
          Seq.append (G.xor_bytes first (Seq.slice (encrypt cb) 0 16))
                     (gctr_from encrypt pt (G.incr32 cb) (off + 16)) /\
        rest_ct == G.concat_blocks (G.gctr_process encrypt (G.split_blocks rest) (G.incr32 cb)) /\
        G.gctr_process encrypt (G.split_blocks (Seq.slice pt off (Seq.length pt))) cb ==
          G.xor_bytes first (Seq.slice (encrypt cb) 0 16) ::
            G.gctr_process encrypt (G.split_blocks rest) (G.incr32 cb))
     (ensures gctr_from encrypt pt cb off ==
              G.concat_blocks
                (G.gctr_process encrypt (G.split_blocks (Seq.slice pt off (Seq.length pt))) cb))
let gctr_concat_step encrypt pt cb off first rest rest_ct ih =
  ih ();
  G.concat_blocks_cons (G.xor_bytes first (Seq.slice (encrypt cb) 0 16))
    (G.gctr_process encrypt (G.split_blocks rest) (G.incr32 cb));
  ()

(** [gctr_from] from [off] is the specification's block fold over the
    suffix [off..).  Proof by induction on the remaining length. *)
val gctr_from_concat : encrypt:G.aes_encrypt_fn_full
  -> pt:seq UInt8.t
  -> cb:(s:seq UInt8.t{Seq.length s = 16})
  -> off:nat{off <= Seq.length pt}
  -> Lemma (ensures gctr_from encrypt pt cb off ==
            G.concat_blocks
              (G.gctr_process encrypt (G.split_blocks (Seq.slice pt off (Seq.length pt))) cb))
           (decreases (Seq.length pt - off))
let rec gctr_from_concat encrypt pt cb off =
  if off = Seq.length pt then
    gctr_concat_nil encrypt pt cb off
  else if Seq.length pt - off <= 16 then
    gctr_concat_one encrypt pt cb off
  else (
    Seq.lemma_len_slice pt off (Seq.length pt);
    Seq.lemma_len_slice pt (off + 16) (Seq.length pt);
    slice_head_tail pt off (Seq.length pt);
    gctr_from_cons encrypt pt cb off (Seq.slice pt off (off + 16));
    gctr_split_cons encrypt (Seq.slice pt off (Seq.length pt))
      (Seq.slice pt off (off + 16)) (Seq.slice pt (off + 16) (Seq.length pt)) cb;
    gctr_concat_step encrypt pt cb off (Seq.slice pt off (off + 16))
      (Seq.slice pt (off + 16) (Seq.length pt))
      (G.concat_blocks
        (G.gctr_process encrypt
          (G.split_blocks (Seq.slice pt (off + 16) (Seq.length pt))) (G.incr32 cb)))
      (fun _ -> gctr_from_concat encrypt pt (G.incr32 cb) (off + 16))
  )

(** [gctr_from] from [off] is [gctr_from] from 0 on the suffix. *)
val gctr_from_slice : encrypt:G.aes_encrypt_fn_full
  -> pt:seq UInt8.t
  -> cb:(s:seq UInt8.t{Seq.length s = 16})
  -> off:nat{off <= Seq.length pt}
  -> Lemma (gctr_from encrypt pt cb off ==
            gctr_from encrypt (Seq.slice pt off (Seq.length pt)) cb 0)
let gctr_from_slice encrypt pt cb off =
  Seq.lemma_len_slice pt off (Seq.length pt);
  P.slice_length (Seq.slice pt off (Seq.length pt));
  if off < Seq.length pt then (
    gctr_from_concat encrypt pt cb off;
    gctr_from_concat encrypt (Seq.slice pt off (Seq.length pt)) cb 0
  ) else
    ()

(** Top-level: the loop-shaped GCTR is [Spec.GCM.gctr]. *)
val gctr_from_eq : encrypt:G.aes_encrypt_fn_full -> pt:seq UInt8.t
  -> cb:(s:seq UInt8.t{Seq.length s = 16})
  -> Lemma (gctr_from encrypt pt cb 0 == G.gctr encrypt cb pt)
let gctr_from_eq encrypt pt cb =
  if Seq.length pt = 0 then
    ()
  else (
    slice_full pt;
    gctr_from_concat encrypt pt cb 0
  )

(** -------------------------------------------------------------------- **)
(** Padding                                                              **)
(** -------------------------------------------------------------------- **)

val pad_to_16_multiple : x:(s:seq UInt8.t{Seq.length s % 16 = 0})
  -> Lemma (G.pad_to_16 x == x)
let pad_to_16_multiple x = ()

val pad_to_16_partial : x:(s:seq UInt8.t{Seq.length s % 16 <> 0})
  -> Lemma (G.pad_to_16 x == Seq.append x (Seq.create (16 - Seq.length x % 16) 0uy))
let pad_to_16_partial x = ()

(** -------------------------------------------------------------------- **)
(** Tag, encryption and decryption in segment form                      **)
(** -------------------------------------------------------------------- **)

(** The length block len64(A) || len64(C). *)
let len_block (aad : seq UInt8.t{Seq.length aad * 8 < pow2 64})
              (ct  : seq UInt8.t{Seq.length ct * 8 < pow2 64})
  : (s:seq UInt8.t{Seq.length s = 16}) =
  Seq.append (G.uint64_to_be_bytes (UInt64.uint_to_t (Seq.length aad * 8)))
             (G.uint64_to_be_bytes (UInt64.uint_to_t (Seq.length ct * 8)))

(** The GHASH input is the padded AAD, the padded ciphertext and the
    length block. *)
val gcm_ghash_input_eq : aad:seq UInt8.t{Seq.length aad * 8 < pow2 64}
  -> ct:seq UInt8.t{Seq.length ct * 8 < pow2 64}
  -> Lemma (G.gcm_ghash_input aad ct ==
            Seq.append (G.pad_to_16 aad)
              (Seq.append (G.pad_to_16 ct) (len_block aad ct)))
let gcm_ghash_input_eq aad ct = ()

(** GHASH over the padded AAD, then the padded ciphertext, then the length
    block. *)
val ghash_input_split : h:GF.gf128
  -> aad:seq UInt8.t{Seq.length aad * 8 < pow2 64}
  -> ct:seq UInt8.t{Seq.length ct * 8 < pow2 64}
  -> Lemma (G.ghash h (G.gcm_ghash_input aad ct) ==
            GF.gf_mul (GF.gf_xor (G.ghash_loop h (G.pad_to_16 ct) 0 (G.ghash h (G.pad_to_16 aad)))
                                 (GF.bs_to_gf (len_block aad ct)))
                      h)
let ghash_input_split h aad ct =
  gcm_ghash_input_eq aad ct;
  ghash_three h (G.pad_to_16 aad) (G.pad_to_16 ct) (len_block aad ct)

(** The tag in segment form: one multiplication for the length block and
    one encryption of J0. *)
val gcm_tag_split : encrypt:G.aes_encrypt_fn_full
  -> nonce:seq UInt8.t{Seq.length nonce = G.nonce_size}
  -> aad:seq UInt8.t{Seq.length aad * 8 < pow2 64}
  -> ct:seq UInt8.t{Seq.length ct * 8 < pow2 64}
  -> Lemma (G.gcm_tag encrypt nonce aad ct ==
            G.xor_bytes
              (GF.gf_to_bs (GF.gf_mul
                 (GF.gf_xor (G.ghash_loop (G.gcm_hash_subkey encrypt) (G.pad_to_16 ct) 0
                               (G.ghash (G.gcm_hash_subkey encrypt) (G.pad_to_16 aad)))
                           (GF.bs_to_gf (len_block aad ct)))
                 (G.gcm_hash_subkey encrypt)))
              (encrypt (G.make_j0 nonce)))
let gcm_tag_split encrypt nonce aad ct =
  let h = G.gcm_hash_subkey encrypt in
  let full = G.xor_bytes (GF.gf_to_bs (G.ghash h (G.gcm_ghash_input aad ct)))
                         (encrypt (G.make_j0 nonce)) in
  Seq.lemma_len_slice full 0 G.tag_size;
  P.slice_length full;
  ghash_input_split h aad ct

(** The ciphertext in segment form: the loop-shaped GCTR from [incr32 J0]. *)
val gcm_encrypt_split : encrypt:G.aes_encrypt_fn_full
  -> key:seq UInt8.t{Seq.length key = G.key_size}
  -> nonce:seq UInt8.t{Seq.length nonce = G.nonce_size}
  -> aad:seq UInt8.t{Seq.length aad * 8 < pow2 64}
  -> pt:seq UInt8.t{Seq.length pt * 8 < pow2 64}
  -> Lemma ((G.gcm_encrypt encrypt key nonce aad pt).ct ==
            gctr_from encrypt pt (G.incr32 (G.make_j0 nonce)) 0)
let gcm_encrypt_split encrypt key nonce aad pt = gctr_from_eq encrypt pt (G.incr32 (G.make_j0 nonce))

(** Authenticated decryption in segment form: the plaintext is the
    loop-shaped GCTR of the ciphertext, when the tag is accepted. *)
val gcm_decrypt_split : encrypt:G.aes_encrypt_fn_full
  -> key:seq UInt8.t{Seq.length key = G.key_size}
  -> nonce:seq UInt8.t{Seq.length nonce = G.nonce_size}
  -> aad:seq UInt8.t{Seq.length aad * 8 < pow2 64}
  -> ct:seq UInt8.t{Seq.length ct * 8 < pow2 64}
  -> tag:seq UInt8.t{Seq.length tag = G.tag_size}
  -> Lemma (G.gcm_decrypt encrypt key nonce aad ct tag ==
            (if G.constant_eq tag (G.gcm_tag encrypt nonce aad ct)
             then Some (gctr_from encrypt ct (G.incr32 (G.make_j0 nonce)) 0)
             else None))
let gcm_decrypt_split encrypt key nonce aad ct tag =
  gctr_from_eq encrypt ct (G.incr32 (G.make_j0 nonce))

#pop-options
