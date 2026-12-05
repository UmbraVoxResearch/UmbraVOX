(**
 * Impl.AES256GCM.SpecAux -- auxiliary lemmas about the pure GCM
 * specification (M36B.10).
 *
 * Nothing here changes [Spec.GCM]; every lemma is a proved consequence of
 * it.  The buffer-level implementation in [Impl.AES256GCM.Low] processes
 * its inputs in segments (padded AAD, padded ciphertext, length block),
 * so it needs GHASH to decompose along concatenations, and its GCTR loop
 * has the shape of [gctr_from], which is proved equal to [Spec.GCM.gctr].
 *
 * Reference: NIST SP 800-38D Sections 6.4, 6.5.  Not yet independently
 * reviewed (ASSURANCE_PENDING).
 *)
module Impl.AES256GCM.SpecAux

#set-options "--z3rlimit 2000 --fuel 8 --ifuel 8"

open FStar.Seq
open FStar.UInt8

module G = Spec.GCM
module GF = Spec.GaloisField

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

(** The loop from [off] equals the loop from 0 on the suffix. *)
val ghash_loop_slice : h:GF.gf128
  -> input:(s:seq UInt8.t{Seq.length s % 16 = 0})
  -> off:nat{off <= Seq.length input /\ off % 16 = 0}
  -> y:GF.gf128
  -> Lemma (ensures G.ghash_loop h input off y ==
            G.ghash_loop h (Seq.slice input off (Seq.length input)) 0 y)
           (decreases (Seq.length input - off))
let rec ghash_loop_slice h input off y =
  let n = Seq.length input in
  Seq.lemma_len_slice input off n;
  if off = n then
    ()
  else
    let y' = GF.gf_mul (GF.gf_xor y (GF.bs_to_gf (Seq.slice input off (off + 16)))) h in
    ghash_loop_step h input off y;
    ghash_loop_step h (Seq.slice input off n) 0 y;
    Seq.Properties.slice_slice input off n 0 16;
    ghash_loop_slice h (Seq.slice input off n) 16 y';
    Seq.Properties.slice_slice input off n 16 (n - off)

(** GHASH over a 16-byte block followed by more data. *)
val ghash_append_block : h:GF.gf128 -> a:(s:seq UInt8.t{Seq.length s = 16})
  -> b:(s:seq UInt8.t{Seq.length s % 16 = 0}) -> y:GF.gf128
  -> Lemma (G.ghash_loop h (Seq.append a b) 0 y ==
            G.ghash_loop h b 0 (G.ghash_loop h a 0 y))
let ghash_append_block h a b y =
  let ab = Seq.append a b in
  Seq.lemma_len_append a b;
  slice_full a;
  Seq.lemma_slice_first_in_append a b 16;
  (* slice ab 16 (16 + len b) == append (slice a 16 16) (slice b 0 (len b)) == b *)
  Seq.lemma_len_slice a 16 16;
  Seq.lemma_empty (Seq.slice a 16 16);
  Seq.Properties.lemma_slice_append a b 16 (16 + Seq.length b);
  Seq.lemma_len_slice b 0 (16 + Seq.length b);
  slice_full b;
  Seq.append_empty_l b;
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
    Seq.lemma_len_slice a 0 (n - 16);
    Seq.lemma_len_slice a (n - 16) n;
    Seq.Properties.lemma_split a (n - 16);
    Seq.append_assoc a' a1 b;
    ghash_append h a' (Seq.append a1 b) y;
    ghash_append_block h a1 b (G.ghash_loop h a' 0 y);
    ghash_append h a' a1 y

(** -------------------------------------------------------------------- **)
(** GCTR                                                                 **)
(** -------------------------------------------------------------------- **)

(** Loop-shaped form of GCTR: block [off..off+n) of [pt] XORed with the
    first [n] bytes of [encrypt cb], then continued with [incr32 cb]. *)
Ghost let rec gctr_from (encrypt : G.aes_encrypt_fn_full) (pt : seq UInt8.t)
  (cb : seq UInt8.t{Seq.length cb = 16}) (off : nat{off <= Seq.length pt})
  : Ghost (seq UInt8.t) (decreases (Seq.length pt - off)) =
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

(** [gctr_from] from [off] is the specification's block fold over the
    suffix [off..). *)
val gctr_from_concat : encrypt:G.aes_encrypt_fn_full
  -> pt:(s:seq UInt8.t{Seq.length s > 0})
  -> cb:(s:seq UInt8.t{Seq.length s = 16})
  -> off:nat{off < Seq.length pt}
  -> Lemma (ensures gctr_from encrypt pt cb off ==
            G.concat_blocks
              (G.gctr_process encrypt (G.split_blocks (Seq.slice pt off (Seq.length pt))) cb))
           (decreases (Seq.length pt - off))
let rec gctr_from_concat encrypt pt cb off =
  let n = Seq.length pt in
  let m = n - off in
  Seq.lemma_len_slice pt off n;
  G.split_blocks_nonempty (Seq.slice pt off n);
  if m <= 16 then (
    (* one final block of [m] bytes *)
    assert (G.split_blocks (Seq.slice pt off n) == [Seq.slice pt off n]);
    assert (G.gctr_process encrypt [Seq.slice pt off n] cb ==
              [G.xor_bytes (Seq.slice pt off n) (Seq.slice (encrypt cb) 0 m)]);
    Seq.append_empty_r (G.xor_bytes (Seq.slice pt off n) (Seq.slice (encrypt cb) 0 m));
    Seq.append_empty_l (G.xor_bytes (Seq.slice pt off n) (Seq.slice (encrypt cb) 0 m))
  ) else (
    (* first 16-byte block, then the rest from off + 16 with incr32 cb *)
    G.split_blocks_nonempty (Seq.slice pt (off + 16) n);
    Seq.Properties.slice_slice pt off n 0 16;
    Seq.Properties.slice_slice pt off n 16 m;
    assert (G.split_blocks (Seq.slice pt off n) ==
              Seq.slice pt off (off + 16)
                :: G.split_blocks (Seq.slice pt (off + 16) n));
    gctr_from_concat encrypt pt (G.incr32 cb) (off + 16);
    G.fold_append_acc
      (G.xor_bytes (Seq.slice pt off (off + 16)) (Seq.slice (encrypt cb) 0 16))
      (G.gctr_process encrypt (G.split_blocks (Seq.slice pt (off + 16) n)) (G.incr32 cb));
    Seq.append_empty_l (G.xor_bytes (Seq.slice pt off (off + 16)) (Seq.slice (encrypt cb) 0 16))
  )

(** Top-level: the loop-shaped GCTR is [Spec.GCM.gctr]. *)
val gctr_from_eq : encrypt:G.aes_encrypt_fn_full -> pt:seq UInt8.t
  -> cb:(s:seq UInt8.t{Seq.length s = 16})
  -> Lemma (gctr_from encrypt pt cb 0 == G.gctr encrypt cb pt)
let gctr_from_eq encrypt pt cb =
  if Seq.length pt = 0 then
    ()
  else
    slice_full pt;
    gctr_from_concat encrypt pt cb 0

(** -------------------------------------------------------------------- **)
(** Padding                                                              **)
(** -------------------------------------------------------------------- **)

val pad_to_16_multiple : x:(s:seq UInt8.t{Seq.length s % 16 = 0})
  -> Lemma (G.pad_to_16 x == x)
let pad_to_16_multiple x = ()

val pad_to_16_partial : x:(s:seq UInt8.t{Seq.length s % 16 <> 0})
  -> Lemma (G.pad_to_16 x == Seq.append x (Seq.create (16 - Seq.length x % 16) 0uy))
let pad_to_16_partial x = ()
