(**
 * Impl.SHA256.SpecAux -- [Spec.SHA256] restated in the shapes the Low*
 * loops of [Impl.SHA256.Low] compute, and proved equal to it.
 *
 * The specification builds the message schedule and the 64 rounds as
 * fixed chains of four-step chunks, and consumes the padded message
 * block by block from the front.  The loops instead
 *   - extend the schedule one word at a time ([sched], equal to
 *     [S.schedule] by [schedule_eq]);
 *   - run the rounds one at a time ([rounds_from], equal to [S.rounds] by
 *     [rounds_eq]);
 *   - compress the full blocks of the message in place and then the one
 *     or two padding blocks built in a separate buffer ([blocks], equal to
 *     [S.process_blocks] by [process_blocks_eq]; [blocks_append] and
 *     [blocks_snoc] split it; [pad_split] splits [S.pad]);
 *   - write the digest four bytes per word ([hash_to_bytes_index]).
 *
 * Nothing here is extracted: every definition is specification or lemma.
 *
 * Reference: FIPS 180-4, Sections 5.1.1 and 6.2.2.  Not yet independently
 * reviewed (ASSURANCE_PENDING).
 *)
module Impl.SHA256.SpecAux

#set-options "--z3rlimit 100 --fuel 1 --ifuel 1"

open FStar.Seq
open FStar.Mul
module S   = Spec.SHA256
module U8  = FStar.UInt8
module U32 = FStar.UInt32
module U64 = FStar.UInt64
module Cl  = FStar.Classical

(** -------------------------------------------------------------------- **)
(** Message schedule                                                      **)
(** -------------------------------------------------------------------- **)

(** The first [t] schedule words, one word at a time. *)
let rec sched (b : seq U8.t{Seq.length b = 64}) (t : nat{16 <= t /\ t <= 64})
  : Tot (w:seq U32.t{Seq.length w = t}) (decreases t) =
  if t = 16 then S.initial_schedule_prefix b
  else S.extend_schedule_prefix (sched b (t - 1)) (t - 1)

#push-options "--fuel 5 --z3rlimit 200"
val sched_step4 : b:seq U8.t{Seq.length b = 64} -> t:nat{16 <= t /\ t <= 60}
  -> Lemma (sched b (t + 4) == S.extend_schedule_prefix4 (sched b t) t)
let sched_step4 b t = ()
#pop-options

val schedule_eq : b:seq U8.t{Seq.length b = 64}
  -> Lemma (S.schedule b == sched b 64)
let schedule_eq b =
  assert (sched b 16 == S.initial_schedule_prefix b);
  sched_step4 b 16; sched_step4 b 20; sched_step4 b 24; sched_step4 b 28;
  sched_step4 b 32; sched_step4 b 36; sched_step4 b 40; sched_step4 b 44;
  sched_step4 b 48; sched_step4 b 52; sched_step4 b 56; sched_step4 b 60

(** One more word: the recurrence of FIPS 180-4 Section 6.2.2, step 1. *)
val sched_snoc : b:seq U8.t{Seq.length b = 64} -> t:nat{16 <= t /\ t < 64}
  -> Lemma (sched b (t + 1) ==
            Seq.snoc (sched b t)
              (U32.add_mod (U32.add_mod (S.ssig1 (Seq.index (sched b t) (t - 2)))
                                        (Seq.index (sched b t) (t - 7)))
                           (U32.add_mod (S.ssig0 (Seq.index (sched b t) (t - 15)))
                                        (Seq.index (sched b t) (t - 16)))))
let sched_snoc b t = ()

(** The first sixteen words are the block read as big-endian words.  One
    match arm per word: each arm reduces one concrete [List.Tot.index] by
    normalization, so no query needs fuel to unfold the list. *)
#push-options "--fuel 0 --ifuel 1 --z3rlimit 100"
val initial_index : b:seq U8.t{Seq.length b = 64} -> i:nat{i < 16}
  -> Lemma (Seq.index (sched b 16) i == S.be_bytes_to_uint32 b (4 * i))
let initial_index b i =
  let l = [
    S.be_bytes_to_uint32 b 0;  S.be_bytes_to_uint32 b 4;
    S.be_bytes_to_uint32 b 8;  S.be_bytes_to_uint32 b 12;
    S.be_bytes_to_uint32 b 16; S.be_bytes_to_uint32 b 20;
    S.be_bytes_to_uint32 b 24; S.be_bytes_to_uint32 b 28;
    S.be_bytes_to_uint32 b 32; S.be_bytes_to_uint32 b 36;
    S.be_bytes_to_uint32 b 40; S.be_bytes_to_uint32 b 44;
    S.be_bytes_to_uint32 b 48; S.be_bytes_to_uint32 b 52;
    S.be_bytes_to_uint32 b 56; S.be_bytes_to_uint32 b 60 ] in
  assert_norm (List.Tot.length l = 16);
  assert_norm (sched b 16 == S.initial_schedule_prefix b);
  assert_norm (S.initial_schedule_prefix b == Seq.seq_of_list l);
  FStar.Seq.Properties.lemma_seq_of_list_index l i;
  match i with
  | 0 -> assert_norm (List.Tot.index l 0 == S.be_bytes_to_uint32 b 0)
  | 1 -> assert_norm (List.Tot.index l 1 == S.be_bytes_to_uint32 b 4)
  | 2 -> assert_norm (List.Tot.index l 2 == S.be_bytes_to_uint32 b 8)
  | 3 -> assert_norm (List.Tot.index l 3 == S.be_bytes_to_uint32 b 12)
  | 4 -> assert_norm (List.Tot.index l 4 == S.be_bytes_to_uint32 b 16)
  | 5 -> assert_norm (List.Tot.index l 5 == S.be_bytes_to_uint32 b 20)
  | 6 -> assert_norm (List.Tot.index l 6 == S.be_bytes_to_uint32 b 24)
  | 7 -> assert_norm (List.Tot.index l 7 == S.be_bytes_to_uint32 b 28)
  | 8 -> assert_norm (List.Tot.index l 8 == S.be_bytes_to_uint32 b 32)
  | 9 -> assert_norm (List.Tot.index l 9 == S.be_bytes_to_uint32 b 36)
  | 10 -> assert_norm (List.Tot.index l 10 == S.be_bytes_to_uint32 b 40)
  | 11 -> assert_norm (List.Tot.index l 11 == S.be_bytes_to_uint32 b 44)
  | 12 -> assert_norm (List.Tot.index l 12 == S.be_bytes_to_uint32 b 48)
  | 13 -> assert_norm (List.Tot.index l 13 == S.be_bytes_to_uint32 b 52)
  | 14 -> assert_norm (List.Tot.index l 14 == S.be_bytes_to_uint32 b 56)
  | 15 -> assert_norm (List.Tot.index l 15 == S.be_bytes_to_uint32 b 60)
#pop-options

(** -------------------------------------------------------------------- **)
(** Rounds                                                                **)
(** -------------------------------------------------------------------- **)

(** Rounds [t] to 63, one at a time. *)
let rec rounds_from (s : S.hash_state) (w : seq U32.t{Seq.length w = 64})
                    (t : nat{t <= 64})
  : Tot S.hash_state (decreases (64 - t)) =
  if t = 64 then s else rounds_from (S.round_step s t w) w (t + 1)

#push-options "--fuel 5 --z3rlimit 200"
val rounds_step4 : s:S.hash_state -> w:seq U32.t{Seq.length w = 64}
  -> t:nat{t <= 60 /\ t % 4 = 0}
  -> Lemma (rounds_from s w t == rounds_from (S.round_step4 s t w) w (t + 4))
let rounds_step4 s w t = ()
#pop-options

val rounds_eq : s:S.hash_state -> w:seq U32.t{Seq.length w = 64}
  -> Lemma (S.rounds s w == rounds_from s w 0)
let rounds_eq s w =
  let s4  = S.round_step4 s 0 w in    rounds_step4 s w 0;
  let s8  = S.round_step4 s4 4 w in   rounds_step4 s4 w 4;
  let s12 = S.round_step4 s8 8 w in   rounds_step4 s8 w 8;
  let s16 = S.round_step4 s12 12 w in rounds_step4 s12 w 12;
  let s20 = S.round_step4 s16 16 w in rounds_step4 s16 w 16;
  let s24 = S.round_step4 s20 20 w in rounds_step4 s20 w 20;
  let s28 = S.round_step4 s24 24 w in rounds_step4 s24 w 24;
  let s32 = S.round_step4 s28 28 w in rounds_step4 s28 w 28;
  let s36 = S.round_step4 s32 32 w in rounds_step4 s32 w 32;
  let s40 = S.round_step4 s36 36 w in rounds_step4 s36 w 36;
  let s44 = S.round_step4 s40 40 w in rounds_step4 s40 w 40;
  let s48 = S.round_step4 s44 44 w in rounds_step4 s44 w 44;
  let s52 = S.round_step4 s48 48 w in rounds_step4 s48 w 48;
  let s56 = S.round_step4 s52 52 w in rounds_step4 s52 w 52;
  let s60 = S.round_step4 s56 56 w in rounds_step4 s56 w 56;
  let s64 = S.round_step4 s60 60 w in rounds_step4 s60 w 60;
  assert (rounds_from s64 w 64 == s64);
  assert (S.rounds0_15 s w == s16);
  assert (S.rounds16_31 s16 w == s32);
  assert (S.rounds32_47 s32 w == s48);
  assert (S.rounds48_63 s48 w == s64)

(** The compression function in the loop shapes. *)
val compress_eq : h:S.hash_state -> b:seq U8.t{Seq.length b = 64}
  -> Lemma (S.compress h b == S.compress_foldback h (rounds_from h (sched b 64) 0))
let compress_eq h b =
  schedule_eq b;
  rounds_eq h (S.schedule b)

(** -------------------------------------------------------------------- **)
(** Blocks                                                                **)
(** -------------------------------------------------------------------- **)

(** A non-empty multiple of 64 has a multiple of 64 left after one block. *)
val mod64_step : l:nat{l % 64 = 0 /\ l <> 0} -> Lemma (l >= 64 /\ (l - 64) % 64 = 0)
let mod64_step l =
  FStar.Math.Lemmas.lemma_mod_plus l (-1) 64;
  FStar.Math.Lemmas.euclidean_division_definition l 64

(** Compress the 64-byte blocks of [m] into [h], front to back. *)
let rec blocks (h : S.hash_state) (m : seq U8.t{Seq.length m % 64 = 0})
  : Tot S.hash_state (decreases (Seq.length m)) =
  if Seq.length m = 0 then h
  else begin
    mod64_step (Seq.length m);
    blocks (S.compress h (Seq.slice m 0 64)) (Seq.slice m 64 (Seq.length m))
  end

val slice_all : #a:Type -> s:seq a -> Lemma (Seq.slice s 0 (Seq.length s) == s)
let slice_all #a s = Seq.lemma_eq_intro (Seq.slice s 0 (Seq.length s)) s

(* Two unfoldings of [blocks]; nothing inside [S.compress] is needed, so
   the facts of its parts are hidden from this query (its type is not:
   [blocks] unfolds only at a [hash_state], run 4). *)
#push-options "--fuel 2 --using_facts_from '* -Spec.SHA256.compress_core -Spec.SHA256.compress_foldback -Spec.SHA256.rounds -Spec.SHA256.schedule'"
val blocks_one : h:S.hash_state -> b:seq U8.t{Seq.length b = 64}
  -> Lemma (blocks h b == S.compress h b)
let blocks_one h b =
  slice_all b;
  let c : S.hash_state = S.compress h (Seq.slice b 0 64) in
  assert (Seq.length (Seq.slice b 64 64) = 0);
  assert (blocks c (Seq.slice b 64 64) == c);
  assert (blocks h b == blocks c (Seq.slice b 64 64))
#pop-options

#push-options "--fuel 2"
val process_blocks_count_eq : h:S.hash_state
  -> m:seq U8.t{Seq.length m % 64 = 0}
  -> n:nat{Seq.length m = n * 64}
  -> Lemma (ensures S.process_blocks_count h m n == blocks h m) (decreases n)
let rec process_blocks_count_eq h m n =
  if n = 0 then ()
  else if n = 1 then blocks_one h m
  else begin
    let rest = Seq.slice m 64 (Seq.length m) in
    process_blocks_count_eq (S.compress h (Seq.slice m 0 64)) rest (n - 1)
  end
#pop-options

val process_blocks_eq : h:S.hash_state -> m:seq U8.t{Seq.length m % 64 = 0}
  -> Lemma (S.process_blocks h m == blocks h m)
let process_blocks_eq h m =
  process_blocks_count_eq h m (Seq.length m / 64)

(* Nothing about [S.compress] is needed: its facts are hidden; the modular
   facts are given explicitly. *)
#push-options "--using_facts_from '* -Spec.SHA256.compress_core -Spec.SHA256.compress_foldback -Spec.SHA256.rounds -Spec.SHA256.schedule'"
val blocks_append : h:S.hash_state
  -> a:seq U8.t{Seq.length a % 64 = 0} -> b:seq U8.t{Seq.length b % 64 = 0}
  -> Lemma (ensures (Seq.length (Seq.append a b) % 64 = 0 /\
                     blocks h (Seq.append a b) == blocks (blocks h a) b))
           (decreases (Seq.length a))
let rec blocks_append h a b =
  let ab = Seq.append a b in
  FStar.Math.Lemmas.modulo_distributivity (Seq.length a) (Seq.length b) 64;
  if Seq.length a = 0 then begin
    Seq.lemma_eq_intro ab b;
    Seq.lemma_eq_elim ab b
  end else begin
    let la = Seq.length a in
    mod64_step la;
    let ra = Seq.slice a 64 la in
    Seq.lemma_eq_intro (Seq.slice ab 0 64) (Seq.slice a 0 64);
    Seq.lemma_eq_elim (Seq.slice ab 0 64) (Seq.slice a 0 64);
    Seq.lemma_eq_intro (Seq.slice ab 64 (Seq.length ab)) (Seq.append ra b);
    Seq.lemma_eq_elim (Seq.slice ab 64 (Seq.length ab)) (Seq.append ra b);
    blocks_append (S.compress h (Seq.slice a 0 64)) ra b
  end
#pop-options

val blocks_snoc : h:S.hash_state -> a:seq U8.t{Seq.length a % 64 = 0}
  -> b:seq U8.t{Seq.length b = 64}
  -> Lemma (Seq.length (Seq.append a b) % 64 = 0 /\
            blocks h (Seq.append a b) == S.compress (blocks h a) b)
let blocks_snoc h a b =
  blocks_append h a b;
  blocks_one (blocks h a) b

(** The first [k + 64] bytes are the first [k] and the next 64. *)
val slice_snoc_block : m:seq U8.t -> k:nat{k + 64 <= Seq.length m}
  -> Lemma (Seq.slice m 0 (k + 64) == Seq.append (Seq.slice m 0 k) (Seq.slice m k (k + 64)))
let slice_snoc_block m k =
  Seq.lemma_eq_intro (Seq.slice m 0 (k + 64)) (Seq.append (Seq.slice m 0 k) (Seq.slice m k (k + 64)))

(** -------------------------------------------------------------------- **)
(** Padding                                                               **)
(** -------------------------------------------------------------------- **)

(** The one or two final blocks: the bytes after the last full block, 0x80,
    zeros, and the bit length (FIPS 180-4 Section 5.1.1). *)
(* The length is also stated modulo 64 in the type, proved once here, in a
   small context: at the use sites, in the large context of [final_eq], the
   same fact ran out of resources (runs 4, 5 and 6). *)
let pad_tail (r : seq U8.t{Seq.length r < 64}) (bit_len : U64.t)
  : (t:seq U8.t{Seq.length t = (if Seq.length r <= 55 then 64 else 128) /\
                Seq.length t % 64 = 0}) =
  let zlen = if Seq.length r <= 55 then 55 - Seq.length r else 119 - Seq.length r in
  FStar.Math.Lemmas.cancel_mul_mod 1 64;
  FStar.Math.Lemmas.cancel_mul_mod 2 64;
  Seq.append r (Seq.append (Seq.create 1 0x80uy)
                  (Seq.append (Seq.create zlen 0uy) (S.uint64_to_be_bytes bit_len)))

(** The bounds a 32-bit length gives, stated once: callers establish them
    with [len32_facts] (the solver does not evaluate [pow2] by itself). *)
unfold let len32_ok (n : nat) : prop = n < pow2 32 /\ pow2 32 < pow2 61 /\ pow2 32 * 8 <= pow2 64

val len32_facts : n:nat{n < pow2 32} -> Lemma (len32_ok n)
let len32_facts n = assert_norm (pow2 32 < pow2 61 /\ pow2 32 * 8 <= pow2 64)

#push-options "--z3rlimit 400"
val pad_split : m:seq U8.t{len32_ok (Seq.length m)}
  -> Lemma (let len = Seq.length m in
            let q = len - len % 64 in
            S.pad m == Seq.append (Seq.slice m 0 q)
                         (pad_tail (Seq.slice m q len) (U64.uint_to_t (len * 8))))
let pad_split m =
  let len = Seq.length m in
  let q = len - len % 64 in
  let a = Seq.slice m 0 q in
  let r = Seq.slice m q len in
  let bl = U64.uint_to_t (len * 8) in
  let zlen = if Seq.length r <= 55 then 55 - Seq.length r else 119 - Seq.length r in
  let z = Seq.append (Seq.create 1 0x80uy)
            (Seq.append (Seq.create zlen 0uy) (S.uint64_to_be_bytes bl)) in
  Seq.lemma_split m q;
  assert (m == Seq.append a r);
  Seq.append_assoc a r z;
  assert (S.pad m == Seq.append m z)
#pop-options

(** -------------------------------------------------------------------- **)
(** Byte encodings                                                        **)
(** -------------------------------------------------------------------- **)

(* [l : list U8.t]: run 5, inferred with refined elements, the subtyping
   check against [S.uint32_to_be_bytes] failed after 129 s. *)
#push-options "--fuel 9 --ifuel 2 --z3rlimit 300"
val be32_index : w:U32.t -> Lemma (
  Seq.index (S.uint32_to_be_bytes w) 0 == FStar.Int.Cast.uint32_to_uint8 (U32.shift_right w 24ul) /\
  Seq.index (S.uint32_to_be_bytes w) 1 == FStar.Int.Cast.uint32_to_uint8 (U32.shift_right w 16ul) /\
  Seq.index (S.uint32_to_be_bytes w) 2 == FStar.Int.Cast.uint32_to_uint8 (U32.shift_right w 8ul) /\
  Seq.index (S.uint32_to_be_bytes w) 3 == FStar.Int.Cast.uint32_to_uint8 w)
let be32_index w =
  let l : list U8.t = [
    FStar.Int.Cast.uint32_to_uint8 (U32.shift_right w 24ul);
    FStar.Int.Cast.uint32_to_uint8 (U32.shift_right w 16ul);
    FStar.Int.Cast.uint32_to_uint8 (U32.shift_right w 8ul);
    FStar.Int.Cast.uint32_to_uint8 w ] in
  assert_norm (List.Tot.length l = 4);
  assert (S.uint32_to_be_bytes w == Seq.seq_of_list l);
  FStar.Seq.Properties.lemma_seq_of_list_index l 0;
  FStar.Seq.Properties.lemma_seq_of_list_index l 1;
  FStar.Seq.Properties.lemma_seq_of_list_index l 2;
  FStar.Seq.Properties.lemma_seq_of_list_index l 3

val be64_index : w:U64.t -> Lemma (
  Seq.index (S.uint64_to_be_bytes w) 0 == FStar.Int.Cast.uint64_to_uint8 (U64.shift_right w 56ul) /\
  Seq.index (S.uint64_to_be_bytes w) 1 == FStar.Int.Cast.uint64_to_uint8 (U64.shift_right w 48ul) /\
  Seq.index (S.uint64_to_be_bytes w) 2 == FStar.Int.Cast.uint64_to_uint8 (U64.shift_right w 40ul) /\
  Seq.index (S.uint64_to_be_bytes w) 3 == FStar.Int.Cast.uint64_to_uint8 (U64.shift_right w 32ul) /\
  Seq.index (S.uint64_to_be_bytes w) 4 == FStar.Int.Cast.uint64_to_uint8 (U64.shift_right w 24ul) /\
  Seq.index (S.uint64_to_be_bytes w) 5 == FStar.Int.Cast.uint64_to_uint8 (U64.shift_right w 16ul) /\
  Seq.index (S.uint64_to_be_bytes w) 6 == FStar.Int.Cast.uint64_to_uint8 (U64.shift_right w 8ul) /\
  Seq.index (S.uint64_to_be_bytes w) 7 == FStar.Int.Cast.uint64_to_uint8 w)
let be64_index w =
  let l : list U8.t = [
    FStar.Int.Cast.uint64_to_uint8 (U64.shift_right w 56ul);
    FStar.Int.Cast.uint64_to_uint8 (U64.shift_right w 48ul);
    FStar.Int.Cast.uint64_to_uint8 (U64.shift_right w 40ul);
    FStar.Int.Cast.uint64_to_uint8 (U64.shift_right w 32ul);
    FStar.Int.Cast.uint64_to_uint8 (U64.shift_right w 24ul);
    FStar.Int.Cast.uint64_to_uint8 (U64.shift_right w 16ul);
    FStar.Int.Cast.uint64_to_uint8 (U64.shift_right w 8ul);
    FStar.Int.Cast.uint64_to_uint8 w ] in
  assert_norm (List.Tot.length l = 8);
  assert (S.uint64_to_be_bytes w == Seq.seq_of_list l);
  FStar.Seq.Properties.lemma_seq_of_list_index l 0;
  FStar.Seq.Properties.lemma_seq_of_list_index l 1;
  FStar.Seq.Properties.lemma_seq_of_list_index l 2;
  FStar.Seq.Properties.lemma_seq_of_list_index l 3;
  FStar.Seq.Properties.lemma_seq_of_list_index l 4;
  FStar.Seq.Properties.lemma_seq_of_list_index l 5;
  FStar.Seq.Properties.lemma_seq_of_list_index l 6;
  FStar.Seq.Properties.lemma_seq_of_list_index l 7
#pop-options

(** Byte [4 i + k] of the digest is byte [k] of word [i], big-endian. *)
#push-options "--z3rlimit 400"
val hash_to_bytes_index : hs:S.hash_state -> i:nat{i < 8} -> k:nat{k < 4}
  -> Lemma (Seq.index (S.hash_to_bytes hs) (4 * i + k) ==
            Seq.index (S.uint32_to_be_bytes (Seq.index hs i)) k)
let hash_to_bytes_index hs i k =
  assert (i = 0 \/ i = 1 \/ i = 2 \/ i = 3 \/ i = 4 \/ i = 5 \/ i = 6 \/ i = 7)
#pop-options
