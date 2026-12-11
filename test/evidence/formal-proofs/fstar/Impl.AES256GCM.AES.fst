(**
 * Impl.AES256GCM.AES -- portable constant-time AES-256 block cipher
 * (M36B.10, owner decision T09 option c).
 *
 * Byte convention (FIPS 197): the state is held as four 32-bit words, one
 * per AES column.  Word [c] holds column [c] of the state with row [r] in
 * byte [r] of the word, bytes counted from the most significant byte
 * ([Spec.UIntFacts.byte_k]) -- the packing of the key words in FIPS 197
 * Section 5.2 and of [Spec.AES256.add_round_key].  Every transform is a
 * fixed sequence of shifts, masks and exclusive-ors over the words and the
 * circuit S-box of [Impl.AES256GCM.Sbox]: no table indexed by secret data
 * and no branch on secret data.  MixColumns applies [xtime] to each byte of
 * the column once and combines the results exactly as the specification's
 * [S.mix_column] does; the key schedule is the specification's loop with
 * the circuit SubWord, RotWord and Rcon.
 *
 * The functions are pure.  The lemmas prove, for every key and input, that
 * each transform, the round loop, the key schedule and the whole cipher
 * agree with the pure specification [Spec.AES256];
 * [aes256_encrypt_block_ct_eq] is the top-level refinement.  Buffer-level
 * entry points live in [Impl.AES256GCM.Low].
 *
 * Proof discipline: the module is verified at fuel 0 (machine-integer
 * operations are opaque to Z3 and every byte extraction goes through the
 * explicit lemmas of Spec.UIntFacts).  Each transform is related to the
 * specification byte by byte ([to_seq_*]); the per-byte lemmas enumerate
 * the sixteen state positions with literal indices, at which the
 * specification's list-built sequences reduce by the normalizer
 * ([*_index]), and the branch facts carry the results to the symbolic
 * index by congruence (the pattern of [Spec.AES256.rcon_lit]).  Only the
 * two recursive loops (rounds, key schedule) need SMT fuel, each in its
 * own small region; the GF(2^8) products of MixColumns are definitional
 * in the specification ([Spec.AES256.gmul_2], [Spec.AES256.gmul_3]).
 *
 * Reference: FIPS 197 Sections 5.1-5.3.  Not yet independently reviewed
 * (ASSURANCE_PENDING).
 *)
module Impl.AES256GCM.AES

#set-options "--z3rlimit 400 --fuel 0 --ifuel 0"

open FStar.Seq
open FStar.UInt8
open FStar.UInt32
open FStar.Mul

module F  = Spec.UIntFacts
module S  = Spec.AES256
module SB = Impl.AES256GCM.Sbox

(** -------------------------------------------------------------------- **)
(** State as four column words                                            **)
(** -------------------------------------------------------------------- **)

type state4 = {
  w0 : UInt32.t;
  w1 : UInt32.t;
  w2 : UInt32.t;
  w3 : UInt32.t
}

(** Column [c]. *)
let col (st : state4) (c : nat{c < 4}) : UInt32.t =
  match c with
  | 0 -> st.w0
  | 1 -> st.w1
  | 2 -> st.w2
  | _ -> st.w3

(** Byte at row [r], column [c] (FIPS 197 state[r][c]): byte [r] of the
    column word, most significant byte first. *)
let byte_at (st : state4) (r : nat{r < 4}) (c : nat{c < 4}) : UInt8.t =
  F.byte_k (col st c) r

(** The state as the 16-byte column-major sequence of the specification:
    element [i] is row [i % 4], column [i / 4]. *)
let to_seq (st : state4) : S.aes_state =
  Seq.init 16 (fun i -> byte_at st (i % 4) (i / 4))

(** The state holding the bytes of a specification sequence. *)
let of_seq (s : S.aes_state) : state4 =
  { w0 = F.word_of_bytes (S.state_get s 0 0) (S.state_get s 1 0)
                        (S.state_get s 2 0) (S.state_get s 3 0);
    w1 = F.word_of_bytes (S.state_get s 0 1) (S.state_get s 1 1)
                        (S.state_get s 2 1) (S.state_get s 3 1);
    w2 = F.word_of_bytes (S.state_get s 0 2) (S.state_get s 1 2)
                        (S.state_get s 2 2) (S.state_get s 3 2);
    w3 = F.word_of_bytes (S.state_get s 0 3) (S.state_get s 1 3)
                        (S.state_get s 2 3) (S.state_get s 3 3) }

(** Element [i] of [to_seq st] is the byte at row [i % 4], column [i / 4]
    (the definitional equation of [Seq.init]). *)
val index_to_seq : st:state4 -> i:nat{i < 16}
  -> Lemma (Seq.index (to_seq st) i == byte_at st (i % 4) (i / 4))
let index_to_seq st i = ()

(** Extensionality: [to_seq st] is [s] when all sixteen bytes agree. *)
val to_seq_eq_intro : st:state4 -> s:S.aes_state
  -> h:(i:nat{i < 16} -> Lemma (byte_at st (i % 4) (i / 4) == Seq.index s i))
  -> Lemma (to_seq st == s)
let to_seq_eq_intro st s h =
  let aux (i : nat{i < 16}) : Lemma (Seq.index (to_seq st) i == Seq.index s i) =
    index_to_seq st i;
    h i
  in
  FStar.Classical.forall_intro aux;
  Seq.lemma_eq_intro (to_seq st) s

(** Every byte of [of_seq s] is the corresponding byte of [s]. *)
val byte_at_of_seq : s:S.aes_state -> r:nat{r < 4} -> c:nat{c < 4}
  -> Lemma (byte_at (of_seq s) r c == S.state_get s r c)
let byte_at_of_seq s r c =
  match c with
  | 0 -> F.word_of_bytes_byte (S.state_get s 0 0) (S.state_get s 1 0)
                              (S.state_get s 2 0) (S.state_get s 3 0) r
  | 1 -> F.word_of_bytes_byte (S.state_get s 0 1) (S.state_get s 1 1)
                              (S.state_get s 2 1) (S.state_get s 3 1) r
  | 2 -> F.word_of_bytes_byte (S.state_get s 0 2) (S.state_get s 1 2)
                              (S.state_get s 2 2) (S.state_get s 3 2) r
  | _ -> F.word_of_bytes_byte (S.state_get s 0 3) (S.state_get s 1 3)
                              (S.state_get s 2 3) (S.state_get s 3 3) r

(** [of_seq] is a section of [to_seq]. *)
val to_seq_of_seq : s:S.aes_state -> Lemma (to_seq (of_seq s) == s)
let to_seq_of_seq s =
  to_seq_eq_intro (of_seq s) s (fun i -> byte_at_of_seq s (i % 4) (i / 4))

(** Conversely the specification's [state_get] on [to_seq st] is the byte
    of the word state.  Literal indices only, so the [Seq.init] equation
    applies directly. *)
val state_get_to_seq : st:state4 -> j:nat{j < 4} -> c:nat{c < 4}
  -> Lemma (S.state_get (to_seq st) j c == byte_at st j c)
let state_get_to_seq st j c =
  match j, c with
  | 0, 0 -> () | 0, 1 -> () | 0, 2 -> () | 0, 3 -> ()
  | 1, 0 -> () | 1, 1 -> () | 1, 2 -> () | 1, 3 -> ()
  | 2, 0 -> () | 2, 1 -> () | 2, 2 -> () | 2, 3 -> ()
  | 3, 0 -> () | 3, 1 -> () | 3, 2 -> () | 3, 3 -> ()
  | _ -> ()

(** Element [r + 4*c] of [g (to_seq st)]: the byte at row [r], column
    [c] of the state that [g] produces from [st].  A named function, so
    that the type of the argument [h] of [to_seq_bytewise] carries no
    arithmetic of its own.  The products in every index are written
    [r + 4 * c]: in F* 2026.03 the operator [*] is the tuple operator
    [Prims.op_Star] unless [FStar.Mul] is opened, which rebinds it to
    [Prims.op_Multiply] (as in [Spec.AES256] and
    [Impl.AES256GCM.Sbox]).  Without that [open] F* reports Error 189
    ("Expected expression of type Type got expression 4 of type
    Prims.int") at the literal 4, in binders and signatures alike. *)
val byte_of : g:(S.aes_state -> S.aes_state) -> st:state4
  -> r:nat{r < 4} -> c:nat{c < 4} -> UInt8.t
let byte_of g st r c = Seq.index (g (to_seq st)) (r + 4 * c)

(** Byte-wise extensionality for a state transform: when the byte of
    [f st] at row [r], column [c] is element [r + 4*c] of [g (to_seq st)]
    for every position, the sequences are equal.  The sixteen literal
    cases of the pointwise proof apply [h] at literal (row, column), where
    [i % 4], [i / 4] and [r + 4*c] are computed by the normalizer, so the
    solver only chains two lemma statements per position. *)
val to_seq_bytewise : f:(state4 -> state4) -> g:(S.aes_state -> S.aes_state)
  -> h:(st:state4 -> r:nat{r < 4} -> c:nat{c < 4}
        -> Lemma (byte_at (f st) r c == byte_of g st r c))
  -> st:state4 -> Lemma (to_seq (f st) == g (to_seq st))
let to_seq_bytewise f g h st =
  let aux (i : nat{i < 16})
    : Lemma (Seq.index (to_seq (f st)) i == Seq.index (g (to_seq st)) i) =
    match i with
    | 0  -> index_to_seq (f st) 0;  h st 0 0
    | 1  -> index_to_seq (f st) 1;  h st 1 0
    | 2  -> index_to_seq (f st) 2;  h st 2 0
    | 3  -> index_to_seq (f st) 3;  h st 3 0
    | 4  -> index_to_seq (f st) 4;  h st 0 1
    | 5  -> index_to_seq (f st) 5;  h st 1 1
    | 6  -> index_to_seq (f st) 6;  h st 2 1
    | 7  -> index_to_seq (f st) 7;  h st 3 1
    | 8  -> index_to_seq (f st) 8;  h st 0 2
    | 9  -> index_to_seq (f st) 9;  h st 1 2
    | 10 -> index_to_seq (f st) 10; h st 2 2
    | 11 -> index_to_seq (f st) 11; h st 3 2
    | 12 -> index_to_seq (f st) 12; h st 0 3
    | 13 -> index_to_seq (f st) 13; h st 1 3
    | 14 -> index_to_seq (f st) 14; h st 2 3
    | 15 -> index_to_seq (f st) 15; h st 3 3
    | _  -> ()
  in
  FStar.Classical.forall_intro aux;
  Seq.lemma_eq_intro (to_seq (f st)) (g (to_seq st))

(** -------------------------------------------------------------------- **)
(** SubBytes                                                              **)
(** -------------------------------------------------------------------- **)

(** The S-box on every byte of every column word. *)
let sub_bytes_ct (st : state4) : state4 =
  { w0 = SB.sub_word_ct st.w0;
    w1 = SB.sub_word_ct st.w1;
    w2 = SB.sub_word_ct st.w2;
    w3 = SB.sub_word_ct st.w3 }

val sub_bytes_ct_col : st:state4 -> c:nat{c < 4}
  -> Lemma (col (sub_bytes_ct st) c == SB.sub_word_ct (col st c))
let sub_bytes_ct_col st c =
  match c with
  | 0 -> () | 1 -> () | 2 -> () | _ -> ()

(** The byte at (r, c) of SubBytes is the S-box of the byte at (r, c). *)
val sub_bytes_ct_byte : st:state4 -> r:nat{r < 4} -> c:nat{c < 4}
  -> Lemma (byte_at (sub_bytes_ct st) r c == S.sub_byte (byte_at st r c))
let sub_bytes_ct_byte st r c =
  sub_bytes_ct_col st c;
  SB.sub_word_ct_byte (col st c) r;
  SB.sbox_ct_correct (F.byte_k (col st c) r)

(** The specification's SubBytes at index [j] is the S-box of element [j]
    of its input (the definitional equation of [Seq.init]). *)
val sub_bytes_index : s:S.aes_state -> j:nat{j < 16}
  -> Lemma (Seq.index (S.sub_bytes s) j == S.sub_byte (Seq.index s j))
let sub_bytes_index s j =
  Seq.init_index_ 16 (fun i -> S.sub_byte (Seq.index s i)) j

(** The byte at (r, c) of SubBytes is element [r + 4*c] of the
    specification's SubBytes of [to_seq st]. *)
val sub_bytes_ct_byte_at : st:state4 -> r:nat{r < 4} -> c:nat{c < 4}
  -> Lemma (byte_at (sub_bytes_ct st) r c ==
              Seq.index (S.sub_bytes (to_seq st)) (r + 4 * c))
let sub_bytes_ct_byte_at st r c =
  sub_bytes_ct_byte st r c;
  sub_bytes_index (to_seq st) (r + 4 * c);
  state_get_to_seq st r c

val to_seq_sub_bytes : st:state4
  -> Lemma (to_seq (sub_bytes_ct st) == S.sub_bytes (to_seq st))
let to_seq_sub_bytes st =
  to_seq_bytewise sub_bytes_ct S.sub_bytes sub_bytes_ct_byte_at st

(** -------------------------------------------------------------------- **)
(** ShiftRows                                                             **)
(** -------------------------------------------------------------------- **)

(** Assemble a word from one byte of each of four words: byte 0 of [a],
    byte 1 of [b], byte 2 of [c] and byte 3 of [d]. *)
let blend (a b c d : UInt32.t) : UInt32.t =
  F.word_of_bytes (F.byte_k a 0) (F.byte_k b 1) (F.byte_k c 2) (F.byte_k d 3)

val blend_byte : a:UInt32.t -> b:UInt32.t -> c:UInt32.t -> d:UInt32.t -> k:nat{k < 4}
  -> Lemma (F.byte_k (blend a b c d) k ==
              (if k = 0 then F.byte_k a 0 else
               if k = 1 then F.byte_k b 1 else
               if k = 2 then F.byte_k c 2 else F.byte_k d 3))
let blend_byte a b c d k =
  F.word_of_bytes_byte (F.byte_k a 0) (F.byte_k b 1) (F.byte_k c 2) (F.byte_k d 3) k

(** Row [r] of output column [c] takes its byte from row [r] of input
    column [(c + r) mod 4]. *)
let shift_rows_ct (st : state4) : state4 =
  { w0 = blend st.w0 st.w1 st.w2 st.w3;
    w1 = blend st.w1 st.w2 st.w3 st.w0;
    w2 = blend st.w2 st.w3 st.w0 st.w1;
    w3 = blend st.w3 st.w0 st.w1 st.w2 }

val shift_rows_ct_byte : st:state4 -> r:nat{r < 4} -> c:nat{c < 4}
  -> Lemma (byte_at (shift_rows_ct st) r c == byte_at st r ((c + r) % 4))
let shift_rows_ct_byte st r c =
  match r, c with
  | 0, 0 -> blend_byte st.w0 st.w1 st.w2 st.w3 0
  | 1, 0 -> blend_byte st.w0 st.w1 st.w2 st.w3 1
  | 2, 0 -> blend_byte st.w0 st.w1 st.w2 st.w3 2
  | 3, 0 -> blend_byte st.w0 st.w1 st.w2 st.w3 3
  | 0, 1 -> blend_byte st.w1 st.w2 st.w3 st.w0 0
  | 1, 1 -> blend_byte st.w1 st.w2 st.w3 st.w0 1
  | 2, 1 -> blend_byte st.w1 st.w2 st.w3 st.w0 2
  | 3, 1 -> blend_byte st.w1 st.w2 st.w3 st.w0 3
  | 0, 2 -> blend_byte st.w2 st.w3 st.w0 st.w1 0
  | 1, 2 -> blend_byte st.w2 st.w3 st.w0 st.w1 1
  | 2, 2 -> blend_byte st.w2 st.w3 st.w0 st.w1 2
  | 3, 2 -> blend_byte st.w2 st.w3 st.w0 st.w1 3
  | 0, 3 -> blend_byte st.w3 st.w0 st.w1 st.w2 0
  | 1, 3 -> blend_byte st.w3 st.w0 st.w1 st.w2 1
  | 2, 3 -> blend_byte st.w3 st.w0 st.w1 st.w2 2
  | 3, 3 -> blend_byte st.w3 st.w0 st.w1 st.w2 3
  | _ -> ()

(** The specification's [shift_rows] at index [r + 4*c] is the byte at row
    [r], column [(c + r) mod 4].  Each branch evaluates the list-built
    sequence at a literal index (normalizer); the branch fact carries the
    result to the symbolic indices. *)
val shift_rows_index : s:S.aes_state -> r:nat{r < 4} -> c:nat{c < 4}
  -> Lemma (Seq.index (S.shift_rows s) (r + 4 * c) == S.state_get s r ((c + r) % 4))
let shift_rows_index s r c =
  match r, c with
  | 0, 0 -> assert_norm (Seq.index (S.shift_rows s) 0  == S.state_get s 0 0)
  | 1, 0 -> assert_norm (Seq.index (S.shift_rows s) 1  == S.state_get s 1 1)
  | 2, 0 -> assert_norm (Seq.index (S.shift_rows s) 2  == S.state_get s 2 2)
  | 3, 0 -> assert_norm (Seq.index (S.shift_rows s) 3  == S.state_get s 3 3)
  | 0, 1 -> assert_norm (Seq.index (S.shift_rows s) 4  == S.state_get s 0 1)
  | 1, 1 -> assert_norm (Seq.index (S.shift_rows s) 5  == S.state_get s 1 2)
  | 2, 1 -> assert_norm (Seq.index (S.shift_rows s) 6  == S.state_get s 2 3)
  | 3, 1 -> assert_norm (Seq.index (S.shift_rows s) 7  == S.state_get s 3 0)
  | 0, 2 -> assert_norm (Seq.index (S.shift_rows s) 8  == S.state_get s 0 2)
  | 1, 2 -> assert_norm (Seq.index (S.shift_rows s) 9  == S.state_get s 1 3)
  | 2, 2 -> assert_norm (Seq.index (S.shift_rows s) 10 == S.state_get s 2 0)
  | 3, 2 -> assert_norm (Seq.index (S.shift_rows s) 11 == S.state_get s 3 1)
  | 0, 3 -> assert_norm (Seq.index (S.shift_rows s) 12 == S.state_get s 0 3)
  | 1, 3 -> assert_norm (Seq.index (S.shift_rows s) 13 == S.state_get s 1 0)
  | 2, 3 -> assert_norm (Seq.index (S.shift_rows s) 14 == S.state_get s 2 1)
  | 3, 3 -> assert_norm (Seq.index (S.shift_rows s) 15 == S.state_get s 3 2)
  | _ -> ()

val shift_rows_ct_byte_at : st:state4 -> r:nat{r < 4} -> c:nat{c < 4}
  -> Lemma (byte_at (shift_rows_ct st) r c ==
              Seq.index (S.shift_rows (to_seq st)) (r + 4 * c))
let shift_rows_ct_byte_at st r c =
  shift_rows_ct_byte st r c;
  shift_rows_index (to_seq st) r c;
  state_get_to_seq st r ((c + r) % 4)

val to_seq_shift_rows : st:state4
  -> Lemma (to_seq (shift_rows_ct st) == S.shift_rows (to_seq st))
let to_seq_shift_rows st =
  to_seq_bytewise shift_rows_ct S.shift_rows shift_rows_ct_byte_at st

(** -------------------------------------------------------------------- **)
(** MixColumns                                                            **)
(** -------------------------------------------------------------------- **)

(** Mix one column word.  With [s0 s1 s2 s3] the rows 0..3 of the column,
    [x_j = xtime(s_j)], and FIPS 197 Section 5.1.3's [2*x = xtime(x)],
    [3*x = xtime(x) xor x], the mixed rows are
      2*s0 ^ 3*s1 ^ s2 ^ s3
      s0 ^ 2*s1 ^ 3*s2 ^ s3
      s0 ^ s1 ^ 2*s2 ^ 3*s3
      3*s0 ^ s1 ^ s2 ^ 2*s3
    associated exactly as in the specification's [S.mix_column]. *)
let mix_column_ct (w : UInt32.t) : UInt32.t =
  let s0 = F.byte_k w 0 in
  let s1 = F.byte_k w 1 in
  let s2 = F.byte_k w 2 in
  let s3 = F.byte_k w 3 in
  let x0 = SB.xtime_ct s0 in
  let x1 = SB.xtime_ct s1 in
  let x2 = SB.xtime_ct s2 in
  let x3 = SB.xtime_ct s3 in
  F.word_of_bytes
    (UInt8.logxor (UInt8.logxor x0 (UInt8.logxor x1 s1)) (UInt8.logxor s2 s3))
    (UInt8.logxor (UInt8.logxor s0 x1) (UInt8.logxor (UInt8.logxor x2 s2) s3))
    (UInt8.logxor (UInt8.logxor s0 s1) (UInt8.logxor x2 (UInt8.logxor x3 s3)))
    (UInt8.logxor (UInt8.logxor (UInt8.logxor x0 s0) s1) (UInt8.logxor s2 x3))

(** Row [r] of a column mixed by the specification. *)
let mix_row_spec (r : nat{r < 4})
  (t : UInt8.t & UInt8.t & UInt8.t & UInt8.t) : UInt8.t =
  match r with
  | 0 -> t._1
  | 1 -> t._2
  | 2 -> t._3
  | _ -> t._4

(** Byte [r] of [mix_column_ct w] is row [r] of the specification's
    [mix_column] on the bytes of [w]. *)
val mix_column_ct_row : w:UInt32.t -> r:nat{r < 4}
  -> Lemma (F.byte_k (mix_column_ct w) r ==
              mix_row_spec r (S.mix_column (F.byte_k w 0) (F.byte_k w 1)
                                        (F.byte_k w 2) (F.byte_k w 3)))
let mix_column_ct_row w r =
  let s0 = F.byte_k w 0 in
  let s1 = F.byte_k w 1 in
  let s2 = F.byte_k w 2 in
  let s3 = F.byte_k w 3 in
  let x0 = SB.xtime_ct s0 in
  let x1 = SB.xtime_ct s1 in
  let x2 = SB.xtime_ct s2 in
  let x3 = SB.xtime_ct s3 in
  F.word_of_bytes_byte
    (UInt8.logxor (UInt8.logxor x0 (UInt8.logxor x1 s1)) (UInt8.logxor s2 s3))
    (UInt8.logxor (UInt8.logxor s0 x1) (UInt8.logxor (UInt8.logxor x2 s2) s3))
    (UInt8.logxor (UInt8.logxor s0 s1) (UInt8.logxor x2 (UInt8.logxor x3 s3)))
    (UInt8.logxor (UInt8.logxor (UInt8.logxor x0 s0) s1) (UInt8.logxor s2 x3)) r;
  SB.xtime_ct_eq s0;
  SB.xtime_ct_eq s1;
  SB.xtime_ct_eq s2;
  SB.xtime_ct_eq s3;
  (* the products of the specification are [xtime] (S.gmul_2, S.gmul_3) *)
  S.gmul_2 s0; S.gmul_3 s0;
  S.gmul_2 s1; S.gmul_3 s1;
  S.gmul_2 s2; S.gmul_3 s2;
  S.gmul_2 s3; S.gmul_3 s3

let mix_columns_ct (st : state4) : state4 =
  { w0 = mix_column_ct st.w0;
    w1 = mix_column_ct st.w1;
    w2 = mix_column_ct st.w2;
    w3 = mix_column_ct st.w3 }

val mix_columns_ct_col : st:state4 -> c:nat{c < 4}
  -> Lemma (col (mix_columns_ct st) c == mix_column_ct (col st c))
let mix_columns_ct_col st c =
  match c with
  | 0 -> () | 1 -> () | 2 -> () | _ -> ()

(** The specification's [mix_columns] at index [r + 4*c] is row [r] of the
    specification's [mix_column] on column [c].  Each branch evaluates the
    list-built sequence at a literal index (normalizer); the branch fact
    carries the result to the symbolic indices. *)
val mix_columns_index : s:S.aes_state -> r:nat{r < 4} -> c:nat{c < 4}
  -> Lemma (Seq.index (S.mix_columns s) (r + 4 * c) ==
              mix_row_spec r (S.mix_column (S.state_get s 0 c) (S.state_get s 1 c)
                                        (S.state_get s 2 c) (S.state_get s 3 c)))
let mix_columns_index s r c =
  let c0 = S.mix_column (S.state_get s 0 0) (S.state_get s 1 0)
                        (S.state_get s 2 0) (S.state_get s 3 0) in
  let c1 = S.mix_column (S.state_get s 0 1) (S.state_get s 1 1)
                        (S.state_get s 2 1) (S.state_get s 3 1) in
  let c2 = S.mix_column (S.state_get s 0 2) (S.state_get s 1 2)
                        (S.state_get s 2 2) (S.state_get s 3 2) in
  let c3 = S.mix_column (S.state_get s 0 3) (S.state_get s 1 3)
                        (S.state_get s 2 3) (S.state_get s 3 3) in
  match r, c with
  | 0, 0 -> assert_norm (Seq.index (S.mix_columns s) 0  == mix_row_spec 0 c0)
  | 1, 0 -> assert_norm (Seq.index (S.mix_columns s) 1  == mix_row_spec 1 c0)
  | 2, 0 -> assert_norm (Seq.index (S.mix_columns s) 2  == mix_row_spec 2 c0)
  | 3, 0 -> assert_norm (Seq.index (S.mix_columns s) 3  == mix_row_spec 3 c0)
  | 0, 1 -> assert_norm (Seq.index (S.mix_columns s) 4  == mix_row_spec 0 c1)
  | 1, 1 -> assert_norm (Seq.index (S.mix_columns s) 5  == mix_row_spec 1 c1)
  | 2, 1 -> assert_norm (Seq.index (S.mix_columns s) 6  == mix_row_spec 2 c1)
  | 3, 1 -> assert_norm (Seq.index (S.mix_columns s) 7  == mix_row_spec 3 c1)
  | 0, 2 -> assert_norm (Seq.index (S.mix_columns s) 8  == mix_row_spec 0 c2)
  | 1, 2 -> assert_norm (Seq.index (S.mix_columns s) 9  == mix_row_spec 1 c2)
  | 2, 2 -> assert_norm (Seq.index (S.mix_columns s) 10 == mix_row_spec 2 c2)
  | 3, 2 -> assert_norm (Seq.index (S.mix_columns s) 11 == mix_row_spec 3 c2)
  | 0, 3 -> assert_norm (Seq.index (S.mix_columns s) 12 == mix_row_spec 0 c3)
  | 1, 3 -> assert_norm (Seq.index (S.mix_columns s) 13 == mix_row_spec 1 c3)
  | 2, 3 -> assert_norm (Seq.index (S.mix_columns s) 14 == mix_row_spec 2 c3)
  | 3, 3 -> assert_norm (Seq.index (S.mix_columns s) 15 == mix_row_spec 3 c3)
  | _ -> ()

val mix_columns_ct_byte_at : st:state4 -> r:nat{r < 4} -> c:nat{c < 4}
  -> Lemma (byte_at (mix_columns_ct st) r c ==
              Seq.index (S.mix_columns (to_seq st)) (r + 4 * c))
let mix_columns_ct_byte_at st r c =
  mix_columns_ct_col st c;
  mix_column_ct_row (col st c) r;
  mix_columns_index (to_seq st) r c;
  state_get_to_seq st 0 c;
  state_get_to_seq st 1 c;
  state_get_to_seq st 2 c;
  state_get_to_seq st 3 c

val to_seq_mix_columns : st:state4
  -> Lemma (to_seq (mix_columns_ct st) == S.mix_columns (to_seq st))
let to_seq_mix_columns st =
  to_seq_bytewise mix_columns_ct S.mix_columns mix_columns_ct_byte_at st

(** -------------------------------------------------------------------- **)
(** AddRoundKey                                                           **)
(** -------------------------------------------------------------------- **)

(** Round key words [4*round .. 4*round+3] XORed into the column words. *)
let add_round_key_ct (ks : S.key_schedule) (round : nat{round <= S.nr})
                     (st : state4) : state4 =
  { w0 = UInt32.logxor st.w0 (Seq.index ks (4 * round));
    w1 = UInt32.logxor st.w1 (Seq.index ks (4 * round + 1));
    w2 = UInt32.logxor st.w2 (Seq.index ks (4 * round + 2));
    w3 = UInt32.logxor st.w3 (Seq.index ks (4 * round + 3)) }

val add_round_key_ct_col : ks:S.key_schedule -> round:nat{round <= S.nr} -> st:state4
  -> c:nat{c < 4}
  -> Lemma (col (add_round_key_ct ks round st) c ==
              UInt32.logxor (col st c) (Seq.index ks (4 * round + c)))
let add_round_key_ct_col ks round st c =
  match c with
  | 0 -> () | 1 -> () | 2 -> () | _ -> ()

(** The byte at (r, c) of AddRoundKey is the byte of the state XORed with
    byte [r] of the round key word [4*round + c]. *)
val add_round_key_ct_byte : ks:S.key_schedule -> round:nat{round <= S.nr} -> st:state4
  -> r:nat{r < 4} -> c:nat{c < 4}
  -> Lemma (byte_at (add_round_key_ct ks round st) r c ==
              UInt8.logxor (byte_at st r c) (F.byte_k (Seq.index ks (4 * round + c)) r))
let add_round_key_ct_byte ks round st r c =
  add_round_key_ct_col ks round st c;
  F.byte_k_logxor (col st c) (Seq.index ks (4 * round + c)) r

(** The specification's [add_round_key] at index [r + 4*c]: its [k_byte]
    is definitionally [F.byte_k] of the round key word.  Literal indices
    only, so the [Seq.init] equation applies directly. *)
val add_round_key_index : ks:S.key_schedule -> round:nat{round <= S.nr} -> s:S.aes_state
  -> r:nat{r < 4} -> c:nat{c < 4}
  -> Lemma (Seq.index (S.add_round_key ks round s) (r + 4 * c) ==
              UInt8.logxor (S.state_get s r c)
                (F.byte_k (Seq.index ks (4 * round + c)) r))
let add_round_key_index ks round s r c =
  match r, c with
  | 0, 0 -> () | 0, 1 -> () | 0, 2 -> () | 0, 3 -> ()
  | 1, 0 -> () | 1, 1 -> () | 1, 2 -> () | 1, 3 -> ()
  | 2, 0 -> () | 2, 1 -> () | 2, 2 -> () | 2, 3 -> ()
  | 3, 0 -> () | 3, 1 -> () | 3, 2 -> () | 3, 3 -> ()
  | _ -> ()

val add_round_key_ct_byte_at : ks:S.key_schedule -> round:nat{round <= S.nr} -> st:state4
  -> r:nat{r < 4} -> c:nat{c < 4}
  -> Lemma (byte_at (add_round_key_ct ks round st) r c ==
              Seq.index (S.add_round_key ks round (to_seq st)) (r + 4 * c))
let add_round_key_ct_byte_at ks round st r c =
  add_round_key_ct_byte ks round st r c;
  add_round_key_index ks round (to_seq st) r c;
  state_get_to_seq st r c

val to_seq_add_round_key : ks:S.key_schedule -> round:nat{round <= S.nr} -> st:state4
  -> Lemma (to_seq (add_round_key_ct ks round st) == S.add_round_key ks round (to_seq st))
let to_seq_add_round_key ks round st =
  (* [ks] and [round] are given here: the per-byte lemma has them as
     leading arguments, while [to_seq_bytewise] expects a proof over
     [st], [r] and [c] only. *)
  to_seq_bytewise (add_round_key_ct ks round) (S.add_round_key ks round)
    (add_round_key_ct_byte_at ks round) st

(** -------------------------------------------------------------------- **)
(** Rounds and cipher                                                     **)
(** -------------------------------------------------------------------- **)

(** FIPS 197 Section 5.1 round: SubBytes, ShiftRows, MixColumns, AddRoundKey. *)
let cipher_round_ct (ks : S.key_schedule) (round : nat{1 <= round /\ round < S.nr})
                    (st : state4) : state4 =
  add_round_key_ct ks round (mix_columns_ct (shift_rows_ct (sub_bytes_ct st)))

val to_seq_cipher_round : ks:S.key_schedule -> round:nat{1 <= round /\ round < S.nr} -> st:state4
  -> Lemma (to_seq (cipher_round_ct ks round st) == S.cipher_round ks round (to_seq st))
let to_seq_cipher_round ks round st =
  to_seq_sub_bytes st;
  to_seq_shift_rows (sub_bytes_ct st);
  to_seq_mix_columns (shift_rows_ct (sub_bytes_ct st));
  to_seq_add_round_key ks round (mix_columns_ct (shift_rows_ct (sub_bytes_ct st)))

(** Rounds [r .. nr-1].  The recursion needs one SMT unfolding per step,
    so the loop and its proof live in a fuel-2 region. *)
#push-options "--fuel 2 --ifuel 0"
val cipher_rounds_ct : ks:S.key_schedule -> st:state4 -> r:nat{r >= 1}
  -> Tot state4 (decreases (S.nr - r))
let rec cipher_rounds_ct ks st r =
  if r >= S.nr then
    st
  else
    cipher_rounds_ct ks (cipher_round_ct ks r st) (r + 1)

val cipher_rounds_ct_to_seq : ks:S.key_schedule -> st:state4 -> r:nat{r >= 1}
  -> Lemma (ensures to_seq (cipher_rounds_ct ks st r) == S.cipher_rounds ks (to_seq st) r)
           (decreases (S.nr - r))
let rec cipher_rounds_ct_to_seq ks st r =
  if r >= S.nr then
    ()
  else
    (* The step as named equations: each loop unfolds once, as a query of
       its own; the induction hypothesis and [to_seq_cipher_round] then
       close the goal by congruence. *)
    let st' = cipher_round_ct ks r st in
    let s'  = S.cipher_round ks r (to_seq st) in
    assert (to_seq (cipher_rounds_ct ks st r)
            == to_seq (cipher_rounds_ct ks st' (r + 1)));
    assert (S.cipher_rounds ks (to_seq st) r == S.cipher_rounds ks s' (r + 1));
    to_seq_cipher_round ks r st;
    cipher_rounds_ct_to_seq ks st' (r + 1)
#pop-options

(** FIPS 197 Section 5.1 Cipher. *)
let cipher_ct (ks : S.key_schedule) (st : state4) : state4 =
  let s0 = add_round_key_ct ks 0 st in
  let s_mid = cipher_rounds_ct ks s0 1 in
  add_round_key_ct ks S.nr (shift_rows_ct (sub_bytes_ct s_mid))

(** [cipher_ct] computes the specification's cipher. *)
val cipher_ct_to_seq : ks:S.key_schedule -> st:state4
  -> Lemma (to_seq (cipher_ct ks st) == S.cipher ks (to_seq st))
let cipher_ct_to_seq ks st =
  let s0 = add_round_key_ct ks 0 st in
  let s_mid = cipher_rounds_ct ks s0 1 in
  to_seq_add_round_key ks 0 st;
  cipher_rounds_ct_to_seq ks s0 1;
  to_seq_sub_bytes s_mid;
  to_seq_shift_rows (sub_bytes_ct s_mid);
  to_seq_add_round_key ks S.nr (shift_rows_ct (sub_bytes_ct s_mid))

(** AES-256 block encryption on bytes (specification-level view used by the
    buffer-level entry point in [Impl.AES256GCM.Low]). *)
let aes256_encrypt_block_ct (key : seq UInt8.t{Seq.length key = S.key_size})
                                 (pt : S.aes_state) : S.aes_state =
  to_seq (cipher_ct (S.aes_expand_key key) (of_seq pt))

(** Top-level refinement: the constant-time cipher is [Spec.AES256.aes_encrypt]. *)
val aes256_encrypt_block_ct_eq : key:seq UInt8.t{Seq.length key = S.key_size}
  -> pt:S.aes_state
  -> Lemma (aes256_encrypt_block_ct key pt == S.aes_encrypt key pt)
let aes256_encrypt_block_ct_eq key pt =
  to_seq_of_seq pt;
  cipher_ct_to_seq (S.aes_expand_key key) (of_seq pt)

(** -------------------------------------------------------------------- **)
(** Key expansion                                                         **)
(** -------------------------------------------------------------------- **)

(** Big-endian load of the word at byte offset [i]: the specification's
    [be_bytes_to_uint32] is the word of the four bytes. *)
val byte_k_be : s:seq UInt8.t -> i:nat{i + 4 <= Seq.length s} -> r:nat{r < 4}
  -> Lemma (F.byte_k (S.be_bytes_to_uint32 s i) r == Seq.index s (i + r))
let byte_k_be s i r =
  let b0 = FStar.Int.Cast.uint8_to_uint32 (Seq.index s i) in
  let b1 = FStar.Int.Cast.uint8_to_uint32 (Seq.index s (i + 1)) in
  let b2 = FStar.Int.Cast.uint8_to_uint32 (Seq.index s (i + 2)) in
  let b3 = FStar.Int.Cast.uint8_to_uint32 (Seq.index s (i + 3)) in
  F.byte_k_logor (UInt32.logor (UInt32.shift_left b0 24ul) (UInt32.shift_left b1 16ul))
                 (UInt32.logor (UInt32.shift_left b2 8ul) b3) r;
  F.byte_k_logor (UInt32.shift_left b0 24ul) (UInt32.shift_left b1 16ul) r;
  F.byte_k_logor (UInt32.shift_left b2 8ul) b3 r;
  F.byte_k_sl (Seq.index s i) 3 r;
  F.byte_k_sl (Seq.index s (i + 1)) 2 r;
  F.byte_k_sl (Seq.index s (i + 2)) 1 r;
  F.byte_k_widen (Seq.index s (i + 3)) r;
  (* Each byte lands in its own position and the other three are zero; an
     [logor] with zero is the identity. *)
  (match r with
   | 0 -> (F.v_logor_0 (Seq.index s i); F.v_logor_0 0uy)
   | 1 -> (F.v_logor_comm 0uy (Seq.index s (i + 1));
           F.v_logor_0 (Seq.index s (i + 1)); F.v_logor_0 0uy)
   | 2 -> (F.v_logor_comm 0uy (Seq.index s (i + 2));
           F.v_logor_0 (Seq.index s (i + 2)); F.v_logor_0 0uy)
   | _ -> (F.v_logor_comm 0uy (Seq.index s (i + 3));
           F.v_logor_0 (Seq.index s (i + 3)); F.v_logor_comm 0uy 0uy; F.v_logor_0 0uy))

val word_of_bytes_be : s:seq UInt8.t -> i:nat{i + 4 <= Seq.length s}
  -> Lemma (F.word_of_bytes (Seq.index s i) (Seq.index s (i + 1))
                             (Seq.index s (i + 2)) (Seq.index s (i + 3))
              == S.be_bytes_to_uint32 s i)
let word_of_bytes_be s i =
  F.w32_eq_intro
    (F.word_of_bytes (Seq.index s i) (Seq.index s (i + 1))
                     (Seq.index s (i + 2)) (Seq.index s (i + 3)))
    (S.be_bytes_to_uint32 s i)
    (fun r ->
      F.word_of_bytes_byte (Seq.index s i) (Seq.index s (i + 1))
                           (Seq.index s (i + 2)) (Seq.index s (i + 3)) r;
      byte_k_be s i r)

(** One step of the key schedule: the specification's [expand_step] with
    the circuit SubWord, RotWord and Rcon. *)
let expand_step_ct (key : seq UInt8.t{Seq.length key = S.key_size})
                   (i   : nat{i < 4 * (S.nr + 1)})
                   (acc : seq UInt32.t{Seq.length acc = i})
  : UInt32.t =
  if i < S.nk then
    F.word_of_bytes (Seq.index key (4 * i)) (Seq.index key (4 * i + 1))
                    (Seq.index key (4 * i + 2)) (Seq.index key (4 * i + 3))
  else if i % S.nk = 0 then
    UInt32.logxor (Seq.index acc (i - S.nk))
      (UInt32.logxor (SB.sub_word_ct (SB.rot_word_ct (Seq.index acc (i - 1))))
                     (SB.rcon_ct (i / S.nk)))
  else if i % S.nk = 4 then
    UInt32.logxor (Seq.index acc (i - S.nk)) (SB.sub_word_ct (Seq.index acc (i - 1)))
  else
    UInt32.logxor (Seq.index acc (i - S.nk)) (Seq.index acc (i - 1))

val expand_step_ct_eq : key:seq UInt8.t{Seq.length key = S.key_size}
  -> i:nat{i < 4 * (S.nr + 1)} -> acc:(s:seq UInt32.t{Seq.length s = i})
  -> Lemma (expand_step_ct key i acc == S.expand_step key i acc)
let expand_step_ct_eq key i acc =
  if i < S.nk then
    word_of_bytes_be key (4 * i)
  else if i % S.nk = 0 then
    (SB.sub_word_ct_eq (SB.rot_word_ct (Seq.index acc (i - 1)));
     SB.rot_word_ct_eq (Seq.index acc (i - 1));
     SB.rcon_ct_eq (i / S.nk))
  else if i % S.nk = 4 then
    SB.sub_word_ct_eq (Seq.index acc (i - 1))
  else
    ()

(** The key-schedule loop: words [0 .. 59] appended one [expand_step_ct] at
    a time, from the [i]-word prefix [acc]. *)
#push-options "--fuel 2 --ifuel 0"
val aes_expand_ct : key:seq UInt8.t{Seq.length key = S.key_size}
  -> i:nat{i <= 4 * (S.nr + 1)}
  -> acc:(s:seq UInt32.t{Seq.length s = i})
  -> Tot (s:seq UInt32.t{Seq.length s = 4 * (S.nr + 1)})
         (decreases (4 * (S.nr + 1) - i))
let rec aes_expand_ct key i acc =
  if i = 4 * (S.nr + 1) then
    acc
  else
    aes_expand_ct key (i + 1) (Seq.snoc acc (expand_step_ct key i acc))

(** By induction on the remaining words: the circuit loop and the
    specification's loop produce the same schedule from any prefix. *)
val aes_expand_ct_eq : key:seq UInt8.t{Seq.length key = S.key_size}
  -> i:nat{i <= 4 * (S.nr + 1)} -> acc:(s:seq UInt32.t{Seq.length s = i})
  -> Lemma (ensures aes_expand_ct key i acc == S.aes_expand_build key i acc)
           (decreases (4 * (S.nr + 1) - i))
let rec aes_expand_ct_eq key i acc =
  if i = 4 * (S.nr + 1) then
    ()
  else
    (expand_step_ct_eq key i acc;
     aes_expand_ct_eq key (i + 1) (Seq.snoc acc (expand_step_ct key i acc)))
#pop-options

(** The circuit key expansion is the specification's key schedule. *)
val aes_expand_key_ct_eq : key:seq UInt8.t{Seq.length key = S.key_size}
  -> Lemma (aes_expand_ct key 0 Seq.empty == S.aes_expand_key key)
let aes_expand_key_ct_eq key = aes_expand_ct_eq key 0 Seq.empty

(** Block encryption with the circuit key schedule and cipher is
    [Spec.AES256.aes_encrypt]. *)
val aes256_encrypt_ct_eq : key:seq UInt8.t{Seq.length key = S.key_size} -> pt:S.aes_state
  -> Lemma (to_seq (cipher_ct (aes_expand_ct key 0 Seq.empty) (of_seq pt)) == S.aes_encrypt key pt)
let aes256_encrypt_ct_eq key pt =
  aes_expand_key_ct_eq key;
  to_seq_of_seq pt;
  cipher_ct_to_seq (aes_expand_ct key 0 Seq.empty) (of_seq pt)
