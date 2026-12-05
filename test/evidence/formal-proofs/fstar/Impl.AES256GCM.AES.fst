(**
 * Impl.AES256GCM.AES -- portable constant-time AES-256 block cipher
 * (M36B.10, owner decision T09 option c).
 *
 * The state is held as four 32-bit words, one per AES column; word [c] is
 * the big-endian packing of column [c], so FIPS 197 state[r][c] is byte
 * [3-r] (counting from the least significant) of word [c].  Every
 * transform is a fixed sequence of shifts, masks and exclusive-ors over the
 * words and the constant-time S-box: no table indexed by secret data and no
 * branch on secret data.
 *
 * The functions here are pure.  The lemmas prove, for every key and input,
 * that each transform and the whole cipher agree with the pure
 * specification [Spec.AES256]; [aes256_encrypt_block_ct_eq] is the
 * top-level refinement.  Buffer-level entry points live in
 * [Impl.AES256GCM.Low].
 *
 * Reference: FIPS 197 Sections 5.1-5.3.  Not yet independently reviewed
 * (ASSURANCE_PENDING).
 *)
module Impl.AES256GCM.AES

#set-options "--z3rlimit 2000 --fuel 16 --ifuel 16"

open FStar.Seq
open FStar.UInt8
open FStar.UInt32

module S = Spec.AES256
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

(** Byte at row [r], column [c] (FIPS 197 state[r][c]). *)
let byte_at (st : state4) (r : nat{r < 4}) (c : nat{c < 4}) : UInt8.t =
  SB.byte_k (col st c) (3 - r)

(** The state as the 16-byte column-major sequence of the specification. *)
Ghost let to_seq (st : state4) : S.aes_state =
  Seq.init 16 (fun i -> byte_at st (i % 4) (i / 4))

(** The state holding the bytes of a specification sequence. *)
Ghost let of_seq (s : S.aes_state) : state4 =
  { w0 = S.be_bytes_to_uint32 s 0;
    w1 = S.be_bytes_to_uint32 s 4;
    w2 = S.be_bytes_to_uint32 s 8;
    w3 = S.be_bytes_to_uint32 s 12 }

val index_to_seq : st:state4 -> i:nat{i < 16}
  -> Lemma (Seq.index (to_seq st) i == byte_at st (i % 4) (i / 4))
let index_to_seq st i =
  Seq.init_index_ 16 (fun i -> byte_at st (i % 4) (i / 4)) i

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
  Seq.lemma_init_len 16 (fun i -> byte_at st (i % 4) (i / 4));
  Seq.lemma_eq_intro (to_seq st) s

(** Every byte of [of_seq s] is the corresponding byte of [s]. *)
val byte_at_of_seq : s:S.aes_state -> r:nat{r < 4} -> c:nat{c < 4}
  -> Lemma (byte_at (of_seq s) r c == S.state_get s r c)
let byte_at_of_seq s r c =
  match r, c with
  | 0, 0 -> () | 0, 1 -> () | 0, 2 -> () | 0, 3 -> ()
  | 1, 0 -> () | 1, 1 -> () | 1, 2 -> () | 1, 3 -> ()
  | 2, 0 -> () | 2, 1 -> () | 2, 2 -> () | 2, 3 -> ()
  | 3, 0 -> () | 3, 1 -> () | 3, 2 -> () | _ -> ()

(** [of_seq] is a section of [to_seq]. *)
val to_seq_of_seq : s:S.aes_state -> Lemma (to_seq (of_seq s) == s)
let to_seq_of_seq s =
  to_seq_eq_intro (of_seq s) s (fun i -> byte_at_of_seq s (i % 4) (i / 4))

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

val sub_bytes_ct_byte : st:state4 -> r:nat{r < 4} -> c:nat{c < 4}
  -> Lemma (byte_at (sub_bytes_ct st) r c ==
            S.state_get (S.sub_bytes (to_seq st)) r c)
let sub_bytes_ct_byte st r c =
  index_to_seq st (r + 4 * c);
  Seq.init_index_ 16 (fun i -> S.sub_byte (Seq.index (to_seq st) i)) (r + 4 * c);
  SB.sbox_ct_correct (byte_at st r c);
  sub_bytes_ct_col st c;
  SB.sub_word_ct_byte (col st c) (3 - r)

val to_seq_sub_bytes : st:state4
  -> Lemma (to_seq (sub_bytes_ct st) == S.sub_bytes (to_seq st))
let to_seq_sub_bytes st =
  to_seq_eq_intro (sub_bytes_ct st) (S.sub_bytes (to_seq st))
    (fun i -> sub_bytes_ct_byte st (i % 4) (i / 4))

(** -------------------------------------------------------------------- **)
(** ShiftRows                                                             **)
(** -------------------------------------------------------------------- **)

(** Select one byte from each of four words: byte 3 of [a], byte 2 of [b],
    byte 1 of [c], byte 0 of [d]. *)
let blend (a b c d : UInt32.t) : UInt32.t =
  UInt32.logor (UInt32.logand a 0xff000000ul)
    (UInt32.logor (UInt32.logand b 0x00ff0000ul)
      (UInt32.logor (UInt32.logand c 0x0000ff00ul)
                    (UInt32.logand d 0x000000fful)))

(** Row [r] of the output takes its byte from column [(c + r) mod 4] of the
    input, for output column [c]. *)
let shift_rows_ct (st : state4) : state4 =
  { w0 = blend st.w0 st.w1 st.w2 st.w3;
    w1 = blend st.w1 st.w2 st.w3 st.w0;
    w2 = blend st.w2 st.w3 st.w0 st.w1;
    w3 = blend st.w3 st.w0 st.w1 st.w2 }

val to_seq_shift_rows : st:state4
  -> Lemma (to_seq (shift_rows_ct st) == S.shift_rows (to_seq st))
let to_seq_shift_rows st =
  let aux (i : nat{i < 16})
    : Lemma (byte_at (shift_rows_ct st) (i % 4) (i / 4) ==
             Seq.index (S.shift_rows (to_seq st)) i) =
    index_to_seq st i;
    match i with
    | 0 -> () | 1 -> () | 2 -> () | 3 -> ()
    | 4 -> () | 5 -> () | 6 -> () | 7 -> ()
    | 8 -> () | 9 -> () | 10 -> () | 11 -> ()
    | 12 -> () | 13 -> () | 14 -> () | _ -> ()
  in
  to_seq_eq_intro (shift_rows_ct st) (S.shift_rows (to_seq st)) aux

(** -------------------------------------------------------------------- **)
(** MixColumns                                                            **)
(** -------------------------------------------------------------------- **)

(** Mix one column word.  With [a b c d] the rows 0..3 of the column and
    [t = a xor b xor c xor d], the mixed rows are
      2a^3b^c^d = t^a^xtime(a^b)
      a^2b^3c^d = t^b^xtime(b^c)
      a^b^2c^3d = t^c^xtime(c^d)
      3a^b^c^2d = t^d^xtime(d^a)
    (see FIPS 197 Section 5.1.3; 3x = xtime(x) xor x, and
     xtime(a) xor a = a xor b xor c xor d xor t xor ... reduces as shown). *)
let mix_column_ct (w : UInt32.t) : UInt32.t =
  let a = SB.byte_k w 3 in
  let b = SB.byte_k w 2 in
  let c = SB.byte_k w 1 in
  let d = SB.byte_k w 0 in
  let t = UInt8.logxor (UInt8.logxor a b) (UInt8.logxor c d) in
  let r0 = UInt8.logxor t (UInt8.logxor a (SB.xtime_ct (UInt8.logxor a b))) in
  let r1 = UInt8.logxor t (UInt8.logxor b (SB.xtime_ct (UInt8.logxor b c))) in
  let r2 = UInt8.logxor t (UInt8.logxor c (SB.xtime_ct (UInt8.logxor c d))) in
  let r3 = UInt8.logxor t (UInt8.logxor d (SB.xtime_ct (UInt8.logxor d a))) in
  UInt32.logor (SB.put_byte_k r0 3)
    (UInt32.logor (SB.put_byte_k r1 2)
      (UInt32.logor (SB.put_byte_k r2 1) (SB.put_byte_k r3 0)))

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

(** The mixed byte at (r, c): the [r]-th component of [S.mix_column] applied
    to the four bytes of column [c] of [to_seq st].  The four [xtime_ct_eq]
    instances cover exactly the four [S.xtime] applications of the spec. *)
val mix_columns_ct_byte : st:state4 -> r:nat{r < 4} -> c:nat{c < 4}
  -> Lemma (byte_at (mix_columns_ct st) r c ==
            S.state_get (S.mix_columns (to_seq st)) r c)
let mix_columns_ct_byte st r c =
  let s = to_seq st in
  let k i = SB.byte_k (col st c) (3 - i) in
  let aux (i : nat{i < 16}) : Lemma (Seq.index s i == byte_at st (i % 4) (i / 4)) =
    index_to_seq st i
  in
  FStar.Classical.forall_intro aux;
  SB.xtime_ct_eq (UInt8.logxor (k 0) (k 1));
  SB.xtime_ct_eq (UInt8.logxor (k 1) (k 2));
  SB.xtime_ct_eq (UInt8.logxor (k 2) (k 3));
  SB.xtime_ct_eq (UInt8.logxor (k 3) (k 0));
  mix_columns_ct_col st c;
  Seq.lemma_seq_of_list_index (Seq.seq_to_list (S.mix_columns s)) (r + 4 * c);
  Seq.lemma_seq_to_seq_of_list (Seq.seq_to_list (S.mix_columns s));
  match r, c with
  | 0, 0 -> () | 0, 1 -> () | 0, 2 -> () | 0, 3 -> ()
  | 1, 0 -> () | 1, 1 -> () | 1, 2 -> () | 1, 3 -> ()
  | 2, 0 -> () | 2, 1 -> () | 2, 2 -> () | 2, 3 -> ()
  | 3, 0 -> () | 3, 1 -> () | 3, 2 -> () | _ -> ()

val to_seq_mix_columns : st:state4
  -> Lemma (to_seq (mix_columns_ct st) == S.mix_columns (to_seq st))
let to_seq_mix_columns st =
  to_seq_eq_intro (mix_columns_ct st) (S.mix_columns (to_seq st))
    (fun i -> mix_columns_ct_byte st (i % 4) (i / 4))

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

val add_round_key_ct_byte : ks:S.key_schedule -> round:nat{round <= S.nr} -> st:state4
  -> r:nat{r < 4} -> c:nat{c < 4}
  -> Lemma (byte_at (add_round_key_ct ks round st) r c ==
            S.state_get (S.add_round_key ks round (to_seq st)) r c)
let add_round_key_ct_byte ks round st r c =
  let s = to_seq st in
  let aux (i : nat{i < 16}) : Lemma (Seq.index s i == byte_at st (i % 4) (i / 4)) =
    index_to_seq st i
  in
  FStar.Classical.forall_intro aux;
  add_round_key_ct_col ks round st c;
  match r, c with
  | 0, 0 -> () | 0, 1 -> () | 0, 2 -> () | 0, 3 -> ()
  | 1, 0 -> () | 1, 1 -> () | 1, 2 -> () | 1, 3 -> ()
  | 2, 0 -> () | 2, 1 -> () | 2, 2 -> () | 2, 3 -> ()
  | 3, 0 -> () | 3, 1 -> () | 3, 2 -> () | _ -> ()

val to_seq_add_round_key : ks:S.key_schedule -> round:nat{round <= S.nr} -> st:state4
  -> Lemma (to_seq (add_round_key_ct ks round st) == S.add_round_key ks round (to_seq st))
let to_seq_add_round_key ks round st =
  to_seq_eq_intro (add_round_key_ct ks round st) (S.add_round_key ks round (to_seq st))
    (fun i -> add_round_key_ct_byte ks round st (i % 4) (i / 4))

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

(** Rounds [r .. nr-1]. *)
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
    to_seq_cipher_round ks r st;
    cipher_rounds_ct_to_seq ks (cipher_round_ct ks r st) (r + 1)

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
  to_seq_add_round_key ks 0 st;
  cipher_rounds_ct_to_seq ks s0 1;
  to_seq_sub_bytes (cipher_rounds_ct ks s0 1);
  to_seq_shift_rows (sub_bytes_ct (cipher_rounds_ct ks s0 1));
  to_seq_add_round_key ks S.nr (shift_rows_ct (sub_bytes_ct (cipher_rounds_ct ks s0 1)))

(** AES-256 block encryption on bytes (specification-level view used by the
    buffer-level entry point in [Impl.AES256GCM.Low]). *)
Ghost let aes256_encrypt_block_ct (key : seq UInt8.t{Seq.length key = S.key_size})
                                 (pt : S.aes_state) : S.aes_state =
  to_seq (cipher_ct (S.aes_expand_key key) (of_seq pt))

(** Top-level refinement: the constant-time cipher is [Spec.AES256.aes_encrypt]. *)
val aes256_encrypt_block_ct_eq : key:seq UInt8.t{Seq.length key = S.key_size}
  -> pt:S.aes_state
  -> Lemma (aes256_encrypt_block_ct key pt == S.aes_encrypt key pt)
let aes256_encrypt_block_ct_eq key pt =
  to_seq_of_seq pt;
  cipher_ct_to_seq (S.aes_expand_key key) (of_seq pt)
