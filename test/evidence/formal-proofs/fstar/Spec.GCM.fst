(**
 * Spec.GCM -- Pure functional specification of AES-256-GCM (SP 800-38D)
 *
 * Galois/Counter Mode authenticated encryption with associated data.
 * This module mirrors the Haskell implementation in
 * src/UmbraVox/Crypto/GCM.hs.
 *
 * Reference: NIST SP 800-38D -- Recommendation for Block Cipher Modes
 *            of Operation: Galois/Counter Mode (GCM) and GMAC
 *)
module Spec.GCM

#set-options "--z3rlimit 300 --fuel 4 --ifuel 2"

open FStar.Seq
open FStar.UInt8
open FStar.UInt64
open FStar.UInt32
open FStar.Mul
module U = FStar.UInt
module F = Spec.UIntFacts
module M = FStar.Math.Lemmas

(** -------------------------------------------------------------------- **)
(** Parameters                                                           **)
(** -------------------------------------------------------------------- **)

let block_size : nat = 16   (* 128-bit AES block *)
let key_size   : nat = 32   (* 256-bit key *)
let nonce_size : nat = 12   (* 96-bit nonce *)
let tag_size   : nat = 16   (* 128-bit authentication tag *)

(** -------------------------------------------------------------------- **)
(** Byte helpers                                                         **)
(** -------------------------------------------------------------------- **)

let xor_bytes (a b : seq UInt8.t{Seq.length a = Seq.length b})
    : (s:seq UInt8.t{Seq.length s = Seq.length a}) =
  Seq.init (Seq.length a) (fun i ->
    UInt8.logxor (Seq.index a i) (Seq.index b i))

let uint64_to_be_bytes (w : UInt64.t) : (s:seq UInt8.t{Seq.length s = 8}) =
  let l = [
    FStar.Int.Cast.uint64_to_uint8 (UInt64.shift_right w 56ul);
    FStar.Int.Cast.uint64_to_uint8 (UInt64.shift_right w 48ul);
    FStar.Int.Cast.uint64_to_uint8 (UInt64.shift_right w 40ul);
    FStar.Int.Cast.uint64_to_uint8 (UInt64.shift_right w 32ul);
    FStar.Int.Cast.uint64_to_uint8 (UInt64.shift_right w 24ul);
    FStar.Int.Cast.uint64_to_uint8 (UInt64.shift_right w 16ul);
    FStar.Int.Cast.uint64_to_uint8 (UInt64.shift_right w 8ul);
    FStar.Int.Cast.uint64_to_uint8 w
  ] in
  assert_norm (List.Tot.length l = 8);
  Seq.seq_of_list l

(** Pad a byte sequence to a multiple of 16 bytes with zero bytes *)
let pad_to_16 (bs : seq UInt8.t) : (s:seq UInt8.t{Seq.length s % 16 = 0}) =
  let r = Seq.length bs % 16 in
  if r = 0 then bs
  else Seq.append bs (Seq.create (16 - r) 0uy)

(** Lemma: pad_to_16 produces a sequence whose length is a multiple of 16.
    Z3 can close this from the refinement in the return type of pad_to_16. *)
val pad_to_16_length : bs:seq UInt8.t
    -> Lemma (Seq.length (pad_to_16 bs) % 16 = 0)
let pad_to_16_length bs = ()

(** Helper: appending two sequences whose lengths are both multiples of n
    yields a sequence whose length is also a multiple of n. *)
val append_mod_lemma : n:pos -> a:seq UInt8.t -> b:seq UInt8.t
    -> Lemma (requires Seq.length a % n = 0 /\ Seq.length b % n = 0)
             (ensures  (Seq.length (Seq.append a b)) % n = 0)
let append_mod_lemma n a b =
  (* Three named equations, so that the goal is linear arithmetic:
       len a        = n * (len a / n) + len a % n          (lemma_div_mod)
       len (a ++ b) = len a + len b                       (lemma_len_append)
       (len b + q * n) % n = len b % n,  q = len a / n    (lemma_mod_plus) *)
  Seq.lemma_len_append a b;
  M.lemma_div_mod (Seq.length a) n;
  M.lemma_mod_plus (Seq.length b) (Seq.length a / n) n

(** Helper: the GCM GHASH input has length divisible by 16.
    ghash_input = pad_to_16(aad) ++ pad_to_16(ct) ++ be64(len_a) ++ be64(len_c)
    Each of the four pieces has length % 16 = 0 (the last two together = 16).
    This lemma is used to discharge the two length-divisibility goals in
    gcm_encrypt and gcm_decrypt. *)
val ghash_input_mod16 :
    aad_padded:seq UInt8.t{Seq.length aad_padded % 16 = 0}
    -> ct_padded:seq UInt8.t{Seq.length ct_padded % 16 = 0}
    -> len_a_bytes:seq UInt8.t{Seq.length len_a_bytes = 8}
    -> len_c_bytes:seq UInt8.t{Seq.length len_c_bytes = 8}
    -> Lemma (
        Seq.length (Seq.append aad_padded
                     (Seq.append ct_padded
                       (Seq.append len_a_bytes len_c_bytes))) % 16 = 0)
let ghash_input_mod16 aad_padded ct_padded len_a_bytes len_c_bytes =
  (* len_a_bytes ++ len_c_bytes has length 8+8 = 16, which is 0 mod 16. *)
  Seq.lemma_len_append len_a_bytes len_c_bytes;
  (* ct_padded ++ (len_a_bytes ++ len_c_bytes): both parts are 0 mod 16. *)
  Seq.lemma_len_append ct_padded (Seq.append len_a_bytes len_c_bytes);
  (* aad_padded ++ (...): both parts are 0 mod 16. *)
  Seq.lemma_len_append aad_padded (Seq.append ct_padded (Seq.append len_a_bytes len_c_bytes))

(** Split a byte sequence into 16-byte blocks (last may be shorter) *)
let rec split_blocks (bs : seq UInt8.t)
    : Tot (list (seq UInt8.t)) (decreases (Seq.length bs)) =
  if Seq.length bs = 0 then []
  else if Seq.length bs <= 16 then [bs]
  else Seq.slice bs 0 16 :: split_blocks (Seq.slice bs 16 (Seq.length bs))

(** -------------------------------------------------------------------- **)
(** One-step facts about block lists                                      **)
(**                                                                       **)
(** The proofs below are written against named one-step equations rather  **)
(** than against the solver's own unfolding of the recursive definitions   **)
(** ([List.Tot.length], [List.Tot.index], [List.Tot.memP], [split_blocks], **)
(** [gctr_process]): each lemma in this section is a single unfolding, and **)
(** the later proofs combine them by congruence.                          **)
(** -------------------------------------------------------------------- **)

val length_cons : #a:Type -> x:a -> l:list a
    -> Lemma (List.Tot.length (x :: l) = 1 + List.Tot.length l)
let length_cons #a x l = ()

val index_cons_0 : #a:Type -> x:a -> l:list a
    -> Lemma (List.Tot.index (x :: l) 0 == x)
let index_cons_0 #a x l = ()

val index_cons_succ : #a:Type -> x:a -> l:list a
    -> i:nat{i < List.Tot.length l}
    -> Lemma (List.Tot.index (x :: l) (i + 1) == List.Tot.index l i)
let index_cons_succ #a x l i = ()

val memP_cons_head : x:seq UInt8.t -> l:list (seq UInt8.t)
    -> Lemma (List.Tot.memP x (x :: l))
let memP_cons_head x l = ()

val memP_cons_tail : #a:Type -> x:a -> y:a -> l:list a
    -> Lemma (requires List.Tot.memP x l)
             (ensures List.Tot.memP x (y :: l))
let memP_cons_tail #a x y l = ()

(** A list is non-empty exactly when its length is positive, and a list of
    length zero is empty. *)
val list_length_pos : #a:eqtype -> l:list a
    -> Lemma (List.Tot.length l > 0 <==> l =!= [])
let list_length_pos #a l =
  match l with
  | [] -> ()
  | _ :: _ -> ()

val list_length_zero : #a:eqtype -> l:list a{List.Tot.length l = 0}
    -> Lemma (l == [])
let list_length_zero #a l =
  list_length_pos #a l;
  ()

(** The three branches of [split_blocks], as named equations. *)
val split_blocks_nil : bs:seq UInt8.t{Seq.length bs = 0}
    -> Lemma (split_blocks bs == [])
let split_blocks_nil bs = ()

val split_blocks_single : bs:seq UInt8.t{Seq.length bs > 0 /\ Seq.length bs <= 16}
    -> Lemma (split_blocks bs == [bs])
let split_blocks_single bs = ()

val split_blocks_cons : bs:seq UInt8.t{Seq.length bs > 16}
    -> Lemma (split_blocks bs ==
                Seq.slice bs 0 16 :: split_blocks (Seq.slice bs 16 (Seq.length bs)))
let split_blocks_cons bs = ()

(** -------------------------------------------------------------------- **)
(** Counter block operations                                             **)
(** -------------------------------------------------------------------- **)

(** Increment the rightmost 32 bits of a 16-byte counter block.
    The definition is hidden from the SMT solver.  Its UInt32 shifts by
    [pow2 n] terms bring Z3's nonlinear arithmetic into every goal that
    unfolds a counter-mode loop: the one-step unfolding of such a loop
    then spends its whole resource limit in that solver and fails, and
    the same query closes in a fraction of a second without this
    equation (M40.82).  No proof outside this file needs the definition:
    callers have [Seq.length (incr32 cb) = 16] from the type, and the
    known-answer tests of [Spec.GCMKAT] evaluate it with the normalizer,
    which is not affected. *)
[@@ "opaque_to_smt"]
let incr32 (cb : seq UInt8.t{Seq.length cb = 16})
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

(** Initial counter block J0 for a 96-bit nonce: nonce || 0x00000001 *)
let make_j0 (nonce : seq UInt8.t{Seq.length nonce = nonce_size})
    : (s:seq UInt8.t{Seq.length s = 16}) =
  let suffix_list = [0x00uy; 0x00uy; 0x00uy; 0x01uy] in
  let _ = assert_norm (List.Tot.length suffix_list = 4) in
  let suffix : (s:seq UInt8.t{Seq.length s = 4}) = Seq.seq_of_list suffix_list in
  (* Proof: nonce_size = 12, Seq.length nonce = 12, Seq.length suffix = 4,
            Seq.length (append nonce suffix) = 12 + 4 = 16 = block_size.
            Z3 closes the arithmetic goal from the refinements in scope. *)
  Seq.append nonce suffix

(** -------------------------------------------------------------------- **)
(** SP 800-38D Section 6.4 -- GHASH                                      **)
(**                                                                       **)
(** GHASH_H(X) = X_1 * H XOR X_2 * H^2 XOR ... (iteratively)           **)
(** Computed as: Y_0 = 0; Y_i = (Y_{i-1} XOR X_i) * H                  **)
(** Input must be a multiple of 16 bytes.                                **)
(** -------------------------------------------------------------------- **)

(** Top-level GHASH inner loop for proof access.
    Iterates from offset `off` through input, accumulating into `y`. *)
let rec ghash_loop
    (h : Spec.GaloisField.gf128)
    (input : seq UInt8.t{Seq.length input % 16 = 0})
    (off : nat{off <= Seq.length input /\ off % 16 = 0})
    (y : Spec.GaloisField.gf128)
    : Tot Spec.GaloisField.gf128 (decreases (Seq.length input - off)) =
  let n = Seq.length input in
  if off = n then y
  else
    let xi_bytes : (s:seq UInt8.t{Seq.length s = 16}) =
      Seq.slice input off (off + 16) in
    let xi = Spec.GaloisField.bs_to_gf xi_bytes in
    let y' = Spec.GaloisField.gf_mul (Spec.GaloisField.gf_xor y xi) h in
    ghash_loop h input (off + 16) y'

val ghash : h:Spec.GaloisField.gf128
    -> input:seq UInt8.t{Seq.length input % 16 = 0}
    -> Tot Spec.GaloisField.gf128
let ghash (h : Spec.GaloisField.gf128)
          (input : seq UInt8.t{Seq.length input % 16 = 0})
    : Spec.GaloisField.gf128 =
  ghash_loop h input 0 Spec.GaloisField.gf_zero

(** -------------------------------------------------------------------- **)
(** SP 800-38D Section 6.5 -- GCTR                                       **)
(**                                                                       **)
(** GCTR encrypts/decrypts by XORing plaintext blocks with               **)
(** E_K(CB_1), E_K(CB_2), ... where CB_i = incr32^i(ICB).              **)
(** -------------------------------------------------------------------- **)

(** Abstract AES-256 encryption function type *)
type aes_encrypt_fn = seq UInt8.t -> seq UInt8.t

(** aes_encrypt_fn with the length postcondition needed by GCTR.
    The encrypt function must return at least as many bytes as the block
    it is called on (in practice exactly 16 for AES-256). *)
type aes_encrypt_fn_full =
  icb:seq UInt8.t{Seq.length icb = 16} ->
  Tot (ks:seq UInt8.t{Seq.length ks = 16})

(** -------------------------------------------------------------------- **)
(** split_blocks auxiliary lemmas                                         **)
(** -------------------------------------------------------------------- **)

(** All blocks produced by split_blocks have length >= 1 and <= 16. *)
val split_blocks_nonempty :
    bs:seq UInt8.t{Seq.length bs > 0}
    -> Lemma (let blocks = split_blocks bs in
              blocks =!= [] /\
              (forall (blk : seq UInt8.t).
                List.Tot.memP blk blocks ==>
                  Seq.length blk >= 1 /\ Seq.length blk <= 16))
let rec split_blocks_nonempty_aux (bs : seq UInt8.t{Seq.length bs > 0})
    (blk : seq UInt8.t)
    : Lemma (requires List.Tot.memP blk (split_blocks bs))
            (ensures  Seq.length blk >= 1 /\ Seq.length blk <= 16)
            (decreases (Seq.length bs)) =
  if Seq.length bs <= 16 then
    (* split_blocks bs = [bs], so blk = bs via memP singleton, length is 1..16 *)
    ()
  else begin
    (* split_blocks bs = (slice bs 0 16) :: split_blocks (slice bs 16 n) *)
    let hd = Seq.slice bs 0 16 in
    let tl_seq = Seq.slice bs 16 (Seq.length bs) in
    (* memP blk (hd :: split_blocks tl_seq) means blk == hd \/ memP blk (split_blocks tl_seq).
       If blk == hd, then Seq.length blk = 16, done.
       If memP blk (split_blocks tl_seq), recurse (tl_seq has length > 0 since bs > 16). *)
    if Seq.length tl_seq > 0 then
      FStar.Classical.or_elim
        #(blk == hd)
        #(List.Tot.memP blk (split_blocks tl_seq))
        #(fun _ -> Seq.length blk >= 1 /\ Seq.length blk <= 16)
        (fun (_:squash (blk == hd)) -> ())
        (fun (_:squash (List.Tot.memP blk (split_blocks tl_seq))) ->
          split_blocks_nonempty_aux tl_seq blk)
    else
      (* tl_seq is empty, so split_blocks tl_seq = [], memP only via blk == hd *)
      ()
  end

let split_blocks_nonempty bs =
  let blocks = split_blocks bs in
  (* Non-emptiness: bs has length > 0, so split_blocks takes a non-empty branch *)
  assert (blocks =!= []);
  (* Size bounds: by the auxiliary lemma *)
  let aux (blk : seq UInt8.t) : Lemma (requires List.Tot.memP blk blocks)
                                       (ensures  Seq.length blk >= 1 /\ Seq.length blk <= 16) =
    split_blocks_nonempty_aux bs blk
  in
  FStar.Classical.forall_intro (FStar.Classical.move_requires aux)

(** Helper: fold_left with additive accumulator shift.
    fold_left (+len) base xs = base + fold_left (+len) 0 xs *)
let rec fold_left_len_shift
  (base : nat)
  (xs : list (seq UInt8.t))
  : Lemma
    (ensures  List.Tot.fold_left (fun (acc:nat) (s:seq UInt8.t) -> acc + Seq.length s) base xs
            = base + List.Tot.fold_left (fun (acc:nat) (s:seq UInt8.t) -> acc + Seq.length s) 0 xs)
    (decreases xs) =
  match xs with
  | [] -> ()
  | hd :: tl ->
    fold_left_len_shift (base + Seq.length hd) tl;
    fold_left_len_shift (Seq.length hd) tl

(** Total length of all blocks in split_blocks equals original length.
    This is the key invariant needed for gctr_length. *)
val split_blocks_total_length :
    bs:seq UInt8.t
    -> Lemma (ensures
        List.Tot.fold_left
          (fun (acc:nat) (s:seq UInt8.t) -> acc + Seq.length s)
          0
          (split_blocks bs)
        = Seq.length bs)
    (decreases (Seq.length bs))
let rec split_blocks_total_length bs =
  (* [f] is the fold function; its type is spelled out because the
     inferred result type of the lambda is int, not nat. *)
  let f : nat -> seq UInt8.t -> nat = fun (acc:nat) (s:seq UInt8.t) -> acc + Seq.length s in
  if Seq.length bs = 0 then ()
  else if Seq.length bs <= 16 then
    (* split_blocks bs = [bs], fold gives 0 + Seq.length bs = Seq.length bs *)
    assert (List.Tot.fold_left f 0 [bs] = f 0 bs)
  else begin
    let tl = Seq.slice bs 16 (Seq.length bs) in
    (* [tl] is [bs] without its first 16 bytes, so it is shorter: this is
       what terminates the recursion and the arithmetic used below. *)
    Seq.lemma_len_slice bs 16 (Seq.length bs);
    assert (Seq.length tl = Seq.length bs - 16);
    assert (Seq.length tl < Seq.length bs);
    (* IH: fold over split_blocks tl = Seq.length tl *)
    split_blocks_total_length tl;
    (* fold_left f 0 (hd :: rest) = fold_left f (f 0 hd) rest = fold_left f 16 rest *)
    (* We need: fold_left f 16 (split_blocks tl) = 16 + fold_left f 0 (split_blocks tl) *)
    fold_left_len_shift 16 (split_blocks tl)
  end

(** Helper: all blocks in a list have length <= 16 *)
let all_blocks_bounded (bs : list (seq UInt8.t)) : prop =
  forall (blk : seq UInt8.t). List.Tot.memP blk bs ==> Seq.length blk <= 16

(** Process blocks for GCTR — takes a list of blocks all bounded by 16 bytes *)
let rec gctr_process (encrypt : aes_encrypt_fn_full)
    (bs : list (seq UInt8.t))
    (cb : seq UInt8.t{Seq.length cb = 16})
    : Pure (list (seq UInt8.t))
           (requires all_blocks_bounded bs)
           (ensures fun _ -> True)
           (decreases bs) =
  match bs with
  | [] -> []
  | blk :: rest ->
    let ks = encrypt cb in
    (* encrypt returns 16 bytes, blk has length <= 16 by all_blocks_bounded *)
    let enc_blk = xor_bytes blk (Seq.slice ks 0 (Seq.length blk)) in
    enc_blk :: gctr_process encrypt rest (incr32 cb)

(** The two branches of [gctr_process], as named equations, and the two
    halves of [all_blocks_bounded] for a non-empty list. *)
val gctr_process_nil : encrypt:aes_encrypt_fn_full -> cb:seq UInt8.t{Seq.length cb = 16}
    -> Lemma (gctr_process encrypt [] cb == [])
let gctr_process_nil encrypt cb = ()

val gctr_process_cons : encrypt:aes_encrypt_fn_full -> blk:seq UInt8.t{Seq.length blk <= 16}
    -> rest:list (seq UInt8.t)
    -> cb:seq UInt8.t{Seq.length cb = 16}
    -> Lemma (requires all_blocks_bounded (blk :: rest))
             (ensures (gctr_process encrypt (blk :: rest) cb ==
                         xor_bytes blk (Seq.slice (encrypt cb) 0 (Seq.length blk))
                           :: gctr_process encrypt rest (incr32 cb)))
let gctr_process_cons encrypt blk rest cb =
  memP_cons_head blk rest;
  Seq.lemma_len_slice (encrypt cb) 0 (Seq.length blk);
  ()

val bounded_head : x:seq UInt8.t -> l:list (seq UInt8.t)
    -> Lemma (requires all_blocks_bounded (x :: l))
             (ensures Seq.length x <= 16)
let bounded_head x l =
  memP_cons_head x l;
  ()

val bounded_tail : x:seq UInt8.t -> l:list (seq UInt8.t)
    -> Lemma (requires all_blocks_bounded (x :: l))
             (ensures all_blocks_bounded l)
let bounded_tail x l =
  let aux (blk : seq UInt8.t) : Lemma (requires List.Tot.memP blk l)
                                 (ensures Seq.length blk <= 16) =
    memP_cons_tail blk x l;
    assert (List.Tot.memP blk (x :: l));
    ()
  in
  FStar.Classical.forall_intro (FStar.Classical.move_requires aux)

val gctr : encrypt:aes_encrypt_fn_full
    -> icb:seq UInt8.t{Seq.length icb = 16}
    -> plaintext:seq UInt8.t
    -> Tot (seq UInt8.t)
let gctr (encrypt : aes_encrypt_fn_full)
         (icb : seq UInt8.t{Seq.length icb = 16})
         (plaintext : seq UInt8.t)
    : seq UInt8.t =
  if Seq.length plaintext = 0 then Seq.empty
  else
    let blocks = split_blocks plaintext in
    (* Prove all blocks are bounded by 16 via split_blocks_nonempty *)
    split_blocks_nonempty plaintext;
    let result_blocks = gctr_process encrypt blocks icb in
    List.Tot.fold_left (fun acc s -> Seq.append acc s) Seq.empty result_blocks

(** -------------------------------------------------------------------- **)
(** GCTR correctness sub-lemmas                                           **)
(** -------------------------------------------------------------------- **)

(** GCTR on empty plaintext returns empty ciphertext. *)
val gctr_empty : encrypt:aes_encrypt_fn_full
    -> icb:seq UInt8.t{Seq.length icb = 16}
    -> Lemma (gctr encrypt icb (Seq.empty #UInt8.t) == Seq.empty #UInt8.t)
let gctr_empty encrypt icb = ()

(** gctr_process preserves the total length of the block list.
    Each block blk is replaced by xor_bytes blk (slice ks 0 (len blk)),
    which has exactly the same length as blk. *)
let rec gctr_process_total_length
    (encrypt : aes_encrypt_fn_full)
    (bs : list (seq UInt8.t))
    (cb : seq UInt8.t{Seq.length cb = 16})
    : Lemma
      (requires all_blocks_bounded bs)
      (ensures
        List.Tot.fold_left (fun (acc:nat) (s:seq UInt8.t) -> acc + Seq.length s) 0
          (gctr_process encrypt bs cb)
        = List.Tot.fold_left (fun (acc:nat) (s:seq UInt8.t) -> acc + Seq.length s) 0 bs)
      (decreases bs) =
  match bs with
  | [] -> ()
  | blk :: rest ->
    let ks = encrypt cb in
    let enc_blk = xor_bytes blk (Seq.slice ks 0 (Seq.length blk)) in
    (* enc_blk has same length as blk *)
    assert (Seq.length enc_blk = Seq.length blk);
    gctr_process_total_length encrypt rest (incr32 cb);
    (* Now: fold 0 (enc_blk :: process rest ...) = fold (len enc_blk) (process rest ...)
             = len enc_blk + fold 0 (process rest ...)     [by shift lemma]
             = len blk + fold 0 rest                        [by IH + enc_blk same length]
             = fold (len blk) rest                          [by shift lemma]
             = fold 0 (blk :: rest)                         *)
    fold_left_len_shift (Seq.length enc_blk) (gctr_process encrypt rest (incr32 cb));
    fold_left_len_shift (Seq.length blk) rest

(** Generalized: fold_left append acc xs has length = len acc + sum_lengths xs *)
let rec fold_append_length_gen
    (acc : seq UInt8.t)
    (xs : list (seq UInt8.t))
    : Lemma
      (ensures
        Seq.length (List.Tot.fold_left (fun a s -> Seq.append a s) acc xs)
        = Seq.length acc + List.Tot.fold_left (fun (a:nat) (s:seq UInt8.t) -> a + Seq.length s) 0 xs)
      (decreases xs) =
  match xs with
  | [] -> ()
  | hd :: tl ->
    let acc' = Seq.append acc hd in
    Seq.lemma_len_append acc hd;
    fold_append_length_gen acc' tl;
    fold_left_len_shift (Seq.length hd) tl

(** fold_left Seq.append Seq.empty xs has length equal to the sum of lengths *)
let fold_append_length
    (xs : list (seq UInt8.t))
    : Lemma
      (ensures
        Seq.length (List.Tot.fold_left (fun acc s -> Seq.append acc s) Seq.empty xs)
        = List.Tot.fold_left (fun (acc:nat) (s:seq UInt8.t) -> acc + Seq.length s) 0 xs) =
  fold_append_length_gen Seq.empty xs

(** GCTR output has the same length as the input plaintext.
    This is a fundamental correctness property: GCTR is a length-preserving
    stream cipher mode. *)
val gctr_length : encrypt:aes_encrypt_fn_full
    -> icb:seq UInt8.t{Seq.length icb = 16}
    -> plaintext:seq UInt8.t
    -> Lemma (Seq.length (gctr encrypt icb plaintext) = Seq.length plaintext)
let gctr_length encrypt icb plaintext =
  if Seq.length plaintext = 0 then ()
  else begin
    let blocks = split_blocks plaintext in
    split_blocks_nonempty plaintext;
    let result_blocks = gctr_process encrypt blocks icb in
    (* (1) fold_append gives: length of concatenated result = sum of result lengths *)
    fold_append_length result_blocks;
    (* (2) gctr_process preserves total length: sum of result lengths = sum of block lengths *)
    gctr_process_total_length encrypt blocks icb;
    (* (3) split_blocks_total_length: sum of block lengths = length plaintext *)
    split_blocks_total_length plaintext
  end

(** xor_bytes is involutive: xor_bytes (xor_bytes a b) b == a *)
val xor_bytes_involutive :
    a:seq UInt8.t -> b:seq UInt8.t{Seq.length b = Seq.length a}
    -> Lemma (xor_bytes (xor_bytes a b) b == a)
let xor_bytes_involutive a b =
  let ab = xor_bytes a b in
  let result = xor_bytes ab b in
  let aux (i:nat{i < Seq.length a}) : Lemma (Seq.index result i == Seq.index a i) =
    (* (a[i] XOR b[i]) XOR b[i] = a[i] by logxor associativity + self-inverse *)
    UInt.logxor_associative #8 (UInt8.v (Seq.index a i))
                               (UInt8.v (Seq.index b i))
                               (UInt8.v (Seq.index b i));
    UInt.logxor_self #8 (UInt8.v (Seq.index b i));
    UInt.logxor_lemma_1 #8 (UInt8.v (Seq.index a i))
  in
  FStar.Classical.forall_intro aux;
  Seq.lemma_eq_intro result a

(** GCTR is its own inverse: applying GCTR twice with the same key-stream
    recovers the original input.  This holds because XOR is its own inverse:
    (p XOR ks) XOR ks = p.

    Proof structure:
      (1) gctr_process is involutive at the block level (per-block XOR involution).
      (2) gctr_process preserves individual block lengths and the bounded invariant.
      (3) split_blocks of the concatenated output recovers blocks of the same
          lengths, so the second gctr call splits identically.
      (4) Concatenating the involutive result recovers the original plaintext. *)

(** The pointwise step of [gctr_process_lengths]: when [enc] is as long
    as [blk] and the tail lists are pointwise equal in length, so are the
    two cons lists.  A lemma about [List.Tot.index] alone, so that the
    induction below does not have to reason about indices itself. *)
val cons_index_lengths : enc:seq UInt8.t -> rs:list (seq UInt8.t)
    -> blk:seq UInt8.t -> rest:list (seq UInt8.t)
    -> Lemma (requires (
                Seq.length enc = Seq.length blk /\
                List.Tot.length rs = List.Tot.length rest /\
                (forall (i:nat{i < List.Tot.length rest}).
                   Seq.length (List.Tot.index rs i) = Seq.length (List.Tot.index rest i))))
             (ensures (
                forall (i:nat{i < List.Tot.length (blk :: rest)}).
                  Seq.length (List.Tot.index (enc :: rs) i) =
                  Seq.length (List.Tot.index (blk :: rest) i)))
let cons_index_lengths enc rs blk rest =
  length_cons blk rest;
  let aux (i:nat{i < List.Tot.length (blk :: rest)})
    : Lemma (Seq.length (List.Tot.index (enc :: rs) i)
               = Seq.length (List.Tot.index (blk :: rest) i)) =
    if i = 0 then begin
      index_cons_0 enc rs;
      index_cons_0 blk rest
    end else begin
      (* i >= 1 and i < 1 + length rest, so i - 1 indexes the tails *)
      length_cons blk rest;
      assert (i - 1 < List.Tot.length rest);
      assert (List.Tot.length rs = List.Tot.length rest);
      index_cons_succ enc rs (i - 1);
      index_cons_succ blk rest (i - 1)
    end
  in
  FStar.Classical.forall_intro (FStar.Classical.move_requires aux)

(** gctr_process preserves the length of the block list and the length of
    every block: each block is replaced by its XOR with a keystream prefix
    of the same length.  Induction on the list; the step is the named
    equation [gctr_process_cons] and the pointwise part is
    [cons_index_lengths]. *)
let rec gctr_process_lengths
    (encrypt : aes_encrypt_fn_full)
    (bs : list (seq UInt8.t))
    (cb : seq UInt8.t{Seq.length cb = 16})
    : Lemma
      (requires all_blocks_bounded bs)
      (ensures (
        let rs = gctr_process encrypt bs cb in
        List.Tot.length rs = List.Tot.length bs /\
        (forall (i:nat{i < List.Tot.length bs}).
          Seq.length (List.Tot.index rs i) = Seq.length (List.Tot.index bs i))))
      (decreases bs) =
  match bs with
  | [] -> gctr_process_nil encrypt cb
  | blk :: rest ->
    bounded_head blk rest;
    bounded_tail blk rest;
    let ks_slice = Seq.slice (encrypt cb) 0 (Seq.length blk) in
    let enc = xor_bytes blk ks_slice in
    let rs_rest = gctr_process encrypt rest (incr32 cb) in
    (* the step, as a named equation *)
    gctr_process_cons encrypt blk rest cb;
    (* the replaced block keeps the length of the block *)
    Seq.lemma_len_slice (encrypt cb) 0 (Seq.length blk);
    (* the induction hypothesis: the tails have the same length and are
       pointwise equal in length *)
    gctr_process_lengths encrypt rest (incr32 cb);
    length_cons enc rs_rest;
    length_cons blk rest;
    cons_index_lengths enc rs_rest blk rest

(** gctr_process output satisfies all_blocks_bounded *)
let rec gctr_process_bounded
    (encrypt : aes_encrypt_fn_full)
    (bs : list (seq UInt8.t))
    (cb : seq UInt8.t{Seq.length cb = 16})
    : Lemma
      (requires all_blocks_bounded bs)
      (ensures all_blocks_bounded (gctr_process encrypt bs cb))
      (decreases bs) =
  match bs with
  | [] -> ()
  | blk :: rest ->
    let ks = encrypt cb in
    let enc_blk = xor_bytes blk (Seq.slice ks 0 (Seq.length blk)) in
    assert (Seq.length enc_blk = Seq.length blk);
    assert (Seq.length enc_blk <= 16);
    gctr_process_bounded encrypt rest (incr32 cb);
    (* Need to show: all_blocks_bounded (enc_blk :: gctr_process encrypt rest (incr32 cb))
       This requires: Seq.length enc_blk <= 16 (shown) and all_blocks_bounded of tail (IH) *)
    let tl = gctr_process encrypt rest (incr32 cb) in
    assert (all_blocks_bounded tl);
    let full = enc_blk :: tl in
    assert (forall (x:seq UInt8.t). List.Tot.memP x full ==> (x == enc_blk \/ List.Tot.memP x tl));
    assert (forall (x:seq UInt8.t). List.Tot.memP x full ==> Seq.length x <= 16)

(** gctr_process is involutive: applying it twice with the same encrypt and cb
    recovers the original block list. *)
let rec gctr_process_involutive
    (encrypt : aes_encrypt_fn_full)
    (bs : list (seq UInt8.t))
    (cb : seq UInt8.t{Seq.length cb = 16})
    : Lemma
      (requires all_blocks_bounded bs)
      (ensures (
        all_blocks_bounded (gctr_process encrypt bs cb) /\
        gctr_process encrypt (gctr_process encrypt bs cb) cb == bs))
      (decreases bs) =
  match bs with
  | [] -> ()
  | blk :: rest ->
    gctr_process_bounded encrypt bs cb;
    let ks = encrypt cb in
    let ks_slice = Seq.slice ks 0 (Seq.length blk) in
    let enc_blk = xor_bytes blk ks_slice in
    (* Second pass: xor enc_blk with same keystream slice *)
    assert (Seq.length enc_blk = Seq.length blk);
    (* xor_bytes (xor_bytes blk ks_slice) ks_slice == blk *)
    xor_bytes_involutive blk ks_slice;
    (* Recursive case *)
    gctr_process_bounded encrypt rest (incr32 cb);
    gctr_process_involutive encrypt rest (incr32 cb)

(** split_blocks is deterministic in its lengths: two sequences of the same
    length are split into lists of the same length whose blocks have the
    same lengths, block by block.  Induction on the common length: both
    inputs take the same branch of [split_blocks]. *)
let rec split_blocks_length_det
    (a b : seq UInt8.t)
    : Lemma
      (requires Seq.length a = Seq.length b)
      (ensures (
        List.Tot.length (split_blocks a) = List.Tot.length (split_blocks b) /\
        (forall (i:nat{i < List.Tot.length (split_blocks a)}).
          Seq.length (List.Tot.index (split_blocks a) i) =
          Seq.length (List.Tot.index (split_blocks b) i))))
      (decreases (Seq.length a)) =
  if Seq.length a = 0 then begin
    assert (Seq.length b = 0);
    split_blocks_nil a;
    split_blocks_nil b
  end else if Seq.length a <= 16 then begin
    assert (Seq.length b > 0 /\ Seq.length b <= 16);
    split_blocks_single a;
    split_blocks_single b;
    length_cons a [];
    length_cons b [];
    index_cons_0 a [];
    index_cons_0 b []
  end else begin
    let ha = Seq.slice a 0 16 in
    let hb = Seq.slice b 0 16 in
    let ta = Seq.slice a 16 (Seq.length a) in
    let tb = Seq.slice b 16 (Seq.length b) in
    Seq.lemma_len_slice a 16 (Seq.length a);
    Seq.lemma_len_slice b 16 (Seq.length b);
    Seq.lemma_len_slice a 0 16;
    Seq.lemma_len_slice b 0 16;
    assert (Seq.length ta = Seq.length tb);
    assert (Seq.length ta < Seq.length a);
    (* both inputs take the third branch *)
    split_blocks_cons a;
    split_blocks_cons b;
    length_cons ha (split_blocks ta);
    length_cons hb (split_blocks tb);
    index_cons_0 ha (split_blocks ta);
    index_cons_0 hb (split_blocks tb);
    (* induction hypothesis: the blocks of the tails *)
    split_blocks_length_det ta tb;
    let aux (i:nat{i < List.Tot.length (split_blocks a)})
      : Lemma (Seq.length (List.Tot.index (split_blocks a) i)
                 = Seq.length (List.Tot.index (split_blocks b) i)) =
      if i = 0 then () else begin
        index_cons_succ ha (split_blocks ta) (i - 1);
        index_cons_succ hb (split_blocks tb) (i - 1);
        assert (i - 1 < List.Tot.length (split_blocks ta))
      end
    in
    FStar.Classical.forall_intro (FStar.Classical.move_requires aux)
  end

(** Concatenation of blocks: fold_left append empty *)
let concat_blocks (bs : list (seq UInt8.t)) : seq UInt8.t =
  List.Tot.fold_left (fun acc s -> Seq.append acc s) Seq.empty bs

(** Helper: fold_left append is associative with initial accumulator *)
let rec fold_append_acc
    (acc : seq UInt8.t)
    (xs : list (seq UInt8.t))
    : Lemma
      (ensures
        List.Tot.fold_left (fun a s -> Seq.append a s) acc xs ==
        Seq.append acc (List.Tot.fold_left (fun a s -> Seq.append a s) Seq.empty xs))
      (decreases xs) =
  match xs with
  | [] ->
    (* fold empty [] = empty. append acc empty == acc *)
    Seq.lemma_eq_intro (Seq.append acc Seq.empty) acc
  | hd :: tl ->
    let acc' = Seq.append acc hd in
    Seq.append_empty_l hd;
    fold_append_acc acc' tl;
    fold_append_acc hd tl;
    (* fold (append acc hd) tl == append (append acc hd) (fold empty tl) [by IH on acc']
       fold hd tl == append hd (fold empty tl) [by IH on hd]
       fold empty (hd :: tl) == fold hd tl == append hd (fold empty tl)
       fold acc (hd :: tl) == fold (append acc hd) tl
                           == append (append acc hd) (fold empty tl)
                           == append acc (append hd (fold empty tl))    [by append_assoc]
                           == append acc (fold empty (hd :: tl))         [by above] *)
    Seq.append_assoc acc hd (List.Tot.fold_left (fun a s -> Seq.append a s) Seq.empty tl)

(** -------------------------------------------------------------------- **)
(** The structure of a block list, and the GCTR step                    **)
(**                                                                       **)
(** [split_blocks] produces a non-empty list whose blocks all have 1..16 **)
(** bytes, all but the last exactly 16.  [block_structure] names that    **)
(** shape; the lemmas below take it apart one constructor at a time.     **)
(** -------------------------------------------------------------------- **)

let block_structure (bs : list (seq UInt8.t)) : prop =
  bs =!= [] /\
  (forall (i:nat{i < List.Tot.length bs - 1}).
    Seq.length (List.Tot.index bs i) = 16) /\
  (let last = List.Tot.index bs (List.Tot.length bs - 1) in
   Seq.length last >= 1 /\ Seq.length last <= 16)

val block_structure_singleton : x:seq UInt8.t{Seq.length x >= 1 /\ Seq.length x <= 16}
    -> Lemma (block_structure [x])
let block_structure_singleton x =
  length_cons x [];
  index_cons_0 x [];
  ()

(** In a list of at least two blocks, the first block is not the last one,
    so it has exactly 16 bytes. *)
val block_structure_head : x:seq UInt8.t -> l:list (seq UInt8.t)
    -> Lemma (requires l =!= [] /\ block_structure (x :: l))
             (ensures Seq.length x = 16)
let block_structure_head x l =
  list_length_pos l;
  length_cons x l;
  index_cons_0 x l;
  ()

(** Every block of a structured list has 1..16 bytes. *)
val block_structure_block : x:seq UInt8.t -> l:list (seq UInt8.t)
    -> Lemma (requires block_structure (x :: l))
             (ensures Seq.length x >= 1 /\ Seq.length x <= 16)
let block_structure_block x l =
  length_cons x l;
  index_cons_0 x l;
  if List.Tot.length l = 0 then begin
    list_length_zero l;
    assert (x :: l == [x])
  end else begin
    list_length_pos l;
    assert (0 < List.Tot.length (x :: l) - 1)
  end

(** The tail of a structured list of at least two blocks is structured. *)
val block_structure_tail : x:seq UInt8.t -> l:list (seq UInt8.t)
    -> Lemma (requires l =!= [] /\ block_structure (x :: l))
             (ensures block_structure l)
let block_structure_tail x l =
  length_cons x l;
  list_length_pos l;
  index_cons_succ x l (List.Tot.length l - 1);
  assert (List.Tot.length (x :: l) - 1 = List.Tot.length l);
  assert (List.Tot.index (x :: l) (List.Tot.length (x :: l) - 1)
            == List.Tot.index l (List.Tot.length l - 1));
  let aux (i:nat{i < List.Tot.length l - 1})
    : Lemma (Seq.length (List.Tot.index l i) = 16) =
    index_cons_succ x l i;
    assert (i + 1 < List.Tot.length (x :: l) - 1)
  in
  FStar.Classical.forall_intro (FStar.Classical.move_requires aux)

(** A full 16-byte block in front of a structured list keeps it structured. *)
val block_structure_cons : x:seq UInt8.t{Seq.length x = 16} -> l:list (seq UInt8.t)
    -> Lemma (requires block_structure l)
             (ensures block_structure (x :: l))
let block_structure_cons x l =
  length_cons x l;
  list_length_pos l;
  index_cons_succ x l (List.Tot.length l - 1);
  assert (List.Tot.length (x :: l) - 1 = List.Tot.length l);
  assert (List.Tot.index (x :: l) (List.Tot.length (x :: l) - 1)
            == List.Tot.index l (List.Tot.length l - 1));
  let aux (i:nat{i < List.Tot.length (x :: l) - 1})
    : Lemma (Seq.length (List.Tot.index (x :: l) i) = 16) =
    if i = 0 then index_cons_0 x l else begin
      index_cons_succ x l (i - 1);
      assert (i - 1 < List.Tot.length l - 1)
    end
  in
  FStar.Classical.forall_intro (FStar.Classical.move_requires aux)

(** The structure is a statement about lengths only: a list with the same
    length and the same block lengths as a structured list is structured. *)
val block_structure_lengths : l1:list (seq UInt8.t) -> l2:list (seq UInt8.t)
    -> Lemma (requires (
        List.Tot.length l1 = List.Tot.length l2 /\
        (forall (i:nat{i < List.Tot.length l1}).
          Seq.length (List.Tot.index l1 i) = Seq.length (List.Tot.index l2 i)) /\
        block_structure l1))
             (ensures block_structure l2)
let block_structure_lengths l1 l2 =
  list_length_pos l1;
  assert (List.Tot.length l2 - 1 = List.Tot.length l1 - 1);
  assert (Seq.length (List.Tot.index l2 (List.Tot.length l2 - 1))
            = Seq.length (List.Tot.index l1 (List.Tot.length l1 - 1)));
  ()

val concat_blocks_singleton : x:seq UInt8.t -> Lemma (concat_blocks [x] == x)
let concat_blocks_singleton x =
  Seq.append_empty_l x;
  ()

val concat_blocks_cons : x:seq UInt8.t -> l:list (seq UInt8.t)
    -> Lemma (concat_blocks (x :: l) == Seq.append x (concat_blocks l))
let concat_blocks_cons x l =
  Seq.append_empty_l x;
  fold_append_acc x l;
  ()

(** A non-empty structured list concatenates to at least one byte. *)
val concat_blocks_length_pos : l:list (seq UInt8.t)
    -> Lemma (requires block_structure l)
             (ensures Seq.length (concat_blocks l) >= 1)
let concat_blocks_length_pos l =
  match l with
  | [] -> ()
  | x :: l' ->
    block_structure_block x l';
    concat_blocks_cons x l';
    Seq.lemma_len_append x (concat_blocks l')

(** Every block of [split_blocks bs] is at most 16 bytes long: the bound
    half of [split_blocks_nonempty], restated as [all_blocks_bounded],
    the precondition of [gctr_process].  The trigger is [split_blocks bs]:
    a lemma statement that applies [gctr_process] to [split_blocks p] has
    to discharge that precondition on its own, before its proof is checked,
    and can do so only through this fact. *)
val split_blocks_bounded : bs:seq UInt8.t{Seq.length bs > 0}
    -> Lemma (all_blocks_bounded (split_blocks bs))
    [SMTPat (split_blocks bs)]
let split_blocks_bounded bs =
  split_blocks_nonempty bs;
  let aux (blk : seq UInt8.t)
    : Lemma (requires List.Tot.memP blk (split_blocks bs))
            (ensures Seq.length blk <= 16) =
    split_blocks_nonempty bs;
    ()
  in
  FStar.Classical.forall_intro (FStar.Classical.move_requires aux)

(** GCTR on a non-empty input is the concatenation of the processed
    blocks: one unfolding of [gctr], as a named equation. *)
val gctr_cons : encrypt:aes_encrypt_fn_full
    -> icb:seq UInt8.t{Seq.length icb = 16}
    -> plaintext:seq UInt8.t{Seq.length plaintext > 0}
    -> Lemma (gctr encrypt icb plaintext ==
                concat_blocks (gctr_process encrypt (split_blocks plaintext) icb))
let gctr_cons encrypt icb plaintext =
  split_blocks_bounded plaintext;
  ()

(** Characterize the split_blocks output structure: all blocks except possibly
    the last have length exactly 16, and all have length 1..16. *)
let rec split_blocks_structure
    (bs : seq UInt8.t)
    : Lemma
      (requires Seq.length bs > 0)
      (ensures block_structure (split_blocks bs))
      (decreases (Seq.length bs)) =
  if Seq.length bs <= 16 then begin
    split_blocks_single bs;
    block_structure_singleton bs
  end else begin
    let hd = Seq.slice bs 0 16 in
    let tl = Seq.slice bs 16 (Seq.length bs) in
    Seq.lemma_len_slice bs 0 16;
    Seq.lemma_len_slice bs 16 (Seq.length bs);
    assert (Seq.length hd = 16);
    assert (Seq.length tl > 0);
    assert (Seq.length tl < Seq.length bs);
    split_blocks_structure tl;
    split_blocks_cons bs;
    block_structure_cons hd (split_blocks tl)
  end

(** Key lemma: split_blocks (concat_blocks blocks) == blocks
    when blocks satisfy the split_blocks structure (all but last = 16 bytes,
    all 1..16 bytes, non-empty list).
    Proof by induction on the block list.  A single block may have any
    length 1..16, so the singleton list is handled separately. *)
let rec split_blocks_concat_roundtrip
    (blocks : list (seq UInt8.t))
    : Lemma
      (requires block_structure blocks)
      (ensures split_blocks (concat_blocks blocks) == blocks)
      (decreases blocks) =
  match blocks with
  | [] -> ()
  | hd :: tl ->
    length_cons hd tl;
    if List.Tot.length tl = 0 then begin
      list_length_zero tl;
      assert (blocks == [hd]);
      concat_blocks_singleton hd;
      block_structure_block hd tl;
      assert (Seq.length hd >= 1);
      split_blocks_single hd
    end else begin
      list_length_pos tl;
      block_structure_head hd tl;
      block_structure_tail hd tl;
      split_blocks_concat_roundtrip tl;
      concat_blocks_cons hd tl;
      concat_blocks_length_pos tl;
      let cat_tl = concat_blocks tl in
      let cat_all = concat_blocks blocks in
      assert (cat_all == Seq.append hd cat_tl);
      Seq.lemma_len_append hd cat_tl;
      assert (Seq.length cat_all > 16);
      (* the concatenation takes the third branch of split_blocks *)
      split_blocks_cons cat_all;
      Seq.lemma_len_slice cat_all 0 16;
      (* its first 16 bytes are hd *)
      let aux1 (k:nat{k < 16})
        : Lemma (Seq.index (Seq.slice cat_all 0 16) k == Seq.index hd k) =
        Seq.lemma_index_slice cat_all 0 16 k;
        Seq.lemma_index_app1 hd cat_tl k
      in
      FStar.Classical.forall_intro (FStar.Classical.move_requires aux1);
      Seq.lemma_eq_intro (Seq.slice cat_all 0 16) hd;
      (* its remaining bytes are cat_tl *)
      Seq.lemma_len_slice cat_all 16 (Seq.length cat_all);
      let aux2 (k:nat{k < Seq.length cat_tl})
        : Lemma (Seq.index (Seq.slice cat_all 16 (Seq.length cat_all)) k
                   == Seq.index cat_tl k) =
        Seq.lemma_index_slice cat_all 16 (Seq.length cat_all) k;
        Seq.lemma_index_app2 hd cat_tl (k + 16)
      in
      FStar.Classical.forall_intro (FStar.Classical.move_requires aux2);
      Seq.lemma_eq_intro (Seq.slice cat_all 16 (Seq.length cat_all)) cat_tl;
      assert (split_blocks cat_all == hd :: split_blocks cat_tl);
      assert (split_blocks cat_tl == tl);
      assert (split_blocks cat_all == hd :: tl)
    end

(** gctr_process output has the split_blocks structure when the input does.
    No induction is needed: the output has as many blocks as the input, of
    the same lengths ([gctr_process_lengths]), and the structure is a
    statement about lengths only ([block_structure_lengths]). *)
val gctr_process_preserves_structure
    (encrypt : aes_encrypt_fn_full)
    (bs : list (seq UInt8.t))
    (cb : seq UInt8.t{Seq.length cb = 16})
    : Lemma
      (requires (
        all_blocks_bounded bs /\
        bs =!= [] /\
        (forall (i:nat{i < List.Tot.length bs - 1}).
          Seq.length (List.Tot.index bs i) = 16) /\
        (let last = List.Tot.index bs (List.Tot.length bs - 1) in
          Seq.length last >= 1 /\ Seq.length last <= 16)))
      (ensures (
        let rs = gctr_process encrypt bs cb in
        rs =!= [] /\
        (forall (i:nat{i < List.Tot.length rs - 1}).
          Seq.length (List.Tot.index rs i) = 16) /\
        (let last = List.Tot.index rs (List.Tot.length rs - 1) in
          Seq.length last >= 1 /\ Seq.length last <= 16)))
let gctr_process_preserves_structure encrypt bs cb =
  gctr_process_lengths encrypt bs cb;
  block_structure_lengths bs (gctr_process encrypt bs cb)

(** Splitting and re-concatenating is the identity *)
#push-options "--z3rlimit 300 --fuel 2 --ifuel 1"
let rec split_blocks_concat_inverse (bs : seq UInt8.t)
    : Lemma
      (ensures concat_blocks (split_blocks bs) == bs)
      (decreases (Seq.length bs)) =
  if Seq.length bs = 0 then
    Seq.lemma_eq_intro (concat_blocks (split_blocks bs)) bs
  else if Seq.length bs <= 16 then begin
    (* split_blocks bs = [bs], concat_blocks [bs] = append empty bs = bs *)
    Seq.append_empty_l bs;
    Seq.lemma_eq_intro (concat_blocks [bs]) bs
  end else begin
    let hd = Seq.slice bs 0 16 in
    let tl = Seq.slice bs 16 (Seq.length bs) in
    Seq.lemma_len_slice bs 0 16;
    Seq.lemma_len_slice bs 16 (Seq.length bs);
    split_blocks_concat_inverse tl;
    (* split_blocks bs = hd :: split_blocks tl *)
    (* concat_blocks (hd :: split_blocks tl) = append hd (concat_blocks (split_blocks tl))
                                              = append hd tl = bs *)
    fold_append_acc Seq.empty (hd :: split_blocks tl);
    Seq.append_empty_l hd;
    fold_append_acc hd (split_blocks tl);
    (* concat_blocks (split_blocks tl) == tl by IH *)
    assert (concat_blocks (split_blocks tl) == tl);
    (* So concat_blocks (hd :: split_blocks tl) == append hd tl *)
    (* append hd tl == bs since hd = slice 0 16, tl = slice 16 len *)
    Seq.lemma_eq_intro (Seq.append hd tl) bs
  end
#pop-options

(** Main theorem: GCTR is its own inverse *)
val gctr_involutive : encrypt:aes_encrypt_fn_full
    -> icb:seq UInt8.t{Seq.length icb = 16}
    -> plaintext:seq UInt8.t
    -> Lemma (gctr encrypt icb (gctr encrypt icb plaintext) == plaintext)
let gctr_involutive encrypt icb plaintext =
  if Seq.length plaintext = 0 then begin
    (* a sequence of length zero is the empty sequence, and GCTR of the
       empty sequence is the empty sequence *)
    Seq.lemma_eq_intro plaintext (Seq.empty #UInt8.t);
    gctr_empty encrypt icb
  end else begin
    let blocks = split_blocks plaintext in
    split_blocks_nonempty plaintext;
    split_blocks_structure plaintext;
    let ct_blocks = gctr_process encrypt blocks icb in
    gctr_process_preserves_structure encrypt blocks icb;
    split_blocks_concat_roundtrip ct_blocks;
    gctr_process_involutive encrypt blocks icb;
    (* ct is the concatenation of the processed blocks ... *)
    gctr_cons encrypt icb plaintext;
    gctr_length encrypt icb plaintext;
    (* ... so splitting it again recovers those blocks *)
    assert (split_blocks (gctr encrypt icb plaintext) == ct_blocks);
    (* and the second pass concatenates the restored blocks *)
    gctr_cons encrypt icb (gctr encrypt icb plaintext);
    assert (gctr encrypt icb (gctr encrypt icb plaintext) == concat_blocks blocks);
    split_blocks_concat_inverse plaintext
  end

(** -------------------------------------------------------------------- **)
(** SP 800-38D Section 7.1 -- GCM-AE (Authenticated Encryption)         **)
(** -------------------------------------------------------------------- **)

(** The hash subkey H = E_K(0^128). *)
let gcm_hash_subkey (encrypt : aes_encrypt_fn_full) : Spec.GaloisField.gf128 =
  let zero_block : (s:seq UInt8.t{Seq.length s = 16}) = Seq.create 16 0uy in
  Spec.GaloisField.bs_to_gf (encrypt zero_block)

(** The GHASH input pad(A) || pad(C) || len64(A) || len64(C).  Its length
    is a multiple of 16 ([ghash_input_mod16]). *)
let gcm_ghash_input
    (aad : seq UInt8.t{Seq.length aad * 8 < pow2 64})
    (ct : seq UInt8.t{Seq.length ct * 8 < pow2 64})
  : (input:seq UInt8.t{Seq.length input % 16 = 0}) =
  let len_a = UInt64.uint_to_t (Seq.length aad * 8) in
  let len_c = UInt64.uint_to_t (Seq.length ct * 8) in
  let input = Seq.append (pad_to_16 aad)
                (Seq.append (pad_to_16 ct)
                            (Seq.append (uint64_to_be_bytes len_a)
                                        (uint64_to_be_bytes len_c))) in
  ghash_input_mod16 (pad_to_16 aad) (pad_to_16 ct)
                    (uint64_to_be_bytes len_a) (uint64_to_be_bytes len_c);
  input

(** The authentication tag T = MSB_128(GCTR_K(J0, S)) with
    S = GHASH_H(gcm_ghash_input A C), i.e. S XOR E_K(J0), truncated to
    tag_size = 16 bytes. *)
val gcm_tag : encrypt:aes_encrypt_fn_full
    -> nonce:seq UInt8.t{Seq.length nonce = nonce_size}
    -> aad:seq UInt8.t{Seq.length aad * 8 < pow2 64}
    -> ct:seq UInt8.t{Seq.length ct * 8 < pow2 64}
    -> Tot (t:seq UInt8.t{Seq.length t = tag_size})
let gcm_tag encrypt nonce aad ct =
  let h = gcm_hash_subkey encrypt in
  let j0 = make_j0 nonce in
  let s = ghash h (gcm_ghash_input aad ct) in
  let full = xor_bytes (Spec.GaloisField.gf_to_bs s) (encrypt j0) in
  Seq.lemma_len_slice full 0 tag_size;
  Seq.slice full 0 tag_size

(** Result of GCM encryption: the ciphertext, as long as the plaintext
    and within the SP 800-38D 64-bit bound, and the full tag. *)
type gcm_result (plaintext : seq UInt8.t) = {
  ct : c:seq UInt8.t{Seq.length c = Seq.length plaintext /\
                     Seq.length c * 8 < pow2 64};
  tag : t:seq UInt8.t{Seq.length t = tag_size};
}

(** GCM authenticated encryption (SP 800-38D Algorithm 4.1).  The key is
    carried for interface compatibility only; [encrypt] is the block
    cipher already keyed with it. *)
let gcm_encrypt (encrypt : aes_encrypt_fn_full)
                (key : seq UInt8.t{Seq.length key = key_size})
                (nonce : seq UInt8.t{Seq.length nonce = nonce_size})
                (aad : seq UInt8.t{Seq.length aad * 8 < pow2 64})
                (plaintext : seq UInt8.t{Seq.length plaintext * 8 < pow2 64})
    : Tot (gcm_result plaintext) =
  (* Step 2: J0 = nonce || 0x00000001 *)
  let j0 = make_j0 nonce in
  (* Step 3: C = GCTR_K(inc32(J0), P).  gctr is length-preserving, so the
     64-bit bound carries over from the plaintext to the ciphertext. *)
  let ct = gctr encrypt (incr32 j0) plaintext in
  gctr_length encrypt (incr32 j0) plaintext;
  (* Steps 1, 4, 5, 6: the tag over pad(A) || pad(C) || len(A) || len(C) *)
  { ct = ct; tag = gcm_tag encrypt nonce aad ct }

(** -------------------------------------------------------------------- **)
(** SP 800-38D Section 7.2 -- GCM-AD (Authenticated Decryption)         **)
(** -------------------------------------------------------------------- **)

(** Constant-time byte comparison accumulator loop (top-level for proof access) *)
let rec constant_eq_go (a b : seq UInt8.t{Seq.length a = Seq.length b})
    (i : nat) (acc : UInt8.t)
    : Tot UInt8.t (decreases (Seq.length a - i)) =
  if i >= Seq.length a then acc
  else constant_eq_go a b (i + 1) (UInt8.logor acc
                     (UInt8.logxor (Seq.index a i) (Seq.index b i)))

(** Constant-time byte sequence equality *)
let constant_eq (a b : seq UInt8.t{Seq.length a = Seq.length b}) : bool =
  UInt8.v (constant_eq_go a b 0 0uy) = 0

(** Recompute the tag over A and C, accept only when it equals the tag
    that was sent, and then GCTR the ciphertext. *)
let gcm_decrypt (encrypt : aes_encrypt_fn_full)
                (key : seq UInt8.t{Seq.length key = key_size})
                (nonce : seq UInt8.t{Seq.length nonce = nonce_size})
                (aad : seq UInt8.t{Seq.length aad * 8 < pow2 64})
                (ct : seq UInt8.t{Seq.length ct * 8 < pow2 64})
                (tag : seq UInt8.t{Seq.length tag = tag_size})
    : option (seq UInt8.t) =
  if constant_eq tag (gcm_tag encrypt nonce aad ct)
  then Some (gctr encrypt (incr32 (make_j0 nonce)) ct)
  else None

(** -------------------------------------------------------------------- **)
(** Correctness properties                                               **)
(** -------------------------------------------------------------------- **)

(** Sub-lemma: gcm_encrypt returns a ciphertext as long as the plaintext
    and a tag of exactly tag_size bytes.  Both are field refinements of
    the result record of [gcm_encrypt]. *)
val gcm_encrypt_tag_length :
    encrypt:aes_encrypt_fn_full
    -> key:seq UInt8.t{Seq.length key = key_size}
    -> nonce:seq UInt8.t{Seq.length nonce = nonce_size}
    -> aad:seq UInt8.t{Seq.length aad * 8 < pow2 64}
    -> pt:seq UInt8.t{Seq.length pt * 8 < pow2 64}
    -> Lemma (
        let r = gcm_encrypt encrypt key nonce aad pt in
        Seq.length r.ct = Seq.length pt /\ Seq.length r.tag = tag_size)
let gcm_encrypt_tag_length encrypt key nonce aad pt = ()

(** Invariant: constant_eq_go a b i acc = 0 iff acc = 0 and a[i..] == b[i..] *)

(** A byte is zero exactly when its value is ([UInt8.v] is injective and
    [UInt8.v 0uy = 0]). *)
private val v_zero_iff : z:UInt8.t -> Lemma (UInt8.v z = 0 <==> z == 0uy)
let v_zero_iff z =
  if UInt8.v z = 0 then UInt8.v_inj z 0uy
  else ()

(** Helper: logor acc x = 0 iff acc = 0 and x = 0.
    An OR is at least each of its operands ([U.logor_ge]), so it is zero
    only when both operands are; conversely [0uy] OR [0uy] is [0uy]
    ([F.v_logor_0]). *)
private val logor_zero_iff : acc:UInt8.t -> x:UInt8.t
    -> Lemma (UInt8.v (UInt8.logor acc x) = 0 <==> (UInt8.v acc = 0 /\ UInt8.v x = 0))
let logor_zero_iff acc x =
  F.v_logor acc x;
  U.logor_ge #8 (UInt8.v acc) (UInt8.v x);
  if UInt8.v acc = 0 && UInt8.v x = 0 then begin
    v_zero_iff acc;
    v_zero_iff x;
    F.v_logor_0 0uy
  end else ()

(** Helper: logxor a b = 0 iff a = b.  The XOR of two distinct bytes is
    nonzero ([U.logxor_neq_nonzero]); conversely [b] XOR [b] is [0uy]
    ([F.v_logxor_self]). *)
private val logxor_zero_iff : a:UInt8.t -> b:UInt8.t
    -> Lemma (UInt8.v (UInt8.logxor a b) = 0 <==> a == b)
let logxor_zero_iff a b =
  F.v_logxor a b;
  if UInt8.v a = UInt8.v b then begin
    UInt8.v_inj a b;
    F.v_logxor_self b
  end else begin
    U.logxor_neq_nonzero #8 (UInt8.v a) (UInt8.v b);
    ()
  end

(** Main induction: constant_eq_go a b i acc = 0 <==> acc = 0 /\ Seq.equal (slice a i n) (slice b i n) *)
#push-options "--z3rlimit 300 --fuel 1 --ifuel 0"
private let rec constant_eq_go_spec
    (a b : seq UInt8.t{Seq.length a = Seq.length b})
    (i : nat{i <= Seq.length a})
    (acc : UInt8.t)
    : Lemma
      (ensures (UInt8.v (constant_eq_go a b i acc) = 0 <==>
                (UInt8.v acc = 0 /\
                 (forall (j:nat{j >= i /\ j < Seq.length a}).
                   Seq.index a j == Seq.index b j))))
      (decreases (Seq.length a - i)) =
  if i >= Seq.length a then ()
  else begin
    let x = UInt8.logxor (Seq.index a i) (Seq.index b i) in
    let acc' = UInt8.logor acc x in
    logor_zero_iff acc x;
    logxor_zero_iff (Seq.index a i) (Seq.index b i);
    constant_eq_go_spec a b (i + 1) acc'
  end
#pop-options

val constant_eq_correct :
    a:seq UInt8.t
    -> b:seq UInt8.t{Seq.length b = Seq.length a}
    -> Lemma ((constant_eq a b = true) <==> (a == b))
#push-options "--z3rlimit 300"
let constant_eq_correct a b =
  constant_eq_go_spec a b 0 0uy;
  (* constant_eq_go_spec gives, for the whole sequences:
     constant_eq a b = true <==> forall j in [0,len). index a j == index b j
     Forward direction: under [constant_eq a b = true] every byte is equal
     and the lengths agree, so [a == b] by extensionality (Seq.lemma_eq_intro).
     Backward direction: under [constant_eq a b = false] the sequences differ:
     were [a == b], every byte would be equal and the accumulator zero. *)
  if constant_eq a b
  then Seq.lemma_eq_intro a b
  else ()
#pop-options

(** Sub-lemma: constant_eq returns false on distinct inputs of equal length.
    Directly dual to constant_eq_correct. *)
val constant_eq_neq :
    a:seq UInt8.t
    -> b:seq UInt8.t{Seq.length b = Seq.length a}
    -> Lemma (requires a =!= b)
             (ensures not (constant_eq a b))
let constant_eq_neq a b =
  (* From constant_eq_correct: constant_eq a b = true <==> a == b.
     Contrapositive: a =!= b ==> constant_eq a b <> true.
     Since constant_eq returns bool, <> true is = false, i.e. not (constant_eq a b). *)
  constant_eq_correct a b

(** Sub-lemma: decrypting with the tag that gcm_encrypt computed returns
    the plaintext.  Both functions build the tag with the same term
    [gcm_tag encrypt nonce aad ct], so the comparison is between two
    identical sequences, and GCTR is its own inverse ([gctr_involutive]). *)
#push-options "--z3rlimit 300 --fuel 1 --ifuel 0"
private val gcm_decrypt_reencrypt :
    encrypt:aes_encrypt_fn_full
    -> key:seq UInt8.t{Seq.length key = key_size}
    -> nonce:seq UInt8.t{Seq.length nonce = nonce_size}
    -> aad:seq UInt8.t{Seq.length aad * 8 < pow2 64}
    -> pt:seq UInt8.t{Seq.length pt * 8 < pow2 64}
    -> Lemma (
        let r = gcm_encrypt encrypt key nonce aad pt in
        gcm_decrypt encrypt key nonce aad r.ct r.tag == Some pt)
private let gcm_decrypt_reencrypt encrypt key nonce aad pt =
  let icb = incr32 (make_j0 nonce) in
  let ct = gctr encrypt icb pt in
  gctr_length encrypt icb pt;
  constant_eq_correct (gcm_tag encrypt nonce aad ct) (gcm_tag encrypt nonce aad ct);
  gctr_involutive encrypt icb pt;
  ()
#pop-options

(** Sub-lemma: a tag other than the one gcm_encrypt computed for (nonce,
    aad, ct) is rejected. *)
val gcm_decrypt_reject :
    encrypt:aes_encrypt_fn_full
    -> key:seq UInt8.t{Seq.length key = key_size}
    -> nonce:seq UInt8.t{Seq.length nonce = nonce_size}
    -> aad:seq UInt8.t{Seq.length aad * 8 < pow2 64}
    -> ct:seq UInt8.t{Seq.length ct * 8 < pow2 64}
    -> bad_tag:seq UInt8.t{Seq.length bad_tag = tag_size}
    -> Lemma (requires bad_tag =!= gcm_tag encrypt nonce aad ct)
             (ensures gcm_decrypt encrypt key nonce aad ct bad_tag == None)
let gcm_decrypt_reject encrypt key nonce aad ct bad_tag =
  constant_eq_neq bad_tag (gcm_tag encrypt nonce aad ct)

(** Encryption followed by decryption recovers the plaintext:
      (1) the tag has length tag_size (gcm_encrypt_tag_length);
      (2) decrypting with that tag returns the plaintext
          (gcm_decrypt_reencrypt). *)
val gcm_roundtrip :
    encrypt:aes_encrypt_fn_full
    -> key:seq UInt8.t{Seq.length key = key_size}
    -> nonce:seq UInt8.t{Seq.length nonce = nonce_size}
    -> aad:seq UInt8.t
    -> pt:seq UInt8.t
    -> Lemma (requires (Seq.length pt * 8 < pow2 64 /\ Seq.length aad * 8 < pow2 64))
             (ensures (
               let r = gcm_encrypt encrypt key nonce aad pt in
               Seq.length r.tag = tag_size /\
               gcm_decrypt encrypt key nonce aad r.ct r.tag == Some pt))
let gcm_roundtrip encrypt key nonce aad pt =
  gcm_encrypt_tag_length encrypt key nonce aad pt;
  gcm_decrypt_reencrypt encrypt key nonce aad pt

(** Tag tampering is detected: a tag other than the one gcm_encrypt computed
    makes decryption fail.  gcm_decrypt compares against the same
    [gcm_tag] term that gcm_encrypt returns, so [gcm_decrypt_reject]
    applies. *)
#push-options "--z3rlimit 300 --fuel 1 --ifuel 0"
val gcm_tag_integrity :
    encrypt:aes_encrypt_fn_full
    -> key:seq UInt8.t{Seq.length key = key_size}
    -> nonce:seq UInt8.t{Seq.length nonce = nonce_size}
    -> aad:seq UInt8.t
    -> pt:seq UInt8.t
    -> bad_tag:seq UInt8.t{Seq.length bad_tag = tag_size}
    -> Lemma (requires (
        Seq.length pt * 8 < pow2 64 /\ Seq.length aad * 8 < pow2 64 /\
        (let r = gcm_encrypt encrypt key nonce aad pt in
         bad_tag =!= r.tag)))
      (ensures (
        let r = gcm_encrypt encrypt key nonce aad pt in
        gcm_decrypt encrypt key nonce aad r.ct bad_tag == None))
let gcm_tag_integrity encrypt key nonce aad pt bad_tag =
  let icb = incr32 (make_j0 nonce) in
  let ct = gctr encrypt icb pt in
  gctr_length encrypt icb pt;
  (* gcm_encrypt returns the record {ct; tag = gcm_tag encrypt nonce aad
     ct}, so the hypothesis says bad_tag =!= gcm_tag encrypt nonce aad ct *)
  assert (gcm_encrypt encrypt key nonce aad pt ==
            { ct = ct; tag = gcm_tag encrypt nonce aad ct });
  gcm_decrypt_reject encrypt key nonce aad ct bad_tag
#pop-options

(** GHASH linearity: GHASH_H(X XOR Y) = GHASH_H(X) XOR GHASH_H(Y)
    when X and Y have the same length.
    Proof by induction over 16-byte blocks, using:
      - gf_mul_distributive: gf_mul (gf_xor a b) h == gf_xor (gf_mul a h) (gf_mul b h)
      - gf_xor_assoc: associativity of XOR in GF(2^128)
    The inner GHASH loop computes Y_i = (Y_{i-1} XOR X_i) * H.
    With XOR inputs: Y_i^{xy} = (Y_{i-1}^{xy} XOR (X_i XOR Y_i)) * H
    By IH: Y_{i-1}^{xy} = gf_xor Y_{i-1}^x Y_{i-1}^y
    Then: (gf_xor (gf_xor Y^x Y^y) (gf_xor X_i Y_i)) * H
        = (gf_xor (gf_xor Y^x X_i) (gf_xor Y^y Y_i)) * H   [by XOR assoc/comm]
        = gf_xor ((gf_xor Y^x X_i) * H) ((gf_xor Y^y Y_i) * H)  [by distributivity]
        = gf_xor Y_i^x Y_i^y *)

(** Helper: bs_to_gf of byte-XOR equals gf_xor of bs_to_gf.
    This is the byte-level homomorphism: XORing bytes then interpreting as
    a GF(2^128) element equals interpreting individually then XORing.
    Proof: [Spec.GaloisField.be_bytes_to_uint64] is a weighted byte sum
    ([bs_sum], [be_bytes_to_uint64_bs_sum]); the XOR of two such sums is
    the XOR of the top bytes times [pow2 (8 * (k - 1))] plus the XOR of the
    sums of the remaining bytes ([xor_split]); induction over the bytes
    ([bs_sum_xor]).  Every step is a named lemma: the solver unfolds
    nothing but the two branches of [bs_sum]. *)
(* [set-options], not a push: this is the last section of the module, and a
   module that ends with [#pop-options] reports Warning 361 (its interface
   phase does not see the trailing directive), measured 2026-12-11. *)
#set-options "--z3rlimit 600 --fuel 0 --ifuel 0"

(** 64-bit machine words, as bounded integers.)
type word64 : Type = U.uint_t 64

(** [bs_sum b i k]: the big-endian value of the [k] bytes of [b] from [i]. *)
private let rec bs_sum (b : seq UInt8.t) (i : nat) (k : nat{i + k <= Seq.length b})
  : Tot nat (decreases k) =
  if k = 0 then 0
  else UInt8.v (Seq.index b i) * pow2 (8 * (k - 1)) + bs_sum b (i + 1) (k - 1)

(** The two branches of [bs_sum], as named equations. *)
#push-options "--fuel 1 --ifuel 0"
private val bs_sum_nil : b:seq UInt8.t -> i:nat{i <= Seq.length b}
  -> Lemma (bs_sum b i 0 == 0)
private let bs_sum_nil b i = ()

private val bs_sum_cons : b:seq UInt8.t -> i:nat -> k:pos{i + k <= Seq.length b}
  -> Lemma (bs_sum b i k ==
              UInt8.v (Seq.index b i) * pow2 (8 * (k - 1)) + bs_sum b (i + 1) (k - 1))
private let bs_sum_cons b i k = ()
#pop-options

(** A sum of [k] bytes is below [pow2 (8 * k)]. *)
private let rec bs_sum_bound (b : seq UInt8.t) (i : nat) (k : nat{i + k <= Seq.length b})
  : Lemma (bs_sum b i k < pow2 (8 * k)) (decreases k) =
  if k = 0 then begin
    bs_sum_nil b i;
    U.pow2_values 0
  end else begin
    bs_sum_cons b i k;
    bs_sum_bound b (i + 1) (k - 1);
    U.pow2_values 8;
    M.pow2_plus (8 * (k - 1)) 8
  end

(** The low [m] bits of a XOR are the XOR of the low bits: [U.logand_mask]
    turns the mask into a remainder and [F.logxor_mod_pow2] distributes
    the XOR under the mask. *)
private val xor_low : X:word64 -> Y:word64 -> xl:word64 -> yl:word64 -> m:pos{m < 64}
  -> Lemma (requires (pow2 m < pow2 64 /\ X % pow2 m == xl /\ Y % pow2 m == yl))
           (ensures U.logand (U.logxor X Y) (pow2 m - 1) == U.logxor xl yl)
private let xor_low X Y xl yl m =
  U.logand_mask #64 X m;
  U.logand_mask #64 Y m;
  F.logxor_mod_pow2 #64 X Y m

(** A XOR splits along [X = x * pow2 m + xl], [Y = y * pow2 m + yl] with
    low parts below [pow2 m]: the quotient by [pow2 m] is the XOR of the
    quotients ([U.shift_right_logxor_lemma]) and the remainder is the XOR
    of the remainders ([xor_low]). *)
private val xor_split : X:word64 -> Y:word64 -> x:word64 -> y:word64
  -> xl:word64 -> yl:word64 -> m:pos{m < 64}
  -> Lemma (requires (xl < pow2 m /\ yl < pow2 m /\
                      X = x * pow2 m + xl /\ Y = y * pow2 m + yl))
           (ensures U.logxor X Y = U.logxor x y * pow2 m + U.logxor xl yl)
private let xor_split X Y x y xl yl m =
  let p : pos = pow2 m in
  F.pow2_lt #64 m;
  M.lemma_mod_plus xl x p;
  M.small_mod xl p;
  M.lemma_mod_plus yl y p;
  M.small_mod yl p;
  xor_low X Y xl yl m;
  U.shift_right_logxor_lemma #64 X Y m;
  U.shift_right_value_lemma #64 (U.logxor X Y) m;
  U.shift_right_value_lemma #64 X m;
  U.shift_right_value_lemma #64 Y m;
  M.lemma_div_plus xl x p;
  M.small_div xl p;
  M.lemma_div_plus yl y p;
  M.small_div yl p;
  U.logand_mask #64 (U.logxor X Y) m;
  M.lemma_div_mod (U.logxor X Y) p

(** Width bridge: a byte widened to a 64-bit word (the proof of
    [F.nth_widen8_32] at width 64; the index facts come from the
    [FStar.Seq.Base] lemmas, no definition is unfolded by the solver). *)
#push-options "--fuel 1 --ifuel 0"
private val nth_widen8_64 : b:UInt8.t -> i:nat{i < 64}
  -> Lemma (U.nth #64 (UInt64.v (FStar.Int.Cast.uint8_to_uint64 b)) i
            == (if i < 56 then false else U.nth #8 (UInt8.v b) (i - 56)))
private let nth_widen8_64 b i =
  let v8 = UInt8.v b in
  U.lemma_zero_extends #8 56 v8;
  (* definition of [zero_extends]: 56 zero bits, then the byte's bits *)
  assert_norm (U.zero_extends #8 56 v8
               == U.from_vec #64 (Seq.append (Seq.create 56 false) (U.to_vec #8 v8)));
  Seq.lemma_create_len #bool 56 false;
  Seq.lemma_len_append (Seq.create 56 false) (U.to_vec #8 v8);
  U.inverse_aux #64 (Seq.append (Seq.create 56 false) (U.to_vec #8 v8)) i;
  if i < 56 then begin
    Seq.lemma_index_app1 (Seq.create 56 false) (U.to_vec #8 v8) i;
    Seq.lemma_index_create #bool 56 false i
  end else begin
    Seq.lemma_index_app2 (Seq.create 56 false) (U.to_vec #8 v8) i
  end

(** XOR of two widened bytes is the widening of their byte-level XOR
    (the proof of [F.logxor_widen8_32] at width 64). *)
private val logxor_widen8_64 : b1:UInt8.t -> b2:UInt8.t
  -> Lemma (U.logxor #64 (UInt64.v (FStar.Int.Cast.uint8_to_uint64 b1))
                        (UInt64.v (FStar.Int.Cast.uint8_to_uint64 b2))
            == UInt64.v (FStar.Int.Cast.uint8_to_uint64 (UInt8.logxor b1 b2)))
private let logxor_widen8_64 b1 b2 =
  let r = UInt8.logxor b1 b2 in
  let lem (i:nat{i < 64})
    : Lemma (U.nth #64 (U.logxor #64 (UInt64.v (FStar.Int.Cast.uint8_to_uint64 b1))
                                      (UInt64.v (FStar.Int.Cast.uint8_to_uint64 b2))) i
             = U.nth #64 (UInt64.v (FStar.Int.Cast.uint8_to_uint64 r)) i) =
    U.logxor_definition #64 (UInt64.v (FStar.Int.Cast.uint8_to_uint64 b1))
                        (UInt64.v (FStar.Int.Cast.uint8_to_uint64 b2)) i;
    nth_widen8_64 b1 i;
    nth_widen8_64 b2 i;
    nth_widen8_64 r i;
    (if i < 56 then () else U.logxor_definition #8 (UInt8.v b1) (UInt8.v b2) (i - 56))
  in
  F.nth_ext #64 (U.logxor #64 (UInt64.v (FStar.Int.Cast.uint8_to_uint64 b1))
                           (UInt64.v (FStar.Int.Cast.uint8_to_uint64 b2)))
            (UInt64.v (FStar.Int.Cast.uint8_to_uint64 r)) lem
#pop-options

(** XOR of two byte sums over the bytes where [c] is the byte-wise XOR of
    [a] and [b].  Induction on the number of bytes [k]: each sum is its top
    byte times [pow2 (8 * (k - 1))] plus the sum of the remaining bytes, so
    [xor_split] applies, and the remaining sums are related by the
    induction hypothesis. *)
private let rec bs_sum_xor (a b c : seq UInt8.t) (i : nat)
    (k : nat{i + k <= Seq.length a /\ i + k <= Seq.length b /\ i + k <= Seq.length c})
  : Lemma (
      requires (
        k <= 8 /\
        bs_sum a i k < pow2 64 /\
        bs_sum b i k < pow2 64 /\
        (forall (j:nat{i <= j /\ j < i + k}).
          {:pattern (Seq.index a j); (Seq.index b j); (Seq.index c j)}
          UInt64.v (FStar.Int.Cast.uint8_to_uint64 (Seq.index c j)) ==
          U.logxor (UInt64.v (FStar.Int.Cast.uint8_to_uint64 (Seq.index a j)))
                   (UInt64.v (FStar.Int.Cast.uint8_to_uint64 (Seq.index b j))))))
      (ensures U.logxor (bs_sum a i k) (bs_sum b i k) == bs_sum c i k)
      (decreases k) =
  if k = 0 then begin
    bs_sum_nil a i;
    bs_sum_nil b i;
    bs_sum_nil c i;
    F.xor_bit_00 #64 0 0
  end else if k = 1 then begin
    bs_sum_cons a i 1;
    bs_sum_cons b i 1;
    bs_sum_cons c i 1;
    bs_sum_nil a (i + 1);
    bs_sum_nil b (i + 1);
    bs_sum_nil c (i + 1);
    U.pow2_values 0;
    F.v_widen64 (Seq.index a i);
    F.v_widen64 (Seq.index b i);
    F.v_widen64 (Seq.index c i)
  end else begin
    let m : pos = 8 * (k - 1) in
    bs_sum_cons a i k;
    bs_sum_cons b i k;
    bs_sum_cons c i k;
    bs_sum_bound a (i + 1) (k - 1);
    bs_sum_bound b (i + 1) (k - 1);
    M.pow2_lt_compat 64 (8 * (k - 1));
    F.pow2_lt #64 8;
    F.v_widen64 (Seq.index a i);
    F.v_widen64 (Seq.index b i);
    F.v_widen64 (Seq.index c i);
    (* the induction hypothesis is stated with its precondition, so it is
       turned into the quantified premise of the recursive call *)
    let aux (j:nat{i + 1 <= j /\ j < i + 1 + (k - 1)})
      : Lemma (UInt64.v (FStar.Int.Cast.uint8_to_uint64 (Seq.index c j)) ==
               U.logxor (UInt64.v (FStar.Int.Cast.uint8_to_uint64 (Seq.index a j)))
                        (UInt64.v (FStar.Int.Cast.uint8_to_uint64 (Seq.index b j)))) =
      ()
    in
    FStar.Classical.forall_intro (FStar.Classical.move_requires aux);
    bs_sum_xor a b c (i + 1) (k - 1);
    xor_split (bs_sum a i k) (bs_sum b i k)
      (UInt8.v (Seq.index a i)) (UInt8.v (Seq.index b i))
      (bs_sum a (i + 1) (k - 1)) (bs_sum b (i + 1) (k - 1)) m
  end

(** The value of [be_bytes_to_uint64 b i] is the byte sum of its eight
    bytes ([Spec.GaloisField.v_be_bytes_to_uint64] gives the eight weighted
    bytes; [bs_sum_cons] unfolds [bs_sum] one byte at a time). *)
private val be_bytes_to_uint64_bs_sum : b:seq UInt8.t -> i:nat{i + 8 <= Seq.length b}
  -> Lemma (UInt64.v (Spec.GaloisField.be_bytes_to_uint64 b i) == bs_sum b i 8)
private let be_bytes_to_uint64_bs_sum b i =
  Spec.GaloisField.v_be_bytes_to_uint64 b i;
  F.pow2_byte64_positions ();
  U.pow2_values 0;
  bs_sum_cons b i 8;
  bs_sum_cons b (i + 1) 7;
  bs_sum_cons b (i + 2) 6;
  bs_sum_cons b (i + 3) 5;
  bs_sum_cons b (i + 4) 4;
  bs_sum_cons b (i + 5) 3;
  bs_sum_cons b (i + 6) 2;
  bs_sum_cons b (i + 7) 1;
  bs_sum_nil b (i + 8)

(** [be_bytes_to_uint64] commutes with the byte-wise XOR. *)
private val be_bytes_to_uint64_xor : b c d : seq UInt8.t
    -> i:nat{i + 8 <= Seq.length b /\ i + 8 <= Seq.length c /\ i + 8 <= Seq.length d}
  -> Lemma (
      requires (forall (j:nat{i <= j /\ j < i + 8}).
        {:pattern (Seq.index b j); (Seq.index c j); (Seq.index d j)}
        Seq.index d j == UInt8.logxor (Seq.index b j) (Seq.index c j)))
      (ensures UInt64.v (Spec.GaloisField.be_bytes_to_uint64 d i) ==
               U.logxor (UInt64.v (Spec.GaloisField.be_bytes_to_uint64 b i))
                        (UInt64.v (Spec.GaloisField.be_bytes_to_uint64 c i))))
private let be_bytes_to_uint64_xor b c d i =
  be_bytes_to_uint64_bs_sum b i;
  be_bytes_to_uint64_bs_sum c i;
  be_bytes_to_uint64_bs_sum d i;
  bs_sum_bound b i 8;
  bs_sum_bound c i 8;
  (* the bytes are widened bit by bit: XOR of the widened bytes is the
     widening of the byte XOR *)
  let aux (j:nat{i <= j /\ j < i + 8})
    : Lemma (UInt64.v (FStar.Int.Cast.uint8_to_uint64 (Seq.index d j)) ==
             U.logxor (UInt64.v (FStar.Int.Cast.uint8_to_uint64 (Seq.index b j)))
                      (UInt64.v (FStar.Int.Cast.uint8_to_uint64 (Seq.index c j)))) =
    logxor_widen8_64 (Seq.index b j) (Seq.index c j);
    assert (Seq.index d j == UInt8.logxor (Seq.index b j) (Seq.index c j))
  in
  FStar.Classical.forall_intro (FStar.Classical.move_requires aux);
  bs_sum_xor b c d i 8

private val bs_to_gf_xor :
    a:seq UInt8.t{Seq.length a = 16}
    -> b:seq UInt8.t{Seq.length b = 16}
    -> Lemma (
        let ab = Seq.init 16 (fun i -> UInt8.logxor (Seq.index a i) (Seq.index b i)) in
        Spec.GaloisField.bs_to_gf ab ==
        Spec.GaloisField.gf_xor (Spec.GaloisField.bs_to_gf a) (Spec.GaloisField.bs_to_gf b))
private let bs_to_gf_xor a b =
  let ab = Seq.init 16 (fun i -> UInt8.logxor (Seq.index a i) (Seq.index b i)) in
  (* byte i of ab is the XOR of the bytes *)
  let aux (j:nat{j < 16})
    : Lemma (Seq.index (Seq.init 16 (fun i -> UInt8.logxor (Seq.index a i) (Seq.index b i))) j
               == UInt8.logxor (Seq.index a j) (Seq.index b j)) =
    Seq.init_index_ 16 (fun i -> UInt8.logxor (Seq.index a i) (Seq.index b i)) j
  in
  FStar.Classical.forall_intro aux;
  (* each half of the GF(2^128) element is the XOR of the halves *)
  be_bytes_to_uint64_xor a b ab 0;
  be_bytes_to_uint64_xor a b ab 8;
  F.v64_logxor (Spec.GaloisField.be_bytes_to_uint64 a 0)
               (Spec.GaloisField.be_bytes_to_uint64 b 0);
  F.v64_logxor (Spec.GaloisField.be_bytes_to_uint64 a 8)
               (Spec.GaloisField.be_bytes_to_uint64 b 8);
  UInt64.v_inj (Spec.GaloisField.be_bytes_to_uint64 ab 0)
               (UInt64.logxor (Spec.GaloisField.be_bytes_to_uint64 a 0)
                              (Spec.GaloisField.be_bytes_to_uint64 b 0));
  UInt64.v_inj (Spec.GaloisField.be_bytes_to_uint64 ab 8)
               (UInt64.logxor (Spec.GaloisField.be_bytes_to_uint64 a 8)
                              (Spec.GaloisField.be_bytes_to_uint64 b 8))
