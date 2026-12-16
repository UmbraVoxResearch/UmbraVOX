(**
 * Spec.ChaCha20 -- Pure functional specification of ChaCha20 (RFC 8439)
 *
 * This module provides a complete specification of the ChaCha20 stream
 * cipher as defined in RFC 8439 Sections 2.1-2.4.  It mirrors the Haskell
 * implementation in src/UmbraVox/Crypto/Random.hs.
 *
 * Reference: RFC 8439 Sections 2.1, 2.2, 2.3, 2.4
 *)
module Spec.ChaCha20

#set-options "--z3rlimit 300 --fuel 4 --ifuel 2"

open FStar.Seq
open FStar.UInt8
open FStar.UInt32
open FStar.Mul

(** -------------------------------------------------------------------- **)
(** Constants                                                             **)
(** -------------------------------------------------------------------- **)

let block_size : nat = 64      (* 64 bytes = 512 bits per block *)
let key_size   : nat = 32      (* 256-bit key *)
let nonce_size : nat = 12      (* 96-bit nonce *)
let rounds     : nat = 20      (* 20 rounds = 10 double-rounds *)

(** "expand 32-byte k" as four little-endian 32-bit words. *)
let sigma0 : UInt32.t = 0x61707865ul   (* "expa" *)
let sigma1 : UInt32.t = 0x3320646eul   (* "nd 3" *)
let sigma2 : UInt32.t = 0x79622d32ul   (* "2-by" *)
let sigma3 : UInt32.t = 0x6b206574ul   (* "te k" *)

(** -------------------------------------------------------------------- **)
(** State type: 16 x UInt32                                               **)
(** -------------------------------------------------------------------- **)

type state = s:seq UInt32.t{length s = 16}

(** -------------------------------------------------------------------- **)
(** RFC 8439 Section 2.1 — Quarter round                                  **)
(** -------------------------------------------------------------------- **)

(** ROTL^n(x) = (x << n) OR (x >> (32 - n)), RFC 8439 Section 2.1 ("<<<"),
    used by the quarter round (2026-12-16; it replaced UInt32.rotate_left,
    the operator <<<^, which is the same function, proved below).  Why:
    UInt32.rotate_left does not reduce in the F* normaliser (it goes
    through FStar.UInt bit vectors), so assert_norm on a known-answer test
    fell to Z3 at every rotation; shifts and or are machine-integer
    primitives the normaliser evaluates. *)
(* Opaque to Z3, not to the normaliser: proofs see it only through
   rotl32_rotate_left, as they saw the rotation before. *)
[@@"opaque_to_smt"]
let rotl32 (x : UInt32.t) (n : UInt32.t{0 < UInt32.v n /\ UInt32.v n < 32}) : UInt32.t =
  UInt32.logor (UInt32.shift_left x n) (UInt32.shift_right x (UInt32.sub 32ul n))

(** rotl32 is UInt32.rotate_left: bit i of both sides is bit (i + n) % 32
    of x. *)
val rotl32_rotate_left : x:UInt32.t -> n:UInt32.t{0 < UInt32.v n /\ UInt32.v n < 32}
  -> Lemma (rotl32 x n == UInt32.rotate_left x n)
#push-options "--fuel 1 --ifuel 1 --z3rlimit 100"
let rotl32_rotate_left x n =
  reveal_opaque (`%rotl32) rotl32;
  let a = UInt32.v x in
  let k = UInt32.v n in
  let lhs = FStar.UInt.logor #32 (FStar.UInt.shift_left #32 a k)
                                (FStar.UInt.shift_right #32 a (32 - k)) in
  let rhs = FStar.UInt.rotate_left #32 a k in
  let aux (i : nat{i < 32}) : Lemma (FStar.UInt.nth #32 lhs i = FStar.UInt.nth #32 rhs i) =
    FStar.UInt.rotate_left_lemma #32 a k i
  in
  FStar.Classical.forall_intro aux;
  FStar.UInt.nth_lemma #32 lhs rhs;
  UInt32.v_inj (rotl32 x n) (UInt32.rotate_left x n)
#pop-options

(** The quarter round operates on four 32-bit words.
    a += b; d ^= a; d <<<= 16;
    c += d; b ^= c; b <<<= 12;
    a += b; d ^= a; d <<<= 8;
    c += d; b ^= c; b <<<= 7; *)
val quarter_round : UInt32.t -> UInt32.t -> UInt32.t -> UInt32.t
                 -> Tot (UInt32.t & UInt32.t & UInt32.t & UInt32.t)
let quarter_round a0 b0 c0 d0 =
  let a1 = a0 +%^ b0 in let d1 = rotl32 (d0 ^^ a1) 16ul in
  let c1 = c0 +%^ d1 in let b1 = rotl32 (b0 ^^ c1) 12ul in
  let a2 = a1 +%^ b1 in let d2 = rotl32 (d1 ^^ a2) 8ul  in
  let c2 = c1 +%^ d2 in let b2 = rotl32 (b1 ^^ c2) 7ul  in
  (a2, b2, c2, d2)

(** Quarter round test vector (RFC 8439 Section 2.1.1):
    Input:  (0x11111111, 0x01020304, 0x9b8d6f43, 0x01234567)
    Output: (0xea2a92f4, 0xcb1cf8ce, 0x4581472e, 0x5881c4bb) *)
(** KAT: Quarter round test vector (RFC 8439 Section 2.1.1).
    Normalization evaluates the 8 UInt32 operations in the quarter round. *)
val qr_test : unit ->
  Lemma (quarter_round 0x11111111ul 0x01020304ul 0x9b8d6f43ul 0x01234567ul
         = (0xea2a92f4ul, 0xcb1cf8ceul, 0x4581472eul, 0x5881c4bbul))
#push-options "--fuel 0 --ifuel 0 --z3rlimit 100000"
let qr_test () =
  assert_norm (quarter_round 0x11111111ul 0x01020304ul 0x9b8d6f43ul 0x01234567ul
               = (0xea2a92f4ul, 0xcb1cf8ceul, 0x4581472eul, 0x5881c4bbul))
#pop-options

(** -------------------------------------------------------------------- **)
(** Double round: column round + diagonal round                           **)
(** -------------------------------------------------------------------- **)

(** Helper: update four positions in a state via a quarter round.
    Returns the full updated state with positions ai, bi, ci, di replaced. *)
let state_qr (s : state)
             (ai : nat{ai < 16}) (bi : nat{bi < 16})
             (ci : nat{ci < 16}) (di : nat{di < 16}) : state =
  let (a', b', c', d') =
    quarter_round (index s ai) (index s bi) (index s ci) (index s di)
  in
  let s1 = upd s ai a' in
  let s2 = upd s1 bi b' in
  let s3 = upd s2 ci c' in
  upd s3 di d'

(** Apply quarter rounds to columns (0,4,8,12), (1,5,9,13),
    (2,6,10,14), (3,7,11,15), then diagonals (0,5,10,15),
    (1,6,11,12), (2,7,8,13), (3,4,9,14).
    This is a concrete definition; the previous stub was abstract. *)
val double_round : state -> Tot state
let double_round (s : state) : state =
  (* Column rounds *)
  let s1 = state_qr s  0  4  8 12 in
  let s2 = state_qr s1 1  5  9 13 in
  let s3 = state_qr s2 2  6 10 14 in
  let s4 = state_qr s3 3  7 11 15 in
  (* Diagonal rounds *)
  let s5 = state_qr s4  0  5 10 15 in
  let s6 = state_qr s5  1  6 11 12 in
  let s7 = state_qr s6  2  7  8 13 in
  state_qr s7 3  4  9 14

(** Lemma: state_qr preserves state length (16 words).
    Proof: upd preserves seq length; four upd calls on a length-16 seq
    yield a length-16 seq.  Z3 discharges via the refinement on Seq.upd. *)
val state_qr_preserves_length :
  s:state ->
  ai:nat{ai < 16} -> bi:nat{bi < 16} ->
  ci:nat{ci < 16} -> di:nat{di < 16} ->
  Lemma (length (state_qr s ai bi ci di) = 16)
let state_qr_preserves_length s ai bi ci di = ()

(** Lemma: double_round preserves state length.
    Proof: 8 applications of state_qr, each preserving length = 16.
    The type system already enforces state -> state, but this lemma
    makes the property explicit for downstream proof consumers. *)
val double_round_preserves_length :
  s:state -> Lemma (length (double_round s) = 16)
let double_round_preserves_length s = ()

(** Apply n double-rounds. *)
val n_double_rounds : n:nat -> state -> Tot state (decreases n)
let rec n_double_rounds n s =
  if n = 0 then s
  else n_double_rounds (n - 1) (double_round s)

(** Lemma: n_double_rounds preserves state length for any n.
    Proof: by induction on n; double_round preserves length at each step. *)
val n_double_rounds_preserves_length :
  n:nat -> s:state -> Lemma (ensures (length (n_double_rounds n s) = 16))
                            (decreases n)
let rec n_double_rounds_preserves_length n s =
  if n = 0 then ()
  else n_double_rounds_preserves_length (n - 1) (double_round s)

(** -------------------------------------------------------------------- **)
(** Initial state construction                                            **)
(** -------------------------------------------------------------------- **)

(** Build the initial 16-word state from key, nonce, and counter.
    Layout: [sigma0..3, key0..7, counter, nonce0..2] *)

(** Read a little-endian UInt32 from 4 bytes.
    b[0] is least-significant (RFC 8439 Section 2.1 little-endian convention). *)
val le_bytes_to_uint32 : s:seq UInt8.t{length s = 4} -> Tot UInt32.t
let le_bytes_to_uint32 s =
  let open FStar.Int.Cast in
  UInt32.logor
    (UInt32.logor
      (uint8_to_uint32 (index s 0))
      (UInt32.shift_left (uint8_to_uint32 (index s 1)) 8ul))
    (UInt32.logor
      (UInt32.shift_left (uint8_to_uint32 (index s 2)) 16ul)
      (UInt32.shift_left (uint8_to_uint32 (index s 3)) 24ul))

(** Helper to create a 16-element sequence from 16 words.
    Uses a concrete list and seq_of_list so the length refinement holds
    via assert_norm at definition time. *)
val create_16 : UInt32.t -> UInt32.t -> UInt32.t -> UInt32.t
             -> UInt32.t -> UInt32.t -> UInt32.t -> UInt32.t
             -> UInt32.t -> UInt32.t -> UInt32.t -> UInt32.t
             -> UInt32.t -> UInt32.t -> UInt32.t -> UInt32.t
             -> Tot state
let create_16 w0 w1 w2 w3 w4 w5 w6 w7 w8 w9 w10 w11 w12 w13 w14 w15 =
  let l = [w0; w1; w2; w3; w4; w5; w6; w7; w8; w9; w10; w11; w12; w13; w14; w15] in
  assert_norm (List.Tot.length l = 16);
  Seq.seq_of_list l

val init_state : key:seq UInt8.t{length key = key_size}
              -> nonce:seq UInt8.t{length nonce = nonce_size}
              -> counter:UInt32.t
              -> Tot state

let init_state key nonce counter =
  let k (i:nat{i < 8}) = le_bytes_to_uint32 (slice key (4*i) (4*i+4)) in
  let n (i:nat{i < 3}) = le_bytes_to_uint32 (slice nonce (4*i) (4*i+4)) in
  create_16 sigma0 sigma1 sigma2 sigma3
            (k 0) (k 1) (k 2) (k 3) (k 4) (k 5) (k 6) (k 7)
            counter (n 0) (n 1) (n 2)

(** -------------------------------------------------------------------- **)
(** RFC 8439 Section 2.3 — Block function                                 **)
(** -------------------------------------------------------------------- **)

(** Serialize one UInt32 word as 4 little-endian bytes. *)
val le_uint32_to_bytes : UInt32.t -> Tot (s:seq UInt8.t{length s = 4})
let le_uint32_to_bytes w =
  let l = [
    FStar.Int.Cast.uint32_to_uint8 w;
    FStar.Int.Cast.uint32_to_uint8 (UInt32.shift_right w 8ul);
    FStar.Int.Cast.uint32_to_uint8 (UInt32.shift_right w 16ul);
    FStar.Int.Cast.uint32_to_uint8 (UInt32.shift_right w 24ul)
  ] in
  assert_norm (List.Tot.length l = 4);
  Seq.seq_of_list l

(** Serialize 16 UInt32 words as 64 little-endian bytes.
    Each word contributes 4 bytes; total = 16 * 4 = 64.
    Built by explicitly appending each word's 4 bytes in order. *)
val serialize_state : state -> Tot (s:seq UInt8.t{length s = block_size})
#push-options "--z3rlimit 300 --fuel 0 --ifuel 0"
let serialize_state (st : state) : (r:seq UInt8.t{length r = block_size}) =
  let w0  = le_uint32_to_bytes (index st  0) in
  let w1  = le_uint32_to_bytes (index st  1) in
  let w2  = le_uint32_to_bytes (index st  2) in
  let w3  = le_uint32_to_bytes (index st  3) in
  let w4  = le_uint32_to_bytes (index st  4) in
  let w5  = le_uint32_to_bytes (index st  5) in
  let w6  = le_uint32_to_bytes (index st  6) in
  let w7  = le_uint32_to_bytes (index st  7) in
  let w8  = le_uint32_to_bytes (index st  8) in
  let w9  = le_uint32_to_bytes (index st  9) in
  let w10 = le_uint32_to_bytes (index st 10) in
  let w11 = le_uint32_to_bytes (index st 11) in
  let w12 = le_uint32_to_bytes (index st 12) in
  let w13 = le_uint32_to_bytes (index st 13) in
  let w14 = le_uint32_to_bytes (index st 14) in
  let w15 = le_uint32_to_bytes (index st 15) in
  (* Built from the right in named steps, the same value as the nested
     appends: each step's length is one lemma_len_append fact (F* survey
     2026-12-16: the 15-level expression as one query did not finish). *)
  let r14 = Seq.append w14 w15 in assert (length r14 = 8);
  let r13 = Seq.append w13 r14 in assert (length r13 = 12);
  let r12 = Seq.append w12 r13 in assert (length r12 = 16);
  let r11 = Seq.append w11 r12 in assert (length r11 = 20);
  let r10 = Seq.append w10 r11 in assert (length r10 = 24);
  let r9  = Seq.append w9  r10 in assert (length r9 = 28);
  let r8  = Seq.append w8  r9  in assert (length r8 = 32);
  let r7  = Seq.append w7  r8  in assert (length r7 = 36);
  let r6  = Seq.append w6  r7  in assert (length r6 = 40);
  let r5  = Seq.append w5  r6  in assert (length r5 = 44);
  let r4  = Seq.append w4  r5  in assert (length r4 = 48);
  let r3  = Seq.append w3  r4  in assert (length r3 = 52);
  let r2  = Seq.append w2  r3  in assert (length r2 = 56);
  let r1  = Seq.append w1  r2  in assert (length r1 = 60);
  let r   = Seq.append w0  r1  in assert (length r = 64);
  r
#pop-options

(** Lemma: serialize_state always produces exactly 64 bytes (= block_size).
    Proof: discharged by the return-type refinement on serialize_state.
    Each le_uint32_to_bytes produces 4 bytes; 16 words * 4 = 64.
    Z3 resolves the append-chain lengths via SMTPat on Seq.length_append. *)
val serialize_state_length :
  st:state -> Lemma (length (serialize_state st) = block_size)
let serialize_state_length st = ()

(** Pointwise map2 over sequences of equal length.
    Defined concretely using Seq.init. *)
val seq_map2 : (UInt32.t -> UInt32.t -> UInt32.t)
            -> s1:state -> s2:state -> Tot state
let seq_map2 f s1 s2 =
  Seq.init 16 (fun i -> f (index s1 i) (index s2 i))

(** Produce a 64-byte keystream block.
    1. Build initial state from key, nonce, counter
    2. Apply 10 double-rounds
    3. Add initial state to final state (mod 2^32 per word)
    4. Serialize as 64 little-endian bytes *)
val chacha20_block : key:seq UInt8.t{length key = key_size}
                  -> nonce:seq UInt8.t{length nonce = nonce_size}
                  -> counter:UInt32.t
                  -> Tot (s:seq UInt8.t{length s = block_size})

let chacha20_block key nonce counter =
  let s0 = init_state key nonce counter in
  let sf = n_double_rounds 10 s0 in
  let final = seq_map2 (+%^) sf s0 in    (* add initial state back *)
  serialize_state final

(** -------------------------------------------------------------------- **)
(** RFC 8439 Section 2.4 — Encryption                                     **)
(** -------------------------------------------------------------------- **)

(** XOR a plaintext block with keystream bytes, taking only as many
    keystream bytes as the plaintext has. *)
val xor_with_keystream : pt:seq UInt8.t
                      -> ks:seq UInt8.t{length ks >= length pt}
                      -> Tot (ct:seq UInt8.t{length ct = length pt})
let xor_with_keystream pt ks =
  Seq.init (length pt) (fun i ->
    UInt8.logxor (index pt i) (index ks i))

(** ChaCha20 encryption (XOR plaintext with keystream).
    Counter increments for each 64-byte block.
    Defined by structural recursion: process blocks of 64 bytes,
    incrementing the counter, and XOR each block with the keystream. *)
val chacha20_encrypt : key:seq UInt8.t{length key = key_size}
                    -> nonce:seq UInt8.t{length nonce = nonce_size}
                    -> counter:UInt32.t
                    -> plaintext:seq UInt8.t
                    -> Tot (ct:seq UInt8.t{length ct = length plaintext})
                          (decreases (length plaintext))
#push-options "--z3rlimit 50000"
let rec chacha20_encrypt key nonce counter plaintext =
  if length plaintext = 0 then
    Seq.empty
  else
    let ks = chacha20_block key nonce counter in
    if length plaintext <= block_size then
      xor_with_keystream plaintext ks
    else
      let blk = Seq.slice plaintext 0 block_size in
      let rest = Seq.slice plaintext block_size (length plaintext) in
      let enc_blk = xor_with_keystream blk ks in
      (* lemma_len_append fires via SMTPat; length blk = block_size (from slice),
         length rest = length plaintext - block_size (from slice),
         length enc_blk = length blk (from xor_with_keystream refinement).
         Z3 closes: block_size + (length plaintext - block_size) = length plaintext. *)
      Seq.append enc_blk
        (chacha20_encrypt key nonce (UInt32.add_mod counter 1ul) rest)
#pop-options

(** Lemma: chacha20_encrypt preserves plaintext length.
    Proof: discharged by the return-type refinement (length ct = length plaintext).
    Termination: structural recursion on (length plaintext), strictly decreasing
    because slice drops block_size bytes each iteration (block_size = 64 > 0). *)
val chacha20_encrypt_length :
  key:seq UInt8.t{length key = key_size} ->
  nonce:seq UInt8.t{length nonce = nonce_size} ->
  counter:UInt32.t ->
  plaintext:seq UInt8.t ->
  Lemma (length (chacha20_encrypt key nonce counter plaintext) = length plaintext)
let chacha20_encrypt_length key nonce counter plaintext = ()

(** Helper: xor_with_keystream is involutory.
    xor_with_keystream (xor_with_keystream pt ks) ks = pt
    Proof: pointwise by FStar.UInt.logxor_inv (a = xor(xor(a,b),b)),
    then sequence extensionality via Seq.lemma_eq_elim. *)
val xor_involutory :
  pt:seq UInt8.t ->
  ks:seq UInt8.t{length ks >= length pt} ->
  Lemma (xor_with_keystream (xor_with_keystream pt ks) ks = pt)
#push-options "--z3rlimit 50000"
let xor_involutory pt ks =
  let ct  = xor_with_keystream pt ks in
  let pt' = xor_with_keystream ct ks in
  (* pt' has the same length as pt; show pointwise equality *)
  assert (length pt' = length pt);
  let aux (i:nat{i < length pt}) : Lemma (index pt' i = index pt i) =
    (* index pt' i = logxor (index ct i) (index ks i)
                   = logxor (logxor (index pt i) (index ks i)) (index ks i)
       By FStar.UInt.logxor_inv on v-values:
         v(index pt i) = logxor (logxor (v(index pt i)) (v(index ks i))) (v(index ks i))
       Since v is injective, index pt' i = index pt i. *)
    let a = UInt8.v (index pt i) in
    let b = UInt8.v (index ks i) in
    FStar.UInt.logxor_inv #8 a b;
    (* now: a = logxor (logxor a b) b *)
    (* UInt8 logxor spec: v(logxor x y) = logxor (v x) (v y) *)
    (* The assertion on index closes by SMT using the above + UInt8.v_inj *)
    ()
  in
  FStar.Classical.forall_intro aux;
  Seq.lemma_eq_elim pt' pt
#pop-options

(** Helper: single-block roundtrip.
    When length msg <= block_size, chacha20_encrypt produces xor_with_keystream msg ks.
    Applying chacha20_encrypt again produces xor of that, which equals msg by xor_involutory. *)
val encrypt_decrypt_single_block :
  key:seq UInt8.t{length key = key_size} ->
  nonce:seq UInt8.t{length nonce = nonce_size} ->
  counter:UInt32.t ->
  msg:seq UInt8.t{length msg > 0 /\ length msg <= block_size} ->
  Lemma (chacha20_encrypt key nonce counter
           (chacha20_encrypt key nonce counter msg) = msg)
#push-options "--z3rlimit 50000 --fuel 1 --ifuel 0"
let encrypt_decrypt_single_block key nonce counter msg =
  xor_involutory msg (chacha20_block key nonce counter)
#pop-options

(* One unfolding of chacha20_encrypt on a message longer than a block, as
   its own lemma (F* survey 2026-12-16: the recursive case of the round
   trip as one query failed with "incomplete quantifiers"). *)
val encrypt_unfold :
  key:seq UInt8.t{length key = key_size} ->
  nonce:seq UInt8.t{length nonce = nonce_size} ->
  counter:UInt32.t ->
  m:seq UInt8.t{length m > block_size} ->
  Lemma (chacha20_encrypt key nonce counter m ==
         Seq.append (xor_with_keystream (Seq.slice m 0 block_size)
                                        (chacha20_block key nonce counter))
                    (chacha20_encrypt key nonce (UInt32.add_mod counter 1ul)
                                      (Seq.slice m block_size (length m))))
#push-options "--z3rlimit 300 --fuel 1 --ifuel 0"
let encrypt_unfold key nonce counter m = ()
#pop-options

(* chacha20_encrypt of an empty message is the empty sequence. *)
val encrypt_empty :
  key:seq UInt8.t{length key = key_size} ->
  nonce:seq UInt8.t{length nonce = nonce_size} ->
  counter:UInt32.t ->
  m:seq UInt8.t{length m = 0} ->
  Lemma (chacha20_encrypt key nonce counter m == Seq.empty #UInt8.t)
#push-options "--z3rlimit 300 --fuel 1 --ifuel 0"
let encrypt_empty key nonce counter m = ()
#pop-options

(** Encryption is its own inverse (XOR is involutory).
    Proof by structural induction on length msg, mirroring the recursive
    structure of chacha20_encrypt, using:
      - xor_involutory for the single-block and partial-block cases
      - slice/append lemmas to recover slices of the ciphertext
      - the induction hypothesis for the tail *)
val encrypt_decrypt_roundtrip :
  key:seq UInt8.t{length key = key_size} ->
  nonce:seq UInt8.t{length nonce = nonce_size} ->
  counter:UInt32.t ->
  msg:seq UInt8.t ->
  Lemma (ensures (chacha20_encrypt key nonce counter
           (chacha20_encrypt key nonce counter msg) = msg))
        (decreases (length msg))
#push-options "--z3rlimit 300 --fuel 0 --ifuel 1 --split_queries always"
let rec encrypt_decrypt_roundtrip key nonce counter msg =
  if length msg = 0 then begin
    (* both encryptions give the empty sequence, and msg is the empty
       sequence (the missing step of the previous proof) *)
    encrypt_empty key nonce counter msg;
    encrypt_empty key nonce counter (Seq.empty #UInt8.t);
    Seq.lemma_empty msg
  end
  else if length msg <= block_size then
    encrypt_decrypt_single_block key nonce counter msg
  else begin
    let ks = chacha20_block key nonce counter in
    let blk  = Seq.slice msg 0 block_size in
    let rest = Seq.slice msg block_size (length msg) in
    let counter' = UInt32.add_mod counter 1ul in
    let enc_blk = xor_with_keystream blk ks in
    let enc_rest = chacha20_encrypt key nonce counter' rest in
    let ct = Seq.append enc_blk enc_rest in
    encrypt_unfold key nonce counter msg;
    assert (chacha20_encrypt key nonce counter msg == ct);
    assert (length ct = length msg);
    (* Slice/append identities on the ciphertext *)
    Seq.lemma_eq_elim (Seq.slice ct 0 block_size) enc_blk;
    Seq.lemma_eq_elim (Seq.slice ct block_size (length ct)) enc_rest;
    encrypt_unfold key nonce counter ct;
    assert (chacha20_encrypt key nonce counter ct ==
            Seq.append (xor_with_keystream enc_blk ks)
                       (chacha20_encrypt key nonce counter' enc_rest));
    (* IH: decrypt(encrypt(rest)) = rest; the measure decreases *)
    assert (length rest = length msg - block_size /\ length rest < length msg);
    encrypt_decrypt_roundtrip key nonce counter' rest;
    (* XOR involution: xor(xor(blk, ks), ks) = blk *)
    xor_involutory blk ks;
    (* msg = append (slice msg 0 64) (slice msg 64 len) *)
    Seq.lemma_eq_elim (Seq.append blk rest) msg
  end
#pop-options

(** -------------------------------------------------------------------- **)
(** KAT vectors (RFC 8439 Section 2.3.2, 2.4.2)                          **)
(** -------------------------------------------------------------------- **)

(** Helper for hex-encoded test data.
    Defined as a concrete list-to-seq conversion so that
    assert_norm can reduce it at type-checking time. *)
val seq_of_hex : string -> Tot (seq UInt8.t)
let seq_of_hex _ =
  (* NOTE: F* does not have a built-in hex parser; this function is
     provided as an abstract helper for stating KAT lemmas.  The body
     returns Seq.empty so the module type-checks; the KAT lemmas that
     depend on seq_of_hex producing the correct bytes remain as placeholders
     because they require the concrete byte values that only a real hex
     parser can supply.  In a fully verified build this would be replaced
     by a verified hex-decode function from the HACL*/Vale library. *)
  Seq.empty

(** PLACEHOLDER: Block function KAT (RFC 8439 Section 2.3.2).
    VACUOUSLY TRUE — seq_of_hex is a stub that returns Seq.empty (length 0),
    so the premise `length key = key_size` (= 32) is always false, making the
    implication trivially true.  This lemma proves nothing about ChaCha20
    correctness.  A real KAT requires either:
      (a) a verified hex parser (e.g. from HACL*/Vale), or
      (b) inline byte literals via Seq.seq_of_list (see kat_block_rfc8439 below).
    Retained only as documentation of the intended test vector shape. *)
val kat_block_placeholder : unit ->
  Lemma (let key = seq_of_hex "000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f" in
         let nonce = seq_of_hex "000000090000004a00000000" in
         length key = key_size /\ length nonce = nonce_size ==>
         (let block = chacha20_block key nonce 1ul in
         index block 0 = 0x10uy /\ index block 1 = 0xf1uy /\
         index block 2 = 0xe7uy /\ index block 3 = 0xe4uy))
let kat_block_placeholder () =
  (* seq_of_hex _ = Seq.empty, so length key = 0 <> 32 = key_size.
     The premise of the implication is False; Z3 closes immediately. *)
  ()

(* The RFC 8439 block-function known-answer tests (kat_block_rfc8439,
   kat_allzero) are in Spec.ChaCha20KAT (moved 2026-12-16). *)

(** -------------------------------------------------------------------- **)
(** Correspondence to Haskell implementation                              **)
(** -------------------------------------------------------------------- **)

(**
 * +---------------------+-------------------------------------------+
 * | F* definition       | Haskell counterpart                       |
 * +---------------------+-------------------------------------------+
 * | quarter_round       | quarterRound                              |
 * | double_round        | doubleRound 1                             |
 * | n_double_rounds 10  | doubleRound 10                            |
 * | init_state          | inline in chacha20Block (s0..s15)          |
 * | chacha20_block      | chacha20Block                             |
 * | chacha20_encrypt    | chacha20Encrypt                           |
 * | serialize_state     | serialise                                 |
 * | le_bytes_to_uint32  | getLE32                                   |
 * +---------------------+-------------------------------------------+
 *)
