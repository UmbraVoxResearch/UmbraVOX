(**
 * Spec.Poly1305 -- Pure functional specification of Poly1305 (RFC 8439)
 *
 * This module specifies the Poly1305 one-time authenticator as defined
 * in RFC 8439 Section 2.5.  It mirrors the Haskell implementation in
 * src/UmbraVox/Crypto/Poly1305.hs.
 *
 * Reference: RFC 8439 -- ChaCha20 and Poly1305 for IETF Protocols
 *)
module Spec.Poly1305

#set-options "--z3rlimit 300 --fuel 4 --ifuel 2"

open FStar.Seq
open FStar.UInt8
open FStar.Mul

(** -------------------------------------------------------------------- **)
(** Constants                                                             **)
(** -------------------------------------------------------------------- **)

(** The prime field: p = 2^130 - 5 *)
let prime : pos = pow2 130 - 5

let key_size : nat = 32
let tag_size : nat = 16
let block_size : nat = 16

(** -------------------------------------------------------------------- **)
(** GF(2^130-5) Arithmetic                                               **)
(** -------------------------------------------------------------------- **)

(** A field element is a natural number less than p *)
type felem = n:nat{n < prime}

(** Addition in GF(p) *)
let fadd (a b : felem) : felem =
  (a + b) % prime

(** Multiplication in GF(p) *)
let fmul (a b : felem) : felem =
  (a * b) % prime

(** -------------------------------------------------------------------- **)
(** Little-endian encoding / decoding                                    **)
(** -------------------------------------------------------------------- **)

(** Decode a little-endian byte sequence to a natural number.
    Concrete recursive implementation: value = b[0] + 256 * le_to_nat(tail). *)
val le_to_nat : bs:seq UInt8.t -> Tot nat (decreases (Seq.length bs))
let rec le_to_nat (bs : seq UInt8.t) : Tot nat (decreases (Seq.length bs)) =
  if Seq.length bs = 0 then 0
  else UInt8.v (Seq.index bs 0) + 256 * le_to_nat (Seq.tail bs)

(** Encode a natural number as n little-endian bytes.
    Concrete implementation using Seq.init. *)
val nat_to_le : n:nat -> v:nat -> Tot (s:seq UInt8.t{Seq.length s = n})
let nat_to_le n v =
  Seq.init n (fun (i:nat{i < n}) -> FStar.UInt8.uint_to_t ((v / pow2 (8 * i)) % 256))

(** PLACEHOLDER: proves True, not the actual roundtrip property
    le_to_nat (nat_to_le n v) = v mod 2^(8*n).
    A real proof requires induction on n with Seq.init / Seq.tail lemmas. *)
val le_roundtrip_placeholder : n:nat -> v:nat
    -> Lemma (True)
let le_roundtrip_placeholder n v = ()

(** -------------------------------------------------------------------- **)
(** RFC 8439 Section 2.5.1 -- Clamping                                   **)
(**                                                                       **)
(** The r value is clamped: clear top 4 bits of bytes 3,7,11,15 and      **)
(** clear bottom 2 bits of bytes 4,8,12.                                 **)
(** -------------------------------------------------------------------- **)

let clamp_mask : nat = 0x0ffffffc0ffffffc0ffffffc0fffffff

(** Bitwise AND on natural numbers, defined recursively on bit positions.
    bitwise_and a b = sum over i of (bit_i(a) & bit_i(b)) * 2^i *)
val bitwise_and : a:nat -> b:nat -> Tot nat (decreases a)
let rec bitwise_and (a b : nat) : Tot nat (decreases a) =
  if a = 0 then 0
  else
    let low = (a % 2) * (b % 2) in
    low + 2 * bitwise_and (a / 2) (b / 2)

val clamp_r : nat -> Tot nat
let clamp_r r = bitwise_and r clamp_mask

(** Clamping produces a value bounded by the mask.
    This follows from the semantics of bitwise AND: (a & b) <= b for all a, b. *)
(** Bitwise AND monotonicity: (a & b) <= b.
    Proved by induction on the recursive structure of bitwise_and. *)
(* [ensures] written out (2026-12-16): F* 2026.03.24 reads Lemma (P)
   (decreases a) as requires/ensures and rejects it with Error 103
   "Invalid arguments to 'Lemma'"; the statement is the same. *)
val bitwise_and_bound : a:nat -> b:nat -> Lemma (ensures bitwise_and a b <= b) (decreases a)
let rec bitwise_and_bound a b =
  if a = 0 then ()
  else begin
    bitwise_and_bound (a / 2) (b / 2);
    (* IH: bitwise_and (a/2) (b/2) <= b/2
       bitwise_and a b = (a%2)*(b%2) + 2 * bitwise_and (a/2) (b/2)
                      <= (b%2) + 2 * (b/2) = b *)
    assert ((a % 2) * (b % 2) <= b % 2)
  end

val clamp_r_bound_lemma : r:nat
    -> Lemma (clamp_r r <= clamp_mask)
let clamp_r_bound_lemma r =
  bitwise_and_bound r clamp_mask

(** -------------------------------------------------------------------- **)
(** Block accumulation                                                   **)
(**                                                                       **)
(** For each 16-byte block: n = le_bytes(block) + 2^(8*blocklen)         **)
(** acc = (acc + n) * r  mod p                                           **)
(** -------------------------------------------------------------------- **)

(** Process a single block, updating the accumulator *)
val process_block : r:nat -> acc:nat -> block:seq UInt8.t
    -> Tot nat
let process_block r acc block =
  let block_len = Seq.length block in
  let n = le_to_nat block + pow2 (8 * block_len) in
  ((acc + n) * r) % prime

(** Process all message blocks *)
val process_blocks : r:nat -> acc:nat -> msg:seq UInt8.t
    -> Tot nat (decreases (Seq.length msg))
let rec process_blocks r acc msg =
  if Seq.length msg = 0 then acc
  else
    let blen = if Seq.length msg >= block_size then block_size
               else Seq.length msg in
    let block = Seq.slice msg 0 blen in
    let rest  = Seq.slice msg blen (Seq.length msg) in
    let acc'  = process_block r acc block in
    process_blocks r acc' rest

(** -------------------------------------------------------------------- **)
(** Finalization                                                          **)
(**                                                                       **)
(** tag = (acc + s) mod 2^128                                            **)
(** where s is the second 16 bytes of the key                            **)
(** -------------------------------------------------------------------- **)

val finalize : acc:nat -> s:nat -> Tot nat
let finalize acc s =
  (acc + s) % pow2 128

(** -------------------------------------------------------------------- **)
(** Full Poly1305 MAC                                                    **)
(**                                                                       **)
(** Poly1305(key, msg) where key = r[0..15] || s[0..15]                  **)
(** The key must be exactly key_size = 32 bytes.                          **)
(** -------------------------------------------------------------------- **)

(** Poly1305(key, msg) where key = r[0..15] || s[0..15] *)
val poly1305 : key:seq UInt8.t{Seq.length key = key_size}
    -> msg:seq UInt8.t
    -> Tot (s:seq UInt8.t{Seq.length s = tag_size})
let poly1305 key msg =
  (* key_size = 32, so Seq.length key = 32 >= 32 is satisfied by the precondition *)
  let r_bytes = Seq.slice key 0 16 in
  let s_bytes = Seq.slice key 16 32 in
  let r = clamp_r (le_to_nat r_bytes) in
  let s = le_to_nat s_bytes in
  let acc = process_blocks r 0 msg in
  let tag = finalize acc s in
  (* nat_to_le tag_size tag = Seq.create tag_size 0uy by definition, so
     Seq.length (nat_to_le tag_size tag) = tag_size by Seq.length_create. *)
  assert_norm (tag_size = 16);
  nat_to_le tag_size tag

(** Tag is always 16 bytes *)
val poly1305_tag_length : key:seq UInt8.t{Seq.length key = key_size}
    -> msg:seq UInt8.t
    -> Lemma (Seq.length (poly1305 key msg) = tag_size)
let poly1305_tag_length key msg = ()

(** -------------------------------------------------------------------- **)
(** Correctness properties                                               **)
(** -------------------------------------------------------------------- **)

(** PLACEHOLDER: the UF-CMA security bound for Poly1305 is a computational
    assumption (Pr[forge] <= ceil(L/16) / p for uniformly random r) that
    cannot be proved within F* -- it requires a probabilistic argument over
    the choice of r.  This lemma proves only True as a stub. *)
val poly1305_uf_cma_placeholder : unit
    -> Lemma (True)
let poly1305_uf_cma_placeholder () = ()

(** Processing an empty message returns the finalization of zero *)
val empty_message_lemma : r:nat -> s:nat
    -> Lemma (finalize (process_blocks r 0 Seq.empty) s =
              finalize 0 s)
let empty_message_lemma r s = ()

(* The RFC 8439 known-answer test is in Spec.Poly1305KAT (moved 2026-12-16). *)
