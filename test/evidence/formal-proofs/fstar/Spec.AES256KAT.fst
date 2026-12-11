(**
 * Spec.AES256KAT -- known-answer tests for the AES-256 specification
 *
 * FIPS 197 Appendix C.3 (AES-256) and SP 800-38A F.1.5 (ECB-AES256, first
 * block), checked by the F* kernel normalizer: each [assert_norm] forces a
 * full evaluation of the pure specification on the concrete vector.  No SMT
 * fuel is involved: the solver only sees the residual goal.
 *
 * This needs the implementation of [FStar.Seq] exposed.  F* keeps
 * sequences abstract behind [FStar.Seq.Base.fsti], so in a default run the
 * normalizer never reduces [Seq.index], [Seq.init], [Seq.snoc] or
 * [Seq.length]: every step of the key schedule and the rounds was handed a
 * stuck term, the stuck terms doubled through the schedule loop, and the
 * module hung in each of 30 real runs on 2026-12-05 (exit 124 at the bound,
 * resident memory growing 30-50 MB/s; M40.75).  Fast results recorded before
 * that were cache hits: F* prints [Verified module: X] only for a module it
 * type-checks in the run.  Passing the implementation with
 * [--expose_interfaces] lets the normalizer evaluate everything, and F*
 * verifies [FStar.Seq.Base.fst] against its interface in the same run, so no
 * assumption is added.  The verification runner passes these flags for this
 * module (UmbraVox.Tools.FStarVerify, [seqExposingModules]); the
 * distributed checked files that depend on [FStar.Seq] are then stale and
 * are re-verified, so nothing is cached and a run costs about 50 seconds
 * (100 s since the field-product checks at the end of this file were
 * added, M40.76).
 *
 * Verified in three consecutive real runs with the module cache cold
 * (2026-12-05 22:53-22:55 UTC): [Verified module: Spec.AES256KAT] in each
 * output, 52 s, 51 s and 50 s wall clock, peak resident memory about
 * 0.6 GB.  The four known-answer tests (encrypt and decrypt for each
 * vector) are evaluated, not assumed.  Verified again with the re-oriented
 * [gmul] and the field-product checks, module cache cold, on 2026-12-11:
 * [Verified module: Spec.AES256KAT] in 100 s.
 *
 * Shapes: the vectors are lists of literals wrapped with [Seq.seq_of_list],
 * and every result is compared as the list of sixteen output bytes
 * ([bytes16]).  The shapes are established on the byte lists with
 * [assert_norm (List.Tot.length bytes = n)] (true under either
 * configuration) and reach the sequences through the refinement of
 * [Seq.seq_of_list].
 *
 * The normalizer's work is not visible in [--query_stats] times (those
 * only measure the solver); see the verify runner's wall clock.
 *
 * Provenance of the vectors (confirmed against the published documents,
 * not from memory):
 *
 * - FIPS 197 Appendix C.3 (AES-256): ciphertext 8ea2b7ca516745bfeafc499
 *   04b496089 confirmed against the published PDF text (round[14].output)
 *   during the oracle survey.
 *
 * - SP 800-38A F.1.5 (ECB-AES256.Encrypt), Block #1: Key 603deb1015ca71be
 *   2b73aef0857d77811f352c073b6108d72d9810a30914dff4, Plaintext 6bc1bee2
 *   2e409f96e93d7e117393172a, Ciphertext f3eed1bdb5d2a03c064b5a7e3db181f8;
 *   read from NIST SP 800-38A, Appendix F, page 26, of the PDF at
 *   nvlpubs.nist.gov/nistpubs/Legacy/SP/nistspecialpublication800-38a.pdf
 *   (SHA-256 of the PDF:
 *   66821162de1e7130c5fb5eedb22140d8d6d013ec51af4550bb095c2a9481a00e).
 *   The same pairs are listed as the F.1.6 ECB-AES256.Decrypt vectors.
 *
 * The field product is checked as well (M40.76, when Spec.AES256.gmul was
 * re-oriented to recurse on its first argument, the multiplier): FIPS 197
 * Section 4.2's worked example, and every product the cipher computes --
 * the six multipliers of MixColumns and InvMixColumns (Section 5.1.3)
 * against each of the 256 bytes, in either argument position -- against
 * an independent product written in integer arithmetic.  The worked
 * example's values (equations 4.6 and 4.7) were read from the published
 * PDF text, NIST.FIPS.197-upd1.pdf at nvlpubs.nist.gov/nistpubs/FIPS/
 * (SHA-256 of the PDF:
 * 62c86eb567f13edb8f71826e985da870b04ef6381634f303cdb16e84d47becd1).
 *
 * The module is separate from Spec.AES256 so the vectors can be iterated
 * without touching the specification.  Under the exposed configuration F*
 * writes no checked file while a dependency is stale, so every run
 * re-verifies the specification and this module.
 *)
module Spec.AES256KAT

#set-options "--z3rlimit 2000 --fuel 0 --ifuel 0"

open FStar.Seq
open FStar.UInt8
(* The products of the field-product counts below are written with [*]:
   in F* 2026.03 that is the tuple operator unless FStar.Mul is opened. *)
open FStar.Mul

module S = Spec.AES256

(** The sixteen bytes of a block, as a list (see the module comment). *)
let bytes16 (s : seq UInt8.t{Seq.length s = S.block_size}) : list UInt8.t =
  [ Seq.index s 0;  Seq.index s 1;  Seq.index s 2;  Seq.index s 3
  ; Seq.index s 4;  Seq.index s 5;  Seq.index s 6;  Seq.index s 7
  ; Seq.index s 8;  Seq.index s 9;  Seq.index s 10; Seq.index s 11
  ; Seq.index s 12; Seq.index s 13; Seq.index s 14; Seq.index s 15 ]

(** -------------------------------------------------------------------- **)
(** FIPS 197 Appendix C.3 -- AES-256                                     **)
(** -------------------------------------------------------------------- **)

let fips197_c3_key_bytes : list UInt8.t = [
    0x00uy; 0x01uy; 0x02uy; 0x03uy; 0x04uy; 0x05uy; 0x06uy; 0x07uy;
    0x08uy; 0x09uy; 0x0auy; 0x0buy; 0x0cuy; 0x0duy; 0x0euy; 0x0fuy;
    0x10uy; 0x11uy; 0x12uy; 0x13uy; 0x14uy; 0x15uy; 0x16uy; 0x17uy;
    0x18uy; 0x19uy; 0x1auy; 0x1buy; 0x1cuy; 0x1duy; 0x1euy; 0x1fuy
  ]
let fips197_c3_plaintext_bytes : list UInt8.t = [
    0x00uy; 0x11uy; 0x22uy; 0x33uy; 0x44uy; 0x55uy; 0x66uy; 0x77uy;
    0x88uy; 0x99uy; 0xaauy; 0xbbuy; 0xccuy; 0xdduy; 0xeeuy; 0xffuy
  ]
let fips197_c3_ciphertext : list UInt8.t =
  [ 0x8euy; 0xa2uy; 0xb7uy; 0xcauy; 0x51uy; 0x67uy; 0x45uy; 0xbfuy
  ; 0xeauy; 0xfcuy; 0x49uy; 0x90uy; 0x4buy; 0x49uy; 0x60uy; 0x89uy ]

let fips197_c3_key       : seq UInt8.t = Seq.seq_of_list fips197_c3_key_bytes
let fips197_c3_plaintext : seq UInt8.t = Seq.seq_of_list fips197_c3_plaintext_bytes
let fips197_c3_ct_seq    : seq UInt8.t = Seq.seq_of_list fips197_c3_ciphertext

(** Vector shapes, established once on the lists and then available to the
    solver as facts. *)
let kat_key_ok : squash (Seq.length fips197_c3_key = S.key_size) =
  assert_norm (List.Tot.length fips197_c3_key_bytes = S.key_size)
let kat_pt_ok  : squash (Seq.length fips197_c3_plaintext = S.block_size) =
  assert_norm (List.Tot.length fips197_c3_plaintext_bytes = S.block_size)
let kat_ct_ok  : squash (Seq.length fips197_c3_ct_seq = S.block_size) =
  assert_norm (List.Tot.length fips197_c3_ciphertext = S.block_size)

(** KAT encryption: fully concrete evaluation via F*'s kernel normalizer.
    The normalizer does its own reduction work: no SMT fuel is needed for
    [assert_norm], the solver only sees the residual (trivial) goal. *)
val aes256_kat_encrypt : unit
    -> Lemma (bytes16 (S.aes_encrypt fips197_c3_key fips197_c3_plaintext)
              == fips197_c3_ciphertext)
let aes256_kat_encrypt () =
  assert_norm (bytes16 (S.aes_encrypt fips197_c3_key fips197_c3_plaintext)
               == fips197_c3_ciphertext)

(** KAT decryption: concrete evaluation of the inverse cipher. *)
val aes256_kat_decrypt : unit
    -> Lemma (bytes16 (S.aes_decrypt fips197_c3_key fips197_c3_ct_seq)
              == bytes16 fips197_c3_plaintext)
let aes256_kat_decrypt () =
  assert_norm (bytes16 (S.aes_decrypt fips197_c3_key fips197_c3_ct_seq)
               == bytes16 fips197_c3_plaintext)

(** -------------------------------------------------------------------- **)
(** SP 800-38A F.1.5 -- ECB-AES256, first block                          **)
(** -------------------------------------------------------------------- **)

let sp80038a_f15_key_bytes : list UInt8.t = [
    0x60uy; 0x3duy; 0xebuy; 0x10uy; 0x15uy; 0xcauy; 0x71uy; 0xbeuy;
    0x2buy; 0x73uy; 0xaeuy; 0xf0uy; 0x85uy; 0x7duy; 0x77uy; 0x81uy;
    0x1fuy; 0x35uy; 0x2cuy; 0x07uy; 0x3buy; 0x61uy; 0x08uy; 0xd7uy;
    0x2duy; 0x98uy; 0x10uy; 0xa3uy; 0x09uy; 0x14uy; 0xdfuy; 0xf4uy
  ]
let sp80038a_f15_plaintext_bytes : list UInt8.t = [
    0x6buy; 0xc1uy; 0xbeuy; 0xe2uy; 0x2euy; 0x40uy; 0x9fuy; 0x96uy;
    0xe9uy; 0x3duy; 0x7euy; 0x11uy; 0x73uy; 0x93uy; 0x17uy; 0x2auy
  ]
let sp80038a_f15_ciphertext : list UInt8.t =
  [ 0xf3uy; 0xeeuy; 0xd1uy; 0xbduy; 0xb5uy; 0xd2uy; 0xa0uy; 0x3cuy
  ; 0x06uy; 0x4buy; 0x5auy; 0x7euy; 0x3duy; 0xb1uy; 0x81uy; 0xf8uy ]

let sp80038a_f15_key       : seq UInt8.t = Seq.seq_of_list sp80038a_f15_key_bytes
let sp80038a_f15_plaintext : seq UInt8.t = Seq.seq_of_list sp80038a_f15_plaintext_bytes
let sp80038a_f15_ct_seq    : seq UInt8.t = Seq.seq_of_list sp80038a_f15_ciphertext

let kat_f15_key_ok : squash (Seq.length sp80038a_f15_key = S.key_size) =
  assert_norm (List.Tot.length sp80038a_f15_key_bytes = S.key_size)
let kat_f15_pt_ok  : squash (Seq.length sp80038a_f15_plaintext = S.block_size) =
  assert_norm (List.Tot.length sp80038a_f15_plaintext_bytes = S.block_size)
let kat_f15_ct_ok  : squash (Seq.length sp80038a_f15_ct_seq = S.block_size) =
  assert_norm (List.Tot.length sp80038a_f15_ciphertext = S.block_size)

val aes256_kat_encrypt_sp80038a : unit
    -> Lemma (bytes16 (S.aes_encrypt sp80038a_f15_key sp80038a_f15_plaintext)
              == sp80038a_f15_ciphertext)
let aes256_kat_encrypt_sp80038a () =
  assert_norm (bytes16 (S.aes_encrypt sp80038a_f15_key sp80038a_f15_plaintext)
               == sp80038a_f15_ciphertext)

val aes256_kat_decrypt_sp80038a : unit
    -> Lemma (bytes16 (S.aes_decrypt sp80038a_f15_key sp80038a_f15_ct_seq)
              == bytes16 sp80038a_f15_plaintext)
let aes256_kat_decrypt_sp80038a () =
  assert_norm (bytes16 (S.aes_decrypt sp80038a_f15_key sp80038a_f15_ct_seq)
               == bytes16 sp80038a_f15_plaintext)

(** -------------------------------------------------------------------- **)
(** FIPS 197 Section 4.2 -- the field product                            **)
(** -------------------------------------------------------------------- **)

(** The worked example of Section 4.2, equations (4.6) and (4.7): the
    multiples of {57} by the powers of x, and {57} * {13} = {fe}.  In
    [S.gmul a b] the multiplier is the first argument, so the document's
    [b * c] is [S.gmul c b]. *)
val kat_fips197_4_2 : unit
    -> Lemma (S.gmul 0x01uy 0x57uy == 0x57uy /\
              S.gmul 0x02uy 0x57uy == 0xaeuy /\
              S.gmul 0x04uy 0x57uy == 0x47uy /\
              S.gmul 0x08uy 0x57uy == 0x8euy /\
              S.gmul 0x10uy 0x57uy == 0x07uy /\
              S.gmul 0x20uy 0x57uy == 0x0euy /\
              S.gmul 0x40uy 0x57uy == 0x1cuy /\
              S.gmul 0x80uy 0x57uy == 0x38uy /\
              S.gmul 0x13uy 0x57uy == 0xfeuy)
let kat_fips197_4_2 () =
  assert_norm (S.gmul 0x01uy 0x57uy == 0x57uy);
  assert_norm (S.gmul 0x02uy 0x57uy == 0xaeuy);
  assert_norm (S.gmul 0x04uy 0x57uy == 0x47uy);
  assert_norm (S.gmul 0x08uy 0x57uy == 0x8euy);
  assert_norm (S.gmul 0x10uy 0x57uy == 0x07uy);
  assert_norm (S.gmul 0x20uy 0x57uy == 0x0euy);
  assert_norm (S.gmul 0x40uy 0x57uy == 0x1cuy);
  assert_norm (S.gmul 0x80uy 0x57uy == 0x38uy);
  assert_norm (S.gmul 0x13uy 0x57uy == 0xfeuy)

(** An independent product, to check [gmul] on the multipliers the cipher
    uses: FIPS 197 Section 4.2 as arithmetic on mathematical integers,
    with no byte operation of the specification.  A byte is its value.
    [clmul] is the carry-less product of the two polynomials, accumulated
    over the bits of the multiplier; [gfreduce] reduces it modulo
    m(x) = x^8 + x^4 + x^3 + x + 1 (0x11b) by clearing every coefficient
    of degree 8 or more, highest first.  [xor_bits] rebuilds the
    exclusive-or of two integers below 2^16 from their bits. *)
let rec xor_bits (x y : nat) (place : nat) (k : nat{k <= 16})
  : Tot nat (decreases k) =
  if k = 0 then 0
  else (if x % 2 = y % 2 then 0 else place)
       + xor_bits (x / 2) (y / 2) (place * 2) (k - 1)

let rec clmul (x : nat{x < 256}) (y : nat{y < 256}) (i : nat{i <= 8})
              (acc : nat) : Tot nat (decreases (8 - i)) =
  if i = 8 then acc
  else if (y / pow2 i) % 2 = 1 then
    clmul x y (i + 1) (xor_bits acc (x * pow2 i) 1 16)
  else
    clmul x y (i + 1) acc

let rec gfreduce (p : nat) (i : nat{i <= 15}) : Tot nat (decreases i) =
  if i < 8 then p
  else if (p / pow2 i) % 2 = 1 then
    gfreduce (xor_bits p (0x11b * pow2 (i - 8)) 1 16) (i - 1)
  else
    gfreduce p (i - 1)

(** The product of two bytes in GF(2^8), as an integer below 256. *)
let gf_product (x : nat{x < 256}) (y : nat{y < 256}) : nat =
  gfreduce (clmul x y 0 0) 15

(** The byte of value [x]. *)
let byte (x : nat{x < 256}) : UInt8.t =
  assert_norm (pow2 8 == 256);
  UInt8.uint_to_t x

(** The number of the bytes [0 .. n-1] at which [S.gmul c b] differs from
    the independent product [gf_product c b]. *)
let rec diffs_mul (c : nat{c < 256}) (n : nat{n <= 256}) : Tot nat (decreases n) =
  if n = 0 then 0
  else (if UInt8.v (S.gmul (byte c) (byte (n - 1))) = gf_product c (n - 1) then 0 else 1)
       + diffs_mul c (n - 1)

(** The same with the byte first: [S.gmul b c]. *)
let rec diffs_mul_r (c : nat{c < 256}) (n : nat{n <= 256}) : Tot nat (decreases n) =
  if n = 0 then 0
  else (if UInt8.v (S.gmul (byte (n - 1)) (byte c)) = gf_product (n - 1) c then 0 else 1)
       + diffs_mul_r c (n - 1)

(** [gmul] is the field product for the six multipliers of MixColumns and
    InvMixColumns ({02} {03} {09} {0b} {0d} {0e}) and every byte, in
    either argument position: 3072 products, each evaluated to its value
    by the normalizer.  These are all the products the cipher computes. *)
val kat_gmul_multipliers : unit
    -> Lemma (diffs_mul 0x02 256 = 0 /\ diffs_mul 0x03 256 = 0 /\
              diffs_mul 0x09 256 = 0 /\ diffs_mul 0x0b 256 = 0 /\
              diffs_mul 0x0d 256 = 0 /\ diffs_mul 0x0e 256 = 0 /\
              diffs_mul_r 0x02 256 = 0 /\ diffs_mul_r 0x03 256 = 0 /\
              diffs_mul_r 0x09 256 = 0 /\ diffs_mul_r 0x0b 256 = 0 /\
              diffs_mul_r 0x0d 256 = 0 /\ diffs_mul_r 0x0e 256 = 0)
let kat_gmul_multipliers () =
  assert_norm (diffs_mul 0x02 256 = 0);
  assert_norm (diffs_mul 0x03 256 = 0);
  assert_norm (diffs_mul 0x09 256 = 0);
  assert_norm (diffs_mul 0x0b 256 = 0);
  assert_norm (diffs_mul 0x0d 256 = 0);
  assert_norm (diffs_mul 0x0e 256 = 0);
  assert_norm (diffs_mul_r 0x02 256 = 0);
  assert_norm (diffs_mul_r 0x03 256 = 0);
  assert_norm (diffs_mul_r 0x09 256 = 0);
  assert_norm (diffs_mul_r 0x0b 256 = 0);
  assert_norm (diffs_mul_r 0x0d 256 = 0);
  assert_norm (diffs_mul_r 0x0e 256 = 0)
