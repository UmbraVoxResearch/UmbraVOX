(**
 * Spec.SHA256KAT -- known-answer tests for the SHA-256 specification
 *
 * FIPS 180-4 examples (NIST CSRC): SHA-256 of "abc", of the empty message
 * and of the 56-byte message that takes the two-block padding path, each
 * checked by the F* kernel normalizer: [assert_norm] forces a full
 * evaluation of [Spec.SHA256.sha256] on the concrete input.
 *
 * Moved out of Spec.SHA256 on 2026-12-14 (unchanged).  In Spec.SHA256 these
 * checks ran with [FStar.Seq] abstract, so the normalizer could not reduce
 * the sequence operations of the specification: cold, the module hung at
 * [sha256_kat_empty] (76 queries proved, none failed, still running when
 * the bound ended it after 3000 s and again after 7000 s), the defect M40.75
 * recorded for Spec.AES256KAT.  The F* gate runs this module with the
 * implementation of [FStar.Seq] exposed (UmbraVox.Tools.FStarVerify,
 * [seqExposingModules]); F* verifies [FStar.Seq.Base.fst] against its
 * interface in the same run, so no assumption is added.  Spec.SHA256 keeps
 * the default configuration that every module depending on it uses.
 *)
module Spec.SHA256KAT

#set-options "--z3rlimit 300 --fuel 4 --ifuel 2"

open FStar.Seq
open FStar.UInt8
open FStar.UInt32
open FStar.UInt64
open FStar.Mul
open Spec.SHA256

(** -------------------------------------------------------------------- **)
(** KAT Test Vectors (FIPS 180-4 examples / NIST CSRC)                  **)
(** -------------------------------------------------------------------- **)

(** Helper: create a byte sequence from a list of byte values *)
let of_byte_list (l : list UInt8.t) : seq UInt8.t = Seq.seq_of_list l

(** KAT 1: SHA-256("abc")
    Expected: ba7816bf 8f01cfea 414140de 5dae2223
              b00361a3 96177a9c b410ff61 f20015ad *)
let expected_abc_digest : seq UInt8.t =
  of_byte_list [
    0xbauy; 0x78uy; 0x16uy; 0xbfuy; 0x8fuy; 0x01uy; 0xcfuy; 0xeauy;
    0x41uy; 0x41uy; 0x40uy; 0xdeuy; 0x5duy; 0xaeuy; 0x22uy; 0x23uy;
    0xb0uy; 0x03uy; 0x61uy; 0xa3uy; 0x96uy; 0x17uy; 0x7auy; 0x9cuy;
    0xb4uy; 0x10uy; 0xffuy; 0x61uy; 0xf2uy; 0x00uy; 0x15uy; 0xaduy
  ]

let abc_input : (s:seq UInt8.t{Seq.length s = 3}) =
  let l : list UInt8.t = [0x61uy; 0x62uy; 0x63uy] in
  assert_norm (List.Tot.length l = 3);
  Seq.seq_of_list l  (* "abc" *)

let _ = assert_norm (Seq.length abc_input = 3)
let _ = assert_norm (Seq.length abc_input < pow2 61)

val sha256_kat_abc : unit
    -> Lemma (sha256 abc_input == expected_abc_digest)
#push-options "--fuel 100 --ifuel 100 --z3rlimit 100000"
let sha256_kat_abc () =
  (* abc_input has 3 bytes, well below the pow2 61 bound.
     assert_norm evaluates sha256 on the concrete input and checks the digest. *)
  assert_norm (sha256 abc_input == expected_abc_digest)
#pop-options

(** KAT 2: SHA-256("")
    Expected: e3b0c442 98fc1c14 9afbf4c8 996fb924
              27ae41e4 649b934c a495991b 7852b855 *)
let expected_empty_digest : seq UInt8.t =
  of_byte_list [
    0xe3uy; 0xb0uy; 0xc4uy; 0x42uy; 0x98uy; 0xfcuy; 0x1cuy; 0x14uy;
    0x9auy; 0xfbuy; 0xf4uy; 0xc8uy; 0x99uy; 0x6fuy; 0xb9uy; 0x24uy;
    0x27uy; 0xaeuy; 0x41uy; 0xe4uy; 0x64uy; 0x9buy; 0x93uy; 0x4cuy;
    0xa4uy; 0x95uy; 0x99uy; 0x1buy; 0x78uy; 0x52uy; 0xb8uy; 0x55uy
  ]

let empty_input : (s:seq UInt8.t{Seq.length s = 0}) = Seq.empty
let _ = assert_norm (Seq.length empty_input = 0)
let _ = assert_norm (Seq.length empty_input < pow2 61)

val sha256_kat_empty : unit
    -> Lemma (sha256 empty_input == expected_empty_digest)
#push-options "--fuel 100 --ifuel 100 --z3rlimit 100000"
let sha256_kat_empty () =
  (* empty_input has 0 bytes.  assert_norm evaluates sha256 on the empty string. *)
  assert_norm (sha256 empty_input == expected_empty_digest)
#pop-options

(** KAT 3: SHA-256("abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq")
    Expected: 248d6a61 d20638b8 e5c02693 0c3e6039
              a33ce459 64ff2167 f6ecedd4 19db06c1 *)
let expected_448bit_digest : seq UInt8.t =
  of_byte_list [
    0x24uy; 0x8duy; 0x6auy; 0x61uy; 0xd2uy; 0x06uy; 0x38uy; 0xb8uy;
    0xe5uy; 0xc0uy; 0x26uy; 0x93uy; 0x0cuy; 0x3euy; 0x60uy; 0x39uy;
    0xa3uy; 0x3cuy; 0xe4uy; 0x59uy; 0x64uy; 0xffuy; 0x21uy; 0x67uy;
    0xf6uy; 0xecuy; 0xeduy; 0xd4uy; 0x19uy; 0xdbuy; 0x06uy; 0xc1uy
  ]

let input_448bit : (s:seq UInt8.t{Seq.length s = 56 /\ Seq.length s < pow2 61}) =
  let l : list UInt8.t = [
    0x61uy; 0x62uy; 0x63uy; 0x64uy; 0x62uy; 0x63uy; 0x64uy; 0x65uy;
    0x63uy; 0x64uy; 0x65uy; 0x66uy; 0x64uy; 0x65uy; 0x66uy; 0x67uy;
    0x65uy; 0x66uy; 0x67uy; 0x68uy; 0x66uy; 0x67uy; 0x68uy; 0x69uy;
    0x67uy; 0x68uy; 0x69uy; 0x6auy; 0x68uy; 0x69uy; 0x6auy; 0x6buy;
    0x69uy; 0x6auy; 0x6buy; 0x6cuy; 0x6auy; 0x6buy; 0x6cuy; 0x6duy;
    0x6buy; 0x6cuy; 0x6duy; 0x6euy; 0x6cuy; 0x6duy; 0x6euy; 0x6fuy;
    0x6duy; 0x6euy; 0x6fuy; 0x70uy; 0x6euy; 0x6fuy; 0x70uy; 0x71uy
  ] in
  assert_norm (List.Tot.length l = 56);
  assert_norm (56 < pow2 61);
  Seq.seq_of_list l

let _ = assert_norm (Seq.length input_448bit = 56)
let _ = assert_norm (Seq.length input_448bit < pow2 61)

val sha256_kat_448bit : unit
    -> Lemma (sha256 input_448bit == expected_448bit_digest)
#push-options "--fuel 100 --ifuel 100 --z3rlimit 100000"
let sha256_kat_448bit () =
  (* input_448bit has 56 bytes (two-block padding path).
     assert_norm evaluates the full two-block SHA-256 computation. *)
  assert_norm (sha256 input_448bit == expected_448bit_digest)
#pop-options
