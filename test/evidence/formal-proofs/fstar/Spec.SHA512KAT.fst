(**
 * Spec.SHA512KAT -- known-answer tests for the SHA-512 specification
 *
 * SHA-512("abc") and SHA-512(""), each checked by the F* kernel
 * normalizer: [assert_norm] forces a full evaluation of [Spec.SHA512] on
 * the concrete input.
 *
 * Moved out of Spec.SHA512 on 2026-12-16, unchanged (TODO M36D).  In
 * Spec.SHA512 these checks ran with [FStar.Seq] abstract, so the
 * normalizer could not reduce the sequence operations and left them to
 * Z3, which did not finish (F* survey 2026-12-16: sha512_kat_abc failed
 * after 361 s).  The F* gate runs this module with the implementation of
 * [FStar.Seq] exposed (UmbraVox.Tools.FStarVerify, [seqExposingModules]),
 * as for Spec.SHA256KAT; F* verifies [FStar.Seq.Base.fst] against its
 * interface in the same run, so no assumption is added.  Spec.SHA512 keeps
 * the default configuration that every module depending on it uses.
 *)
module Spec.SHA512KAT

#set-options "--z3rlimit 300 --fuel 4 --ifuel 2"

open FStar.Seq
open FStar.UInt8
open FStar.UInt64
open FStar.Mul
open Spec.SHA512

(** -------------------------------------------------------------------- **)
(** KAT Test Vectors                                                     **)
(** -------------------------------------------------------------------- **)

let of_byte_list (l : list UInt8.t) : seq UInt8.t = Seq.seq_of_list l

(** KAT 1: SHA-512("abc")
    Expected: ddaf35a193617aba cc417349ae204131
              12e6fa4e89a97ea2 0a9eeee64b55d39a
              2192992a274fc1a8 36ba3c23a3feebbd
              454d4423643ce80e 2a9ac94fa54ca49f *)
let expected_abc_digest_512 : seq UInt8.t =
  of_byte_list [
    0xdduy; 0xafuy; 0x35uy; 0xa1uy; 0x93uy; 0x61uy; 0x7auy; 0xbauy;
    0xccuy; 0x41uy; 0x73uy; 0x49uy; 0xaeuy; 0x20uy; 0x41uy; 0x31uy;
    0x12uy; 0xe6uy; 0xfauy; 0x4euy; 0x89uy; 0xa9uy; 0x7euy; 0xa2uy;
    0x0auy; 0x9euy; 0xeeuy; 0xe6uy; 0x4buy; 0x55uy; 0xd3uy; 0x9auy;
    0x21uy; 0x92uy; 0x99uy; 0x2auy; 0x27uy; 0x4fuy; 0xc1uy; 0xa8uy;
    0x36uy; 0xbauy; 0x3cuy; 0x23uy; 0xa3uy; 0xfeuy; 0xebuy; 0xbduy;
    0x45uy; 0x4duy; 0x44uy; 0x23uy; 0x64uy; 0x3cuy; 0xe8uy; 0x0euy;
    0x2auy; 0x9auy; 0xc9uy; 0x4fuy; 0xa5uy; 0x4cuy; 0xa4uy; 0x9fuy
  ]

let abc_input : seq UInt8.t =
  of_byte_list [0x61uy; 0x62uy; 0x63uy]

let _ = assert_norm (Seq.length abc_input = 3)
let _ = assert_norm (Seq.length abc_input < pow2 61)

val sha512_kat_abc : unit
    -> Lemma (sha512 abc_input == expected_abc_digest_512)
#push-options "--fuel 100 --ifuel 100 --z3rlimit 100000"
let sha512_kat_abc () =
  (* abc_input has 3 bytes, well below pow2 61.  pad now has proper refinement
     types, so assert_norm can normalise the full computation. *)
  assert_norm (sha512 abc_input == expected_abc_digest_512)
#pop-options

(** KAT 2: SHA-512("")
    Expected: cf83e135... *)
let expected_empty_digest_512 : seq UInt8.t =
  of_byte_list [
    0xcfuy; 0x83uy; 0xe1uy; 0x35uy; 0x7euy; 0xefuy; 0xb8uy; 0xbduy;
    0xf1uy; 0x54uy; 0x28uy; 0x50uy; 0xd6uy; 0x6duy; 0x80uy; 0x07uy;
    0xd6uy; 0x20uy; 0xe4uy; 0x05uy; 0x0buy; 0x57uy; 0x15uy; 0xdcuy;
    0x83uy; 0xf4uy; 0xa9uy; 0x21uy; 0xd3uy; 0x6cuy; 0xe9uy; 0xceuy;
    0x47uy; 0xd0uy; 0xd1uy; 0x3cuy; 0x5duy; 0x85uy; 0xf2uy; 0xb0uy;
    0xffuy; 0x83uy; 0x18uy; 0xd2uy; 0x87uy; 0x7euy; 0xecuy; 0x2fuy;
    0x63uy; 0xb9uy; 0x31uy; 0xbduy; 0x47uy; 0x41uy; 0x7auy; 0x81uy;
    0xa5uy; 0x38uy; 0x32uy; 0x7auy; 0xf9uy; 0x27uy; 0xdauy; 0x3euy
  ]

let _ = assert_norm (Seq.length (Seq.empty #UInt8.t) = 0)
let _ = assert_norm (Seq.length (Seq.empty #UInt8.t) < pow2 61)

val sha512_kat_empty : unit
    -> Lemma (sha512 (Seq.empty #UInt8.t) == expected_empty_digest_512)
#push-options "--fuel 100 --ifuel 100 --z3rlimit 100000"
let sha512_kat_empty () =
  assert_norm (sha512 (Seq.empty #UInt8.t) == expected_empty_digest_512)
#pop-options

