(**
 * Spec.HMACKAT -- known-answer tests for the HMAC specification
 *
 * RFC 4231 test vectors, each checked by the F* kernel normalizer:
 * [assert_norm] forces a full evaluation of [Spec.HMAC] (and of the hash
 * under it) on the concrete inputs.
 *
 * Moved out of Spec.HMAC on 2026-12-16, unchanged (TODO M36D).  In
 * Spec.HMAC these checks ran with [FStar.Seq] abstract, so the normalizer
 * could not reduce the sequence operations and left them to Z3, which
 * did not finish in the F* gate (TIMEOUT at 3600 s).  The F* gate runs this
 * module with the implementation of [FStar.Seq] exposed
 * (UmbraVox.Tools.FStarVerify, [seqExposingModules]), as for
 * Spec.SHA256KAT; F* verifies [FStar.Seq.Base.fst] against its interface
 * in the same run, so no assumption is added.  Spec.HMAC keeps the default
 * configuration that every module depending on it uses.
 *)
module Spec.HMACKAT

#set-options "--z3rlimit 300 --fuel 4 --ifuel 2"

open FStar.Seq
open FStar.UInt8
open FStar.Mul
open Spec.HMAC

(** -------------------------------------------------------------------- **)
(** KAT Test Vectors (RFC 4231)                                          **)
(** -------------------------------------------------------------------- **)

let of_byte_list (l : list UInt8.t) : seq UInt8.t = Seq.seq_of_list l

(** RFC 4231 Test Case 1:
    Key  = 0x0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b (20 bytes)
    Data = "Hi There" = 0x4869205468657265
    HMAC-SHA-256 = b0344c61d8db38535ca8afceaf0bf12b
                   881dc200c9833da726e9376c2e32cff7 *)
let rfc4231_tc1_key : seq UInt8.t =
  Seq.create 20 0x0buy

let rfc4231_tc1_data : seq UInt8.t =
  of_byte_list [0x48uy; 0x69uy; 0x20uy; 0x54uy; 0x68uy; 0x65uy; 0x72uy; 0x65uy]

let rfc4231_tc1_expected_256 : seq UInt8.t =
  of_byte_list [
    0xb0uy; 0x34uy; 0x4cuy; 0x61uy; 0xd8uy; 0xdbuy; 0x38uy; 0x53uy;
    0x5cuy; 0xa8uy; 0xafuy; 0xceuy; 0xafuy; 0x0buy; 0xf1uy; 0x2buy;
    0x88uy; 0x1duy; 0xc2uy; 0x00uy; 0xc9uy; 0x83uy; 0x3duy; 0xa7uy;
    0x26uy; 0xe9uy; 0x37uy; 0x6cuy; 0x2euy; 0x32uy; 0xcfuy; 0xf7uy
  ]

(** KAT: RFC 4231 TC1, HMAC-SHA-256.
    Normalization evaluates the full HMAC-SHA-256 computation (two SHA-256 calls)
    on the concrete test vector inputs. *)
val hmac_sha256_kat_tc1 : unit
    -> Lemma (hmac_sha256 rfc4231_tc1_key rfc4231_tc1_data ==
              rfc4231_tc1_expected_256)
#push-options "--fuel 100 --ifuel 100 --z3rlimit 600000"
let hmac_sha256_kat_tc1 () =
  assert_norm (hmac_sha256 rfc4231_tc1_key rfc4231_tc1_data ==
               rfc4231_tc1_expected_256)
#pop-options

(** RFC 4231 Test Case 1 -- HMAC-SHA-512:
    HMAC-SHA-512 = 87aa7cdea5ef619d4ff0b4241a1d6cb0
                   2379f4e2ce4ec2787ad0b30545e17cde
                   daa833b7d6b8a702038b274eaea3f4e4
                   be9d914eeb61f1702e696c203a126854 *)
let rfc4231_tc1_expected_512 : seq UInt8.t =
  of_byte_list [
    0x87uy; 0xaauy; 0x7cuy; 0xdeuy; 0xa5uy; 0xefuy; 0x61uy; 0x9duy;
    0x4fuy; 0xf0uy; 0xb4uy; 0x24uy; 0x1auy; 0x1duy; 0x6cuy; 0xb0uy;
    0x23uy; 0x79uy; 0xf4uy; 0xe2uy; 0xceuy; 0x4euy; 0xc2uy; 0x78uy;
    0x7auy; 0xd0uy; 0xb3uy; 0x05uy; 0x45uy; 0xe1uy; 0x7cuy; 0xdeuy;
    0xdauy; 0xa8uy; 0x33uy; 0xb7uy; 0xd6uy; 0xb8uy; 0xa7uy; 0x02uy;
    0x03uy; 0x8buy; 0x27uy; 0x4euy; 0xaeuy; 0xa3uy; 0xf4uy; 0xe4uy;
    0xbeuy; 0x9duy; 0x91uy; 0x4euy; 0xebuy; 0x61uy; 0xf1uy; 0x70uy;
    0x2euy; 0x69uy; 0x6cuy; 0x20uy; 0x3auy; 0x12uy; 0x68uy; 0x54uy
  ]

(** KAT: RFC 4231 TC1, HMAC-SHA-512.
    Normalization evaluates the full HMAC-SHA-512 computation (two SHA-512 calls)
    on the concrete test vector inputs. *)
val hmac_sha512_kat_tc1 : unit
    -> Lemma (hmac_sha512 rfc4231_tc1_key rfc4231_tc1_data ==
              rfc4231_tc1_expected_512)
#push-options "--fuel 100 --ifuel 100 --z3rlimit 600000"
let hmac_sha512_kat_tc1 () =
  assert_norm (hmac_sha512 rfc4231_tc1_key rfc4231_tc1_data ==
               rfc4231_tc1_expected_512)
#pop-options

(** RFC 4231 Test Case 2:
    Key  = "Jefe" = 0x4a656665
    Data = "what do ya want for nothing?" *)
let rfc4231_tc2_key : seq UInt8.t =
  of_byte_list [0x4auy; 0x65uy; 0x66uy; 0x65uy]

let rfc4231_tc2_data : seq UInt8.t =
  of_byte_list [
    0x77uy; 0x68uy; 0x61uy; 0x74uy; 0x20uy; 0x64uy; 0x6fuy; 0x20uy;
    0x79uy; 0x61uy; 0x20uy; 0x77uy; 0x61uy; 0x6euy; 0x74uy; 0x20uy;
    0x66uy; 0x6fuy; 0x72uy; 0x20uy; 0x6euy; 0x6fuy; 0x74uy; 0x68uy;
    0x69uy; 0x6euy; 0x67uy; 0x3fuy
  ]

let rfc4231_tc2_expected_256 : seq UInt8.t =
  of_byte_list [
    0x5buy; 0xdcuy; 0xc1uy; 0x46uy; 0xbfuy; 0x60uy; 0x75uy; 0x4euy;
    0x6auy; 0x04uy; 0x24uy; 0x26uy; 0x08uy; 0x95uy; 0x75uy; 0xc7uy;
    0x5auy; 0x00uy; 0x3fuy; 0x08uy; 0x9duy; 0x27uy; 0x39uy; 0x83uy;
    0x9duy; 0xecuy; 0x58uy; 0xb9uy; 0x64uy; 0xecuy; 0x38uy; 0x43uy
  ]

(** KAT: RFC 4231 TC2, HMAC-SHA-256.
    Normalization evaluates the full HMAC-SHA-256 computation on TC2 inputs. *)
val hmac_sha256_kat_tc2 : unit
    -> Lemma (hmac_sha256 rfc4231_tc2_key rfc4231_tc2_data ==
              rfc4231_tc2_expected_256)
#push-options "--fuel 100 --ifuel 100 --z3rlimit 600000"
let hmac_sha256_kat_tc2 () =
  assert_norm (hmac_sha256 rfc4231_tc2_key rfc4231_tc2_data ==
               rfc4231_tc2_expected_256)
#pop-options
