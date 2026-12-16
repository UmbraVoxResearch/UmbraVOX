(**
 * Spec.HKDFKAT -- known-answer tests for the HKDF specification
 *
 * RFC 5869 test vectors, each checked by the F* kernel normalizer:
 * [assert_norm] forces a full evaluation of [Spec.HKDF] (and of the hash
 * under it) on the concrete inputs.
 *
 * Moved out of Spec.HKDF on 2026-12-16, unchanged (TODO M36D).  In
 * Spec.HKDF these checks ran with [FStar.Seq] abstract, so the normalizer
 * could not reduce the sequence operations and left them to Z3, which
 * did not finish in the F* gate (TIMEOUT at 3600 s).  The F* gate runs this
 * module with the implementation of [FStar.Seq] exposed
 * (UmbraVox.Tools.FStarVerify, [seqExposingModules]), as for
 * Spec.SHA256KAT; F* verifies [FStar.Seq.Base.fst] against its interface
 * in the same run, so no assumption is added.  Spec.HKDF keeps the default
 * configuration that every module depending on it uses.
 *)
module Spec.HKDFKAT

#set-options "--z3rlimit 300 --fuel 4 --ifuel 2"

open FStar.Seq
open FStar.UInt8
open FStar.Mul
open Spec.HKDF

(** -------------------------------------------------------------------- **)
(** KAT Test Vectors (RFC 5869)                                          **)
(** -------------------------------------------------------------------- **)

let of_byte_list (l : list UInt8.t) : seq UInt8.t = Seq.seq_of_list l

(** RFC 5869 Test Case 1 (HMAC-SHA-256):
    IKM  = 0x0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b (22 bytes)
    salt = 0x000102030405060708090a0b0c (13 bytes)
    info = 0xf0f1f2f3f4f5f6f7f8f9 (10 bytes)
    L    = 42
    PRK  = 077709362c2e32df0ddc3f0dc47bba63
           90b6c73bb50f9c3122ec844ad7c2b3e5
    OKM  = 3cb25f25faacd57a90434f64d0362f2a
           2d2d0a90cf1a5a4c5db02d56ecc4c5bf
           34007208d5b887185865 *)
let rfc5869_tc1_ikm : seq UInt8.t = Seq.create 22 0x0buy

let rfc5869_tc1_salt : seq UInt8.t =
  of_byte_list [
    0x00uy; 0x01uy; 0x02uy; 0x03uy; 0x04uy; 0x05uy; 0x06uy; 0x07uy;
    0x08uy; 0x09uy; 0x0auy; 0x0buy; 0x0cuy
  ]

let rfc5869_tc1_info : seq UInt8.t =
  of_byte_list [
    0xf0uy; 0xf1uy; 0xf2uy; 0xf3uy; 0xf4uy; 0xf5uy; 0xf6uy; 0xf7uy;
    0xf8uy; 0xf9uy
  ]

let rfc5869_tc1_prk : seq UInt8.t =
  of_byte_list [
    0x07uy; 0x77uy; 0x09uy; 0x36uy; 0x2cuy; 0x2euy; 0x32uy; 0xdfuy;
    0x0duy; 0xdcuy; 0x3fuy; 0x0duy; 0xc4uy; 0x7buy; 0xbauy; 0x63uy;
    0x90uy; 0xb6uy; 0xc7uy; 0x3buy; 0xb5uy; 0x0fuy; 0x9cuy; 0x31uy;
    0x22uy; 0xecuy; 0x84uy; 0x4auy; 0xd7uy; 0xc2uy; 0xb3uy; 0xe5uy
  ]

let rfc5869_tc1_okm : seq UInt8.t =
  of_byte_list [
    0x3cuy; 0xb2uy; 0x5fuy; 0x25uy; 0xfauy; 0xacuy; 0xd5uy; 0x7auy;
    0x90uy; 0x43uy; 0x4fuy; 0x64uy; 0xd0uy; 0x36uy; 0x2fuy; 0x2auy;
    0x2duy; 0x2duy; 0x0auy; 0x90uy; 0xcfuy; 0x1auy; 0x5auy; 0x4cuy;
    0x5duy; 0xb0uy; 0x2duy; 0x56uy; 0xecuy; 0xc4uy; 0xc5uy; 0xbfuy;
    0x34uy; 0x00uy; 0x72uy; 0x08uy; 0xd5uy; 0xb8uy; 0x87uy; 0x18uy;
    0x58uy; 0x65uy
  ]

(** KAT: RFC 5869 TC1 Extract.
    Normalization evaluates HMAC-SHA-256(salt, ikm) on the concrete inputs. *)
val hkdf_sha256_kat_tc1_extract : unit
    -> Lemma (hkdf_sha256_extract rfc5869_tc1_salt rfc5869_tc1_ikm ==
              rfc5869_tc1_prk)
#push-options "--fuel 100 --ifuel 100 --z3rlimit 600000"
let hkdf_sha256_kat_tc1_extract () =
  assert_norm (hkdf_sha256_extract rfc5869_tc1_salt rfc5869_tc1_ikm ==
               rfc5869_tc1_prk)
#pop-options

(** KAT: RFC 5869 TC1 Expand.
    Normalization evaluates HKDF-Expand with 2 HMAC-SHA-256 iterations. *)
val hkdf_sha256_kat_tc1_expand : unit
    -> Lemma (hkdf_sha256_expand rfc5869_tc1_prk rfc5869_tc1_info 42 ==
              rfc5869_tc1_okm)
#push-options "--fuel 100 --ifuel 100 --z3rlimit 900000"
let hkdf_sha256_kat_tc1_expand () =
  assert_norm (hkdf_sha256_expand rfc5869_tc1_prk rfc5869_tc1_info 42 ==
               rfc5869_tc1_okm)
#pop-options

(** KAT: RFC 5869 TC1 full HKDF (extract + expand combined).
    Normalization evaluates the full HKDF-SHA-256 pipeline. *)
val hkdf_sha256_kat_tc1_full : unit
    -> Lemma (hkdf_sha256 rfc5869_tc1_salt rfc5869_tc1_ikm
                          rfc5869_tc1_info 42 == rfc5869_tc1_okm)
#push-options "--fuel 100 --ifuel 100 --z3rlimit 900000"
let hkdf_sha256_kat_tc1_full () =
  assert_norm (hkdf_sha256 rfc5869_tc1_salt rfc5869_tc1_ikm
                           rfc5869_tc1_info 42 == rfc5869_tc1_okm)
#pop-options
