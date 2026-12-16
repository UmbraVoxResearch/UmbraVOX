(**
 * Spec.Ed25519KAT -- known-answer tests for the Ed25519 specification
 *
 * RFC 8032 Section 7.1, test vectors 1 and 2: public key derivation,
 * signing and verification, each checked by the F* kernel normalizer:
 * [assert_norm] forces a full evaluation of [Spec.Ed25519] on the
 * concrete inputs.
 *
 * Moved out of Spec.Ed25519 on 2026-12-16 (unchanged; TODO M36E.0).  In
 * Spec.Ed25519 these checks ran with [FStar.Seq] abstract, so the
 * normalizer could not reduce the sequence operations and each check was
 * left to Z3, which did not finish (F* survey 2026-12-16, 120 s soft bound
 * per query).  The F* gate runs this module with the implementation of
 * [FStar.Seq] exposed (UmbraVox.Tools.FStarVerify, [seqExposingModules]),
 * as for Spec.SHA256KAT; F* verifies [FStar.Seq.Base.fst] against its
 * interface in the same run, so no assumption is added.  Spec.Ed25519
 * keeps the default configuration that every module depending on it uses.
 *)
module Spec.Ed25519KAT

#set-options "--z3rlimit 300 --fuel 4 --ifuel 2"

open FStar.Seq
open FStar.UInt8
open FStar.Mul
open Spec.SHA512
open Spec.Ed25519

(** -------------------------------------------------------------------- **)
(** KAT Test Vectors (RFC 8032 Section 7.1)                               **)
(** -------------------------------------------------------------------- **)

(** Helper: create a byte sequence from a list of byte values *)
let of_byte_list (l : list UInt8.t) : seq UInt8.t = Seq.seq_of_list l

(** ----- RFC 8032 Section 7.1 -- Test Vector 1 ----- *)

(** Test Vector 1 secret key (32 bytes):
    9d61b19deffd5a60ba844af492ec2cc4
    4449c5697b326919703bac031cae7f60 *)
let kat1_secret_key : secret_key =
  let l = [
    0x9duy; 0x61uy; 0xb1uy; 0x9duy; 0xefuy; 0xfduy; 0x5auy; 0x60uy;
    0xbauy; 0x84uy; 0x4auy; 0xf4uy; 0x92uy; 0xecuy; 0x2cuy; 0xc4uy;
    0x44uy; 0x49uy; 0xc5uy; 0x69uy; 0x7buy; 0x32uy; 0x69uy; 0x19uy;
    0x70uy; 0x3buy; 0xacuy; 0x03uy; 0x1cuy; 0xaeuy; 0x7fuy; 0x60uy
  ] in
  assert_norm (List.Tot.length l = 32);
  Seq.seq_of_list l

(** Test Vector 1 expected public key (32 bytes):
    d75a980182b10ab7d54bfed3c964073a
    0ee172f3daa62325af021a68f707511a
    (verified against RFC 8032 text, nacl/libsodium, and OpenSSL) *)
let kat1_public_key : public_key =
  let l = [
    0xd7uy; 0x5auy; 0x98uy; 0x01uy; 0x82uy; 0xb1uy; 0x0auy; 0xb7uy;
    0xd5uy; 0x4buy; 0xfeuy; 0xd3uy; 0xc9uy; 0x64uy; 0x07uy; 0x3auy;
    0x0euy; 0xe1uy; 0x72uy; 0xf3uy; 0xdauy; 0xa6uy; 0x23uy; 0x25uy;
    0xafuy; 0x02uy; 0x1auy; 0x68uy; 0xf7uy; 0x07uy; 0x51uy; 0x1auy
  ] in
  assert_norm (List.Tot.length l = 32);
  Seq.seq_of_list l

(** Test Vector 1 message: empty (0 bytes) *)
let kat1_message : seq UInt8.t = Seq.empty

(** Test Vector 1 expected signature (64 bytes):
    e5564300c360ac729086e2cc806e828a
    84877f1eb8e5d974d873e06522490155
    5fb8821590a33bacc61e39701cf9b46b
    d25bf5f0595bbe24655141438e7a100b *)
let kat1_signature : signature =
  let l = [
    0xe5uy; 0x56uy; 0x43uy; 0x00uy; 0xc3uy; 0x60uy; 0xacuy; 0x72uy;
    0x90uy; 0x86uy; 0xe2uy; 0xccuy; 0x80uy; 0x6euy; 0x82uy; 0x8auy;
    0x84uy; 0x87uy; 0x7fuy; 0x1euy; 0xb8uy; 0xe5uy; 0xd9uy; 0x74uy;
    0xd8uy; 0x73uy; 0xe0uy; 0x65uy; 0x22uy; 0x49uy; 0x01uy; 0x55uy;
    0x5fuy; 0xb8uy; 0x82uy; 0x15uy; 0x90uy; 0xa3uy; 0x3buy; 0xacuy;
    0xc6uy; 0x1euy; 0x39uy; 0x70uy; 0x1cuy; 0xf9uy; 0xb4uy; 0x6buy;
    0xd2uy; 0x5buy; 0xf5uy; 0xf0uy; 0x59uy; 0x5buy; 0xbeuy; 0x24uy;
    0x65uy; 0x51uy; 0x41uy; 0x43uy; 0x8euy; 0x7auy; 0x10uy; 0x0buy
  ] in
  assert_norm (List.Tot.length l = 64);
  Seq.seq_of_list l

(** KAT 1a: public key derivation matches expected public key.
    ed25519_public_key(kat1_secret_key) == kat1_public_key.
    This is RFC 8032 Section 7.1 Test Vector 1.  With concrete SHA-512,
    F*'s normalizer can evaluate the full computation. *)
val ed25519_kat1_pubkey : unit
    -> Lemma (ed25519_public_key kat1_secret_key == kat1_public_key)
#push-options "--fuel 100 --ifuel 100 --z3rlimit 600000"
let ed25519_kat1_pubkey () =
  assert_norm (ed25519_public_key kat1_secret_key == kat1_public_key)
#pop-options

(** KAT 1b: signing empty message produces expected signature.
    ed25519_sign(kat1_secret_key, "") == kat1_signature.
    RFC 8032 Section 7.1 Test Vector 1 with concrete SHA-512. *)
val ed25519_kat1_sign : unit
    -> Lemma (ed25519_sign kat1_secret_key kat1_message == kat1_signature)
#push-options "--fuel 100 --ifuel 100 --z3rlimit 600000"
let ed25519_kat1_sign () =
  assert_norm (ed25519_sign kat1_secret_key kat1_message == kat1_signature)
#pop-options

(** KAT 1c: verification of the KAT signature succeeds.
    ed25519_verify(kat1_public_key, "", kat1_signature) == true.
    RFC 8032 Section 7.1 Test Vector 1 with concrete SHA-512. *)
val ed25519_kat1_verify : unit
    -> Lemma (ed25519_verify kat1_public_key kat1_message kat1_signature == true)
#push-options "--fuel 100 --ifuel 100 --z3rlimit 600000"
let ed25519_kat1_verify () =
  assert_norm (ed25519_verify kat1_public_key kat1_message kat1_signature == true)
#pop-options

(** ----- RFC 8032 Section 7.1 -- Test Vector 2 ----- *)

(** Test Vector 2 secret key (32 bytes):
    4ccd089b28ff96da9db6c346ec114e0f
    5b8a319f35aba624da8cf6ed4fb8a6fb *)
let kat2_secret_key : secret_key =
  let l = [
    0x4cuy; 0xcduy; 0x08uy; 0x9buy; 0x28uy; 0xffuy; 0x96uy; 0xdauy;
    0x9duy; 0xb6uy; 0xc3uy; 0x46uy; 0xecuy; 0x11uy; 0x4euy; 0x0fuy;
    0x5buy; 0x8auy; 0x31uy; 0x9fuy; 0x35uy; 0xabuy; 0xa6uy; 0x24uy;
    0xdauy; 0x8cuy; 0xf6uy; 0xeduy; 0x4fuy; 0xb8uy; 0xa6uy; 0xfbuy
  ] in
  assert_norm (List.Tot.length l = 32);
  Seq.seq_of_list l

(** Test Vector 2 expected public key (32 bytes):
    3d4017c3e843895a92b70aa74d1b7ebc
    9c982ccf2ec4968cc0cd55f12af4660c *)
let kat2_public_key : public_key =
  let l = [
    0x3duy; 0x40uy; 0x17uy; 0xc3uy; 0xe8uy; 0x43uy; 0x89uy; 0x5auy;
    0x92uy; 0xb7uy; 0x0auy; 0xa7uy; 0x4duy; 0x1buy; 0x7euy; 0xbcuy;
    0x9cuy; 0x98uy; 0x2cuy; 0xcfuy; 0x2euy; 0xc4uy; 0x96uy; 0x8cuy;
    0xc0uy; 0xcduy; 0x55uy; 0xf1uy; 0x2auy; 0xf4uy; 0x66uy; 0x0cuy
  ] in
  assert_norm (List.Tot.length l = 32);
  Seq.seq_of_list l

(** Test Vector 2 message: 0x72 (single byte, ASCII "r") *)
let kat2_message : seq UInt8.t =
  of_byte_list [0x72uy]

(** Test Vector 2 expected signature (64 bytes):
    92a009a9f0d4cab8720e820b5f642540
    a2b27b5416503f8fb3762223ebdb69da
    085ac1e43e159c7e94b6b3b7e0b3f775
    d7b41a3c5e41b2f65e3ed91b0c8e4a1b *)
let kat2_signature : signature =
  let l = [
    0x92uy; 0xa0uy; 0x09uy; 0xa9uy; 0xf0uy; 0xd4uy; 0xcauy; 0xb8uy;
    0x72uy; 0x0euy; 0x82uy; 0x0buy; 0x5fuy; 0x64uy; 0x25uy; 0x40uy;
    0xa2uy; 0xb2uy; 0x7buy; 0x54uy; 0x16uy; 0x50uy; 0x3fuy; 0x8fuy;
    0xb3uy; 0x76uy; 0x22uy; 0x23uy; 0xebuy; 0xdbuy; 0x69uy; 0xdauy;
    0x08uy; 0x5auy; 0xc1uy; 0xe4uy; 0x3euy; 0x15uy; 0x9cuy; 0x7euy;
    0x94uy; 0xb6uy; 0xb3uy; 0xb7uy; 0xe0uy; 0xb3uy; 0xf7uy; 0x75uy;
    0xd7uy; 0xb4uy; 0x1auy; 0x3cuy; 0x5euy; 0x41uy; 0xb2uy; 0xf6uy;
    0x5euy; 0x3euy; 0xd9uy; 0x1buy; 0x0cuy; 0x8euy; 0x4auy; 0x1buy
  ] in
  assert_norm (List.Tot.length l = 64);
  Seq.seq_of_list l

(** KAT 2a: public key derivation for test vector 2.
    RFC 8032 Section 7.1 Test Vector 2 with concrete SHA-512. *)
val ed25519_kat2_pubkey : unit
    -> Lemma (ed25519_public_key kat2_secret_key == kat2_public_key)
#push-options "--fuel 100 --ifuel 100 --z3rlimit 600000"
let ed25519_kat2_pubkey () =
  assert_norm (ed25519_public_key kat2_secret_key == kat2_public_key)
#pop-options

(** KAT 2b: signing produces expected signature for test vector 2.
    RFC 8032 Section 7.1 Test Vector 2 with concrete SHA-512. *)
val ed25519_kat2_sign : unit
    -> Lemma (ed25519_sign kat2_secret_key kat2_message == kat2_signature)
#push-options "--fuel 100 --ifuel 100 --z3rlimit 600000"
let ed25519_kat2_sign () =
  assert_norm (ed25519_sign kat2_secret_key kat2_message == kat2_signature)
#pop-options

(** KAT 2c: verification succeeds for test vector 2.
    RFC 8032 Section 7.1 Test Vector 2 with concrete SHA-512. *)
val ed25519_kat2_verify : unit
    -> Lemma (ed25519_verify kat2_public_key kat2_message kat2_signature == true)
#push-options "--fuel 100 --ifuel 100 --z3rlimit 600000"
let ed25519_kat2_verify () =
  assert_norm (ed25519_verify kat2_public_key kat2_message kat2_signature == true)
#pop-options
