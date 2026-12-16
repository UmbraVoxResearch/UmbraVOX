(**
 * Spec.Poly1305KAT -- known-answer test for the Poly1305 specification
 *
 * RFC 8439 Section 2.5.2, checked by the F* kernel normalizer:
 * [assert_norm] forces a full evaluation of [Spec.Poly1305.poly1305] on
 * the concrete inputs.
 *
 * Moved out of Spec.Poly1305 on 2026-12-16, unchanged (TODO M36D).  In
 * Spec.Poly1305 the check ran with [FStar.Seq] abstract, so the
 * normalizer could not reduce the sequence operations and left them to
 * Z3, which did not finish (F* survey 2026-12-16: two queries cancelled at
 * 120 s).  The F* gate runs this module with the implementation of
 * [FStar.Seq] exposed (UmbraVox.Tools.FStarVerify, [seqExposingModules]),
 * as for Spec.SHA256KAT; F* verifies [FStar.Seq.Base.fst] against its
 * interface in the same run, so no assumption is added.  Spec.Poly1305
 * keeps the default configuration that every module depending on it uses.
 *)
module Spec.Poly1305KAT

#set-options "--z3rlimit 300 --fuel 4 --ifuel 2"

open FStar.Seq
open FStar.UInt8
open FStar.Mul
open Spec.Poly1305

(** -------------------------------------------------------------------- **)
(** KAT Vector (RFC 8439, Section 2.5.2)                                 **)
(** -------------------------------------------------------------------- **)

let of_byte_list (l : list UInt8.t) : seq UInt8.t = Seq.seq_of_list l

(** RFC 8439 Section 2.5.2:
    Key = 85d6be7857556d337f4452fe42d506a80103808afb0db2fd4abff6af4149f51b
    Msg = "Cryptographic Forum Research Group"
    Tag = a8061dc1305136c6c22b8baf0c0127a9 *)
let rfc8439_key : seq UInt8.t =
  of_byte_list [
    0x85uy; 0xd6uy; 0xbeuy; 0x78uy; 0x57uy; 0x55uy; 0x6duy; 0x33uy;
    0x7fuy; 0x44uy; 0x52uy; 0xfeuy; 0x42uy; 0xd5uy; 0x06uy; 0xa8uy;
    0x01uy; 0x03uy; 0x80uy; 0x8auy; 0xfbuy; 0x0duy; 0xb2uy; 0xfduy;
    0x4auy; 0xbfuy; 0xf6uy; 0xafuy; 0x41uy; 0x49uy; 0xf5uy; 0x1buy
  ]

let rfc8439_msg : seq UInt8.t =
  of_byte_list [
    0x43uy; 0x72uy; 0x79uy; 0x70uy; 0x74uy; 0x6fuy; 0x67uy; 0x72uy;
    0x61uy; 0x70uy; 0x68uy; 0x69uy; 0x63uy; 0x20uy; 0x46uy; 0x6fuy;
    0x72uy; 0x75uy; 0x6duy; 0x20uy; 0x52uy; 0x65uy; 0x73uy; 0x65uy;
    0x61uy; 0x72uy; 0x63uy; 0x68uy; 0x20uy; 0x47uy; 0x72uy; 0x6fuy;
    0x75uy; 0x70uy
  ]

let rfc8439_expected_tag : seq UInt8.t =
  of_byte_list [
    0xa8uy; 0x06uy; 0x1duy; 0xc1uy; 0x30uy; 0x51uy; 0x36uy; 0xc6uy;
    0xc2uy; 0x2buy; 0x8buy; 0xafuy; 0x0cuy; 0x01uy; 0x27uy; 0xa9uy
  ]

(** The key has exactly 32 bytes — needed for poly1305_rfc8439_kat *)
let _ = assert_norm (List.Tot.length [
    0x85uy; 0xd6uy; 0xbeuy; 0x78uy; 0x57uy; 0x55uy; 0x6duy; 0x33uy;
    0x7fuy; 0x44uy; 0x52uy; 0xfeuy; 0x42uy; 0xd5uy; 0x06uy; 0xa8uy;
    0x01uy; 0x03uy; 0x80uy; 0x8auy; 0xfbuy; 0x0duy; 0xb2uy; 0xfduy;
    0x4auy; 0xbfuy; 0xf6uy; 0xafuy; 0x41uy; 0x49uy; 0xf5uy; 0x1buy
  ] = 32)

(** KAT: poly1305 is now fully concrete (le_to_nat, bitwise_and, nat_to_le
    are all defined).  The normalizer can evaluate the full computation. *)
val poly1305_rfc8439_kat : unit
    -> Lemma (requires Seq.length rfc8439_key = key_size)
             (ensures  poly1305 rfc8439_key rfc8439_msg == rfc8439_expected_tag)
#push-options "--z3rlimit 200000 --fuel 100 --ifuel 0"
let poly1305_rfc8439_kat () =
  assert_norm (Seq.length rfc8439_key = key_size);
  assert_norm (poly1305 rfc8439_key rfc8439_msg == rfc8439_expected_tag)
#pop-options
