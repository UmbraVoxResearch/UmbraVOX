(**
 * Spec.GCMKAT -- known-answer tests for the GCM specification
 *
 * Test Cases 13 and 15 of the GCM specification (AES-256, 96-bit IV),
 * checked by the F* kernel normalizer: each [assert_norm] forces a full
 * evaluation of [Spec.GCM.gcm_encrypt], with [Spec.AES256.aes_encrypt] as
 * the block cipher, on the concrete vector, and the ciphertext and the tag
 * are compared byte by byte with the published values.  A third check
 * feeds TC15 with a corrupted tag to [Spec.GCM.gcm_decrypt] and gets
 * [None].  No SMT fuel is involved: the solver only sees the residual
 * goal.
 *
 * Provenance (M40.79): the numbers and the values follow the document
 * "The Galois/Counter Mode of Operation (GCM)" by D. McGrew and J. Viega
 * (Appendix B, AES Test Vectors).  Both vectors were re-read on
 * 2026-12-11 from the Internet Archive's copy of the NIST CSRC file
 * gcm-spec.pdf (snapshot 20151222102841, SHA-256 of the PDF
 * 8cec9d63d2e28400773fff488c7aa9fcecb9636d50d994baca3cc025aa23df95) and
 * compared field by field with the lists below.  The unverified draft
 * called them Test Cases 14 and 16 and cited SP 800-38D; the numbered
 * cases are those of the McGrew-Viega document, where 13 is the all-zero
 * key with an empty plaintext and 15 the [feffe992..] key with 64 bytes
 * of plaintext and no associated data.  The expected bytes are literals
 * of this file; the checks below show that the specification computes
 * them, nothing more.
 *
 * Why the tests are separate from [Spec.GCM]: the correctness lemmas there
 * ([gcm_roundtrip], [gcm_tag_integrity]) hold for every block cipher, so
 * they cannot show that the specified algorithm is GCM; only the standard's
 * answers can.  The tests need a configuration of their own (below), and
 * keeping them out leaves the specification in the default one.
 *
 * Configuration as for [Spec.AES256KAT] (M40.75): F* keeps sequences
 * abstract behind [FStar.Seq.Base.fsti], so in a default run the normalizer
 * never reduces [Seq.index], [Seq.slice], [Seq.append] or [Seq.init].  The
 * verification runner passes the implementation with
 * [--expose_interfaces FStar.Seq.Base.fst] for this module
 * (UmbraVox.Tools.FStarVerify, [seqExposingModules]); F* verifies
 * [FStar.Seq.Base.fst] against its interface in the same run, so no
 * assumption is added.  The checked files that depend on [FStar.Seq] are
 * stale under that configuration and are re-verified, so nothing is cached
 * for this module and a run costs the verification of its dependencies.
 *
 * Shapes: the vectors are lists of literals wrapped with [Seq.seq_of_list],
 * and every result is compared as a list of bytes ([bytes16], [bytes64]),
 * the form of [Spec.AES256KAT.bytes16].
 *
 * The normalizer's work is not visible in [--query_stats] times (those
 * only measure the solver); see the verify runner's wall clock.
 *)
module Spec.GCMKAT

#set-options "--z3rlimit 2000 --fuel 0 --ifuel 0"

open FStar.Seq
open FStar.UInt8
(* The products in the argument refinements are written with [*]: in F*
   2026.03 that is the tuple operator unless FStar.Mul is opened. *)
open FStar.Mul

module G = Spec.GCM

(** The [n] bytes of [s] from index [i], as a list.  The measure is [n]:
   the index grows with the recursion, so the default order on the
   arguments does not decrease. *)
let rec bytes_from (s : seq UInt8.t) (i : nat) (n : nat{i + n <= Seq.length s})
  : Tot (list UInt8.t) (decreases n) =
  if n = 0 then []
  else Seq.index s i :: bytes_from s (i + 1) (n - 1)

(** A 16-byte result (a block or a tag), as a list. *)
let bytes16 (s : seq UInt8.t{Seq.length s = 16}) : list UInt8.t =
  bytes_from s 0 16

(** A 64-byte result, as a list. *)
let bytes64 (s : seq UInt8.t{Seq.length s = 64}) : list UInt8.t =
  bytes_from s 0 64

(** -------------------------------------------------------------------- **)
(** GCM specification, Test Case 13: AES-256-GCM, empty plaintext        **)
(** -------------------------------------------------------------------- **)

let tc13_key_bytes : list UInt8.t = [
    0x00uy; 0x00uy; 0x00uy; 0x00uy; 0x00uy; 0x00uy; 0x00uy; 0x00uy
  ; 0x00uy; 0x00uy; 0x00uy; 0x00uy; 0x00uy; 0x00uy; 0x00uy; 0x00uy
  ; 0x00uy; 0x00uy; 0x00uy; 0x00uy; 0x00uy; 0x00uy; 0x00uy; 0x00uy
  ; 0x00uy; 0x00uy; 0x00uy; 0x00uy; 0x00uy; 0x00uy; 0x00uy; 0x00uy
  ]
let tc13_nonce_bytes : list UInt8.t = [
    0x00uy; 0x00uy; 0x00uy; 0x00uy; 0x00uy; 0x00uy
  ; 0x00uy; 0x00uy; 0x00uy; 0x00uy; 0x00uy; 0x00uy
  ]
let tc13_tag_bytes : list UInt8.t =
  [ 0x53uy; 0x0fuy; 0x8auy; 0xfbuy; 0xc7uy; 0x45uy; 0x36uy; 0xb9uy
  ; 0xa9uy; 0x63uy; 0xb4uy; 0xf1uy; 0xc4uy; 0xcbuy; 0x73uy; 0x8buy ]

let tc13_key   : seq UInt8.t = Seq.seq_of_list tc13_key_bytes
let tc13_nonce : seq UInt8.t = Seq.seq_of_list tc13_nonce_bytes

(** Vector shapes, established once on the lists and then available to the
    solver as facts. *)
let tc13_key_ok : squash (Seq.length tc13_key = G.key_size) =
  assert_norm (List.Tot.length tc13_key_bytes = G.key_size)
let tc13_nonce_ok : squash (Seq.length tc13_nonce = G.nonce_size) =
  assert_norm (List.Tot.length tc13_nonce_bytes = G.nonce_size)

(** The AES-256 block cipher keyed with the TC13 key. *)
let tc13_encrypt : G.aes_encrypt_fn_full = Spec.AES256.aes_encrypt tc13_key

(** TC13: the plaintext and the associated data are empty, so the tag is
    E_K(J0) XOR GHASH_H(0^128 || len), len = 0^64 || 0^64. *)
let tc13_result = G.gcm_encrypt tc13_encrypt tc13_key tc13_nonce Seq.empty Seq.empty

val gcm_kat_tc13 : unit -> Lemma (bytes16 tc13_result.tag == tc13_tag_bytes)
let gcm_kat_tc13 () =
  assert_norm (bytes16 tc13_result.tag == tc13_tag_bytes)

(** -------------------------------------------------------------------- **)
(** GCM specification, Test Case 15: AES-256-GCM, 64 bytes of plaintext  **)
(** -------------------------------------------------------------------- **)

let tc15_key_bytes : list UInt8.t = [
    0xfeuy; 0xffuy; 0xe9uy; 0x92uy; 0x86uy; 0x65uy; 0x73uy; 0x1cuy
  ; 0x6duy; 0x6auy; 0x8fuy; 0x94uy; 0x67uy; 0x30uy; 0x83uy; 0x08uy
  ; 0xfeuy; 0xffuy; 0xe9uy; 0x92uy; 0x86uy; 0x65uy; 0x73uy; 0x1cuy
  ; 0x6duy; 0x6auy; 0x8fuy; 0x94uy; 0x67uy; 0x30uy; 0x83uy; 0x08uy
  ]
let tc15_nonce_bytes : list UInt8.t = [
    0xcauy; 0xfeuy; 0xbauy; 0xbeuy; 0xfauy; 0xceuy; 0xdbuy; 0xaduy
  ; 0xdeuy; 0xcauy; 0xf8uy; 0x88uy
  ]
let tc15_plaintext_bytes : list UInt8.t = [
    0xd9uy; 0x31uy; 0x32uy; 0x25uy; 0xf8uy; 0x84uy; 0x06uy; 0xe5uy
  ; 0xa5uy; 0x59uy; 0x09uy; 0xc5uy; 0xafuy; 0xf5uy; 0x26uy; 0x9auy
  ; 0x86uy; 0xa7uy; 0xa9uy; 0x53uy; 0x15uy; 0x34uy; 0xf7uy; 0xdauy
  ; 0x2euy; 0x4cuy; 0x30uy; 0x3duy; 0x8auy; 0x31uy; 0x8auy; 0x72uy
  ; 0x1cuy; 0x3cuy; 0x0cuy; 0x95uy; 0x95uy; 0x68uy; 0x09uy; 0x53uy
  ; 0x2fuy; 0xcfuy; 0x0euy; 0x24uy; 0x49uy; 0xa6uy; 0xb5uy; 0x25uy
  ; 0xb1uy; 0x6auy; 0xeduy; 0xf5uy; 0xaauy; 0x0duy; 0xe6uy; 0x57uy
  ; 0xbauy; 0x63uy; 0x7buy; 0x39uy; 0x1auy; 0xafuy; 0xd2uy; 0x55uy
  ]
let tc15_ciphertext_bytes : list UInt8.t = [
    0x52uy; 0x2duy; 0xc1uy; 0xf0uy; 0x99uy; 0x56uy; 0x7duy; 0x07uy
  ; 0xf4uy; 0x7fuy; 0x37uy; 0xa3uy; 0x2auy; 0x84uy; 0x42uy; 0x7duy
  ; 0x64uy; 0x3auy; 0x8cuy; 0xdcuy; 0xbfuy; 0xe5uy; 0xc0uy; 0xc9uy
  ; 0x75uy; 0x98uy; 0xa2uy; 0xbduy; 0x25uy; 0x55uy; 0xd1uy; 0xaauy
  ; 0x8cuy; 0xb0uy; 0x8euy; 0x48uy; 0x59uy; 0x0duy; 0xbbuy; 0x3duy
  ; 0xa7uy; 0xb0uy; 0x8buy; 0x10uy; 0x56uy; 0x82uy; 0x88uy; 0x38uy
  ; 0xc5uy; 0xf6uy; 0x1euy; 0x63uy; 0x93uy; 0xbauy; 0x7auy; 0x0auy
  ; 0xbcuy; 0xc9uy; 0xf6uy; 0x62uy; 0x89uy; 0x80uy; 0x15uy; 0xaduy
  ]
let tc15_tag_bytes : list UInt8.t =
  [ 0xb0uy; 0x94uy; 0xdauy; 0xc5uy; 0xd9uy; 0x34uy; 0x71uy; 0xbduy
  ; 0xecuy; 0x1auy; 0x50uy; 0x22uy; 0x70uy; 0xe3uy; 0xccuy; 0x6cuy ]

(** The TC15 tag with its first byte changed (0xb0 -> 0xb1). *)
let tc15_bad_tag_bytes : list UInt8.t =
  [ 0xb1uy; 0x94uy; 0xdauy; 0xc5uy; 0xd9uy; 0x34uy; 0x71uy; 0xbduy
  ; 0xecuy; 0x1auy; 0x50uy; 0x22uy; 0x70uy; 0xe3uy; 0xccuy; 0x6cuy ]

let tc15_key       : seq UInt8.t = Seq.seq_of_list tc15_key_bytes
let tc15_nonce     : seq UInt8.t = Seq.seq_of_list tc15_nonce_bytes
let tc15_plaintext : seq UInt8.t = Seq.seq_of_list tc15_plaintext_bytes
let tc15_ciphertext : seq UInt8.t = Seq.seq_of_list tc15_ciphertext_bytes
let tc15_tag       : seq UInt8.t = Seq.seq_of_list tc15_tag_bytes
let tc15_bad_tag   : seq UInt8.t = Seq.seq_of_list tc15_bad_tag_bytes

let tc15_key_ok : squash (Seq.length tc15_key = G.key_size) =
  assert_norm (List.Tot.length tc15_key_bytes = G.key_size)
let tc15_nonce_ok : squash (Seq.length tc15_nonce = G.nonce_size) =
  assert_norm (List.Tot.length tc15_nonce_bytes = G.nonce_size)
let tc15_pt_ok : squash (Seq.length tc15_plaintext = 64) =
  assert_norm (List.Tot.length tc15_plaintext_bytes = 64)
let tc15_ct_ok : squash (Seq.length tc15_ciphertext = 64) =
  assert_norm (List.Tot.length tc15_ciphertext_bytes = 64)
let tc15_tag_ok : squash (Seq.length tc15_tag = G.tag_size) =
  assert_norm (List.Tot.length tc15_tag_bytes = G.tag_size)
let tc15_bad_tag_ok : squash (Seq.length tc15_bad_tag = G.tag_size) =
  assert_norm (List.Tot.length tc15_bad_tag_bytes = G.tag_size)

(** The AES-256 block cipher keyed with the TC15 key. *)
let tc15_encrypt : G.aes_encrypt_fn_full = Spec.AES256.aes_encrypt tc15_key

(** TC15: four GCTR blocks and a GHASH over the padded ciphertext. *)
let tc15_result =
  G.gcm_encrypt tc15_encrypt tc15_key tc15_nonce Seq.empty tc15_plaintext

val gcm_kat_tc15 : unit
    -> Lemma (bytes64 tc15_result.ct == tc15_ciphertext_bytes /\
              bytes16 tc15_result.tag == tc15_tag_bytes)
let gcm_kat_tc15 () =
  assert_norm (bytes64 tc15_result.ct == tc15_ciphertext_bytes);
  assert_norm (bytes16 tc15_result.tag == tc15_tag_bytes)

(** TC15 with a corrupted first tag byte is rejected: [gcm_decrypt]
    compares the received tag with the tag it computes itself and returns
    [None] when they differ. *)
val gcm_kat_tc15_bad_tag : unit
    -> Lemma (G.gcm_decrypt tc15_encrypt tc15_key tc15_nonce Seq.empty
                              tc15_ciphertext tc15_bad_tag == None)
let gcm_kat_tc15_bad_tag () =
  assert_norm (G.gcm_decrypt tc15_encrypt tc15_key tc15_nonce Seq.empty
                              tc15_ciphertext tc15_bad_tag == None)
