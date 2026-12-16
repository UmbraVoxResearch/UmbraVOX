(**
 * Spec.ChaCha20KAT -- known-answer tests for the ChaCha20 block function
 *
 * RFC 8439 Section 2.3.2 and the all-zero block, each checked by the F*
 * kernel normalizer: [assert_norm] forces a full evaluation of
 * [Spec.ChaCha20.chacha20_block] on the concrete inputs.
 *
 * Moved out of Spec.ChaCha20 on 2026-12-16, unchanged (TODO M36D).  In
 * Spec.ChaCha20 these checks ran with [FStar.Seq] abstract, so the
 * normalizer could not reduce the sequence operations.  The F* gate runs
 * this module with the implementation of [FStar.Seq] exposed
 * (UmbraVox.Tools.FStarVerify, [seqExposingModules]), as for
 * Spec.SHA256KAT; F* verifies [FStar.Seq.Base.fst] against its interface
 * in the same run, so no assumption is added.  Spec.ChaCha20 keeps the
 * default configuration that every module depending on it uses.
 *)
module Spec.ChaCha20KAT

#set-options "--z3rlimit 300 --fuel 4 --ifuel 2"

open FStar.Seq
open FStar.UInt8
open FStar.UInt32
open FStar.Mul
open Spec.ChaCha20

(** Block function KAT (RFC 8439 Section 2.3.2) with concrete inline bytes.
    Key:     00 01 02 03 ... 1e 1f  (32 bytes)
    Nonce:   00 00 00 09 00 00 00 4a 00 00 00 00  (12 bytes)
    Counter: 1
    Expected first 4 output bytes: 10 f1 e7 e4 *)
val kat_block_rfc8439 : unit ->
  Lemma (let key = Seq.seq_of_list [
           0x00uy; 0x01uy; 0x02uy; 0x03uy; 0x04uy; 0x05uy; 0x06uy; 0x07uy;
           0x08uy; 0x09uy; 0x0auy; 0x0buy; 0x0cuy; 0x0duy; 0x0euy; 0x0fuy;
           0x10uy; 0x11uy; 0x12uy; 0x13uy; 0x14uy; 0x15uy; 0x16uy; 0x17uy;
           0x18uy; 0x19uy; 0x1auy; 0x1buy; 0x1cuy; 0x1duy; 0x1euy; 0x1fuy ] in
         let nonce = Seq.seq_of_list [
           0x00uy; 0x00uy; 0x00uy; 0x09uy; 0x00uy; 0x00uy; 0x00uy; 0x4auy;
           0x00uy; 0x00uy; 0x00uy; 0x00uy ] in
         let block = chacha20_block key nonce 1ul in
         index block 0 = 0x10uy /\ index block 1 = 0xf1uy /\
         index block 2 = 0xe7uy /\ index block 3 = 0xe4uy)
#push-options "--fuel 100 --ifuel 100 --z3rlimit 600000"
let kat_block_rfc8439 () =
  assert_norm (let key = Seq.seq_of_list [
                 0x00uy; 0x01uy; 0x02uy; 0x03uy; 0x04uy; 0x05uy; 0x06uy; 0x07uy;
                 0x08uy; 0x09uy; 0x0auy; 0x0buy; 0x0cuy; 0x0duy; 0x0euy; 0x0fuy;
                 0x10uy; 0x11uy; 0x12uy; 0x13uy; 0x14uy; 0x15uy; 0x16uy; 0x17uy;
                 0x18uy; 0x19uy; 0x1auy; 0x1buy; 0x1cuy; 0x1duy; 0x1euy; 0x1fuy ] in
               let nonce = Seq.seq_of_list [
                 0x00uy; 0x00uy; 0x00uy; 0x09uy; 0x00uy; 0x00uy; 0x00uy; 0x4auy;
                 0x00uy; 0x00uy; 0x00uy; 0x00uy ] in
               let block = chacha20_block key nonce 1ul in
               index block 0 = 0x10uy /\ index block 1 = 0xf1uy /\
               index block 2 = 0xe7uy /\ index block 3 = 0xe4uy)
#pop-options

(** All-zero KAT: key=0^32, nonce=0^12, counter=0.
    PARTIAL COVERAGE: verifies only bytes 0-3 of 64 (6.25% of block output).
    The full RFC 8439 all-zero keystream block is:
      76 b8 e0 ad  d7 0e 73 5e  80 c0 c4 e1  d9 01 f8 b0
      25 a5 29 68  7b 81 8f c7  8f 3d 45 f0  dc 79 fa 56
      13 dc 32 0a  c4 e4 e8 04  d3 64 01 9f  70 e3 62 97
      b5 2f 05 97  ed 70 83 23  60 03 83 11  72 7a 8e 71
    Extending to all 64 bytes would require prohibitive Z3 resources
    (each additional byte adds another normalize+compare in the assert_norm). *)
(** KAT: All-zero key/nonce/counter, first 4 bytes of output.
    Normalization evaluates the full ChaCha20 block function (10 double-rounds
    of UInt32 operations, state addition, and serialization). *)
val kat_allzero : unit ->
  Lemma (let key = create 32 0uy in
         let nonce = create 12 0uy in
         let block = chacha20_block key nonce 0ul in
         index block 0 = 0x76uy /\ index block 1 = 0xb8uy /\
         index block 2 = 0xe0uy /\ index block 3 = 0xaduy)
#push-options "--fuel 100 --ifuel 100 --z3rlimit 600000"
let kat_allzero () =
  assert_norm (let key = create 32 0uy in
               let nonce = create 12 0uy in
               let block = chacha20_block key nonce 0ul in
               index block 0 = 0x76uy /\ index block 1 = 0xb8uy /\
               index block 2 = 0xe0uy /\ index block 3 = 0xaduy)
#pop-options
