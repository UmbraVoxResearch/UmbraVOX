(**
 * Impl.AES256GCM.CT -- branch-free primitives shared by the M36B.10 Low*
 * implementation of AES-256-GCM (owner decision T09, option c).
 *
 * Every function in this module is total pure code over machine integers.
 * Selection uses arithmetic masks, so the code has no secret-dependent
 * branch and no secret-dependent memory access.  Each function comes with a
 * lemma stating its exact correspondence with a branching definition, so
 * that the refinement proofs of the implementation modules can replace one
 * by the other without argument.
 *
 * The proofs go through [Spec.UIntFacts]: on this toolchain the SMT solver
 * has no bit-vector theory for machine integers, so each bitwise fact is
 * derived from the bounded-integer lemma library of [FStar.UInt].
 *
 * Reference: none (implementation support).  Not yet independently
 * reviewed (ASSURANCE_PENDING).
 *)
module Impl.AES256GCM.CT

#set-options "--z3rlimit 400 --fuel 4 --ifuel 2"

open FStar.UInt8
open FStar.UInt64
module U = FStar.UInt
module F = Spec.UIntFacts

(** -------------------------------------------------------------------- **)
(** 8-bit masks                                                           **)
(** -------------------------------------------------------------------- **)

(** The low bit of [b] as an integer 0 or 1. *)
let bit8 (b : UInt8.t) : (r:UInt8.t{UInt8.v r < 2}) =
  F.v_logand_1 b;
  UInt8.logand b 1uy

(** [mask8 b] is [0xff] when the low bit of [b] is 1 and [0x00] otherwise.
    Computed by two's-complement negation: no branch. *)
let mask8 (b : UInt8.t) : UInt8.t = UInt8.sub_mod 0uy (bit8 b)

(** Masking with [mask8 b] keeps [x] exactly when the low bit of [b] is 1
    and yields zero otherwise. *)
val and_mask8 : b:UInt8.t -> x:UInt8.t
    -> Lemma (UInt8.logand x (mask8 b) ==
              (if UInt8.v (bit8 b) = 1 then x else 0uy))
let and_mask8 b x =
  F.v_logand_1 b;
  F.v_sub_mod_0 (bit8 b);
  F.v_logand_ff x;
  F.v_logand_0 x

(** -------------------------------------------------------------------- **)
(** 64-bit masks                                                          **)
(** -------------------------------------------------------------------- **)

let bit64 (b : UInt64.t) : (r:UInt64.t{UInt64.v r < 2}) =
  F.v64_logand_1 b;
  UInt64.logand b 1uL

let mask64 (b : UInt64.t) : UInt64.t = UInt64.sub_mod 0uL (bit64 b)

(** Masking with [mask64 b] keeps [x] exactly when the low bit of [b] is 1
    and yields zero otherwise. *)
val and_mask64 : b:UInt64.t -> x:UInt64.t
    -> Lemma (UInt64.logand x (mask64 b) ==
              (if UInt64.v (bit64 b) = 1 then x else 0uL))
let and_mask64 b x =
  F.v64_logand_1 b;
  F.v64_sub_mod_0 (bit64 b);
  F.v64_logand_ff x;
  F.v64_logand_0 x

val and_mask64' : b:UInt64.t -> x:UInt64.t
    -> Lemma (UInt64.logand (mask64 b) x ==
              (if UInt64.v (bit64 b) = 1 then x else 0uL))
let and_mask64' b x =
  F.v64_logand_comm (mask64 b) x;
  and_mask64 b x

(** The arithmetic value of a mask: [2^64 - 1] when the low bit of [b] is
    1, zero otherwise.  (The right-hand side is an integer, the value of
    the mask, not a literal of type [UInt64.t].) *)
val v_mask64 : b:UInt64.t
    -> Lemma (UInt64.v (mask64 b) =
                (if UInt64.v (bit64 b) = 1 then 0xffffffffffffffff else 0))
let v_mask64 b =
  U.pow2_values 64;
  F.v64_logand_1 b;
  F.v64_sub_mod_0 (bit64 b)

(** Branch-free conditional exclusive-or: [cxor64 b x y] is [x xor y] when
    the low bit of [b] is 1 and [x] otherwise. *)
let cxor64 (b : UInt64.t) (x y : UInt64.t) : UInt64.t =
  UInt64.logxor x (UInt64.logand y (mask64 b))

val cxor64_eq : b:UInt64.t -> x:UInt64.t -> y:UInt64.t
    -> Lemma (cxor64 b x y == (if UInt64.v (bit64 b) = 1
                               then UInt64.logxor x y
                               else x))
let cxor64_eq b x y =
  and_mask64 b y;
  F.v64_logxor_0 x
