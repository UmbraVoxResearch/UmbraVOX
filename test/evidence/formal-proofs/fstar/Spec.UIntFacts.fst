(**
 * Spec.UIntFacts -- proved facts about machine integers that the AES-256-GCM
 * specifications and implementations rely on (M36B.10).
 *
 * On the project's F* toolchain (2026.03) machine integers are bounded
 * mathematical integers ([FStar.UInt.uint_t n]); the SMT solver has no
 * bit-vector theory for them.  All reasoning therefore goes through the
 * lemma library of [FStar.UInt] ([logand_mask], [shift_left_value_lemma],
 * [nth_lemma], ...).  Every bitwise identity used by the AES-256-GCM
 * development is proved here once from those lemmas, so that callers only
 * manipulate arithmetic on [UInt8.v] and friends.
 *
 * Byte convention used throughout the development: byte [k] of a 32-bit
 * word is extracted with [byte_k], [k = 0] being the most significant
 * byte (FIPS 197 packs the first byte of a block into bits 31..24).
 *
 * Proof discipline (see MVP-IMPLEMENTATION-STATUS, T09): the value of each
 * machine-integer operation is brought into a proof by an explicit
 * "projection" lemma ([v_logand], [v_shift_right], ...) whose application is
 * bound before use, so no proof depends on how Z3 instantiates the
 * interface postconditions.  Quotients and remainders are rewritten with the
 * division/modulo lemmas of FStar.Math.Lemmas, and the exponents that remain
 * under a quotient are made constants by an explicit case analysis, so that
 * every arithmetic obligation is linear with constant divisors.  The module
 * has no recursive definitions; [fuel 1] is the toolchain default and only
 * lets the SMT solver unfold the non-recursive byte [byte_k]/[put_byte_k]
 * helpers.  [ifuel 0] disables inductive unfolding, which is not needed.
 *
 * Reference: FStar.UInt (library lemmas).  Not yet independently reviewed
 * (ASSURANCE_PENDING).
 *)
module Spec.UIntFacts

#set-options "--z3rlimit 400 --fuel 1 --ifuel 0"

open FStar.Mul
open FStar.BitVector
open FStar.Math.Lemmas
module U      = FStar.UInt
module UInt8  = FStar.UInt8
module UInt32 = FStar.UInt32
module UInt64 = FStar.UInt64
module Seq   = FStar.Seq.Base
open FStar.Int.Cast

(** -------------------------------------------------------------------- **)
(** Powers of two not covered by [U.pow2_values]                         **)
(** -------------------------------------------------------------------- **)

(** [U.pow2_values] only gives the values at 0, 1, 8, 16, 31, 32, 63, 64 and
    128; the byte boundaries of a 64-bit word follow from the library
    lemmas [pow2_double_mult] and [pow2_plus] instead of from unfolding
    [pow2] with fuel. *)
val pow2_7  : unit -> Lemma (pow2 7  = 128)
let pow2_7 () = U.pow2_values 8; pow2_double_mult 7
val pow2_24 : unit -> Lemma (pow2 24 = 16777216)
let pow2_24 () = U.pow2_values 8; U.pow2_values 16; pow2_plus 16 8
val pow2_40 : unit -> Lemma (pow2 40 = 1099511627776)
let pow2_40 () = U.pow2_values 32; U.pow2_values 8; pow2_plus 32 8
val pow2_48 : unit -> Lemma (pow2 48 = 281474976710656)
let pow2_48 () = U.pow2_values 32; U.pow2_values 16; pow2_plus 32 16
val pow2_56 : unit -> Lemma (pow2 56 = 72057594037927936)
let pow2_56 () = U.pow2_values 32; pow2_24 (); pow2_plus 32 24

(** -------------------------------------------------------------------- **)
(** Level 1: bitwise identities on bounded integers (parametric in n)   **)
(** -------------------------------------------------------------------- **)

(** Extensionality on bits. *)
val nth_ext : #n:pos -> a:U.uint_t n -> b:U.uint_t n
  -> h:(i:nat{i < n} -> Lemma (U.nth a i = U.nth b i))
  -> Lemma (a = b)
let nth_ext #n a b h =
  FStar.Classical.forall_intro h;
  U.nth_lemma #n a b

(** AND distributes over OR: bit by bit with the library's [nth]-level
    definitions, then extensionality with [nth_lemma]. *)
val logand_distrib_logor : #n:pos -> x:U.uint_t n -> y:U.uint_t n -> z:U.uint_t n
  -> Lemma (U.logand x (U.logor y z) = U.logor (U.logand x y) (U.logand x z))
let logand_distrib_logor #n x y z =
  nth_ext #n (U.logand x (U.logor y z)) (U.logor (U.logand x y) (U.logand x z))
    (fun i ->
      U.logand_definition #n x (U.logor y z) i;
      U.logor_definition #n y z i;
      U.logand_definition #n x y i;
      U.logand_definition #n x z i;
      U.logor_definition #n (U.logand x y) (U.logand x z) i)

(** AND distributes over XOR. *)
val logand_distrib_logxor : #n:pos -> x:U.uint_t n -> y:U.uint_t n -> z:U.uint_t n
  -> Lemma (U.logand x (U.logxor y z) = U.logxor (U.logand x y) (U.logand x z))
let logand_distrib_logxor #n x y z =
  nth_ext #n (U.logand x (U.logxor y z)) (U.logxor (U.logand x y) (U.logand x z))
    (fun i ->
      U.logand_definition #n x (U.logxor y z) i;
      U.logxor_definition #n y z i;
      U.logand_definition #n x y i;
      U.logand_definition #n x z i;
      U.logxor_definition #n (U.logand x y) (U.logand x z) i)

(** OR under AND on the left, derived from commutativity. *)
val logand_logor_distrib_l : #n:pos -> a:U.uint_t n -> b:U.uint_t n -> c:U.uint_t n
  -> Lemma (U.logand (U.logor a b) c = U.logor (U.logand a c) (U.logand b c))
let logand_logor_distrib_l #n a b c =
  U.logand_commutative #n (U.logor a b) c;
  logand_distrib_logor #n c a b;
  U.logand_commutative #n c a;
  U.logand_commutative #n c b

(** XOR under AND on the left. *)
val logand_logxor_distrib_l : #n:pos -> a:U.uint_t n -> b:U.uint_t n -> c:U.uint_t n
  -> Lemma (U.logand (U.logxor a b) c = U.logxor (U.logand a c) (U.logand b c))
let logand_logxor_distrib_l #n a b c =
  U.logand_commutative #n (U.logxor a b) c;
  logand_distrib_logxor #n c a b;
  U.logand_commutative #n c a;
  U.logand_commutative #n c b

(** Strict monotonicity of [pow2] on the arguments we use, from the first
    conjunct of [U.logand_mask].  This is what makes the mask [pow2 m - 1]
    a [uint_t n] whenever [m < n]. *)
val pow2_lt : #n:pos -> m:pos{m < n} -> Lemma (pow2 m < pow2 n)
let pow2_lt #n m = U.logand_mask #n (U.zero n) m

(** OR, XOR and AND commute with truncation to the low [m] bits.  The
    truncation is written [U.logand _ (pow2 m - 1)], which is a [uint_t n]
    exactly when [pow2 m < pow2 n] ([pow2_lt]); by [U.logand_mask] it
    equals [% pow2 m]. *)
val logor_mod_pow2 : #n:pos -> a:U.uint_t n -> b:U.uint_t n -> m:pos{m < n}
  -> Lemma (requires pow2 m < pow2 n)
           (ensures U.logand (U.logor a b) (pow2 m - 1)
                    = U.logor (U.logand a (pow2 m - 1)) (U.logand b (pow2 m - 1)))
let logor_mod_pow2 #n a b m = logand_logor_distrib_l #n a b (pow2 m - 1)

val logxor_mod_pow2 : #n:pos -> a:U.uint_t n -> b:U.uint_t n -> m:pos{m < n}
  -> Lemma (requires pow2 m < pow2 n)
           (ensures U.logand (U.logxor a b) (pow2 m - 1)
                    = U.logxor (U.logand a (pow2 m - 1)) (U.logand b (pow2 m - 1)))
let logxor_mod_pow2 #n a b m = logand_logxor_distrib_l #n a b (pow2 m - 1)

val logand_mod_pow2 : #n:pos -> a:U.uint_t n -> b:U.uint_t n -> m:pos{m < n}
  -> Lemma (requires pow2 m < pow2 n)
           (ensures U.logand (U.logand a b) (pow2 m - 1)
                    = U.logand (U.logand a (pow2 m - 1)) (U.logand b (pow2 m - 1)))
let logand_mod_pow2 #n a b m =
  let msk = pow2 m - 1 in
  U.logand_associative #n a b msk;
  U.logand_associative #n a msk (U.logand b msk);
  U.logand_commutative #n msk (U.logand b msk);
  U.logand_associative #n b msk msk;
  U.logand_self #n msk

(** XOR on single bits, from the [nth]-level definitions. *)
val xor_bit_00 : #n:pos -> p:U.uint_t n{p = 0} -> q:U.uint_t n{q = 0} -> Lemma (U.logxor p q = 0)
let xor_bit_00 #n p q = nth_ext #n (U.logxor p q) 0 (fun i -> U.zero_nth_lemma #n i)

val xor_bit_10 : #n:pos -> p:U.uint_t n{p = 1} -> q:U.uint_t n{q = 0} -> Lemma (U.logxor p q = 1)
let xor_bit_10 #n p q = nth_ext #n (U.logxor p q) 1 (fun i -> U.zero_nth_lemma #n i; U.one_nth_lemma #n i)

val xor_bit_01 : #n:pos -> p:U.uint_t n{p = 0} -> q:U.uint_t n{q = 1} -> Lemma (U.logxor p q = 1)
let xor_bit_01 #n p q = nth_ext #n (U.logxor p q) 1 (fun i -> U.zero_nth_lemma #n i; U.one_nth_lemma #n i)

val xor_bit_11 : #n:pos -> p:U.uint_t n{p = 1} -> q:U.uint_t n{q = 1} -> Lemma (U.logxor p q = 0)
let xor_bit_11 #n p q = nth_ext #n (U.logxor p q) 0 (fun i -> U.one_nth_lemma #n i)

(** The XOR of two bits is 1 exactly when they differ. *)
val xor_bit : #n:pos -> p:U.uint_t n -> q:U.uint_t n
  -> Lemma (requires (p = 0 \/ p = 1) /\ (q = 0 \/ q = 1))
           (ensures (U.logxor p q = 1 <==> ((p = 1) <> (q = 1))))
let xor_bit #n p q =
  if p = 1 then (if q = 1 then xor_bit_11 #n p q else xor_bit_10 #n p q)
  else (if q = 1 then xor_bit_01 #n p q else xor_bit_00 #n p q)

(** XOR is an involution in its second argument. *)
val logxor_inv_r : #n:pos -> a:U.uint_t n -> b:U.uint_t n
  -> Lemma (U.logxor (U.logxor a b) b = a)
let logxor_inv_r #n a b = U.logxor_inv #n a b

(** -------------------------------------------------------------------- **)
(** Level 2: 8-bit machine integers                                       **)
(** -------------------------------------------------------------------- **)

(** The values of the 8-bit machine operations as arithmetic on bounded
    integers.  Each restates the interface postcondition with an SMT
    pattern; the application is bound first so that its postcondition is a
    hypothesis of the query.  Every later proof calls these explicitly and
    so never depends on how Z3 instantiates the interface postconditions. *)
val v_logand : a:UInt8.t -> b:UInt8.t
  -> Lemma (UInt8.v (UInt8.logand a b) = U.logand (UInt8.v a) (UInt8.v b))
  [SMTPat (UInt8.v (UInt8.logand a b))]
let v_logand a b = let z = UInt8.logand a b in ()

val v_logxor : a:UInt8.t -> b:UInt8.t
  -> Lemma (UInt8.v (UInt8.logxor a b) = U.logxor (UInt8.v a) (UInt8.v b))
  [SMTPat (UInt8.v (UInt8.logxor a b))]
let v_logxor a b = let z = UInt8.logxor a b in ()

val v_logor : a:UInt8.t -> b:UInt8.t
  -> Lemma (UInt8.v (UInt8.logor a b) = U.logor (UInt8.v a) (UInt8.v b))
  [SMTPat (UInt8.v (UInt8.logor a b))]
let v_logor a b = let z = UInt8.logor a b in ()

val v_lognot : a:UInt8.t -> Lemma (UInt8.v (UInt8.lognot a) = U.lognot (UInt8.v a))
  [SMTPat (UInt8.v (UInt8.lognot a))]
let v_lognot a = let z = UInt8.lognot a in ()

val v_shift_right : a:UInt8.t -> s:UInt32.t{UInt32.v s < 8}
  -> Lemma (UInt8.v (UInt8.shift_right a s) = U.shift_right (UInt8.v a) (UInt32.v s))
  [SMTPat (UInt8.v (UInt8.shift_right a s))]
let v_shift_right a s = let z = UInt8.shift_right a s in ()

val v_shift_left : a:UInt8.t -> s:UInt32.t{UInt32.v s < 8}
  -> Lemma (UInt8.v (UInt8.shift_left a s) = U.shift_left (UInt8.v a) (UInt32.v s))
  [SMTPat (UInt8.v (UInt8.shift_left a s))]
let v_shift_left a s = let z = UInt8.shift_left a s in ()

val v_add_mod : a:UInt8.t -> b:UInt8.t
  -> Lemma (UInt8.v (UInt8.add_mod a b) = (UInt8.v a + UInt8.v b) % pow2 8)
  [SMTPat (UInt8.v (UInt8.add_mod a b))]
let v_add_mod a b = let z = UInt8.add_mod a b in ()

val v_sub_mod : a:UInt8.t -> b:UInt8.t
  -> Lemma (UInt8.v (UInt8.sub_mod a b) = (UInt8.v a - UInt8.v b) % pow2 8)
  [SMTPat (UInt8.v (UInt8.sub_mod a b))]
let v_sub_mod a b = let z = UInt8.sub_mod a b in ()

val v_mul_mod : a:UInt8.t -> b:UInt8.t
  -> Lemma (UInt8.v (UInt8.mul_mod a b) = (UInt8.v a * UInt8.v b) % pow2 8)
  [SMTPat (UInt8.v (UInt8.mul_mod a b))]
let v_mul_mod a b = let z = UInt8.mul_mod a b in ()

(** The low bit as an integer, and its bound. *)
val v_logand_1 : b:UInt8.t -> Lemma (UInt8.v (UInt8.logand b 1uy) = UInt8.v b % 2 /\
                                    UInt8.v (UInt8.logand b 1uy) < 2)
  [SMTPat (UInt8.v (UInt8.logand b 1uy))]
let v_logand_1 b =
  U.pow2_values 1;
  U.logand_mask #8 (UInt8.v b) 1;
  v_logand b 1uy

(** Two's-complement negation as arithmetic. *)
val v_sub_mod_0 : b:UInt8.t -> Lemma (UInt8.v (UInt8.sub_mod 0uy b) = (0 - UInt8.v b) % pow2 8)
  [SMTPat (UInt8.v (UInt8.sub_mod 0uy b))]
let v_sub_mod_0 b = U.pow2_values 8; v_sub_mod 0uy b

(** Shifts as arithmetic. *)
val v_shift_left_1 : b:UInt8.t -> Lemma (UInt8.v (UInt8.shift_left b 1ul) = (UInt8.v b * 2) % pow2 8)
  [SMTPat (UInt8.v (UInt8.shift_left b 1ul))]
let v_shift_left_1 b =
  U.pow2_values 1; U.pow2_values 8;
  v_shift_left b 1ul;
  U.shift_left_value_lemma #8 (UInt8.v b) 1

val v_shift_right_1 : b:UInt8.t -> Lemma (UInt8.v (UInt8.shift_right b 1ul) = UInt8.v b / 2)
  [SMTPat (UInt8.v (UInt8.shift_right b 1ul))]
let v_shift_right_1 b =
  U.pow2_values 1;
  v_shift_right b 1ul;
  U.shift_right_value_lemma #8 (UInt8.v b) 1

val v_shift_right_7 : b:UInt8.t -> Lemma (UInt8.v (UInt8.shift_right b 7ul) = UInt8.v b / 128)
  [SMTPat (UInt8.v (UInt8.shift_right b 7ul))]
let v_shift_right_7 b =
  pow2_7 ();
  v_shift_right b 7ul;
  U.shift_right_value_lemma #8 (UInt8.v b) 7

(** The high bit of a byte as an integer 0/1. *)
val v_msb_8 : b:UInt8.t -> Lemma (UInt8.v (UInt8.shift_right b 7ul) = (if UInt8.v b >= 128 then 1 else 0))
  [SMTPat (UInt8.v (UInt8.shift_right b 7ul))]
let v_msb_8 b = v_shift_right_7 b

(** XOR facts. *)
val v_logxor_self : a:UInt8.t -> Lemma (UInt8.logxor a a == 0uy)
  [SMTPat (UInt8.logxor a a)]
let v_logxor_self a =
  U.logxor_self #8 (UInt8.v a);
  v_logxor a a;
  UInt8.v_inj (UInt8.logxor a a) 0uy

val v_logxor_0 : a:UInt8.t -> Lemma (UInt8.logxor a 0uy == a)
  [SMTPat (UInt8.logxor a 0uy)]
let v_logxor_0 a =
  U.logxor_lemma_1 #8 (UInt8.v a);
  v_logxor a 0uy;
  UInt8.v_inj (UInt8.logxor a 0uy) a

val v_logxor_comm : a:UInt8.t -> b:UInt8.t -> Lemma (UInt8.logxor a b == UInt8.logxor b a)
let v_logxor_comm a b =
  U.logxor_commutative #8 (UInt8.v a) (UInt8.v b);
  v_logxor a b; v_logxor b a;
  UInt8.v_inj (UInt8.logxor a b) (UInt8.logxor b a)

(** The XOR of two bytes is zero exactly when they are equal. *)
val v_logxor_eq_0 : a:UInt8.t -> b:UInt8.t -> (a == b) -> Lemma (UInt8.logxor a b == 0uy)
let v_logxor_eq_0 a b h = v_logxor_comm a b; v_logxor_self b

val v_logxor_0_eq : a:UInt8.t -> b:UInt8.t -> (UInt8.logxor a b == 0uy) -> Lemma (a == b)
let v_logxor_0_eq a b h =
  v_logxor a b;
  U.logxor_neq_nonzero #8 (UInt8.v a) (UInt8.v b);
  UInt8.v_inj a b

val v_logxor_assoc : a:UInt8.t -> b:UInt8.t -> c:UInt8.t
  -> Lemma (UInt8.logxor a (UInt8.logxor b c) == UInt8.logxor (UInt8.logxor a b) c)
let v_logxor_assoc a b c =
  U.logxor_associative #8 (UInt8.v a) (UInt8.v b) (UInt8.v c);
  v_logxor a (UInt8.logxor b c); v_logxor b c;
  v_logxor (UInt8.logxor a b) c; v_logxor a b;
  UInt8.v_inj (UInt8.logxor a (UInt8.logxor b c)) (UInt8.logxor (UInt8.logxor a b) c)

val v_logxor_inv : a:UInt8.t -> b:UInt8.t -> Lemma (UInt8.logxor (UInt8.logxor a b) b == a)
let v_logxor_inv a b =
  logxor_inv_r #8 (UInt8.v a) (UInt8.v b);
  v_logxor (UInt8.logxor a b) b; v_logxor a b;
  UInt8.v_inj (UInt8.logxor (UInt8.logxor a b) b) a

(** AND facts. *)
val v_logand_0 : a:UInt8.t -> Lemma (UInt8.logand a 0uy == 0uy)
  [SMTPat (UInt8.logand a 0uy)]
let v_logand_0 a =
  U.logand_lemma_1 #8 (UInt8.v a);
  v_logand a 0uy;
  UInt8.v_inj (UInt8.logand a 0uy) 0uy

(** AND with all ones is the identity.  [U.logand_mask] is not applicable
    here: it requires the mask width to be strictly below the word width. *)
val v_logand_ff : a:UInt8.t -> Lemma (UInt8.logand a 0xffuy == a)
  [SMTPat (UInt8.logand a 0xffuy)]
let v_logand_ff a =
  U.pow2_values 8;
  U.logand_lemma_2 #8 (UInt8.v a);
  v_logand a 0xffuy;
  UInt8.v_inj (UInt8.logand a 0xffuy) a

val v_logand_le : a:UInt8.t -> b:UInt8.t
  -> Lemma (UInt8.v (UInt8.logand a b) <= UInt8.v a /\ UInt8.v (UInt8.logand a b) <= UInt8.v b)
let v_logand_le a b =
  v_logand a b;
  U.logand_le #8 (UInt8.v a) (UInt8.v b)

val v_logand_comm : a:UInt8.t -> b:UInt8.t -> Lemma (UInt8.logand a b == UInt8.logand b a)
let v_logand_comm a b =
  U.logand_commutative #8 (UInt8.v a) (UInt8.v b);
  v_logand a b; v_logand b a;
  UInt8.v_inj (UInt8.logand a b) (UInt8.logand b a)

(** AND distributes over XOR. *)
val v_logand_logxor : a:UInt8.t -> b:UInt8.t -> c:UInt8.t
  -> Lemma (UInt8.logand (UInt8.logxor a b) c == UInt8.logxor (UInt8.logand a c) (UInt8.logand b c))
let v_logand_logxor a b c =
  logand_logxor_distrib_l #8 (UInt8.v a) (UInt8.v b) (UInt8.v c);
  v_logand (UInt8.logxor a b) c; v_logxor a b; v_logand a c; v_logand b c;
  v_logxor (UInt8.logand a c) (UInt8.logand b c);
  UInt8.v_inj (UInt8.logand (UInt8.logxor a b) c) (UInt8.logxor (UInt8.logand a c) (UInt8.logand b c))

(** OR facts. *)
val v_logor_0 : a:UInt8.t -> Lemma (UInt8.logor a 0uy == a)
  [SMTPat (UInt8.logor a 0uy)]
let v_logor_0 a =
  U.logor_lemma_1 #8 (UInt8.v a);
  v_logor a 0uy;
  UInt8.v_inj (UInt8.logor a 0uy) a

val v_logor_self : a:UInt8.t -> Lemma (UInt8.logor a a == a)
  [SMTPat (UInt8.logor a a)]
let v_logor_self a =
  U.logor_self #8 (UInt8.v a);
  v_logor a a;
  UInt8.v_inj (UInt8.logor a a) a

val v_logor_comm : a:UInt8.t -> b:UInt8.t -> Lemma (UInt8.logor a b == UInt8.logor b a)
let v_logor_comm a b =
  U.logor_commutative #8 (UInt8.v a) (UInt8.v b);
  v_logor a b; v_logor b a;
  UInt8.v_inj (UInt8.logor a b) (UInt8.logor b a)

val v_logor_assoc : a:UInt8.t -> b:UInt8.t -> c:UInt8.t
  -> Lemma (UInt8.logor a (UInt8.logor b c) == UInt8.logor (UInt8.logor a b) c)
let v_logor_assoc a b c =
  U.logor_associative #8 (UInt8.v a) (UInt8.v b) (UInt8.v c);
  v_logor a (UInt8.logor b c); v_logor b c; v_logor (UInt8.logor a b) c; v_logor a b;
  UInt8.v_inj (UInt8.logor a (UInt8.logor b c)) (UInt8.logor (UInt8.logor a b) c)

(** The high-bit mask of a byte: all ones when bit 7 is set, zero otherwise. *)
let msb_mask (b : UInt8.t) : UInt8.t = UInt8.sub_mod 0uy (UInt8.shift_right b 7ul)

val v_msb_mask : b:UInt8.t -> Lemma (UInt8.v (msb_mask b) = (if UInt8.v b >= 128 then 255 else 0))
  [SMTPat (UInt8.v (msb_mask b))]
let v_msb_mask b =
  v_msb_8 b;
  v_sub_mod_0 (UInt8.shift_right b 7ul);
  U.pow2_values 8

val and_msb_mask : b:UInt8.t -> x:UInt8.t
  -> Lemma (UInt8.logand (msb_mask b) x == (if UInt8.v b >= 128 then x else 0uy))
let and_msb_mask b x =
  v_msb_mask b;
  UInt8.v_inj (msb_mask b) (if UInt8.v b >= 128 then 0xffuy else 0uy);
  v_logand_comm (msb_mask b) x;
  v_logand_ff x;
  v_logand_0 x

val msb_mask_xor : a:UInt8.t -> b:UInt8.t
  -> Lemma (msb_mask (UInt8.logxor a b) == UInt8.logxor (msb_mask a) (msb_mask b))
let msb_mask_xor a b =
  let p = UInt8.v (UInt8.shift_right a 7ul) in
  let q = UInt8.v (UInt8.shift_right b 7ul) in
  v_msb_mask a; v_msb_mask b; v_msb_mask (UInt8.logxor a b);
  v_msb_8 a; v_msb_8 b; v_msb_8 (UInt8.logxor a b);
  v_shift_right a 7ul; v_shift_right b 7ul; v_shift_right (UInt8.logxor a b) 7ul;
  v_logxor a b; v_logxor (msb_mask a) (msb_mask b);
  U.shift_right_logxor_lemma #8 (UInt8.v a) (UInt8.v b) 7;
  (* The integer values of the XOR of two all-ones / all-zeros masks. *)
  v_logxor 0xffuy 0xffuy; v_logxor 0xffuy 0uy; v_logxor 0uy 0xffuy; v_logxor 0uy 0uy;
  v_logxor_self 0xffuy; v_logxor_0 0xffuy; v_logxor_comm 0uy 0xffuy; v_logxor_self 0uy;
  (* The XOR of the two most significant bits, each bit a [0] or a [1]:
     an exact value is needed, the biconditional of [xor_bit] only
     excludes [1]. *)
  if UInt8.v a >= 128 then (
    if UInt8.v b >= 128 then xor_bit_11 #8 p q else xor_bit_10 #8 p q
  ) else (
    if UInt8.v b >= 128 then xor_bit_01 #8 p q else xor_bit_00 #8 p q
  );
  UInt8.v_inj (msb_mask (UInt8.logxor a b)) (UInt8.logxor (msb_mask a) (msb_mask b))

(** -------------------------------------------------------------------- **)
(** Level 3: 32-bit machine integers (byte extraction / packing)         **)
(** -------------------------------------------------------------------- **)

(** Values of the 32-bit operations (see Level 2). *)
val v32_logand : a:UInt32.t -> b:UInt32.t
  -> Lemma (UInt32.v (UInt32.logand a b) = U.logand (UInt32.v a) (UInt32.v b))
  [SMTPat (UInt32.v (UInt32.logand a b))]
let v32_logand a b = let z = UInt32.logand a b in ()

val v32_logxor : a:UInt32.t -> b:UInt32.t
  -> Lemma (UInt32.v (UInt32.logxor a b) = U.logxor (UInt32.v a) (UInt32.v b))
  [SMTPat (UInt32.v (UInt32.logxor a b))]
let v32_logxor a b = let z = UInt32.logxor a b in ()

val v32_logor : a:UInt32.t -> b:UInt32.t
  -> Lemma (UInt32.v (UInt32.logor a b) = U.logor (UInt32.v a) (UInt32.v b))
  [SMTPat (UInt32.v (UInt32.logor a b))]
let v32_logor a b = let z = UInt32.logor a b in ()

val v32_shift_right : a:UInt32.t -> s:UInt32.t{UInt32.v s < 32}
  -> Lemma (UInt32.v (UInt32.shift_right a s) = U.shift_right (UInt32.v a) (UInt32.v s))
  [SMTPat (UInt32.v (UInt32.shift_right a s))]
let v32_shift_right a s = let z = UInt32.shift_right a s in ()

val v32_shift_left : a:UInt32.t -> s:UInt32.t{UInt32.v s < 32}
  -> Lemma (UInt32.v (UInt32.shift_left a s) = U.shift_left (UInt32.v a) (UInt32.v s))
  [SMTPat (UInt32.v (UInt32.shift_left a s))]
let v32_shift_left a s = let z = UInt32.shift_left a s in ()

(** Powers of two at the byte boundaries of a 32-bit word. *)
val pow2_byte_positions : unit -> Lemma (pow2 8 = 256 /\ pow2 16 = 65536 /\ pow2 24 = 16777216)
let pow2_byte_positions () = pow2_24 (); U.pow2_values 8; U.pow2_values 16

(** Widening a byte leaves its value unchanged. *)
val v_widen : b:UInt8.t -> Lemma (UInt32.v (uint8_to_uint32 b) = UInt8.v b)
let v_widen b = ()

(** Byte [k] of a word, counting from the most significant byte: [k = 0]
    is the byte that holds bits 31..24. *)
let byte_k (w : UInt32.t) (k : nat{k < 4}) : UInt8.t =
  uint32_to_uint8 (UInt32.shift_right w (UInt32.uint_to_t (8 * (3 - k))))

(** The arithmetic value of byte [k]. *)
val v_byte_k : w:UInt32.t -> k:nat{k < 4}
  -> Lemma (UInt8.v (byte_k w k) = (UInt32.v w / pow2 (8 * (3 - k))) % pow2 8)
let v_byte_k w k =
  U.pow2_values 8;
  v32_shift_right w (UInt32.uint_to_t (8 * (3 - k)));
  U.shift_right_value_lemma #32 (UInt32.v w) (8 * (3 - k))

(** Packing byte [b] into byte position [k] (the inverse of [byte_k]). *)
let put_byte_k (b : UInt8.t) (k : nat{k < 4}) : UInt32.t =
  UInt32.shift_left (uint8_to_uint32 b) (UInt32.uint_to_t (8 * (3 - k)))

(** The arithmetic value of a byte shifted up by [s] bytes: it does not
    wrap around, since four bytes fill a word exactly.  The case analysis
    on [s] turns [pow2 (8 * s)] into a constant so that the remainder is
    linear arithmetic. *)
val v_sl_byte : b:UInt8.t -> s:nat{s < 4}
  -> Lemma (UInt32.v (UInt32.shift_left (uint8_to_uint32 b) (UInt32.uint_to_t (8 * s)))
            = UInt8.v b * pow2 (8 * s))
let v_sl_byte b s =
  U.pow2_values 0; U.pow2_values 8; U.pow2_values 32; pow2_byte_positions ();
  v_widen b;
  v32_shift_left (uint8_to_uint32 b) (UInt32.uint_to_t (8 * s));
  U.shift_left_value_lemma #32 (UInt8.v b) (8 * s);
  if s = 0 then () else if s = 1 then () else if s = 2 then () else ()

(** The arithmetic value of a packed byte. *)
val v_put_byte_k : b:UInt8.t -> k:nat{k < 4}
  -> Lemma (UInt32.v (put_byte_k b k) = UInt8.v b * pow2 (8 * (3 - k)))
let v_put_byte_k b k = v_sl_byte b (3 - k)

(** Extracting byte [k] from a byte [x] shifted up by [s] bytes: the byte
    itself when [3 - k = s], zero otherwise.  The division lemmas of
    FStar.Math.Lemmas rewrite the quotient; in the case where the shift
    amount exceeds the extraction position the remaining divisor is made
    a constant by the case analysis on [3 - k - s], so that the quotient
    of a byte by it is linear arithmetic. *)
val v_byte_of_sl : x:UInt8.t -> s:nat{s < 4} -> k:nat{k < 4}
  -> Lemma (UInt8.v (byte_k (UInt32.shift_left (uint8_to_uint32 x) (UInt32.uint_to_t (8 * s))) k)
            = (if 3 - k = s then UInt8.v x else 0))
let v_byte_of_sl x s k =
  v_byte_k (UInt32.shift_left (uint8_to_uint32 x) (UInt32.uint_to_t (8 * s))) k;
  v_sl_byte x s;
  U.pow2_values 0; U.pow2_values 8; pow2_byte_positions ();
  if 3 - k = s then
    pow2_multiplication_division_lemma_2 (UInt8.v x) (8 * s) (8 * s)
  else if 3 - k > s then (
    pow2_multiplication_division_lemma_2 (UInt8.v x) (8 * (3 - k)) (8 * s);
    if 3 - k - s = 1 then U.pow2_values 8
    else if 3 - k - s = 2 then U.pow2_values 16
    else pow2_byte_positions ()
  ) else (
    pow2_multiplication_division_lemma_1 (UInt8.v x) (8 * (3 - k)) (8 * s);
    pow2_multiplication_modulo_lemma_1 (UInt8.v x) 8 (8 * s - 8 * (3 - k))
  )

(** Packing then extracting a byte is the identity. *)
val byte_put_byte_k : b:UInt8.t -> k:nat{k < 4} -> Lemma (byte_k (put_byte_k b k) k == b)
let byte_put_byte_k b k =
  v_byte_of_sl b (3 - k) k;
  UInt8.v_inj (byte_k (put_byte_k b k) k) b

(** Extracting byte [k] from a byte packed at position [j]: the byte itself
    when [j = k], zero otherwise. *)
val byte_of_put : x:UInt8.t -> j:nat{j < 4} -> k:nat{k < 4}
  -> Lemma (byte_k (put_byte_k x j) k == (if j = k then x else 0uy))
let byte_of_put x j k =
  v_byte_of_sl x (3 - j) k;
  if j = k then UInt8.v_inj (byte_k (put_byte_k x j) k) x
  else UInt8.v_inj (byte_k (put_byte_k x j) k) 0uy

(** A byte shifted into position [s] (counted from the least significant
    end): its byte [k] is the byte itself when [s = 3 - k], zero otherwise. *)
val byte_k_sl : b:UInt8.t -> s:nat{s < 4} -> k:nat{k < 4}
  -> Lemma (byte_k (UInt32.shift_left (uint8_to_uint32 b) (UInt32.uint_to_t (8 * s))) k
            == (if s = 3 - k then b else 0uy))
let byte_k_sl b s k =
  v_byte_of_sl b s k;
  if s = 3 - k then UInt8.v_inj (byte_k (UInt32.shift_left (uint8_to_uint32 b) (UInt32.uint_to_t (8 * s))) k) b
  else UInt8.v_inj (byte_k (UInt32.shift_left (uint8_to_uint32 b) (UInt32.uint_to_t (8 * s))) k) 0uy

(** A widened byte is the byte in the least significant position. *)
val byte_k_widen : b:UInt8.t -> k:nat{k < 4}
  -> Lemma (byte_k (uint8_to_uint32 b) k == (if k = 3 then b else 0uy))
let byte_k_widen b k =
  v_byte_k (uint8_to_uint32 b) k;
  v_widen b;
  U.pow2_values 0;
  if k = 3 then UInt8.v_inj (byte_k (uint8_to_uint32 b) k) b
  else if k = 2 then (U.pow2_values 8; UInt8.v_inj (byte_k (uint8_to_uint32 b) k) 0uy)
  else if k = 1 then (U.pow2_values 16; UInt8.v_inj (byte_k (uint8_to_uint32 b) k) 0uy)
  else (pow2_byte_positions (); UInt8.v_inj (byte_k (uint8_to_uint32 b) k) 0uy)

(** -------------------------------------------------------------------- **)
(** Width bridge: a byte widened to a 32-bit word                       **)
(** -------------------------------------------------------------------- **)

(** [FStar.UInt] operations are indexed by their width in the SMT
    encoding: [U.logor #32 a b] and [U.logor #8 a b] are unrelated terms
    even when [a] and [b] are byte values, so any identity that moves a
    byte-level bitwise operation to the word level needs a proof.  The
    proof goes through the bit-level definitions: the widened byte is
    [U.zero_extends #8 24 v] ([U.lemma_zero_extends]), whose vector is the
    byte's vector prefixed with 24 zero bits, so its bits 0..23 are zero
    and its bits 24..31 are the bits of the byte ([nth_widen8_32]); the
    bitwise operations act bit by bit on [nth] ([U.logor_definition] and
    friends); and two words with the same bits are equal ([nth_ext]).
    The index of a [Seq.append] is rewritten with the [FStar.Seq.Base]
    lemmas; only lemma statements are used, no definition is unfolded by
    the solver. *)
val nth_widen8_32 : b:UInt8.t -> i:nat{i < 32}
  -> Lemma (U.nth #32 (UInt32.v (uint8_to_uint32 b)) i
            == (if i < 24 then false else U.nth #8 (UInt8.v b) (i - 24)))
let nth_widen8_32 b i =
  let v8 = UInt8.v b in
  U.lemma_zero_extends #8 24 v8;
  (* definition of [zero_extends]: 24 zero bits, then the byte's bits *)
  assert_norm (U.zero_extends #8 24 v8
               == U.from_vec #32 (Seq.append (Seq.create 24 false) (U.to_vec #8 v8)));
  Seq.lemma_create_len #bool 24 false;
  Seq.lemma_len_append (Seq.create 24 false) (U.to_vec #8 v8);
  U.inverse_aux #32 (Seq.append (Seq.create 24 false) (U.to_vec #8 v8)) i;
  if i < 24 then begin
    Seq.lemma_index_app1 (Seq.create 24 false) (U.to_vec #8 v8) i;
    Seq.lemma_index_create #bool 24 false i
  end else begin
    Seq.lemma_index_app2 (Seq.create 24 false) (U.to_vec #8 v8) i
  end

(** Same fact on the bare bounded integer. *)
val nth_widen8 : a:U.uint_t 8 -> i:nat{i < 32}
  -> Lemma (U.nth #32 a i == (if i < 24 then false else U.nth #8 a (i - 24)))
let nth_widen8 a i = nth_widen8_32 (UInt8.uint_to_t a) i

(** OR of two widened bytes is the widening of their byte-level OR. *)
val logor_widen8_32 : b1:UInt8.t -> b2:UInt8.t
  -> Lemma (U.logor #32 (UInt32.v (uint8_to_uint32 b1)) (UInt32.v (uint8_to_uint32 b2))
            == UInt32.v (uint8_to_uint32 (UInt8.logor b1 b2)))
let logor_widen8_32 b1 b2 =
  let r = UInt8.logor b1 b2 in
  let lem (i:nat{i < 32})
    : Lemma (U.nth #32 (U.logor #32 (UInt32.v (uint8_to_uint32 b1)) (UInt32.v (uint8_to_uint32 b2))) i
             = U.nth #32 (UInt32.v (uint8_to_uint32 r)) i) =
    U.logor_definition #32 (UInt32.v (uint8_to_uint32 b1)) (UInt32.v (uint8_to_uint32 b2)) i;
    nth_widen8_32 b1 i;
    nth_widen8_32 b2 i;
    nth_widen8_32 r i;
    (if i < 24 then () else U.logor_definition #8 (UInt8.v b1) (UInt8.v b2) (i - 24))
  in
  nth_ext #32 (U.logor #32 (UInt32.v (uint8_to_uint32 b1)) (UInt32.v (uint8_to_uint32 b2)))
           (UInt32.v (uint8_to_uint32 r)) lem

val logor_widen8 : a:U.uint_t 8 -> b:U.uint_t 8 -> Lemma (U.logor #32 a b == U.logor #8 a b)
let logor_widen8 a b = logor_widen8_32 (UInt8.uint_to_t a) (UInt8.uint_to_t b)

(** AND of two widened bytes is the widening of their byte-level AND. *)
val logand_widen8_32 : b1:UInt8.t -> b2:UInt8.t
  -> Lemma (U.logand #32 (UInt32.v (uint8_to_uint32 b1)) (UInt32.v (uint8_to_uint32 b2))
            == UInt32.v (uint8_to_uint32 (UInt8.logand b1 b2)))
let logand_widen8_32 b1 b2 =
  let r = UInt8.logand b1 b2 in
  let lem (i:nat{i < 32})
    : Lemma (U.nth #32 (U.logand #32 (UInt32.v (uint8_to_uint32 b1)) (UInt32.v (uint8_to_uint32 b2))) i
             = U.nth #32 (UInt32.v (uint8_to_uint32 r)) i) =
    U.logand_definition #32 (UInt32.v (uint8_to_uint32 b1)) (UInt32.v (uint8_to_uint32 b2)) i;
    nth_widen8_32 b1 i;
    nth_widen8_32 b2 i;
    nth_widen8_32 r i;
    (if i < 24 then () else U.logand_definition #8 (UInt8.v b1) (UInt8.v b2) (i - 24))
  in
  nth_ext #32 (U.logand #32 (UInt32.v (uint8_to_uint32 b1)) (UInt32.v (uint8_to_uint32 b2)))
           (UInt32.v (uint8_to_uint32 r)) lem

val logand_widen8 : a:U.uint_t 8 -> b:U.uint_t 8 -> Lemma (U.logand #32 a b == U.logand #8 a b)
let logand_widen8 a b = logand_widen8_32 (UInt8.uint_to_t a) (UInt8.uint_to_t b)

(** XOR of two widened bytes is the widening of their byte-level XOR. *)
val logxor_widen8_32 : b1:UInt8.t -> b2:UInt8.t
  -> Lemma (U.logxor #32 (UInt32.v (uint8_to_uint32 b1)) (UInt32.v (uint8_to_uint32 b2))
            == UInt32.v (uint8_to_uint32 (UInt8.logxor b1 b2)))
let logxor_widen8_32 b1 b2 =
  let r = UInt8.logxor b1 b2 in
  let lem (i:nat{i < 32})
    : Lemma (U.nth #32 (U.logxor #32 (UInt32.v (uint8_to_uint32 b1)) (UInt32.v (uint8_to_uint32 b2))) i
             = U.nth #32 (UInt32.v (uint8_to_uint32 r)) i) =
    U.logxor_definition #32 (UInt32.v (uint8_to_uint32 b1)) (UInt32.v (uint8_to_uint32 b2)) i;
    nth_widen8_32 b1 i;
    nth_widen8_32 b2 i;
    nth_widen8_32 r i;
    (if i < 24 then () else U.logxor_definition #8 (UInt8.v b1) (UInt8.v b2) (i - 24))
  in
  nth_ext #32 (U.logxor #32 (UInt32.v (uint8_to_uint32 b1)) (UInt32.v (uint8_to_uint32 b2)))
           (UInt32.v (uint8_to_uint32 r)) lem

val logxor_widen8 : a:U.uint_t 8 -> b:U.uint_t 8 -> Lemma (U.logxor #32 a b == U.logxor #8 a b)
let logxor_widen8 a b = logxor_widen8_32 (UInt8.uint_to_t a) (UInt8.uint_to_t b)

(** Byte extraction commutes with OR, XOR and AND: the bit of a word
    selected by [byte_k] is the low byte of the word shifted right by the
    byte position, and shifts commute with the bitwise operations
    ([U.shift_right_logor_lemma] and friends); truncation to the low byte
    is [U.logand _ (pow2 8 - 1)] by [U.logand_mask], which distributes over
    the bitwise operations ([logor_mod_pow2] and friends).  The last step
    is the width bridge: the word-level OR of the two byte values is the
    widened byte-level OR ([logor_widen8_32]).  The intermediate
    equalities are asserted one at a time so that a failure localises to a
    single step. *)
val byte_k_logor : w1:UInt32.t -> w2:UInt32.t -> k:nat{k < 4}
  -> Lemma (byte_k (UInt32.logor w1 w2) k == UInt8.logor (byte_k w1 k) (byte_k w2 k))
let byte_k_logor w1 w2 k =
  let m = 8 * (3 - k) in
  v_byte_k w1 k; v_byte_k w2 k; v_byte_k (UInt32.logor w1 w2) k;
  v32_logor w1 w2; v_logor (byte_k w1 k) (byte_k w2 k);
  U.shift_right_value_lemma #32 (UInt32.v w1) m;
  U.shift_right_value_lemma #32 (UInt32.v w2) m;
  U.shift_right_value_lemma #32 (U.logor (UInt32.v w1) (UInt32.v w2)) m;
  U.shift_right_logor_lemma #32 (UInt32.v w1) (UInt32.v w2) m;
  U.logand_mask #32 (U.shift_right (UInt32.v w1) m) 8;
  U.logand_mask #32 (U.shift_right (UInt32.v w2) m) 8;
  U.logand_mask #32 (U.shift_right (U.logor (UInt32.v w1) (UInt32.v w2)) m) 8;
  logor_mod_pow2 #32 (U.shift_right (UInt32.v w1) m) (U.shift_right (UInt32.v w2) m) 8;
  assert (UInt8.v (byte_k (UInt32.logor w1 w2) k)
          == U.logand (U.shift_right (U.logor (UInt32.v w1) (UInt32.v w2)) m) (pow2 8 - 1));
  assert (U.logand (U.shift_right (U.logor (UInt32.v w1) (UInt32.v w2)) m) (pow2 8 - 1)
          == U.logand (U.logor (U.shift_right (UInt32.v w1) m) (U.shift_right (UInt32.v w2) m)) (pow2 8 - 1));
  assert (U.logand (U.logor (U.shift_right (UInt32.v w1) m) (U.shift_right (UInt32.v w2) m)) (pow2 8 - 1)
          == U.logor (U.logand (U.shift_right (UInt32.v w1) m) (pow2 8 - 1))
                     (U.logand (U.shift_right (UInt32.v w2) m) (pow2 8 - 1)));
  assert (U.logand (U.shift_right (UInt32.v w1) m) (pow2 8 - 1)
          == U.shift_right (UInt32.v w1) m % pow2 8);
  assert (U.logand (U.shift_right (UInt32.v w2) m) (pow2 8 - 1)
          == U.shift_right (UInt32.v w2) m % pow2 8);
  assert (U.shift_right (UInt32.v w1) m == UInt32.v w1 / pow2 (8 * (3 - k)));
  assert (U.shift_right (UInt32.v w2) m == UInt32.v w2 / pow2 (8 * (3 - k)));
  assert (UInt8.v (byte_k w1 k) == UInt32.v w1 / pow2 (8 * (3 - k)) % pow2 8);
  assert (UInt8.v (byte_k w2 k) == UInt32.v w2 / pow2 (8 * (3 - k)) % pow2 8);
  assert (UInt8.v (UInt8.logor (byte_k w1 k) (byte_k w2 k))
          == U.logor (UInt8.v (byte_k w1 k)) (UInt8.v (byte_k w2 k)));
  logor_widen8_32 (byte_k w1 k) (byte_k w2 k);
  UInt8.v_inj (byte_k (UInt32.logor w1 w2) k) (UInt8.logor (byte_k w1 k) (byte_k w2 k))

val byte_k_logxor : w1:UInt32.t -> w2:UInt32.t -> k:nat{k < 4}
  -> Lemma (byte_k (UInt32.logxor w1 w2) k == UInt8.logxor (byte_k w1 k) (byte_k w2 k))
let byte_k_logxor w1 w2 k =
  let m = 8 * (3 - k) in
  v_byte_k w1 k; v_byte_k w2 k; v_byte_k (UInt32.logxor w1 w2) k;
  v32_logxor w1 w2; v_logxor (byte_k w1 k) (byte_k w2 k);
  U.shift_right_value_lemma #32 (UInt32.v w1) m;
  U.shift_right_value_lemma #32 (UInt32.v w2) m;
  U.shift_right_value_lemma #32 (U.logxor (UInt32.v w1) (UInt32.v w2)) m;
  U.shift_right_logxor_lemma #32 (UInt32.v w1) (UInt32.v w2) m;
  U.logand_mask #32 (U.shift_right (UInt32.v w1) m) 8;
  U.logand_mask #32 (U.shift_right (UInt32.v w2) m) 8;
  U.logand_mask #32 (U.shift_right (U.logxor (UInt32.v w1) (UInt32.v w2)) m) 8;
  logxor_mod_pow2 #32 (U.shift_right (UInt32.v w1) m) (U.shift_right (UInt32.v w2) m) 8;
  assert (UInt8.v (byte_k (UInt32.logxor w1 w2) k)
          == U.logand (U.shift_right (U.logxor (UInt32.v w1) (UInt32.v w2)) m) (pow2 8 - 1));
  assert (U.logand (U.shift_right (U.logxor (UInt32.v w1) (UInt32.v w2)) m) (pow2 8 - 1)
          == U.logand (U.logxor (U.shift_right (UInt32.v w1) m) (U.shift_right (UInt32.v w2) m)) (pow2 8 - 1));
  assert (U.logand (U.logxor (U.shift_right (UInt32.v w1) m) (U.shift_right (UInt32.v w2) m)) (pow2 8 - 1)
          == U.logxor (U.logand (U.shift_right (UInt32.v w1) m) (pow2 8 - 1))
                      (U.logand (U.shift_right (UInt32.v w2) m) (pow2 8 - 1)));
  assert (UInt8.v (UInt8.logxor (byte_k w1 k) (byte_k w2 k))
          == U.logxor (UInt8.v (byte_k w1 k)) (UInt8.v (byte_k w2 k)));
  logxor_widen8_32 (byte_k w1 k) (byte_k w2 k);
  UInt8.v_inj (byte_k (UInt32.logxor w1 w2) k) (UInt8.logxor (byte_k w1 k) (byte_k w2 k))

val byte_k_logand : w1:UInt32.t -> w2:UInt32.t -> k:nat{k < 4}
  -> Lemma (byte_k (UInt32.logand w1 w2) k == UInt8.logand (byte_k w1 k) (byte_k w2 k))
let byte_k_logand w1 w2 k =
  let m = 8 * (3 - k) in
  v_byte_k w1 k; v_byte_k w2 k; v_byte_k (UInt32.logand w1 w2) k;
  v32_logand w1 w2; v_logand (byte_k w1 k) (byte_k w2 k);
  U.shift_right_value_lemma #32 (UInt32.v w1) m;
  U.shift_right_value_lemma #32 (UInt32.v w2) m;
  U.shift_right_value_lemma #32 (U.logand (UInt32.v w1) (UInt32.v w2)) m;
  U.shift_right_logand_lemma #32 (UInt32.v w1) (UInt32.v w2) m;
  U.logand_mask #32 (U.shift_right (UInt32.v w1) m) 8;
  U.logand_mask #32 (U.shift_right (UInt32.v w2) m) 8;
  U.logand_mask #32 (U.shift_right (U.logand (UInt32.v w1) (UInt32.v w2)) m) 8;
  logand_mod_pow2 #32 (U.shift_right (UInt32.v w1) m) (U.shift_right (UInt32.v w2) m) 8;
  assert (UInt8.v (byte_k (UInt32.logand w1 w2) k)
          == U.logand (U.shift_right (U.logand (UInt32.v w1) (UInt32.v w2)) m) (pow2 8 - 1));
  assert (U.logand (U.shift_right (U.logand (UInt32.v w1) (UInt32.v w2)) m) (pow2 8 - 1)
          == U.logand (U.logand (U.shift_right (UInt32.v w1) m) (U.shift_right (UInt32.v w2) m)) (pow2 8 - 1));
  assert (U.logand (U.logand (U.shift_right (UInt32.v w1) m) (U.shift_right (UInt32.v w2) m)) (pow2 8 - 1)
          == U.logand (U.logand (U.shift_right (UInt32.v w1) m) (pow2 8 - 1))
                      (U.logand (U.shift_right (UInt32.v w2) m) (pow2 8 - 1)));
  assert (UInt8.v (UInt8.logand (byte_k w1 k) (byte_k w2 k))
          == U.logand (UInt8.v (byte_k w1 k)) (UInt8.v (byte_k w2 k)));
  logand_widen8_32 (byte_k w1 k) (byte_k w2 k);
  UInt8.v_inj (byte_k (UInt32.logand w1 w2) k) (UInt8.logand (byte_k w1 k) (byte_k w2 k))

(** The word whose bytes, most significant first, are [b0 b1 b2 b3]. *)
let word_of_bytes (b0 b1 b2 b3 : UInt8.t) : UInt32.t =
  UInt32.logor (put_byte_k b0 0)
    (UInt32.logor (put_byte_k b1 1) (UInt32.logor (put_byte_k b2 2) (put_byte_k b3 3)))

(** Its arithmetic value: the packed bytes are disjoint, so the ORs are
    sums. *)
val v_word_of_bytes4 : b0:UInt8.t -> b1:UInt8.t -> b2:UInt8.t -> b3:UInt8.t
  -> Lemma (UInt32.v (word_of_bytes b0 b1 b2 b3)
            = UInt8.v b0 * 16777216 + UInt8.v b1 * 65536 + UInt8.v b2 * 256 + UInt8.v b3)
let v_word_of_bytes4 b0 b1 b2 b3 =
  U.pow2_values 0; pow2_byte_positions ();
  v_put_byte_k b0 0; v_put_byte_k b1 1; v_put_byte_k b2 2; v_put_byte_k b3 3;
  v32_logor (put_byte_k b2 2) (put_byte_k b3 3);
  v32_logor (put_byte_k b1 1) (UInt32.logor (put_byte_k b2 2) (put_byte_k b3 3));
  v32_logor (put_byte_k b0 0)
    (UInt32.logor (put_byte_k b1 1) (UInt32.logor (put_byte_k b2 2) (put_byte_k b3 3)));
  pow2_multiplication_modulo_lemma_1 (UInt8.v b2) 8 8;
  pow2_multiplication_modulo_lemma_1 (UInt8.v b1) 16 16;
  pow2_multiplication_modulo_lemma_1 (UInt8.v b0) 24 24;
  U.logor_disjoint #32 (UInt32.v (put_byte_k b2 2)) (UInt32.v (put_byte_k b3 3)) 8;
  U.logor_disjoint #32 (UInt32.v (put_byte_k b1 1))
    (UInt32.v (UInt32.logor (put_byte_k b2 2) (put_byte_k b3 3))) 16;
  U.logor_disjoint #32 (UInt32.v (put_byte_k b0 0))
    (UInt32.v (UInt32.logor (put_byte_k b1 1) (UInt32.logor (put_byte_k b2 2) (put_byte_k b3 3)))) 24

(** OR with zero on the left is the identity. *)
val logor_0_l : x:UInt8.t -> Lemma (UInt8.logor 0uy x == x)
let logor_0_l x = v_logor_comm 0uy x; v_logor_0 x

(** [word_of_bytes] has exactly the given bytes. *)
val word_of_bytes_byte : b0:UInt8.t -> b1:UInt8.t -> b2:UInt8.t -> b3:UInt8.t -> k:nat{k < 4}
  -> Lemma (byte_k (word_of_bytes b0 b1 b2 b3) k
            == (if k = 0 then b0 else if k = 1 then b1 else if k = 2 then b2 else b3))
let word_of_bytes_byte b0 b1 b2 b3 k =
  byte_k_logor (put_byte_k b0 0)
    (UInt32.logor (put_byte_k b1 1) (UInt32.logor (put_byte_k b2 2) (put_byte_k b3 3))) k;
  byte_k_logor (put_byte_k b1 1) (UInt32.logor (put_byte_k b2 2) (put_byte_k b3 3)) k;
  byte_k_logor (put_byte_k b2 2) (put_byte_k b3 3) k;
  byte_of_put b0 0 k; byte_of_put b1 1 k; byte_of_put b2 2 k; byte_of_put b3 3 k;
  v_logor_0 0uy; v_logor_0 b0; v_logor_0 b1; v_logor_0 b2;
  logor_0_l (UInt8.logor 0uy 0uy); logor_0_l b1; logor_0_l b2; logor_0_l b3;
  if k = 0 then () else if k = 1 then () else if k = 2 then () else ()

(** One step of a byte-wise decomposition: Euclidean quotients compose,
    so dividing by [256] and then by [n] is dividing by [256 * n].  The
    proof writes [x = 256 * y + r] and [y = n * q + s] and recognises
    [x = q * (256 * n) + (s * 256 + r)] with a remainder below the
    divisor. *)
val div_step256 : x:nat -> n:pos -> Lemma (x / (256 * n) = (x / 256) / n)
let div_step256 x n =
  let y = x / 256 in
  let r = x % 256 in
  lemma_div_mod x 256;
  lemma_mod_lt x 256;
  lemma_div_mod y n;
  lemma_mod_lt y n;
  lemma_div_plus (y % n * 256 + r) (y / n) (256 * n);
  small_div (y % n * 256 + r) (256 * n)

(** The same step with the divisor written as a power of two. *)
val div_pow2_chain : x:nat -> k:nat
  -> Lemma (x / pow2 (8 * (k + 1)) = (x / pow2 (8 * k)) / pow2 8)
let div_pow2_chain x k =
  U.pow2_values 8; U.pow2_values 0; pow2_le_compat (8 * k) 0; pow2_plus 8 (8 * k);
  div_step256 x (pow2 (8 * k))

(** A 32-bit value is its four bytes, most significant first: the
    Euclidean decomposition applied byte by byte. *)
val v_split32 : x:U.uint_t 32
  -> Lemma (x = (x / pow2 24 % pow2 8) * pow2 24 + (x / pow2 16 % pow2 8) * pow2 16
                + (x / pow2 8 % pow2 8) * pow2 8 + x % pow2 8)
let v_split32 x =
  pow2_byte_positions (); U.pow2_values 32;
  div_pow2_chain x 0; div_pow2_chain x 1; div_pow2_chain x 2;
  lemma_div_mod x (pow2 8);
  lemma_div_mod (x / pow2 8) (pow2 8);
  lemma_div_mod (x / pow2 16) (pow2 8);
  lemma_div_lt x 32 24;
  small_mod (x / pow2 24) (pow2 8)

(** The value of a word is its four bytes, most significant first. *)
val v_word_of_bytes : w:UInt32.t
  -> Lemma (UInt32.v w = UInt8.v (byte_k w 0) * 16777216 + UInt8.v (byte_k w 1) * 65536
            + UInt8.v (byte_k w 2) * 256 + UInt8.v (byte_k w 3))
let v_word_of_bytes w =
  pow2_byte_positions ();
  v_byte_k w 0; v_byte_k w 1; v_byte_k w 2; v_byte_k w 3;
  v_split32 (UInt32.v w)

(** Word extensionality: equal bytes make equal words. *)
val w32_eq_intro : w1:UInt32.t -> w2:UInt32.t
  -> h:(k:nat{k < 4} -> Lemma (byte_k w1 k == byte_k w2 k))
  -> Lemma (w1 == w2)
let w32_eq_intro w1 w2 h =
  let aux (k : nat{k < 4}) : Lemma (UInt8.v (byte_k w1 k) = UInt8.v (byte_k w2 k)) = h k in
  aux 0; aux 1; aux 2; aux 3;
  v_word_of_bytes w1;
  v_word_of_bytes w2;
  UInt32.v_inj w1 w2

(** Every word is the word of its bytes. *)
val word_of_bytes_of : w:UInt32.t
  -> Lemma (word_of_bytes (byte_k w 0) (byte_k w 1) (byte_k w 2) (byte_k w 3) == w)
let word_of_bytes_of w =
  v_word_of_bytes4 (byte_k w 0) (byte_k w 1) (byte_k w 2) (byte_k w 3);
  v_word_of_bytes w;
  UInt32.v_inj (word_of_bytes (byte_k w 0) (byte_k w 1) (byte_k w 2) (byte_k w 3)) w

(** -------------------------------------------------------------------- **)
(** Level 4: 64-bit machine integers                                       **)
(** -------------------------------------------------------------------- **)

(** Values of the 64-bit operations (see Level 2). *)
val v64_logand : a:UInt64.t -> b:UInt64.t
  -> Lemma (UInt64.v (UInt64.logand a b) = U.logand (UInt64.v a) (UInt64.v b))
  [SMTPat (UInt64.v (UInt64.logand a b))]
let v64_logand a b = let z = UInt64.logand a b in ()

val v64_logxor : a:UInt64.t -> b:UInt64.t
  -> Lemma (UInt64.v (UInt64.logxor a b) = U.logxor (UInt64.v a) (UInt64.v b))
  [SMTPat (UInt64.v (UInt64.logxor a b))]
let v64_logxor a b = let z = UInt64.logxor a b in ()

val v64_logor : a:UInt64.t -> b:UInt64.t
  -> Lemma (UInt64.v (UInt64.logor a b) = U.logor (UInt64.v a) (UInt64.v b))
  [SMTPat (UInt64.v (UInt64.logor a b))]
let v64_logor a b = let z = UInt64.logor a b in ()

val v64_shift_right : a:UInt64.t -> s:UInt32.t{UInt32.v s < 64}
  -> Lemma (UInt64.v (UInt64.shift_right a s) = U.shift_right (UInt64.v a) (UInt32.v s))
  [SMTPat (UInt64.v (UInt64.shift_right a s))]
let v64_shift_right a s = let z = UInt64.shift_right a s in ()

val v64_shift_left : a:UInt64.t -> s:UInt32.t{UInt32.v s < 64}
  -> Lemma (UInt64.v (UInt64.shift_left a s) = U.shift_left (UInt64.v a) (UInt32.v s))
  [SMTPat (UInt64.v (UInt64.shift_left a s))]
let v64_shift_left a s = let z = UInt64.shift_left a s in ()

val v64_add_mod : a:UInt64.t -> b:UInt64.t
  -> Lemma (UInt64.v (UInt64.add_mod a b) = (UInt64.v a + UInt64.v b) % pow2 64)
  [SMTPat (UInt64.v (UInt64.add_mod a b))]
let v64_add_mod a b = let z = UInt64.add_mod a b in ()

val v64_sub_mod : a:UInt64.t -> b:UInt64.t
  -> Lemma (UInt64.v (UInt64.sub_mod a b) = (UInt64.v a - UInt64.v b) % pow2 64)
  [SMTPat (UInt64.v (UInt64.sub_mod a b))]
let v64_sub_mod a b = let z = UInt64.sub_mod a b in ()

val v64_mul_mod : a:UInt64.t -> b:UInt64.t
  -> Lemma (UInt64.v (UInt64.mul_mod a b) = (UInt64.v a * UInt64.v b) % pow2 64)
  [SMTPat (UInt64.v (UInt64.mul_mod a b))]
let v64_mul_mod a b = let z = UInt64.mul_mod a b in ()

val v64_logand_1 : x:UInt64.t -> Lemma (UInt64.v (UInt64.logand x 1uL) = UInt64.v x % 2 /\
                                       UInt64.v (UInt64.logand x 1uL) < 2)
  [SMTPat (UInt64.v (UInt64.logand x 1uL))]
let v64_logand_1 x =
  U.pow2_values 1;
  U.logand_mask #64 (UInt64.v x) 1;
  v64_logand x 1uL

val v64_sub_mod_0 : x:UInt64.t -> Lemma (UInt64.v (UInt64.sub_mod 0uL x) = (0 - UInt64.v x) % pow2 64)
  [SMTPat (UInt64.v (UInt64.sub_mod 0uL x))]
let v64_sub_mod_0 x = U.pow2_values 64; v64_sub_mod 0uL x

val v64_shift_right_1 : x:UInt64.t -> Lemma (UInt64.v (UInt64.shift_right x 1ul) = UInt64.v x / 2)
  [SMTPat (UInt64.v (UInt64.shift_right x 1ul))]
let v64_shift_right_1 x =
  U.pow2_values 1;
  v64_shift_right x 1ul;
  U.shift_right_value_lemma #64 (UInt64.v x) 1

val v64_shift_right_63 : x:UInt64.t -> Lemma (UInt64.v (UInt64.shift_right x 63ul) = UInt64.v x / pow2 63)
  [SMTPat (UInt64.v (UInt64.shift_right x 63ul))]
let v64_shift_right_63 x =
  U.pow2_values 63;
  v64_shift_right x 63ul;
  U.shift_right_value_lemma #64 (UInt64.v x) 63

val v64_logxor_self : a:UInt64.t -> Lemma (UInt64.logxor a a == 0uL)
  [SMTPat (UInt64.logxor a a)]
let v64_logxor_self a =
  U.logxor_self #64 (UInt64.v a);
  v64_logxor a a;
  UInt64.v_inj (UInt64.logxor a a) 0uL

val v64_logxor_0 : a:UInt64.t -> Lemma (UInt64.logxor a 0uL == a)
  [SMTPat (UInt64.logxor a 0uL)]
let v64_logxor_0 a =
  U.logxor_lemma_1 #64 (UInt64.v a);
  v64_logxor a 0uL;
  UInt64.v_inj (UInt64.logxor a 0uL) a

val v64_logxor_comm : a:UInt64.t -> b:UInt64.t -> Lemma (UInt64.logxor a b == UInt64.logxor b a)
let v64_logxor_comm a b =
  U.logxor_commutative #64 (UInt64.v a) (UInt64.v b);
  v64_logxor a b; v64_logxor b a;
  UInt64.v_inj (UInt64.logxor a b) (UInt64.logxor b a)

val v64_logxor_assoc : a:UInt64.t -> b:UInt64.t -> c:UInt64.t
  -> Lemma (UInt64.logxor a (UInt64.logxor b c) == UInt64.logxor (UInt64.logxor a b) c)
let v64_logxor_assoc a b c =
  U.logxor_associative #64 (UInt64.v a) (UInt64.v b) (UInt64.v c);
  v64_logxor a (UInt64.logxor b c); v64_logxor b c; v64_logxor (UInt64.logxor a b) c; v64_logxor a b;
  UInt64.v_inj (UInt64.logxor a (UInt64.logxor b c)) (UInt64.logxor (UInt64.logxor a b) c)

val v64_logxor_inv : a:UInt64.t -> b:UInt64.t -> Lemma (UInt64.logxor (UInt64.logxor a b) b == a)
let v64_logxor_inv a b =
  logxor_inv_r #64 (UInt64.v a) (UInt64.v b);
  v64_logxor (UInt64.logxor a b) b; v64_logxor a b;
  UInt64.v_inj (UInt64.logxor (UInt64.logxor a b) b) a

val v64_logand_ff : a:UInt64.t -> Lemma (UInt64.logand a 0xffffffffffffffffuL == a)
  [SMTPat (UInt64.logand a 0xffffffffffffffffuL)]
let v64_logand_ff a =
  U.pow2_values 64;
  U.logand_lemma_2 #64 (UInt64.v a);
  v64_logand a 0xffffffffffffffffuL;
  UInt64.v_inj (UInt64.logand a 0xffffffffffffffffuL) a

val v64_logand_0 : a:UInt64.t -> Lemma (UInt64.logand a 0uL == 0uL)
  [SMTPat (UInt64.logand a 0uL)]
let v64_logand_0 a =
  U.logand_lemma_1 #64 (UInt64.v a);
  v64_logand a 0uL;
  UInt64.v_inj (UInt64.logand a 0uL) 0uL

val v64_logand_comm : a:UInt64.t -> b:UInt64.t -> Lemma (UInt64.logand a b == UInt64.logand b a)
let v64_logand_comm a b =
  U.logand_commutative #64 (UInt64.v a) (UInt64.v b);
  v64_logand a b; v64_logand b a;
  UInt64.v_inj (UInt64.logand a b) (UInt64.logand b a)

val v64_logor_0 : a:UInt64.t -> Lemma (UInt64.logor a 0uL == a)
  [SMTPat (UInt64.logor a 0uL)]
let v64_logor_0 a =
  U.logor_lemma_1 #64 (UInt64.v a);
  v64_logor a 0uL;
  UInt64.v_inj (UInt64.logor a 0uL) a

val v64_logor_self : a:UInt64.t -> Lemma (UInt64.logor a a == a)
  [SMTPat (UInt64.logor a a)]
let v64_logor_self a =
  U.logor_self #64 (UInt64.v a);
  v64_logor a a;
  UInt64.v_inj (UInt64.logor a a) a

val v64_logor_comm : a:UInt64.t -> b:UInt64.t -> Lemma (UInt64.logor a b == UInt64.logor b a)
let v64_logor_comm a b =
  U.logor_commutative #64 (UInt64.v a) (UInt64.v b);
  v64_logor a b; v64_logor b a;
  UInt64.v_inj (UInt64.logor a b) (UInt64.logor b a)

val v64_logxor_shift_right : a:UInt64.t -> b:UInt64.t -> s:UInt32.t{UInt32.v s < 64}
  -> Lemma (UInt64.v (UInt64.shift_right (UInt64.logxor a b) s)
            = U.logxor (UInt64.v (UInt64.shift_right a s)) (UInt64.v (UInt64.shift_right b s)))
let v64_logxor_shift_right a b s =
  v64_logxor a b;
  v64_shift_right a s; v64_shift_right b s; v64_shift_right (UInt64.logxor a b) s;
  U.shift_right_logxor_lemma #64 (UInt64.v a) (UInt64.v b) (UInt32.v s)

(** The low bit of an XOR is the XOR of the low bits. *)
val v64_lsb_xor : a:UInt64.t -> b:UInt64.t
  -> Lemma (UInt64.v (UInt64.logand (UInt64.logxor a b) 1uL)
            = U.logxor (UInt64.v (UInt64.logand a 1uL)) (UInt64.v (UInt64.logand b 1uL)))
let v64_lsb_xor a b =
  v64_logand_1 a; v64_logand_1 b; v64_logand_1 (UInt64.logxor a b);
  v64_logand (UInt64.logxor a b) 1uL; v64_logand a 1uL; v64_logand b 1uL;
  v64_logxor a b;
  U.pow2_values 1; U.pow2_values 64;
  logxor_mod_pow2 #64 (UInt64.v a) (UInt64.v b) 1

val v8_lsb_xor : a:UInt8.t -> b:UInt8.t
  -> Lemma (UInt8.v (UInt8.logand (UInt8.logxor a b) 1uy)
            = U.logxor (UInt8.v (UInt8.logand a 1uy)) (UInt8.v (UInt8.logand b 1uy)))
let v8_lsb_xor a b =
  v_logand_1 a; v_logand_1 b; v_logand_1 (UInt8.logxor a b);
  v_logand (UInt8.logxor a b) 1uy; v_logand a 1uy; v_logand b 1uy;
  v_logxor a b;
  U.pow2_values 1; U.pow2_values 8;
  logxor_mod_pow2 #8 (UInt8.v a) (UInt8.v b) 1

val v64_logxor_shift_right_1 : a:UInt64.t -> b:UInt64.t
  -> Lemma (UInt64.shift_right (UInt64.logxor a b) 1ul
            == UInt64.logxor (UInt64.shift_right a 1ul) (UInt64.shift_right b 1ul))
let v64_logxor_shift_right_1 a b =
  v64_logxor_shift_right a b 1ul;
  v64_logxor (UInt64.shift_right a 1ul) (UInt64.shift_right b 1ul);
  UInt64.v_inj (UInt64.shift_right (UInt64.logxor a b) 1ul)
    (UInt64.logxor (UInt64.shift_right a 1ul) (UInt64.shift_right b 1ul))

(** -------------------------------------------------------------------- **)
(** Level 5: 64-bit machine integers as eight bytes                       **)
(** -------------------------------------------------------------------- **)

(** Powers of two at the byte boundaries of a 64-bit word. *)
val pow2_byte64_positions : unit
  -> Lemma (pow2 8 = 256 /\ pow2 16 = 65536 /\ pow2 24 = 16777216
            /\ pow2 32 = 4294967296 /\ pow2 40 = 1099511627776
            /\ pow2 48 = 281474976710656 /\ pow2 56 = 72057594037927936)
let pow2_byte64_positions () =
  pow2_40 (); pow2_48 (); pow2_56 (); pow2_byte_positions (); U.pow2_values 32

val v_widen64 : b:UInt8.t -> Lemma (UInt64.v (uint8_to_uint64 b) = UInt8.v b)
let v_widen64 b = ()

(** Byte [k] of a 64-bit word, [k = 0] the most significant. *)
let byte64_k (w : UInt64.t) (k : nat{k < 8}) : UInt8.t =
  uint64_to_uint8 (UInt64.shift_right w (UInt32.uint_to_t (8 * (7 - k))))

val v_byte64_k : w:UInt64.t -> k:nat{k < 8}
  -> Lemma (UInt8.v (byte64_k w k) = (UInt64.v w / pow2 (8 * (7 - k))) % pow2 8)
let v_byte64_k w k =
  U.pow2_values 8;
  v64_shift_right w (UInt32.uint_to_t (8 * (7 - k)));
  U.shift_right_value_lemma #64 (UInt64.v w) (8 * (7 - k))

(** A 64-bit value is its eight bytes, most significant first. *)
val v_split64 : x:U.uint_t 64
  -> Lemma (x = (x / pow2 56 % pow2 8) * pow2 56 + (x / pow2 48 % pow2 8) * pow2 48
                + (x / pow2 40 % pow2 8) * pow2 40 + (x / pow2 32 % pow2 8) * pow2 32
                + (x / pow2 24 % pow2 8) * pow2 24 + (x / pow2 16 % pow2 8) * pow2 16
                + (x / pow2 8 % pow2 8) * pow2 8 + x % pow2 8)
let v_split64 x =
  pow2_byte64_positions (); U.pow2_values 64;
  div_pow2_chain x 0; div_pow2_chain x 1; div_pow2_chain x 2; div_pow2_chain x 3;
  div_pow2_chain x 4; div_pow2_chain x 5; div_pow2_chain x 6;
  lemma_div_mod x (pow2 8);
  lemma_div_mod (x / pow2 8) (pow2 8);
  lemma_div_mod (x / pow2 16) (pow2 8);
  lemma_div_mod (x / pow2 24) (pow2 8);
  lemma_div_mod (x / pow2 32) (pow2 8);
  lemma_div_mod (x / pow2 40) (pow2 8);
  lemma_div_mod (x / pow2 48) (pow2 8);
  lemma_div_lt x 64 56;
  small_mod (x / pow2 56) (pow2 8)

(** The value of a 64-bit word is its eight bytes, most significant first. *)
val v_word64_of_bytes : w:UInt64.t
  -> Lemma (UInt64.v w
            = UInt8.v (byte64_k w 0) * 72057594037927936 + UInt8.v (byte64_k w 1) * 281474976710656
            + UInt8.v (byte64_k w 2) * 1099511627776 + UInt8.v (byte64_k w 3) * 4294967296
            + UInt8.v (byte64_k w 4) * 16777216 + UInt8.v (byte64_k w 5) * 65536
            + UInt8.v (byte64_k w 6) * 256 + UInt8.v (byte64_k w 7))
let v_word64_of_bytes w =
  pow2_byte64_positions ();
  v_byte64_k w 0; v_byte64_k w 1; v_byte64_k w 2; v_byte64_k w 3;
  v_byte64_k w 4; v_byte64_k w 5; v_byte64_k w 6; v_byte64_k w 7;
  v_split64 (UInt64.v w)

val v_sl64_byte : b:UInt8.t -> s:nat{s < 8}
  -> Lemma (UInt64.v (UInt64.shift_left (uint8_to_uint64 b) (UInt32.uint_to_t (8 * s))) = UInt8.v b * pow2 (8 * s))
let v_sl64_byte b s =
  U.pow2_values 0; U.pow2_values 64; pow2_byte64_positions ();
  v_widen64 b;
  v64_shift_left (uint8_to_uint64 b) (UInt32.uint_to_t (8 * s));
  U.shift_left_value_lemma #64 (UInt8.v b) (8 * s);
  if s = 0 then () else if s = 1 then () else if s = 2 then () else if s = 3 then ()
  else if s = 4 then () else if s = 5 then () else if s = 6 then () else ()
