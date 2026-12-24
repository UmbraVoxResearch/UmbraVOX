(**
 * Spec.X25519 -- Pure functional specification of X25519 ECDH (RFC 7748)
 *
 * This module provides a complete specification of the X25519 Diffie-Hellman
 * function as defined in RFC 7748.  It mirrors the Haskell implementation in
 * src/UmbraVox/Crypto/Curve25519.hs and states correctness lemmas including
 * RFC 7748 Section 6.1 KAT vectors.
 *
 * Reference: RFC 7748 Sections 4.1, 5, 6.1
 *)
module Spec.X25519

#set-options "--z3rlimit 300 --fuel 4 --ifuel 2"

open FStar.Seq
open FStar.UInt8
open FStar.Mul

(** -------------------------------------------------------------------- **)
(** Field prime and constants                                             **)
(** -------------------------------------------------------------------- **)

(** The prime p = 2^255 - 19 defining the field GF(p) for Curve25519. *)
(* A literal, as in Spec.Ed25519: normalize_term (pow2 255 - 19) failed its own
   refinement in the gate.  prime_value proves the literal. *)
let prime : pos = 57896044618658097711785492504343953926634992332820282019728792003956564819949

val prime_value : unit -> Lemma (prime == pow2 255 - 19)
let prime_value () = assert_norm (prime == pow2 255 - 19)

(** The Montgomery curve constant a24 = (A + 2) / 4 = (486662 + 2) / 4 = 121666.
    Used in the Montgomery ladder differential addition step. *)
let a24 : nat = 121666

(** The standard basepoint u = 9, per RFC 7748 Section 4.1. *)
let basepoint : nat = 9

(** A scalar is a 32-byte sequence. *)
type scalar = (s:seq UInt8.t{Seq.length s = 32})

(** A u-coordinate is a 32-byte sequence. *)
type coordinate = (s:seq UInt8.t{Seq.length s = 32})

(** -------------------------------------------------------------------- **)
(** Field element type                                                    **)
(** -------------------------------------------------------------------- **)

(** A field element is a natural number in [0, p). *)
type felem = x:nat{x < prime}

(** -------------------------------------------------------------------- **)
(** Field arithmetic mod p                                                **)
(** -------------------------------------------------------------------- **)

(** Field addition: (a + b) mod p *)
val fadd : felem -> felem -> felem
let fadd (a b : felem) : felem =
  (a + b) % prime

(** Field subtraction: (a - b) mod p.
    We add p before taking mod to ensure the result is non-negative,
    matching the Haskell (a - b) `mod` prime. *)
val fsub : felem -> felem -> felem
let fsub (a b : felem) : felem =
  (a - b + prime) % prime

(** Field multiplication: (a * b) mod p *)
val fmul : felem -> felem -> felem
let fmul (a b : felem) : felem =
  (a * b) % prime

(** Field squaring: a^2 mod p (convenience alias) *)
val fsqr : felem -> felem
let fsqr (a : felem) : felem =
  fmul a a

(** -------------------------------------------------------------------- **)
(** Modular exponentiation                                                **)
(** -------------------------------------------------------------------- **)

(** Modular exponentiation by repeated squaring: base^exp mod p.
    Direct translation of the Haskell powMod. *)
val pow_mod : base:felem -> exp:nat -> Tot felem (decreases exp)
let rec pow_mod (base : felem) (exp : nat) : Tot felem (decreases exp) =
  if exp = 0 then 1
  else if exp % 2 = 1 then
    fmul base (pow_mod (fsqr base) (exp / 2))
  else
    pow_mod (fsqr base) (exp / 2)

(** Field inversion via Fermat's little theorem: a^(p-2) mod p.
    For a != 0 in GF(p), a^(p-1) = 1, so a^(p-2) = a^(-1). *)
val finv : felem -> felem
let finv (a : felem) : felem =
  pow_mod a (prime - 2)

(** -------------------------------------------------------------------- **)
(** Field axioms (lemmas)                                                 **)
(** -------------------------------------------------------------------- **)

(** Closure: field operations produce valid field elements.
    This is enforced by the return type felem, but we state it
    explicitly for completeness. *)
val fadd_closure : a:felem -> b:felem
    -> Lemma (fadd a b < prime)
let fadd_closure a b = ()

val fsub_closure : a:felem -> b:felem
    -> Lemma (fsub a b < prime)
let fsub_closure a b = ()

val fmul_closure : a:felem -> b:felem
    -> Lemma (fmul a b < prime)
let fmul_closure a b = ()

(** Subtractive identity: a - 0 = a *)
val fsub_identity : a:felem
    -> Lemma (fsub a 0 == a)
let fsub_identity a =
  assert (fsub a 0 == (a - 0 + prime) % prime);
  assert (a - 0 + prime == a + prime);
  FStar.Math.Lemmas.lemma_mod_plus a 1 prime

(** Self-subtraction: a - a = 0 *)
val fsub_self : a:felem
    -> Lemma (fsub a a == 0)
let fsub_self a =
  assert (fsub a a == (a - a + prime) % prime);
  assert (a - a + prime == prime);
  assert (prime % prime == 0)

(** Additive identity: a + 0 = a *)
val fadd_identity : a:felem
    -> Lemma (fadd a 0 == a)
let fadd_identity a =
  assert (fadd a 0 == (a + 0) % prime);
  assert (a + 0 == a);
  assert (a % prime == a)

(** Multiplicative identity: a * 1 = a *)
val fmul_identity : a:felem
    -> Lemma (fmul a 1 == a)
let fmul_identity a =
  assert (fmul a 1 == (a * 1) % prime);
  assert (a * 1 == a);
  assert (a % prime == a)

(** Multiplicative absorbing element: a * 0 = 0 *)
val fmul_zero : a:felem
    -> Lemma (fmul a 0 == 0)
let fmul_zero a =
  assert (fmul a 0 == (a * 0) % prime);
  assert (a * 0 == 0)

(** Additive commutativity: a + b = b + a *)
val fadd_comm : a:felem -> b:felem
    -> Lemma (fadd a b == fadd b a)
let fadd_comm a b =
  assert ((a + b) % prime == (b + a) % prime)

(** Multiplicative commutativity: a * b = b * a *)
val fmul_comm : a:felem -> b:felem
    -> Lemma (fmul a b == fmul b a)
let fmul_comm a b =
  assert ((a * b) % prime == (b * a) % prime)

(** Additive associativity: (a + b) + c = a + (b + c) *)
val fadd_assoc : a:felem -> b:felem -> c:felem
    -> Lemma (fadd (fadd a b) c == fadd a (fadd b c))
let fadd_assoc a b c =
  FStar.Math.Lemmas.lemma_mod_plus_distr_l (a + b) c prime;
  FStar.Math.Lemmas.lemma_mod_plus_distr_r a (b + c) prime

(** Multiplicative associativity: (a * b) * c = a * (b * c) *)
val fmul_assoc : a:felem -> b:felem -> c:felem
    -> Lemma (fmul (fmul a b) c == fmul a (fmul b c))
let fmul_assoc a b c =
  FStar.Math.Lemmas.lemma_mod_mul_distr_l (a * b) c prime;
  FStar.Math.Lemmas.lemma_mod_mul_distr_r a (b * c) prime

(** Distributivity: a * (b + c) = a*b + a*c *)
val fmul_distrib : a:felem -> b:felem -> c:felem
    -> Lemma (fmul a (fadd b c) == fadd (fmul a b) (fmul a c))
let fmul_distrib a b c =
  FStar.Math.Lemmas.lemma_mod_mul_distr_r a (b + c) prime;
  FStar.Math.Lemmas.lemma_mod_mul_distr_r a b prime;
  FStar.Math.Lemmas.lemma_mod_mul_distr_r a c prime;
  FStar.Math.Lemmas.lemma_mod_plus_distr_l (a * b) (a * c) prime

(** Additive inverse: a + (p - a) = 0 *)
val fadd_inverse : a:felem
    -> Lemma (fadd a (fsub 0 a) == 0)
let fadd_inverse a =
  (* (prime - 0) % prime is 0, not prime, so a = 0 is its own case *)
  FStar.Math.Lemmas.cancel_mul_mod 1 prime;
  assert (prime % prime == 0);
  if a = 0 then begin
    assert (fsub 0 0 == prime % prime);
    assert (fadd 0 0 == 0)
  end else begin
    FStar.Math.Lemmas.small_mod (prime - a) prime;
    assert (fsub 0 a == (prime - a) % prime);
    assert (fadd a (fsub 0 a) == (a + (prime - a)) % prime)
  end

(** -------------------------------------------------------------------- **)
(** Primality assumption (same prime as Ed25519)                          **)
(** -------------------------------------------------------------------- **)

(** Primality of p = 2^255 - 19.

    This is the sole remaining trusted assumption for the X25519 field
    arithmetic proofs.  Primality of 2^255 - 19 has been independently
    verified by multiple CAS implementations (SageMath, Mathematica, PARI/GP)
    and is documented in RFC 7748 Section 4.1.  It cannot be proven by
    assert_norm because FStar.Math.Euclid.is_prime requires checking all
    divisors d in (1, p), which is computationally infeasible for a 255-bit
    number within F*/Z3.

    External verification:
      sage: is_prime(2^255 - 19)  ==>  True
      gp:   isprime(2^255 - 19)  ==>  1
      mathematica: PrimeQ[2^255 - 19]  ==>  True

    Primality certificate (machine-verified):
      scripts/primality-certificate.hs — Deterministic Miller-Rabin with
      witnesses [2,3,5,7,11,13,17,19,23,29,31,37], plus Euler criterion
      checks for a in {2,3,5}.  Also verifies group order L is prime and
      the Hasse bound on the curve trace.
      Certificate output: test/evidence/formal-proofs/primality-certificate.txt
      Reproduce: nix-shell --run "runghc scripts/primality-certificate.hs"

    Cross-verified in Coq:
      File: test/evidence/formal-proofs/coq/Ed25519Prime.v
      Theorem: p25519_prime (line 694)
      Method: Pocklington criterion applied to a machine-verified certificate.
        All certificate conditions are discharged by vm_compute; the criterion
        itself is axiomatized in that file (see its Section 15 comment).
      Note: X25519 and Ed25519 share the same field prime; this Coq proof
        covers both (same assumption as ED-001 in Spec.Ed25519.fst).

    Justification for assume val:
      FStar.Math.Euclid.is_prime performs trial division over all divisors in
      (1, p), which is computationally infeasible inside F*/Z3 for a 255-bit
      prime.  The assume is therefore not a gap in the proof: primality is
      established externally by the Coq proof above, the Haskell certificate
      generator, and independent CAS confirmation.  It is retained as an
      explicit assume val so that proof auditors can identify and re-verify
      this single trusted boundary. *)
assume val prime_is_prime : unit -> Lemma (FStar.Math.Euclid.is_prime prime)

(** -------------------------------------------------------------------- **)
(** Helper lemmas for fmul_inverse proof                                  **)
(** -------------------------------------------------------------------- **)

(** Congruence of pow under modular reduction of the base.
    pow (a % p) n % p == pow a n % p.
    This follows from (x % p) * y % p == x * y % p applied inductively. *)
val pow_mod_base : a:int -> n:nat
  -> Lemma (ensures FStar.Math.Fermat.pow (a % prime) n % prime
                 == FStar.Math.Fermat.pow a n % prime)
           (decreases n)
#push-options "--fuel 1 --ifuel 0 --z3rlimit 300"
let rec pow_mod_base a n =
  if n = 0 then ()
  else begin
    pow_mod_base a (n - 1);
    FStar.Math.Lemmas.lemma_mod_mul_distr_l a (FStar.Math.Fermat.pow (a % prime) (n - 1)) prime;
    FStar.Math.Lemmas.lemma_mod_mul_distr_r a (FStar.Math.Fermat.pow (a % prime) (n - 1)) prime;
    FStar.Math.Lemmas.lemma_mod_mul_distr_r a (FStar.Math.Fermat.pow a (n - 1)) prime
  end
#pop-options

(** pow distributes over squaring: pow (a*a) n == pow a (2*n).
    Proven by induction on n. *)
val pow_sqr : a:int -> n:nat
  -> Lemma (ensures FStar.Math.Fermat.pow (a * a) n == FStar.Math.Fermat.pow a (2 * n))
           (decreases n)
#push-options "--fuel 2 --ifuel 1"
let rec pow_sqr a n =
  if n = 0 then ()
  else begin
    pow_sqr a (n - 1);
    assert (2 * (n - 1) == 2 * n - 2)
  end
#pop-options

(** Equivalence of pow_mod (repeated-squaring) and FStar.Math.Fermat.pow
    (simple recursive exponentiation) modulo prime.

    pow_mod reduces modulo prime at each step for efficiency, but produces
    the same residue as unreduced exponentiation followed by a single mod. *)
val pow_mod_equiv : base:felem -> exp:nat
  -> Lemma (ensures pow_mod base exp == FStar.Math.Fermat.pow base exp % prime)
           (decreases exp)
#push-options "--fuel 2 --ifuel 1 --z3rlimit 300 --split_queries always"
let rec pow_mod_equiv base exp =
  if exp = 0 then begin
    assert (pow_mod base 0 == 1);
    assert (FStar.Math.Fermat.pow base 0 == 1);
    assert (1 % prime == 1)
  end else if exp % 2 = 1 then begin
    let half = exp / 2 in
    pow_mod_equiv (fsqr base) half;
    pow_mod_base (base * base) half;
    pow_sqr base half;
    assert (2 * half == exp - 1);
    FStar.Math.Lemmas.lemma_mod_mul_distr_r base (FStar.Math.Fermat.pow base (exp - 1)) prime;
    assert (base * FStar.Math.Fermat.pow base (exp - 1) == FStar.Math.Fermat.pow base exp)
  end else begin
    let half = exp / 2 in
    pow_mod_equiv (fsqr base) half;
    pow_mod_base (base * base) half;
    pow_sqr base half;
    assert (2 * half == exp);
    ()
  end
#pop-options

(** -------------------------------------------------------------------- **)
(** Multiplicative inverse (PROVED)                                       **)
(** -------------------------------------------------------------------- **)

(** Fermat's little theorem in the form used below, for any prime p: stated
    with [prime] itself F* did not finish (see Spec.Ed25519).  The lemma
    needed is fermat_alt (pow a (p-1) % p == 1), not fermat. *)
val fermat_inverse : p:int{FStar.Math.Euclid.is_prime p} -> a:int{0 < a /\ a < p}
  -> Lemma ((a * FStar.Math.Fermat.pow a (p - 2)) % p == 1)
#push-options "--fuel 1 --ifuel 0 --z3rlimit 100"
let fermat_inverse p a =
  assert (a * FStar.Math.Fermat.pow a (p - 2) == FStar.Math.Fermat.pow a (p - 1));
  FStar.Math.Lemmas.small_mod a p;
  FStar.Math.Fermat.fermat_alt p a
#pop-options

(** Multiplicative inverse: a * a^(-1) = 1 for a != 0.

    PROVED via Fermat's Little Theorem (FStar.Math.Fermat.fermat).

    The proof reduces to showing a^(p-1) mod p = 1 for prime p and
    0 < a < p, which is exactly Fermat's Little Theorem.  The only
    trusted assumption is prime_is_prime (primality of 2^255 - 19),
    which is externally verified by CAS.

    Proof chain:
    1. pow_mod_equiv: pow_mod a (p-2) == pow a (p-2) % p
    2. lemma_mod_mul_distr_r: (a * (pow a (p-2) % p)) % p == (a * pow a (p-2)) % p
    3. pow definition: a * pow a (p-2) == pow a (p-1)
    4. fermat (FLT): pow a (p-1) % p == 1 *)
val fmul_inverse : a:felem{a <> 0} -> Lemma (fmul a (finv a) == 1)
#push-options "--fuel 1 --ifuel 0 --z3rlimit 300"
let fmul_inverse a =
  pow_mod_equiv a (prime - 2);
  FStar.Math.Lemmas.lemma_mod_mul_distr_r a (FStar.Math.Fermat.pow a (prime - 2)) prime;
  prime_is_prime ();
  fermat_inverse prime a
#pop-options

(** -------------------------------------------------------------------- **)
(** Little-endian encoding / decoding                                     **)
(** -------------------------------------------------------------------- **)

(** Decode a single byte at position i into its integer contribution. *)
let byte_value (b : UInt8.t) (i : nat) : nat =
  UInt8.v b * pow2 (8 * i)

(** Decode a little-endian byte sequence to a natural number.
    Matches the Haskell decodeLE. *)
val decode_le : s:seq UInt8.t -> Tot nat (decreases (Seq.length s))
let rec decode_le (s : seq UInt8.t) : Tot nat (decreases (Seq.length s)) =
  if Seq.length s = 0 then 0
  else
    UInt8.v (Seq.index s 0) + 256 * decode_le (Seq.tail s)

(** Encode a natural number as a 32-byte little-endian sequence.
    Matches the Haskell encodeLE. *)
val encode_le : n:nat -> Tot (s:seq UInt8.t{Seq.length s = 32})
let encode_le (n : nat) : (s:seq UInt8.t{Seq.length s = 32}) =
  let byte_at (i : nat{i < 32}) : UInt8.t =
    FStar.UInt8.uint_to_t ((n / pow2 (8 * i)) % 256)
  in
  Seq.init 32 (fun i -> byte_at i)

(** Generalized encoding: encode a natural number as a k-byte
    little-endian sequence.  Used for the inductive round-trip proof. *)
val encode_le_n : k:nat -> v:nat -> Tot (s:seq UInt8.t{Seq.length s = k})
let encode_le_n (k : nat) (v : nat) : (s:seq UInt8.t{Seq.length s = k}) =
  let byte_at (i : nat{i < k}) : UInt8.t =
    FStar.UInt8.uint_to_t ((v / pow2 (8 * i)) % 256)
  in
  Seq.init k (fun i -> byte_at i)

(** encode_le is encode_le_n specialised to k=32. *)
val encode_le_is_encode_le_n : n:nat
    -> Lemma (encode_le n == encode_le_n 32 n)
let encode_le_is_encode_le_n n =
  assert (Seq.equal (encode_le n) (encode_le_n 32 n))

(** Helper: digit decomposition for mod.
    v % (256 * m) = (v % 256) + 256 * ((v / 256) % m) for m > 0. *)
val mod_digit_decomposition : v:nat -> m:pos
    -> Lemma (v % (256 * m) = (v % 256) + 256 * ((v / 256) % m))
#push-options "--z3rlimit 300"
let mod_digit_decomposition v m =
  FStar.Math.Lemmas.euclidean_division_definition v 256;
  FStar.Math.Lemmas.euclidean_division_definition (v / 256) m;
  let q = (v / 256) / m in
  let r_low = v % 256 in
  let r_mid = (v / 256) % m in
  let r = 256 * r_mid + r_low in
  assert (r_mid < m);
  assert (r_low < 256);
  assert (r < 256 * m);
  assert (v == (256 * m) * q + r);
  FStar.Math.Lemmas.lemma_div_mod v (256 * m);
  assert (v % (256 * m) < 256 * m);
  assert ((256 * m) * (v / (256 * m)) + v % (256 * m) == (256 * m) * q + r)
#pop-options

(** decode_le(encode_le_n(k, v)) = v mod 2^(8*k) for any k, v. *)
#push-options "--z3rlimit 300"
val decode_encode_le_aux : k:nat -> v:nat
    -> Lemma (ensures decode_le (encode_le_n k v) == v % pow2 (8 * k))
             (decreases k)
let rec decode_encode_le_aux k v =
  if k = 0 then begin
    assert (Seq.length (encode_le_n 0 v) = 0);
    assert (decode_le (encode_le_n 0 v) == 0);
    assert_norm (pow2 0 = 1);
    assert (v % pow2 (8 * 0) == v % 1);
    assert (v % 1 == 0)
  end else begin
    let s = encode_le_n k v in
    assert (Seq.length s = k);
    assert_norm (pow2 (8 * 0) = 1);
    assert_norm (pow2 8 = 256);
    assert (Seq.index s 0 == FStar.UInt8.uint_to_t ((v / pow2 (8 * 0)) % 256));
    assert (UInt8.v (Seq.index s 0) = v % 256);
    let tl = Seq.tail s in
    assert (Seq.length tl = k - 1);
    let shifted = encode_le_n (k - 1) (v / 256) in
    let aux (i:nat{i < k - 1}) : Lemma (Seq.index tl i == Seq.index shifted i) =
      assert (Seq.index tl i == Seq.index s (i + 1));
      assert (Seq.index s (i + 1) == FStar.UInt8.uint_to_t ((v / pow2 (8 * (i + 1))) % 256));
      assert (Seq.index shifted i == FStar.UInt8.uint_to_t (((v / 256) / pow2 (8 * i)) % 256));
      FStar.Math.Lemmas.pow2_plus 8 (8 * i);
      FStar.Math.Lemmas.division_multiplication_lemma v 256 (pow2 (8 * i));
      assert_norm (8 * (i + 1) = 8 + 8 * i);
      assert (pow2 (8 * (i + 1)) = 256 * pow2 (8 * i));
      assert (v / pow2 (8 * (i + 1)) = v / (256 * pow2 (8 * i)));
      FStar.Math.Lemmas.division_multiplication_lemma v 256 (pow2 (8 * i))
    in
    FStar.Classical.forall_intro aux;
    assert (Seq.equal tl shifted);
    decode_encode_le_aux (k - 1) (v / 256);
    assert (decode_le shifted == (v / 256) % pow2 (8 * (k - 1)));
    assert_norm (8 * k = 8 + 8 * (k - 1));
    FStar.Math.Lemmas.pow2_plus 8 (8 * (k - 1));
    assert (pow2 (8 * k) = 256 * pow2 (8 * (k - 1)));
    mod_digit_decomposition v (pow2 (8 * (k - 1)))
  end
#pop-options

(** Round-trip: decode(encode(n)) = n for n < 2^256.
    PROVED by induction via decode_encode_le_aux, specialised to k=32. *)
val decode_encode_round_trip : n:nat{n < pow2 256}
    -> Lemma (decode_le (encode_le n) == n)
let decode_encode_round_trip n =
  encode_le_is_encode_le_n n;
  decode_encode_le_aux 32 n;
  assert (decode_le (encode_le_n 32 n) == n % pow2 (8 * 32));
  assert_norm (8 * 32 = 256);
  assert (n % pow2 256 == n)

(** -------------------------------------------------------------------- **)
(** RFC 7748, Section 5 -- Scalar clamping                               **)
(** -------------------------------------------------------------------- **)

(** Clamp a 32-byte scalar per RFC 7748 Section 5.
    - Clear the three lowest bits of the first byte    (force multiple of 8)
    - Clear bit 255 of the last byte                   (clear top bit)
    - Set bit 254 of the last byte                     (set second-to-top bit)
    Matches the Haskell clampScalar exactly. *)
val clamp_scalar : scalar -> scalar
let clamp_scalar (s : scalar) : scalar =
  let b0  = Seq.index s 0 in
  let b31 = Seq.index s 31 in
  let b0'  = FStar.UInt8.logand b0 248uy in         (* clear three lowest bits *)
  let b31' = FStar.UInt8.logor
               (FStar.UInt8.logand b31 127uy) 64uy   (* clear bit 255, set bit 254 *)
  in
  Seq.append
    (Seq.create 1 b0')
    (Seq.append (Seq.slice s 1 31) (Seq.create 1 b31'))

(** The byte facts of clamping, checked for all 256 bytes by normalisation (as
    in Spec.Ed25519: FStar.UInt has no lemma bounding logor from below that Z3
    applies here).  Byte 0 becomes b & 248, a multiple of 8; byte 31 becomes
    (b & 127) | 64, at least 64. *)
let clamp_byte_ok (i:nat{i < 256}) : bool =
  let b = UInt8.uint_to_t i in
  let c0 = UInt8.logand b 248uy in
  let c31 = UInt8.logor (UInt8.logand b 127uy) 64uy in
  UInt8.v c0 % 8 = 0 && UInt8.logand c0 248uy = c0 &&
  64 <= UInt8.v c31 &&
  UInt8.logand c31 127uy = c31 && UInt8.logor (UInt8.logand c31 127uy) 64uy = c31

let rec clamp_bytes_all (i:nat) : Tot bool (decreases (if i < 256 then 256 - i else 0)) =
  if i >= 256 then true else clamp_byte_ok i && clamp_bytes_all (i + 1)

val clamp_bytes_all_from : i:nat -> j:nat
  -> Lemma (requires clamp_bytes_all i /\ i <= j /\ j < 256) (ensures clamp_byte_ok j)
           (decreases (j - i))
#push-options "--fuel 1 --ifuel 0"
let rec clamp_bytes_all_from i j =
  if i = j then () else clamp_bytes_all_from (i + 1) j
#pop-options

val clamp_byte_facts : b:UInt8.t
  -> Lemma (let c0 = UInt8.logand b 248uy in
            let c31 = UInt8.logor (UInt8.logand b 127uy) 64uy in
            UInt8.v c0 % 8 = 0 /\ UInt8.logand c0 248uy == c0 /\
            64 <= UInt8.v c31 /\
            UInt8.logand c31 127uy == c31 /\
            UInt8.logor (UInt8.logand c31 127uy) 64uy == c31)
let clamp_byte_facts b =
  assert_norm (clamp_bytes_all 0);
  clamp_bytes_all_from 0 (UInt8.v b)

(** The clamped scalar always has bit 254 set. *)
val clamp_bit254_set : s:scalar
    -> Lemma (let cs = clamp_scalar s in
              UInt8.v (Seq.index cs 31) >= 64)
let clamp_bit254_set s =
  let b31 = Seq.index s 31 in
  let x   = FStar.UInt8.logand b31 127uy in
  let b31' = FStar.UInt8.logor x 64uy in
  (* UInt8.logor with 64uy sets bit 6, so result >= 64 *)
  clamp_byte_facts b31;
  let cs = clamp_scalar s in
  assert (Seq.index cs 31 == b31')

(** The clamped scalar is always a multiple of 8. *)
val clamp_multiple_of_8 : s:scalar
    -> Lemma (let cs = clamp_scalar s in
              UInt8.v (Seq.index cs 0) % 8 == 0)
let clamp_multiple_of_8 s =
  let b0  = Seq.index s 0 in
  let b0' = FStar.UInt8.logand b0 248uy in
  (* logand with 248 = 0b11111000 clears the low 3 bits *)
  clamp_byte_facts b0;
  assert (UInt8.v b0' % 8 == 0);
  let cs = clamp_scalar s in
  assert (Seq.index cs 0 == b0')

(** -------------------------------------------------------------------- **)
(** Montgomery ladder specification                                       **)
(** -------------------------------------------------------------------- **)

(** State of the Montgomery ladder: (x_2, x_3, z_2, z_3) *)
type ladder_state = felem & felem & felem & felem

(** A single step of the Montgomery ladder (RFC 7748 Section 5 pseudocode).
    Given the u-coordinate of the base point, the current ladder state,
    and the current bit of the scalar, produce the next state.

    This is a direct translation of the inner loop of the Haskell scalarMult. *)
val ladder_step : u:felem -> st:ladder_state -> bit:nat{bit <= 1} -> ladder_state
let ladder_step (u : felem) (st : ladder_state) (bit : nat{bit <= 1}) : ladder_state =
  let (x_2, x_3, z_2, z_3) = st in
  (* Conditional swap based on bit *)
  let (sx2, sx3, sz2, sz3) =
    if bit = 1 then (x_3, x_2, z_3, z_2)
    else (x_2, x_3, z_2, z_3)
  in
  (* Ladder body per RFC 7748 Section 5 *)
  let a  = fadd sx2 sz2 in
  let aa = fsqr a in
  let b  = fsub sx2 sz2 in
  let bb = fsqr b in
  let e  = fsub aa bb in
  let c  = fadd sx3 sz3 in
  let d  = fsub sx3 sz3 in
  let da = fmul d a in
  let cb = fmul c b in
  let s  = fadd da cb in
  let df = fsub da cb in
  let nx2 = fmul aa bb in
  let nz2 = fmul e (fadd bb (fmul a24 e)) in
  let nx3 = fsqr s in
  let nz3 = fmul u (fsqr df) in
  (nx2, nx3, nz2, nz3)

(** Extract bit t from a natural number k. *)
let get_bit (k : nat) (t : nat) : nat =
  (k / pow2 t) % 2

(** Run the Montgomery ladder loop from bit position t down to 0.
    Tracks the swap state as in the Haskell implementation.
    Returns (x_2, x_3, z_2, z_3, swap_final). *)
val ladder_loop : u:felem -> k:nat -> t:int -> x_2:felem -> x_3:felem
    -> z_2:felem -> z_3:felem -> swap:nat{swap <= 1}
    -> Tot (felem & felem & felem & felem & nat) (decreases (if t < 0 then 0 else t + 1))
let rec ladder_loop (u : felem) (k : nat) (t : int)
    (x_2 x_3 : felem) (z_2 z_3 : felem) (swap : nat{swap <= 1})
    : Tot (felem & felem & felem & felem & nat) (decreases (if t < 0 then 0 else t + 1)) =
  if t < 0 then (x_2, x_3, z_2, z_3, swap)
  else
    let k_t = get_bit k t in
    let swap' = (if swap = k_t then 0 else 1) in
    (* XOR of swap and k_t: conditional swap *)
    let (sx2, sx3, sz2, sz3) =
      if swap' = 1 then (x_3, x_2, z_3, z_2)
      else (x_2, x_3, z_2, z_3)
    in
    let (nx2, nx3, nz2, nz3) = ladder_step u (sx2, sx3, sz2, sz3) 0 in
    ladder_loop u k (t - 1) nx2 nx3 nz2 nz3 k_t

(** Scalar multiplication on Curve25519 via the Montgomery ladder.
    Direct translation of the Haskell scalarMult.
    Given clamped scalar k and masked u-coordinate, returns the
    x-coordinate of [k]P as a field element. *)
val scalar_mult : k:nat -> u:felem -> felem
let scalar_mult (k : nat) (u : felem) : felem =
  let u_fe : felem = u % prime in
  let (x_2, x_3, z_2, z_3, swap_final) =
    ladder_loop u_fe k 254 1 u_fe 0 1 0
  in
  (* Final conditional swap *)
  let (xr, zr) =
    if swap_final = 1 then (x_3, z_3) else (x_2, z_2)
  in
  fmul xr (finv zr)

(** -------------------------------------------------------------------- **)
(** Top-level X25519 function                                             **)
(** -------------------------------------------------------------------- **)

(** The X25519 Diffie-Hellman function.
    x25519(k, u) computes scalar multiplication of u-coordinate by
    scalar k on Curve25519.

    Both k and u are 32-byte little-endian sequences (ByteStrings).
    Matches the Haskell x25519 function exactly:
      1. Clamp the scalar
      2. Decode the clamped scalar
      3. Decode the u-coordinate and mask bit 255
      4. Perform scalar multiplication
      5. Encode the result as 32 bytes, little-endian *)
val x25519 : scalar -> coordinate -> coordinate
let x25519 (sk : scalar) (uc : coordinate) : coordinate =
  let clamped = clamp_scalar sk in
  let k = decode_le clamped in
  let u_raw = decode_le uc in
  let u = u_raw % pow2 255 in       (* mask bit 255, per RFC 7748 *)
  (* u < 2^255.  We reduce mod p to get a felem; this is correct
     because scalar_mult only depends on u mod p.  The reduction
     is always well-typed: u % prime < prime by definition of %. *)
  let u_fe : felem = u % prime in
  encode_le (scalar_mult k u_fe)

(** Convenience: X25519 with the standard basepoint u = 9.
    public_key = x25519_base(private_key)
    Matches the Haskell: x25519 privateKey x25519Basepoint *)
val x25519_base : scalar -> coordinate
let x25519_base (sk : scalar) : coordinate =
  let bp : coordinate =
    Seq.append (Seq.create 1 9uy) (Seq.create 31 0uy)
  in
  assert (Seq.length (Seq.create 1 9uy) = 1);
  assert (Seq.length (Seq.create 31 0uy) = 31);
  x25519 sk bp

(** -------------------------------------------------------------------- **)
(** Structural properties                                                 **)
(** -------------------------------------------------------------------- **)

(** The output of x25519 is always exactly 32 bytes *)
val x25519_output_length : sk:scalar -> uc:coordinate
    -> Lemma (Seq.length (x25519 sk uc) = 32)
let x25519_output_length sk uc = ()

(** Scalar multiplication result is a valid field element *)
val scalar_mult_in_field : k:nat -> u:felem
    -> Lemma (scalar_mult k u < prime)
let scalar_mult_in_field k u = ()

(** All-zero sequences decode to 0 *)
val decode_le_zeros : n:nat -> Lemma (ensures decode_le (Seq.create n 0uy) == 0) (decreases n)
let rec decode_le_zeros n =
  if n = 0 then ()
  else begin
    let s = Seq.create n 0uy in
    Seq.lemma_eq_elim (Seq.tail s) (Seq.create (n - 1) 0uy);
    decode_le_zeros (n - 1)
  end

(** The basepoint encoding decodes to 9 *)
val basepoint_decode_lemma : unit
    -> Lemma (decode_le (Seq.append (Seq.create 1 9uy) (Seq.create 31 0uy)) == 9)
let basepoint_decode_lemma () =
  let s = Seq.append (Seq.create 1 9uy) (Seq.create 31 0uy) in
  assert (UInt8.v (Seq.index s 0) = 9);
  Seq.lemma_eq_elim (Seq.tail s) (Seq.create 31 0uy);
  decode_le_zeros 31;
  assert (decode_le s == UInt8.v (Seq.index s 0) + 256 * decode_le (Seq.tail s))

(** -------------------------------------------------------------------- **)
(** Clamping properties                                                   **)
(** -------------------------------------------------------------------- **)

(** Clamping produces a 32-byte output *)
val clamp_scalar_length : s:scalar
    -> Lemma (Seq.length (clamp_scalar s) = 32)
let clamp_scalar_length s =
  let b0  = Seq.index s 0 in
  let b31 = Seq.index s 31 in
  let b0'  = FStar.UInt8.logand b0 248uy in
  let b31' = FStar.UInt8.logor (FStar.UInt8.logand b31 127uy) 64uy in
  let mid = Seq.slice s 1 31 in
  assert (Seq.length mid = 30);
  assert (Seq.length (Seq.create 1 b0') = 1);
  assert (Seq.length (Seq.create 1 b31') = 1)

(** Clamping is idempotent: clamp(clamp(s)) = clamp(s) *)
val clamp_idempotent : s:scalar
    -> Lemma (clamp_scalar (clamp_scalar s) == clamp_scalar s)
#push-options "--z3rlimit 300"
let clamp_idempotent s =
  let b0  = Seq.index s 0 in
  let b31 = Seq.index s 31 in
  let mid = Seq.slice s 1 31 in
  (* First clamp *)
  let b0'  = FStar.UInt8.logand b0 248uy in
  let b31' = FStar.UInt8.logor (FStar.UInt8.logand b31 127uy) 64uy in
  let cs   = clamp_scalar s in
  assert (cs == Seq.append (Seq.create 1 b0') (Seq.append mid (Seq.create 1 b31')));
  (* Second clamp reads from cs *)
  let b0''  = FStar.UInt8.logand (Seq.index cs 0) 248uy in
  let b31'' = FStar.UInt8.logor (FStar.UInt8.logand (Seq.index cs 31) 127uy) 64uy in
  (* Key facts: Seq.index cs 0 = b0' and Seq.index cs 31 = b31' *)
  assert (Seq.index cs 0 == b0');
  assert (Seq.index cs 31 == b31');
  clamp_byte_facts b0;
  clamp_byte_facts b31;
  (* Byte 0 idempotency: (x & 248) & 248 = x & 248.
     UInt8.v b0' = UInt.logand (UInt8.v b0) 248.
     UInt8.v b0'' = UInt.logand (UInt8.v b0') 248
                  = UInt.logand (UInt.logand (UInt8.v b0) 248) 248.
     Z3 bitvector theory: (a & m) & m = a & m. *)
  assert (b0'' == b0');
  (* Byte 31 idempotency:
     b31' = (b31 & 127) | 64, so UInt8.v b31' < 128 and >= 64.
     b31'' = ((b31' & 127) | 64).
     Since UInt8.v b31' < 128: b31' & 127 = b31'.
     Since UInt8.v b31' >= 64: b31' | 64 = b31'.
     So b31'' = b31'. *)
  assert (b31'' == b31');
  (* Middle bytes unchanged: slice cs 1 31 = slice s 1 31 = mid *)
  assert (Seq.equal (Seq.slice cs 1 31) mid);
  (* The second clamp builds the same sequence *)
  let cs2 = clamp_scalar cs in
  assert (Seq.equal cs2 cs)
#pop-options

(** -------------------------------------------------------------------- **)
(** Montgomery ladder properties                                         **)
(** -------------------------------------------------------------------- **)

(** The ladder step preserves field membership (follows from felem types) *)
val ladder_step_in_field : u:felem -> st:ladder_state -> bit:nat{bit <= 1}
    -> Lemma (let (x2, x3, z2, z3) = ladder_step u st bit in
              x2 < prime /\ x3 < prime /\ z2 < prime /\ z3 < prime)
let ladder_step_in_field u st bit = ()

(** -------------------------------------------------------------------- **)
(** Helper lemmas for scalar_mult_zero proof                             **)
(** -------------------------------------------------------------------- **)

(** fmul with 0 on the left: 0 * a = 0 *)
val fmul_zero_left : a:felem -> Lemma (fmul 0 a == 0)
let fmul_zero_left a = assert (fmul 0 a == (0 * a) % prime)

(** finv 0 = 0.  pow_mod 0 n = 0 for all n > 0.
    When n is odd: fmul 0 (pow_mod (fsqr 0) (n/2)) = 0.
    When n is even and > 0: pow_mod (fsqr 0) (n/2) = pow_mod 0 (n/2).
    Either way the result is 0 by induction. *)
val pow_mod_zero : n:nat{n > 0}
    -> Lemma (ensures pow_mod 0 n == 0)
             (decreases n)
#push-options "--fuel 2 --ifuel 0 --z3rlimit 300"
let rec pow_mod_zero n =
  if n = 1 then begin
    assert (pow_mod 0 1 == fmul 0 (pow_mod (fsqr 0) 0));
    assert (pow_mod (fsqr 0) 0 == 1);
    fmul_zero_left 1
  end else if n % 2 = 1 then begin
    assert (pow_mod 0 n == fmul 0 (pow_mod (fsqr 0) (n / 2)));
    fmul_zero_left (pow_mod (fsqr 0) (n / 2))
  end else begin
    assert (fsqr 0 == 0);
    assert (pow_mod 0 n == pow_mod (fsqr 0) (n / 2));
    assert (pow_mod (fsqr 0) (n / 2) == pow_mod 0 (n / 2));
    pow_mod_zero (n / 2)
  end
#pop-options

val finv_zero : unit -> Lemma (finv 0 == 0)
let finv_zero () = pow_mod_zero (prime - 2)

(** get_bit 0 t = 0 for all t *)
val get_bit_zero : t:nat -> Lemma (get_bit 0 t == 0)
let get_bit_zero t = assert (0 / pow2 t == 0)

(** When z_2 = 0 and bit = 0, ladder_step preserves z_2 = 0.
    Proof: with bit=0, sx2=x_2, sz2=z_2=0, so a = fadd x_2 0 = x_2,
    b = fsub x_2 0 = x_2, aa = fsqr x_2 = bb, e = fsub aa bb = 0,
    and nz2 = fmul 0 (...) = 0. *)
val ladder_step_preserves_z2_zero : u:felem -> x_2:felem -> x_3:felem -> z_3:felem
    -> Lemma (let (_, _, nz2, _) = ladder_step u (x_2, x_3, 0, z_3) 0 in nz2 == 0)
#push-options "--fuel 1 --ifuel 0 --z3rlimit 300"
let ladder_step_preserves_z2_zero u x_2 x_3 z_3 =
  let a  = fadd x_2 0 in
  let aa = fsqr a in
  let b  = fsub x_2 0 in
  let bb = fsqr b in
  let e  = fsub aa bb in
  fsub_identity x_2;
  fadd_identity x_2;
  assert (a == x_2);
  assert (b == x_2);
  assert (aa == bb);
  fsub_self aa;
  assert (e == 0);
  fmul_zero_left (fadd bb (fmul a24 e))
#pop-options

(** The Montgomery ladder loop with k=0, z_2=0, swap=0 maintains z_2=0
    and swap=0 throughout.  By induction on t: get_bit 0 t = 0, so
    swap'=0 (no swap), the step sees z_2=0 and preserves it. *)
val ladder_loop_zero_k_z2 : u:felem -> t:int -> x_2:felem -> x_3:felem -> z_3:felem
    -> Lemma (ensures (let (_, _, z2_f, _, sw_f) = ladder_loop u 0 t x_2 x_3 0 z_3 0 in
                        z2_f == 0 /\ sw_f == 0))
             (decreases (if t < 0 then 0 else t + 1))
#push-options "--fuel 1 --ifuel 0 --z3rlimit 300"
let rec ladder_loop_zero_k_z2 u t x_2 x_3 z_3 =
  if t < 0 then ()
  else begin
    get_bit_zero t;
    (* swap=0, k_t=0, so swap'=0, no swap *)
    (* ladder_step called with (x_2, x_3, 0, z_3) 0 *)
    ladder_step_preserves_z2_zero u x_2 x_3 z_3;
    let (nx2, nx3, nz2, nz3) = ladder_step u (x_2, x_3, 0, z_3) 0 in
    assert (nz2 == 0);
    ladder_loop_zero_k_z2 u (t - 1) nx2 nx3 nz3
  end
#pop-options

(** -------------------------------------------------------------------- **)
(** scalar_mult_zero (PROVED)                                            **)
(** -------------------------------------------------------------------- **)

(** Multiplying by scalar 0 yields the point at infinity (u-coordinate 0).

    PROVED by showing the Montgomery ladder with k=0 maintains z_2=0
    as an invariant (all bits of k are zero, so no swap ever occurs
    and z_2=0 propagates through ladder_step).  The final result is
    fmul x_2 (finv 0) = fmul x_2 0 = 0.

    Proof chain:
    1. get_bit_zero: all bits of 0 are 0
    2. ladder_step_preserves_z2_zero: z_2=0 is invariant when bit=0
    3. ladder_loop_zero_k_z2: induction over the loop
    4. finv_zero: finv 0 = pow_mod 0 (p-2) = 0
    5. fmul_zero: x * 0 = 0 *)
val scalar_mult_zero : u:felem
    -> Lemma (scalar_mult 0 u == 0)
#push-options "--fuel 1 --ifuel 0 --z3rlimit 300"
let scalar_mult_zero u =
  let u_fe : felem = u % prime in
  assert (u_fe == u);
  ladder_loop_zero_k_z2 u_fe 254 1 u_fe 1;
  let (x_2, x_3, z_2, z_3, swap_final) = ladder_loop u_fe 0 254 1 u_fe 0 1 0 in
  assert (z_2 == 0);
  assert (swap_final == 0);
  finv_zero ();
  fmul_zero x_2
#pop-options

(** -------------------------------------------------------------------- **)
(** Helper lemmas for scalar_mult_one proof                              **)
(** -------------------------------------------------------------------- **)

(** get_bit 1 t = 0 for t >= 1, since 1 / 2^t = 0 when t >= 1. *)
val get_bit_one_high : t:nat{t >= 1} -> Lemma (get_bit 1 t == 0)
let get_bit_one_high t =
  FStar.Math.Lemmas.pow2_le_compat t 1;
  FStar.Math.Lemmas.small_div 1 (pow2 t)

(** get_bit 1 0 = 1 *)
val get_bit_one_zero : unit -> Lemma (get_bit 1 0 == 1)
let get_bit_one_zero () = assert_norm (get_bit 1 0 == 1)

(** pow_mod 1 n = 1 for all n: 1^n = 1. *)
val pow_mod_one : n:nat -> Lemma (ensures pow_mod 1 n == 1) (decreases n)
#push-options "--fuel 2 --ifuel 0 --z3rlimit 300"
let rec pow_mod_one n =
  if n = 0 then ()
  else begin
    assert (fsqr 1 == 1);
    if n % 2 = 1 then begin
      pow_mod_one (n / 2);
      fmul_identity 1
    end else
      pow_mod_one (n / 2)
  end
#pop-options

(** finv 1 = 1: the inverse of 1 is 1. *)
val finv_one : unit -> Lemma (finv 1 == 1)
let finv_one () = pow_mod_one (prime - 2)

(** When z_2=0 and x_2=1, ladder_step preserves x_2=1 (via nx2 = 1^4 = 1)
    and z_2=0.  Also, the new swap=0 (bit=0 passed to ladder_step). *)
val ladder_step_z2_zero_x2_one : u:felem -> x_3:felem -> z_3:felem
    -> Lemma (let (nx2, _, nz2, _) = ladder_step u (1, x_3, 0, z_3) 0 in
              nx2 == 1 /\ nz2 == 0)
#push-options "--fuel 1 --ifuel 0 --z3rlimit 300"
let ladder_step_z2_zero_x2_one u x_3 z_3 =
  fadd_identity 1;
  fsub_identity 1;
  fmul_identity 1;
  let a : felem = fadd 1 0 in
  let b : felem = fsub 1 0 in
  assert (a == 1);
  assert (b == 1);
  let aa = fsqr a in
  let bb = fsqr b in
  fmul_identity 1;
  assert (aa == 1);
  assert (bb == 1);
  fsub_self 1;
  let e = fsub aa bb in
  assert (e == 0);
  fmul_identity 1;
  assert (fmul aa bb == 1);
  fmul_zero_left (fadd bb (fmul a24 e))
#pop-options

(** The negation-squared identity: fsqr (fsub 0 a) == fsqr a.
    Proof: (-a)^2 = a^2 in any field.
    fsub 0 a = (p - a) % p.  For a < p, this is p - a.
    fsqr (p - a) = ((p-a)*(p-a)) % p = (p^2 - 2pa + a^2) % p = a^2 % p = fsqr a. *)
val fsqr_neg : a:felem -> Lemma (fsqr (fsub 0 a) == fsqr a)
#push-options "--fuel 0 --ifuel 0 --z3rlimit 300"
let fsqr_neg a =
  let neg_a = fsub 0 a in
  assert (neg_a == (0 - a + prime) % prime);
  assert (neg_a == (prime - a) % prime);
  if a = 0 then begin
    assert (neg_a == prime % prime);
    assert (neg_a == 0);
    assert (fsqr neg_a == fsqr 0);
    assert (fsqr 0 == fsqr a)
  end else begin
    assert (prime - a < prime);
    assert (prime - a >= 0);
    assert (neg_a == prime - a);
    assert (fsqr neg_a == ((prime - a) * (prime - a)) % prime);
    assert ((prime - a) * (prime - a) == prime * prime - 2 * prime * a + a * a);
    FStar.Math.Lemmas.lemma_mod_plus (a * a) (prime - 2 * a) prime;
    assert (fsqr a == (a * a) % prime)
  end
#pop-options

(** Cancellation: fadd (fsub x z) (fadd x z) == fadd x x.
    Proof: (x-z+p)%p + (x+z)%p ≡ x-z+x+z = 2x (mod p). *)
val fadd_fsub_fadd_cancel : x:felem -> z:felem
    -> Lemma (fadd (fsub x z) (fadd x z) == fadd x x)
#push-options "--fuel 0 --ifuel 0 --z3rlimit 300"
let fadd_fsub_fadd_cancel x z =
  let a = fsub x z in
  let b = fadd x z in
  (* a = (x - z + p) % p, b = (x + z) % p *)
  (* fadd a b = (a + b) % p *)
  (* We need: (a + b) % p == (x + x) % p *)
  FStar.Math.Lemmas.lemma_mod_plus_distr_l (x - z + prime) (fadd x z) prime;
  FStar.Math.Lemmas.lemma_mod_plus_distr_r (x - z + prime) (x + z) prime;
  assert ((x - z + prime) + (x + z) == 2 * x + prime);
  FStar.Math.Lemmas.lemma_mod_plus (2 * x) 1 prime;
  (* fadd x x = (x + x) % p = (2*x) % p *)
  assert (fadd x x == (x + x) % prime);
  assert (x + x == 2 * x)
#pop-options

(** Cancellation: fsub (fsub x z) (fadd x z) == fsub 0 (fadd z z).
    Proof: (x-z)-(x+z) = -2z ≡ p - 2z (mod p). *)
val fsub_fsub_fadd_cancel : x:felem -> z:felem
    -> Lemma (fsub (fsub x z) (fadd x z) == fsub 0 (fadd z z))
#push-options "--fuel 0 --ifuel 0 --z3rlimit 300"
let fsub_fsub_fadd_cancel x z =
  let a = fsub x z in  (* (x - z + p) % p *)
  let b = fadd x z in  (* (x + z) % p *)
  (* fsub a b = (a - b + p) % p *)
  (* Target: fsub 0 (fadd z z) = (0 - (z+z)%p + p) % p *)
  (* Both should equal (-2z + p) % p = (p - 2z) % p ... but over multiple modular reductions *)
  FStar.Math.Lemmas.lemma_mod_plus_distr_l (x - z + prime) (-(fadd x z)) prime;
  FStar.Math.Lemmas.lemma_mod_sub_distr (x - z + prime) (x + z) prime;
  assert ((x - z + prime) - (x + z) == prime - 2 * z);
  (* So fsub a b = (prime - 2*z + prime) % prime ... no *)
  (* Actually fsub a b = (a - b + prime) % prime *)
  (* (a - b + prime) ≡ (x - z + prime) - (x + z) + prime = 2*prime - 2*z (mod prime) *)
  FStar.Math.Lemmas.modulo_lemma (fsub a b) prime;
  (* Now fsub 0 (fadd z z) *)
  let zz = fadd z z in
  assert (zz == (z + z) % prime);
  assert (fsub 0 zz == (0 - zz + prime) % prime);
  assert (fsub a b == (a - b + prime) % prime);
  (* We need these to be equal *)
  (* a - b + prime ≡ (x-z+p) - (x+z) + p = 2p - 2z (mod p) *)
  (* 0 - zz + prime ≡ p - (2z % p) (mod p) *)
  (* Both ≡ -2z (mod p) *)
  FStar.Math.Lemmas.lemma_mod_plus_distr_l (0 - (z + z)) prime prime;
  FStar.Math.Lemmas.lemma_mod_sub_distr 0 (z + z) prime;
  FStar.Math.Lemmas.lemma_mod_sub_distr (x - z + prime + prime) (x + z) prime;
  FStar.Math.Lemmas.lemma_mod_plus_distr_l (x - z + prime + prime - (x + z)) 0 prime;
  assert (x - z + prime + prime - (x + z) == 2 * prime - 2 * z);
  FStar.Math.Lemmas.lemma_mod_plus (-(2 * z)) 2 prime
#pop-options

(** The ratio invariant for the zero-bit phase of the Montgomery ladder.

    When x_2=1, z_2=0, and fmul x_3 (finv z_3) == u, one ladder step
    produces nx3, nz3 such that fmul nx3 (finv nz3) == u.

    Key algebra: nx3 = fsqr(2*x_3), nz3 = u * fsqr(2*z_3),
    so nx3/nz3 = 4*x_3^2 / (u * 4*z_3^2) = (x_3/z_3)^2 / u = u^2/u = u. *)
(** Small facts used by the proof below, each a short query of its own. *)
val fmul_swap3 : a:felem -> b:felem -> c:felem
  -> Lemma (fmul a (fmul b c) == fmul b (fmul a c))
let fmul_swap3 a b c =
  fmul_assoc a b c;
  fmul_comm a b;
  fmul_assoc b a c

val fmul_pos : a:felem{a > 0} -> b:felem{b > 0} -> Lemma (fmul a b > 0)
#push-options "--fuel 1 --ifuel 0 --z3rlimit 300"
let fmul_pos a b =
  (* a has an inverse: if a * b were 0 then b = (a^-1 * a) * b = a^-1 * (a * b) = 0.
     (Euclid's lemma with the 255-bit literal did not finish in Z3.) *)
  fmul_inverse a;
  fmul_comm a (finv a);
  fmul_assoc (finv a) a b;
  fmul_comm 1 b;
  fmul_identity b;
  fmul_zero (finv a)
#pop-options

val fadd_self_pos : z:felem{z > 0} -> Lemma (fadd z z > 0)
let fadd_self_pos z =
  assert_norm (prime % 2 = 1);
  if z + z < prime then FStar.Math.Lemmas.small_mod (z + z) prime
  else FStar.Math.Lemmas.modulo_lemma (z + z - prime) prime

val ladder_step_ratio_inv :
    u:felem{u > 0} -> x_3:felem -> z_3:felem{z_3 > 0}
    -> Lemma (requires fmul x_3 (finv z_3) == u)
             (ensures (let (_, nx3, _, nz3) = ladder_step u (1, x_3, 0, z_3) 0 in
                       fmul nx3 (finv nz3) == u /\ nz3 > 0))
#push-options "--fuel 1 --ifuel 0 --z3rlimit 300"
let ladder_step_ratio_inv u x_3 z_3 =
  (* Expand the step with x_2 = 1, z_2 = 0 *)
  fadd_identity 1;
  fsub_identity 1;
  fmul_identity 1;
  let c = fadd x_3 z_3 in
  let d = fsub x_3 z_3 in
  fmul_identity d;
  fmul_identity c;
  let s = fadd d c in
  let df = fsub d c in
  fadd_fsub_fadd_cancel x_3 z_3;
  fsub_fsub_fadd_cancel x_3 z_3;
  let zz = fadd z_3 z_3 in
  fsqr_neg zz;
  let nx3 = fsqr s in
  let nz3 = fmul u (fsqr df) in
  assert (s == fadd x_3 x_3);
  assert (df == fsub 0 zz);
  assert (fsqr df == fsqr zz);
  assert (nz3 == fmul u (fmul zz zz));
  (* x_3 == fmul u z_3, from fmul x_3 (finv z_3) == u *)
  fmul_inverse z_3;
  fmul_assoc x_3 (finv z_3) z_3;
  fmul_comm (finv z_3) z_3;
  fmul_identity x_3;
  assert (x_3 == fmul u z_3);
  (* fadd x_3 x_3 == fmul u zz *)
  fmul_distrib u z_3 z_3;
  assert (fadd x_3 x_3 == fmul u zz);
  (* nx3 == fmul u nz3 *)
  assert (nx3 == fmul (fmul u zz) (fmul u zz));
  fmul_assoc u zz (fmul u zz);
  fmul_swap3 zz u zz;
  assert (nx3 == fmul u nz3);
  (* nz3 > 0 *)
  fadd_self_pos z_3;
  fmul_pos zz zz;
  fmul_pos u (fmul zz zz);
  assert (nz3 > 0);
  (* fmul nx3 (finv nz3) == u *)
  fmul_assoc u nz3 (finv nz3);
  fmul_inverse nz3;
  fmul_identity u
#pop-options

(** Cancellation: fsub (fadd x z) (fsub x z) == fadd z z.
    Proof: (x+z) - (x-z) = 2z (mod p). *)
val fsub_fadd_fsub_cancel : x:felem -> z:felem
    -> Lemma (fsub (fadd x z) (fsub x z) == fadd z z)
#push-options "--fuel 0 --ifuel 0 --z3rlimit 300"
let fsub_fadd_fsub_cancel x z =
  let a = fadd x z in
  let b = fsub x z in
  FStar.Math.Lemmas.lemma_mod_plus_distr_l (x + z) (-(fsub x z)) prime;
  FStar.Math.Lemmas.lemma_mod_sub_distr (x + z) (x - z + prime) prime;
  assert ((x + z) - (x - z + prime) == 2 * z - prime);
  FStar.Math.Lemmas.lemma_mod_plus_distr_l (x + z + prime) (-(fsub x z)) prime;
  FStar.Math.Lemmas.lemma_mod_sub_distr (x + z + prime) (x - z + prime) prime;
  assert ((x + z + prime) - (x - z + prime) == 2 * z);
  FStar.Math.Lemmas.lemma_mod_plus (2 * z) 1 prime;
  assert (fadd z z == (z + z) % prime);
  assert (z + z == 2 * z)
#pop-options

(** The algebraic core: given fmul x (finv z) == u with z > 0, u > 0,
    then fmul (fsqr (fadd x x)) (finv (fmul u (fsqr (fadd z z)))) == u.
    This captures the ratio preservation: (2x)^2 / (u * (2z)^2) = x^2/(u*z^2) = u.
    Factored out so it can be reused for both the zero-bit phase and the final step. *)
val ratio_preservation :
    u:felem{u > 0} -> x:felem -> z:felem{z > 0}
    -> Lemma (requires fmul x (finv z) == u)
             (ensures (let xx = fadd x x in
                       let zz = fadd z z in
                       let nx = fsqr xx in
                       let nz = fmul u (fsqr zz) in
                       fmul nx (finv nz) == u /\ nz > 0))
#push-options "--fuel 1 --ifuel 0 --z3rlimit 300"
let ratio_preservation u x z =
  let zz = fadd z z in
  (* x == fmul u z, from fmul x (finv z) == u *)
  fmul_inverse z;
  fmul_assoc x (finv z) z;
  fmul_comm (finv z) z;
  fmul_identity x;
  assert (x == fmul u z);
  (* fadd x x == fmul u zz *)
  fmul_distrib u z z;
  assert (fadd x x == fmul u zz);
  let nx = fsqr (fadd x x) in
  let nz = fmul u (fsqr zz) in
  assert (nx == fmul (fmul u zz) (fmul u zz));
  assert (nz == fmul u (fmul zz zz));
  (* nx == fmul u nz *)
  fmul_assoc u zz (fmul u zz);
  fmul_swap3 zz u zz;
  assert (nx == fmul u nz);
  (* nz > 0 *)
  fadd_self_pos z;
  fmul_pos zz zz;
  fmul_pos u (fmul zz zz);
  assert (nz > 0);
  (* fmul nx (finv nz) == u *)
  fmul_assoc u nz (finv nz);
  fmul_inverse nz;
  fmul_identity u
#pop-options

(** The last iteration for k = 1: the swapped state (nx, 1, nz, 0) is stepped once, and the
    x_3 lane keeps the ratio u.  A lemma of its own, so that its queries do not carry the
    unfolding of ladder_loop. *)
val ladder_final_step : u:felem{u > 0} -> nx:felem -> nz:felem{nz > 0}
    -> Lemma (requires fmul nx (finv nz) == u)
             (ensures (let (_, x, _, z) = ladder_step u (nx, 1, nz, 0) 0 in
                       z > 0 /\ fmul x (finv z) == u))
#push-options "--fuel 0 --ifuel 0 --z3rlimit 300"
let ladder_final_step u nx nz =
  fadd_identity 1;
  fsub_identity 1;
  let a = fadd nx nz in
  let b = fsub nx nz in
  fmul_identity a;
  fmul_comm 1 a;
  fmul_identity b;
  fmul_comm 1 b;
  fadd_comm a b;
  fadd_fsub_fadd_cancel nx nz;
  fsub_fadd_fsub_cancel nx nz;
  assert (fadd a b == fadd nx nx);
  assert (fsub a b == fadd nz nz);
  ratio_preservation u nx nz
#pop-options

(** The combined loop invariant for k=1: the full loop (including the
    bit-0 step) preserves fmul x_3 (finv z_3) == u and returns swap=1.
    During bits t..1 (all zero), x_2=1, z_2=0, swap=0 are maintained.
    At bit 0 (which is 1), a swap occurs and the ratio is preserved
    through the final step by the same algebraic identity. *)
val ladder_loop_one_k_inv :
    u:felem{u > 0} -> t:int{t >= 1} -> x_3:felem -> z_3:felem{z_3 > 0}
    -> Lemma (requires fmul x_3 (finv z_3) == u)
             (ensures (let (_, x3f, _, z3f, swf) =
                         ladder_loop u 1 t 1 x_3 0 z_3 0 in
                       swf == 1 /\ z3f > 0 /\ fmul x3f (finv z3f) == u))
             (decreases (if t < 1 then 0 else t))
(* The induction needs only the statements of the step lemmas, not the field arithmetic:
   with the definitions of ladder_step and of the operations in scope Z3 did not finish. *)
#push-options "--fuel 3 --ifuel 1 --z3rlimit 300 --using_facts_from '* -Spec.X25519.fadd
  -Spec.X25519.fsub -Spec.X25519.fmul -Spec.X25519.fsqr -Spec.X25519.finv'"
let rec ladder_loop_one_k_inv u t x_3 z_3 =
  if t = 1 then begin
    (* t=1: k_t = get_bit 1 1 = 0, swap=0, swap'=0, no swap *)
    get_bit_one_high 1;
    ladder_step_z2_zero_x2_one u x_3 z_3;
    ladder_step_ratio_inv u x_3 z_3;
    let (nx2, nx3, nz2, nz3) = ladder_step u (1, x_3, 0, z_3) 0 in
    assert (nx2 == 1 /\ nz2 == 0);
    assert (nz3 > 0);
    assert (fmul nx3 (finv nz3) == u);
    (* t=0: k_t = get_bit 1 0 = 1, the states are swapped; see ladder_final_step *)
    get_bit_one_zero ();
    ladder_final_step u nx3 nz3
  end else begin
    (* t > 1: k_t = get_bit 1 t = 0, swap=0, swap'=0, no swap *)
    get_bit_one_high t;
    ladder_step_z2_zero_x2_one u x_3 z_3;
    ladder_step_ratio_inv u x_3 z_3;
    let (nx2, nx3, nz2, nz3) = ladder_step u (1, x_3, 0, z_3) 0 in
    assert (nx2 == 1 /\ nz2 == 0 /\ nz3 > 0);
    assert (fmul nx3 (finv nz3) == u);
    ladder_loop_one_k_inv u (t - 1) nx3 nz3
  end
#pop-options

(** -------------------------------------------------------------------- **)
(** scalar_mult_one (PROVED)                                             **)
(** -------------------------------------------------------------------- **)

(** Multiplying by scalar 1 yields the original point.

    PROVED by showing:
    1. For k=1, bits 254..1 are all 0 (get_bit_one_high)
    2. Throughout those iterations, x_2=1, z_2=0, swap=0 are maintained,
       and the projective ratio x_3/z_3 = u is preserved at each step
       (ladder_step_ratio_inv)
    3. At bit 0 (which is 1), a final swap and ladder step occurs, but
       the same algebraic identity shows x_3/z_3 = u still holds
    4. With swap_final=1, scalar_mult returns fmul x_3 (finv z_3) = u

    The key algebraic identity: when z_2=0 and x_2=1, the ladder step
    produces nx3 = (2*x_3)^2 and nz3 = u*(2*z_3)^2, so
    nx3/nz3 = 4*x_3^2/(4*u*z_3^2) = (x_3/z_3)^2/u = u^2/u = u.

    Proof chain:
    1. get_bit_one_high + get_bit_one_zero: bit structure of k=1
    2. ladder_step_z2_zero_x2_one: x_2=1, z_2=0 preservation
    3. ladder_step_ratio_inv: projective ratio u = x_3/z_3 invariant
    4. ladder_loop_one_k_inv: induction over the full loop
    5. fmul_identity: final fmul x_3 (finv z_3) = u *)
val scalar_mult_one : u:felem{u > 0}
    -> Lemma (scalar_mult 1 u == u)
#push-options "--fuel 1 --ifuel 0 --z3rlimit 20000"
let scalar_mult_one u =
  let u_fe : felem = u % prime in
  assert (u_fe == u);
  (* Initial state: (1, u, 0, 1), swap=0 *)
  (* finv 1 = 1, so fmul u (finv 1) = fmul u 1 = u *)
  finv_one ();
  fmul_identity u;
  assert (fmul u (finv 1) == u);
  (* Apply the loop invariant *)
  ladder_loop_one_k_inv u 254 u 1;
  let (x2f, x3f, z2f, z3f, swf) = ladder_loop u 1 254 1 u 0 1 0 in
  assert (swf == 1);
  assert (fmul x3f (finv z3f) == u);
  (* scalar_mult takes (x_3, z_3) since swap_final=1 *)
  assert (scalar_mult 1 u == fmul x3f (finv z3f))
#pop-options

(** -------------------------------------------------------------------- **)
(** KAT Test Vectors (RFC 7748 Section 6.1)                              **)
(** -------------------------------------------------------------------- **)

(** Helper: create a byte sequence from a list of byte values *)
let of_byte_list (l : list UInt8.t) : (s:seq UInt8.t{Seq.length s = List.Tot.length l}) =
  Seq.seq_of_list l

(** RFC 7748 Section 5.2 -- first X25519 test vector

    Input scalar:
      a546e36bf0527c9d3b16154b82465edd62144c0ac1fc5a18506a2244ba449ac4

    Input u-coordinate:
      e6db6867583030db3594c1a424b15f7c726624ec26b3353b10a903a6d0ab1c4c

    Output u-coordinate:
      c3da55379de9c6908e94ea4df28d084f32eccf03491c71f754b4075577a28552 *)
let kat1_scalar : scalar =
  let l = [
    0xa5uy; 0x46uy; 0xe3uy; 0x6buy; 0xf0uy; 0x52uy; 0x7cuy; 0x9duy;
    0x3buy; 0x16uy; 0x15uy; 0x4buy; 0x82uy; 0x46uy; 0x5euy; 0xdduy;
    0x62uy; 0x14uy; 0x4cuy; 0x0auy; 0xc1uy; 0xfcuy; 0x5auy; 0x18uy;
    0x50uy; 0x6auy; 0x22uy; 0x44uy; 0xbauy; 0x44uy; 0x9auy; 0xc4uy
  ] in
  assert_norm (List.Tot.length l = 32);
  of_byte_list l

let kat1_u_coordinate : coordinate =
  let l = [
    0xe6uy; 0xdbuy; 0x68uy; 0x67uy; 0x58uy; 0x30uy; 0x30uy; 0xdbuy;
    0x35uy; 0x94uy; 0xc1uy; 0xa4uy; 0x24uy; 0xb1uy; 0x5fuy; 0x7cuy;
    0x72uy; 0x66uy; 0x24uy; 0xecuy; 0x26uy; 0xb3uy; 0x35uy; 0x3buy;
    0x10uy; 0xa9uy; 0x03uy; 0xa6uy; 0xd0uy; 0xabuy; 0x1cuy; 0x4cuy
  ] in
  assert_norm (List.Tot.length l = 32);
  of_byte_list l

let kat1_expected : coordinate =
  let l = [
    0xc3uy; 0xdauy; 0x55uy; 0x37uy; 0x9duy; 0xe9uy; 0xc6uy; 0x90uy;
    0x8euy; 0x94uy; 0xeauy; 0x4duy; 0xf2uy; 0x8duy; 0x08uy; 0x4fuy;
    0x32uy; 0xecuy; 0xcfuy; 0x03uy; 0x49uy; 0x1cuy; 0x71uy; 0xf7uy;
    0x54uy; 0xb4uy; 0x07uy; 0x55uy; 0x77uy; 0xa2uy; 0x85uy; 0x52uy
  ] in
  assert_norm (List.Tot.length l = 32);
  of_byte_list l

(** KAT 1: RFC 7748 Section 5.2, first vector *)
val x25519_kat1 : unit
    -> Lemma (x25519 kat1_scalar kat1_u_coordinate == kat1_expected)
#push-options "--z3rlimit 80000 --fuel 0 --ifuel 0"
let x25519_kat1 () =
  assert_norm (x25519 kat1_scalar kat1_u_coordinate == kat1_expected)
#pop-options

(** RFC 7748 Section 5.2 -- second X25519 test vector

    Input scalar:
      4b66e9d4d1b4673c5ad22691957d6af5c11b6421e0ea01d42ca4169e7918ba0d

    Input u-coordinate:
      e5210f12786811d3f4b7959d0538ae2c31dbe7106fc03c3efc4cd549c715a413

    Output:
      95cbde9476e8907d7aade45cb4b873f88b595a68799fa152e6f8f7647aac7957 *)
let kat2_scalar : scalar =
  let l = [
    0x4buy; 0x66uy; 0xe9uy; 0xd4uy; 0xd1uy; 0xb4uy; 0x67uy; 0x3cuy;
    0x5auy; 0xd2uy; 0x26uy; 0x91uy; 0x95uy; 0x7duy; 0x6auy; 0xf5uy;
    0xc1uy; 0x1buy; 0x64uy; 0x21uy; 0xe0uy; 0xeauy; 0x01uy; 0xd4uy;
    0x2cuy; 0xa4uy; 0x16uy; 0x9euy; 0x79uy; 0x18uy; 0xbauy; 0x0duy
  ] in
  assert_norm (List.Tot.length l = 32);
  of_byte_list l

let kat2_u_coordinate : coordinate =
  let l = [
    0xe5uy; 0x21uy; 0x0fuy; 0x12uy; 0x78uy; 0x68uy; 0x11uy; 0xd3uy;
    0xf4uy; 0xb7uy; 0x95uy; 0x9duy; 0x05uy; 0x38uy; 0xaeuy; 0x2cuy;
    0x31uy; 0xdbuy; 0xe7uy; 0x10uy; 0x6fuy; 0xc0uy; 0x3cuy; 0x3euy;
    0xfcuy; 0x4cuy; 0xd5uy; 0x49uy; 0xc7uy; 0x15uy; 0xa4uy; 0x13uy
  ] in
  assert_norm (List.Tot.length l = 32);
  of_byte_list l

let kat2_expected : coordinate =
  let l = [
    0x95uy; 0xcbuy; 0xdeuy; 0x94uy; 0x76uy; 0xe8uy; 0x90uy; 0x7duy;
    0x7auy; 0xaduy; 0xe4uy; 0x5cuy; 0xb4uy; 0xb8uy; 0x73uy; 0xf8uy;
    0x8buy; 0x59uy; 0x5auy; 0x68uy; 0x79uy; 0x9fuy; 0xa1uy; 0x52uy;
    0xe6uy; 0xf8uy; 0xf7uy; 0x64uy; 0x7auy; 0xacuy; 0x79uy; 0x57uy
  ] in
  assert_norm (List.Tot.length l = 32);
  of_byte_list l

(** KAT 2: RFC 7748 Section 5.2, second vector *)
val x25519_kat2 : unit
    -> Lemma (x25519 kat2_scalar kat2_u_coordinate == kat2_expected)
#push-options "--z3rlimit 80000 --fuel 0 --ifuel 0"
let x25519_kat2 () =
  assert_norm (x25519 kat2_scalar kat2_u_coordinate == kat2_expected)
#pop-options

(** -------------------------------------------------------------------- **)
(** RFC 7748 Section 6.1 -- ECDH agreement test                          **)
(** -------------------------------------------------------------------- **)

(** RFC 7748 Section 6.1: both private keys, each party's public key and the
    shared secret (bytes of test/vectors/rfc/x25519-rfc7748.json) *)
let alice_sk : scalar =
  let l = [
    0x77uy; 0x07uy; 0x6duy; 0x0auy; 0x73uy; 0x18uy; 0xa5uy; 0x7duy;
    0x3cuy; 0x16uy; 0xc1uy; 0x72uy; 0x51uy; 0xb2uy; 0x66uy; 0x45uy;
    0xdfuy; 0x4cuy; 0x2fuy; 0x87uy; 0xebuy; 0xc0uy; 0x99uy; 0x2auy;
    0xb1uy; 0x77uy; 0xfbuy; 0xa5uy; 0x1duy; 0xb9uy; 0x2cuy; 0x2auy
  ] in
  assert_norm (List.Tot.length l = 32);
  of_byte_list l

let bob_sk : scalar =
  let l = [
    0x5duy; 0xabuy; 0x08uy; 0x7euy; 0x62uy; 0x4auy; 0x8auy; 0x4buy;
    0x79uy; 0xe1uy; 0x7fuy; 0x8buy; 0x83uy; 0x80uy; 0x0euy; 0xe6uy;
    0x6fuy; 0x3buy; 0xb1uy; 0x29uy; 0x26uy; 0x18uy; 0xb6uy; 0xfduy;
    0x1cuy; 0x2fuy; 0x8buy; 0x27uy; 0xffuy; 0x88uy; 0xe0uy; 0xebuy
  ] in
  assert_norm (List.Tot.length l = 32);
  of_byte_list l

let alice_pk : coordinate =
  let l = [
    0x85uy; 0x20uy; 0xf0uy; 0x09uy; 0x89uy; 0x30uy; 0xa7uy; 0x54uy;
    0x74uy; 0x8buy; 0x7duy; 0xdcuy; 0xb4uy; 0x3euy; 0xf7uy; 0x5auy;
    0x0duy; 0xbfuy; 0x3auy; 0x0duy; 0x26uy; 0x38uy; 0x1auy; 0xf4uy;
    0xebuy; 0xa4uy; 0xa9uy; 0x8euy; 0xaauy; 0x9buy; 0x4euy; 0x6auy
  ] in
  assert_norm (List.Tot.length l = 32);
  of_byte_list l

let bob_pk : coordinate =
  let l = [
    0xdeuy; 0x9euy; 0xdbuy; 0x7duy; 0x7buy; 0x7duy; 0xc1uy; 0xb4uy;
    0xd3uy; 0x5buy; 0x61uy; 0xc2uy; 0xecuy; 0xe4uy; 0x35uy; 0x37uy;
    0x3fuy; 0x83uy; 0x43uy; 0xc8uy; 0x5buy; 0x78uy; 0x67uy; 0x4duy;
    0xaduy; 0xfcuy; 0x7euy; 0x14uy; 0x6fuy; 0x88uy; 0x2buy; 0x4fuy
  ] in
  assert_norm (List.Tot.length l = 32);
  of_byte_list l

let kat_shared_secret : coordinate =
  let l = [
    0x4auy; 0x5duy; 0x9duy; 0x5buy; 0xa4uy; 0xceuy; 0x2duy; 0xe1uy;
    0x72uy; 0x8euy; 0x3buy; 0xf4uy; 0x80uy; 0x35uy; 0x0fuy; 0x25uy;
    0xe0uy; 0x7euy; 0x21uy; 0xc9uy; 0x47uy; 0xd1uy; 0x9euy; 0x33uy;
    0x76uy; 0xf0uy; 0x9buy; 0x3cuy; 0x1euy; 0x16uy; 0x17uy; 0x42uy
  ] in
  assert_norm (List.Tot.length l = 32);
  of_byte_list l

(** KAT: Alice and Bob derive the same shared secret.
    x25519(alice_sk, bob_pk) == x25519(bob_sk, alice_pk) == kat_shared_secret *)
val x25519_kat_shared_secret_alice : unit
    -> Lemma (x25519 alice_sk bob_pk == kat_shared_secret)
#push-options "--z3rlimit 80000 --fuel 0 --ifuel 0"
let x25519_kat_shared_secret_alice () =
  assert_norm (x25519 alice_sk bob_pk == kat_shared_secret)
#pop-options

val x25519_kat_shared_secret_bob : unit
    -> Lemma (x25519 bob_sk alice_pk == kat_shared_secret)
#push-options "--z3rlimit 80000 --fuel 0 --ifuel 0"
let x25519_kat_shared_secret_bob () =
  assert_norm (x25519 bob_sk alice_pk == kat_shared_secret)
#pop-options

(** -------------------------------------------------------------------- **)
(** Diffie-Hellman commutativity                                         **)
(** -------------------------------------------------------------------- **)

(** DH commutativity: x25519(a, x25519(b, G)) = x25519(b, x25519(a, G))
    This is the fundamental property that makes ECDH work.
    Both parties derive the same shared secret regardless of order.

    Proof sketch: On Curve25519, scalar multiplication is a group
    homomorphism.  For scalars a, b and generator G:
      [a]([b]G) = [a*b]G = [b*a]G = [b]([a]G)
    The commutativity of integer multiplication over the scalar field
    (integers mod the group order l) yields the result.

    This is the most critical security property of the ECDH protocol. *)
(* ASSUME JUSTIFICATION: dh_commutativity
   Category: Algebraic property
   Reference: RFC 7748 Section 6.1; Bernstein, "Curve25519: new Diffie-Hellman speed records" (2006)
   Status: Standard algebraic property of Curve25519, not provable in F*.
   DH commutativity follows from scalar multiplication being a group homomorphism:
   [a]([b]G) = [ab]G = [ba]G = [b]([a]G). Requires the Montgomery curve group law. *)
assume val dh_commutativity : a:scalar -> b:scalar
    -> Lemma (
      let g : coordinate = Seq.append (Seq.create 1 9uy) (Seq.create 31 0uy) in
      x25519 a (x25519 b g) == x25519 b (x25519 a g))

(** Generalized DH commutativity for any base point, not just G=9.
    For any point P on the curve:
      x25519(a, x25519(b, P)) = x25519(b, x25519(a, P))

    Note: This holds when P is a point on Curve25519 (not a point of
    small order that would be annihilated by clamping). *)
(* ASSUME JUSTIFICATION: dh_commutativity_general
   Category: Algebraic property
   Reference: RFC 7748 Section 6.1; Bernstein, "Curve25519: new Diffie-Hellman speed records" (2006)
   Status: Standard algebraic property of Curve25519, not provable in F*.
   Generalized DH commutativity for arbitrary base points P on Curve25519:
   [a]([b]P) = [ab]P = [ba]P = [b]([a]P), excluding small-order points. *)
assume val dh_commutativity_general : a:scalar -> b:scalar -> p:coordinate
    -> Lemma (x25519 a (x25519 b p) == x25519 b (x25519 a p))

(** -------------------------------------------------------------------- **)
(** Low-order point rejection                                             **)
(** -------------------------------------------------------------------- **)

(** The all-zero u-coordinate represents the point at infinity.
    x25519 with the all-zero u-coordinate should produce all zeros.
    This is important for implementations to check to avoid
    small-subgroup attacks. *)
let zero_coordinate : coordinate =
  Seq.create 32 0uy

(** -------------------------------------------------------------------- **)
(** Helper lemmas for x25519_zero_u proof                               **)
(** -------------------------------------------------------------------- **)

(** When u=0, both sz2=0, sz3=0, ladder_step produces nz2=0, nx3=0, nz3=0.
    This holds regardless of the values of sx2 and sx3, because:
    - With sz2=0: a = sx2, b = sx2, so aa = bb, e = 0, nz2 = fmul 0 (...) = 0
    - With sz3=0: c = sx3, d = sx3, da = fmul sx3 sx2, cb = fmul sx3 sx2
      so da == cb, s = fadd da da = ..., BUT df = fsub da cb = 0
      nx3 = fsqr s (could be nonzero), nz3 = fmul 0 (fsqr 0) = 0
    Actually: when sz2=0 AND sz3=0:
    - c = fadd sx3 0 = sx3, d = fsub sx3 0 = sx3
    - da = fmul sx3 sx2, cb = fmul sx3 sx2, so da == cb
    - df = fsub da cb = 0, so nz3 = fmul 0 (fsqr 0) = 0
    - s = fadd da da, nx3 = fsqr s (could be nonzero)
    But we also have a = fadd sx2 0 = sx2, b = fsub sx2 0 = sx2
    - aa = bb, e = 0, nz2 = 0, nx2 = fmul aa bb
    So the invariant is: nz2 = 0, nz3 = 0.
    For nx3: da = fmul sx3 sx2, cb = fmul sx3 sx2, s = fadd da cb.
    Since da == cb, df = 0, but nx3 = fsqr s which is not necessarily 0.

    However we need a STRONGER invariant: x_3 = 0 as well.
    When sx3 = 0 (and sz2=0, sz3=0):
    - c = 0, d = 0, da = 0, cb = 0, s = 0, df = 0
    - nx3 = fsqr 0 = 0, nz3 = fmul 0 0 = 0 *)

(** When u=0 and the swapped state has both z-coordinates zero AND sx3=0,
    ladder_step preserves x_3=0, z_2=0, z_3=0. *)
val ladder_step_u_zero_z_zero_no_swap : x_2:felem
    -> Lemma (let (nx2, nx3, nz2, nz3) = ladder_step 0 (x_2, 0, 0, 0) 0 in
              nx3 == 0 /\ nz2 == 0 /\ nz3 == 0)
#push-options "--fuel 1 --ifuel 0 --z3rlimit 300"
let ladder_step_u_zero_z_zero_no_swap x_2 =
  (* bit=0 so no swap inside ladder_step: sx2=x_2, sx3=0, sz2=0, sz3=0 *)
  let a  = fadd x_2 0 in
  let b  = fsub x_2 0 in
  fadd_identity x_2;
  fsub_identity x_2;
  assert (a == x_2);
  assert (b == x_2);
  let aa = fsqr a in
  let bb = fsqr b in
  assert (aa == bb);
  fsub_self aa;
  let e = fsub aa bb in
  assert (e == 0);
  fmul_zero_left (fadd bb (fmul a24 e));
  (* nz2 = 0 *)
  (* sx3=0, sz3=0: c=0, d=0 *)
  let c = fadd 0 0 in
  let d = fsub 0 0 in
  fadd_identity 0;
  fsub_self 0;
  assert (c == 0);
  assert (d == 0);
  fmul_zero_left a;
  fmul_zero_left b;
  let da = fmul d a in
  let cb = fmul c b in
  assert (da == 0);
  assert (cb == 0);
  fadd_identity 0;
  fsub_self 0;
  let s = fadd da cb in
  let df = fsub da cb in
  assert (s == 0);
  assert (df == 0);
  assert (fsqr 0 == 0);
  fmul_zero_left (fsqr df)
  (* nx3 = fsqr 0 = 0, nz3 = fmul 0 (fsqr 0) = 0 *)
#pop-options

(** When u=0 and the swapped state has sx2=0, sz2=0, sz3=0 (from a swap),
    ladder_step produces nx3=0, nz2=0, nz3=0. *)
val ladder_step_u_zero_z_zero_swapped : x_3:felem
    -> Lemma (let (nx2, nx3, nz2, nz3) = ladder_step 0 (0, x_3, 0, 0) 0 in
              nx3 == 0 /\ nz2 == 0 /\ nz3 == 0)
#push-options "--fuel 1 --ifuel 0 --z3rlimit 300"
let ladder_step_u_zero_z_zero_swapped x_3 =
  (* bit=0: sx2=0, sx3=x_3, sz2=0, sz3=0 *)
  let a  = fadd 0 0 in
  let b  = fsub 0 0 in
  fadd_identity 0;
  fsub_self 0;
  assert (a == 0);
  assert (b == 0);
  let aa = fsqr 0 in
  let bb = fsqr 0 in
  assert (aa == 0);
  assert (bb == 0);
  fsub_self 0;
  let e = fsub aa bb in
  assert (e == 0);
  fmul_zero (0);
  (* nx2 = fmul 0 0 = 0, nz2 = fmul 0 (...) = 0 *)
  fmul_zero_left (fadd bb (fmul a24 e));
  (* For x_3, z_3=0 side: *)
  let c = fadd x_3 0 in
  let d = fsub x_3 0 in
  fadd_identity x_3;
  fsub_identity x_3;
  assert (c == x_3);
  assert (d == x_3);
  fmul_zero x_3;
  let da = fmul d a in
  let cb = fmul c b in
  assert (da == 0);
  assert (cb == 0);
  fadd_identity 0;
  fsub_self 0;
  let s = fadd da cb in
  let df = fsub da cb in
  assert (s == 0);
  assert (df == 0);
  assert (fsqr 0 == 0);
  fmul_zero_left (fsqr df)
  (* nx3 = 0, nz3 = 0 *)
#pop-options

(** The first step of the ladder with u=0 from initial state (1, 0, 0, 1)
    produces x_3=0, z_2=0, z_3=0, regardless of the swap bit.

    Case 1 (no swap): sz2=0 already, so a=1, b=1, aa=bb=1, e=0, nz2=0.
      c = fadd 0 1 = 1, d = fsub 0 1 = p-1, da = p-1, cb = 1,
      s = fadd (p-1) 1 = 0, nx3 = 0. nz3 = fmul 0 (...) = 0.

    Case 2 (swap): sx2=0, sx3=1, sz2=1, sz3=0.
      a = fadd 0 1 = 1, b = fsub 0 1 = p-1, aa = 1, bb = (p-1)^2 mod p = 1.
      e = 0, nz2 = 0. c = fadd 1 0 = 1, d = fsub 1 0 = 1.
      da = fmul 1 1 = 1, cb = fmul 1 (p-1) = p-1.
      s = fadd 1 (p-1) = 0, nx3 = 0. nz3 = fmul 0 (...) = 0. *)
val ladder_step_u_zero_initial_no_swap : unit
    -> Lemma (let (nx2, nx3, nz2, nz3) = ladder_step 0 (1, 0, 0, 1) 0 in
              nx3 == 0 /\ nz2 == 0 /\ nz3 == 0)
#push-options "--fuel 1 --ifuel 0 --z3rlimit 300"
let ladder_step_u_zero_initial_no_swap () =
  (* bit=0: sx2=1, sx3=0, sz2=0, sz3=1 *)
  let a  = fadd 1 0 in
  let b  = fsub 1 0 in
  fadd_identity 1;
  fsub_identity 1;
  assert (a == 1);
  assert (b == 1);
  let aa = fsqr 1 in
  let bb = fsqr 1 in
  fmul_identity 1;
  assert (aa == 1);
  assert (bb == 1);
  fsub_self 1;
  let e = fsub aa bb in
  assert (e == 0);
  fmul_zero_left (fadd bb (fmul a24 e));
  (* nz2 = 0 *)
  (* sx3=0, sz3=1: c = fadd 0 1 = 1, d = fsub 0 1 *)
  let c = fadd 0 1 in
  let d = fsub 0 1 in
  assert (c == 1);
  (* d = (0 - 1 + prime) % prime = prime - 1 *)
  let da = fmul d a in  (* fmul (p-1) 1 = p-1 *)
  let cb = fmul c b in  (* fmul 1 1 = 1 *)
  fmul_identity d;
  fmul_identity c;
  assert (da == d);
  assert (cb == 1);
  (* s = fadd (p-1) 1 = 0, since (p-1)+1 = p, p mod p = 0 *)
  let s = fadd da cb in
  assert (s == fadd d 1);
  assert (d == (0 - 1 + prime) % prime);
  assert (d == (prime - 1) % prime);
  assert (d == prime - 1);
  assert (fadd (prime - 1) 1 == (prime - 1 + 1) % prime);
  assert (prime - 1 + 1 == prime);
  assert (prime % prime == 0);
  assert (s == 0);
  assert (fsqr 0 == 0);
  (* nx3 = fsqr s = 0 *)
  (* nz3 = fmul 0 (fsqr df) = 0 *)
  let df = fsub da cb in
  fmul_zero_left (fsqr df)
#pop-options

val ladder_step_u_zero_initial_swapped : unit
    -> Lemma (let (nx2, nx3, nz2, nz3) = ladder_step 0 (0, 1, 1, 0) 0 in
              nx3 == 0 /\ nz2 == 0 /\ nz3 == 0)
#push-options "--fuel 1 --ifuel 0 --z3rlimit 300"
let ladder_step_u_zero_initial_swapped () =
  (* After swap of (1,0,0,1): sx2=0, sx3=1, sz2=1, sz3=0 *)
  (* bit=0 in ladder_step: no swap inside *)
  let a  = fadd 0 1 in
  let b  = fsub 0 1 in
  assert (a == 1);
  assert (b == (0 - 1 + prime) % prime);
  assert (b == prime - 1);
  let aa = fsqr a in
  let bb = fsqr b in
  fmul_identity 1;
  assert (aa == 1);
  (* (p-1)^2 mod p = 1: (p-1)^2 = p^2 - 2p + 1 = p(p-2) + 1, mod p = 1 *)
  assert (bb == ((prime - 1) * (prime - 1)) % prime);
  fsub_self aa;
  (* e = fsub aa bb: need aa == bb *)
  (* We need to show bb == 1 *)
  assert ((prime - 1) * (prime - 1) == prime * prime - 2 * prime + 1);
  FStar.Math.Lemmas.lemma_mod_plus 1 (prime - 2) prime;
  assert (bb == 1);
  let e = fsub aa bb in
  assert (e == 0);
  fmul_zero_left (fadd bb (fmul a24 e));
  (* nz2 = 0 *)
  (* sx3=1, sz3=0: c = fadd 1 0 = 1, d = fsub 1 0 = 1 *)
  let c = fadd 1 0 in
  let d = fsub 1 0 in
  fadd_identity 1;
  fsub_identity 1;
  assert (c == 1);
  assert (d == 1);
  let da = fmul d a in  (* fmul 1 1 = 1 *)
  let cb = fmul c b in  (* fmul 1 (p-1) = p-1 *)
  fmul_identity 1;
  fmul_identity b;
  assert (da == 1);
  assert (cb == prime - 1);
  let s = fadd da cb in
  assert (s == fadd 1 (prime - 1));
  assert (fadd 1 (prime - 1) == (1 + (prime - 1)) % prime);
  assert (1 + (prime - 1) == prime);
  assert (prime % prime == 0);
  assert (s == 0);
  assert (fsqr 0 == 0);
  let df = fsub da cb in
  fmul_zero_left (fsqr df)
#pop-options

(** After the first ladder step with u=0, the invariant x_3=0, z_2=0, z_3=0
    holds.  This covers both possible swap directions in the loop. *)
val ladder_first_step_u_zero : k:nat
    -> Lemma (let k_t = get_bit k 254 in
              let swap' = k_t in  (* initial swap=0, so swap' = XOR 0 k_t = k_t *)
              let (sx2, sx3, sz2, sz3) =
                if swap' = 1 then (0, 1, 1, 0) else (1, 0, 0, 1) in
              let (nx2, nx3, nz2, nz3) = ladder_step 0 (sx2, sx3, sz2, sz3) 0 in
              nx3 == 0 /\ nz2 == 0 /\ nz3 == 0)
let ladder_first_step_u_zero k =
  let k_t = get_bit k 254 in
  if k_t = 1 then ladder_step_u_zero_initial_swapped ()
  else ladder_step_u_zero_initial_no_swap ()

(** Inductive invariant: when u=0 and (x_3=0, z_2=0, z_3=0), the ladder loop
    preserves these through all remaining iterations.
    At the end, z_2=0 and z_3=0, guaranteeing the result is 0. *)
val ladder_loop_u_zero_inv : k:nat -> t:int -> x_2:felem -> swap:nat{swap <= 1}
    -> Lemma (ensures (let (_, x3f, z2f, z3f, _) = ladder_loop 0 k t x_2 0 0 0 swap in
                        x3f == 0 /\ z2f == 0 /\ z3f == 0))
             (decreases (if t < 0 then 0 else t + 1))
#push-options "--fuel 1 --ifuel 0 --z3rlimit 300"
let rec ladder_loop_u_zero_inv k t x_2 swap =
  if t < 0 then ()
  else begin
    let k_t = get_bit k t in
    let swap' = (if swap = k_t then 0 else 1) in
    let (sx2, sx3, sz2, sz3) =
      if swap' = 1 then (0, x_2, 0, 0) else (x_2, 0, 0, 0) in
    (* In both cases, ladder_step 0 (sx2, 0_or_x2, 0, 0) 0 preserves the invariant *)
    if swap' = 1 then begin
      (* sx2=x_3=0, sx3=x_2, sz2=z_3=0, sz3=z_2=0 *)
      ladder_step_u_zero_z_zero_swapped x_2;
      let (nx2, nx3, nz2, nz3) = ladder_step 0 (0, x_2, 0, 0) 0 in
      assert (nx3 == 0 /\ nz2 == 0 /\ nz3 == 0);
      ladder_loop_u_zero_inv k (t - 1) nx2 k_t
    end else begin
      (* sx2=x_2, sx3=x_3=0, sz2=z_2=0, sz3=z_3=0 *)
      ladder_step_u_zero_z_zero_no_swap x_2;
      let (nx2, nx3, nz2, nz3) = ladder_step 0 (x_2, 0, 0, 0) 0 in
      assert (nx3 == 0 /\ nz2 == 0 /\ nz3 == 0);
      ladder_loop_u_zero_inv k (t - 1) nx2 k_t
    end
  end
#pop-options

(** scalar_mult k 0 == 0 for any scalar k.

    PROVED by showing:
    1. The first ladder step with u=0 from initial state (1, 0, 0, 1)
       produces (x_2', 0, 0, 0) regardless of the first bit of k.
    2. The invariant (x_3=0, z_2=0, z_3=0) is preserved for all subsequent steps.
    3. At the end, both z_2=0 and z_3=0, so regardless of final swap:
       fmul xr (finv 0) = fmul xr 0 = 0.

    Proof chain:
    1. ladder_first_step_u_zero: first step establishes the invariant
    2. ladder_loop_u_zero_inv: induction preserves it
    3. finv_zero + fmul_zero: final projection yields 0 *)
val scalar_mult_u_zero : k:nat -> Lemma (scalar_mult k 0 == 0)
#push-options "--fuel 1 --ifuel 0 --z3rlimit 300"
let scalar_mult_u_zero k =
  let u_fe : felem = 0 % prime in
  assert (u_fe == 0);
  (* Initial state: (1, 0, 0, 1), swap=0 *)
  (* First iteration: t=254 *)
  let k_254 = get_bit k 254 in
  let swap' = k_254 in  (* XOR of 0 and k_254 *)
  let (sx2, sx3, sz2, sz3) =
    if swap' = 1 then (0, 1, 1, 0) else (1, 0, 0, 1) in
  ladder_first_step_u_zero k;
  let (nx2, nx3, nz2, nz3) = ladder_step 0 (sx2, sx3, sz2, sz3) 0 in
  assert (nx3 == 0 /\ nz2 == 0 /\ nz3 == 0);
  (* Remaining iterations: t=253 down to 0, invariant holds *)
  ladder_loop_u_zero_inv k 253 nx2 k_254;
  let (x_2f, x_3f, z_2f, z_3f, swap_final) = ladder_loop 0 k 253 nx2 0 0 0 k_254 in
  assert (z_2f == 0 /\ z_3f == 0);
  (* Final result: regardless of swap_final, zr=0 *)
  finv_zero ();
  fmul_zero (if swap_final = 1 then x_3f else x_2f)
#pop-options

(** decode_le of all-zero bytes is 0 *)
val decode_le_zero : s:seq UInt8.t{Seq.length s > 0}
    -> Lemma (requires (forall (i:nat{i < Seq.length s}). Seq.index s i == 0uy))
             (ensures decode_le s == 0)
             (decreases (Seq.length s))
#push-options "--fuel 2 --ifuel 0 --z3rlimit 300"
let rec decode_le_zero s =
  assert (UInt8.v (Seq.index s 0) = 0);
  if Seq.length s = 1 then ()
  else begin
    let tl = Seq.tail s in
    assert (Seq.length tl = Seq.length s - 1);
    assert (Seq.length tl > 0);
    let aux (i:nat{i < Seq.length tl}) : Lemma (Seq.index tl i == 0uy) =
      assert (Seq.index tl i == Seq.index s (i + 1)) in
    FStar.Classical.forall_intro aux;
    decode_le_zero tl
  end
#pop-options

(** encode_le 0 produces all-zero bytes *)
val encode_le_zero : unit -> Lemma (encode_le 0 == zero_coordinate)
#push-options "--fuel 0 --ifuel 0 --z3rlimit 300"
let encode_le_zero () =
  let s = encode_le 0 in
  let z = zero_coordinate in
  let aux (i:nat{i < 32}) : Lemma (Seq.index s i == 0uy) =
    assert (Seq.index s i == FStar.UInt8.uint_to_t ((0 / pow2 (8 * i)) % 256));
    assert (0 / pow2 (8 * i) == 0);
    assert (0 % 256 == 0)
  in
  FStar.Classical.forall_intro aux;
  let aux2 (i:nat{i < 32}) : Lemma (Seq.index z i == 0uy) =
    () in
  FStar.Classical.forall_intro aux2;
  assert (Seq.equal s z)
#pop-options

(** PROVED: The all-zero u-coordinate maps to all-zero output because
    scalar multiplication of the point at infinity (u=0) stays at infinity.

    Proof chain:
    1. decode_le_zero / decode of zero_coordinate: u_raw = 0
    2. scalar_mult_u_zero: scalar_mult k 0 == 0 for all k
    3. encode_le_zero: encode_le 0 == zero_coordinate *)
val x25519_zero_u : sk:scalar
    -> Lemma (x25519 sk zero_coordinate == zero_coordinate)
#push-options "--fuel 1 --ifuel 0 --z3rlimit 300"
let x25519_zero_u sk =
  let clamped = clamp_scalar sk in
  let k = decode_le clamped in
  let z = zero_coordinate in
  (* decode_le of all-zero bytes is 0 *)
  let aux (i:nat{i < 32}) : Lemma (Seq.index z i == 0uy) = () in
  FStar.Classical.forall_intro aux;
  decode_le_zero z;
  assert (decode_le z == 0);
  let u_raw = decode_le z in
  assert (u_raw == 0);
  let u = u_raw % pow2 255 in
  assert (u == 0);
  let u_fe : felem = u % prime in
  assert (u_fe == 0);
  scalar_mult_u_zero k;
  assert (scalar_mult k u_fe == 0);
  encode_le_zero ();
  assert (encode_le 0 == zero_coordinate)
#pop-options

(** -------------------------------------------------------------------- **)
(** Encoding/decoding consistency                                        **)
(** -------------------------------------------------------------------- **)

(** encode_le always produces exactly 32 bytes *)
val encode_le_length : n:nat
    -> Lemma (Seq.length (encode_le n) = 32)
let encode_le_length n = ()

(** The basepoint u=9 encodes as [0x09, 0x00, ..., 0x00] *)
val basepoint_encoding : unit
    -> Lemma (encode_le 9 == Seq.append (Seq.create 1 9uy) (Seq.create 31 0uy))
#push-options "--z3rlimit 20000"
let basepoint_encoding () =
  (* The encoding of 9 as 32 bytes little-endian places 0x09 at index 0
     and 0x00 at all other indices.  This is a concrete arithmetic fact:
     9 / 2^0 % 256 = 9, and 9 / 2^k % 256 = 0 for k >= 8.
     assert_norm evaluates encode_le 9 and the rhs to equal byte sequences. *)
  assert_norm (9 / pow2 (8 * 0) % 256 = 9);
  assert_norm (9 / pow2 (8 * 1) % 256 = 0);
  assert_norm (9 / pow2 (8 * 31) % 256 = 0);
  assert_norm (encode_le 9 == Seq.append (Seq.create 1 9uy) (Seq.create 31 0uy))
#pop-options

(** -------------------------------------------------------------------- **)
(** Relationship to the Haskell implementation                           **)
(** -------------------------------------------------------------------- **)

(** The following correspondences hold between this F* spec and the
    Haskell implementation in src/UmbraVox/Crypto/Curve25519.hs:

    F* spec                 Haskell implementation
    -------                 ----------------------
    prime                   prime
    a24                     a24 (local in scalarMult)
    basepoint               9 (encoded in x25519Basepoint)
    fadd / fsub / fmul      fAdd / fSub / fMul
    finv                    fInv (via powMod)
    pow_mod                 powMod
    decode_le / encode_le   decodeLE / encodeLE
    clamp_scalar            clampScalar
    ladder_step             inner body of go in scalarMult
    ladder_loop             go in scalarMult
    scalar_mult             scalarMult
    x25519                  x25519
    x25519_base             x25519 _ x25519Basepoint
*)
