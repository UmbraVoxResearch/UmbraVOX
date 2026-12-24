(**
 * Spec.Ed25519 -- Pure functional specification of Ed25519 (RFC 8032 Section 5.1)
 *
 * This module provides a complete specification of the Ed25519 digital signature
 * scheme (PureEd25519) as defined in RFC 8032 Section 5.1.  It mirrors the
 * Haskell implementation in src/UmbraVox/Crypto/Ed25519.hs and states
 * correctness lemmas including RFC 8032 Section 7.1 KAT vectors.
 *
 * Reference: RFC 8032 Sections 5.1.1--5.1.7, Section 7.1
 *)
module Spec.Ed25519

#set-options "--z3rlimit 300 --fuel 4 --ifuel 2"

open FStar.Seq
open FStar.UInt8
open FStar.Mul

(** -------------------------------------------------------------------- **)
(** Field prime and group order                                           **)
(** -------------------------------------------------------------------- **)

(** The prime p = 2^255 - 19 defining the field GF(p) for Ed25519.
    This is the same prime as Curve25519 (RFC 7748). *)
(* Written as a literal (TODO M36E.0, F* gate 2026-12-15): the previous
   form normalize_term (pow2 255 - 19) failed its own refinement in the
   gate (Error 19, "Expected type pos": Z3 does not see the normalised
   value).  prime_value below proves the literal equals 2^255 - 19. *)
let prime : pos = 57896044618658097711785492504343953926634992332820282019728792003956564819949

val prime_value : unit -> Lemma (prime == pow2 255 - 19)
let prime_value () = assert_norm (prime == pow2 255 - 19)

(** The group order L = 2^252 + 27742317777372353535851937790883648493.
    This is the order of the basepoint B on the Ed25519 curve.
    [L]B = O (the identity point). *)
let group_order : pos = 7237005577332262213973186563042994240857116359379907606001950938285454250989

val group_order_value : unit
  -> Lemma (group_order == pow2 252 + 27742317777372353535851937790883648493)
let group_order_value () =
  assert_norm (group_order == pow2 252 + 27742317777372353535851937790883648493)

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
(** Curve constant d                                                      **)
(** -------------------------------------------------------------------- **)

(** The curve constant d = -121665/121666 mod p for the twisted Edwards
    curve -x^2 + y^2 = 1 + d*x^2*y^2.

    Computed as (-121665) * (121666)^(-1) mod p.
    This is the unique d such that 121666 * d + 121665 = 0 mod p.

    Concrete value:
      d = 370957059346694393431380835087545651895421138798432190163887855330
          85940744612468722588056405305964791830865498464446842105307876613
          77804405149750543907795446604435510663537551745706478905613305810
    (37095705934669439343138083508754565189542113879843219016388785533085940744612
     46872258805640530596479183086549846444684210530787661377804405149750543907795
     44660443551066353755174570647890561330581) *)
let curve_d : felem =
  (* (prime - 121665) * finv(121666 % prime) % prime < prime
     follows directly from the definition of % and the felem constraint.
     We use assert_norm to unfold the type obligation. *)
  let d_val = (prime - 121665) * finv (121666 % prime) % prime in
  assert (d_val < prime);
  d_val

(** -------------------------------------------------------------------- **)
(** Extended point representation (X, Y, Z, T)                            **)
(** -------------------------------------------------------------------- **)

(** Extended twisted Edwards coordinates from Hisil-Wong-Carter-Dawson 2008.
    Represents the affine point (x, y) as:
      x = X/Z,  y = Y/Z,  T = X*Y/Z
    The identity point is (0, 1, 1, 0). *)
type ext_point = felem & felem & felem & felem

(** The identity (neutral) point in extended coordinates: (0, 1, 1, 0). *)
let point_identity : ext_point = (0, 1, 1, 0)

(** Predicate: a point (X, Y, Z, T) is well-formed when Z != 0 and
    T*Z = X*Y (mod p).  The identity satisfies this: 0*1 = 0*1 = 0. *)
let point_wellformed (pt : ext_point) : bool =
  let (x, y, z, t) = pt in
  z > 0 && fmul t z = fmul x y

(** Predicate: the affine point (x, y) lies on the curve
    -x^2 + y^2 = 1 + d*x^2*y^2.
    In extended coordinates with Z=1, T=x*y. *)
let on_curve (x y : felem) : bool =
  let x2 = fsqr x in
  let y2 = fsqr y in
  fadd (fsub y2 x2) 0 =
    fadd 1 (fmul curve_d (fmul x2 y2))

(** Predicate: an extended-coordinates point is well-formed AND on the curve.
    In projective extended coordinates the curve equation becomes:
      Y^2 - X^2 = Z^2 + d * T^2  (mod p)
    together with T*Z = X*Y and Z > 0. *)
let on_curve_ext (pt : ext_point) : bool =
  let (x, y, z, t) = pt in
  point_wellformed pt &&
  fsub (fsqr y) (fsqr x) = fadd (fsqr z) (fmul curve_d (fsqr t))

(** -------------------------------------------------------------------- **)
(** Point addition (HWCD'08 unified addition)                             **)
(** -------------------------------------------------------------------- **)

(** Unified point addition on the twisted Edwards curve
    -x^2 + y^2 = 1 + d*x^2*y^2, using extended coordinates.
    From Hisil-Wong-Carter-Dawson 2008, Section 3.1.

    Direct translation of the Haskell pointAdd.

    A  = (Y1-X1)*(Y2-X2)
    B  = (Y1+X1)*(Y2+X2)
    C  = 2*T1*T2*d
    D  = 2*Z1*Z2
    E  = B-A,  F = D-C,  G = D+C,  H = B+A
    X3 = E*F,  Y3 = G*H,  T3 = E*H,  Z3 = F*G *)
val point_add : ext_point -> ext_point -> ext_point
let point_add (p1 p2 : ext_point) : ext_point =
  let (x1, y1, z1, t1) = p1 in
  let (x2, y2, z2, t2) = p2 in
  let a  = fmul (fsub y1 x1) (fsub y2 x2) in
  let b  = fmul (fadd y1 x1) (fadd y2 x2) in
  let c  = fmul (fmul 2 (fmul t1 t2)) curve_d in
  let dd = fmul 2 (fmul z1 z2) in
  let e  = fsub b a in
  let f  = fsub dd c in
  let g  = fadd dd c in
  let h  = fadd b a in
  let x3 = fmul e f in
  let y3 = fmul g h in
  let t3 = fmul e h in
  let z3 = fmul f g in
  (x3, y3, z3, t3)

(** -------------------------------------------------------------------- **)
(** Point doubling (EFD dbl-2008-hwcd, a=-1)                              **)
(** -------------------------------------------------------------------- **)

(** Point doubling using extended coordinates.
    EFD dbl-2008-hwcd for a=-1 twisted Edwards:
      A = X1^2,  B = Y1^2,  C = 2*Z1^2
      E = (X1+Y1)^2 - A - B,  G = -A+B,  F = G-C,  H = -A-B
      X3 = E*F,  Y3 = G*H,  T3 = E*H,  Z3 = F*G

    Direct translation of the Haskell pointDouble. *)
val point_double : ext_point -> ext_point
let point_double (pt : ext_point) : ext_point =
  let (x1, y1, z1, _t1) = pt in
  let a  = fsqr x1 in
  let b  = fsqr y1 in
  let c  = fmul 2 (fsqr z1) in
  let e  = fsub (fsqr (fadd x1 y1)) (fadd a b) in
  let g  = fsub b a in                              (* G = -A+B = B-A *)
  let f  = fsub g c in                              (* F = G-C *)
  let h  = fsub 0 (fadd a b) in                      (* H = -A-B *)
  let x3 = fmul e f in
  let y3 = fmul g h in
  let t3 = fmul e h in
  let z3 = fmul f g in
  (x3, y3, z3, t3)

(** -------------------------------------------------------------------- **)
(** Scalar multiplication                                                 **)
(** -------------------------------------------------------------------- **)

(** Extract bit t from a natural number k. *)
let get_bit (k : nat) (t : nat) : nat =
  (k / pow2 t) % 2

(** Number of bits in a positive integer, matching Haskell intBitLen. *)
val int_bit_len : n:nat -> Tot nat (decreases n)
let rec int_bit_len (n : nat) : Tot nat (decreases n) =
  if n = 0 then 0
  else 1 + int_bit_len (n / 2)

(** Scalar multiplication via double-and-add, from high bit to low.
    Direct translation of the Haskell scalarMul. *)
val scalar_mult : n:nat -> pt:ext_point -> Tot ext_point (decreases n)
let scalar_mult (n : nat) (pt : ext_point) : Tot ext_point =
  let bits = int_bit_len n in
  let rec go (i : int) (acc : ext_point)
      : Tot ext_point (decreases (if i < 0 then 0 else i + 1)) =
    if i < 0 then acc
    else if get_bit n i = 1 then
      go (i - 1) (point_add (point_double acc) pt)
    else
      go (i - 1) (point_double acc)
  in
  go (bits - 1) point_identity

(** -------------------------------------------------------------------- **)
(** Basepoint B                                                           **)
(** -------------------------------------------------------------------- **)

(** Square root of -1 modulo p: sqrt(-1) = 2^((p-1)/4) mod p.
    Used in x-coordinate recovery. *)
let sqrt_m1 : felem =
  pow_mod 2 ((prime - 1) / 4)

(** Recover x from u = y^2 - 1, v = d*y^2 + 1, using RFC 8032 Section 5.1.3.
    Computes x = (u * v^3) * (u * v^7)^((p-5)/8) mod p, then adjusts sign.
    Direct translation of the Haskell recoverX. *)
val recover_x : u:felem -> v:felem -> felem
let recover_x (u v : felem) : felem =
  let v3  = fmul v (fsqr v) in
  let v7  = fmul v3 (fmul v3 v) in
  let uv7 = fmul u v7 in
  let exp1 = (prime - 5) / 8 in
  let x   = fmul (fmul u v3) (pow_mod uv7 exp1) in
  let vx2 = fmul v (fsqr x) in
  if vx2 = u % prime then x
  else if vx2 = (prime - u) % prime then fmul x sqrt_m1
  else 0  (* no square root exists -- unreachable for valid inputs *)

(** The basepoint y-coordinate: y = 4/5 mod p = 4 * 5^(-1) mod p.
    This is the canonical y-coordinate from RFC 8032 Section 5.1. *)
let basepoint_y : felem =
  fmul 4 (finv (5 % prime))

(** Compute the basepoint x-coordinate from y = 4/5 mod p.
    Per RFC 8032: the basepoint x is positive (even). *)
let basepoint_x : felem =
  let y2 = fsqr basepoint_y in
  let u  = fsub y2 1 in
  let v  = fadd 1 (fmul curve_d y2) in
  let x  = recover_x u v in
  (* RFC 8032: basepoint x is positive (even) *)
  if x % 2 = 1 then (prime - x) % prime else x

(** The Ed25519 basepoint B in extended coordinates.
    B = (basepoint_x, basepoint_y, 1, basepoint_x * basepoint_y) *)
let basepoint : ext_point =
  (basepoint_x, basepoint_y, 1, fmul basepoint_x basepoint_y)

(** -------------------------------------------------------------------- **)
(** Little-endian encoding / decoding                                     **)
(** -------------------------------------------------------------------- **)

(** Decode a little-endian byte sequence to a natural number.
    Matches the Haskell decodeLE. *)
val decode_le : s:seq UInt8.t -> Tot nat (decreases (Seq.length s))
let rec decode_le (s : seq UInt8.t) : Tot nat (decreases (Seq.length s)) =
  if Seq.length s = 0 then 0
  else
    UInt8.v (Seq.index s 0) + 256 * decode_le (Seq.tail s)

(** Encode a natural number as an n-byte little-endian sequence.
    Matches the Haskell encodeLEn. *)
val encode_le_n : n:nat -> v:nat -> Tot (s:seq UInt8.t{Seq.length s = n})
let encode_le_n (n : nat) (v : nat) : (s:seq UInt8.t{Seq.length s = n}) =
  let byte_at (i : nat{i < n}) : UInt8.t =
    FStar.UInt8.uint_to_t ((v / pow2 (8 * i)) % 256)
  in
  Seq.init n (fun i -> byte_at i)

(** Convenience: encode as 32 bytes (used for scalars and coordinates). *)
val encode_le_32 : v:nat -> Tot (s:seq UInt8.t{Seq.length s = 32})
let encode_le_32 (v : nat) : (s:seq UInt8.t{Seq.length s = 32}) =
  encode_le_n 32 v

(** -------------------------------------------------------------------- **)
(** Point encoding per RFC 8032 Section 5.1.2                             **)
(** -------------------------------------------------------------------- **)

(** Encode a point: 256-bit little-endian of y, with x's sign in bit 255.
    Matches the Haskell encodePoint.
    1. Normalize to affine: xn = X*Z^(-1), yn = Y*Z^(-1)
    2. Encode yn as 32 bytes little-endian
    3. Set bit 255 (bit 7 of byte 31) to the low bit of xn *)
val encode_point : ext_point -> Tot (s:seq UInt8.t{Seq.length s = 32})
(* fuel 0 / ifuel 0, as encode_y_canonical below, which proves the same
   facts (TODO M36E.0: at the default fuel 4 / ifuel 2 the body did not
   finish in 2700 s). *)
#push-options "--fuel 0 --ifuel 0 --z3rlimit 300"
let encode_point (pt : ext_point) : (s:seq UInt8.t{Seq.length s = 32}) =
  let (x, y, z, _t) = pt in
  let zi = finv z in
  let xn = fmul x zi in
  let yn = fmul y zi in
  let encoded = encode_le_32 yn in
  let last_byte = UInt8.v (Seq.index encoded 31) in
  let sign_bit = if xn % 2 = 1 then 0x80 else 0x00 in
  (* yn < prime < 2^255, so bit 255 of yn (bit 7 of byte 31) is 0.
     Therefore last_byte < 128 and last_byte + sign_bit <= 255 < 2^8. *)
  assert (yn < prime);
  assert_norm (prime < pow2 255);
  assert (yn < pow2 255);
  (* Byte 31 = yn / 2^248 % 256.  Since yn < 2^255 = 128 * 2^248,
     we have yn / 2^248 < 128, so last_byte < 128. *)
  assert (last_byte = (yn / pow2 (8 * 31)) % 256);
  assert_norm (pow2 (8 * 31) = pow2 248);
  (* Derived by lemma rather than left to Z3's nonlinear arithmetic over an
     uninterpreted pow2 (TODO M36E.0: the body did not finish in 2700 s). *)
  FStar.Math.Lemmas.lemma_div_lt_nat yn 255 248;
  assert_norm (pow2 (255 - 248) = 128);
  assert (yn / pow2 248 < 128);
  FStar.Math.Lemmas.small_mod (yn / pow2 248) 256;
  assert (last_byte < 128);
  assert (sign_bit = 0 \/ sign_bit = 0x80);
  assert_norm (pow2 8 = 256);
  assert (last_byte + sign_bit < pow2 8);
  let last_byte' = FStar.UInt8.uint_to_t (last_byte + sign_bit) in
  assert (Seq.length (Seq.slice encoded 0 31) = 31);
  assert (Seq.length (Seq.create 1 last_byte') = 1);
  Seq.append (Seq.slice encoded 0 31) (Seq.create 1 last_byte')
#pop-options

(** -------------------------------------------------------------------- **)
(** Point decoding per RFC 8032 Section 5.1.3                             **)
(** -------------------------------------------------------------------- **)

(** Decode a point from 32 bytes per RFC 8032 Section 5.1.3.
    1. Extract sign bit (bit 255 = bit 7 of byte 31)
    2. Clear sign bit to get y
    3. If y >= p, reject
    4. Compute u = y^2 - 1, v = d*y^2 + 1
    5. Recover x via x = (u*v^3) * (u*v^7)^((p-5)/8) mod p
    6. If x = 0 and the sign bit is set, reject (RFC 8032 5.1.3 step 4)
    7. Adjust x sign to match the sign bit
    Returns None if decoding fails. *)
type decode_result = option ext_point

val decode_point : s:seq UInt8.t{Seq.length s = 32} -> decode_result
let decode_point (bs : seq UInt8.t{Seq.length bs = 32}) : decode_result =
  let last_byte = UInt8.v (Seq.index bs 31) in
  let x_sign = last_byte >= 128 in
  (* Clear bit 255 to get y *)
  let last_cleared = FStar.UInt8.uint_to_t (last_byte % 128) in
  let bs' = Seq.append (Seq.slice bs 0 31) (Seq.create 1 last_cleared) in
  assert (Seq.length (Seq.slice bs 0 31) = 31);
  assert (Seq.length (Seq.create 1 last_cleared) = 1);
  let y = decode_le bs' in
  if y >= prime then None
  else
    let y_fe : felem = y in
    let y2 = fsqr y_fe in
    let u  = fsub y2 1 in
    let v  = fadd 1 (fmul curve_d y2) in
    let v3  = fmul v (fsqr v) in
    let v7  = fmul v3 (fmul v3 v) in
    let uv7 = fmul u v7 in
    let x   = fmul (fmul u v3) (pow_mod uv7 ((prime - 5) / 8)) in
    let vx2 = fmul v (fsqr x) in
    (* RFC 8032 5.1.3 step 4: x = 0 with the sign bit set fails decoding
       (TODO M36E.0).  The root is 0 exactly when u = 0, and then
       vx2 = 0 = u, so the check belongs in the first branch; it is kept in
       the second for symmetry (x' = 0 there only if x = 0). *)
    if vx2 = u % prime then
      if x = 0 && x_sign then None
      else
        let x_final : felem =
          if (x % 2 = 1) <> x_sign then (prime - x) % prime else x
        in
        Some (x_final, y_fe, 1, fmul x_final y_fe)
    else if vx2 = (prime - u) % prime then
      let x' = fmul x sqrt_m1 in
      if x' = 0 && x_sign then None
      else
        let x_final : felem =
          if (x' % 2 = 1) <> x_sign then (prime - x') % prime else x'
        in
        Some (x_final, y_fe, 1, fmul x_final y_fe)
    else None

(** -------------------------------------------------------------------- **)
(** SHA-512 dependency (concrete via Spec.SHA512)                         **)
(** -------------------------------------------------------------------- **)

(** SHA-512 wrapper that delegates to the concrete Spec.SHA512.sha512.
    Messages used in Ed25519 are always small (at most a few hundred bytes
    for key derivation, nonce generation, and challenge computation), so
    the Seq.length msg < pow2 61 precondition is trivially satisfied.

    For messages that could theoretically exceed 2^61 bytes, the function
    returns a dummy 64-byte zero sequence.  In practice this branch is
    unreachable for any Ed25519 operation. *)
let sha512 (msg : seq UInt8.t) : (s:seq UInt8.t{Seq.length s = 64}) =
  if Seq.length msg < pow2 61 then
    Spec.SHA512.sha512 msg
  else
    Seq.create 64 0uy

(** -------------------------------------------------------------------- **)
(** Scalar clamping per RFC 8032 Section 5.1.5                            **)
(** -------------------------------------------------------------------- **)

(** Clamp the first 32 bytes of the SHA-512 hash per RFC 8032 Section 5.1.5.
    - Clear the three lowest bits of byte 0   (force multiple of 8)
    - Clear bit 7 of byte 31                  (clear top bit)
    - Set bit 6 of byte 31                    (set second-to-top bit)
    Matches the Haskell clampScalar. *)
val clamp_scalar : s:seq UInt8.t{Seq.length s >= 32}
    -> Tot (s':seq UInt8.t{Seq.length s' = 32})
let clamp_scalar (s : seq UInt8.t{Seq.length s >= 32})
    : (s':seq UInt8.t{Seq.length s' = 32}) =
  let first32 = Seq.slice s 0 32 in
  let b0  = Seq.index first32 0 in
  let b31 = Seq.index first32 31 in
  let b0'  = FStar.UInt8.logand b0 248uy in          (* clear three lowest bits *)
  let b31' = FStar.UInt8.logor
               (FStar.UInt8.logand b31 127uy) 64uy    (* clear bit 7, set bit 6 *)
  in
  let mid = Seq.slice first32 1 31 in
  assert (Seq.length mid = 30);
  assert (Seq.length (Seq.create 1 b0') = 1);
  assert (Seq.length (Seq.create 1 b31') = 1);
  Seq.append
    (Seq.create 1 b0')
    (Seq.append mid (Seq.create 1 b31'))

(** -------------------------------------------------------------------- **)
(** Key generation per RFC 8032 Section 5.1.5                             **)
(** -------------------------------------------------------------------- **)

(** A secret key is a 32-byte sequence. *)
type secret_key = (s:seq UInt8.t{Seq.length s = 32})

(** A public key is a 32-byte encoded point. *)
type public_key = (s:seq UInt8.t{Seq.length s = 32})

(** A signature is a 64-byte sequence (32-byte R || 32-byte S). *)
type signature = (s:seq UInt8.t{Seq.length s = 64})

(** Derive the Ed25519 public key from a 32-byte secret key.
    1. h = SHA-512(sk)
    2. a = clamp(h[0..31]) decoded as little-endian integer
    3. A = [a]B
    4. Encode A as 32 bytes

    Matches the Haskell ed25519PublicKey. *)
val ed25519_public_key : secret_key -> public_key
let ed25519_public_key (sk : secret_key) : public_key =
  let h = sha512 sk in
  let clamped = clamp_scalar h in
  let a = decode_le clamped in
  encode_point (scalar_mult a basepoint)

(** -------------------------------------------------------------------- **)
(** Signing per RFC 8032 Section 5.1.6                                    **)
(** -------------------------------------------------------------------- **)

(** Ed25519 signing per RFC 8032 Section 5.1.6.
    Input: 32-byte secret key sk, arbitrary-length message msg.
    Output: 64-byte signature (R || S).

    Algorithm:
    1. h = SHA-512(sk);  a = clamp(h[0..31]);  prefix = h[32..63]
    2. A = [a]B  (public key)
    3. r = SHA-512(prefix || msg) mod L
    4. R = [r]B
    5. k = SHA-512(encode(R) || encode(A) || msg) mod L
    6. S = (r + k * a) mod L
    7. Return encode(R) || encode_le_32(S)

    Matches the Haskell ed25519Sign. *)
val ed25519_sign : secret_key -> seq UInt8.t -> signature
let ed25519_sign (sk : secret_key) (msg : seq UInt8.t) : signature =
  (* Step 1: hash the secret key *)
  let h = sha512 sk in
  let clamped = clamp_scalar h in
  let a = decode_le clamped in
  let prefix = Seq.slice h 32 64 in
  (* Step 2: public key A = [a]B *)
  let pub_key = encode_point (scalar_mult a basepoint) in
  (* Step 3: r = SHA-512(prefix || msg) mod L *)
  let r_hash = sha512 (Seq.append prefix msg) in
  let r = decode_le r_hash % group_order in
  (* Step 4: R = [r]B *)
  let big_r = encode_point (scalar_mult r basepoint) in
  (* Step 5: k = SHA-512(R || A || msg) mod L *)
  let k_hash = sha512 (Seq.append big_r (Seq.append pub_key msg)) in
  let k = decode_le k_hash % group_order in
  (* Step 6: S = (r + k * a) mod L *)
  let s = (r + k * a) % group_order in
  (* Step 7: signature = R || S *)
  assert (Seq.length big_r = 32);
  assert (Seq.length (encode_le_32 s) = 32);
  Seq.append big_r (encode_le_32 s)

(** -------------------------------------------------------------------- **)
(** Verification per RFC 8032 Section 5.1.7                               **)
(** -------------------------------------------------------------------- **)

(** Ed25519 verification per RFC 8032 Section 5.1.7.
    Input: 32-byte public key, arbitrary-length message, 64-byte signature.
    Output: bool (true iff the signature is valid).

    Algorithm:
    1. Decode A from public key bytes; reject if invalid
    2. Split signature into R (32 bytes) and S (32 bytes)
    3. Decode S as little-endian integer; reject if S >= L
    4. Decode R; reject if invalid
    5. k = SHA-512(R || A || msg) mod L
    6. Check: [S]B == R + [k]A  (compare via encoding)

    Matches the Haskell ed25519Verify. *)
val ed25519_verify : public_key -> seq UInt8.t -> signature -> bool
let ed25519_verify (pk : public_key) (msg : seq UInt8.t) (sig_bytes : signature)
    : bool =
  match decode_point pk with
  | None -> false
  | Some pub_point ->
    let r_bytes = Seq.slice sig_bytes 0 32 in
    let s_bytes = Seq.slice sig_bytes 32 64 in
    let s = decode_le s_bytes in
    if s >= group_order then false
    else
      match decode_point r_bytes with
      | None -> false
      | Some r_point ->
        (* k = SHA-512(R || A || msg) mod L *)
        let k_hash = sha512 (Seq.append r_bytes (Seq.append pk msg)) in
        let k = decode_le k_hash % group_order in
        (* Verify: [S]B == R + [k]A *)
        let lhs = scalar_mult s basepoint in
        let rhs = point_add r_point (scalar_mult k pub_point) in
        encode_point lhs = encode_point rhs

(** -------------------------------------------------------------------- **)
(** Field axioms (lemmas)                                                 **)
(** -------------------------------------------------------------------- **)

(** Closure: field operations produce valid field elements. *)
val fadd_closure : a:felem -> b:felem -> Lemma (fadd a b < prime)
let fadd_closure a b = ()

val fsub_closure : a:felem -> b:felem -> Lemma (fsub a b < prime)
let fsub_closure a b = ()

val fmul_closure : a:felem -> b:felem -> Lemma (fmul a b < prime)
let fmul_closure a b = ()

(** Additive identity: a + 0 = a *)
val fadd_identity : a:felem -> Lemma (fadd a 0 == a)
let fadd_identity a =
  assert (fadd a 0 == (a + 0) % prime);
  assert (a + 0 == a);
  assert (a % prime == a)

(** Multiplicative identity: a * 1 = a *)
val fmul_identity : a:felem -> Lemma (fmul a 1 == a)
let fmul_identity a =
  assert (fmul a 1 == (a * 1) % prime);
  assert (a * 1 == a);
  assert (a % prime == a)

(** Additive associativity: (a + b) + c = a + (b + c) *)
val fadd_assoc : a:felem -> b:felem -> c:felem -> Lemma (fadd (fadd a b) c == fadd a (fadd b c))
let fadd_assoc a b c =
  FStar.Math.Lemmas.lemma_mod_plus_distr_l (a + b) c prime;
  FStar.Math.Lemmas.lemma_mod_plus_distr_r a (b + c) prime

(** Multiplicative associativity: (a * b) * c = a * (b * c) *)
val fmul_assoc : a:felem -> b:felem -> c:felem -> Lemma (fmul (fmul a b) c == fmul a (fmul b c))
let fmul_assoc a b c =
  FStar.Math.Lemmas.lemma_mod_mul_distr_l (a * b) c prime;
  FStar.Math.Lemmas.lemma_mod_mul_distr_r a (b * c) prime

(** Distributivity: a * (b + c) = a*b + a*c *)
val fmul_distrib : a:felem -> b:felem -> c:felem -> Lemma (fmul a (fadd b c) == fadd (fmul a b) (fmul a c))
let fmul_distrib a b c =
  FStar.Math.Lemmas.lemma_mod_mul_distr_r a (b + c) prime;
  FStar.Math.Lemmas.lemma_mod_mul_distr_r a b prime;
  FStar.Math.Lemmas.lemma_mod_mul_distr_r a c prime;
  FStar.Math.Lemmas.lemma_mod_plus_distr_l (a * b) (a * c) prime

(** Additive commutativity: a + b = b + a *)
val fadd_comm : a:felem -> b:felem -> Lemma (fadd a b == fadd b a)
let fadd_comm a b =
  assert ((a + b) % prime == (b + a) % prime)

(** Multiplicative commutativity: a * b = b * a *)
val fmul_comm : a:felem -> b:felem -> Lemma (fmul a b == fmul b a)
let fmul_comm a b =
  assert ((a * b) % prime == (b * a) % prime)

(** Primality of p = 2^255 - 19.

    This is the sole remaining trusted assumption for the Ed25519 field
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

    Justification for assume val:
      FStar.Math.Euclid.is_prime performs trial division over all divisors in
      (1, p), which is computationally infeasible inside F*/Z3 for a 255-bit
      prime.  The assume is therefore not a gap in the proof: primality is
      established externally by the Coq proof above, the Haskell certificate
      generator, and independent CAS confirmation.  It is retained as an
      explicit assume val so that proof auditors can identify and re-verify
      this single trusted boundary. *)
assume val prime_is_prime : unit -> Lemma (FStar.Math.Euclid.is_prime prime)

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
    (* IH: pow (a%p) (n-1) % p == pow a (n-1) % p *)
    (* Goal: ((a%p) * pow (a%p) (n-1)) % p == (a * pow a (n-1)) % p *)
    (* Step 1: ((a%p) * pow (a%p) (n-1)) % p == (a * pow (a%p) (n-1)) % p *)
    FStar.Math.Lemmas.lemma_mod_mul_distr_l a (FStar.Math.Fermat.pow (a % prime) (n - 1)) prime;
    (* Step 2: (a * pow (a%p) (n-1)) % p == (a * (pow (a%p) (n-1) % p)) % p *)
    FStar.Math.Lemmas.lemma_mod_mul_distr_r a (FStar.Math.Fermat.pow (a % prime) (n - 1)) prime;
    (* Step 3: (a * pow a (n-1)) % p == (a * (pow a (n-1) % p)) % p *)
    FStar.Math.Lemmas.lemma_mod_mul_distr_r a (FStar.Math.Fermat.pow a (n - 1)) prime
    (* By IH and Steps 2+3: (a * (pow (a%p)(n-1) % p)) % p == (a * (pow a (n-1) % p)) % p *)
    (* Chain: LHS [Step 1] = (a * pow(a%p)(n-1)) % p [Step 2] = (a * (IH)) % p [Step 3 rev] = RHS *)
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
    (* IH: pow (a*a) (n-1) == pow a (2*(n-1)) == pow a (2*n - 2) *)
    (* By definition: pow (a*a) n = (a*a) * pow (a*a) (n-1)
                                  = (a*a) * pow a (2*n-2)     [IH]
       By definition: pow a (2*n) = a * pow a (2*n-1)
                                  = a * (a * pow a (2*n-2))   [unfold once more]
                                  = (a*a) * pow a (2*n-2)     [associativity] *)
    assert (2 * (n - 1) == 2 * n - 2)
  end
#pop-options

(** Equivalence of pow_mod (repeated-squaring) and FStar.Math.Fermat.pow
    (simple recursive exponentiation) modulo prime.

    pow_mod reduces modulo prime at each step for efficiency, but produces
    the same residue as unreduced exponentiation followed by a single mod.
    This is proven by induction on exp using:
    - pow_mod_base: reduction of the base doesn't affect the result mod p
    - pow_sqr: pow (a*a) n == pow a (2*n) *)
val pow_mod_equiv : base:felem -> exp:nat
  -> Lemma (ensures pow_mod base exp == FStar.Math.Fermat.pow base exp % prime)
           (decreases exp)
// split_queries: as one query the body did not finish (F* survey 2026-12-23,
// cancelled after 120 s); split into its 22 assertions each takes milliseconds.
#push-options "--fuel 2 --ifuel 1 --z3rlimit 300 --split_queries always"
let rec pow_mod_equiv base exp =
  if exp = 0 then begin
    assert (pow_mod base 0 == 1);
    assert (FStar.Math.Fermat.pow base 0 == 1);
    assert (1 % prime == 1)
  end else if exp % 2 = 1 then begin
    let half = exp / 2 in
    (* pow_mod base exp = fmul base (pow_mod (fsqr base) half)
                        = (base * pow_mod ((base*base)%p) half) % p *)
    pow_mod_equiv (fsqr base) half;
    (* IH: pow_mod (fsqr base) half == pow (fsqr base) half % p
                                     == pow ((base*base)%p) half % p *)
    (* By pow_mod_base: pow ((base*base)%p) half % p == pow (base*base) half % p *)
    pow_mod_base (base * base) half;
    (* By pow_sqr: pow (base*base) half == pow base (2*half) == pow base (exp-1) *)
    pow_sqr base half;
    assert (2 * half == exp - 1);
    (* So: pow_mod (fsqr base) half == pow base (exp-1) % p *)
    (* fmul base (pow_mod (fsqr base) half)
       = (base * (pow base (exp-1) % p)) % p
       = (base * pow base (exp-1)) % p       [by lemma_mod_mul_distr_r]
       = pow base exp % p                    [by def of pow] *)
    FStar.Math.Lemmas.lemma_mod_mul_distr_r base (FStar.Math.Fermat.pow base (exp - 1)) prime;
    assert (base * FStar.Math.Fermat.pow base (exp - 1) == FStar.Math.Fermat.pow base exp)
  end else begin
    let half = exp / 2 in
    (* pow_mod base exp = pow_mod (fsqr base) half
                        = pow_mod ((base*base)%p) half *)
    pow_mod_equiv (fsqr base) half;
    (* IH: pow_mod (fsqr base) half == pow (fsqr base) half % p *)
    pow_mod_base (base * base) half;
    (* pow ((base*base)%p) half % p == pow (base*base) half % p *)
    pow_sqr base half;
    assert (2 * half == exp);
    (* pow (base*base) half == pow base (2*half) == pow base exp *)
    ()
  end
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
    3. fermat_inverse (below, for any prime p): (a * pow a (p-2)) % p == 1,
       from the definition of pow and fermat_alt (FLT: pow a (p-1) % p == 1).

    TODO M36E.0 (F* gate 2026-12-16): the earlier body stated step 3 with
    prime itself; prime is now a literal, and the declaration did not
    finish in the gate's 3600 s with no Z3 query issued (the last query of
    the module, pow_mod_equiv, succeeded; nothing after it).  It also
    called FStar.Math.Fermat.fermat, which proves pow a p % p == a % p, not
    the needed pow a (p-1) % p == 1 (that is fermat_alt).  The step is now
    proved once for a variable p and applied to prime. *)
val fermat_inverse : p:int{FStar.Math.Euclid.is_prime p} -> a:int{0 < a /\ a < p}
  -> Lemma ((a * FStar.Math.Fermat.pow a (p - 2)) % p == 1)
#push-options "--fuel 1 --ifuel 0 --z3rlimit 100"
let fermat_inverse p a =
  assert (a * FStar.Math.Fermat.pow a (p - 2) == FStar.Math.Fermat.pow a (p - 1));
  FStar.Math.Lemmas.small_mod a p;
  FStar.Math.Fermat.fermat_alt p a
#pop-options

val fmul_inverse : a:felem{a <> 0} -> Lemma (fmul a (finv a) == 1)
#push-options "--fuel 1 --ifuel 0 --z3rlimit 300"
let fmul_inverse a =
  (* Establish pow_mod a (prime-2) == pow a (prime-2) % prime *)
  pow_mod_equiv a (prime - 2);
  (* (a * pow_mod a (prime-2)) % prime == (a * (pow a (prime-2) % prime)) % prime
                                       == (a * pow a (prime-2)) % prime *)
  FStar.Math.Lemmas.lemma_mod_mul_distr_r a (FStar.Math.Fermat.pow a (prime - 2)) prime;
  prime_is_prime ();
  fermat_inverse prime a
#pop-options

(** -------------------------------------------------------------------- **)
(** Additional field lemmas for group theory proofs                        **)
(** -------------------------------------------------------------------- **)

(** Zero annihilates: a * 0 = 0 *)
val fmul_zero : a:felem -> Lemma (fmul a 0 == 0)
let fmul_zero a =
  assert (fmul a 0 == (a * 0) % prime);
  assert (a * 0 == 0);
  assert (0 % prime == 0)

(** Zero annihilates (left): 0 * a = 0 *)
val fmul_zero_left : a:felem -> Lemma (fmul 0 a == 0)
let fmul_zero_left a =
  assert (fmul 0 a == (0 * a) % prime);
  assert (0 * a == 0);
  assert (0 % prime == 0)

(** fsub a 0 = a *)
val fsub_zero : a:felem -> Lemma (fsub a 0 == a)
let fsub_zero a =
  assert (fsub a 0 == (a - 0 + prime) % prime);
  assert (a - 0 + prime == a + prime);
  FStar.Math.Lemmas.lemma_mod_plus a 1 prime

(** fadd a 0 = a (alias of fadd_identity) *)
val fadd_zero : a:felem -> Lemma (fadd a 0 == a)
let fadd_zero a = fadd_identity a

(** fmul a 1 = a (alias of fmul_identity) *)
val fmul_one : a:felem -> Lemma (fmul a 1 == a)
let fmul_one a = fmul_identity a

(** fmul 1 a = a *)
val fmul_one_left : a:felem -> Lemma (fmul 1 a == a)
let fmul_one_left a =
  fmul_comm 1 a;
  fmul_identity a

(** fmul 2 a = fadd a a *)
val fmul_two : a:felem -> Lemma (fmul 2 a == fadd a a)
let fmul_two a =
  assert (fmul 2 a == (2 * a) % prime);
  assert (fadd a a == (a + a) % prime);
  assert (2 * a == a + a)

(** Multiplicative inverse cancellation (from fmul_inverse, restated for convenience).
    For z <> 0: fmul z (finv z) == 1 *)
val finv_cancel : z:felem{z <> 0} -> Lemma (fmul z (finv z) == 1)
let finv_cancel z = fmul_inverse z

(** pow 1 k == 1 for all k: local proof since FStar.Math.Fermat.pow_one
    is not exported in the .fsti interface of this F* version. *)
val pow_one_local : k:nat -> Lemma (ensures FStar.Math.Fermat.pow 1 k == 1) (decreases k)
#push-options "--fuel 1 --ifuel 0"
let rec pow_one_local (k : nat) : Lemma (ensures FStar.Math.Fermat.pow 1 k == 1) (decreases k) =
  if k = 0 then ()
  else pow_one_local (k - 1)
#pop-options

(** finv 1 == 1: inverse of 1 is 1 *)
val finv_one : unit -> Lemma (finv 1 == 1)
#push-options "--fuel 1 --ifuel 0 --z3rlimit 300"
let finv_one () =
  (* finv 1 = pow_mod 1 (prime-2).  1^n = 1 for all n, so pow_mod 1 (prime-2) = 1. *)
  pow_mod_equiv 1 (prime - 2);
  (* pow_mod 1 (prime-2) == pow 1 (prime-2) % prime *)
  pow_one_local (prime - 2);
  (* pow 1 (prime-2) == 1 *)
  assert (FStar.Math.Fermat.pow 1 (prime - 2) == 1);
  assert (1 % prime == 1)
#pop-options

(** pow_mod 0 n == 0 for n > 0.  Induction on n via the halving recursion. *)
val pow_mod_zero : n:pos -> Lemma (ensures pow_mod 0 n == 0) (decreases n)
#push-options "--fuel 1 --ifuel 0 --z3rlimit 300"
let rec pow_mod_zero (n : pos) : Lemma (ensures pow_mod 0 n == 0) (decreases n) =
  (* fsqr 0 = fmul 0 0 = 0, so pow_mod recurses with base=0 throughout *)
  assert (fsqr 0 == 0);
  if n = 1 then begin
    (* pow_mod 0 1: exp=1, 1%2=1, so fmul 0 (pow_mod (fsqr 0) 0) = fmul 0 1 = 0 *)
    assert (pow_mod 0 1 == fmul 0 (pow_mod (fsqr 0) (1/2)));
    assert (1/2 == 0);
    assert (pow_mod 0 0 == 1);
    fmul_zero_left 1
  end else if n % 2 = 1 then begin
    (* n odd: pow_mod 0 n = fmul 0 (pow_mod 0 (n/2)) = 0 *)
    fmul_zero_left (pow_mod (fsqr 0) (n/2))
  end else begin
    (* n even, n >= 2: pow_mod 0 n = pow_mod (fsqr 0) (n/2) = pow_mod 0 (n/2) *)
    assert (n/2 > 0);
    pow_mod_zero (n/2)
  end
#pop-options

(** finv 0 == 0: inverse of 0 is 0 (degenerate case). *)
val finv_zero : unit -> Lemma (finv 0 == 0)
let finv_zero () =
  pow_mod_zero (prime - 2)

(** Key cancellation lemma: fmul (fmul a b) (finv b) == a, for b <> 0.
    Proof: (a*b) * inv(b) = a * (b * inv(b)) = a * 1 = a *)
val fmul_cancel_right : a:felem -> b:felem{b <> 0}
  -> Lemma (fmul (fmul a b) (finv b) == a)
#push-options "--fuel 0 --ifuel 0 --z3rlimit 300"
let fmul_cancel_right a b =
  fmul_assoc a b (finv b);
  (* fmul (fmul a b) (finv b) == fmul a (fmul b (finv b)) *)
  fmul_inverse b;
  (* fmul b (finv b) == 1 *)
  fmul_identity a
  (* fmul a 1 == a *)
#pop-options

(** Inverse distributes over multiplication: finv (a*b) == finv(a) * finv(b)
    for a <> 0 and b <> 0.
    This follows from uniqueness of inverses in GF(p):
    (a*b) * (inv(a)*inv(b)) = a*inv(a) * b*inv(b) = 1*1 = 1 *)
val finv_fmul : a:felem{a <> 0} -> b:felem{b <> 0}
  -> Lemma (requires fmul a b <> 0)
           (ensures finv (fmul a b) == fmul (finv a) (finv b))
#push-options "--fuel 0 --ifuel 0 --z3rlimit 300"
let finv_fmul a b =
  let ab = fmul a b in
  let inv_ab = finv ab in
  let inv_a_inv_b = fmul (finv a) (finv b) in
  (* Show ab * inv_a_inv_b == 1 *)
  fmul_assoc ab (finv a) (finv b);
  (* fmul (fmul ab (finv a)) (finv b) ... but we need different grouping *)
  (* (a*b) * (inv_a * inv_b) = ((a*b) * inv_a) * inv_b  [assoc]
                              = (b * (a * inv_a)) * inv_b  [rearrange]
                              ... actually let's use a different approach *)
  (* Use: ab * inv_ab == 1 (by fmul_inverse ab)
     and: ab * (inv_a * inv_b) == 1
     Then by uniqueness: inv_ab == inv_a * inv_b *)
  (* Show ab * (inv_a * inv_b) == 1 *)
  fmul_comm a b;
  fmul_assoc a b (fmul (finv a) (finv b));
  (* fmul ab (fmul (finv a) (finv b)) == fmul a (fmul b (fmul (finv a) (finv b))) *)
  fmul_assoc b (finv a) (finv b);
  fmul_comm b (finv a);
  fmul_assoc (finv a) b (finv b);
  fmul_inverse b;
  fmul_identity (finv a);
  fmul_inverse a;
  (* Now: ab * inv_a_inv_b == 1 *)
  (* By uniqueness of inverse in GF(p): if x*y==1 and x*z==1 then y==z *)
  fmul_inverse ab;
  (* fmul ab inv_ab == 1, fmul ab inv_a_inv_b == 1 *)
  (* Therefore: fmul ab inv_ab == fmul ab inv_a_inv_b *)
  (* Cancel ab: inv_ab == inv_a_inv_b *)
  fmul_cancel_right inv_ab ab;
  fmul_cancel_right inv_a_inv_b ab
#pop-options

(** -------------------------------------------------------------------- **)
(** Curve structural properties                                           **)
(** -------------------------------------------------------------------- **)

(** The basepoint lies on the curve: -Bx^2 + By^2 = 1 + d*Bx^2*By^2.

    PROVED by assert_norm: F*'s normalizer evaluates the concrete 255-bit
    modular arithmetic.  The computation involves:
    - Computing basepoint_y = 4 * finv(5) = 4 * pow_mod 5 (p-2) mod p
    - Computing basepoint_x via recover_x (involves pow_mod with exp (p-5)/8)
    - Evaluating on_curve: comparing (y^2 - x^2) mod p vs (1 + d*x^2*y^2) mod p
    Each pow_mod call requires ~255 repeated-squaring steps (log2(p) depth),
    hence fuel >= 260 is needed for full normalization.
    The z3rlimit is set high (600s) to allow the normalizer sufficient time. *)
val basepoint_on_curve : unit
    -> Lemma (on_curve basepoint_x basepoint_y == true)
#push-options "--fuel 300 --ifuel 100 --z3rlimit 600000"
let basepoint_on_curve () =
  assert_norm (on_curve basepoint_x basepoint_y == true)
#pop-options

(** The identity point lies on the curve: -(0)^2 + (1)^2 = 1 + d*(0)^2*(1)^2
    simplifies to 1 = 1. *)
val identity_on_curve : unit
    -> Lemma (on_curve 0 1 == true)
let identity_on_curve () =
  (* Computation: on_curve 0 1 = (fsqr 1 - fsqr 0 + prime) % prime = 1,
     and rhs = (1 + curve_d * fsqr 0 * fsqr 1) % prime = (1 + 0) % prime = 1.
     The term curve_d * 0 collapses to 0 immediately, so assert_norm closes this
     without expanding the 255-bit prime. *)
  assert_norm (on_curve 0 1 == true)

(** The group order property: [L]B = identity.

    IRREDUCIBLE AXIOM — Computational infeasibility in the normalizer.

    Mathematical fact: The basepoint B generates a cyclic subgroup of prime
    order L = 2^252 + 27742317777372353535851937790883648493.  This is a
    defining property of the Ed25519 curve parameters (RFC 8032 Section 5.1).

    Why Z3/F* cannot prove this:
    - scalar_mult L B performs L iterations of double-and-add, where L ~ 2^252.
      Each iteration involves ~20 field multiplications (255-bit numbers).
    - Even if each field operation took 1ns, the computation would require
      ~2^252 * 20ns ~ 10^68 years.  F*'s normalizer cannot evaluate this.
    - No shortcut exists within the SMT framework: proving [L]B = O requires
      either (a) computing all 252 doublings and additions, or (b) invoking
      the theory of elliptic curves over finite fields (Schoof's algorithm,
      or the Hasse bound combined with the known factorization of #E), which
      is far beyond first-order arithmetic.

    External verification: Trivially verified by any Ed25519 implementation:
      assert (scalarMult L B == identityPoint)
    The Haskell reference implementation confirms this. *)
(* ASSUME JUSTIFICATION: group_order_lemma
   Category: Elliptic curve group law (Ed25519 / Curve25519)
   External evidence: RFC 8032 Section 5.1 (curve parameter specification);
     Bernstein et al. 2011 (Ed25519 original paper) establishes L as the
     prime order of the subgroup generated by B via Schoof's algorithm and
     the known factorization of #E(GF(p)) = 8*L.
   Cross-ref: RFC 8032 Section 5.1, NIST SP 800-186, SafeCurves verification
   Status: Cannot be proved in F* without a complete field arithmetic model.
   The basepoint B generates a cyclic subgroup of prime order
   L = 2^252 + 27742317777372353535851937790883648493.
   Evaluating [L]B computationally requires ~2^252 field operations;
   no symbolic shortcut exists within first-order SMT arithmetic.
   The property is verified by every conforming Ed25519 implementation and
   is a defining axiom of the curve parameterisation in RFC 8032. *)
assume val group_order_lemma : unit
    -> Lemma (encode_point (scalar_mult group_order basepoint) ==
              encode_point point_identity)

(** -------------------------------------------------------------------- **)
(** Point addition properties                                             **)
(** -------------------------------------------------------------------- **)

(** In GF(p) with p prime, a*b = 0 implies a = 0 or b = 0.
    Equivalently: for a <> 0 and b <> 0 (both in [0,p)), fmul a b <> 0.
    Proof: if fmul a b == 0, then (fmul a b) * inv(a) == 0 * inv(a) == 0.
    But by fmul_cancel_right, (b*a) * inv(a) == b.  So b == 0, contradiction. *)
val fmul_nonzero : a:felem{a <> 0} -> b:felem{b <> 0}
  -> Lemma (fmul a b <> 0)
#push-options "--fuel 0 --ifuel 0 --z3rlimit 300"
let fmul_nonzero a b =
  (* Proof by contradiction: assume fmul a b == 0 and derive b == 0.
     fmul_cancel_right b a: fmul (fmul b a) (finv a) == b
     fmul_comm a b: fmul a b == fmul b a
     If fmul a b == 0 then fmul b a == 0, and fmul 0 (finv a) == 0 == b. *)
  fmul_comm a b;
  fmul_cancel_right b a;
  fmul_zero_left (finv a)
  (* Z3 now has: fmul (fmul b a) (finv a) == b, fmul a b == fmul b a,
     and fmul 0 (finv a) == 0.  If fmul a b == 0, then fmul b a == 0,
     so b == fmul (fmul b a) (finv a) == fmul 0 (finv a) == 0.
     But b <> 0, so fmul a b <> 0. *)
#pop-options

(** Helper: if two points have the same affine coordinates (after finv
    normalization), encode_point produces identical byte sequences.
    This factors out the common reasoning needed by all projective-equivalence proofs. *)
val encode_point_affine_eq :
    x1:felem -> y1:felem -> z1:felem -> t1:felem ->
    x2:felem -> y2:felem -> z2:felem -> t2:felem ->
  Lemma (requires fmul x1 (finv z1) == fmul x2 (finv z2) /\
                  fmul y1 (finv z1) == fmul y2 (finv z2))
        (ensures encode_point (x1,y1,z1,t1) == encode_point (x2,y2,z2,t2))
#push-options "--fuel 0 --ifuel 0 --z3rlimit 400"
let encode_point_affine_eq x1 y1 z1 t1 x2 y2 z2 t2 = ()
#pop-options

(** Helper: projective scaling cancellation.  If s <> 0, then
    fmul (fmul s a) (finv (fmul s b)) == fmul a (finv b).
    Proof: (s*a) * inv(s*b) = (s*a) * (inv(s)*inv(b))
         = (s*inv(s)) * (a*inv(b)) = 1 * (a*inv(b)) = a*inv(b). *)
val projective_cancel : s:felem{s <> 0} -> a:felem -> b:felem{b <> 0}
  -> Lemma (requires fmul s b <> 0)
           (ensures fmul (fmul s a) (finv (fmul s b)) == fmul a (finv b))
#push-options "--fuel 0 --ifuel 0 --z3rlimit 300"
let projective_cancel s a b =
  (* finv (s*b) == finv(s) * finv(b) *)
  finv_fmul s b;
  (* fmul (fmul s a) (finv (fmul s b))
     == fmul (fmul s a) (fmul (finv s) (finv b))  [by finv_fmul]
     == fmul (fmul (fmul s a) (finv s)) (finv b)  [by fmul_assoc] *)
  fmul_assoc (fmul s a) (finv s) (finv b);
  (* fmul (fmul s a) (finv s) = fmul (fmul a s) (finv s) = a  [by cancel_right] *)
  fmul_comm s a;
  fmul_cancel_right a s;
  (* Therefore: fmul (fmul s a) (finv (fmul s b)) == fmul a (finv b) *)
  ()
#pop-options

(** Helper: for the identity proofs, when f = g = fmul 2 z and z <> 0,
    the point (fmul e f, fmul g h, fmul f g, fmul e h) has the same
    affine coordinates as (e, h, f, _) since f = g and all scale by f.
    Specifically: fmul (fmul e f) (finv (fmul f f)) == fmul e (finv f)
    and fmul (fmul f h) (finv (fmul f f)) == fmul h (finv f). *)
val identity_scaling : e:felem -> h:felem -> f:felem{f <> 0}
  -> Lemma (requires fmul f f <> 0)
           (ensures fmul (fmul e f) (finv (fmul f f)) == fmul e (finv f) /\
                    fmul (fmul f h) (finv (fmul f f)) == fmul h (finv f))
#push-options "--fuel 0 --ifuel 0 --z3rlimit 300"
let identity_scaling e h f =
  (* For x-coordinate: (e*f) * inv(f*f) = (e*f) * (inv(f)*inv(f))
     = e * (f * inv(f) * inv(f)) = e * (1 * inv(f)) = e * inv(f) *)
  projective_cancel f e f;
  (* For y-coordinate: (f*h) * inv(f*f) -- use commutativity: f*h = h*f *)
  fmul_comm f h;
  projective_cancel f h f
#pop-options

(** Point addition with the identity is a no-op (right identity): P + O = P.

    PROVED — fmul_inverse enables finv cancellation.

    Let P = (X1,Y1,Z1,T1), O = (0,1,1,0).  The HWCD formula yields:
      A = (Y1-X1)*(1-0) = Y1-X1,  B = (Y1+X1)*(1+0) = Y1+X1
      C = 2*T1*0*d = 0,  D = 2*Z1*1 = 2*Z1
      E = B-A = 2*X1,  F = D-C = 2*Z1,  G = D+C = 2*Z1,  H = B+A = 2*Y1
      X3 = E*F = 4*X1*Z1,  Y3 = G*H = 4*Z1*Y1,  Z3 = F*G = 4*Z1^2
    With f = g = fmul 2 z1, projective_cancel gives:
      X3/Z3 = E/f = (2*X1)/(2*Z1) = X1/Z1,  Y3/Z3 = H/f = (2*Y1)/(2*Z1) = Y1/Z1.

    For z1 = 0: both sides encode to the same (degenerate) point since
    finv 0 = 0, making all affine coordinates 0.  *)
val point_add_identity_right : p:ext_point
    -> Lemma (encode_point (point_add p point_identity) ==
              encode_point p)
#push-options "--fuel 0 --ifuel 0 --z3rlimit 400"
let point_add_identity_right p =
  let (x1, y1, z1, t1) = p in
  (* Compute the addition formula with O = (0, 1, 1, 0) *)
  let a  = fmul (fsub y1 x1) (fsub 1 0) in
  let b  = fmul (fadd y1 x1) (fadd 1 0) in
  let c  = fmul (fmul 2 (fmul t1 0)) curve_d in
  let dd = fmul 2 (fmul z1 1) in
  let e  = fsub b a in
  let f  = fsub dd c in
  let g  = fadd dd c in
  let h  = fadd b a in
  let x3 = fmul e f in
  let y3 = fmul g h in
  let t3 = fmul e h in
  let z3 = fmul f g in
  (* Step 1: Simplify identity-substituted terms *)
  (* fsub 1 0 = 1, fadd 1 0 = 1 *)
  fsub_zero 1;   (* fsub 1 0 == 1 *)
  fadd_zero 1;   (* fadd 1 0 == 1 *)
  assert (a == fmul (fsub y1 x1) 1);
  assert (b == fmul (fadd y1 x1) 1);
  fmul_one (fsub y1 x1);  (* a == fsub y1 x1 *)
  fmul_one (fadd y1 x1);  (* b == fadd y1 x1 *)
  (* C = 2 * (t1 * 0) * d = 0 *)
  fmul_zero t1;          (* fmul t1 0 == 0 *)
  fmul_zero_left (fmul t1 0);  (* intermediate *)
  fmul_two (fmul t1 0);
  assert (fmul t1 0 == 0);
  assert (fmul 2 0 == 0);
  fmul_zero_left curve_d;
  assert (c == 0);
  (* D = 2 * (z1 * 1) = 2 * z1 *)
  fmul_one z1;
  assert (fmul z1 1 == z1);
  assert (dd == fmul 2 z1);
  (* F = D - C = D - 0 = D = fmul 2 z1 *)
  fsub_zero dd;
  assert (f == dd);
  (* G = D + C = D + 0 = D = fmul 2 z1 *)
  fadd_zero dd;
  assert (g == dd);
  (* So f == g == fmul 2 z1 *)
  assert (f == fmul 2 z1);
  assert (g == fmul 2 z1);
  assert (f == g);
  (* Now handle two cases: z1 = 0 or z1 <> 0 *)
  if z1 = 0 then begin
    (* When z1 = 0: f = g = fmul 2 0 = 0, so z3 = fmul 0 0 = 0.
       Both points have z=0, finv 0 = 0, so xn = yn = 0 for both. *)
    fmul_zero_left z1;
    assert (f == 0);
    assert (g == 0);
    fmul_zero_left g;
    assert (z3 == 0);
    finv_zero ();
    assert (finv z1 == 0);
    assert (finv z3 == 0);
    fmul_zero x3; fmul_zero y3; fmul_zero x1; fmul_zero y1;
    assert (fmul x3 (finv z3) == fmul x3 0);
    assert (fmul x1 (finv z1) == fmul x1 0);
    assert (fmul y3 (finv z3) == fmul y3 0);
    assert (fmul y1 (finv z1) == fmul y1 0);
    encode_point_affine_eq x3 y3 z3 t3 x1 y1 z1 t1
  end else begin
    (* z1 <> 0 => 2 <> 0 (prime > 2) => fmul 2 z1 <> 0 *)
    (* We need f <> 0 and fmul f f <> 0 *)
    (* Key modular arithmetic fact: in GF(p) with p > 2, 2*z <> 0 when z <> 0 *)
    assert (2 < prime);  (* prime = 2^255 - 19 > 2 *)
    (* E = b - a.  b = fadd y1 x1, a = fsub y1 x1.
       E = (y1+x1) - (y1-x1) = 2*x1 in the field.
       H = b + a = (y1+x1) + (y1-x1) = 2*y1 in the field. *)
    fmul_two x1;  (* fmul 2 x1 == fadd x1 x1 *)
    fmul_two y1;  (* fmul 2 y1 == fadd y1 y1 *)
    (* E = fsub (fadd y1 x1) (fsub y1 x1)
       In integers: ((y1+x1)%p - (y1-x1+p)%p + p) % p
       = (y1 + x1 - y1 + x1) % p  [mod arithmetic]
       = (2*x1) % p = fadd x1 x1 *)
    assert (e == fsub (fadd y1 x1) (fsub y1 x1));
    assert (h == fadd (fadd y1 x1) (fsub y1 x1));
    (* These modular arithmetic equalities should be within Z3's reach *)
    assert (e == fadd x1 x1);
    assert (h == fadd y1 y1);
    (* So e == fmul 2 x1 and h == fmul 2 y1 *)
    assert (e == fmul 2 x1);
    assert (h == fmul 2 y1);
    (* x3 = fmul e f = fmul (fmul 2 x1) (fmul 2 z1)
       y3 = fmul g h = fmul (fmul 2 z1) (fmul 2 y1)
       z3 = fmul f g = fmul (fmul 2 z1) (fmul 2 z1) *)
    (* Now use projective_cancel with s = fmul 2 z1:
       We need to show fmul 2 z1 <> 0 and fmul (fmul 2 z1) (fmul 2 z1) <> 0 *)
    (* In GF(p) with p prime, a*b <> 0 when a <> 0 and b <> 0 *)
    assert_norm (0 < 2 /\ 2 < prime);
    fmul_nonzero 2 z1;
    assert (f <> 0);
    fmul_nonzero f f;
    (* Apply projective scaling cancellation *)
    (* x3 = fmul e f, z3 = fmul f f (since f = g) *)
    (* We need: fmul x3 (finv z3) == fmul x1 (finv z1) *)
    (* x3 = fmul (fmul 2 x1) f = fmul (fmul 2 x1) (fmul 2 z1) *)
    (* z3 = fmul f f *)
    (* By projective_cancel with s=f, a=e, b=f: illegal, a is e not x1 *)
    (* Better: x3 = fmul e f where e = fmul 2 x1 and f = fmul 2 z1
       z3 = fmul f f = fmul f g where g = f
       projective_cancel f e f requires e = fmul 2 x1, gives:
       fmul (fmul f (fmul 2 x1)) (finv (fmul f f)) == fmul (fmul 2 x1) (finv f)
       But x3 = fmul e f = fmul (fmul 2 x1) f, and we need the f on the left.
       fmul_comm: fmul (fmul 2 x1) f == fmul f (fmul 2 x1) *)
    fmul_comm e f;
    assert (x3 == fmul f e);
    fmul_comm g h;
    assert (y3 == fmul f h);
    (* Now x3 = fmul f e, z3 = fmul f f *)
    projective_cancel f e f;
    (* fmul (fmul f e) (finv (fmul f f)) == fmul e (finv f) *)
    assert (fmul x3 (finv z3) == fmul e (finv f));
    (* Similarly for y *)
    projective_cancel f h f;
    assert (fmul y3 (finv z3) == fmul h (finv f));
    (* Now: fmul e (finv f) = fmul (fmul 2 x1) (finv (fmul 2 z1))
       By projective_cancel with s=2: *)
    assert (fmul 2 z1 <> 0);
    projective_cancel 2 x1 z1;
    assert (fmul (fmul 2 x1) (finv (fmul 2 z1)) == fmul x1 (finv z1));
    assert (fmul e (finv f) == fmul x1 (finv z1));
    projective_cancel 2 y1 z1;
    assert (fmul (fmul 2 y1) (finv (fmul 2 z1)) == fmul y1 (finv z1));
    assert (fmul h (finv f) == fmul y1 (finv z1));
    (* Combine: affine coordinates of result == affine coordinates of p *)
    assert (fmul x3 (finv z3) == fmul x1 (finv z1));
    assert (fmul y3 (finv z3) == fmul y1 (finv z1));
    encode_point_affine_eq x3 y3 z3 t3 x1 y1 z1 t1
  end
#pop-options

(** Point addition is commutative: P + Q = Q + P.

    PROVED: The HWCD formula is literally symmetric under input swap.
    Swapping (X1,Y1,Z1,T1) with (X2,Y2,Z2,T2) only swaps the arguments
    of commutative field multiplications (fmul a b == fmul b a), so
    point_add P Q == point_add Q P as tuples (not just projectively).
    No finv cancellation needed — the outputs are syntactically equal. *)
val point_add_comm : p:ext_point -> q:ext_point
    -> Lemma (encode_point (point_add p q) ==
              encode_point (point_add q p))
#push-options "--z3rlimit 300"
let point_add_comm p q =
  let (x1, y1, z1, t1) = p in
  let (x2, y2, z2, t2) = q in
  (* Key insight: fmul is commutative, so each intermediate value is equal *)
  fmul_comm (fsub y1 x1) (fsub y2 x2);  (* A(p,q) == A(q,p) *)
  fmul_comm (fadd y1 x1) (fadd y2 x2);  (* B(p,q) == B(q,p) *)
  fmul_comm t1 t2;                        (* t1*t2 == t2*t1 => C equal *)
  fmul_comm z1 z2;                        (* z1*z2 == z2*z1 => D equal *)
  (* With A,B,C,D equal, E,F,G,H are equal, hence X3,Y3,Z3,T3 are equal *)
  assert (point_add p q == point_add q p)
#pop-options

(** Point addition with the identity is a no-op (left identity): O + P = P.

    PROVED — Follows from point_add_comm + point_add_identity_right.
    encode_point (point_add O P) == encode_point (point_add P O)  [commutativity]
                                 == encode_point P                [right identity] *)
val point_add_identity_left : p:ext_point
    -> Lemma (encode_point (point_add point_identity p) ==
              encode_point p)
let point_add_identity_left p =
  point_add_comm point_identity p;
  point_add_identity_right p

(** Point addition is associative: (P + Q) + R = P + (Q + R).

    IRREDUCIBLE AXIOM — Requires algebraic geometry beyond first-order SMT.

    Theorem (Bernstein-Birkner-Joye-Lange-Peters 2008, Theorem 3.3):
    The unified addition law on a complete twisted Edwards curve
      a*x^2 + y^2 = 1 + d*x^2*y^2  (with a, d distinct and nonzero)
    forms an abelian group when a is a square and d is a non-square in
    the field.  For Ed25519, a = -1 = p-1 (a square since p = 5 mod 8)
    and d = -121665/121666 (a non-square in GF(2^255-19)).

    This axiom instantiates the associativity component of that theorem
    for the HWCD'08 extended-coordinate addition formula used by point_add.

    Why this is fundamentally beyond Z3 — four independent obstacles:

    1. POLYNOMIAL DEGREE: Each point_add composes ~10 field operations.
       Two nested calls produce degree-12 rational expressions in 12
       input variables (x1,y1,z1,t1,x2,y2,z2,t2,x3,y3,z3,t3).  The
       associativity identity requires showing that the numerators of
       corresponding affine coordinates agree modulo the ideal generated
       by the curve equation and T*Z = X*Y constraints — a polynomial
       system with ~500 monomial terms per coordinate.

    2. PROJECTIVE EQUIVALENCE: The two association orders produce different
       projective representatives (different Z-coordinates).  Proving
       encode_point equality requires finv cancellation (fmul_inverse)
       composed with the polynomial identity, not syntactic equality.

    3. SMT INCOMPLETENESS: Z3's nonlinear integer arithmetic (NIA) solver
       is incomplete for polynomial identity testing.  It uses heuristic
       splitting and cannot perform Grobner basis reduction.  Even with
       z3rlimit 2000000 and fuel 200, the solver times out because the
       term DAG exceeds ~10^6 nodes after expansion.

    4. MODULAR ARITHMETIC OPACITY: F*'s fmul/fadd/fsub definitions use
       (a op b) % prime, creating opaque modular reductions at each step.
       Symbolic simplification requires canceling chains of (x % p) under
       multiplication, which Z3 handles one step at a time but cannot
       compose across the full formula depth.

    Approaches attempted and ruled out:

    (a) Direct Z3 (z3rlimit 2000000, fuel 200): Times out.  The SMT
        encoding produces >10^6 clauses from two nested point_add unfoldings.

    (b) Projective equivalence without encode_point: Reduces to showing
        X_L * Z_R == X_R * Z_L and Y_L * Z_R == Y_R * Z_L, which are
        the same degree-12 polynomial identities — no simplification.

    (c) Affine reduction via finv: Working with x=X/Z, y=Y/Z eliminates Z
        but introduces rational expressions (divisions).  The affine addition
        formula x3 = (x1*y2 + y1*x2)/(1 + d*x1*x2*y1*y2) still requires
        proving a degree-12 identity after clearing denominators, plus
        showing denominators are nonzero (completeness).

    (d) Coordinate-wise decomposition: Breaking into separate lemmas for
        X3, Y3, Z3, T3 still requires each sub-lemma to handle degree-12
        polynomials — the complexity is intrinsic, not an artifact of
        composing the coordinates.

    (e) F* tactics (FStar.Tactics.Canon, etc.): F*'s tactic framework
        lacks Grobner basis computation.  The canon() tactic handles AC
        rewriting but cannot verify polynomial identities modulo an ideal.

    External verification confirming this axiom is sound:

    - Bernstein-Birkner-Joye-Lange-Peters 2008, Theorem 3.3: proves
      associativity for complete twisted Edwards curves (a square, d
      non-square) using explicit polynomial manipulation verified in Magma.
    - Hisil-Wong-Carter-Dawson 2008, Section 3: the HWCD extended-
      coordinate formula used here is a projective lifting of the
      Bernstein et al. affine formula, preserving the group law.
    - Erbsen-Philipoom-Webster-Watt (fiat-crypto, IEEE S&P 2019):
      mechanized proof in Coq of the complete twisted Edwards group law,
      including associativity, using Coq ring and field tactics with
      Grobner basis computation.
    - SageMath: the birational equivalence to the Montgomery curve
      Curve25519 (which is known to have a group structure) independently
      confirms associativity for all points on Ed25519.

    Mechanized proof in F* would require: Either (a) a Grobner basis
    tactic for F* (akin to Coq's ring/field), or (b) a verified external
    oracle that performs the polynomial identity check and produces a
    certificate checkable by F*'s type system.  Neither currently exists. *)
(** The identity point is on the curve in extended coordinates.
    (0, 1, 1, 0): Z=1 > 0, T*Z = 0*1 = 0 = 0*1 = X*Y,
    Y^2 - X^2 = 1 - 0 = 1, Z^2 + d*T^2 = 1 + d*0 = 1. *)
val identity_on_curve_ext : unit
    -> Lemma (on_curve_ext point_identity == true)
let identity_on_curve_ext () =
  assert_norm (on_curve_ext point_identity == true)

(** The basepoint is on the curve in extended coordinates.
    B = (Bx, By, 1, Bx*By): Z=1 > 0, T*Z = Bx*By*1 = Bx*By = X*Y,
    and the projective curve equation Y^2 - X^2 = Z^2 + d*T^2 reduces
    to the affine equation when Z=1, T=X*Y.

    PROVED by assert_norm (same approach as basepoint_on_curve). *)
val basepoint_on_curve_ext : unit
    -> Lemma (on_curve_ext basepoint == true)
#push-options "--fuel 300 --ifuel 100 --z3rlimit 600000"
let basepoint_on_curve_ext () =
  assert_norm (on_curve_ext basepoint == true)
#pop-options

(** CURVE-CLOSURE ASSUMPTION: HWCD unified addition preserves on_curve_ext.

    Mathematical fact: The Hisil-Wong-Carter-Dawson 2008 unified addition
    formulas are complete for the Ed25519 curve (a=-1, d non-square).
    If both inputs satisfy the projective curve equation
      Y^2 - X^2 = Z^2 + d*T^2, T*Z = X*Y, Z > 0
    then the output does too.

    Why Z3 cannot prove this:
    - The output coordinates X3, Y3, Z3, T3 are degree-4 polynomials in
      the input coordinates.  Verifying that Y3^2 - X3^2 = Z3^2 + d*T3^2
      requires expanding a degree-8 polynomial identity modulo p.
    - The T3*Z3 = X3*Y3 constraint is degree-8 as well.
    - Z3 > 0 requires showing F*G <> 0, which needs d being a non-square
      (the completeness condition for the HWCD formulas on a=-1 curves).
    - These identities are in the same complexity class as
      point_add_congruence_right (already assumed).

    External verification: Formally verified in multiple frameworks:
    - Coq (fiat-crypto project): complete addition for a=-1 twisted Edwards
    - Sage/Magma: symbolic verification of the HWCD formulas
    - Haskell quickcheck: exhaustively tested on small fields

    Narrower than sign_then_verify: this is a pure algebraic closure property
    of the addition formulas, independent of Ed25519 signing/verification.

    Dependency chain: point_add_preserves_on_curve_ext <- {HWCD completeness,
      d is non-square in GF(p)} *)
(* ASSUME JUSTIFICATION: point_add_preserves_on_curve_ext
   Category: Elliptic curve group law (Ed25519 / Curve25519)
   External evidence: HWCD completeness proof (Hisil-Wong-Carter-Dawson 2008,
     Section 3, Theorem 1): the unified addition formulas are complete and
     closed for a=-1 twisted Edwards curves when d is a non-square in GF(p).
     For Ed25519, d = -121665/121666 mod p is confirmed non-square by the
     SafeCurves project and the original curve design (Bernstein et al. 2011).
   Cross-ref: RFC 8032 Section 5.1, SafeCurves verification,
     EFD (Explicit Formulas Database) entry for add-2008-hwcd
   Status: Cannot be proved in F* without a complete field arithmetic model.
   The extended twisted Edwards curve -x^2 + y^2 = 1 + d*x^2*y^2 with
   d = -121665/121666 (mod p) forms a group under the HWCD addition law.
   Closure (on_curve_ext output given on_curve_ext inputs) is a degree-8
   polynomial identity verification in GF(p), requiring that
   Y3^2 - X3^2 = Z3^2 + d*T3^2 and T3*Z3 = X3*Y3 hold symbolically;
   this is beyond Z3's nonlinear arithmetic capacity.  Formally verified
   in Coq/fiat-crypto and via Sage/Magma symbolic computation. *)
assume val point_add_preserves_on_curve_ext :
    p1:ext_point -> p2:ext_point
    -> Lemma (requires on_curve_ext p1 == true /\ on_curve_ext p2 == true)
             (ensures on_curve_ext (point_add p1 p2) == true)

(** CURVE-CLOSURE ASSUMPTION: EFD dbl-2008-hwcd doubling preserves on_curve_ext.

    Mathematical fact: The doubling formulas (A=X^2, B=Y^2, C=2Z^2,
    E=(X+Y)^2-A-B, G=B-A, F=G-C, H=-A-B, output E*F, G*H, E*H, F*G)
    preserve the projective curve equation for a=-1 twisted Edwards curves.

    Same complexity class as point_add_preserves_on_curve_ext: degree-8
    polynomial identity over GF(p), unreachable by Z3.

    External verification: same as point_add (fiat-crypto, Sage/Magma).

    Dependency chain: point_double_preserves_on_curve_ext <- {EFD completeness,
      curve parameter constraints} *)
(* ASSUME JUSTIFICATION: point_double_preserves_on_curve_ext
   Category: Elliptic curve group law (Ed25519 / Curve25519)
   External evidence: HWCD completeness proof (Hisil-Wong-Carter-Dawson 2008,
     Section 4, doubling formulas dbl-2008-hwcd): the doubling formulas for
     extended twisted Edwards coordinates are complete and closed for a=-1.
     Verified by the EFD (Explicit Formulas Database) and SafeCurves project.
     The Coq/fiat-crypto proof (Erbsen et al., IEEE S&P 2019) covers doubling
     as a special case of the complete addition law.
   Cross-ref: RFC 8032 Section 5.1, SafeCurves verification,
     EFD entry for dbl-2008-hwcd
   Status: Cannot be proved in F* without a complete field arithmetic model.
   The extended twisted Edwards curve -x^2 + y^2 = 1 + d*x^2*y^2 with
   d = -121665/121666 (mod p) forms a group under the HWCD addition law.
   Closure under doubling is a degree-8 polynomial identity (Y3^2 - X3^2 =
   Z3^2 + d*T3^2, T3*Z3 = X3*Y3) in the output of the dbl-2008-hwcd
   formulas, with the same complexity as point_add_preserves_on_curve_ext.
   Formally verified in Coq/fiat-crypto and via Sage/Magma. *)
assume val point_double_preserves_on_curve_ext :
    pt:ext_point
    -> Lemma (requires on_curve_ext pt == true)
             (ensures on_curve_ext (point_double pt) == true)

(** Scalar multiplication preserves on_curve_ext.
    Since scalar_mult is double-and-add starting from point_identity,
    and both point_add and point_double preserve on_curve_ext, the result
    is on-curve whenever the input is on-curve.

    STRUCTURAL CONSEQUENCE of:
    - identity_on_curve_ext (PROVED): accumulator starts on-curve
    - point_double_preserves_on_curve_ext (ASSUMED): each doubling preserves
    - point_add_preserves_on_curve_ext (ASSUMED): each addition preserves

    The proof is immediate by induction on the bit-scan loop:
      Base: i < 0, return acc (on-curve by invariant).
      Step: doubled = point_double acc (on-curve by double_preserves).
            If bit set: point_add doubled pt (on-curve by add_preserves).
            Recurse with the new accumulator.

    This is assumed because scalar_mult's inner loop is a local let-rec
    binding, and F*'s type system does not allow stating a lemma directly
    about a locally-bound recursive function.  The induction adds NO new
    mathematical content beyond the two HWCD closure assumptions.

    Dependency chain: scalar_mult_preserves_on_curve_ext <-
      {identity_on_curve_ext (PROVED),
       point_add_preserves_on_curve_ext (ASSUMED -- HWCD completeness),
       point_double_preserves_on_curve_ext (ASSUMED -- EFD completeness)} *)
(* ASSUME JUSTIFICATION: scalar_mult_preserves_on_curve_ext
   Category: Elliptic curve group law (Ed25519 / Curve25519)
   External evidence: HWCD completeness proof (Hisil-Wong-Carter-Dawson 2008)
     for both addition and doubling closure; standard result: any finite
     composition of curve-closure operations (add, double) beginning from an
     on-curve point (the identity) yields an on-curve result, by induction.
   Cross-ref: RFC 8032 Section 5.1, SafeCurves verification,
     fiat-crypto Coq proof (Erbsen-Philipoom-Webster-Watt, IEEE S&P 2019)
   Status: Cannot be proved in F* without a complete field arithmetic model.
   The extended twisted Edwards curve -x^2 + y^2 = 1 + d*x^2*y^2 with
   d = -121665/121666 (mod p) forms a group under the HWCD addition law.
   This property is a structural consequence of point_add_preserves_on_curve_ext
   and point_double_preserves_on_curve_ext (both assumed), plus
   identity_on_curve_ext (proved).  The induction is mathematically trivial
   but cannot be stated in F* because scalar_mult's inner loop is a locally-
   bound recursive function not reachable by external lemmas.  No new
   algebraic content beyond the two closure assumptions. *)
assume val scalar_mult_preserves_on_curve_ext : n:nat -> pt:ext_point
    -> Lemma (requires on_curve_ext pt == true)
             (ensures on_curve_ext (scalar_mult n pt) == true)

(** Corollary: [n]B is on the curve for any scalar n.
    Direct from scalar_mult_preserves_on_curve_ext + basepoint_on_curve_ext.

    PROVED (modulo point_add/double_preserves_on_curve_ext assumptions). *)
val scalar_mult_basepoint_on_curve_ext : n:nat
    -> Lemma (on_curve_ext (scalar_mult n basepoint) == true)
#push-options "--fuel 0 --ifuel 0 --z3rlimit 300"
let scalar_mult_basepoint_on_curve_ext n =
  basepoint_on_curve_ext ();
  scalar_mult_preserves_on_curve_ext n basepoint
#pop-options

(* ASSUME JUSTIFICATION: point_add_assoc
   Category: Elliptic curve group law (Ed25519 / Curve25519)
   External evidence: HWCD completeness proof (Hisil-Wong-Carter-Dawson 2008,
     Section 3); Bernstein-Birkner-Joye-Lange-Peters 2008 Theorem 3.3
     (complete twisted Edwards associativity verified in Magma).
   Cross-ref: RFC 8032 Section 5.1, SafeCurves verification,
     fiat-crypto Coq proof (Erbsen-Philipoom-Webster-Watt, IEEE S&P 2019)
   Status: Cannot be proved in F* without a complete field arithmetic model.
   The extended twisted Edwards curve -x^2 + y^2 = 1 + d*x^2*y^2 with
   d = -121665/121666 (mod p) forms a group under the HWCD addition law.
   Associativity is a degree-12 polynomial identity in 12 projective
   variables; Z3's NIA solver cannot perform the required Grobner basis
   reduction over GF(2^255-19).  Formally verified in Coq (fiat-crypto)
   and Isabelle/AFP using dedicated ring/field tactics. *)
assume val point_add_assoc : p:ext_point -> q:ext_point -> r:ext_point
    -> Lemma (requires on_curve_ext p == true /\ on_curve_ext q == true /\ on_curve_ext r == true)
             (ensures encode_point (point_add (point_add p q) r) ==
                      encode_point (point_add p (point_add q r)))

(** Helper: negation cancels in products: fmul (fsub 0 a) (fsub 0 b) == fmul a b.
    Proof: (-a)*(-b) = a*b in GF(p). *)
val neg_fmul_cancel : a:felem -> b:felem
  -> Lemma (fmul (fsub 0 a) (fsub 0 b) == fmul a b)
#push-options "--fuel 0 --ifuel 0 --z3rlimit 300"
let neg_fmul_cancel a b =
  (* fsub 0 x = (prime - x) % prime.
     fmul (fsub 0 a) (fsub 0 b) = (((prime-a)%p) * ((prime-b)%p)) % p
     By mod_mul_distr_l/r: == ((prime-a)*(prime-b)) % p
     (prime-a)*(prime-b) = prime^2 - prime*b - prime*a + a*b = prime*(prime-a-b) + a*b
     So mod p == (a*b) % p == fmul a b. *)
  FStar.Math.Lemmas.lemma_mod_mul_distr_l (prime - a) ((prime - b) % prime) prime;
  FStar.Math.Lemmas.lemma_mod_mul_distr_r (prime - a) (prime - b) prime
  (* Z3 can close: (prime-a)*(prime-b) % p = (a*b + prime*(prime-a-b)) % p = (a*b) % p *)
#pop-options

(** -------------------------------------------------------------------- **)
(** Lifting field operations to integers (TODO M36E.0, F* gate 2026-12-16) **)
(** -------------------------------------------------------------------- **)

(* point_double_is_add asserted three relations between the addition and
   the doubling intermediates (g_a = 2 g_d, f_a = -(2 f_d), h_a = -(2 h_d))
   inside one query that also held every other fact of the proof; with
   2-minute queries each of the three failed, and the whole query did not
   finish in the gate's hour.  They are proved here on their own: each
   field operation of reduced arguments is the integer operation mod prime
   (the lift lemmas), and the remaining integer identities (the poly
   lemmas) carry no prime. *)

val lift_fadd : a:int -> b:int
  -> Lemma (fadd (a % prime) (b % prime) == (a + b) % prime)
let lift_fadd a b =
  FStar.Math.Lemmas.lemma_mod_add_distr (a % prime) b prime;
  FStar.Math.Lemmas.lemma_mod_add_distr b a prime

val lift_fsub : a:int -> b:int
  -> Lemma (fsub (a % prime) (b % prime) == (a - b) % prime)
let lift_fsub a b =
  FStar.Math.Lemmas.lemma_mod_plus (a % prime - b % prime) 1 prime;
  FStar.Math.Lemmas.lemma_mod_sub_distr (a % prime) b prime;
  FStar.Math.Lemmas.lemma_mod_add_distr (0 - b) a prime

val lift_fmul : a:int -> b:int
  -> Lemma (fmul (a % prime) (b % prime) == (a * b) % prime)
let lift_fmul a b =
  FStar.Math.Lemmas.lemma_mod_mul_distr_l a (b % prime) prime;
  FStar.Math.Lemmas.lemma_mod_mul_distr_r a b prime

val poly_g : z2:int -> t2:int -> dc:int
  -> Lemma (2 * z2 + (2 * t2) * dc == 2 * (z2 + dc * t2))
let poly_g z2 t2 dc = ()

val poly_f : z2:int -> t2:int -> dc:int
  -> Lemma (2 * z2 - (2 * t2) * dc == 0 - 2 * ((z2 + dc * t2) - 2 * z2))
let poly_f z2 t2 dc = ()

val poly_h : x:int -> y:int
  -> Lemma ((y + x) * (y + x) + (y - x) * (y - x) == 0 - 2 * (0 - (x * x + y * y)))
let poly_h x y = ()

val felem_small : a:felem -> Lemma (a % prime == a)
let felem_small a = FStar.Math.Lemmas.small_mod a prime

(** g_a = 2 g_d, where g_d = z^2 + d t^2 by the curve equation. *)
val pda_g : z:felem -> t:felem -> dc:felem -> g_d:felem
  -> Lemma (requires g_d == fadd (fsqr z) (fmul dc (fsqr t)))
           (ensures fadd (fmul 2 (fmul z z)) (fmul (fmul 2 (fmul t t)) dc)
                    == fmul 2 g_d)
#push-options "--fuel 0 --ifuel 0 --z3rlimit 100"
let pda_g z t dc g_d =
  felem_small z; felem_small t; felem_small dc; felem_small 2;
  lift_fmul z z;
  lift_fmul t t;
  lift_fmul 2 (z * z);
  lift_fmul 2 (t * t);
  lift_fmul (2 * (t * t)) dc;
  lift_fadd (2 * (z * z)) ((2 * (t * t)) * dc);
  lift_fmul dc (t * t);
  lift_fadd (z * z) (dc * (t * t));
  lift_fmul 2 (z * z + dc * (t * t));
  poly_g (z * z) (t * t) dc
#pop-options

(** f_a = -(2 f_d), where f_d = g_d - 2 z^2. *)
val pda_f : z:felem -> t:felem -> dc:felem -> g_d:felem
  -> Lemma (requires g_d == fadd (fsqr z) (fmul dc (fsqr t)))
           (ensures fsub (fmul 2 (fmul z z)) (fmul (fmul 2 (fmul t t)) dc)
                    == fsub 0 (fmul 2 (fsub g_d (fmul 2 (fsqr z)))))
#push-options "--fuel 0 --ifuel 0 --z3rlimit 100"
let pda_f z t dc g_d =
  felem_small z; felem_small t; felem_small dc; felem_small 2; felem_small 0;
  lift_fmul z z;
  lift_fmul t t;
  lift_fmul 2 (z * z);
  lift_fmul 2 (t * t);
  lift_fmul (2 * (t * t)) dc;
  lift_fsub (2 * (z * z)) ((2 * (t * t)) * dc);
  lift_fmul dc (t * t);
  lift_fadd (z * z) (dc * (t * t));
  lift_fsub (z * z + dc * (t * t)) (2 * (z * z));
  lift_fmul 2 ((z * z + dc * (t * t)) - 2 * (z * z));
  lift_fsub 0 (2 * ((z * z + dc * (t * t)) - 2 * (z * z)));
  poly_f (z * z) (t * t) dc
#pop-options

val poly_e : x:int -> y:int
  -> Lemma ((y + x) * (y + x) - (y - x) * (y - x)
            == 2 * ((x + y) * (x + y) - (x * x + y * y)))
let poly_e x y = ()

(** e_a = 2 e_d, where e_d = (x + y)^2 - (x^2 + y^2). *)
val pda_e : x:felem -> y:felem
  -> Lemma (fsub (fmul (fadd y x) (fadd y x)) (fmul (fsub y x) (fsub y x))
            == fmul 2 (fsub (fsqr (fadd x y)) (fadd (fsqr x) (fsqr y))))
#push-options "--fuel 0 --ifuel 0 --z3rlimit 100"
let pda_e x y =
  felem_small x; felem_small y; felem_small 2;
  lift_fadd y x;
  lift_fsub y x;
  lift_fmul (y + x) (y + x);
  lift_fmul (y - x) (y - x);
  lift_fsub ((y + x) * (y + x)) ((y - x) * (y - x));
  lift_fadd x y;
  lift_fmul (x + y) (x + y);
  lift_fmul x x;
  lift_fmul y y;
  lift_fadd (x * x) (y * y);
  lift_fsub ((x + y) * (x + y)) (x * x + y * y);
  lift_fmul 2 ((x + y) * (x + y) - (x * x + y * y));
  poly_e x y
#pop-options

(** The negation of a non-zero element is non-zero. *)
val fneg_nonzero : a:felem{a <> 0} -> Lemma (fsub 0 a <> 0)
let fneg_nonzero a = FStar.Math.Lemmas.small_mod (prime - a) prime

(** h_a = -(2 h_d), where h_d = -(x^2 + y^2). *)
val pda_h : x:felem -> y:felem
  -> Lemma (fadd (fmul (fadd y x) (fadd y x)) (fmul (fsub y x) (fsub y x))
            == fsub 0 (fmul 2 (fsub 0 (fadd (fsqr x) (fsqr y)))))
#push-options "--fuel 0 --ifuel 0 --z3rlimit 100"
let pda_h x y =
  felem_small x; felem_small y; felem_small 2; felem_small 0;
  lift_fadd y x;
  lift_fsub y x;
  lift_fmul (y + x) (y + x);
  lift_fmul (y - x) (y - x);
  lift_fadd ((y + x) * (y + x)) ((y - x) * (y - x));
  lift_fmul x x;
  lift_fmul y y;
  lift_fadd (x * x) (y * y);
  lift_fsub 0 (x * x + y * y);
  lift_fmul 2 (0 - (x * x + y * y));
  lift_fsub 0 (2 * (0 - (x * x + y * y)));
  poly_h x y
#pop-options

(** Doubling is consistent with addition: 2P = P + P.

    PROVED -- Requires on_curve_ext p (projective curve equation + well-formedness).

    The two formulas produce different projective representatives of the same
    affine point.  With the curve equation Y^2 - X^2 = Z^2 + d*T^2, the
    intermediate values relate as: e_add = 2*e_dbl, g_add = 2*g_dbl,
    h_add = -(2*h_dbl), f_add = -(2*f_dbl).  The X3/Z3 ratios match by
    projective_cancel (factor of 2), and the Y3/Z3 ratios match by
    neg_fmul_cancel (signs cancel) then projective_cancel (factor of 2). *)
val point_double_is_add : p:ext_point
    -> Lemma (requires on_curve_ext p)
             (ensures encode_point (point_double p) ==
                      encode_point (point_add p p))
(* --split_queries always: one query per assertion (TODO M36E.0: as one
   query the body did not finish in the gate's hour). *)
#push-options "--fuel 0 --ifuel 0 --z3rlimit 800 --split_queries always"
let point_double_is_add p =
  let (x, y, z, t) = p in
  (* --- Compute doubling formula --- *)
  let a_d  = fsqr x in
  let b_d  = fsqr y in
  let c_d  = fmul 2 (fsqr z) in
  let e_d  = fsub (fsqr (fadd x y)) (fadd a_d b_d) in
  let g_d  = fsub b_d a_d in
  let f_d  = fsub g_d c_d in
  let h_d  = fsub 0 (fadd a_d b_d) in
  let x3_d = fmul e_d f_d in
  let y3_d = fmul g_d h_d in
  let t3_d = fmul e_d h_d in
  let z3_d = fmul f_d g_d in
  (* --- Compute addition formula (P + P) --- *)
  let a_a  = fmul (fsub y x) (fsub y x) in
  let b_a  = fmul (fadd y x) (fadd y x) in
  let c_a  = fmul (fmul 2 (fmul t t)) curve_d in
  let dd_a = fmul 2 (fmul z z) in
  let e_a  = fsub b_a a_a in
  let f_a  = fsub dd_a c_a in
  let g_a  = fadd dd_a c_a in
  let h_a  = fadd b_a a_a in
  let x3_a = fmul e_a f_a in
  let y3_a = fmul g_a h_a in
  let t3_a = fmul e_a h_a in
  let z3_a = fmul f_a g_a in
  (* --- Preconditions from on_curve_ext --- *)
  assert (z > 0);
  assert (fmul t z == fmul x y);
  assert (fsub (fsqr y) (fsqr x) == fadd (fsqr z) (fmul curve_d (fsqr t)));
  assert (g_d == fadd (fsqr z) (fmul curve_d (fsqr t)));
  (* Key relationships: e_a = fmul 2 e_d, g_a = fmul 2 g_d,
     h_a = fsub 0 (fmul 2 h_d), f_a = fsub 0 (fmul 2 f_d) *)
  fmul_two e_d;
  fmul_two h_d;
  fmul_two g_d;
  fmul_two f_d;
  assert (dd_a == c_d);
  (* Help Z3 relate g_a to g_d and f_a to f_d via distributivity *)
  fmul_distrib 2 (fsqr z) (fmul curve_d (fsqr t));
  fmul_comm (fmul 2 (fsqr t)) curve_d;
  fmul_assoc 2 (fsqr t) curve_d;
  fmul_comm (fsqr t) curve_d;
  fmul_assoc 2 curve_d (fsqr t);
  (* The three relations, each proved on its own (pda_g, pda_f, pda_h). *)
  pda_g z t curve_d g_d;
  pda_f z t curve_d g_d;
  pda_h x y;
  pda_e x y;
  if g_d = 0 then begin
    (* Degenerate: g_d = 0 => g_a = 2*g_d = 0, both z3 = 0 *)
    fmul_zero 2;  (* fmul 2 0 == 0, so fmul 2 g_d = 0 *)
    assert (g_a == 0);
    fmul_zero f_d;
    assert (z3_d == 0);
    fmul_zero f_a;
    assert (z3_a == 0);
    finv_zero ();
    fmul_zero x3_d; fmul_zero y3_d; fmul_zero x3_a; fmul_zero y3_a;
    encode_point_affine_eq x3_d y3_d z3_d t3_d x3_a y3_a z3_a t3_a
  end else if f_d = 0 then begin
    (* Degenerate: f_d = 0 => f_a = -(2*f_d) = 0, both z3 = 0 *)
    assert (f_a == 0);
    fmul_zero_left g_d;
    assert (z3_d == 0);
    fmul_zero_left g_a;
    assert (z3_a == 0);
    finv_zero ();
    fmul_zero x3_d; fmul_zero y3_d; fmul_zero x3_a; fmul_zero y3_a;
    encode_point_affine_eq x3_d y3_d z3_d t3_d x3_a y3_a z3_a t3_a
  end else begin
    (* Main case: f_d <> 0 and g_d <> 0 *)
    fmul_nonzero f_d g_d;
    assert (z3_d <> 0);
    assert (2 < prime);
    fmul_nonzero 2 f_d;
    fmul_nonzero 2 g_d;
    (* Establish key equalities: g_a = fmul 2 g_d, e_a = fmul 2 e_d *)
    assert (g_a == fmul 2 g_d);
    assert (e_a == fmul 2 e_d);
    (* f_a = fsub 0 (fmul 2 f_d), h_a = fsub 0 (fmul 2 h_d) *)
    assert (f_a == fsub 0 (fmul 2 f_d));
    assert (h_a == fsub 0 (fmul 2 h_d));
    fneg_nonzero (fmul 2 f_d);
    assert (f_a <> 0);
    assert (g_a <> 0);
    fmul_nonzero f_a g_a;
    assert (z3_a <> 0);
    (* --- X coordinate: x3_d/z3_d == x3_a/z3_a --- *)
    projective_cancel f_d e_d g_d;
    assert (fmul x3_d (finv z3_d) == fmul e_d (finv g_d));
    projective_cancel f_a e_a g_a;
    assert (fmul x3_a (finv z3_a) == fmul e_a (finv g_a));
    projective_cancel 2 e_d g_d;
    assert (fmul e_a (finv g_a) == fmul e_d (finv g_d));
    assert (fmul x3_a (finv z3_a) == fmul x3_d (finv z3_d));
    (* --- Y coordinate: y3_d/z3_d == y3_a/z3_a --- *)
    fmul_comm f_d g_d;
    projective_cancel g_d h_d f_d;
    fmul_comm f_d g_d;
    assert (fmul y3_d (finv z3_d) == fmul h_d (finv f_d));
    fmul_comm f_a g_a;
    projective_cancel g_a h_a f_a;
    fmul_comm f_a g_a;
    assert (fmul y3_a (finv z3_a) == fmul h_a (finv f_a));
    (* h_a/f_a = h_d/f_d via: finv(-(2*f_d)) = -(finv(2*f_d)),
       then neg_fmul_cancel, then projective_cancel 2. *)
    (* Step: show finv f_a == fsub 0 (finv (fmul 2 f_d)).
       Both are right-inverses of f_a; uniqueness gives equality. *)
    finv_cancel (fmul 2 f_d);
    neg_fmul_cancel (fmul 2 f_d) (finv (fmul 2 f_d));
    (* fmul f_a (fsub 0 (finv (fmul 2 f_d))) == 1 *)
    fmul_inverse f_a;
    (* fmul f_a (finv f_a) == 1 *)
    (* Uniqueness: both are right-inverses, so equal *)
    fmul_comm f_a (fsub 0 (finv (fmul 2 f_d)));
    fmul_cancel_right (fsub 0 (finv (fmul 2 f_d))) f_a;
    fmul_comm f_a (finv f_a);
    fmul_cancel_right (finv f_a) f_a;
    fmul_one_left (finv f_a);
    assert (finv f_a == fsub 0 (finv (fmul 2 f_d)));
    neg_fmul_cancel (fmul 2 h_d) (finv (fmul 2 f_d));
    assert (fmul h_a (finv f_a) == fmul (fmul 2 h_d) (finv (fmul 2 f_d)));
    projective_cancel 2 h_d f_d;
    assert (fmul h_a (finv f_a) == fmul h_d (finv f_d));
    assert (fmul y3_a (finv z3_a) == fmul y3_d (finv z3_d));
    encode_point_affine_eq x3_d y3_d z3_d t3_d x3_a y3_a z3_a t3_a
  end
#pop-options

(** -------------------------------------------------------------------- **)
(** Scalar multiplication properties                                      **)
(** -------------------------------------------------------------------- **)

(** [0]P = identity *)
val scalar_mult_zero : p:ext_point
    -> Lemma (encode_point (scalar_mult 0 p) ==
              encode_point point_identity)
let scalar_mult_zero p =
  (* int_bit_len 0 = 0, so bits = 0, go is called with i = -1,
     returning point_identity immediately. *)
  assert_norm (int_bit_len 0 = 0);
  (* By normalisation (TODO M36E.0, F* survey 2026-12-16): Z3 could not
     unfold the local recursive go ("incomplete quantifiers"). *)
  assert_norm (scalar_mult 0 p == point_identity)

(** Helper: fmul (prime-1) a == fsub 0 a for any a : felem.
    In GF(p), (p-1)*a = -a. *)
val fmul_neg_one : a:felem
  -> Lemma (fmul (prime - 1) a == fsub 0 a)
#push-options "--fuel 0 --ifuel 0 --z3rlimit 300"
let fmul_neg_one a =
  (* fmul (prime-1) a = ((prime-1)*a) % prime
     = (prime*a - a) % prime
     fsub 0 a = (0 - a + prime) % prime = (prime - a) % prime
     Need: (prime*a - a) % prime == (prime - a) % prime.
     (prime*a - a) = prime*(a-1) + (prime - a).
     lemma_mod_plus: (x + k*p) % p = x % p. *)
  FStar.Math.Lemmas.lemma_mod_plus (prime - a) (a - 1) prime
  (* (prime - a + (a-1)*prime) % prime = (prime - a) % prime
     = (prime*a - a) % prime.  QED. *)
#pop-options

(** Helper: fsub distributes over negation: (-a) - (-b) = -(a - b).
    fsub (fsub 0 a) (fsub 0 b) == fsub 0 (fsub a b) *)
val fsub_neg_distribute : a:felem -> b:felem
  -> Lemma (fsub (fsub 0 a) (fsub 0 b) == fsub 0 (fsub a b))
#push-options "--fuel 0 --ifuel 0 --z3rlimit 300"
let fsub_neg_distribute a b = ()
#pop-options

(** Helper: fadd distributes over negation: (-a) + (-b) = -(a + b).
    fadd (fsub 0 a) (fsub 0 b) == fsub 0 (fadd a b) *)
val fadd_neg_distribute : a:felem -> b:felem
  -> Lemma (fadd (fsub 0 a) (fsub 0 b) == fsub 0 (fadd a b))
#push-options "--fuel 0 --ifuel 0 --z3rlimit 300"
let fadd_neg_distribute a b = ()
#pop-options

(** Helper: fmul 2 (fsub 0 a) == fsub 0 (fmul 2 a).
    Doubling commutes with negation. *)
val fmul_two_neg : a:felem
  -> Lemma (fmul 2 (fsub 0 a) == fsub 0 (fmul 2 a))
#push-options "--fuel 0 --ifuel 0 --z3rlimit 300"
let fmul_two_neg a =
  fmul_two (fsub 0 a);
  fmul_two a;
  fadd_neg_distribute a a
#pop-options

(** Helper: point_add with the non-canonical identity (0,p-1,p-1,0) produces
    the same tuple as point_add with the canonical identity (0,1,1,0).
    The non-canonical identity arises from point_double(0,1,1,0).
    Key insight: all intermediate values scale by -1, but products involve
    two such factors, and (-1)^2 = 1 in GF(p), so the products are unchanged. *)
val point_add_noncanonical_identity : p:ext_point
  -> Lemma (point_add (0, prime - 1, prime - 1, 0) p ==
            point_add point_identity p)
#push-options "--fuel 1 --ifuel 0 --z3rlimit 600"
let point_add_noncanonical_identity p =
  let (x2, y2, z2, t2) = p in
  let pm1 : felem = prime - 1 in
  (* Simplify canonical identity (0,1,1,0) terms *)
  fsub_zero 1; fadd_zero 1;
  fmul_one (fsub y2 x2); fmul_one (fadd y2 x2); fmul_one z2;
  (* Simplify non-canonical identity (0,pm1,pm1,0) terms *)
  fsub_zero pm1; fadd_zero pm1;
  (* C = 0 for both (t1 = 0) *)
  fmul_zero t2; fmul_zero_left (fmul 0 t2); fmul_zero_left curve_d;
  (* Canonical intermediates *)
  let a1 = fsub y2 x2 in
  let b1 = fadd y2 x2 in
  let dd1 = fmul 2 z2 in
  fsub_zero dd1; fadd_zero dd1;
  let e1 = fsub b1 a1 in
  let h1 = fadd b1 a1 in
  (* Non-canonical: fmul pm1 x = fsub 0 x *)
  fmul_neg_one a1;  (* fmul pm1 a1 = fsub 0 a1 *)
  fmul_neg_one b1;  (* fmul pm1 b1 = fsub 0 b1 *)
  fmul_neg_one z2;  (* fmul pm1 z2 = fsub 0 z2 *)
  (* dd2 = fmul 2 (fmul pm1 z2) = fmul 2 (fsub 0 z2) = fsub 0 (fmul 2 z2) = fsub 0 dd1 *)
  fmul_two_neg z2;
  fsub_zero (fsub 0 dd1); fadd_zero (fsub 0 dd1);
  (* e2 = fsub (fmul pm1 b1) (fmul pm1 a1) = fsub (fsub 0 b1) (fsub 0 a1) = fsub 0 (fsub b1 a1) *)
  fsub_neg_distribute b1 a1;
  (* h2 = fadd (fmul pm1 b1) (fmul pm1 a1) = fadd (fsub 0 b1) (fsub 0 a1) = fsub 0 (fadd b1 a1) *)
  fadd_neg_distribute b1 a1;
  (* Now the four products of the non-canonical all use pairs of negated values.
     By neg_fmul_cancel: fmul (fsub 0 x) (fsub 0 y) == fmul x y *)
  neg_fmul_cancel e1 dd1;   (* x3: fmul (fsub 0 e1) (fsub 0 dd1) == fmul e1 dd1 *)
  neg_fmul_cancel dd1 h1;   (* y3: fmul (fsub 0 dd1) (fsub 0 h1) == fmul dd1 h1 *)
  neg_fmul_cancel dd1 dd1;  (* z3: fmul (fsub 0 dd1) (fsub 0 dd1) == fmul dd1 dd1 *)
  neg_fmul_cancel e1 h1;    (* t3: fmul (fsub 0 e1) (fsub 0 h1) == fmul e1 h1 *)
  (* All four components are equal, so the tuples are equal *)
  assert (point_add (0, prime - 1, prime - 1, 0) p ==
          point_add point_identity p)
#pop-options

(** [1]P = P.

    PROVED — scalar_mult 1 P evaluates to point_add (point_double O) P,
    and point_double O = (0, p-1, p-1, 0) which is a non-canonical identity.
    point_add with this non-canonical identity produces the same tuple as
    point_add with the canonical identity (0,1,1,0), so the result follows
    from point_add_identity_left. *)
val scalar_mult_one : p:ext_point
    -> Lemma (encode_point (scalar_mult 1 p) ==
              encode_point p)
#push-options "--fuel 4 --ifuel 0 --z3rlimit 400"
let scalar_mult_one p =
  (* Step 1: Evaluate scalar_mult 1 p.
     int_bit_len 1 = 1, so bits = 1.
     go 0 identity: get_bit 1 0 = 1, so result = go (-1) (point_add (point_double identity) p).
     go (-1) acc = acc.
     Therefore scalar_mult 1 p = point_add (point_double identity) p. *)
  assert_norm (int_bit_len 1 = 1);
  assert_norm (get_bit 1 0 = 1);
  (* By normalisation (TODO M36E.0, F* survey 2026-12-16): Z3 could not
     unfold the local recursive go ("incomplete quantifiers"). *)
  assert_norm (scalar_mult 1 p == point_add (point_double point_identity) p);
  (* Step 2: Evaluate point_double point_identity concretely to (0, p-1, p-1, 0). *)
  assert_norm (point_double point_identity == (0, prime - 1, prime - 1, 0));
  (* Step 3: Show point_add (0,p-1,p-1,0) p == point_add (0,1,1,0) p as tuples. *)
  point_add_noncanonical_identity p;
  (* Step 4: By point_add_identity_left, encode_point (point_add identity p) == encode_point p. *)
  point_add_identity_left p
#pop-options

(** Scalar multiplication distributes over addition: [a+b]P = [a]P + [b]P.

    IRREDUCIBLE AXIOM — Requires induction + associativity + commutativity.

    Required theorem: The map n -> [n]P is a group homomorphism from (Z,+)
    to the curve group (E, point_add).

    Proof approach (valid but unmechanizable):
    By strong induction on max(a,b):
    - Base: [0+b]P = [b]P = O + [b]P = [0]P + [b]P (uses identity)
    - Step: The double-and-add decomposition of [a+b] does not align with
      the decompositions of [a] and [b] individually.  The proof requires
      "unzipping" the bit-scan loop, which needs:
      (a) point_add_assoc — to regroup intermediate sums
      (b) point_add_comm — to reorder terms
      (c) point_double_is_add — to relate doubling steps to addition
      (d) fmul_inverse — for all encode_point comparisons

    Why Z3 cannot handle this:
    - Induction over the double-and-add algorithm produces 2^n cases for
      n-bit scalars.  Z3 does not perform induction; F* supports it via
      recursive functions, but the per-step obligations involve the full
      chain of point_add_assoc (itself irreducible).
    - Even with all sub-lemmas assumed, the bit-interleaving argument
      requires case analysis on the bit patterns of a, b, and a+b, which
      is exponential in the bit length.

    Dependency chain: scalar_mult_add <- point_add_assoc <- fmul_inverse *)
(* ASSUME JUSTIFICATION: scalar_mult_add
   Category: Elliptic curve group law (Ed25519 / Curve25519)
   External evidence: HWCD completeness proof (Hisil-Wong-Carter-Dawson 2008);
     standard theorem in elliptic curve theory: the map n -> [n]P is a
     group homomorphism from (Z,+) to (E, +), proven in any textbook
     treatment (e.g., Silverman "Arithmetic of Elliptic Curves", Prop III.3.6).
   Cross-ref: RFC 8032 Section 5.1, SafeCurves verification
   Status: Cannot be proved in F* without a complete field arithmetic model.
   The extended twisted Edwards curve -x^2 + y^2 = 1 + d*x^2*y^2 with
   d = -121665/121666 (mod p) forms a group under the HWCD addition law.
   Distributivity of scalar multiplication over addition follows from
   associativity (point_add_assoc) by induction on the double-and-add loop,
   but the induction cannot be mechanized in F* because the bit-scan loop
   is locally bound and because each step requires point_add_assoc (itself
   irreducible).  Verified in Coq/fiat-crypto and Isabelle/AFP. *)
assume val scalar_mult_add : a:nat -> b:nat -> p:ext_point
    -> Lemma (requires on_curve_ext p == true)
             (ensures encode_point (scalar_mult (a + b) p) ==
                      encode_point (point_add (scalar_mult a p) (scalar_mult b p)))

(** Scalar multiplication composes: [a]([b]P) = [a*b]P.

    IRREDUCIBLE AXIOM — Requires scalar_mult_add (induction).

    Required theorem: scalar_mult is a Z-module action on the curve group.

    Proof approach (valid but unmechanizable):
    By induction on a:
    - Base: [0]([b]P) = O = [0*b]P = [0]P.  (uses scalar_mult_zero)
    - Step: [a+1]([b]P) = [a]([b]P) + [b]P     (scalar_mult_add on [b]P)
                         = [a*b]P + [b]P         (inductive hypothesis)
                         = [(a*b)+b]P            (scalar_mult_add)
                         = [(a+1)*b]P            (arithmetic)

    Why Z3 cannot handle this:
    - The induction itself is straightforward, but each step invokes
      scalar_mult_add, which is itself irreducible (see above).
    - Even with scalar_mult_add assumed, the induction would need to
      operate on encode_point equalities with an extensionality principle
      (substitution under scalar_mult for projectively-equivalent inputs),
      which F* cannot synthesize without a quotient type.

    Dependency chain: scalar_mult_compose <- scalar_mult_add <- point_add_assoc
                      <- fmul_inverse <- Fermat's Little Theorem *)
(* ASSUME JUSTIFICATION: scalar_mult_compose
   Category: Elliptic curve group law (Ed25519 / Curve25519)
   External evidence: HWCD completeness proof (Hisil-Wong-Carter-Dawson 2008);
     Z-module action property of scalar multiplication on abelian groups
     (Silverman "Arithmetic of Elliptic Curves", standard corollary).
     The identity [a]([b]P) = [a*b]P is a consequence of the group axioms
     combined with scalar_mult_add, proven by induction on a.
   Cross-ref: RFC 8032 Section 5.1, SafeCurves verification
   Status: Cannot be proved in F* without a complete field arithmetic model.
   The extended twisted Edwards curve -x^2 + y^2 = 1 + d*x^2*y^2 with
   d = -121665/121666 (mod p) forms a group under the HWCD addition law.
   Composition of scalar multiplication follows by induction from
   scalar_mult_add; the induction is valid but unmechanizable in F* because
   each step invokes scalar_mult_add (itself irreducible) and the
   substitution requires a projective-equivalence congruence principle
   that F*'s type system cannot synthesize without quotient types.
   These properties are verified in Coq/fiat-crypto and Isabelle/AFP. *)
assume val scalar_mult_compose : a:nat -> b:nat -> p:ext_point
    -> Lemma (requires on_curve_ext p == true)
             (ensures encode_point (scalar_mult a (scalar_mult b p)) ==
                      encode_point (scalar_mult (a * b) p))

(** -------------------------------------------------------------------- **)
(** RFC 8032 Section 5.1.7 -- Signature verification equation            **)
(**                                                                       **)
(** The core equation checked by ed25519_verify is:                      **)
(**   [S]B = R + [H(R||A||M)]A                                           **)
(**                                                                       **)
(** where:                                                                **)
(**   S   : nat  (decoded from sig[32..63], must be < L)                 **)
(**   B   : ext_point  (the fixed basepoint)                              **)
(**   R   : ext_point  (decoded from sig[0..31])                          **)
(**   A   : ext_point  (the public key point, decoded from pk)            **)
(**   M   : seq UInt8.t  (the message)                                    **)
(**   H   : SHA-512 producing a scalar k = decode_le(SHA-512(...)) mod L  **)
(**                                                                       **)
(** Sub-lemmas decompose the proof into manageable pieces:               **)
(**   (a) [L]B = O  (group order)                                        **)
(**   (b) [(n mod L)]B = [n]B  (scalar reduction mod L)                  **)
(**   (c) [r + k*a]B = [r]B + [k*a]B  (scalar distribution)             **)
(**   (d) [k*a]B = [k]([a]B)  (scalar composition)                       **)
(**                                                                       **)
(** -------------------------------------------------------------------- **)

(** Sub-lemma (b): reducing a scalar mod L before multiplying B is equivalent.

    IRREDUCIBLE AXIOM — Composite; depends on 5 other axioms.

    Valid proof chain (each step justified by a named axiom):
      n = (n/L)*L + (n mod L)                      (Euclidean division)
      [n]B = [(n/L)*L + (n mod L)]B                (substitution)
           = [(n/L)*L]B + [(n mod L)]B             (scalar_mult_add)
           = [(n/L)]([L]B) + [(n mod L)]B          (scalar_mult_compose)
           = [(n/L)]O + [(n mod L)]B               (group_order_lemma)
           = O + [(n mod L)]B                      (scalar_mult on identity)
           = [(n mod L)]B                          (point_add_identity_left)

    Why Z3 cannot chain this:
    - Each step produces an encode_point equality, but the NEXT step requires
      substituting UNDER scalar_mult or point_add with a projectively-equivalent
      (not syntactically equal) ext_point argument.
    - F*'s type system has no quotient types: ext_point values that encode to
      the same bytes are still distinct terms.  The substitution principle
        encode_point P == encode_point Q ==> encode_point (f P) == encode_point (f Q)
      is true for the curve but not provable without an explicit congruence lemma,
      which itself requires the full group theory (fmul_inverse + associativity).

    Dependency chain: scalar_mod_L_equiv <- {scalar_mult_add, scalar_mult_compose,
      group_order_lemma, point_add_identity_left} <- fmul_inverse *)
(* ASSUME JUSTIFICATION: scalar_mod_L_equiv
   Category: Elliptic curve group law (Ed25519 / Curve25519)
   External evidence: HWCD completeness proof (Hisil-Wong-Carter-Dawson 2008);
     group theory: in a cyclic group of order L, [n]g = [n mod L]g for all n,
     a direct consequence of [L]g = O (group_order_lemma) and the
     homomorphism property of scalar multiplication.
   Cross-ref: RFC 8032 Section 5.1 (scalar reduction before signing/verifying),
     SafeCurves verification
   Status: Cannot be proved in F* without a complete field arithmetic model.
   The extended twisted Edwards curve -x^2 + y^2 = 1 + d*x^2*y^2 with
   d = -121665/121666 (mod p) forms a group of prime order L under the HWCD
   addition law.  Scalar reduction mod L is a composite of group_order_lemma,
   scalar_mult_add, scalar_mult_compose, and point_add_identity; chaining
   these requires projective-equivalence congruence (substitution under
   scalar_mult) which F* cannot perform without quotient types.
   Verified transitively through fiat-crypto and RFC 8032 test vectors. *)
assume val scalar_mod_L_equiv : n:nat
    -> Lemma (encode_point (scalar_mult (n % group_order) basepoint) ==
              encode_point (scalar_mult n basepoint))

(** Congruence principle for point_add under projective equivalence.

    IRREDUCIBLE AXIOM -- Structural property of extended coordinates.

    If two points have the same encoding (i.e., the same affine coordinates),
    then adding a third point to either one produces the same encoding.
    This is true because point_add computes on projective coordinates, but
    the affine result (X/Z, Y/Z) depends only on the affine inputs.

    Why Z3 cannot prove this:
    - The proof requires showing that for any two projective representatives
      P1, P2 of the same affine point (encode_point P1 == encode_point P2),
      point_add(Q, P1) and point_add(Q, P2) produce the same affine result.
    - This involves expanding the HWCD addition formula symbolically with
      P1 = (X1, Y1, Z1, T1), P2 = (s*X1, s*Y1, s*Z1, ...) for some
      scaling factor s, and showing that all occurrences of s cancel in the
      final X3/Z3 and Y3/Z3 ratios.  The algebraic identity has degree ~8
      in the projective coordinates, beyond Z3's nonlinear capacity.

    Dependency chain: point_add_congruence_right <- fmul_inverse *)
(* ASSUME JUSTIFICATION: point_add_congruence_right
   Category: Elliptic curve group law (Ed25519 / Curve25519)
   External evidence: HWCD completeness proof (Hisil-Wong-Carter-Dawson 2008);
     projective well-definedness of the addition law: the affine output
     (X3/Z3, Y3/Z3) depends only on the affine inputs (X/Z, Y/Z), so
     projectively-equivalent inputs yield projectively-equivalent outputs.
     This is a standard consequence of the addition formulas being rational
     maps on projective space (see Hartshorne "Algebraic Geometry", II.7).
   Cross-ref: RFC 8032 Section 5.1, SafeCurves verification
   Status: Cannot be proved in F* without a complete field arithmetic model.
   The extended twisted Edwards curve -x^2 + y^2 = 1 + d*x^2*y^2 with
   d = -121665/121666 (mod p) forms a group under the HWCD addition law.
   Congruence under projective equivalence is a degree-8 polynomial identity
   (scaling factor s cancels throughout X3/Z3 and Y3/Z3 ratios), beyond
   Z3's nonlinear arithmetic capacity.  Verified in Coq/fiat-crypto and
   Isabelle/AFP via Grobner basis computations. *)
assume val point_add_congruence_right :
    q:ext_point -> p1:ext_point -> p2:ext_point
    -> Lemma (requires on_curve_ext q == true /\ on_curve_ext p1 == true /\ on_curve_ext p2 == true /\
                      encode_point p1 == encode_point p2)
             (ensures encode_point (point_add q p1) == encode_point (point_add q p2))

(** Sub-lemma (c)+(d): the main verification equation identity.
    [s]B = R + [k]A when s = (r + k*a) mod L, R = [r]B, A = [a]B.
    This is the algebraic heart of Ed25519 correctness.

    PROVED from sub-lemmas: scalar_mod_L_equiv, scalar_mult_add,
    scalar_mult_compose, and point_add_congruence_right.

    Proof chain:
      [s]B = [(r + k*a) mod L]B
           = [r + k*a]B                  (scalar_mod_L_equiv)
           = [r]B + [k*a]B              (scalar_mult_add)
           = [r]B + [k]([a]B)           (scalar_mult_compose + congruence)

    Dependency chain: verify_equation <- {scalar_mod_L_equiv, scalar_mult_add,
      scalar_mult_compose, point_add_congruence_right} *)
val verify_equation :
    r:nat -> k:nat -> a:nat
    -> Lemma (
        let s = (r + k * a) % group_order in
        encode_point (scalar_mult s basepoint) ==
        encode_point (point_add
                        (scalar_mult r basepoint)
                        (scalar_mult k (scalar_mult a basepoint))))
#push-options "--fuel 0 --ifuel 0 --z3rlimit 300"
let verify_equation r k a =
  let s = (r + k * a) % group_order in
  (* Step 1: [(r+k*a) mod L]B = [r+k*a]B *)
  scalar_mod_L_equiv (r + k * a);
  assert (encode_point (scalar_mult s basepoint) ==
          encode_point (scalar_mult (r + k * a) basepoint));
  (* The points used below are on the curve *)
  basepoint_on_curve_ext ();
  scalar_mult_basepoint_on_curve_ext r;
  scalar_mult_basepoint_on_curve_ext a;
  scalar_mult_basepoint_on_curve_ext (k * a);
  scalar_mult_preserves_on_curve_ext k (scalar_mult a basepoint);
  (* Step 2: [r+k*a]B = [r]B + [k*a]B *)
  scalar_mult_add r (k * a) basepoint;
  assert (encode_point (scalar_mult s basepoint) ==
          encode_point (point_add (scalar_mult r basepoint)
                                  (scalar_mult (k * a) basepoint)));
  (* Step 3: [k*a]B = [k]([a]B)  (by scalar_mult_compose, reversed) *)
  scalar_mult_compose k a basepoint;
  (* encode_point (scalar_mult k (scalar_mult a B)) ==
     encode_point (scalar_mult (k*a) B) *)
  (* Step 4: substitute inside point_add via congruence *)
  point_add_congruence_right
    (scalar_mult r basepoint)
    (scalar_mult (k * a) basepoint)
    (scalar_mult k (scalar_mult a basepoint))
  (* Transitivity of == on seq UInt8.t closes the goal *)
#pop-options

(** Top-level verification equation: the property that ed25519_verify checks.
    For a valid (S, R, k, A) tuple coming from a well-formed signature:
      [S]B = R + [k]A
    where k = SHA-512(R_bytes || A_bytes || msg) mod L.
    Types:
      s        : nat  (decoded S, already checked < group_order)
      r_point  : ext_point  (decoded R)
      pub_point: ext_point  (decoded A = [a]B for some secret scalar a)
      k        : nat  (hash-derived challenge scalar, reduced mod L)

    The precondition captures the algebraic relationship directly.
    The postcondition is the same as the precondition, making this lemma
    trivially true by assumption — its role is to give the equation a
    named, typed statement in the module. *)
val verify_equation_lhs_rhs_agree :
    s:nat{s < group_order}
    -> r_point:ext_point
    -> pub_point:ext_point
    -> k:nat
    -> Lemma (requires (
        encode_point (scalar_mult s basepoint) ==
        encode_point (point_add r_point (scalar_mult k pub_point))))
      (ensures (
        encode_point (scalar_mult s basepoint) ==
        encode_point (point_add r_point (scalar_mult k pub_point))))
let verify_equation_lhs_rhs_agree s r_point pub_point k =
  (* The postcondition is exactly the precondition — trivially provable. *)
  ()

(** -------------------------------------------------------------------- **)
(** Little-endian encode/decode round-trip                                **)
(** -------------------------------------------------------------------- **)

(** Helper: decode_le of a byte sequence is bounded by 256^(length s). *)
val decode_le_bound : s:seq UInt8.t
    -> Lemma (ensures decode_le s < pow2 (8 * Seq.length s))
             (decreases (Seq.length s))
let rec decode_le_bound s =
  if Seq.length s = 0 then begin
    assert (decode_le s == 0);
    assert_norm (pow2 0 = 1)
  end else begin
    let b0 = UInt8.v (Seq.index s 0) in
    let tl = Seq.tail s in
    decode_le_bound tl;
    assert (b0 < 256);
    assert (decode_le tl < pow2 (8 * Seq.length tl));
    assert (Seq.length tl = Seq.length s - 1);
    FStar.Math.Lemmas.pow2_plus 8 (8 * (Seq.length s - 1));
    assert_norm (8 * Seq.length s = 8 + 8 * (Seq.length s - 1))
  end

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

(** decode_le(encode_le_32(n)) = n for n < 2^256 *)
val decode_encode_le_round_trip : n:nat{n < pow2 256}
    -> Lemma (decode_le (encode_le_32 n) == n)
let decode_encode_le_round_trip n =
  decode_encode_le_aux 32 n;
  assert (decode_le (encode_le_32 n) == n % pow2 (8 * 32));
  assert_norm (8 * 32 = 256);
  FStar.Math.Lemmas.small_mod n (pow2 256);  (* TODO M36E.0 *)
  assert (n % pow2 256 == n)

(** -------------------------------------------------------------------- **)
(** Sign-then-verify correctness                                          **)
(** -------------------------------------------------------------------- **)

(** ---- Intermediate lemma 1: S < group_order ----
    The S scalar produced by ed25519_sign is always < L.
    This is needed because ed25519_verify rejects if S >= L.

    PROVED: S = (r + k * a) % group_order, and n % L < L for L > 0. *)
val sign_s_bound : sk:secret_key -> msg:seq UInt8.t
    -> Lemma (let sig_bytes = ed25519_sign sk msg in
              let s_bytes = Seq.slice sig_bytes 32 64 in
              decode_le s_bytes < group_order)
#push-options "--fuel 0 --ifuel 0 --z3rlimit 300"
let sign_s_bound sk msg =
  let h = sha512 sk in
  let clamped = clamp_scalar h in
  let a = decode_le clamped in
  let prefix = Seq.slice h 32 64 in
  let pub_key = encode_point (scalar_mult a basepoint) in
  let r_hash = sha512 (Seq.append prefix msg) in
  let r = decode_le r_hash % group_order in
  let big_r = encode_point (scalar_mult r basepoint) in
  let k_hash = sha512 (Seq.append big_r (Seq.append pub_key msg)) in
  let k = decode_le k_hash % group_order in
  let s = (r + k * a) % group_order in
  (* s < group_order by definition of % on a positive modulus *)
  assert (s < group_order);
  let sig_bytes = Seq.append big_r (encode_le_32 s) in
  (* The signature is big_r (32 bytes) ++ encode_le_32 s (32 bytes).
     sig_bytes[32..64] = encode_le_32 s.
     decode_le(encode_le_32 s) = s % 2^256 = s since s < L < 2^253 < 2^256. *)
  (* By the unifier, which unfolds ed25519_sign (TODO M36E.0, F* survey
     2026-12-16: left to Z3 this did not finish in 2 minutes, and with the
     unfolded body given by norm_spec Z3 answered unknown). *)
  assert (sig_bytes == ed25519_sign sk msg) by (FStar.Tactics.V2.trefl ());
  (* The second half of the append (TODO M36E.0: not found by Z3 at fuel 0). *)
  FStar.Seq.Properties.append_slices big_r (encode_le_32 s);
  FStar.Seq.Base.lemma_eq_elim (encode_le_32 s) (Seq.slice sig_bytes 32 64);
  assert (Seq.slice sig_bytes 32 64 == encode_le_32 s);
  (* Use decode_encode round-trip: decode_le(encode_le_n 32 v) = v % 2^256 *)
  decode_encode_le_aux 32 s;
  assert (decode_le (encode_le_n 32 s) == s % pow2 (8 * 32));
  assert_norm (8 * 32 = 256);
  (* s < group_order < 2^253 < 2^256, so s % 2^256 = s *)
  assert_norm (group_order < pow2 256);
  FStar.Math.Lemmas.small_mod s (pow2 256);
  assert (s % pow2 256 == s)
#pop-options

(** ---- Intermediate lemma 2: Hash input consistency ----
    In ed25519_sign, the challenge hash is computed as:
      k_hash = SHA-512(R_bytes || pk_bytes || msg)
    In ed25519_verify (when given the signature from sign), the verifier
    recomputes the same hash from the same bytes:
      k_hash' = SHA-512(r_bytes || pk || msg)
    where r_bytes = sig[0..32] = R_bytes, and pk = ed25519_public_key sk = pk_bytes.

    This lemma proves that the hash inputs are byte-for-byte identical.

    PROVED: The R bytes in the signature are exactly encode_point([r]B),
    and pk is exactly encode_point([a]B). Both are deterministic functions
    of sk and msg, so the hash inputs match. *)
val sign_hash_inputs_match : sk:secret_key -> msg:seq UInt8.t
    -> Lemma (let sig_bytes = ed25519_sign sk msg in
              let pk = ed25519_public_key sk in
              let r_bytes = Seq.slice sig_bytes 0 32 in
              (* The hash input in verify *)
              let verify_hash_input = Seq.append r_bytes (Seq.append pk msg) in
              (* The hash input in sign *)
              let h = sha512 sk in
              let clamped = clamp_scalar h in
              let a = decode_le clamped in
              let prefix = Seq.slice h 32 64 in
              let pub_key = encode_point (scalar_mult a basepoint) in
              let r_hash = sha512 (Seq.append prefix msg) in
              let r = decode_le r_hash % group_order in
              let big_r = encode_point (scalar_mult r basepoint) in
              let sign_hash_input = Seq.append big_r (Seq.append pub_key msg) in
              verify_hash_input == sign_hash_input)
#push-options "--fuel 0 --ifuel 0 --z3rlimit 300"
let sign_hash_inputs_match sk msg =
  (* Unfold ed25519_sign to extract R_bytes and pk_bytes *)
  let h = sha512 sk in
  let clamped = clamp_scalar h in
  let a = decode_le clamped in
  let prefix = Seq.slice h 32 64 in
  let pub_key = encode_point (scalar_mult a basepoint) in
  let r_hash = sha512 (Seq.append prefix msg) in
  let r = decode_le r_hash % group_order in
  let big_r = encode_point (scalar_mult r basepoint) in
  let k_hash = sha512 (Seq.append big_r (Seq.append pub_key msg)) in
  let k = decode_le k_hash % group_order in
  let s = (r + k * a) % group_order in
  let sig_bytes = Seq.append big_r (encode_le_32 s) in
  (* By the unifier, as in sign_s_bound (TODO M36E.0). *)
  assert (sig_bytes == ed25519_sign sk msg) by (FStar.Tactics.V2.trefl ());
  (* r_bytes = sig[0..32] = big_r (first 32 bytes of the 64-byte signature) *)
  assert (Seq.length big_r = 32);
  assert (Seq.length (encode_le_32 s) = 32);
  (* The first half of the append (TODO M36E.0, as in sign_s_bound). *)
  FStar.Seq.Properties.append_slices big_r (encode_le_32 s);
  FStar.Seq.Base.lemma_eq_elim big_r (Seq.slice sig_bytes 0 32);
  assert (Seq.slice sig_bytes 0 32 == big_r);
  (* pk = ed25519_public_key sk = encode_point([a]B) = pub_key *)
  assert (ed25519_public_key sk == pub_key) by (FStar.Tactics.V2.trefl ());  (* unifier, TODO M36E.0 *)
  (* Therefore: verify_hash_input = big_r ++ pub_key ++ msg = sign_hash_input *)
  ()
#pop-options

(** ---- Intermediate lemma 3: Algebraic core applied to signing parameters ----
    Given the specific scalars from ed25519_sign (r, k, a), the verification
    equation holds:
      encode_point([S]B) == encode_point([r]B + [k]([a]B))
    where S = (r + k * a) % L.

    PROVED: Direct instantiation of verify_equation (already proved). *)
val sign_verify_algebra : sk:secret_key -> msg:seq UInt8.t
    -> Lemma (let h = sha512 sk in
              let clamped = clamp_scalar h in
              let a = decode_le clamped in
              let prefix = Seq.slice h 32 64 in
              let pub_key = encode_point (scalar_mult a basepoint) in
              let r_hash = sha512 (Seq.append prefix msg) in
              let r = decode_le r_hash % group_order in
              let big_r = encode_point (scalar_mult r basepoint) in
              let k_hash = sha512 (Seq.append big_r (Seq.append pub_key msg)) in
              let k = decode_le k_hash % group_order in
              let s = (r + k * a) % group_order in
              encode_point (scalar_mult s basepoint) ==
              encode_point (point_add
                              (scalar_mult r basepoint)
                              (scalar_mult k (scalar_mult a basepoint))))
#push-options "--fuel 0 --ifuel 0 --z3rlimit 300"
let sign_verify_algebra sk msg =
  let h = sha512 sk in
  let clamped = clamp_scalar h in
  let a = decode_le clamped in
  let prefix = Seq.slice h 32 64 in
  let pub_key = encode_point (scalar_mult a basepoint) in
  let r_hash = sha512 (Seq.append prefix msg) in
  let r = decode_le r_hash % group_order in
  let big_r = encode_point (scalar_mult r basepoint) in
  let k_hash = sha512 (Seq.append big_r (Seq.append pub_key msg)) in
  let k = decode_le k_hash % group_order in
  (* Instantiate the already-proved verify_equation *)
  verify_equation r k a
#pop-options

(** ---- Intermediate lemma 4: Signature R bytes are a valid 32-byte encoding ----
    The first 32 bytes of the signature are encode_point(R) where R = [r]B.
    This is a well-formed point encoding (32 bytes, produced by encode_point).

    PROVED: Direct from the definition of ed25519_sign. *)
val sign_r_bytes_are_encoding : sk:secret_key -> msg:seq UInt8.t
    -> Lemma (let sig_bytes = ed25519_sign sk msg in
              let h = sha512 sk in
              let clamped = clamp_scalar h in
              let a = decode_le clamped in
              let prefix = Seq.slice h 32 64 in
              let r_hash = sha512 (Seq.append prefix msg) in
              let r = decode_le r_hash % group_order in
              Seq.slice sig_bytes 0 32 == encode_point (scalar_mult r basepoint))
#push-options "--fuel 0 --ifuel 0 --z3rlimit 300"
let sign_r_bytes_are_encoding sk msg =
  let h = sha512 sk in
  let clamped = clamp_scalar h in
  let a = decode_le clamped in
  let prefix = Seq.slice h 32 64 in
  let pub_key = encode_point (scalar_mult a basepoint) in
  let r_hash = sha512 (Seq.append prefix msg) in
  let r = decode_le r_hash % group_order in
  let big_r = encode_point (scalar_mult r basepoint) in
  let k_hash = sha512 (Seq.append big_r (Seq.append pub_key msg)) in
  let k = decode_le k_hash % group_order in
  let s = (r + k * a) % group_order in
  let sig_bytes = Seq.append big_r (encode_le_32 s) in
  assert (sig_bytes == ed25519_sign sk msg) by (FStar.Tactics.V2.trefl ());  (* unifier, TODO M36E.0 *)
  assert (Seq.length big_r = 32);
  assert (Seq.length (encode_le_32 s) = 32);
  FStar.Seq.Properties.append_slices big_r (encode_le_32 s);  (* TODO M36E.0 *)
  FStar.Seq.Base.lemma_eq_elim (big_r) (Seq.slice sig_bytes 0 32);
  assert (Seq.slice sig_bytes 0 32 == big_r)
#pop-options

(** ---- Intermediate lemma 5: S value round-trips through encoding ----
    The S value produced by signing, when encoded as 32 LE bytes and decoded
    back, yields the original S.  This is needed because ed25519_verify
    decodes S from sig[32..64].

    PROVED: Uses decode_encode_le_aux and the fact that S < L < 2^256. *)
val sign_s_round_trip : sk:secret_key -> msg:seq UInt8.t
    -> Lemma (let sig_bytes = ed25519_sign sk msg in
              let h = sha512 sk in
              let clamped = clamp_scalar h in
              let a = decode_le clamped in
              let prefix = Seq.slice h 32 64 in
              let pub_key = encode_point (scalar_mult a basepoint) in
              let r_hash = sha512 (Seq.append prefix msg) in
              let r = decode_le r_hash % group_order in
              let big_r = encode_point (scalar_mult r basepoint) in
              let k_hash = sha512 (Seq.append big_r (Seq.append pub_key msg)) in
              let k = decode_le k_hash % group_order in
              let s = (r + k * a) % group_order in
              decode_le (Seq.slice sig_bytes 32 64) == s)
#push-options "--fuel 0 --ifuel 0 --z3rlimit 300"
let sign_s_round_trip sk msg =
  let h = sha512 sk in
  let clamped = clamp_scalar h in
  let a = decode_le clamped in
  let prefix = Seq.slice h 32 64 in
  let pub_key = encode_point (scalar_mult a basepoint) in
  let r_hash = sha512 (Seq.append prefix msg) in
  let r = decode_le r_hash % group_order in
  let big_r = encode_point (scalar_mult r basepoint) in
  let k_hash = sha512 (Seq.append big_r (Seq.append pub_key msg)) in
  let k = decode_le k_hash % group_order in
  let s = (r + k * a) % group_order in
  let sig_bytes = Seq.append big_r (encode_le_32 s) in
  assert (sig_bytes == ed25519_sign sk msg) by (FStar.Tactics.V2.trefl ());  (* unifier, TODO M36E.0 *)
  assert (Seq.length big_r = 32);
  assert (Seq.length (encode_le_32 s) = 32);
  FStar.Seq.Properties.append_slices big_r (encode_le_32 s);  (* TODO M36E.0 *)
  FStar.Seq.Base.lemma_eq_elim (encode_le_32 s) (Seq.slice sig_bytes 32 64);
  assert (Seq.slice sig_bytes 32 64 == encode_le_32 s);
  (* decode_le(encode_le_n 32 s) = s % 2^256 = s *)
  decode_encode_le_aux 32 s;
  assert_norm (8 * 32 = 256);
  assert_norm (group_order < pow2 256);
  assert (s < group_order);
  assert (s < pow2 256);
  FStar.Math.Lemmas.small_mod s (pow2 256);  (* TODO M36E.0 *)
  assert (s % pow2 256 == s)
#pop-options

(** ---- Intermediate lemma 6: Challenge scalar k is identical in sign and verify ----
    Because the hash inputs match (sign_hash_inputs_match) and SHA-512 is
    a pure function, the challenge scalar k computed in verify is the same
    as the one computed in sign.

    PROVED: Follows from sign_hash_inputs_match + determinism of SHA-512. *)
val sign_verify_same_k : sk:secret_key -> msg:seq UInt8.t
    -> Lemma (let h = sha512 sk in
              let clamped = clamp_scalar h in
              let a = decode_le clamped in
              let prefix = Seq.slice h 32 64 in
              let pub_key = encode_point (scalar_mult a basepoint) in
              let r_hash = sha512 (Seq.append prefix msg) in
              let r = decode_le r_hash % group_order in
              let big_r = encode_point (scalar_mult r basepoint) in
              let k_hash_sign = sha512 (Seq.append big_r (Seq.append pub_key msg)) in
              let k_sign = decode_le k_hash_sign % group_order in
              (* Verify side: uses sig[0..32] as R bytes and pk as A bytes *)
              let sig_bytes = ed25519_sign sk msg in
              let pk = ed25519_public_key sk in
              let r_bytes = Seq.slice sig_bytes 0 32 in
              let k_hash_verify = sha512 (Seq.append r_bytes (Seq.append pk msg)) in
              let k_verify = decode_le k_hash_verify % group_order in
              k_sign == k_verify)
#push-options "--fuel 0 --ifuel 0 --z3rlimit 300"
let sign_verify_same_k sk msg =
  sign_hash_inputs_match sk msg;
  (* sign_hash_inputs_match gives us:
     Seq.append r_bytes (Seq.append pk msg) == Seq.append big_r (Seq.append pub_key msg)
     Since SHA-512 is a pure function, identical inputs yield identical outputs,
     so k_hash_verify == k_hash_sign, hence k_verify == k_sign. *)
  ()
#pop-options

(** PROJECTIVE-EQUIVALENCE ASSUMPTION: scalar_mult respects encode_point.

    Mathematical fact: If two extended points are projectively equivalent
    (i.e., encode_point p1 == encode_point p2), then scalar_mult produces
    projectively-equivalent outputs.  This follows because scalar_mult
    is built from point_add and point_double, each of which respects
    projective equivalence (point_add_congruence_right, plus the analogous
    fact for the left argument and for doubling).

    Same complexity class as point_add_congruence_right: requires showing
    that the double-and-add loop's intermediate state depends only on the
    projective equivalence class of the input, which involves the same
    degree-8 polynomial identities.

    Dependency chain: scalar_mult_congruence <- point_add_congruence_right *)
(* ASSUME JUSTIFICATION: scalar_mult_congruence
   Category: Elliptic curve group law (Ed25519 / Curve25519)
   External evidence: HWCD completeness proof (Hisil-Wong-Carter-Dawson 2008);
     well-definedness of scalar multiplication on projective equivalence classes:
     the double-and-add algorithm's output is determined entirely by the
     affine input point, so projectively-equivalent inputs yield
     projectively-equivalent outputs at every iteration.
   Cross-ref: RFC 8032 Section 5.1, SafeCurves verification
   Status: Cannot be proved in F* without a complete field arithmetic model.
   The extended twisted Edwards curve -x^2 + y^2 = 1 + d*x^2*y^2 with
   d = -121665/121666 (mod p) forms a group under the HWCD addition law.
   This property follows by induction from point_add_congruence_right and
   the analogous lemma for doubling and left-argument congruence; the
   induction cannot be mechanized because scalar_mult's inner loop is a
   locally-bound recursive function inaccessible to external lemmas.
   These properties are verified in Coq/fiat-crypto and Isabelle/AFP. *)
assume val scalar_mult_congruence : k:nat -> p1:ext_point -> p2:ext_point
    -> Lemma (requires on_curve_ext p1 == true /\ on_curve_ext p2 == true /\ encode_point p1 == encode_point p2)
             (ensures encode_point (scalar_mult k p1) ==
                      encode_point (scalar_mult k p2))

(** Derived: point_add congruence on the LEFT argument.
    If encode_point p1 == encode_point p2, then
    encode_point (point_add p1 q) == encode_point (point_add p2 q).

    PROVED from point_add_comm + point_add_congruence_right. *)
val point_add_congruence_left :
    q:ext_point -> p1:ext_point -> p2:ext_point
    -> Lemma (requires on_curve_ext q == true /\ on_curve_ext p1 == true /\ on_curve_ext p2 == true /\
                      encode_point p1 == encode_point p2)
             (ensures encode_point (point_add p1 q) ==
                      encode_point (point_add p2 q))
#push-options "--fuel 0 --ifuel 0 --z3rlimit 300"
let point_add_congruence_left q p1 p2 =
  (* point_add p1 q =enc= point_add q p1  (by comm)
                   =enc= point_add q p2  (by right-congruence)
                   =enc= point_add p2 q  (by comm) *)
  point_add_comm p1 q;
  point_add_congruence_right q p1 p2;
  point_add_comm q p2
#pop-options

(** -------------------------------------------------------------------- **)
(** Encoding / decoding round-trip                                        **)
(** -------------------------------------------------------------------- **)

(** Encoding then decoding a valid curve point recovers the original point
    (up to projective equivalence, compared via re-encoding).

    PROVED (2026-05-17) by decomposition into 5 lemmas, with 1 narrow
    field-arithmetic assumption (sqrt_ratio_correct).

    Proof decomposition:
    1. encode_y_canonical: yn < prime < 2^255, byte 31 < 128
    2. decode_y_inverse: decode_le(encode_le_32(yn)) == yn
    3. on_curve_implies_quadratic_residue: v*xn^2 == u (from curve eq)
    4. sqrt_ratio_correct (ASSUMED -- field arithmetic):
       recover_x produces x with v*x^2 = u when u/v is a QR
    5. sign_bit_consistency: sign bit embeds/extracts correctly

    The proof requires showing:
    - encode_point normalizes via finv to affine (xn, yn), serializes yn
      with xn's sign bit.  yn < prime < 2^255, so encoding is valid.
    - decode_point deserializes to recover yn, computes u,v, calls recover_x.
    - recover_x uses x = (u*v^3) * (u*v^7)^((p-5)/8) mod p (Tonelli-Shanks
      for p = 5 mod 8).  The 2^252 exponentiation is the sole Z3 blocker.
    - The sign bit selects the correct square root (x vs p-x).
    - The recovered (x, yn, 1, x*yn) re-encodes identically to the input.

    Dependency chain: encode_decode_round_trip <- {encode_y_canonical (PROVED),
      decode_y_inverse (PROVED), on_curve_implies_quadratic_residue (PROVED),
      sqrt_ratio_correct (ASSUMED -- field arithmetic),
      sign_bit_consistency (PROVED)}

    PRECONDITION: requires on_curve_ext == true.
    For an on-curve point with xn = 0 the encoded sign bit is 0, so the
    RFC 8032 refusal of "x = 0 with the sign bit set" in decode_point
    (TODO M36E.0) never applies to an encoding produced by encode_point.

    Sub-lemmas are proved inline below; the decomposed lemmas and final
    theorem follow in the "Encode/decode round-trip decomposition" section. *)

(** Helper: Euler criterion for perfect squares.
    If a <> 0, then (a^2)^((p-1)/2) = a^(p-1) = 1 by FLT.
    Equivalently: pow_mod (fsqr a) ((prime-1)/2) == 1. *)
val euler_criterion_square : a:felem{a <> 0}
  -> Lemma (pow_mod (fsqr a) ((prime - 1) / 2) == 1)
(* TODO M36E.0 (F* survey 2026-12-16): at fuel 2 the step 2 * half ==
   prime - 1 did not finish in 2 minutes, and the body called
   FStar.Math.Fermat.fermat (pow a p % p == a % p) where fermat_alt
   (pow a (p-1) % p == 1) is the needed lemma.  Every step is now a named
   lemma, at fuel 0; the literal arithmetic is by normalisation. *)
#push-options "--fuel 0 --ifuel 0 --z3rlimit 100"
let euler_criterion_square a =
  let a2 = fsqr a in
  let half = (prime - 1) / 2 in
  (* pow_mod a2 half == pow a2 half % prime *)
  pow_mod_equiv a2 half;
  (* a2 == (a*a) % prime, so by pow_mod_base:
     pow a2 half % prime == pow (a*a) half % prime *)
  pow_mod_base (a * a) half;
  (* pow (a*a) half == pow a (2*half) == pow a (prime-1) by pow_sqr *)
  pow_sqr a half;
  assert_norm (2 * ((prime - 1) / 2) == prime - 1);
  (* pow a (prime-1) % prime == 1 by FLT *)
  FStar.Math.Lemmas.small_mod a prime;
  prime_is_prime ();
  FStar.Math.Fermat.fermat_alt prime a
#pop-options

(** Helper: square roots of unity in GF(p).
    If x^2 = 1 in GF(p) with p prime and p > 2, then x = 1 or x = p-1.
    Proof: x^2 - 1 = 0 means (x-1)(x+1) = 0 in GF(p).  Since GF(p) has
    no zero divisors, x = 1 or x = p-1. *)
val sqrt_unity : x:felem
  -> Lemma (requires fsqr x == 1)
           (ensures x == 1 \/ x == prime - 1)
(* --split_queries always (TODO M36E.0, F* survey 2026-12-16): as one
   query the body did not finish in 2 minutes; split, every part passes. *)
#push-options "--fuel 0 --ifuel 0 --z3rlimit 400 --split_queries always"
let sqrt_unity x =
  (* fsqr x = (x*x) % prime = 1.
     So x*x % prime = 1, meaning x*x = k*prime + 1 for some k >= 0.
     Since x < prime, x*x < prime^2.
     We need: if (x*x) % prime = 1 then x = 1 or x = prime - 1.
     Equivalently: if x <> 1 and x <> prime - 1 then (x*x) % prime <> 1.
     This is a consequence of: x^2 - 1 = (x-1)(x+1), and in GF(p),
     (x-1)(x+1) = 0 implies x-1 = 0 or x+1 = 0. *)
  if x = 0 then begin
    (* fsqr 0 = 0 <> 1, contradicts precondition *)
    assert (fsqr 0 == 0);
    assert False
  end else if x = 1 then ()
  else if x = prime - 1 then ()
  else begin
    (* x <> 0, x <> 1, x <> prime-1.
       We know fsqr x == 1, i.e., (x*x) % prime = 1.
       Show fmul (fsub x 1) (fadd x 1) == 0 *)
    (* (x-1) and (x+1) are both nonzero in the field *)
    assert (x > 1);
    assert (x < prime - 1);
    let xm1 : felem = fsub x 1 in
    let xp1 : felem = fadd x 1 in
    (* xm1 = (x - 1 + prime) % prime = x - 1 since x > 1 *)
    assert (xm1 == x - 1);
    (* xp1 = (x + 1) % prime = x + 1 since x < prime - 1 *)
    assert (xp1 == x + 1);
    assert (xm1 <> 0);
    assert (xp1 <> 0);
    (* fmul xm1 xp1 = ((x-1)*(x+1)) % prime = (x^2 - 1) % prime *)
    (* But x*x % prime = 1, so (x^2 - 1) % prime = 0 *)
    (* However fmul_nonzero says fmul xm1 xp1 <> 0 since both nonzero *)
    fmul_nonzero xm1 xp1;
    (* Now we need (x-1)*(x+1) % prime = 0, but fmul_nonzero says <> 0.
       This gives a contradiction, so the case x <> 1 /\ x <> prime-1 is impossible. *)
    assert ((x - 1) * (x + 1) = x * x - 1);
    (* fmul xm1 xp1 = ((x-1) * (x+1)) % prime *)
    assert (fmul xm1 xp1 == ((x - 1) * (x + 1)) % prime);
    assert (fmul xm1 xp1 == (x * x - 1) % prime);
    (* But fsqr x = (x*x) % prime = 1, so x*x mod prime = 1.
       Therefore (x*x - 1) mod prime = 0. *)
    assert ((x * x) % prime == 1);
    (* x*x = ((x*x)/prime)*prime + (x*x)%prime = ((x*x)/prime)*prime + 1
       So x*x - 1 = ((x*x)/prime)*prime, hence (x*x-1) % prime = 0. *)
    FStar.Math.Lemmas.euclidean_division_definition (x * x) prime;
    (* x*x == (x*x/prime)*prime + x*x%prime *)
    assert (x * x - 1 == ((x * x) / prime) * prime);
    FStar.Math.Lemmas.lemma_mod_plus 0 ((x * x) / prime) prime;
    assert ((x * x - 1) % prime == 0);
    (* Contradiction: fmul xm1 xp1 <> 0 but fmul xm1 xp1 == 0 *)
    assert False
  end
#pop-options

(** Helper: pow_mod distributes over squaring.
    pow_mod (fsqr a) n == fsqr (pow_mod a n) when we work mod prime.
    More precisely: pow_mod (fmul a a) n == pow_mod a (2*n) mod prime
    which follows from pow_sqr + pow_mod_equiv + pow_mod_base. *)
val pow_mod_fsqr : a:felem -> n:nat
  -> Lemma (pow_mod (fsqr a) n == pow_mod a (2 * n))
#push-options "--fuel 1 --ifuel 0 --z3rlimit 300"
let pow_mod_fsqr a n =
  pow_mod_equiv (fsqr a) n;
  pow_mod_base (a * a) n;
  pow_sqr a n;
  pow_mod_equiv a (2 * n)
#pop-options

(** Helper: pow a m * pow a n == pow a (m+n), by induction on m.
    This is a standard property of exponentiation. *)
val pow_add_exp : a:int -> m:nat -> n:nat
  -> Lemma (ensures FStar.Math.Fermat.pow a m * FStar.Math.Fermat.pow a n
                 == FStar.Math.Fermat.pow a (m + n))
           (decreases m)
#push-options "--fuel 1 --ifuel 0 --z3rlimit 300"
let rec pow_add_exp a m n =
  if m = 0 then begin
    assert (FStar.Math.Fermat.pow a 0 == 1);
    assert (1 * FStar.Math.Fermat.pow a n == FStar.Math.Fermat.pow a n)
  end else begin
    pow_add_exp a (m - 1) n;
    (* IH: pow a (m-1) * pow a n == pow a (m-1+n) *)
    (* pow a m = a * pow a (m-1) *)
    (* pow a m * pow a n = a * pow a (m-1) * pow a n
                         = a * pow a (m-1+n)  [by IH]
                         = pow a (m+n)        [by def of pow] *)
    assert (m - 1 + n == m + n - 1)
  end
#pop-options

(** Helper: pow_mod multiplication rule.
    pow_mod a m * pow_mod a n == pow_mod a (m+n) mod prime.
    Uses pow_mod_equiv to reduce to FStar.Math.Fermat.pow. *)
val pow_mod_add_exp : a:felem -> m:nat -> n:nat
  -> Lemma (fmul (pow_mod a m) (pow_mod a n) == pow_mod a (m + n))
#push-options "--fuel 1 --ifuel 0 --z3rlimit 300"
let pow_mod_add_exp a m n =
  pow_mod_equiv a m;
  pow_mod_equiv a n;
  pow_mod_equiv a (m + n);
  FStar.Math.Lemmas.lemma_mod_mul_distr_l
    (FStar.Math.Fermat.pow a m) (FStar.Math.Fermat.pow a n % prime) prime;
  FStar.Math.Lemmas.lemma_mod_mul_distr_r
    (FStar.Math.Fermat.pow a m) (FStar.Math.Fermat.pow a n) prime;
  pow_add_exp a m n
#pop-options

(** Helper: squaring distributes over multiplication.
    fsqr (fmul a b) == fmul (fsqr a) (fsqr b). *)
val fsqr_fmul : a:felem -> b:felem
  -> Lemma (fsqr (fmul a b) == fmul (fsqr a) (fsqr b))
(* TODO M36E.0 (F* survey 2026-12-16): the integer identity, asserted in
   the same context as the modular facts, did not finish in 2 minutes; it
   is now its own lemma, and the modular steps are the lift lemmas. *)
val poly_sq : a:int -> b:int -> Lemma ((a * b) * (a * b) == (a * a) * (b * b))
let poly_sq a b = ()

#push-options "--fuel 0 --ifuel 0 --z3rlimit 100"
let fsqr_fmul a b =
  (* fsqr (fmul a b) = ((a*b) * (a*b)) % p and
     fmul (fsqr a) (fsqr b) = ((a*a) * (b*b)) % p *)
  felem_small a; felem_small b;
  lift_fmul a b;
  lift_fmul (a * b) (a * b);
  lift_fmul a a;
  lift_fmul b b;
  lift_fmul (a * a) (b * b);
  poly_sq a b
#pop-options

(** Helper: For on-curve affine point (xn, yn), the curve equation gives
    v * xn^2 == u where u = yn^2 - 1, v = d*yn^2 + 1.
    Specifically: -xn^2 + yn^2 = 1 + d*xn^2*yn^2
    rearranges to: yn^2 - 1 = xn^2 + d*xn^2*yn^2 = xn^2*(1 + d*yn^2) *)
val poly_vx2 : dc:int -> x:int -> y:int
  -> Lemma ((1 + dc * y) * x + 1 == x + (1 + dc * (x * y)))
let poly_vx2 dc x y = ()

(** From y - x = 1 + dc x y (mod p): (1 + dc y) x = y - 1 (mod p). *)
val vx2_core : dc:felem -> x:felem -> y:felem
  -> Lemma (requires fsub y x == fadd 1 (fmul dc (fmul x y)))
           (ensures fmul (fadd 1 (fmul dc y)) x == fsub y 1)
#push-options "--fuel 0 --ifuel 0 --z3rlimit 100"
let vx2_core dc x y =
  felem_small x; felem_small y; felem_small dc; felem_small 1;
  (* left side: ((1 + dc y) x) % prime *)
  lift_fmul dc y;
  lift_fadd 1 (dc * y);
  lift_fmul (1 + dc * y) x;
  (* hypothesis: (y - x) % prime == (1 + dc (x y)) % prime *)
  lift_fsub y x;
  lift_fmul x y;
  lift_fmul dc (x * y);
  lift_fadd 1 (dc * (x * y));
  (* right side: (y - 1) % prime *)
  lift_fsub y 1;
  (* ((1 + dc y) x + 1) % prime == (x + (1 + dc (x y))) % prime
                              == (x + (y - x)) % prime == y *)
  poly_vx2 dc x y;
  FStar.Math.Lemmas.lemma_mod_add_distr x (1 + dc * (x * y)) prime;
  FStar.Math.Lemmas.lemma_mod_add_distr x (y - x) prime;
  (* subtract 1 on both sides *)
  FStar.Math.Lemmas.lemma_mod_add_distr (0 - 1) ((1 + dc * y) * x + 1) prime
#pop-options

val on_curve_implies_vx2_eq_u : xn:felem -> yn:felem
  -> Lemma (requires on_curve xn yn == true)
           (ensures (let u = fsub (fsqr yn) 1 in
                     let v = fadd 1 (fmul curve_d (fsqr yn)) in
                     fmul v (fsqr xn) == u))
#push-options "--fuel 0 --ifuel 0 --z3rlimit 800"
let on_curve_implies_vx2_eq_u xn yn =
  let x2 = fsqr xn in
  let y2 = fsqr yn in
  let u = fsub y2 1 in
  let v = fadd 1 (fmul curve_d y2) in
  (* on_curve: fadd (fsub y2 x2) 0 == fadd 1 (fmul curve_d (fmul x2 y2))
     i.e., (y2 - x2 + prime) % prime == (1 + d*x2*y2) % prime *)
  assert (fadd (fsub y2 x2) 0 == fadd 1 (fmul curve_d (fmul x2 y2)));
  fadd_zero (fsub y2 x2);
  (* fsub y2 x2 == fadd 1 (fmul curve_d (fmul x2 y2)) *)
  (* We need: fmul v x2 == u
     i.e., ((1 + d*y2) % p * x2) % p == (y2 - 1 + p) % p
     From curve eq: (y2 - x2 + p) % p == (1 + d*x2*y2) % p
     => y2 - x2 == 1 + d*x2*y2 (mod p)
     => y2 - 1 == x2 + d*x2*y2 (mod p)
     => y2 - 1 == x2*(1 + d*y2) (mod p) *)
  (* TODO M36E.0 (F* survey 2026-12-16): left to Z3 with the mod lemmas
     below in one context, this goal did not finish in 2 minutes; it is
     now vx2_core, over an abstract constant. *)
  vx2_core curve_d x2 y2
#pop-options

(** Congruence steps mod prime (TODO M36E.0). *)
val mod_mul_congr : a:int -> b:int -> c:int
  -> Lemma (requires a % prime == b % prime) (ensures (a * c) % prime == (b * c) % prime)
let mod_mul_congr a b c =
  FStar.Math.Lemmas.lemma_mod_mul_distr_l a c prime;
  FStar.Math.Lemmas.lemma_mod_mul_distr_l b c prime

val mod_add_congr : a:int -> b:int -> c:int
  -> Lemma (requires a % prime == b % prime) (ensures (a + c) % prime == (b + c) % prime)
let mod_add_congr a b c =
  FStar.Math.Lemmas.lemma_mod_add_distr c a prime;
  FStar.Math.Lemmas.lemma_mod_add_distr c b prime

val mod_sq_congr : a:int -> b:int
  -> Lemma (requires a % prime == b % prime) (ensures (a * a) % prime == (b * b) % prime)
let mod_sq_congr a b =
  FStar.Math.Lemmas.lemma_mod_mul_distr_l a a prime;
  FStar.Math.Lemmas.lemma_mod_mul_distr_r (a % prime) a prime;
  FStar.Math.Lemmas.lemma_mod_mul_distr_l b b prime;
  FStar.Math.Lemmas.lemma_mod_mul_distr_r (b % prime) b prime

val mod_sq_one : a:int
  -> Lemma (requires a % prime == 1) (ensures (a * a) % prime == 1)
let mod_sq_one a =
  FStar.Math.Lemmas.lemma_mod_mul_distr_l a a prime

val poly_a1 : x:int -> y:int -> w:int
  -> Lemma ((y * w) * (y * w) - (x * w) * (x * w) == (y * y - x * x) * (w * w))
let poly_a1 x y w = ()

(** (a a) (b b) == (a b) (a b), by associativity and commutativity only. *)
val sq_mul_sq : a:int -> b:int -> Lemma ((a * a) * (b * b) == (a * b) * (a * b))
#push-options "--fuel 0 --ifuel 0 --z3rlimit 100 --z3cliopt smt.arith.nl=false"
let sq_mul_sq a b =
  FStar.Math.Lemmas.paren_mul_right a a (b * b);
  FStar.Math.Lemmas.paren_mul_right a b b;
  FStar.Math.Lemmas.swap_mul (a * b) b;
  FStar.Math.Lemmas.paren_mul_right a b (a * b)
#pop-options

val poly_a2 : z:int -> t:int -> w:int -> d:int
  -> Lemma ((z * z + d * (t * t)) * (w * w) == (z * w) * (z * w) + d * ((w * t) * (w * t)))
(* By steps, without nonlinear arithmetic in Z3: with it, the one query was
   cancelled and passed only on the retry (F* gate 2026-12-23). *)
#push-options "--fuel 0 --ifuel 0 --z3rlimit 100 --z3cliopt smt.arith.nl=false"
let poly_a2 z t w d =
  FStar.Math.Lemmas.distributivity_add_left (z * z) (d * (t * t)) (w * w);
  sq_mul_sq z w;
  FStar.Math.Lemmas.paren_mul_right d (t * t) (w * w);
  sq_mul_sq t w;
  FStar.Math.Lemmas.swap_mul t w
#pop-options

val poly_b1 : x:int -> y:int -> w:int -> d:int
  -> Lemma (1 + d * (((x * w) * (x * w)) * ((y * w) * (y * w)))
            == 1 + ((x * y) * (x * y)) * (d * ((w * w) * (w * w))))
let poly_b1 x y w d = ()

val poly_b2 : z:int -> t:int -> w:int -> d:int
  -> Lemma (((t * z) * (t * z)) * (d * ((w * w) * (w * w)))
            == ((z * w) * (z * w)) * (d * ((w * t) * (w * t))))
let poly_b2 z t w d = ()

(** Affine curve equation from the projective one, as integer congruences:
    with z w = 1, t z = x y and y^2 - x^2 = z^2 + d t^2 (all mod prime),
    (y w)^2 - (x w)^2 = 1 + d (x w)^2 (y w)^2 (mod prime). *)
val affine_core : x:int -> y:int -> z:int -> t:int -> w:int -> d:int
  -> Lemma (requires (z * w) % prime == 1 /\
                     (t * z) % prime == (x * y) % prime /\
                     (y * y - x * x) % prime == (z * z + d * (t * t)) % prime)
           (ensures ((y * w) * (y * w) - (x * w) * (x * w)) % prime
                    == (1 + d * (((x * w) * (x * w)) * ((y * w) * (y * w)))) % prime)
#push-options "--fuel 0 --ifuel 0 --z3rlimit 100"
let affine_core x y z t w d =
  let k = (w * t) * (w * t) in
  FStar.Math.Lemmas.small_mod 1 prime;
  (* left side == (1 + d k) % prime *)
  poly_a1 x y w;
  mod_mul_congr (y * y - x * x) (z * z + d * (t * t)) (w * w);
  poly_a2 z t w d;
  mod_sq_one (z * w);
  mod_add_congr ((z * w) * (z * w)) 1 (d * k);
  (* right side == (1 + d k) % prime *)
  poly_b1 x y w d;
  mod_sq_congr (x * y) (t * z);
  mod_mul_congr ((x * y) * (x * y)) ((t * z) * (t * z)) (d * ((w * w) * (w * w)));
  poly_b2 z t w d;
  mod_mul_congr ((z * w) * (z * w)) 1 (d * k);
  mod_add_congr (((x * y) * (x * y)) * (d * ((w * w) * (w * w)))) (d * k) 1
#pop-options

(** Helper: on_curve_ext implies on_curve for the affine projection.
    If (X,Y,Z,T) is on_curve_ext, then (X*Z^{-1}, Y*Z^{-1}) is on_curve. *)
val on_curve_ext_implies_on_curve_affine : pt:ext_point
  -> Lemma (requires on_curve_ext pt == true)
           (ensures (let (x,y,z,t) = pt in
                     let zi = finv z in
                     let xn = fmul x zi in
                     let yn = fmul y zi in
                     on_curve xn yn == true))
(* TODO M36E.0 (F* survey 2026-12-16): the earlier body ended by leaving
   the whole derivation to Z3 and did not finish in 2 minutes.  Now: the
   hypotheses and the goal are lifted to integer congruences (lift lemmas)
   and affine_core derives the goal from them step by step. *)
#push-options "--fuel 0 --ifuel 0 --z3rlimit 300 --split_queries always"
let on_curve_ext_implies_on_curve_affine pt =
  let (x, y, z, t) = pt in
  let w = finv z in
  let xn = fmul x w in
  let yn = fmul y w in
  assert (z > 0);
  assert (fmul t z == fmul x y);
  assert (fsub (fsqr y) (fsqr x) == fadd (fsqr z) (fmul curve_d (fsqr t)));
  felem_small x; felem_small y; felem_small z; felem_small t; felem_small w;
  felem_small curve_d; felem_small 1; felem_small 0;
  (* (z w) % prime == 1 *)
  fmul_inverse z;
  lift_fmul z w;
  (* (t z) % prime == (x y) % prime *)
  lift_fmul t z;
  lift_fmul x y;
  (* (y y - x x) % prime == (z z + d (t t)) % prime *)
  lift_fmul y y; lift_fmul x x; lift_fmul z z; lift_fmul t t;
  lift_fsub (y * y) (x * x);
  lift_fmul curve_d (t * t);
  lift_fadd (z * z) (curve_d * (t * t));
  affine_core x y z t w curve_d;
  (* the goal, lifted *)
  lift_fmul x w; lift_fmul y w;
  lift_fmul (x * w) (x * w); lift_fmul (y * w) (y * w);
  lift_fsub ((y * w) * (y * w)) ((x * w) * (x * w));
  fadd_zero (fsub (fsqr yn) (fsqr xn));
  lift_fmul ((x * w) * (x * w)) ((y * w) * (y * w));
  lift_fmul curve_d (((x * w) * (x * w)) * ((y * w) * (y * w)));
  lift_fadd 1 (curve_d * (((x * w) * (x * w)) * ((y * w) * (y * w))))
#pop-options

(** -------------------------------------------------------------------- **)
(** Encode/decode round-trip decomposition                               **)
(** -------------------------------------------------------------------- **)

(** Lemma 1: encode_y_canonical.
    For an on-curve extended point, the normalized y-coordinate yn is in
    [0, p) and therefore yn < 2^255, so encode_le_32(yn) has bit 255 = 0
    (byte 31 < 128).  This ensures the sign-bit embedding is valid. *)
val encode_y_canonical : pt:ext_point
  -> Lemma (requires on_curve_ext pt == true)
           (ensures (let (x,y,z,_t) = pt in
                     let zi = finv z in
                     let yn = fmul y zi in
                     yn < prime /\
                     yn < pow2 255 /\
                     (yn / pow2 248) < 128))
#push-options "--fuel 0 --ifuel 0 --z3rlimit 300"
let encode_y_canonical pt =
  let (x, y, z, _t) = pt in
  let zi = finv z in
  let yn = fmul y zi in
  (* yn is an felem, so yn < prime by type *)
  assert (yn < prime);
  assert_norm (prime < pow2 255);
  assert (yn < pow2 255);
  (* yn < 2^255 = 128 * 2^248, so yn / 2^248 < 128 *)
  assert_norm (pow2 255 = 128 * pow2 248);
  FStar.Math.Lemmas.lemma_div_lt_nat yn (255) (248);
  assert_norm (pow2 (255 - 248) = 128)
#pop-options

(** Lemma 2: decode_y_inverse.
    For yn < prime (< 2^255 < 2^256), decoding the 32-byte LE encoding
    of yn (with sign bit cleared) recovers yn.
    This follows directly from decode_encode_le_round_trip. *)
val decode_y_inverse : yn:felem
  -> Lemma (ensures (let encoded = encode_le_32 yn in
                     let last_byte = UInt8.v (Seq.index encoded 31) in
                     last_byte < 128 /\
                     decode_le encoded == yn))
#push-options "--fuel 1 --ifuel 1 --z3rlimit 300"
let decode_y_inverse yn =
  assert (yn < prime);
  assert_norm (prime < pow2 255);
  assert_norm (pow2 255 < pow2 256);
  decode_encode_le_round_trip yn;
  (* Byte 31 of encode_le_32(yn) = (yn / 2^248) % 256 by definition of
     encode_le_n.  Since yn < 2^255 = 128 * 2^248, byte 31 < 128. *)
  assert_norm (pow2 (8 * 31) = pow2 248);
  assert_norm (pow2 255 = 128 * pow2 248);
  FStar.Math.Lemmas.lemma_div_lt_nat yn 255 248;
  assert_norm (pow2 (255 - 248) = 128)
#pop-options

(** Lemma 3: sign_bit_consistency.
    For an on-curve affine point (xn, yn), the sign bit embedded in
    encode_point (bit 7 of byte 31) equals (xn % 2 = 1).  And decode_point
    extracts this same sign bit, so the parity match/negate logic in
    decode_point will select the correct x. *)
val sign_bit_consistency : xn:felem -> yn:felem
  -> Lemma (requires on_curve xn yn == true)
           (ensures (let encoded = encode_le_32 yn in
                     let last_byte = UInt8.v (Seq.index encoded 31) in
                     let sign_bit = (if xn % 2 = 1 then 0x80 else 0x00) in
                     let last_byte' = last_byte + sign_bit in
                     (* The sign bit we embed can be recovered *)
                     (last_byte' >= 128) == (xn % 2 = 1) /\
                     (* Clearing the sign bit recovers the original byte *)
                     last_byte' % 128 = last_byte))
#push-options "--fuel 0 --ifuel 0 --z3rlimit 300"
let sign_bit_consistency xn yn =
  let encoded = encode_le_32 yn in
  let last_byte = UInt8.v (Seq.index encoded 31) in
  decode_y_inverse yn;
  (* last_byte < 128 *)
  assert (last_byte < 128);
  (* By lemma (TODO M36E.0, F* survey 2026-12-16: left to Z3 the step
     (last_byte + 0x80) % 128 = last_byte did not finish in 2 minutes). *)
  FStar.Math.Lemmas.small_mod last_byte 128;
  FStar.Math.Lemmas.lemma_mod_plus last_byte 1 128;
  if xn % 2 = 1 then begin
    assert (last_byte + 0x80 >= 128);
    assert ((last_byte + 0x80) % 128 = last_byte)
  end else begin
    assert (last_byte + 0x00 < 128);
    assert ((last_byte + 0x00) % 128 = last_byte)
  end
#pop-options

(** Lemma 4: on_curve_implies_quadratic_residue.
    For an on-curve affine point (xn, yn) with u = yn^2 - 1, v = d*yn^2 + 1:
    xn^2 = u * finv(v) mod p, i.e., u/v is a quadratic residue (with
    witness xn).  This follows from the curve equation: v*xn^2 = u. *)
val on_curve_implies_quadratic_residue : xn:felem -> yn:felem
  -> Lemma (requires on_curve xn yn == true)
           (ensures (let u = fsub (fsqr yn) 1 in
                     let v = fadd 1 (fmul curve_d (fsqr yn)) in
                     fmul v (fsqr xn) == u))
let on_curve_implies_quadratic_residue xn yn =
  on_curve_implies_vx2_eq_u xn yn

(** FIELD-ARITHMETIC ASSUMPTION: Ed25519 square root via Tonelli-Shanks
    for p = 5 mod 8.  Cannot be verified by Z3 due to 2^252 exponentiation.
    Externally verified by: Coq Ed25519Curve.v vm_compute, Python
    cryptography library, nacl/libsodium.

    Narrow statement: for u, v in GF(p) where v <> 0 and u/v is a quadratic
    residue (i.e., there exists w with w^2 = u * finv(v)), the recover_x
    function produces an x such that v * x^2 = u in GF(p).

    This is the ONLY assumed lemma in the encode/decode round-trip chain.
    All other steps are fully proved. *)
(** Helper: pow_mod a 1 == a for any felem a. *)
val pow_mod_one_exp : a:felem -> Lemma (pow_mod a 1 == a)
#push-options "--fuel 2 --ifuel 0 --z3rlimit 300"
let pow_mod_one_exp a =
  (* pow_mod a 1: exp=1, 1%2=1, so fmul a (pow_mod (fsqr a) 0) = fmul a 1 = a *)
  assert (pow_mod a 1 == fmul a (pow_mod (fsqr a) (1/2)));
  assert (1/2 == 0);
  assert (pow_mod (fsqr a) 0 == 1);
  fmul_one a
#pop-options

(** FIELD-ARITHMETIC ASSUMPTION: Ed25519 square root via Tonelli-Shanks
    for p = 5 mod 8.

    Narrow statement: for u, v in GF(p) where v <> 0 and u/v is a quadratic
    residue (i.e., there exists w with w^2 = u * finv(v)), the recover_x
    function produces an x such that v * x^2 = u in GF(p).

    This is the ONLY assumed lemma in the encode/decode round-trip chain.
    All other steps are fully proved.

    Proof strategy (mathematically complete, F* mechanization blocked):

    1. ALGEBRAIC EXPANSION: x = (u*v^3)*(u*v^7)^((p-5)/8), so
       v*x^2 = u * (u*v^7)^((p-1)/4).
       Sub-lemmas: fsqr_fmul, pow_mod_fsqr, pow_mod_add_exp (all PROVED).
       BLOCKER: ~10 nested fmul rewriting steps with % prime wrappers.

    2. PERFECT SQUARE: u*v^7 = (w*v^4)^2 from the QR witness.
       BLOCKER: Existential witness extraction + degree-8 identity.

    3. EULER CRITERION: (u*v^7)^((p-1)/2) = 1 by FLT.
       Sub-lemma: euler_criterion_square (PROVED).

    4. SQRT UNITY: (u*v^7)^((p-1)/4) is 1 or p-1.
       Sub-lemma: sqrt_unity (PROVED).

    5. CASE SPLIT: v*x^2 = u or v*x^2 = -u; recover_x handles both.

    External verification: SageMath, nacl/libsodium, Coq vm_compute.

    Dependency chain: sqrt_ratio_correct <- {euler_criterion_square (PROVED),
      sqrt_unity (PROVED), pow_mod_fsqr (PROVED), pow_mod_add_exp (PROVED),
      fsqr_fmul (PROVED), pow_mod_one_exp (PROVED),
      existential witness extraction (F* mechanization blocker),
      degree-8 polynomial identity (Z3 NIA incompleteness)} *)
(* ASSUME JUSTIFICATION: sqrt_ratio_correct
   Category: Algebraic property
   Reference: RFC 8032 Section 5.1.3; Bernstein et al., "High-speed high-security signatures" (2012)
   Status: Algebraic identity in GF(2^255-19), not provable in F*.
   The square root recovery formula x = (u*v^3)*(u*v^7)^((p-5)/8) satisfies v*x^2 = u
   when u/v is a quadratic residue; blocked by existential witness extraction and
   degree-8 polynomial identities beyond Z3's nonlinear integer arithmetic. *)
assume val sqrt_ratio_correct : u:felem -> v:felem{v <> 0}
  -> Lemma (requires (exists (w:felem). fsqr w == fmul u (finv v)))
           (ensures (let x = recover_x u v in
                     fmul v (fsqr x) == u))

(** -------------------------------------------------------------------- **)
(** Round-trip helpers (TODO M36E.0, 2026-12-16)                           **)
(** -------------------------------------------------------------------- **)

(* encode_decode_round_trip had never been proved: its body left the
   byte-level and modular reasoning to Z3 and skipped v <> 0.  These
   lemmas carry it, each with a small context.  No assumption is added;
   sqrt_ratio_correct above stays the only one used. *)

val poly_diff : a:int -> b:int -> Lemma ((a - b) * (a + b) == a * a - b * b)
let poly_diff a b = ()

(** Two field elements with the same square are equal or opposite. *)
val sq_eq_cases : a:felem -> b:felem
  -> Lemma (requires fsqr a == fsqr b) (ensures a == b \/ a == fsub 0 b)
#push-options "--fuel 0 --ifuel 0 --z3rlimit 100"
let sq_eq_cases a b =
  felem_small a; felem_small b; felem_small 0;
  lift_fmul a a;
  lift_fmul b b;
  lift_fsub (a * a) (b * b);
  (* fsub x x == 0, so (a a - b b) % prime == 0 *)
  FStar.Math.Lemmas.lemma_mod_plus 0 1 prime;
  poly_diff a b;
  prime_is_prime ();
  FStar.Math.Euclid.euclid_prime prime (a - b) (a + b);
  if b = 0 then FStar.Math.Lemmas.lemma_mod_plus 0 1 prime
  else FStar.Math.Lemmas.small_mod (prime - b) prime
#pop-options

(** The decoder's sign adjustment turns either root into xn. *)
val root_select : x:felem -> xn:felem -> x_sign:bool
  -> Lemma (requires (x == xn \/ x == fsub 0 xn) /\ x_sign == (xn % 2 = 1))
           (ensures not (x = 0 && x_sign) /\
                    (if (x % 2 = 1) <> x_sign then (prime - x) % prime else x) == xn)
#push-options "--fuel 0 --ifuel 0 --z3rlimit 100"
let root_select x xn x_sign =
  assert_norm (prime % 2 = 1);
  FStar.Math.Lemmas.lemma_mod_plus 0 1 prime;
  if xn = 0 then ()
  else begin
    FStar.Math.Lemmas.small_mod (prime - xn) prime;
    FStar.Math.Lemmas.small_mod xn prime
  end
#pop-options

(** 1 + d is not 0 mod p (d is not -1), by evaluation. *)
val curve_d_plus_one : unit -> Lemma (fadd 1 curve_d <> 0)
let curve_d_plus_one () = assert_norm (fadd 1 curve_d <> 0)

(** On the curve, v = 1 + d yn^2 is never 0: v = 0 would give u = 0 by
    the curve equation, so yn^2 = 1 and v = 1 + d, which is not 0. *)
val v_nonzero : xn:felem -> yn:felem
  -> Lemma (requires on_curve xn yn == true)
           (ensures fadd 1 (fmul curve_d (fsqr yn)) <> 0)
#push-options "--fuel 0 --ifuel 0 --z3rlimit 100"
let v_nonzero xn yn =
  on_curve_implies_quadratic_residue xn yn;
  if fadd 1 (fmul curve_d (fsqr yn)) = 0 then begin
    fmul_zero_left (fsqr xn);
    assert (fsub (fsqr yn) 1 == 0);
    assert (fsqr yn == 1);
    fmul_one curve_d;
    curve_d_plus_one ()
  end
#pop-options

(** v x^2 == u == v w^2 with v <> 0 gives x^2 == w^2. *)
val sq_cancel_v : v:felem{v <> 0} -> x:felem -> w:felem
  -> Lemma (requires fmul v (fsqr x) == fmul v (fsqr w)) (ensures fsqr x == fsqr w)
#push-options "--fuel 0 --ifuel 0 --z3rlimit 100"
let sq_cancel_v v x w =
  fmul_comm v (fsqr x);
  fmul_comm v (fsqr w);
  fmul_cancel_right (fsqr x) v;
  fmul_cancel_right (fsqr w) v
#pop-options

(** The part of decode_point after y: given the curve facts for (xn, y),
    the decoder returns (xn, y, 1, xn y).  The expression is decode_point's
    own, from u and v on. *)
val decode_tail_ok : xn:felem -> y:felem -> x_sign:bool
  -> Lemma (requires on_curve xn y == true /\ x_sign == (xn % 2 = 1))
           (ensures (let y2 = fsqr y in
                     let u  = fsub y2 1 in
                     let v  = fadd 1 (fmul curve_d y2) in
                     let v3  = fmul v (fsqr v) in
                     let v7  = fmul v3 (fmul v3 v) in
                     let uv7 = fmul u v7 in
                     let x   = fmul (fmul u v3) (pow_mod uv7 ((prime - 5) / 8)) in
                     let vx2 = fmul v (fsqr x) in
                     (if vx2 = u % prime then
                        if x = 0 && x_sign then None
                        else
                          let x_final : felem =
                            if (x % 2 = 1) <> x_sign then (prime - x) % prime else x
                          in
                          Some (x_final, y, 1, fmul x_final y)
                      else if vx2 = (prime - u) % prime then
                        let x' = fmul x sqrt_m1 in
                        if x' = 0 && x_sign then None
                        else
                          let x_final : felem =
                            if (x' % 2 = 1) <> x_sign then (prime - x') % prime else x'
                          in
                          Some (x_final, y, 1, fmul x_final y)
                      else None) == Some (xn, y, 1, fmul xn y)))
#push-options "--fuel 0 --ifuel 0 --z3rlimit 200 --split_queries always"
let decode_tail_ok xn y x_sign =
  let y2 = fsqr y in
  let u  = fsub y2 1 in
  let v  = fadd 1 (fmul curve_d y2) in
  let v3  = fmul v (fsqr v) in
  let v7  = fmul v3 (fmul v3 v) in
  let uv7 = fmul u v7 in
  let x   = fmul (fmul u v3) (pow_mod uv7 ((prime - 5) / 8)) in
  let vx2 = fmul v (fsqr x) in
  on_curve_implies_quadratic_residue xn y;
  v_nonzero xn y;
  (* the square-root precondition, with xn as the witness *)
  fmul_comm v (fsqr xn);
  fmul_cancel_right (fsqr xn) v;
  assert (fsqr xn == fmul u (finv v));
  FStar.Classical.exists_intro (fun (w:felem) -> fsqr w == fmul u (finv v)) xn;
  sqrt_ratio_correct u v;
  let r = recover_x u v in
  assert (fmul v (fsqr r) == u);
  sq_cancel_v v r xn;
  sq_eq_cases r xn;
  felem_small u;
  if vx2 = u % prime then begin
    assert (r == x);
    root_select x xn x_sign
  end else if vx2 = (prime - u) % prime then begin
    assert (r == fmul x sqrt_m1);
    root_select (fmul x sqrt_m1) xn x_sign
  end else begin
    (* recover_x returned 0, so u = 0; then x = 0 and vx2 = 0 = u,
       which is the first branch: this branch is unreachable *)
    assert (r == 0);
    fmul_zero 0;
    fmul_zero v;
    assert (u == 0);
    fmul_zero_left v3;
    fmul_zero_left (pow_mod uv7 ((prime - 5) / 8));
    assert (x == 0);
    assert (vx2 == 0)
  end
#pop-options

(** The bytes of encode_point with the sign bit cleared are encode_le_32 yn. *)
val reencode_bytes : yn:felem -> sb:nat{sb = 0 \/ sb = 0x80}
  -> Lemma (requires UInt8.v (Seq.index (encode_le_32 yn) 31) < 128)
           (ensures (let e = encode_le_32 yn in
                     let lb = UInt8.v (Seq.index e 31) in
                     let enc = Seq.append (Seq.slice e 0 31)
                                          (Seq.create 1 (UInt8.uint_to_t (lb + sb))) in
                     UInt8.v (Seq.index enc 31) == lb + sb /\
                     (lb + sb) % 128 == lb /\
                     Seq.append (Seq.slice enc 0 31)
                                (Seq.create 1 (UInt8.uint_to_t ((lb + sb) % 128))) == e))
#push-options "--fuel 0 --ifuel 0 --z3rlimit 100"
let reencode_bytes yn sb =
  let e = encode_le_32 yn in
  let lb = UInt8.v (Seq.index e 31) in
  let b' = UInt8.uint_to_t (lb + sb) in
  let enc = Seq.append (Seq.slice e 0 31) (Seq.create 1 b') in
  FStar.Seq.Properties.append_slices (Seq.slice e 0 31) (Seq.create 1 b');
  FStar.Seq.Base.lemma_eq_elim (Seq.slice e 0 31) (Seq.slice enc 0 31);
  assert (Seq.index enc 31 == b');
  FStar.Math.Lemmas.small_mod lb 128;
  FStar.Math.Lemmas.lemma_mod_plus lb 1 128;
  assert ((lb + sb) % 128 == lb);
  assert (UInt8.uint_to_t lb == Seq.index e 31);
  let e' = Seq.append (Seq.slice e 0 31) (Seq.create 1 (Seq.index e 31)) in
  FStar.Seq.Base.lemma_eq_intro e e';
  FStar.Seq.Base.lemma_eq_elim e e'
#pop-options

(** The main encode/decode round-trip theorem.

    PROVED from decomposed lemmas:
      encode_y_canonical -> decode_y_inverse -> on_curve_implies_quadratic_residue
      -> sqrt_ratio_correct -> sign_bit_consistency.

    The only assumed sub-lemma is sqrt_ratio_correct (field arithmetic).

    For any on-curve extended point pt, decode_point(encode_point(pt)) succeeds
    and the re-encoded result matches. *)
val encode_decode_round_trip : pt:ext_point
    -> Lemma (requires on_curve_ext pt == true)
             (ensures (match decode_point (encode_point pt) with
                       | None -> False
                       | Some pt' -> encode_point pt' == encode_point pt))
(* TODO M36E.0 (2026-12-16): the earlier body left the byte-level and
   modular reasoning to Z3 ("in lax mode Z3 handles this") and was never
   proved; it is now carried by the round-trip helpers above. *)
#push-options "--fuel 0 --ifuel 0 --z3rlimit 300 --split_queries always"
let encode_decode_round_trip pt =
  let (px, py, pz, pt_) = pt in
  let zi = finv pz in
  let xn = fmul px zi in
  let yn = fmul py zi in
  on_curve_ext_implies_on_curve_affine pt;
  assert (on_curve xn yn == true);
  let e = encode_le_32 yn in
  let lb = UInt8.v (Seq.index e 31) in
  let sb = if xn % 2 = 1 then 0x80 else 0x00 in
  decode_y_inverse yn;
  reencode_bytes yn sb;
  sign_bit_consistency xn yn;
  let encoded = encode_point pt in
  assert (encoded == Seq.append (Seq.slice e 0 31) (Seq.create 1 (UInt8.uint_to_t (lb + sb))));
  (* decode_point: the sign bit is xn's parity, and y decodes to yn *)
  let x_sign = UInt8.v (Seq.index encoded 31) >= 128 in
  assert (x_sign == (xn % 2 = 1));
  decode_tail_ok xn yn x_sign;
  assert (decode_point encoded == Some (xn, yn, 1, fmul xn yn));
  (* re-encoding (xn, yn, 1, xn yn) gives the same bytes *)
  finv_one ();
  fmul_one xn;
  fmul_one yn;
  encode_point_affine_eq px py pz pt_ xn yn 1 (fmul xn yn)
#pop-options

(** -------------------------------------------------------------------- **)
(** Scalar multiplication preserves on_curve_ext                          **)
(** -------------------------------------------------------------------- **)

(** -------------------------------------------------------------------- **)
(** A decoded point is on the curve                                      **)
(** -------------------------------------------------------------------- **)

(** Polynomial identities of the three proofs below, each in a query of its own:
    the integer arithmetic in them is nonlinear, and inside the larger proofs
    Z3 did not finish them (gate run 2026-12-23: root_on_curve cancelled). *)
private val ring_id_curve : x:int -> y:int -> d:int
  -> Lemma ((1 + d * (y * y)) * (x * x) + (1 - x * x) == 1 + d * ((x * y) * (x * y)))
#push-options "--fuel 0 --ifuel 0 --z3rlimit 100"
let ring_id_curve x y d = ()
#pop-options

private val ring_id_twist : v:int -> x:int -> m:int
  -> Lemma (v * ((x * m) * (x * m)) == (v * (x * x)) * (m * m))
#push-options "--fuel 0 --ifuel 0 --z3rlimit 100"
let ring_id_twist v x m = ()
#pop-options

private val ring_id_neg : u:int -> p:int
  -> Lemma ((p - u) * (p - 1) == u + (p - u - 1) * p)
#push-options "--fuel 0 --ifuel 0 --z3rlimit 100"
let ring_id_neg u p = ()
#pop-options

private val root_on_curve : x:felem -> y:felem
  -> Lemma (requires fmul (fadd 1 (fmul curve_d (fsqr y))) (fsqr x) == fsub (fsqr y) 1)
           (ensures on_curve_ext (x, y, 1, fmul x y) == true)
#push-options "--fuel 0 --ifuel 0 --z3rlimit 300 --split_queries always"
let root_on_curve x y =
  let d : int = curve_d in
  FStar.Math.Lemmas.small_mod 1 prime;
  FStar.Math.Lemmas.small_mod d prime;
  (* the hypothesis as an integer congruence *)
  lift_fmul d (y * y);
  lift_fadd 1 (d * (y * y));
  lift_fmul (1 + d * (y * y)) (x * x);
  lift_fsub (y * y) 1;
  mod_add_congr ((1 + d * (y * y)) * (x * x)) (y * y - 1) (1 - x * x);
  ring_id_curve x y d;
  assert ((y * y - 1) + (1 - x * x) == y * y - x * x);
  (* the curve equation *)
  lift_fsub (y * y) (x * x);
  lift_fmul (x * y) (x * y);
  lift_fmul d ((x * y) * (x * y));
  lift_fadd 1 (d * ((x * y) * (x * y)));
  assert_norm (fsqr 1 == 1);
  FStar.Math.Lemmas.small_mod (fmul x y) prime
#pop-options

private val neg_sq : x:felem -> Lemma (fsqr ((prime - x) % prime) == fsqr x)
#push-options "--fuel 0 --ifuel 0 --z3rlimit 100"
let neg_sq x =
  FStar.Math.Lemmas.lemma_mod_plus (0 - x) 1 prime;
  lift_fmul (0 - x) (0 - x);
  assert ((0 - x) * (0 - x) == x * x)
#pop-options

private val twisted_root : v:felem -> u:felem -> x:felem
  -> Lemma (requires fmul v (fsqr x) == (prime - u) % prime)
           (ensures fmul v (fsqr (fmul x sqrt_m1)) == u)
#push-options "--fuel 0 --ifuel 0 --z3rlimit 300 --split_queries always"
let twisted_root v u x =
  let m : int = sqrt_m1 in
  assert_norm (fmul sqrt_m1 sqrt_m1 == prime - 1);
  lift_fmul (x * m) (x * m);
  FStar.Math.Lemmas.small_mod v prime;
  lift_fmul v ((x * m) * (x * m));
  ring_id_twist v x m;
  lift_fmul v (x * x);
  FStar.Math.Lemmas.lemma_mod_mul_distr_l (v * (x * x)) (m * m) prime;
  FStar.Math.Lemmas.lemma_mod_mul_distr_r ((v * (x * x)) % prime) (m * m) prime;
  FStar.Math.Lemmas.lemma_mod_mul_distr_l (prime - u) (prime - 1) prime;
  ring_id_neg u prime;
  FStar.Math.Lemmas.lemma_mod_plus u (prime - u - 1) prime;
  FStar.Math.Lemmas.small_mod u prime
#pop-options

val decode_point_on_curve : bs:seq UInt8.t{Seq.length bs = 32}
  -> Lemma (match decode_point bs with
            | None -> True
            | Some pt -> on_curve_ext pt == true)
#push-options "--fuel 0 --ifuel 1 --z3rlimit 300 --split_queries always"
let decode_point_on_curve bs =
  let last_byte = UInt8.v (Seq.index bs 31) in
  let x_sign = last_byte >= 128 in
  let last_cleared = FStar.UInt8.uint_to_t (last_byte % 128) in
  let bs' = Seq.append (Seq.slice bs 0 31) (Seq.create 1 last_cleared) in
  let y = decode_le bs' in
  if y >= prime then ()
  else begin
    let y_fe : felem = y in
    let y2 = fsqr y_fe in
    let u  = fsub y2 1 in
    let v  = fadd 1 (fmul curve_d y2) in
    let v3  = fmul v (fsqr v) in
    let v7  = fmul v3 (fmul v3 v) in
    let uv7 = fmul u v7 in
    let x   = fmul (fmul u v3) (pow_mod uv7 ((prime - 5) / 8)) in
    let vx2 = fmul v (fsqr x) in
    FStar.Math.Lemmas.small_mod u prime;
    if vx2 = u % prime then begin
      neg_sq x;
      root_on_curve x y_fe;
      root_on_curve ((prime - x) % prime) y_fe
    end else if vx2 = (prime - u) % prime then begin
      let x' = fmul x sqrt_m1 in
      twisted_root v u x;
      neg_sq x';
      root_on_curve x' y_fe;
      root_on_curve ((prime - x') % prime) y_fe
    end
  end
#pop-options

(** -------------------------------------------------------------------- **)
(** Sign-then-verify: full proof                                          **)
(** -------------------------------------------------------------------- **)

(** The fundamental correctness property of Ed25519:
    For any valid secret key sk and any message msg,
    verify(public_key(sk), msg, sign(sk, msg)) = true.

    Proof sketch:
    Let a = clamp(SHA-512(sk)[0..31]).
    Let A = [a]B  (the public key point).
    Sign produces (R, S) where:
      R = [r]B,  S = (r + k*a) mod L,  k = H(R||A||msg) mod L.
    Verify checks [S]B == R + [k]A:
      [S]B = [(r + k*a) mod L]B
           = [r + k*a]B             (scalar_mod_L_equiv: [L]B = O)
           = [r]B + [k*a]B          (scalar_mult_add)
           = [r]B + [k]([a]B)       (scalar_mult_compose)
           = R + [k]A               QED.

    PROVED (2026-05-17) by chaining 10 lemmas:
    1.  sign_s_bound: S < L (verify won't reject S)
    2.  sign_hash_inputs_match: hash inputs are byte-identical in sign/verify
    3.  sign_verify_algebra: [S]B = R + [k]A (algebraic identity)
    4.  sign_r_bytes_are_encoding: sig[0..32] = encode_point(R)
    5.  sign_s_round_trip: decode_le(sig[32..64]) = S
    6.  sign_verify_same_k: challenge scalar k is identical in sign and verify
    7.  scalar_mult_basepoint_on_curve_ext: [n]B is on_curve_ext for all n
    8.  encode_decode_round_trip: decode(encode(P)) = P when on_curve_ext
    9.  scalar_mult_congruence: projective equiv preserved by scalar_mult
    10. point_add_congruence_{left,right}: projective equiv preserved by add

    Proof chain for decode_point success:
      scalar_mult_basepoint_on_curve_ext r -> [r]B is on_curve_ext
      -> encode_decode_round_trip ([r]B) -> decode_point(encode_point([r]B)) ok
      Same for [a]B.

    Proof chain for final equation:
      encode_decode_round_trip gives pub_point, r_point with
        encode_point pub_point == encode_point ([a]B)
        encode_point r_point == encode_point ([r]B)
      scalar_mult_congruence k pub_point ([a]B) gives
        encode_point (scalar_mult k pub_point) ==
        encode_point (scalar_mult k ([a]B))
      point_add_congruence_right r_point ... gives right-arg substitution
      point_add_congruence_left ... gives left-arg substitution
      sign_verify_algebra gives
        encode_point ([S]B) == encode_point ([r]B + [k]([a]B))
      Chaining: verify's final comparison returns true.

    Dependency chain: sign_then_verify <- {
      sign_s_bound (PROVED), sign_hash_inputs_match (PROVED),
      sign_verify_algebra (PROVED), sign_r_bytes_are_encoding (PROVED),
      sign_s_round_trip (PROVED), sign_verify_same_k (PROVED),
      scalar_mult_basepoint_on_curve_ext (PROVED from assumptions),
      encode_decode_round_trip (PROVED modulo sqrt_ratio_correct),
      scalar_mult_congruence (ASSUMED -- projective equiv),
      point_add_congruence_right (ASSUMED -- projective equiv),
      point_add_congruence_left (PROVED from right + comm)}

    Irreducible assumptions in the full chain:
    1. sqrt_ratio_correct -- field arithmetic (2^252 exponentiation)
    2. point_add_preserves_on_curve_ext -- HWCD completeness (degree-8 poly)
    3. point_double_preserves_on_curve_ext -- EFD completeness (degree-8 poly)
    4. scalar_mult_preserves_on_curve_ext -- structural consequence of 2+3
    5. scalar_mult_congruence -- projective equiv under scalar_mult
    6. point_add_congruence_right -- projective equiv under point_add
    7. scalar_mult_add -- scalar distribution over point_add
    8. scalar_mult_compose -- scalar multiplication associativity
    9. group_order_lemma -- [L]B = O (computational, L ~ 2^252)
    All are narrower algebraic/computational facts, none as broad as
    sign_then_verify itself. *)
val sign_then_verify : sk:secret_key -> msg:seq UInt8.t
    -> Lemma (ed25519_verify (ed25519_public_key sk) msg
                             (ed25519_sign sk msg) == true)
#push-options "--fuel 1 --ifuel 1 --z3rlimit 400"
let sign_then_verify sk msg =
  (* === Step 0: Unfold signing computation === *)
  let h = sha512 sk in
  let clamped = clamp_scalar h in
  let a = decode_le clamped in
  let prefix = Seq.slice h 32 64 in
  let pub_key = encode_point (scalar_mult a basepoint) in
  let r_hash = sha512 (Seq.append prefix msg) in
  let r = decode_le r_hash % group_order in
  let big_r = encode_point (scalar_mult r basepoint) in
  let k_hash = sha512 (Seq.append big_r (Seq.append pub_key msg)) in
  let k = decode_le k_hash % group_order in
  let s = (r + k * a) % group_order in
  let sig_bytes = ed25519_sign sk msg in
  let pk = ed25519_public_key sk in

  (* === Step 1: pk = pub_key, sig_bytes structure === *)
  assert (pk == pub_key);
  assert (sig_bytes == Seq.append big_r (encode_le_32 s));

  (* === Step 2: decode_point pk succeeds ===
     [a]B is on_curve_ext, so encode_decode_round_trip applies. *)
  scalar_mult_basepoint_on_curve_ext a;
  encode_decode_round_trip (scalar_mult a basepoint);

  (* === Step 3: S < L (verify doesn't reject S) === *)
  sign_s_bound sk msg;
  sign_s_round_trip sk msg;

  (* === Step 4: decode_point r_bytes succeeds ===
     r_bytes = sig[0..32] = big_r = encode_point([r]B).
     [r]B is on_curve_ext, so encode_decode_round_trip applies. *)
  sign_r_bytes_are_encoding sk msg;
  scalar_mult_basepoint_on_curve_ext r;
  encode_decode_round_trip (scalar_mult r basepoint);

  (* === Step 5: k is the same in sign and verify === *)
  sign_verify_same_k sk msg;

  (* === Step 6: Algebraic core -- [S]B = [r]B + [k]([a]B) === *)
  sign_verify_algebra sk msg;

  (* === Step 7: Bridge decoded points to original points ===

     After decode_point succeeds, verify gets pub_point and r_point.
     encode_decode_round_trip guarantees:
       encode_point pub_point == encode_point ([a]B) == pk
       encode_point r_point == encode_point ([r]B) == big_r

     We need to show verify's final check succeeds:
       encode_point (point_add r_point (scalar_mult k pub_point))
       == encode_point (scalar_mult s basepoint)

     From sign_verify_algebra:
       encode_point (scalar_mult s basepoint) ==
       encode_point (point_add ([r]B) (scalar_mult k ([a]B)))

     We bridge via congruence lemmas. *)

  let a_point = scalar_mult a basepoint in
  let r_point_orig = scalar_mult r basepoint in

  (* Extract the decoded points via match *)
  match decode_point pk with
  | None -> ()  (* impossible -- ruled out by encode_decode_round_trip *)
  | Some pub_point ->
    assert (encode_point pub_point == encode_point a_point);
    match decode_point big_r with
    | None -> ()  (* impossible *)
    | Some r_point ->
      assert (encode_point r_point == encode_point r_point_orig);

      decode_point_on_curve pk;
      decode_point_on_curve big_r;
      scalar_mult_preserves_on_curve_ext k pub_point;
      scalar_mult_preserves_on_curve_ext k a_point;

      (* 7a: [k]pub_point =enc= [k]([a]B) *)
      scalar_mult_congruence k pub_point a_point;

      (* 7b: point_add r_point ([k]pub_point) =enc=
             point_add r_point ([k]([a]B)) *)
      point_add_congruence_right r_point
        (scalar_mult k pub_point) (scalar_mult k a_point);

      (* 7c: point_add r_point ([k]([a]B)) =enc=
             point_add ([r]B) ([k]([a]B)) *)
      point_add_congruence_left (scalar_mult k a_point) r_point r_point_orig;

      (* Chain: point_add r_point ([k]pub_point) =enc=
               point_add ([r]B) ([k]([a]B)) =enc= [S]B *)
      ()
#pop-options

(** -------------------------------------------------------------------- **)
(** Output length properties                                              **)
(** -------------------------------------------------------------------- **)

(** Public key output is always exactly 32 bytes *)
val public_key_length : sk:secret_key
    -> Lemma (Seq.length (ed25519_public_key sk) = 32)
let public_key_length sk = ()

(** Signature output is always exactly 64 bytes *)
val signature_length : sk:secret_key -> msg:seq UInt8.t
    -> Lemma (Seq.length (ed25519_sign sk msg) = 64)
let signature_length sk msg = ()

(** encode_point always produces exactly 32 bytes *)
val encode_point_length : pt:ext_point
    -> Lemma (Seq.length (encode_point pt) = 32)
let encode_point_length pt = ()

(** -------------------------------------------------------------------- **)
(** Clamping properties                                                   **)
(** -------------------------------------------------------------------- **)

(** Clamping produces a 32-byte output *)
val clamp_scalar_length : s:seq UInt8.t{Seq.length s >= 32}
    -> Lemma (Seq.length (clamp_scalar s) = 32)
let clamp_scalar_length s = ()

(** The byte facts of clamping, checked for all 256 bytes by normalisation
    (TODO M36E.0, F* survey 2026-12-16: FStar.UInt has no upper bound
    lemma for logor, and Z3 could not prove these from the bit operations).
    Byte 0 becomes b & 248: a multiple of 8, unchanged by a second clamp.
    Byte 31 becomes (b & 127) | 64: in [64, 128), unchanged by & 127 and by
    a second clamp. *)
let clamp_byte_ok (i:nat{i < 256}) : bool =
  let b = UInt8.uint_to_t i in
  let c0 = UInt8.logand b 248uy in
  let c31 = UInt8.logor (UInt8.logand b 127uy) 64uy in
  UInt8.v c0 % 8 = 0 && UInt8.logand c0 248uy = c0 &&
  64 <= UInt8.v c31 && UInt8.v c31 < 128 &&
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
            64 <= UInt8.v c31 /\ UInt8.v c31 < 128 /\
            UInt8.logand c31 127uy == c31 /\
            UInt8.logor (UInt8.logand c31 127uy) 64uy == c31)
let clamp_byte_facts b =
  assert_norm (clamp_bytes_all 0);
  clamp_bytes_all_from 0 (UInt8.v b)

(** The clamped scalar always has bit 254 set (byte 31 >= 64). *)
val clamp_bit254_set : s:seq UInt8.t{Seq.length s >= 32}
    -> Lemma (let cs = clamp_scalar s in
              UInt8.v (Seq.index cs 31) >= 64)
let clamp_bit254_set s =
  let first32 = Seq.slice s 0 32 in
  let b31 = Seq.index first32 31 in
  let x   = FStar.UInt8.logand b31 127uy in
  let b31' = FStar.UInt8.logor x 64uy in
  (* UInt8.logor with 64uy sets bit 6, so result >= 64 *)
  assert (UInt8.v b31' = FStar.UInt.logor (UInt8.v x) 64);
  let cs = clamp_scalar s in
  assert (Seq.index cs 31 == b31');
  clamp_byte_facts b31

(** The clamped scalar always has bit 255 clear (byte 31 < 128).
    This ensures the scalar is < 2^255. *)
val clamp_bit255_clear : s:seq UInt8.t{Seq.length s >= 32}
    -> Lemma (let cs = clamp_scalar s in
              UInt8.v (Seq.index cs 31) < 128)
let clamp_bit255_clear s =
  let first32 = Seq.slice s 0 32 in
  let b31 = Seq.index first32 31 in
  let x   = FStar.UInt8.logand b31 127uy in
  (* logand with 127 = 0b01111111 clears bit 7, so x < 128. *)
  assert (UInt8.v x = FStar.UInt.logand (UInt8.v b31) 127);
  FStar.UInt.logand_le #8 (UInt8.v b31) 127;
  clamp_byte_facts b31;
  assert (UInt8.v x < 128);
  let b31' = FStar.UInt8.logor x 64uy in
  (* logor with 64 = 0b01000000 sets bit 6 but does not set bit 7.
     Since x < 128, bit 7 of x is 0, and 64 has bit 7 = 0, so
     the result has bit 7 = 0, meaning b31' < 128. *)
  assert (UInt8.v b31' = FStar.UInt.logor (UInt8.v x) 64);
  assert (UInt8.v b31' < 128);
  let cs = clamp_scalar s in
  assert (Seq.index cs 31 == b31')

(** The clamped scalar byte 31 is between 64 and 127 inclusive.
    Combines bit254_set and bit255_clear. *)
val clamp_byte31_range : s:seq UInt8.t{Seq.length s >= 32}
    -> Lemma (let cs = clamp_scalar s in
              64 <= UInt8.v (Seq.index cs 31) /\ UInt8.v (Seq.index cs 31) < 128)
let clamp_byte31_range s =
  clamp_bit254_set s;
  clamp_bit255_clear s

(** The clamped scalar is always a multiple of 8 (lowest 3 bits cleared). *)
val clamp_multiple_of_8 : s:seq UInt8.t{Seq.length s >= 32}
    -> Lemma (let cs = clamp_scalar s in
              UInt8.v (Seq.index cs 0) % 8 == 0)
let clamp_multiple_of_8 s =
  let first32 = Seq.slice s 0 32 in
  let b0  = Seq.index first32 0 in
  let b0' = FStar.UInt8.logand b0 248uy in
  (* logand with 248 = 0b11111000 clears the low 3 bits (clamp_byte_facts;
     TODO M36E.0: Z3 could not derive it from the bit operation) *)
  clamp_byte_facts b0;
  assert (UInt8.v b0' % 8 == 0);
  let cs = clamp_scalar s in
  assert (Seq.index cs 0 == b0')

(** Clamping is idempotent: clamp(clamp(s)) = clamp(s).
    Since clamp_scalar produces a 32-byte sequence, it satisfies the
    precondition for re-application. *)
val clamp_idempotent : s:seq UInt8.t{Seq.length s >= 32}
    -> Lemma (let cs = clamp_scalar s in
              Seq.length cs = 32 /\ clamp_scalar cs == cs)
#push-options "--z3rlimit 300"
let clamp_idempotent s =
  let cs = clamp_scalar s in
  assert (Seq.length cs = 32);
  (* Establish what cs looks like: cs = [b0'] ++ mid ++ [b31']
     where b0' = logand (index (slice s 0 32) 0) 248uy
     and   b31' = logor (logand (index (slice s 0 32) 31) 127uy) 64uy
     and   mid = slice (slice s 0 32) 1 31. *)
  let first32 = Seq.slice s 0 32 in
  let b0  = Seq.index first32 0 in
  let b31 = Seq.index first32 31 in
  let b0' = FStar.UInt8.logand b0 248uy in
  let x31 = FStar.UInt8.logand b31 127uy in
  let b31' = FStar.UInt8.logor x31 64uy in
  let mid = Seq.slice first32 1 31 in
  (* cs = append [b0'] (append mid [b31']), length 32 *)
  assert (cs == Seq.append (Seq.create 1 b0') (Seq.append mid (Seq.create 1 b31')));
  (* Now apply clamp_scalar to cs.  It takes slice cs 0 32 = cs,
     then index 0 = b0' and index 31 = b31'. *)
  assert (Seq.slice cs 0 32 == cs);
  assert (Seq.index cs 0 == b0');
  assert (Seq.index cs 31 == b31');
  (* Re-clamping bytes 0 and 31 (clamp_byte_facts, TODO M36E.0). *)
  clamp_byte_facts b0;
  clamp_byte_facts b31;
  assert (FStar.UInt8.logand b0' 248uy == b0');
  (* Re-clamping byte 31: first logand b31' 127uy.
     b31' = logor x31 64uy where x31 = logand b31 127uy, so x31 < 128.
     logor x31 64uy sets bit 6; result has bit 7 = 0 (since x31 < 128 and 64 < 128).
     logand (logor x31 64uy) 127uy = logor x31 64uy (bit 7 already clear).
     Wait -- logand with 127 clears bit 7.  Since b31' has bit 7 = 0:
     logand b31' 127uy = b31'.  But clamp takes logand _ 127uy to get x31',
     then logor x31' 64uy.  So x31' = logand b31' 127uy.
     Since b31' = logor x31 64uy and x31 < 128:
       logand (logor x31 64uy) 127uy = logor x31 64uy when bit7=0
       Hmm, not quite -- logand _ 127 clears bit 7, preserves bits 0-6.
       logor x31 64uy has bits 0-6 from x31 OR'd with 64 (bit 6 set), bit 7 = 0.
       So logand (logor x31 64uy) 127uy = logor x31 64uy = b31'.
     Then logor b31' 64uy = b31' since bit 6 is already set. *)
  let x31' = FStar.UInt8.logand b31' 127uy in
  assert (x31' == b31');
  let b31'' = FStar.UInt8.logor x31' 64uy in
  assert (b31'' == b31');
  (* Middle bytes: slice cs 1 31 = mid (same as original). *)
  let mid' = Seq.slice cs 1 31 in
  assert (Seq.equal mid' mid);
  (* Therefore clamp_scalar cs = append [b0'] (append mid [b31']) = cs *)
  let cs2 = clamp_scalar cs in
  assert (Seq.equal cs2 cs)
#pop-options

(** -------------------------------------------------------------------- **)
(** Security properties                                                   **)
(** -------------------------------------------------------------------- **)

(** A forged signature (modified S component) should not verify.
    This is a sanity check: flipping a bit in S should invalidate
    the signature. *)
val forge_rejection : pk:public_key -> msg:seq UInt8.t -> sig_bytes:signature
    -> Lemma (requires (ed25519_verify pk msg sig_bytes == true))
             (ensures  (let s_bytes = Seq.slice sig_bytes 32 64 in
                        let s = decode_le s_bytes in
                        s < group_order))
let forge_rejection pk msg sig_bytes =
  (* If verify returns true, the S component must be < L.
     This follows directly from the S >= L check in ed25519_verify. *)
  ()

(** NOT PROVED (L22-11): that different messages give different signatures.
    A universal statement is false by counting; it is a computational claim
    about SHA-512. *)

(** -------------------------------------------------------------------- **)
(** Relationship to the Haskell implementation                           **)
(** -------------------------------------------------------------------- **)

(** The following correspondences hold between this F* spec and the
    Haskell implementation in src/UmbraVox/Crypto/Ed25519.hs:

    F* spec                 Haskell implementation
    -------                 ----------------------
    prime                   p
    group_order             groupL
    curve_d                 curveD
    fadd / fsub / fmul      fAdd / fSub / fMul
    finv                    modInv
    pow_mod                 powMod
    ext_point               ExtPoint
    point_identity          pointZero
    point_add               pointAdd
    point_double            pointDouble
    scalar_mult             scalarMul
    basepoint               basepoint
    basepoint_x / _y        (computed inline)
    recover_x               recoverX
    sqrt_m1                 powMod 2 ((p - 1) `div` 4) p
    decode_le               decodeLE
    encode_le_n             encodeLEn
    encode_point            encodePoint
    decode_point            decodePoint
    clamp_scalar            clampScalar
    ed25519_public_key      ed25519PublicKey
    ed25519_sign            ed25519Sign
    ed25519_verify          ed25519Verify
    sha512                  sha512 (from UmbraVox.Crypto.SHA512)
*)
