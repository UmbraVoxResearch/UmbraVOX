(**
 * Spec.VRF -- a structural MODEL of an ECVRF over Ed25519 with SHA-512.
 *
 * It is NOT RFC 9381 and it is NOT evidence for the product's VRF
 * (src/UmbraVox/Crypto/VRF.hs).  The VRF is not in the MVP (owner decision
 * T14).  Differences from RFC 9381 ECVRF-ED25519-SHA512-ELL2 and from the
 * product:
 *
 *   - hash_to_curve is a constant stub (32 zero bytes); the product uses
 *     Elligator2 with cofactor clearing.
 *   - the nonce is a constant stub (32 zero bytes); the product hashes the
 *     second half of SHA-512(sk) with H.
 *   - here s = k - c*x and U = s*B + c*Y, V = s*H + c*Gamma; RFC 9381 and the
 *     product use s = k + c*x with U = s*B - c*Y, V = s*H - c*Gamma.
 *   - proof_to_hash hashes 0x04 || 0x03 || Gamma: no multiplication of Gamma
 *     by the cofactor 8 and no trailing 0x00.
 *   - no subgroup check of the public key or of Gamma, no rejection of
 *     s >= L, and a point that does not decode is replaced by the identity
 *     instead of rejecting the proof.
 *
 * The suite byte 0x04 and the challenge transcript layout are those of the
 * product (suiteString); 0x04 is the ELL2 suite of RFC 9381, not the TAI one
 * (0x03).
 *
 * What this module proves: the proof codec round trip
 * (encode_decode_inverse) and the lengths of keys, proofs and outputs.  It
 * proves no correctness, uniqueness or pseudorandomness of a VRF.
 *
 * Replacing the model by RFC 9381 is a TODO item (with M36B.11).
 *)
module Spec.VRF

#set-options "--z3rlimit 300 --fuel 4 --ifuel 2"

open FStar.Seq
open FStar.UInt8
open FStar.Mul

(** -------------------------------------------------------------------- **)
(** Constants (sizes of RFC 9381 S5.5)                                   **)
(** -------------------------------------------------------------------- **)

let sk_size     : nat = 32    (* Ed25519 secret key (seed) *)
let pk_size     : nat = 32    (* Ed25519 public key *)
let proof_size  : nat = 80    (* ECVRF proof: Gamma (32) + c (16) + s (32) *)
let beta_size   : nat = 64    (* VRF output: SHA-512 hash of proof point *)

(** Intermediate sizes for proof components *)
let point_size  : nat = 32    (* Compressed Ed25519 point *)
let scalar_size : nat = 32    (* Ed25519 scalar *)
let challenge_size : nat = 16 (* ECVRF challenge c is 16 bytes *)

(** -------------------------------------------------------------------- **)
(** Type aliases                                                         **)
(** -------------------------------------------------------------------- **)

type secret_key = s:seq UInt8.t{Seq.length s = sk_size}
type public_key = s:seq UInt8.t{Seq.length s = pk_size}
type vrf_proof  = s:seq UInt8.t{Seq.length s = proof_size}
type vrf_output = s:seq UInt8.t{Seq.length s = beta_size}

(** Ed25519 curve point (compressed encoding, 32 bytes) *)
type curve_point = s:seq UInt8.t{Seq.length s = point_size}

(** Ed25519 scalar (32 bytes) *)
type ed_scalar = s:seq UInt8.t{Seq.length s = scalar_size}

(** ECVRF challenge (16 bytes) *)
type challenge = s:seq UInt8.t{Seq.length s = challenge_size}

(** The challenge as a scalar operand: c followed by 16 zero bytes.  In
    little-endian order the appended bytes are the high ones, so the number is
    unchanged (not stated as a lemma here). *)
let challenge_to_scalar (c:challenge) : Tot ed_scalar =
  Seq.append c (Seq.create (scalar_size - challenge_size) 0uy)

(** -------------------------------------------------------------------- **)
(** Helper: decode a compressed point to extended coordinates             **)
(**                                                                       **)
(** Wraps Spec.Ed25519.decode_point, returning the identity point on     **)
(** decode failure (unreachable for valid VRF inputs).                    **)
(** -------------------------------------------------------------------- **)

let decode_curve_point (p:curve_point) : Spec.Ed25519.ext_point =
  match Spec.Ed25519.decode_point p with
  | Some pt -> pt
  | None    -> Spec.Ed25519.point_identity

(** -------------------------------------------------------------------- **)
(** Ed25519 primitive operations                                          **)
(**                                                                       **)
(** Operations delegating to Spec.Ed25519 concrete implementations.      **)
(** These bridge the byte-level VRF types to the algebraic Ed25519 spec. **)
(** -------------------------------------------------------------------- **)

(** Clamp and derive the Ed25519 scalar from a 32-byte seed.
    Per RFC 8032: SHA-512(seed)[0..31] with bits clamped. *)
let ed25519_scalar_from_seed (sk:secret_key) : Tot ed_scalar =
  Spec.Ed25519.clamp_scalar (Spec.Ed25519.sha512 sk)

(** Scalar multiplication of the Ed25519 basepoint B by a scalar.
    Returns the compressed point encoding. *)
let ed25519_basepoint_mult (s:ed_scalar) : Tot curve_point =
  Spec.Ed25519.encode_point
    (Spec.Ed25519.scalar_mult (Spec.Ed25519.decode_le s) Spec.Ed25519.basepoint)

(** Scalar multiplication of an arbitrary curve point by a scalar. *)
let ed25519_point_mult (s:ed_scalar) (p:curve_point) : Tot curve_point =
  Spec.Ed25519.encode_point
    (Spec.Ed25519.scalar_mult (Spec.Ed25519.decode_le s) (decode_curve_point p))

(** Point addition on Ed25519. *)
let ed25519_point_add (p:curve_point) (q:curve_point) : Tot curve_point =
  Spec.Ed25519.encode_point
    (Spec.Ed25519.point_add (decode_curve_point p) (decode_curve_point q))

(** STUB for hash-to-curve: a fixed point for every (pk, msg).  RFC 9381 and
    the product hash the input to a curve point; this model does not. *)
val hash_to_curve : public_key -> seq UInt8.t -> Tot curve_point
let hash_to_curve pk msg = Seq.create point_size 0uy

(** SHA-512(0x04 || 0x03 || Gamma).  This differs from RFC 9381 S5.2 and from the
    product, which hash 0x04 || 0x03 || (8 * Gamma) || 0x00. *)
let sha512_proof_to_hash (gamma:curve_point) : Tot vrf_output =
  let prefix = Seq.append (Seq.create 1 0x04uy) (Seq.create 1 0x03uy) in
  Spec.Ed25519.sha512 (Seq.append prefix gamma)

(** Compute the ECVRF challenge c from the transcript.
    c = ECVRF_challenge_generation(pk, H, Gamma, U, V) in the transcript layout of the product (RFC 9381 S5.4.3).
    Returns a 16-byte challenge (first 16 bytes of SHA-512 of transcript). *)
let ecvrf_challenge_generation
    (pk:public_key) (h:curve_point) (gamma:curve_point)
    (u:curve_point) (v:curve_point)
    : Tot challenge =
  let suite_byte = Seq.create 1 0x04uy in
  let two_byte = Seq.create 1 0x02uy in
  let zero_byte = Seq.create 1 0x00uy in
  let transcript = Seq.append suite_byte
    (Seq.append two_byte
      (Seq.append pk
        (Seq.append h
          (Seq.append gamma
            (Seq.append u
              (Seq.append v zero_byte)))))) in
  let hash = Spec.Ed25519.sha512 transcript in
  Seq.slice hash 0 challenge_size

(** STUB for the nonce k: constant zero.  RFC 9381 S5.4.2.2 derives it from sk
    and H; the product hashes the second half of SHA-512(sk) with H.  A real
    proof must never use a constant nonce. *)
val ecvrf_nonce_generation : secret_key -> curve_point -> Tot ed_scalar
let ecvrf_nonce_generation sk h = Seq.create scalar_size 0uy

(** Scalar arithmetic: s = (k - c * x) mod L where L is the Ed25519 group order.
    Used in DLEQ proof generation. *)
let scalar_sub_mult_mod (k:ed_scalar) (c:challenge) (x:ed_scalar) : Tot ed_scalar =
  let k_nat = Spec.Ed25519.decode_le k in
  let c_nat = Spec.Ed25519.decode_le c in
  let x_nat = Spec.Ed25519.decode_le x in
  let l = Spec.Ed25519.group_order in
  let result = (k_nat - c_nat * x_nat % l + l) % l in
  Spec.Ed25519.encode_le_n scalar_size result

(** -------------------------------------------------------------------- **)
(** Proof encoding/decoding (CONCRETE)                                   **)
(**                                                                       **)
(** Layout: Gamma (32 bytes) || c (16 bytes) || s (32 bytes) = 80 bytes. **)
(** These are pure Seq operations, fully dischargeable.                  **)
(** -------------------------------------------------------------------- **)

(** Encode a proof from (Gamma, c, s) components into proof_size bytes. *)
let encode_proof (gamma:curve_point) (c:challenge) (s:ed_scalar) : Tot vrf_proof =
  Seq.append gamma (Seq.append c s)

(** Decode a proof into its (Gamma, c, s) components. *)
let decode_proof (pi:vrf_proof) : Tot (curve_point & challenge & ed_scalar) =
  let gamma = Seq.slice pi 0 point_size in
  let c = Seq.slice pi point_size (point_size + challenge_size) in
  let s = Seq.slice pi (point_size + challenge_size) proof_size in
  (gamma, c, s)

(** -------------------------------------------------------------------- **)
(** Codec round-trip lemma (PROVED)                                      **)
(**                                                                       **)
(** encode then decode is identity -- structural property of the byte    **)
(** layout.  Proved by Seq append/slice properties.                      **)
(** -------------------------------------------------------------------- **)

val encode_decode_inverse :
    gamma:curve_point -> c:challenge -> s:ed_scalar
    -> Lemma (decode_proof (encode_proof gamma c s) == (gamma, c, s))
let encode_decode_inverse gamma c s =
  let encoded = Seq.append gamma (Seq.append c s) in
  assert (Seq.length gamma = point_size);
  assert (Seq.length c = challenge_size);
  assert (Seq.length s = scalar_size);
  assert (Seq.length encoded = proof_size);
  Seq.lemma_eq_intro (Seq.slice encoded 0 point_size) gamma;
  Seq.lemma_eq_intro (Seq.slice encoded point_size (point_size + challenge_size)) c;
  Seq.lemma_eq_intro (Seq.slice encoded (point_size + challenge_size) proof_size) s

(** NOT PROVED (L22-11): DLEQ correctness (an honest proof verifies).  It was assumed here
    with an ill-typed statement, and false for the stub hash_to_curve, which
    returns a point of order 4.  Nothing below claims that a proof verifies. *)

(** Basepoint mult produces a valid pk_size encoding.
    Now trivially true: ed25519_basepoint_mult returns encode_point(...)
    which has refinement type Seq.length s = 32 = pk_size. *)
val basepoint_mult_is_pk : x:ed_scalar -> Lemma (Seq.length (ed25519_basepoint_mult x) = pk_size)
let basepoint_mult_is_pk x = ()

(** -------------------------------------------------------------------- **)
(** Public-key derivation (CONCRETE)                                     **)
(**                                                                       **)
(** In Ed25519, the public key is the basepoint multiplied by the        **)
(** clamped scalar derived from the secret seed.                         **)
(** -------------------------------------------------------------------- **)

(** Derive an Ed25519 public key from a secret seed. *)
let vrf_public_key (sk:secret_key) : Tot public_key =
  let x = ed25519_scalar_from_seed sk in
  basepoint_mult_is_pk x;
  ed25519_basepoint_mult x

(** -------------------------------------------------------------------- **)
(** VRF operations (CONCRETE)                                            **)
(**                                                                       **)
(** The MODEL of prove and verify over the Ed25519 primitives above.     **)
(** Not RFC 9381: see the module header.                                 **)
(** -------------------------------------------------------------------- **)

(** Produce a proof in this MODEL (not RFC 9381 S5.1, see the module header):
      x = scalar_from_seed(sk), pk = x * B, H = hash_to_curve(pk, msg) (stub),
      Gamma = x * H, k = nonce (stub), U = k * B, V = k * H,
      c = challenge(pk, H, Gamma, U, V), s = (k - c * x) mod L,
      pi = Gamma || c || s.
    RFC 9381 and the product's vrfProve use s = (k + c * x) mod L. *)
let vrf_prove (sk:secret_key) (msg:seq UInt8.t) : Tot vrf_proof =
  let x = ed25519_scalar_from_seed sk in
  basepoint_mult_is_pk x;
  let pk = ed25519_basepoint_mult x in
  let h = hash_to_curve pk msg in
  let gamma = ed25519_point_mult x h in
  let k = ecvrf_nonce_generation sk h in
  let u = ed25519_basepoint_mult k in
  let v = ed25519_point_mult k h in
  let c = ecvrf_challenge_generation pk h gamma u v in
  let s = scalar_sub_mult_mod k c x in
  encode_proof gamma c s

(** Verify in this MODEL (not RFC 9381 S5.3, see the module header):
      (Gamma, c, s) = decode(pi), H = hash_to_curve(pk, msg) (stub),
      U = s*B + c*pk, V = s*H + c*Gamma,
      Some(proof_to_hash(Gamma)) if challenge(pk, H, Gamma, U, V) = c.
    RFC 9381 and the product's vrfVerify compute U = s*B - c*pk and
    V = s*H - c*Gamma, and reject public keys or Gamma outside the prime-order
    subgroup. *)
let vrf_verify (pk:public_key) (msg:seq UInt8.t) (pi:vrf_proof)
    : Tot (option vrf_output) =
  let (gamma, c, s) = decode_proof pi in
  let h = hash_to_curve pk msg in
  let u = ed25519_point_add (ed25519_basepoint_mult s) (ed25519_point_mult (challenge_to_scalar c) pk) in
  let v = ed25519_point_add (ed25519_point_mult s h) (ed25519_point_mult (challenge_to_scalar c) gamma) in
  let c' = ecvrf_challenge_generation pk h gamma u v in
  if c' = c then Some (sha512_proof_to_hash gamma)
  else None

(** sha512_proof_to_hash of the Gamma of a proof (not the RFC 9381 S5.2
    output, see the module header).  The proof is not checked. *)
let vrf_proof_to_hash (pi:vrf_proof) : Tot vrf_output =
  let (gamma, _, _) = decode_proof pi in
  sha512_proof_to_hash gamma

(** -------------------------------------------------------------------- **)
(** Trivial facts about vrf_prove                                        **)
(**                                                                       **)
(** The two lemmas below have the form x = x.  They are true of any       **)
(** function and say nothing about VRF uniqueness (RFC 9381 S3), which    **)
(** concerns every valid proof, not the one vrf_prove returns.            **)
(** -------------------------------------------------------------------- **)

(** Trivial (x = x): vrf_prove is a function. *)
val vrf_prove_deterministic : sk:secret_key -> msg:seq UInt8.t
    -> Lemma (vrf_prove sk msg = vrf_prove sk msg)
let vrf_prove_deterministic sk msg = ()

(** Trivial (x = x), and NOT the uniqueness property of a VRF. *)
val vrf_uniqueness : sk:secret_key -> msg:seq UInt8.t
    -> Lemma (
        vrf_proof_to_hash (vrf_prove sk msg) =
        vrf_proof_to_hash (vrf_prove sk msg))
let vrf_uniqueness sk msg = ()

(** NOT PROVED (L22-11): strong uniqueness (any two valid proofs give the same beta) and
    verifiability.  Both rested on assumptions that are false for the stubs of
    this module; uniqueness is in any case a computational claim. *)

(** -------------------------------------------------------------------- **)
(** Pseudorandomness (computational assumption)                         **)
(**                                                                       **)
(** RFC 9381 S3: For any polynomial-time adversary A that does not know  **)
(** sk, the VRF output beta is computationally indistinguishable from    **)
(** a uniformly random string of length beta_size.                       **)
(**                                                                       **)
(** This is a computational assumption (ECVRF pseudorandomness under     **)
(** the decisional DH assumption on Ed25519), not a syntactic property. **)
(** We state it as a trivial lemma placeholder.                          **)
(** -------------------------------------------------------------------- **)

(** PLACEHOLDER: proves True, not actual pseudorandomness.
    VRF pseudorandomness (output indistinguishable from random without
    the secret key) is a computational assumption per RFC 9381 Section 3. *)
val vrf_pseudorandomness_placeholder : sk:secret_key -> msg:seq UInt8.t
    -> Lemma (True)
let vrf_pseudorandomness_placeholder sk msg = ()

(** NOT PROVED (L22-11): collision resistance of proof_to_hash.  A universal lemma is false
    (constant stubs, and by counting); it is a computational assumption about
    SHA-512, not a statement of this module. *)

(** -------------------------------------------------------------------- **)
(** Output length                                                        **)
(** -------------------------------------------------------------------- **)

(** VRF proof is always proof_size bytes. *)
val vrf_prove_length : sk:secret_key -> msg:seq UInt8.t
    -> Lemma (Seq.length (vrf_prove sk msg) = proof_size)
let vrf_prove_length sk msg = ()

(** VRF output (beta) is always beta_size bytes. *)
val vrf_hash_length : pi:vrf_proof
    -> Lemma (Seq.length (vrf_proof_to_hash pi) = beta_size)
let vrf_hash_length pi = ()

(** vrf_verify returns None or Some(beta) with Seq.length beta = beta_size. *)
val vrf_verify_output_length : pk:public_key -> msg:seq UInt8.t -> pi:vrf_proof
    -> Lemma (
        match vrf_verify pk msg pi with
        | None   -> True
        | Some b -> Seq.length b = beta_size)
let vrf_verify_output_length pk msg pi =
  (* Structural proof: vrf_verify returns Tot (option vrf_output) where
     vrf_output = s:seq UInt8.t{Seq.length s = beta_size}.
     In the Some branch, b has type vrf_output, so Seq.length b = beta_size
     holds by the refinement type -- no SMT query needed. *)
  match vrf_verify pk msg pi with
  | None   -> ()
  | Some _ -> ()

(** -------------------------------------------------------------------- **)
(** Correspondence to Haskell implementation                             **)
(** -------------------------------------------------------------------- **)

(**
 * Names only.  These pairs do NOT compute the same values (module header), and
 * nothing here is evidence about the Haskell code.
 *
 * | F* definition        | Haskell (src/UmbraVox/Crypto/VRF.hs)              |
 * | vrf_prove            | vrfProve (other sign of s, real H and nonce)      |
 * | vrf_verify           | vrfVerify (other signs, subgroup and s checks)    |
 * | vrf_public_key       | UmbraVox.Crypto.Ed25519.ed25519PublicKey          |
 * | vrf_proof_to_hash    | proofToHash (cofactor and trailing 0x00)          |
 * | hash_to_curve        | encodeToCurve (stub here)                         |
 * | ecvrf_nonce_generation | nonceGeneration (stub here)                     |
 *
 * No assume val is in this module.
 *)
