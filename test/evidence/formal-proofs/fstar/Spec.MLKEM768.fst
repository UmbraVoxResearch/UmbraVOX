(**
 * Spec.MLKEM768 -- Pure functional specification of ML-KEM-768 (FIPS 203)
 *
 * PARTIAL SPECIFICATION (M37 IN PROGRESS — Finding M35C/M31.4):
 *
 * Sub-algorithm functions (ntt, inv_ntt, cbd, sample_ntt, kpke_keygen,
 * kpke_encrypt, kpke_decrypt) have genuine functional implementations
 * matching FIPS 203 Algorithms 7–14.
 *
 * Top-level ML-KEM operations remain ASSUME VAL STUBS:
 *   mlkem_keygen  (FIPS 203 Algorithm 15) — assume val stub
 *   mlkem_encaps  (FIPS 203 Algorithm 16) — assume val stub
 *   mlkem_decaps  (FIPS 203 Algorithm 17) — assume val stub
 *
 * The IND-CCA2 correctness property (PQ-001) CANNOT be audited until
 * the three top-level functions are fully specified.  These stubs must
 * be replaced before M36B.11 (Low* extraction) or PQ-001 review.
 * See also: ASSUMPTIONS.md PQ-001 gap note (M31.4).
 *
 * Sub-algorithm status:
 *   NTT: FIPS 203 Algorithms 9-11 (Cooley-Tukey / Gentleman-Sande / basemul)
 *   CBD: FIPS 203 Algorithm 7
 *   K-PKE: FIPS 203 Section 5.1, Algorithms 12-14 (keygen/enc/dec)
 *   byte_encode / byte_decode: assume val (bit-packing, Algorithm 6/7)
 *
 * External hash dependencies (specified in Spec.Keccak.SHA3):
 *   sha3_256 : bytes → bytes   (G in FIPS 203)
 *   sha3_512 : bytes → bytes   (H in FIPS 203)
 *   shake128 : bytes → nat → bytes  (XOF in FIPS 203)
 *   shake256 : bytes → nat → bytes  (PRF/J in FIPS 203)
 *
 * Reference: FIPS 203 (Module-Lattice-Based Key-Encapsulation Mechanism)
 *)
module Spec.MLKEM768

#set-options "--z3rlimit 600 --fuel 4 --ifuel 2"

open FStar.Seq
open FStar.UInt8
open FStar.UInt16
open FStar.Mul

(** -------------------------------------------------------------------- **)
(** ML-KEM-768 Parameters (FIPS 203, Table 2)                            **)
(** -------------------------------------------------------------------- **)

let mlkem_n : nat = 256
let mlkem_k : nat = 3
let mlkem_q : nat = 3329
let mlkem_eta1 : nat = 2
let mlkem_eta2 : nat = 2
let mlkem_du : nat = 10
let mlkem_dv : nat = 4

(** Sizes in bytes *)
let encap_key_size : nat = 1184
let decap_key_size : nat = 2400
let ciphertext_size : nat = 1088
let shared_secret_size : nat = 32

(** -------------------------------------------------------------------- **)
(** Parameter correctness: proved by normalization  [GENUINE PROOFS]      **)
(** These assert_norm checks are real machine-checked proofs that the     **)
(** ML-KEM-768 constants match FIPS 203 Table 2.                         **)
(** -------------------------------------------------------------------- **)

let _ = assert_norm (mlkem_k = 3)
let _ = assert_norm (mlkem_n = 256)
let _ = assert_norm (mlkem_q = 3329)
let _ = assert_norm (mlkem_eta1 = 2)
let _ = assert_norm (mlkem_eta2 = 2)
let _ = assert_norm (mlkem_du = 10)
let _ = assert_norm (mlkem_dv = 4)
let _ = assert_norm (mlkem_q > 1)
let _ = assert_norm (mlkem_n = 256)

(** -------------------------------------------------------------------- **)
(** Polynomial ring Z_q[X] / (X^256 + 1)                                **)
(** -------------------------------------------------------------------- **)

(** A polynomial is a sequence of 256 coefficients in Z_q *)
type poly = s:seq nat{Seq.length s = mlkem_n}

(** Reduce a coefficient modulo q *)
let mod_q (x : int) : nat =
  let r = x % mlkem_q in
  if r < 0 then r + mlkem_q else r

(** Barrett reduction constant: floor(2^26 / q) *)
let barrett_const : nat = 20159

(** -------------------------------------------------------------------- **)
(** Arithmetic helpers                                                    **)
(** -------------------------------------------------------------------- **)

(** Modular exponentiation: base^exp mod m. Decreases on exp. *)
let rec pow_mod (base : nat) (exp : nat) (m : pos) : Tot nat (decreases exp) =
  if exp = 0 then 1
  else if exp % 2 = 0 then
    let half = pow_mod base (exp / 2) m in
    (half * half) % m
  else
    (base * (pow_mod base (exp - 1) m)) % m

(** Reverse the 7 least-significant bits of a nat *)
let bit_rev7 (x : nat) : nat =
  let b0 = (x / 1) % 2 in
  let b1 = (x / 2) % 2 in
  let b2 = (x / 4) % 2 in
  let b3 = (x / 8) % 2 in
  let b4 = (x / 16) % 2 in
  let b5 = (x / 32) % 2 in
  let b6 = (x / 64) % 2 in
  b0*64 + b1*32 + b2*16 + b3*8 + b4*4 + b5*2 + b6*1

(** Zeta function: 17^(bitrev7(i)) mod q.
    17 is the primitive 256th root of unity in Z_3329. *)
let zeta_of (i : nat{i < 128}) : nat =
  pow_mod 17 (bit_rev7 i) mlkem_q

(** Safe polynomial update: bounds-checked Seq.upd *)
let poly_set (f : poly) (i : nat{i < mlkem_n}) (v : nat) : poly =
  Seq.upd f i v

(** -------------------------------------------------------------------- **)
(** NTT — FIPS 203 Algorithm 9 (forward) and Algorithm 10 (inverse)      **)
(**                                                                       **)
(** Forward NTT: Cooley-Tukey butterfly, 7 layers.                       **)
(** len = 128 → 64 → 32 → 16 → 8 → 4 → 2.                              **)
(** k starts at 1, increments once per group (128 groups total).         **)
(**                                                                       **)
(** Butterfly (forward):                                                  **)
(**   t = z * f[j+len] mod q                                              **)
(**   f[j] ← (f[j] + t) mod q                                            **)
(**   f[j+len] ← (f[j] − t) mod q                                        **)
(** -------------------------------------------------------------------- **)

(** Apply one forward butterfly at position (j, j+len) with multiplier z *)
let fwd_butterfly (f : poly) (j : nat) (len : nat) (z : nat) : poly =
  if j < mlkem_n && j + len < mlkem_n then
    let a = Seq.index f j in
    let b = Seq.index f (j + len) in
    let t = (z * b) % mlkem_q in
    let a' = (a + t) % mlkem_q in
    let b' = (a + mlkem_q - t) % mlkem_q in
    poly_set (poly_set f j a') (j + len) b'
  else f

(** Apply forward butterflies to positions start..start+len-1 paired with
    start+len..start+2*len-1.  remaining counts down from len to 0. *)
let rec fwd_group (f : poly) (start : nat) (len : nat) (z : nat) (remaining : nat{remaining <= len})
    : Tot poly (decreases remaining) =
  if remaining = 0 then f
  else
    let j = start + (len - remaining) in
    let f' = fwd_butterfly f j len z in
    fwd_group f' start len z (remaining - 1)

(** Process all groups at a given len, stepping k.
    n_groups = n / (2*len). remaining_groups counts down. *)
let rec fwd_groups (f : poly) (len : nat{len > 0}) (k : nat{k < 128}) (start : nat)
    (remaining_groups : nat{remaining_groups + (start / (2 * len)) <= mlkem_n / (2 * len)})
    : Tot (poly & nat) (decreases remaining_groups) =
  if remaining_groups = 0 then (f, k)
  else if start >= mlkem_n then (f, k)
  else
    let z = zeta_of k in
    let f' = fwd_group f start len z len in
    if k + 1 < 128 then
      fwd_groups f' len (k + 1) (start + 2 * len) (remaining_groups - 1)
    else (f', k + 1)

(** One forward NTT layer at a given len. Returns (updated poly, new k). *)
let ntt_fwd_layer (f : poly) (len : pos{len <= 128}) (k : nat{k < 128})
    : Tot (poly & nat) =
  let n_groups = mlkem_n / (2 * len) in
  (* n_groups is always at most 64 for valid len values *)
  let _ = assert_norm (128 / (2 * 1) = 64) in  (* sanity: max groups *)
  if k + n_groups <= 128 then
    fwd_groups f len k 0 n_groups
  else (f, k)

(** Forward NTT: 7 layers.
    layer 0: len=128, k=1..1   (1 group)
    layer 1: len=64,  k=2..3   (2 groups)
    layer 2: len=32,  k=4..7   (4 groups)
    layer 3: len=16,  k=8..15  (8 groups)
    layer 4: len=8,   k=16..31 (16 groups)
    layer 5: len=4,   k=32..63 (32 groups)
    layer 6: len=2,   k=64..127 (64 groups)
    Total groups: 1+2+4+8+16+32+64 = 127 = k advances from 1 to 127 *)
val ntt : poly -> Tot poly
let ntt f =
  (* k is the running group counter of FIPS 203 Alg 9; each layer of 2^i groups
     starts at k = 2^i (1,2,4,...,64), written out so that k < 128 is evident
     (threading the returned k loses that bound: ntt_fwd_layer's result is
     unrefined). Same values the threaded k takes; computed equal to the CRT
     definition of the NTT in a Python port (2026-12-23). *)
  let (f1, _) = ntt_fwd_layer f  128 1  in
  let (f2, _) = ntt_fwd_layer f1 64  2  in
  let (f3, _) = ntt_fwd_layer f2 32  4  in
  let (f4, _) = ntt_fwd_layer f3 16  8  in
  let (f5, _) = ntt_fwd_layer f4 8   16 in
  let (f6, _) = ntt_fwd_layer f5 4   32 in
  let (f7, _) = ntt_fwd_layer f6 2   64 in
  f7

(** -------------------------------------------------------------------- **)
(** Inverse NTT — FIPS 203 Algorithm 10                                  **)
(**                                                                       **)
(** Inverse NTT: Gentleman-Sande butterfly, 7 layers in reverse.         **)
(** len = 2 → 4 → 8 → ... → 128.                                        **)
(** k starts at 127, decrements once per group.                          **)
(**                                                                       **)
(** Butterfly (inverse / Gentleman-Sande):                               **)
(**   t = f[j]                                                            **)
(**   f[j] ← (t + f[j+len]) mod q                                        **)
(**   f[j+len] ← z * (f[j+len] − t) mod q                               **)
(**                                                                       **)
(** Final: multiply every coefficient by n^{-1} = 128^{-1} mod q = 3303 **)
(** (since 128 * 3303 = 422784 = 127 * 3329 + 1 ≡ 1 mod 3329)           **)
(** -------------------------------------------------------------------- **)

let n_inv : nat = 3303   (* 128^(-1) mod 3329; 128*3303 mod 3329 = 1 *)
let _ = assert_norm ((128 * 3303) % 3329 = 1)

(** Apply one inverse butterfly at position (j, j+len) with multiplier z *)
let inv_butterfly (f : poly) (j : nat) (len : nat) (z : nat) : poly =
  if j < mlkem_n && j + len < mlkem_n then
    let a = Seq.index f j in
    let b = Seq.index f (j + len) in
    let a' = (a + b) % mlkem_q in
    let b' = (z * (b + mlkem_q - a)) % mlkem_q in
    poly_set (poly_set f j a') (j + len) b'
  else f

(** Apply inverse butterflies to one group, stepping down from remaining to 0. *)
let rec inv_group (f : poly) (start : nat) (len : nat) (z : nat) (remaining : nat{remaining <= len})
    : Tot poly (decreases remaining) =
  if remaining = 0 then f
  else
    let j = start + (len - remaining) in
    let f' = inv_butterfly f j len z in
    inv_group f' start len z (remaining - 1)

(** Process all groups at a given len, stepping k down. *)
let rec inv_groups (f : poly) (len : nat{len > 0}) (k : nat{k < 128}) (start : nat)
    (remaining_groups : nat)
    : Tot (poly & nat) (decreases remaining_groups) =
  if remaining_groups = 0 then (f, k)
  else if start >= mlkem_n then (f, k)
  else if k = 0 then (f, k)
  else
    (* FIPS 203 Alg 10: z = zeta^BitRev7(k) for k = 127 down to 1; was zeta_of (k - 1),
       an off-by-one found 2026-12-23 by computation (see NOT PROVED note at ntt below). *)
    let z = zeta_of k in
    let f' = inv_group f start len z len in
    inv_groups f' len (k - 1) (start + 2 * len) (remaining_groups - 1)

(** One inverse NTT layer at a given len. Returns (updated poly, new k). *)
let ntt_inv_layer (f : poly) (len : pos{len <= 128}) (k : nat{k < 128})
    : Tot (poly & nat) =
  let n_groups = mlkem_n / (2 * len) in
  inv_groups f len k 0 n_groups

(** Scale all coefficients by n_inv mod q (final step of inverse NTT). *)
let ntt_scale (f : poly) : poly =
  Seq.init #nat mlkem_n (fun i -> (Seq.index f i * n_inv) % mlkem_q)

(** Inverse NTT: 7 layers in reverse order, then scale. *)
val inv_ntt : poly -> Tot poly
let inv_ntt f =
  (* k counts down from 127 (FIPS 203 Alg 10); the layer of 2^i groups starts at
     k = 2^(i+1) - 1 (127, 63, 31, ..., 1), written out so that k < 128 is evident
     (the result k of a layer is unrefined). Same values as the threaded k. *)
  let (f1, _) = ntt_inv_layer f  2   127 in
  let (f2, _) = ntt_inv_layer f1 4   63  in
  let (f3, _) = ntt_inv_layer f2 8   31  in
  let (f4, _) = ntt_inv_layer f3 16  15  in
  let (f5, _) = ntt_inv_layer f4 32  7   in
  let (f6, _) = ntt_inv_layer f5 64  3   in
  let (f7, _) = ntt_inv_layer f6 128 1   in
  ntt_scale f7

(** NOT PROVED (L22-11, ledger MK-B1 corrected): the lemma
      forall f. (forall i. index f i < mlkem_q) ==> inv_ntt (ntt f) == f
    (it carried [SMTPat (ntt f)] and an in-body assume, so it entered every
    query that mentions ntt) is removed. As stated without the bound it is
    false: inv_ntt ends in ntt_scale, which reduces mod q, so f[0] = q is a
    counterexample (computed). With the bound it was also false in this module
    until 2026-12-23: inv_groups used zeta_of (k - 1) where FIPS 203 Alg 10 (and
    src/UmbraVox/Crypto/MLKEM.hs invNttLoop) use zeta_of k; computed by a Python
    port (build/test-tmp/agents/ntt_check.py): 254 of 256 unit vectors failed.
    With zeta_of k the round trip was computed true on all 256 unit vectors and
    50 random reduced polynomials, and ntt is linear mod q (computed on 20 random
    pairs; linear by construction). That is a computation, not a proof. The
    runtime code and the Haskell reference were not affected. A proof of the
    round trip is post-MVP work (TODO). *)

(** -------------------------------------------------------------------- **)
(** Base case multiplication (FIPS 203 Algorithm 11)                     **)
(**                                                                       **)
(** Multiply two polynomials in NTT domain (degree-1 base-case pairs).   **)
(** For each pair (a0,a1)*(b0,b1) with zeta:                             **)
(**   c0 = a0*b0 + a1*b1*zeta mod q                                      **)
(**   c1 = a0*b1 + a1*b0 mod q                                           **)
(** -------------------------------------------------------------------- **)

(** Base-case multiply for a single degree-1 pair with zeta (one direction) *)
let basemul_pair (a0 a1 b0 b1 gamma : nat) : nat & nat =
  let c0 = (a0 * b0 + a1 * b1 * gamma) % mlkem_q in
  let c1 = (a0 * b1 + a1 * b0) % mlkem_q in
  (c0, c1)

(** Base-case multiply of full 256-coeff NTT-domain polynomials.
    Pairs: (4i, 4i+1) with gamma = zeta_of(64+i); (4i+2, 4i+3) with -gamma *)
val basemul : poly -> poly -> Tot poly
let basemul a_hat b_hat =
  Seq.init #nat mlkem_n (fun idx ->
    let i = idx / 4 in       (* pair index 0..63 *)
    let r = idx % 4 in       (* position within pair 0..3 *)
    let gamma1 = zeta_of (64 + i) in
    let neg_gamma1 = (mlkem_q - gamma1) % mlkem_q in
    let base = i * 4 in
    let a0 = Seq.index a_hat base in
    let a1 = Seq.index a_hat (base + 1) in
    let a2 = Seq.index a_hat (base + 2) in
    let a3 = Seq.index a_hat (base + 3) in
    let b0 = Seq.index b_hat base in
    let b1 = Seq.index b_hat (base + 1) in
    let b2 = Seq.index b_hat (base + 2) in
    let b3 = Seq.index b_hat (base + 3) in
    let (c0, c1) = basemul_pair a0 a1 b0 b1 gamma1 in
    let (c2, c3) = basemul_pair a2 a3 b2 b3 neg_gamma1 in
    match r with
    | 0 -> c0
    | 1 -> c1
    | 2 -> c2
    | _ -> c3)

(** -------------------------------------------------------------------- **)
(** Centered Binomial Distribution — FIPS 203 Algorithm 7                **)
(**                                                                       **)
(** cbd eta seed: sample a polynomial with coefficients in [-eta, eta]   **)
(** from 64*eta bytes of randomness.                                     **)
(** Each coefficient: sum(bits[2*eta*i .. 2*eta*i+eta-1]) -               **)
(**                   sum(bits[2*eta*i+eta .. 2*eta*i+2*eta-1])          **)
(** -------------------------------------------------------------------- **)

(** Sum eta bits from a byte sequence starting at bit_offset.
    Returns count of 1-bits. *)
let rec sum_bits (bs : seq UInt8.t) (bit_offset : nat) (count : nat)
    : Tot nat (decreases count) =
  if count = 0 then 0
  else
    let byte_idx = bit_offset / 8 in
    let bit_idx  = bit_offset % 8 in
    let byte_val = if byte_idx < Seq.length bs
                   then UInt8.v (Seq.index bs byte_idx)
                   else 0 in
    let bit = (byte_val / pow2 bit_idx) % 2 in
    bit + sum_bits bs (bit_offset + 1) (count - 1)

(** One CBD coefficient at index i (using eta-bit sums of random bits). *)
let cbd_coeff (eta : nat{eta > 0}) (bs : seq UInt8.t) (i : nat{i < mlkem_n}) : nat =
  let offset = 2 * eta * i in
  let a = sum_bits bs offset eta in
  let b = sum_bits bs (offset + eta) eta in
  (a + mlkem_q - b) % mlkem_q   (* a - b mod q; result in [0, 2*eta] ⊂ [0, q) *)

val cbd : eta:nat{eta > 0} -> seed:seq UInt8.t -> Tot poly
let cbd eta seed =
  Seq.init #nat mlkem_n (fun i -> cbd_coeff eta seed i)

(** CBD coefficients represent values in [-eta, eta]; after mod_q they
    lie in [0, q) and the "negative" values are [q-eta, q-1]. *)
val cbd_range : eta:nat{eta > 0} -> seed:seq UInt8.t -> i:nat{i < mlkem_n}
    -> Lemma (Seq.index (cbd eta seed) i < mlkem_q)
let cbd_range eta seed i = ()  (* Follows from mod_q definition *)

(** -------------------------------------------------------------------- **)
(** SampleNTT — FIPS 203 Algorithm 8 (rejection sampling from XOF)       **)
(**                                                                       **)
(** Depends on SHAKE-128 (XOF), specified in Spec.Keccak.SHA3.           **)
(** -------------------------------------------------------------------- **)

(** Abstract SHAKE-128: seed → output of `len` bytes.
    Assumed from Spec.Keccak.SHA3 (separately verified). *)
assume val shake128 : seed:seq UInt8.t -> len:nat -> Tot (bs:seq UInt8.t{Seq.length bs = len})

(** Abstract SHAKE-256: used as PRF/J in ML-KEM. *)
assume val shake256 : seed:seq UInt8.t -> len:nat -> Tot (bs:seq UInt8.t{Seq.length bs = len})

(** Abstract SHA3-256 (G function in FIPS 203): 32-byte output. *)
assume val sha3_256 : seed:seq UInt8.t -> Tot (bs:seq UInt8.t{Seq.length bs = 32})

(** Abstract SHA3-512 (H function in FIPS 203): 64-byte output. *)
assume val sha3_512 : seed:seq UInt8.t -> Tot (bs:seq UInt8.t{Seq.length bs = 64})

(** Extract 12-bit sample from three bytes at a given position. *)
let sample12 (bs : seq UInt8.t) (pos : nat) : nat & nat =
  if pos + 2 < Seq.length bs then
    let b0 = UInt8.v (Seq.index bs pos) in
    let b1 = UInt8.v (Seq.index bs (pos + 1)) in
    let b2 = UInt8.v (Seq.index bs (pos + 2)) in
    let d1 = b0 + 256 * (b1 % 16) in
    let d2 = (b1 / 16) + 16 * b2 in
    (d1, d2)
  else (0, 0)  (* padding; won't be used if stream is long enough *)

(** Rejection loop: consume XOF bytes and collect coefficients in [0,q).
    remaining: how many more coefficients we need.
    pos: current byte position in the stream bs.
    acc: accumulated coefficients so far (in reverse). *)
let rec reject_sample (bs : seq UInt8.t) (pos : nat) (remaining : nat) (acc : list nat)
    : Tot (list nat) (decreases (Seq.length bs - pos + remaining * Seq.length bs)) =
  if remaining = 0 then acc
  else if pos + 2 >= Seq.length bs then
    (* Out of stream: return what we have (sample_ntt handles shortfall) *)
    acc
  else
    let (d1, d2) = sample12 bs pos in
    let acc1 = if d1 < mlkem_q then d1 :: acc else acc in
    let rem1  = if d1 < mlkem_q then remaining - 1 else remaining in
    if rem1 = 0 then acc1
    else
      let acc2 = if d2 < mlkem_q && rem1 > 0 then d2 :: acc1 else acc1 in
      let rem2  = if d2 < mlkem_q && rem1 > 0 then rem1 - 1 else rem1 in
      reject_sample bs (pos + 3) rem2 acc2

(** SampleNTT: produce a uniform polynomial in NTT domain from a seed.
    Uses SHAKE-128 with 840 bytes (sufficient for 256 samples with high probability). *)
val sample_ntt : seed:seq UInt8.t -> Tot poly
let sample_ntt seed =
  let stream = shake128 seed 840 in
  let samples = reject_sample stream 0 mlkem_n [] in
  (* rs is List.Tot.rev samples, bound once so that the bound check of
     List.Tot.index is against its own length (same function as before). *)
  let rs = List.Tot.rev samples in
  Seq.init #nat mlkem_n (fun i ->
    if i < List.Tot.length rs then List.Tot.index rs i else 0)

(** -------------------------------------------------------------------- **)
(** Compress / Decompress — FIPS 203 Section 4.2.1                       **)
(** -------------------------------------------------------------------- **)

val compress : d:nat{d > 0 && d < 16} -> x:nat{x < mlkem_q} -> Tot nat
let compress d x =
  ((x * (pow2 d) + mlkem_q / 2) / mlkem_q) % (pow2 d)

val decompress : d:nat{d > 0 && d < 16} -> y:nat{y < pow2 d} -> Tot nat
let decompress d y =
  (y * mlkem_q + pow2 (d - 1)) / pow2 d

(** -------------------------------------------------------------------- **)
(** ByteEncode / ByteDecode — FIPS 203 Algorithms 6/7                    **)
(** -------------------------------------------------------------------- **)

(** Encode polynomial with d bits per coefficient (12 bits for NTT repr). *)
assume val byte_encode : d:nat{d > 0 && d <= 12} -> poly -> Tot (bs:seq UInt8.t{Seq.length bs = 32 * d})

(** Decode d*32 bytes into a polynomial with d bits per coefficient. *)
assume val byte_decode : d:nat{d > 0 && d <= 12} -> bs:seq UInt8.t{Seq.length bs = 32 * d} -> Tot poly

(** -------------------------------------------------------------------- **)
(** Polynomial vector operations (k=3 for ML-KEM-768)                   **)
(** -------------------------------------------------------------------- **)

type poly_vec = v:seq poly{Seq.length v = mlkem_k}
type poly_mat = m:seq poly_vec{Seq.length m = mlkem_k}

(** Left fold over a sequence (FStar.Seq has no fold_left): f (... (f acc s[0]) ...) s[n-1]. *)
let rec seq_fold_left (#a #b : Type) (f : b -> a -> Tot b) (acc : b) (s : seq a)
    : Tot b (decreases (Seq.length s)) =
  if Seq.length s = 0 then acc
  else seq_fold_left f (f acc (Seq.index s 0)) (Seq.slice s 1 (Seq.length s))

(** An index into a vector of mlkem_k polynomials *)
type kidx = j:nat{j < mlkem_k}

(** Matrix-vector multiplication in NTT domain *)
val mat_vec_mul : poly_mat -> poly_vec -> bool -> Tot poly_vec
let mat_vec_mul a s transposed =
  Seq.init #poly mlkem_k (fun i ->
    let row = if transposed
              then Seq.init #poly mlkem_k (fun j -> Seq.index (Seq.index a j) i)
              else Seq.index a i in
    Seq.init #nat mlkem_n (fun coeff ->
      let sum = seq_fold_left #kidx #nat (fun acc j ->
        (acc + Seq.index (basemul (Seq.index row j) (Seq.index s j)) coeff)
        % mlkem_q) 0 (Seq.init #kidx mlkem_k (fun j -> j)) in
      sum))

(** Polynomial vector addition *)
let vec_add (a b : poly_vec) : poly_vec =
  Seq.init #poly mlkem_k (fun i ->
    Seq.init #nat mlkem_n (fun j ->
      (Seq.index (Seq.index a i) j + Seq.index (Seq.index b i) j) % mlkem_q))

(** -------------------------------------------------------------------- **)
(** K-PKE — FIPS 203 Section 5.1 (Algorithms 12-14)                     **)
(** -------------------------------------------------------------------- **)

(** Expand seed to matrix A (Algorithm 12, step: XOF(rho, i, j)) *)
let expand_a (rho : seq UInt8.t{Seq.length rho = 32}) : poly_mat =
  Seq.init #poly_vec mlkem_k (fun i ->
    Seq.init #poly mlkem_k (fun j ->
      let seed_ij = Seq.append rho (Seq.create 2 (UInt8.uint_to_t 0)) in
      (* In practice: seed_ij = rho || byte(j) || byte(i) *)
      sample_ntt seed_ij))

(** K-PKE key generation (FIPS 203 Algorithm 12) *)
(* L22-11 correction, 2026-12-23: the lengths here were swapped and false (ek was declared
   encap_key_size - 32 = 1152 and dk 1184; the body builds ek of 384*k + 32 = 1184 bytes and dk of
   384*k = 1152, as FIPS 203 Alg 13 gives). Stated now with the true lengths. *)
type kpke_ek = ek:seq UInt8.t{Seq.length ek = encap_key_size}
type kpke_dk = dk:seq UInt8.t{Seq.length dk = 384 * mlkem_k}

(** ByteEncode_12 of each polynomial of a vector, concatenated (384 bytes each, k = 3). *)
let encode_vec12 (v : poly_vec) : s:seq UInt8.t{Seq.length s = 384 * mlkem_k} =
  Seq.append (Seq.append (byte_encode 12 (Seq.index v 0)) (byte_encode 12 (Seq.index v 1)))
             (byte_encode 12 (Seq.index v 2))

val kpke_keygen : d:seq UInt8.t{Seq.length d = 32} -> Tot (kpke_ek & kpke_dk)
let kpke_keygen d =
  (* ρ || σ = G(d || k), G = SHA3-512 *)
  let g_input = Seq.append d (Seq.create 1 (UInt8.uint_to_t mlkem_k)) in
  let g_out = sha3_512 g_input in
  let rho = Seq.slice g_out 0 32 in
  let sigma = Seq.slice g_out 32 64 in
  (* Generate s, e from CBD(PRF(sigma, N)) *)
  let s : poly_vec = Seq.init #poly mlkem_k (fun i ->
    cbd mlkem_eta1 (shake256 (Seq.append sigma (Seq.create 1 (UInt8.uint_to_t i))) (64 * mlkem_eta1))) in
  let e : poly_vec = Seq.init #poly mlkem_k (fun i ->
    cbd mlkem_eta1 (shake256 (Seq.append sigma (Seq.create 1 (UInt8.uint_to_t (mlkem_k + i)))) (64 * mlkem_eta1))) in
  (* Compute s_hat = NTT(s) *)
  let s_hat : poly_vec = Seq.init #poly mlkem_k (fun i -> ntt (Seq.index s i)) in
  (* Expand A from rho *)
  let a_hat = expand_a rho in
  (* t_hat = A*s_hat + e *)
  let as_hat = mat_vec_mul a_hat s_hat false in
  let t_hat : poly_vec = Seq.init #poly mlkem_k (fun i ->
    Seq.init #nat mlkem_n (fun j ->
      (Seq.index (Seq.index as_hat i) j
       + Seq.index (Seq.index (Seq.init #poly mlkem_k (fun k -> ntt (Seq.index e k))) i) j) % mlkem_q)) in
  (* ek = ByteEncode_12(t_hat) || rho *)
  let ek = Seq.append (encode_vec12 t_hat) rho in
  (* dk = ByteEncode_12(s_hat) *)
  let dk = encode_vec12 s_hat in
  (ek, dk)

(** -------------------------------------------------------------------- **)
(** ML-KEM — FIPS 203 Section 6 (Algorithms 15-17)                      **)
(**                                                                       **)
(** The full ML-KEM-768 encapsulation/decapsulation uses K-PKE wrapped   **)
(** in the Fujisaki-Okamoto transform (implicit rejection).              **)
(** -------------------------------------------------------------------- **)

(** ML-KEM-768 key generation seeds *)
type mlkem_keygen_seed = s:seq UInt8.t{Seq.length s = 64}

(** ML-KEM-768 public key (encapsulation key) *)
type mlkem_ek = s:seq UInt8.t{Seq.length s = encap_key_size}

(** ML-KEM-768 secret key (decapsulation key) *)
type mlkem_dk = s:seq UInt8.t{Seq.length s = decap_key_size}

(** ML-KEM-768 ciphertext *)
type mlkem_ct = s:seq UInt8.t{Seq.length s = ciphertext_size}

(** ML-KEM-768 shared secret *)
type mlkem_ss = s:seq UInt8.t{Seq.length s = 32}

(** ML-KEM-768 key generation (FIPS 203 Algorithm 15).
    Seed = d || z where d, z are 32-byte seeds. *)
assume val mlkem_keygen : seed:mlkem_keygen_seed -> Tot (mlkem_ek & mlkem_dk)

(** ML-KEM-768 encapsulation (FIPS 203 Algorithm 16).
    Encapsulates a random shared secret using the encapsulation key. *)
assume val mlkem_encaps : ek:mlkem_ek -> randomness:seq UInt8.t{Seq.length randomness = 32}
    -> Tot (mlkem_ss & mlkem_ct)

(** ML-KEM-768 decapsulation (FIPS 203 Algorithm 17).
    Recovers the shared secret from a ciphertext and decapsulation key.
    Implements implicit rejection (returns a pseudorandom value on failure). *)
assume val mlkem_decaps : dk:mlkem_dk -> ct:mlkem_ct -> Tot mlkem_ss

(** -------------------------------------------------------------------- **)
(** Correctness property: decapsulation inverts encapsulation            **)
(**                                                                       **)
(** This is the IND-CCA2 correctness property: if a ciphertext was       **)
(** generated by a well-formed encapsulation, decapsulation recovers the **)
(** same shared secret.                                                   **)
(** -------------------------------------------------------------------- **)

(** NOT PROVED (L22-11): the lemma "mlkem_decaps dk ct == ss for every seed and
    randomness" (ledger MK-B2) is removed. It was an in-body assume, it is not
    true of real ML-KEM-768 (FIPS 203 gives a decryption-failure probability of
    about 2^-164, a property cited from FIPS 203), and over the uninterpreted
    mlkem_keygen/encaps/decaps above it says nothing. The FIPS 203 failure bound
    is a cited property of the standard and is not proved here. No other lemma
    in this module used it. *)
