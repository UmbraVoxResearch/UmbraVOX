(**
 * Spec.DoubleRatchet -- Pure functional specification of Signal Double Ratchet
 *
 * MODELING LIMITATION: HMAC-SHA-256 and HKDF-SHA-512 are those of Spec.HMAC
 * and Spec.HKDF.  The lemmas are about lengths and restate definitions;
 * forward secrecy and break-in recovery are not proved.  No assume val.
 * That HMAC(ck, 0x02) differs from ck and from HMAC(ck, 0x01) is not proved.
 * For all keys it is probably false; what matters is that such a key cannot
 * be found, which no lemma here can state.
 *
 * Not the whole of what a chat does: the message key of kdf_ck is not the
 * AEAD key.  It is finished with the post-quantum epoch key, and the header
 * that is the associated data carries the epoch (44 bytes); both are in
 * Spec.PQRatchet (message_key, encode_header).  The first root key of a chat
 * is rootDR of Spec.PQRatchet.split_session.  Not modelled: headers, the
 * AEAD, the nonce derivation, skipped keys (max_skip is a constant with no
 * rule) and the DH ratchet step.  kdf_ck returns (chain key, message key).
 *
 * This module specifies the Double Ratchet Algorithm for forward-secure
 * end-to-end encrypted messaging.  It mirrors the Haskell implementation
 * in src/UmbraVox/Crypto/Signal/DoubleRatchet.hs.
 *
 * Reference: Signal Double Ratchet specification (revision 1, 2016-11-20)
 *)
module Spec.DoubleRatchet

#set-options "--z3rlimit 300 --fuel 1 --ifuel 1"

open FStar.Seq
open FStar.UInt8
open FStar.Mul

(** -------------------------------------------------------------------- **)
(** Constants                                                             **)
(** -------------------------------------------------------------------- **)

let key_size : nat = 32
let chain_key_size : nat = 32
let root_key_size : nat = 32
let msg_key_size : nat = 32

(** Maximum number of skipped message keys *)
let max_skip : nat = 1000

(** HKDF info string: "UmbraVox_Ratchet_v1" *)
let ratchet_info : seq UInt8.t =
  Seq.seq_of_list [
    0x55uy; 0x6duy; 0x62uy; 0x72uy; 0x61uy; 0x56uy; 0x6fuy; 0x78uy;
    0x5fuy; 0x52uy; 0x61uy; 0x74uy; 0x63uy; 0x68uy; 0x65uy; 0x74uy;
    0x5fuy; 0x76uy; 0x31uy
  ]

(** -------------------------------------------------------------------- **)
(** Primitives, from their specifications                                **)
(** -------------------------------------------------------------------- **)

(** HMAC-SHA-256 (Spec.HMAC).  The three wrappers are opaque to Z3: the
    lemmas need their result types only. *)
[@@"opaque_to_smt"]
val hmac_sha256 : key:seq UInt8.t -> msg:seq UInt8.t
    -> Tot (s:seq UInt8.t{Seq.length s = 32})
let hmac_sha256 key msg = Spec.HMAC.hmac_sha256_bounded key msg

(** HKDF-SHA-512 extract (Spec.HKDF) *)
[@@"opaque_to_smt"]
val hkdf_extract : salt:seq UInt8.t -> ikm:seq UInt8.t
    -> Tot (seq UInt8.t)
let hkdf_extract salt ikm = Spec.HKDF.hkdf_sha512_extract salt ikm

(** HKDF-SHA-512 expand (Spec.HKDF) *)
[@@"opaque_to_smt"]
val hkdf_expand : prk:seq UInt8.t -> info:seq UInt8.t
    -> len:nat{len > 0 /\ len <= 255 * 64}
    -> Tot (s:seq UInt8.t{Seq.length s = len})
let hkdf_expand prk info len = Spec.HKDF.hkdf_sha512_expand prk info len

(** -------------------------------------------------------------------- **)
(** Symmetric Ratchet: KDF_CK                                           **)
(**                                                                       **)
(** Derives a message key and new chain key from the current chain key.  **)
(**   messageKey  = HMAC-SHA256(chainKey, 0x01)                          **)
(**   newChainKey = HMAC-SHA256(chainKey, 0x02)                          **)
(** -------------------------------------------------------------------- **)

val kdf_ck : chain_key:seq UInt8.t{Seq.length chain_key = chain_key_size}
    -> Tot (seq UInt8.t & seq UInt8.t)
let kdf_ck chain_key =
  (* Signal Double Ratchet §2.2: mk = HMAC(CK, 0x01), CK' = HMAC(CK, 0x02).
     Finding M35C: constants were previously inverted (0x01→CK', 0x02→mk),
     diverging from both the Signal spec and the production Haskell implementation.
     Fixed to match Signal spec and src/UmbraVox/Crypto/Signal/DoubleRatchet.hs. *)
  let msg_key       = hmac_sha256 chain_key (Seq.create 1 0x01uy) in
  let new_chain_key = hmac_sha256 chain_key (Seq.create 1 0x02uy) in
  (new_chain_key, msg_key)

(** kdf_ck always produces 32-byte keys *)
val kdf_ck_length_lemma : ck:seq UInt8.t{Seq.length ck = chain_key_size}
    -> Lemma (let (ck', mk) = kdf_ck ck in
              Seq.length ck' = chain_key_size /\
              Seq.length mk = msg_key_size)
let kdf_ck_length_lemma ck = ()

(** The new chain key is HMAC of the chain key over the byte 0x02.  Proved by
    definition; nothing about it differing from the old one. *)
val kdf_ck_chain_key_is_hmac_02 :
    ck:seq UInt8.t{Seq.length ck = chain_key_size}
    -> Lemma (let (ck1, mk1) = kdf_ck ck in
              Seq.length ck1 = chain_key_size /\
              ck1 == hmac_sha256 ck (Seq.create 1 0x02uy))
let kdf_ck_chain_key_is_hmac_02 ck = ()

(** The two HMAC inputs, 0x01 and 0x02, differ; the lengths and definitions of
    the two outputs.  That the outputs differ is not proved. *)
val kdf_ck_inputs_differ :
    ck:seq UInt8.t{Seq.length ck = chain_key_size}
    -> Lemma (let (ck', mk) = kdf_ck ck in
              Seq.length ck' = chain_key_size /\
              Seq.length mk = msg_key_size /\
              ck' == hmac_sha256 ck (Seq.create 1 0x02uy) /\
              mk == hmac_sha256 ck (Seq.create 1 0x01uy) /\
              Seq.create 1 0x01uy =!= Seq.create 1 0x02uy)
let kdf_ck_inputs_differ ck =
  (* The two HMAC inputs are single-byte sequences with distinct values.
     F*/Z3 can discharge 0x01 != 0x02 and therefore the sequences differ. *)
  assert (Seq.index (Seq.create 1 0x01uy) 0 == 0x01uy);
  assert (Seq.index (Seq.create 1 0x02uy) 0 == 0x02uy);
  assert (Seq.create 1 0x01uy =!= Seq.create 1 0x02uy)

(** -------------------------------------------------------------------- **)
(** DH Ratchet: KDF_RK                                                   **)
(**                                                                       **)
(** Derives a new root key and chain key from the current root key and   **)
(** a DH output, using HKDF-SHA-512.                                     **)
(**   Salt = rootKey, IKM = dhOutput, Info = "UmbraVox_Ratchet_v1"       **)
(**   Output = 64 bytes: first 32 = new root key, last 32 = chain key   **)
(** -------------------------------------------------------------------- **)

val kdf_rk : root_key:seq UInt8.t{Seq.length root_key = root_key_size}
    -> dh_out:seq UInt8.t{Seq.length dh_out = key_size}
    -> Tot (seq UInt8.t & seq UInt8.t)
let kdf_rk root_key dh_out =
  let prk = hkdf_extract root_key dh_out in
  let okm = hkdf_expand prk ratchet_info 64 in
  let new_root_key  = Seq.slice okm 0 32 in
  let new_chain_key = Seq.slice okm 32 64 in
  (new_root_key, new_chain_key)

(** kdf_rk produces 32-byte root key and 32-byte chain key *)
val kdf_rk_length_lemma :
    rk:seq UInt8.t{Seq.length rk = root_key_size}
    -> dh:seq UInt8.t{Seq.length dh = key_size}
    -> Lemma (let (rk', ck') = kdf_rk rk dh in
              Seq.length rk' = root_key_size /\
              Seq.length ck' = chain_key_size)
let kdf_rk_length_lemma rk dh =
  let prk = hkdf_extract rk dh in
  let okm = hkdf_expand prk ratchet_info 64 in
  let rk' = Seq.slice okm 0 32 in
  let ck' = Seq.slice okm 32 64 in
  assert (Seq.length okm = 64);
  assert (Seq.length rk' = 32);
  assert (Seq.length ck' = 32)

(** -------------------------------------------------------------------- **)
(** Message Key Derivation                                               **)
(** -------------------------------------------------------------------- **)

(** Derive n-th message key from an initial chain key *)
val derive_msg_key : chain_key:seq UInt8.t{Seq.length chain_key = chain_key_size}
    -> n:nat -> Tot (seq UInt8.t & seq UInt8.t)
    (decreases n)
let rec derive_msg_key chain_key n =
  if n = 0 then kdf_ck chain_key
  else
    let (ck', _) = kdf_ck chain_key in
    (* kdf_ck_length_lemma establishes Seq.length ck' = chain_key_size.
       This is a structural fact: hmac_sha256 returns 32 bytes, and
       chain_key_size = 32. *)
    kdf_ck_length_lemma chain_key;
    derive_msg_key ck' (n - 1)

(** -------------------------------------------------------------------- **)
(** Lengths over several steps                                           **)
(** -------------------------------------------------------------------- **)

(** The keys after n steps have their lengths.  Nothing else. *)
val chain_lengths :
    ck:seq UInt8.t{Seq.length ck = chain_key_size}
    -> n:nat
    -> Lemma
        (ensures (let (ck', mk) = derive_msg_key ck n in
                  Seq.length ck' = chain_key_size /\ Seq.length mk = msg_key_size))
        (decreases n)
let rec chain_lengths ck n =
  if n = 0 then
    kdf_ck_length_lemma ck
  else begin
    kdf_ck_length_lemma ck;
    let (ck', _) = kdf_ck ck in
    assert (Seq.length ck' = chain_key_size);
    chain_lengths ck' (n - 1)
  end

(** NOT PROVED (L22-11): forward secrecy.  It rests on HMAC-SHA-256 being
    one-way, a computational claim. *)

(** -------------------------------------------------------------------- **)
(** Root step                                                            **)
(** -------------------------------------------------------------------- **)

(** A root step gives a root key and a chain key of 32 bytes each. *)
val root_step_lengths :
    rk:seq UInt8.t{Seq.length rk = root_key_size}
    -> dh:seq UInt8.t{Seq.length dh = key_size}
    -> Lemma (let (rk', ck') = kdf_rk rk dh in
              Seq.length rk' = root_key_size /\ Seq.length ck' = chain_key_size)
let root_step_lengths rk dh = kdf_rk_length_lemma rk dh

(** NOT PROVED (L22-11): break-in recovery.  It rests on HKDF and on a fresh
    DH secret the thief does not hold, a computational claim. *)
