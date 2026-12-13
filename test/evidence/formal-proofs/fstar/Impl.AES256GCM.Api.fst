module Impl.AES256GCM.Api

open FStar.HyperStack
open FStar.HyperStack.ST
open LowStar.Buffer
open FStar.Seq
open FStar.UInt8
open FStar.UInt32
module G = Spec.GCM
module S = Spec.AES256

(** The public surface of the verified AES-256-GCM (M40.87): the two
    functions the runtime links, [Impl.AES256GCM.GCM.aes256_gcm_encrypt]
    and [Impl.AES256GCM.GCM.aes256_gcm_decrypt], each applied to its own
    arguments.

    KaRaMeL extracts this module as the API of one bundle
    ([scripts/fstar-extract.sh]): [Impl.AES256GCM.GCM] and the modules
    below it are bundled into it as private (static) code, so the two
    wrappers below are the only entry points of the extracted C, and the
    proof-only helpers of the implementation modules are not extracted.
    A wrapper that is a plain alias would extract to a closure, so each
    one is written applied to its arguments.

    Each wrapper has the signature of its callee, copied verbatim; the
    gate verifies this module like the others, so a later change to a
    callee's signature that is not copied here fails here.

    Finding (M40.87, the first cold run in which the complete
    [Impl.AES256GCM.GCM] was verified before this module): with the types
    inferred, the solver did not prove the callee's preconditions at the
    call site ([Error 19], "unknown because (incomplete quantifiers)",
    the first of them [live h key], after 6.7 s at rlimit 8.7 of 2000,
    at every fuel setting tried).  Fix: the signatures are stated. *)

val aes256_gcm_encrypt (key : lbuffer UInt8.t 32) (nonce : lbuffer UInt8.t 12)
                      (aad : buffer UInt8.t) (aad_len : UInt32.t)
                      (pt : buffer UInt8.t) (pt_len : UInt32.t)
                      (ct : buffer UInt8.t) (tag : lbuffer UInt8.t 16)
                      (rk : lbuffer UInt32.t 60) (cb : lbuffer UInt8.t 16)
                      (ks : lbuffer UInt8.t 16) (blk : lbuffer UInt8.t 16)
                      (ek : lbuffer UInt8.t 16)
  : ST unit
  (requires fun h ->
     live h key /\
     live h nonce /\
     live h aad /\
     live h pt /\
     live h ct /\
     live h tag /\
     live h rk /\
     live h cb /\
     live h ks /\
     live h blk /\     live h ek /\
     loc_disjoint (loc_buffer key) (loc_buffer nonce) /\
     loc_disjoint (loc_buffer key) (loc_buffer aad) /\
     loc_disjoint (loc_buffer key) (loc_buffer pt) /\
     loc_disjoint (loc_buffer key) (loc_buffer ct) /\
     loc_disjoint (loc_buffer key) (loc_buffer tag) /\
     loc_disjoint (loc_buffer key) (loc_buffer rk) /\
     loc_disjoint (loc_buffer key) (loc_buffer cb) /\
     loc_disjoint (loc_buffer key) (loc_buffer ks) /\
     loc_disjoint (loc_buffer key) (loc_buffer blk) /\
     loc_disjoint (loc_buffer key) (loc_buffer ek) /\
     loc_disjoint (loc_buffer nonce) (loc_buffer aad) /\
     loc_disjoint (loc_buffer nonce) (loc_buffer pt) /\
     loc_disjoint (loc_buffer nonce) (loc_buffer ct) /\
     loc_disjoint (loc_buffer nonce) (loc_buffer tag) /\
     loc_disjoint (loc_buffer nonce) (loc_buffer rk) /\
     loc_disjoint (loc_buffer nonce) (loc_buffer cb) /\
     loc_disjoint (loc_buffer nonce) (loc_buffer ks) /\
     loc_disjoint (loc_buffer nonce) (loc_buffer blk) /\
     loc_disjoint (loc_buffer nonce) (loc_buffer ek) /\
     loc_disjoint (loc_buffer aad) (loc_buffer pt) /\
     loc_disjoint (loc_buffer aad) (loc_buffer ct) /\
     loc_disjoint (loc_buffer aad) (loc_buffer tag) /\
     loc_disjoint (loc_buffer aad) (loc_buffer rk) /\
     loc_disjoint (loc_buffer aad) (loc_buffer cb) /\
     loc_disjoint (loc_buffer aad) (loc_buffer ks) /\
     loc_disjoint (loc_buffer aad) (loc_buffer blk) /\
     loc_disjoint (loc_buffer aad) (loc_buffer ek) /\
     loc_disjoint (loc_buffer pt) (loc_buffer ct) /\
     loc_disjoint (loc_buffer pt) (loc_buffer tag) /\
     loc_disjoint (loc_buffer pt) (loc_buffer rk) /\
     loc_disjoint (loc_buffer pt) (loc_buffer cb) /\
     loc_disjoint (loc_buffer pt) (loc_buffer ks) /\
     loc_disjoint (loc_buffer pt) (loc_buffer blk) /\
     loc_disjoint (loc_buffer pt) (loc_buffer ek) /\
     loc_disjoint (loc_buffer ct) (loc_buffer tag) /\
     loc_disjoint (loc_buffer ct) (loc_buffer rk) /\
     loc_disjoint (loc_buffer ct) (loc_buffer cb) /\
     loc_disjoint (loc_buffer ct) (loc_buffer ks) /\
     loc_disjoint (loc_buffer ct) (loc_buffer blk) /\
     loc_disjoint (loc_buffer ct) (loc_buffer ek) /\
     loc_disjoint (loc_buffer tag) (loc_buffer rk) /\
     loc_disjoint (loc_buffer tag) (loc_buffer cb) /\
     loc_disjoint (loc_buffer tag) (loc_buffer ks) /\
     loc_disjoint (loc_buffer tag) (loc_buffer blk) /\
     loc_disjoint (loc_buffer tag) (loc_buffer ek) /\
     loc_disjoint (loc_buffer rk) (loc_buffer cb) /\
     loc_disjoint (loc_buffer rk) (loc_buffer ks) /\
     loc_disjoint (loc_buffer rk) (loc_buffer blk) /\
     loc_disjoint (loc_buffer rk) (loc_buffer ek) /\
     loc_disjoint (loc_buffer cb) (loc_buffer ks) /\
     loc_disjoint (loc_buffer cb) (loc_buffer blk) /\
     loc_disjoint (loc_buffer cb) (loc_buffer ek) /\
     loc_disjoint (loc_buffer ks) (loc_buffer blk) /\
     loc_disjoint (loc_buffer ks) (loc_buffer ek) /\
     loc_disjoint (loc_buffer blk) (loc_buffer ek) /\
     v aad_len <= LowStar.Buffer.length aad /\ v pt_len <= LowStar.Buffer.length pt /\
     v pt_len <= LowStar.Buffer.length ct)
  (ensures fun h0 _ h1 ->
     live h1 key /\
     live h1 nonce /\
     live h1 aad /\
     live h1 pt /\
     live h1 ct /\
     live h1 tag /\
     live h1 rk /\
     live h1 cb /\
     live h1 ks /\
     live h1 blk /\     live h1 ek /\
     modifies (loc_union (loc_buffer ct) (loc_union (loc_buffer tag) (loc_union (loc_buffer rk) (loc_union (loc_buffer cb) (loc_union (loc_buffer ks) (loc_union (loc_buffer blk) (loc_buffer ek))))))) h0 h1 /\
     as_seq h1 rk == S.aes_expand_key (as_seq h0 key) /\
     Seq.slice (as_seq h1 ct) 0 (v pt_len) == ((G.gcm_encrypt (S.cipher (S.aes_expand_key (as_seq h0 key))) (as_seq h0 key) (as_seq h0 nonce) (Seq.slice (as_seq h0 aad) 0 (v aad_len)) (Seq.slice (as_seq h0 pt) 0 (v pt_len)))).ct /\
     as_seq h1 tag == ((G.gcm_encrypt (S.cipher (S.aes_expand_key (as_seq h0 key))) (as_seq h0 key) (as_seq h0 nonce) (Seq.slice (as_seq h0 aad) 0 (v aad_len)) (Seq.slice (as_seq h0 pt) 0 (v pt_len)))).tag)

let aes256_gcm_encrypt key nonce aad aad_len pt pt_len ct tag rk cb ks blk ek =
  Impl.AES256GCM.GCM.aes256_gcm_encrypt key nonce aad aad_len pt pt_len ct tag
    rk cb ks blk ek

val aes256_gcm_decrypt (key : lbuffer UInt8.t 32) (nonce : lbuffer UInt8.t 12)
                      (aad : buffer UInt8.t) (aad_len : UInt32.t)
                      (ct : buffer UInt8.t) (ct_len : UInt32.t)
                      (tag_in : lbuffer UInt8.t 16) (pt : buffer UInt8.t)
                      (rk : lbuffer UInt32.t 60) (cb : lbuffer UInt8.t 16)
                      (ks : lbuffer UInt8.t 16) (blk : lbuffer UInt8.t 16)
                      (ek : lbuffer UInt8.t 16)
  : ST bool
  (requires fun h ->
     live h key /\
     live h nonce /\
     live h aad /\
     live h ct /\
     live h tag_in /\
     live h pt /\
     live h rk /\
     live h cb /\
     live h ks /\
     live h blk /\     live h ek /\
     loc_disjoint (loc_buffer key) (loc_buffer nonce) /\
     loc_disjoint (loc_buffer key) (loc_buffer aad) /\
     loc_disjoint (loc_buffer key) (loc_buffer ct) /\
     loc_disjoint (loc_buffer key) (loc_buffer tag_in) /\
     loc_disjoint (loc_buffer key) (loc_buffer pt) /\
     loc_disjoint (loc_buffer key) (loc_buffer rk) /\
     loc_disjoint (loc_buffer key) (loc_buffer cb) /\
     loc_disjoint (loc_buffer key) (loc_buffer ks) /\
     loc_disjoint (loc_buffer key) (loc_buffer blk) /\
     loc_disjoint (loc_buffer key) (loc_buffer ek) /\
     loc_disjoint (loc_buffer nonce) (loc_buffer aad) /\
     loc_disjoint (loc_buffer nonce) (loc_buffer ct) /\
     loc_disjoint (loc_buffer nonce) (loc_buffer tag_in) /\
     loc_disjoint (loc_buffer nonce) (loc_buffer pt) /\
     loc_disjoint (loc_buffer nonce) (loc_buffer rk) /\
     loc_disjoint (loc_buffer nonce) (loc_buffer cb) /\
     loc_disjoint (loc_buffer nonce) (loc_buffer ks) /\
     loc_disjoint (loc_buffer nonce) (loc_buffer blk) /\
     loc_disjoint (loc_buffer nonce) (loc_buffer ek) /\
     loc_disjoint (loc_buffer aad) (loc_buffer ct) /\
     loc_disjoint (loc_buffer aad) (loc_buffer tag_in) /\
     loc_disjoint (loc_buffer aad) (loc_buffer pt) /\
     loc_disjoint (loc_buffer aad) (loc_buffer rk) /\
     loc_disjoint (loc_buffer aad) (loc_buffer cb) /\
     loc_disjoint (loc_buffer aad) (loc_buffer ks) /\
     loc_disjoint (loc_buffer aad) (loc_buffer blk) /\
     loc_disjoint (loc_buffer aad) (loc_buffer ek) /\
     loc_disjoint (loc_buffer ct) (loc_buffer tag_in) /\
     loc_disjoint (loc_buffer ct) (loc_buffer pt) /\
     loc_disjoint (loc_buffer ct) (loc_buffer rk) /\
     loc_disjoint (loc_buffer ct) (loc_buffer cb) /\
     loc_disjoint (loc_buffer ct) (loc_buffer ks) /\
     loc_disjoint (loc_buffer ct) (loc_buffer blk) /\
     loc_disjoint (loc_buffer ct) (loc_buffer ek) /\
     loc_disjoint (loc_buffer tag_in) (loc_buffer pt) /\
     loc_disjoint (loc_buffer tag_in) (loc_buffer rk) /\
     loc_disjoint (loc_buffer tag_in) (loc_buffer cb) /\
     loc_disjoint (loc_buffer tag_in) (loc_buffer ks) /\
     loc_disjoint (loc_buffer tag_in) (loc_buffer blk) /\
     loc_disjoint (loc_buffer tag_in) (loc_buffer ek) /\
     loc_disjoint (loc_buffer pt) (loc_buffer rk) /\
     loc_disjoint (loc_buffer pt) (loc_buffer cb) /\
     loc_disjoint (loc_buffer pt) (loc_buffer ks) /\
     loc_disjoint (loc_buffer pt) (loc_buffer blk) /\
     loc_disjoint (loc_buffer pt) (loc_buffer ek) /\
     loc_disjoint (loc_buffer rk) (loc_buffer cb) /\
     loc_disjoint (loc_buffer rk) (loc_buffer ks) /\
     loc_disjoint (loc_buffer rk) (loc_buffer blk) /\
     loc_disjoint (loc_buffer rk) (loc_buffer ek) /\
     loc_disjoint (loc_buffer cb) (loc_buffer ks) /\
     loc_disjoint (loc_buffer cb) (loc_buffer blk) /\
     loc_disjoint (loc_buffer cb) (loc_buffer ek) /\
     loc_disjoint (loc_buffer ks) (loc_buffer blk) /\
     loc_disjoint (loc_buffer ks) (loc_buffer ek) /\
     loc_disjoint (loc_buffer blk) (loc_buffer ek) /\
     v aad_len <= LowStar.Buffer.length aad /\ v ct_len <= LowStar.Buffer.length ct /\
     v ct_len <= LowStar.Buffer.length pt)
  (ensures fun h0 ok h1 ->
     live h1 key /\
     live h1 nonce /\
     live h1 aad /\
     live h1 ct /\
     live h1 tag_in /\
     live h1 pt /\
     live h1 rk /\
     live h1 cb /\
     live h1 ks /\
     live h1 blk /\     live h1 ek /\
     modifies (loc_union (loc_buffer pt) (loc_union (loc_buffer rk) (loc_union (loc_buffer cb) (loc_union (loc_buffer ks) (loc_union (loc_buffer blk) (loc_buffer ek)))))) h0 h1 /\
     as_seq h1 rk == S.aes_expand_key (as_seq h0 key) /\
     (if ok
      then (G.gcm_decrypt (S.cipher (S.aes_expand_key (as_seq h0 key))) (as_seq h0 key) (as_seq h0 nonce) (Seq.slice (as_seq h0 aad) 0 (v aad_len)) (Seq.slice (as_seq h0 ct) 0 (v ct_len)) (as_seq h0 tag_in)) == Some (Seq.slice (as_seq h1 pt) 0 (v ct_len))
      else (G.gcm_decrypt (S.cipher (S.aes_expand_key (as_seq h0 key))) (as_seq h0 key) (as_seq h0 nonce) (Seq.slice (as_seq h0 aad) 0 (v aad_len)) (Seq.slice (as_seq h0 ct) 0 (v ct_len)) (as_seq h0 tag_in)) == None /\
           Seq.slice (as_seq h1 pt) 0 (v ct_len) == Seq.create (v ct_len) 0uy))

let aes256_gcm_decrypt key nonce aad aad_len ct ct_len tag_in pt
                        rk cb ks blk ek =
  Impl.AES256GCM.GCM.aes256_gcm_decrypt key nonce aad aad_len ct ct_len tag_in pt
    rk cb ks blk ek
