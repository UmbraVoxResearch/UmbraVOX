# UmbraVOX Assurance Matrix

## Current Assurance Statement

Revision of 2026-12-25 (comments only; no code, primitive, algorithm, proof or
level changes): the comment lines "See: doc/spec/..." are removed from six
modules under `src/UmbraVox/Crypto/`, because that directory does not exist.

Revision of 2026-12-24 (F* proof repairs, decisions L22-11 and L22-12; no
runtime code, primitive or level changes).  Where a passage below differs in a
count or in what is proved, this entry holds until that passage is corrected:

- The ledger holds 30 active `assume val` (34 before): false or empty ones are
  removed, and entries once marked proved by a Coq companion that covers only
  part of the statement are active again.  `scalar_mod_L_equiv` and
  `dh_commutativity` are among them.
- `Spec.X25519`, `Spec.MLKEM768`, `Spec.Ed25519`, `Spec.VRF` and
  `Spec.Keccak.Sponge` had not passed the F* gate before.  Each now passes in
  the gate's own runner, module by module, as do the `Impl.*` modules.  The
  complete `./uv verify` passed 2026-12-24 on commit 45542030: 56 of 56
  modules (55 MVP, 1 post-MVP), 0 failed, one run on one tree.
- Three X25519 known-answer statements and one entry of
  `test/vectors/rfc/x25519-rfc7748.json` were wrong copies of RFC 7748 values.
  The product's own X25519 tests use other, correct copies.
- `Spec.VRF` is a structural model, not RFC 9381 and not the product's VRF
  (which is not in the MVP).
- Independent review: open.

Revision of 2026-12-24 (CSPRNG reseed bookkeeping; no primitive, algorithm,
proof or level changes):

- `UmbraVox.Crypto.Random` records a reseed that is owed (fork flag or PID
  change, output count, age) in the generator state before it attempts it, and
  clears it only when it succeeds.  Before, a failed entropy read after a fork
  with an unchanged PID left the parent's state in use (buffered bytes, then an
  all-zero key), and a failed reseed by age was dropped if the clock was set
  back.  ChaCha20, HKDF-Extract, the reseed limits and the entropy bridge are
  unchanged; no generated or extracted file changed.
- The module exports a test seam (the generator on a caller's OS inputs); the
  product's inputs are fixed, and suite `random` fails if another product
  module names the seam.  Regression: suite `random` (failing entropy at the
  first seeding and for each reseed reason; red before the fix for the fork
  flag and the clock).  Evidence by test only: no proof covers the Haskell
  CSPRNG.  Independent review: open.

Revision of 2026-12-23 (one buffer function; no primitive, proof or level
changes).  The change under the crypto paths is commit c256fcfd:

- `UmbraVox.Crypto.SecureBytes.copySecureBytes` copies a secret into a second
  buffer from `newSecureBytes`, without an ordinary heap copy.  The identity
  store (`UmbraVox.Identity.Store`) uses it to own its passphrase: it kept the
  caller's buffer before, which unlocking zeroed, so the next save was
  encrypted under a passphrase of zero bytes (threat row A105).  The key
  derivation and the encryption of the store are unchanged.  Regression: suite
  `lock-workflow` (a restart reads the store with the real passphrase and
  refuses zero bytes; a released handle cannot write).

Revision of 2026-12-18 (handshake version 3, P7; the data directory of the
identity store; no primitive, proof or level changes).  The change under
the crypto paths is commit 36deb106 (2026-12-18), recorded here on
2026-12-19 after the assurance gate reported this matrix stale:

- Prekey signatures carry a domain label (owner decision 2026-12-17, P7;
  `doc/recovery/HANDSHAKE-V3.md` section 5).  `UmbraVox.Crypto.Signal.X3DH.signPreKey`
  signs `"UmbraVOX-spk-v1" || ikEd25519 || spkPub` (`spkSignedMessage`), and
  `x3dhInitiate` and `x3dhInitiateWithTimestamp` verify that message.  In
  `UmbraVox.Crypto.Signal.PQXDH` the PQ prekey's signature covers
  `"UmbraVOX-pqkey-v1" || ikEd25519 || encapsulation key`
  (`pqKeySignedMessage`), which binds the signing identity as the version 2
  signature over the key alone did not; `pqxdhInitiate` verifies it.  Signer
  and verifiers share each function.  The signatures are Ed25519 on the
  runtime binding (`Hacl_Ed25519`; the row *HACL\* primitives*), as before:
  the label is a prefix of the signed message, not a new primitive.  Bundle
  version 3 at that commit, 4 since 2026-12-23 (padded payloads, L22-10), 5 at
  859159c3 (post-quantum renewal), 6 since 2026-12-29 (key of the confirmation MAC; the
  bundle's layout is unchanged; `UmbraVox.Protocol.Handshake.bundleVersion`); `deserializeBundle`
  refuses a bundle of any other version by its version byte.  Tests on the
  runtime path build and verify bundles through these functions: suites
  `x3dh`, `pqxdh`, `pqxdh-edge`, `knock`, `tui-handshake`,
  `tui-handshake-edge`, `integration`, `equivalence`, `fuzz`,
  `regression-m7`, `m11-protocol`, `m11-final` and the other
  `Test.Security.M11*` suites (all passed in the full `./uv test` of
  2026-12-19 on commit 41815adc, 13 shards).  Open: no test builds a
  version 3 bundle with an unlabelled (version 2) prekey signature and
  checks that it is refused; the F* specifications `Spec.X3DH` (`verify_spk`)
  and `Spec.PQXDH` state the prekey signature over the prekey alone and
  model neither the label nor the identity prefix.
- `UmbraVox.Crypto.KeyStore.defaultIdentityPath` takes the data directory
  from the options (`DATA/config` or `--config`, and the switches, which
  win; owner decision S2 of 2026-12-18: the application reads no
  environment variable) in place of `UMBRAVOX_DATA`.  The identity file's
  name and its encryption are unchanged.  `UmbraVox.Crypto.SecureFd`: a
  comment only (the credential fd number goes to the child as an argument).

Revision of 2026-12-17 (two findings in Haskell code around the
primitives; no primitive, proof or level changes):

- Post-quantum renewal of a running chat (`UmbraVox.Crypto.Signal.PQRatchet`,
  `UmbraVox.Chat.Session`, `doc/recovery/PQ-RATCHET.md`): a sparse ML-KEM-768
  exchange beside the Double Ratchet, combined for each message with
  HKDF-SHA-256; existing primitives and bindings only. Evidence by test only:
  `Spec.PQRatchet` states the key schedule and the two byte layouts (not
  secrecy or healing), `Spec.PQRatchetKAT` evaluates vector values
  against it (both passed the gate on their own, 2026-12-29);
  suites `pq-ratchet` (agreement, the receiver's rules, replay, frame sizes,
  healing, erasure, vectors of an independent Go implementation) and
  `tui-send-failure`; `scripts/dev/pq-cross-check.sh` (the Go implementation
  checks a session of the program). No proof or symbolic model of secrecy or
  healing; one key for each epoch; secrets returned by the bindings are copied
  to ordinary memory; constant time not proved; no independent review.
- Fresh randomness and key confirmation (`UmbraVox.Crypto.Random`,
  `UmbraVox.Protocol.Handshake`): ratchet, ML-KEM and handshake ephemeral
  secrets are drawn after a reseed from the operating system; the
  confirmation HMAC has a key derived from the session secret by
  HKDF-SHA-256. Existing primitives only. Tests: suites `random` and
  `route-token`. No proof; no independent review.
- Double Ratchet start (`UmbraVox.Crypto.Signal.DoubleRatchet`,
  `UmbraVox.Crypto.Signal.Compat`): the responder's sending chain is a zero
  placeholder until its first received message, and `ratchetEncrypt` and
  `signalRatchetEncrypt` encrypted with it, so what a responder sent first
  was readable by anyone. Encryption now fails with `NoSendingChain` until
  a receiving DH key is known; the initiator sends a session start and the
  responder queues meanwhile (owner decision 2026-12-17, the WireGuard
  rule; `doc/recovery/SESSION-CONTROL.md`). Regression: suite
  `ratchet-start`; `hardening-tcp` checks the refusal.
- CSPRNG (`UmbraVox.Crypto.Random`): `initCSPRNG` filled the global state
  whenever its MVar was empty, which it also is while a thread draws, so a
  concurrent draw put a second state in and the holder's put-back waited
  for another draw, without bound in a quiet process (a relayed handshake
  stalled 30 s). Liveness, not secrecy: each state was seeded from OS
  entropy and taken and put back once, so no output repeated. The state is
  now filled exactly once, under its own lock. Regression: suite `random`,
  `testConcurrentDraws`.

Both are corrections of defects; the independent review of both is open.

Revision of 2026-12-15 (D06-B SHA-256; FFI length guard; D06-C; first
gate run of the SHA-256 proofs; independent oracles).  This table
describes a developer preview, not a production release.  Changes since
the revision of 2026-12-14:

- Owner decision D06-C (2026-12-15) supersedes D06-B for the production
  MVP: HACL*'s portable verified C is the MVP runtime of the primitives it
  covers, each with an independent non-HACL* oracle (M36E.4, in place
  for all nine: `oracle-x25519`, `oracle-ed25519`, `oracle-symmetric`;
  `./uv check provenance` rejects HACL* or mlkem-native runtime C whose suite
  compiles no third-party oracle) and HACL*'s proofs recorded as an upstream assumption (T10,
  M36E.5: entries T10.1–T10.9 in the "Upstream assumptions" section of
  `test/evidence/formal-proofs/ASSUMPTIONS.md`, enforced by `./uv check
  provenance`; entry review open); ML-KEM-768 runs portable mlkem-native C for
  the MVP (T13: memory safety proved by upstream CBMC, functional
  correctness tested, not proved); AES-256-GCM and SHA-256 are our own
  chains before the MVP; VRF (unreachable in the MVP) and scrypt move after
  it (T14, T15; the MVP identity store keeps its HKDF-derived key, an
  accepted known weakness against offline passphrase guessing); all twelve become our own after
  it, each at parity (M36E.BF). No level in this table changes by the
  decision: a level follows evidence.
- D06-C conditions applied the same day.  M36E.3 (C2): ChaCha20-Poly1305
  is the portable `Hacl_AEAD_Chacha20Poly1305`; the EverCrypt dispatch, its
  SIMD/AVX2 units and the cpuid probe are removed, and the ISA gate allows no
  AVX and no cpuid in any object.  M36E.2: X25519 runs `Hacl_Curve25519_51`
  (ledger T10.8), compared by `oracle-x25519` with Monocypher, the former
  ladder and the Haskell reference.  Finding: the former X25519 field code,
  `csrc/fiat/fiat_25519_64.c`, was not fiat-crypto output although documented
  as Coq-verified (origin `unverified` in the registry); the rows above that
  counted it as verified field code are corrected.  M36E.2a (owner decision):
  it is replaced by genuine fiat-crypto v0.1.6 `csrc/fiat/curve25519_64.c`,
  byte-identical and pinned (`csrc/fiat/SHA256SUMS`, checked by the
  provenance gate), still a test oracle only.
  M36E.1: Ed25519 runs `Hacl_Ed25519` behind `csrc/hacl/bridge_ed25519.c`
  (small-order A and R refused before HACL*'s verification; ledger T10.9),
  compared by `oracle-ed25519` with Monocypher and the Haskell reference;
  The local Wycheproof-format EdDSA file (four RFC 8032 cases, not upstream
  Wycheproof: `nix/oracles/wycheproof-pin.json`) runs on the runtime binding
  too.  Upstream Wycheproof (032b56ab: 150 Ed25519, 518 X25519, the 105
  AES-256 of 316 AES-GCM, 2 x 174 HMAC, 86 + 83 HKDF and 325
  ChaCha20-Poly1305 vectors) runs on the runtime bindings in suite
  `wycheproof-upstream` since 2026-12-15 (M36E.4), all verdicts matching.  Until M36E.1 Ed25519 ran
  the variable-time Haskell reference, and the CVE-1 regression test read
  a C file nothing called; that test now checks the runtime binding.  Build,
  ISA gate and the affected suites pass in the dev VM; the clean full
  `./uv test` is open.
  M36E.4 (C3): `oracle-symmetric` compares the runtime HACL* SHA-512,
  HMAC/HKDF-SHA-512, ChaCha20, Poly1305 and ChaCha20-Poly1305 with Monocypher
  (077a010), the runtime HMAC/HKDF-SHA-256 with RFC 2104/5869 composed in the
  test over PQClean's SHA-256, and SHA3-256/512 and SHAKE128/256 with PQClean
  `fips202.c` (202a8f96), each also with the Haskell reference: lengths around
  every block size, empty inputs, 100 random cases, cross-opening and tamper
  rejection of the AEAD. Passes in the dev VM (2026-12-15). These are tests,
  not proofs: they move no level in this table. Upstream Wycheproof for the
  classical primitives is still not vendored (TODO M36E.4 sub-item).
- The F* gate's own run (`fstar-verify`, 2026-12-15) of the SHA-256 group.
  A first run: `Impl.SHA256.Core`, `.SpecAux`, `.Low` and `.Api` PASS but
  `Spec.SHA256` FAIL (Error 19 at line 714, the round-constant check of
  index 12, "incomplete quantifiers": `assert_norm` on `Seq.index` had been
  decided by Z3, by chance for indices 0–11), then, once the round constants
  were proved, TIMEOUT at its 3600 s bound in the message-schedule lemmas.
  The proofs were repaired with every statement unchanged (round constants
  and zero lemmas per index; the schedule lemmas rebuilt from one-step
  extension lemmas under fuel 0 in place of `--z3rlimit 80000 --fuel 60`;
  `compress_is_foldback_of_rounds` through a helper on abstract states).
  Then, in the gate, alone: `Spec.SHA256` PASS in 179 s, and against it
  the four `Impl.SHA256.*` modules PASS (1207 s); the extraction and
  `./uv check extracted-drift` pass (only the MANIFEST's source hash of
  `Spec.SHA256` changed). `Spec.SHA256KAT`, `Spec.HMAC` and `Spec.HKDF`
  TIMEOUT at 3600 s in earlier runs, partly while a second VM shared the
  host: to be re-run alone; the bound is not raised.
- Independent oracles written for the self-comparisons of audit finding
  M3, compiled into the test suite only (registry role `test-oracle`):
  HACL* Ed25519 against the Haskell Ed25519 (HACL* is the runtime Ed25519
  since M36E.1, whose oracle is Monocypher); PQClean ML-KEM-768
  (202a8f96) against the Haskell ML-KEM-768 (`oracle-mlkem-pqclean`); the
  AES-256 block function against the extracted AES-256-GCM C and FIPS 197
  C.3. Not yet run in the VM: no evidence until they pass.

- The runtime SHA-256 (`UmbraVox.Crypto.Generated.FFI.SHA256`, and
  through it every caller of `sha256_hash`) is UmbraVOX's own: the C that
  KaRaMeL extracts from `Impl.SHA256.Api` (`csrc/extracted/Impl_SHA256_Api.c`,
  adapter `csrc/extracted/sha256.c`, gated by `./uv check extracted-drift`
  and `isa-baseline`).  It replaces HACL*'s `Hacl_Hash_SHA2_hash_256`
  behind `csrc/hacl/bridge_sha256.c` (removed); HACL*'s SHA-256 is kept as
  a test oracle only.  SHA-256 is the second charter primitive with the
  D06-B chain; see the new row *SHA-256 (runtime)* for what is and is not
  established.  HMAC, HKDF and SHA-512 still run on HACL* (HMAC and HKDF with
  HACL*'s own SHA-256).  The Noise handshake hash and the safety numbers
  called the Haskell SHA-256/HMAC/HKDF directly (public data) until a later
  change the same day moved them to the generated bindings (TODO M36D.PROV).
- Every FFI wrapper of the C cryptography passed `ByteString` lengths to
  `uint32_t` with `fromIntegral`, which wraps modulo 2^32 (an input of
  2^32 + k bytes was processed as its first k bytes).  `len32`
  (`UmbraVox.Crypto.FFILength`) refuses such lengths; CryptoGen emits it
  (suite `ffi-length`).

Changes in the revision of 2026-12-14 (UVX-SEC-001 decisions D1, D3, D6;
audit findings M1 and M2 with the defects D7–D9 they exposed), since the
revision of 2026-12-13:

- D3: `UmbraVox.Crypto.MLKEM.mlkemEncaps` rejects an encapsulation key
  that fails the FIPS 203 §7.2 check (length, every coefficient below q);
  it and the generated wrapper return `Maybe`, and PQXDH and `pqEncrypt`
  pass the rejection on.  The ML-KEM-768 the application calls is still
  the Haskell reference behind a C link probe
  (`UmbraVox.Crypto.Generated.FFI.MLKEM768`), not extracted C: audit
  finding M3, closed only by the charter extraction.
- D1: the liboqs ML-DSA deviations are an exact allowlist with a
  mandatory warning; the oracle gate reports `PASS WITH ACCEPTED
  DEVIATIONS`, never `PASS` (`doc/UVX-SEC-001-ORACLE-ASSURANCE.md`).
- D6: the proof-evidence gates fail closed, the Coq build and the
  primality certificate run in the dev VM, and the assumption ledger is
  checked by module and name (30 active `assume val`; see below).
- D7: `UmbraVox.Crypto.Signal.DoubleRatchet` zeroed the receiver's root
  and chain keys in place before a message authenticated, so one forged
  header (an unseen DH key) left the session with all-zero keys; the
  erasure now runs only after GCM succeeds.  Regression tests:
  `double-ratchet` DR-ZERO, `fuzz-connection` [10].
- D8: `mlkemDecaps` raised an exception on a ciphertext shorter than 960
  bytes; a ciphertext that is not 1088 bytes is implicitly rejected
  before decoding.
- D9: the trusted-key loader decoded non-hex text as zero bytes; the
  storage layer has one strict hex decoder
  (`UmbraVox.Storage.Encryption.decodeHexStrict`).
- M1/M2: the negative tests that passed on any exception or on every
  branch name their expected outcome; the assurance levels below are
  unchanged, since these are corrections of the evidence and of defects,
  not new verification.

The revision of 2026-12-13 (M40.87) was preceded by the one committed on
2026-12-12 (M40.86).  Three things changed since then:
the evidence text of *Crypto primitives* and of *Constant-time C* (the
runtime AES-256-GCM is UmbraVOX's own extracted C since M40.87), and a
new row, *AES-256-GCM (runtime)*, with the level Medium and the reasons
it is not High.

- The F* gate discovers 45 modules.  Nine implementation modules of the
  portable AES-256-GCM (T09) are verified and in the gate
  (`Impl.AES256GCM.Sbox`, `.AES`, `.CT`, `.GF128`, `.SpecAux`, `.Buf`,
  `.Low`, `.GCM`, `.Api`).  Since M40.87 that implementation is
  extracted with KaRaMeL (`csrc/extracted/`, gated by
  `./uv check extracted-drift`) and is the runtime AES-256-GCM
  (`UmbraVox.Crypto.Generated.FFI.GCM`); the third-party
  EverCrypt/Vale AES-NI path is removed.  AES-256-GCM is the first of
  the twelve charter primitives with stages 1 to 4 of the chain (verified
  Low*, extraction, tests on the extracted C; stage 5, the outside review,
  and a constant-time proof are open); SHA-256 is the second (`Spec.SHA256`
  and the four `Impl.SHA256.*` modules pass the gate, see its row); the other ten are not extracted.  A complete `./uv verify` run is not green:
  in the last one `Spec.ChaCha20`, `Spec.ChaChaPoly`, `Spec.Ed25519` and
  `Spec.Ed25519Extended` failed.  Since then `Spec.Ed25519` passes the
  gate run alone (2026-12-16: 416 queries, none failed, 280 s); its
  known-answer tests moved to `Spec.Ed25519KAT`, which has not yet been
  run through the gate.  The repairs of 2026-12-16 (the rotation as shifts
  and an or, proved equal to `rotate_right`/`rotate_left`; known-answer
  tests of SHA-512, ChaCha20, Poly1305, HMAC and HKDF moved to `*KAT`
  modules) pass the F* survey, not yet the gate.
  Per-module evidence: `attic/doc/recovery/MVP-IMPLEMENTATION-STATUS.md`.
  (State of 2026-12-13/16, kept as history.  Since 2026-12-24 the gate has 56
  modules and the complete run on commit 45542030 passed all of them.)
- Build reproducibility is not measured for any shipped binary.  The
  builder image is measured **not** byte-reproducible (M40.81: two
  builds of the same source differ in 6.41 percent of their blocks).
  What is pinned is the toolchain closure (`flake.lock`, cabal freeze);
  whether the distributed binaries build to the same hash twice in two
  independently built images is an open measurement.

The development tree (v0.7.0, developer preview) provides the following
assurance levels:

| Domain | Level | Evidence |
|--------|-------|----------|
| Crypto primitives | Medium (High until 2026-12-24: not above the AES-256-GCM and SHA-256 rows below, no constant-time proof, no independent review) | F* specs (58 modules in the gate: 45 specifications and 13 Low* implementation modules; the 56 of 2026-12-24 passed the complete run on commit 45542030, `Spec.PQRatchet`, `Spec.PQRatchetKAT` and the changed `Spec.DoubleRatchet` passed on their own on 2026-12-29, not yet in a complete run; `Spec.VRF` is a structural model, not the product's VRF), Coq proofs (25 files, 671 Qed, 0 Admitted, 9 Axiom/Parameter; comments excluded, 2026-12-24), differential testing against HACL*, Monocypher (X25519), PQClean (ML-KEM-768) and the Haskell references (no fiat-crypto: the `csrc/fiat` code is of unverified origin; per-primitive coverage and gaps: `doc/VERIFIED-C.md` section 3; no libsodium is used) |
| AES-256-GCM (runtime) | Medium | `csrc/extracted/Impl_AES256GCM_Api.c` (sha256 `9af40928…` in `csrc/extracted/MANIFEST.txt`) behind the adapter `aesgcm.c`. Own Low* implementation verified by the F* gate (nine modules; the complete GCM module cold: 510 queries, none failed). The extracted C is tested on the runtime path: NIST SP 800-38D, NIST CAVP (375 encryption and 375 decryption records), negative tests, a three-way differential with the Haskell implementation (M40.87). Not High: constant time of the C is by construction of the Low* code (a reviewed property, not a theorem) and no C-level constant-time gate exists; 25 "not Low*" declarations put krmllib's int32 runtime in the trusted computing base; the extraction, the C compiler and the adapter are not verified; throughput is about 0.10 MB/s in the build VM; no independent review (MVP-11) |
| SHA-256 (runtime) | Medium | `csrc/extracted/Impl_SHA256_Api.c` (sha256 `77bc264a…` in `csrc/extracted/MANIFEST.txt`) behind the adapter `sha256.c`. Own Low* implementation, `Impl.SHA256.Api.sha256` proved equal to `Spec.SHA256.sha256` (four modules, `Impl.SHA256.Core`, `.SpecAux`, `.Low`, `.Api`); checked with the F* gate's flags by a per-module runner (2026-12-15: 15, 43, 194 and 141 queries, none failed), then by the gate itself (`fstar-verify`, 2026-12-15): `Spec.SHA256` PASS (179 s, after proof repairs with unchanged statements) and, against it, the four `Impl.SHA256.*` modules PASS (1207 s); the provisional mark that waited for `Spec.SHA256` is removed. `Spec.SHA256KAT` (F*-evaluated vectors, not part of the proof chain) has not yet passed in the gate. The extracted C is tested on the runtime path: FIPS 180-4 vectors (empty, "abc", 448 and 896 bits, one million "a"), every length 0 to 300 and 200 random lengths up to 70000 against both the Haskell implementation and HACL*, buffer and length-guard tests (`extracted-sha256`). Not High: as for AES-256-GCM, constant time is by construction (no secret-dependent branches or indices in the Low* code, not a theorem); the extraction, the C compiler and the adapter are not verified; no independent review (MVP-11) |
| ML-KEM-768 (runtime) | Low (pending) | mlkem-native portable C (`csrc/mlkem-native/mlkem`, upstream d2cae2be, unmodified, vendor check in `./uv check provenance`) behind the adapter `csrc/mlkem-native/integration/umbravox/mlkem768.c`, FIPS 202 from HACL* SHA-3 (decision T13, 2026-12-15). Upstream CBMC proves memory and type safety; functional correctness is tested, not proved (ledger T13.1). Tests on the runtime path: `vectors-mlkem-kat` (Wycheproof), `vectors-mlkem-acvp` (NIST ACVP c719d09b, 80 ML-KEM-768 vectors) and `oracle-mlkem-pqclean` (runtime = PQClean = Haskell reference, boundary cases), both passing in the dev VM (2026-12-15), with `./uv check isa-baseline` (entry points resolve to mlkem-native) and `generated-drift`. The level stays Low until a clean full `./uv test` on the switch, the T13.1 ledger review and the owner's review (TODO M36E.8). Replaced by our own extraction after the MVP (M36E.BF.15) |
| HACL* primitives (runtime, interim) | Pending (upstream assumption, review open) | Portable HACL* C (`csrc/hacl`, upstream 504c298 plus documented changes, vendor check in `./uv check provenance`) is the MVP runtime of SHA-512, ChaCha20, Poly1305, ChaCha20-Poly1305, Keccak/SHA-3, HMAC, HKDF, X25519 and Ed25519 (owner decision D06-C). HACL*'s F* proofs (functional correctness, memory safety, secret independence) are not re-run here: they are the upstream assumptions T10.1–T10.9 of `test/evidence/formal-proofs/ASSUMPTIONS.md`, recorded with their review open; `./uv check provenance` fails when one is missing. Tests on the runtime path: an independent non-HACL* oracle per primitive (`oracle-symmetric`, `oracle-x25519`, `oracle-ed25519`; Monocypher, PQClean), upstream Wycheproof 032b56ab (`wycheproof-upstream`) and the standard vectors. No level is set until the T10 entry reviews and the owner's review; each is replaced by our own extraction after the MVP (M36E.BF.1–9) |
| Constant-time C | High | Generated by CryptoGen from .spec files, ct_helpers.h branchless ops, quality gate enforced; the extracted AES-256-GCM is kept free of crypto-extension instructions, cpuid probes and recursion by the ISA gate (its constant-time property: see the row above) |
| Key management | Medium (High until 2026-12-24) | SecureBytes (M15.3): pinned, zeroed on finalize, mlock best effort (a failure is ignored, M40.17) for the SecureBytes-typed key fields of X3DH, Double Ratchet, Sender Keys, the CSPRNG and the store passphrases; not every secret (other key material is `ByteString`, and copies on the GC heap are not zeroed) |
| Protocol (X3DH/DR) | Medium | F* specs that are models with no mechanical link to the Haskell; none of the 30 active assume vals (ledger `test/evidence/formal-proofs/ASSUMPTIONS.md`) is in a protocol module, and the security properties removed by L22-11 are not proved; cross-referenced with RFCs. The prekey-signature labels (P7, 2026-12-18) are in the Haskell only: `Spec.X3DH` and `Spec.PQXDH` state the signature over the prekey alone (open) |
| Network security | Medium | VM isolation, network policy filtering, rate limiting, peer validation |
| Storage encryption | Medium | AES-256-GCM (the extracted implementation since M40.87) with HKDF-derived keys, per-install salt, parameterized SQL |
| Build reproducibility | Unmeasured | Toolchain closure pinned (`flake.lock`, cabal freeze); builder image measured not byte-reproducible (M40.81); binary reproducibility not yet tested |
| Test coverage | Medium | 100+ test suites, security audit suite (6 categories), Go test coverage (7 packages) |

## Assume Val Status

The F* sources hold 30 `assume val` (2026-12-24), all active entries of
the ledger `test/evidence/formal-proofs/ASSUMPTIONS.md`: 12 in
`Spec.Ed25519`, 9 in `Spec.MLKEM768` (MK-001..MK-009), 6 in
`Spec.SHA256.Refinement`, 3 in `Spec.X25519`.  Entries formerly counted as
discharged through Coq, where the Coq theorem backs only part of the
statement, are active again.  There is no in-body `assume` (MK-B1 and MK-B2
were removed under L22-11).  Coq holds 9 declared axioms and parameters
(listed in the ledger) and no `Admitted`.  `check-assumption-ledger.sh` and
`check-proof-hygiene.sh`, run by `./uv evidence --fast`, fail on any
undeclared one.

## Quality Gates

All enforced via `./uv check`:
- Lint (tabs, line length, trailing newlines)
- Format
- License headers
- Cyclomatic complexity (max 8; red by record: known functions over the limit are listed in `attic/doc/recovery/MVP-IMPLEMENTATION-STATUS.md`)
- Generated file headers (CryptoGen marker)
- ISA baseline (SSE4.2 everywhere, AVX2 only in the three runtime-gated translation units; since M40.87 also decision T09: AES-256-GCM is the extracted portable C, and no built object or linked executable holds the removed AES-NI implementation)
- Extracted drift (since M40.87: the committed C in `csrc/extracted/` equals a fresh KaRaMeL extraction)
- Assurance matrix freshness
- Pre-release checks (10 gates)
