# Verified C Integration Strategy

> **Status:** Current as of 2026-12-15 (runtime map, oracle coverage, constant-time and linkage gaps read from the source tree). Owner-approved recovery scope/release sequencing in SECURE-MVP.md and recovery/OWNER-DECISIONS.md takes precedence. D06-B requires full extraction before production MVP; no interim production provider. DHT and groups required, continued charter after MVP. Verify current status from candidate evidence.

## 1. Overview

UmbraVOX C code comes from multiple sources with distinct trust properties.
The architecture distinguishes **interim production** (what runs today), **MVP
production** under owner decision D06-C (2026-12-15: our extracted C for
AES-256-GCM and SHA-256 (VRF and scrypt after the MVP, T14/T15); mlkem-native's portable C for ML-KEM-768,
T13, memory safety proved and correctness tested; HACL*'s portable `Hacl_*` C
for the other primitives; each third-party one with an independent oracle), **target
production** (our own extracted C for all twelve, the backfill after the MVP,
TODO M36E.BF, each replacing HACL* only at parity), and **differential
oracles** (never production; used for cross-checking).

### Current architecture (2026-12-15)

What actually runs for each of the twelve charter primitives, read from the
foreign imports of `src/UmbraVox/Crypto/Generated/FFI/*.hs` and the library's
`c-sources` in `UmbraVox.cabal`:

| Primitive | Runtime code | Assurance of that code |
|---|---|---|
| SHA-256 | **ours**: `csrc/extracted/Impl_SHA256_Api.c` (adapter `sha256.c`) for `sha256_hash`; also HACL*'s inside HMAC/HKDF (the Noise handshake hash and the safety numbers called the Haskell reference until 2026-12-15) | ours: Low* proved equal to `Spec.SHA256` by the F* gate; extracted by KaRaMeL; not reviewed |
| AES-256-GCM | **ours**: `csrc/extracted/Impl_AES256GCM_Api.c` (adapter `aesgcm.c`) | Low* proved against the spec (nine modules); extracted; not reviewed |
| SHA-512 | HACL* `Hacl_Hash_SHA2.c` via `csrc/hacl/bridge_sha512.c` | third-party verified C, interim |
| ChaCha20, Poly1305, ChaCha20-Poly1305 | HACL* portable C (`Hacl_Chacha20.c`, `Hacl_MAC_Poly1305.c`, `Hacl_AEAD_Chacha20Poly1305.c`; no EverCrypt dispatch, no SIMD units since M36E.3) via `csrc/hacl/bridge_*.c` | third-party verified C, interim |
| Keccak / SHA-3 | HACL* `Hacl_Hash_SHA3.c` via `bridge_keccak.c` | third-party verified C, interim |
| HMAC, HKDF | HACL* `Hacl_HMAC.c`, `Hacl_HKDF.c` (with HACL*'s own SHA-2) | third-party verified C, interim |
| X25519 | HACL* portable `Hacl_Curve25519_51.c` via `csrc/hacl/bridge_x25519.c` (M36E.2, 2026-12-15) | third-party verified C, interim (ledger T10.8) |
| ML-KEM-768 | mlkem-native's portable C (`csrc/mlkem-native/mlkem`, upstream d2cae2be, unmodified) via the adapter `csrc/mlkem-native/integration/umbravox/mlkem768.c`, FIPS 202 from HACL* `Hacl_Hash_SHA3.c` (decision T13, 2026-12-15) | third-party C, MVP runtime: memory safety proved upstream (CBMC), functional correctness tested here, not proved; the switch's VM build and test run is pending (TODO M36E.8) |
| Ed25519 | HACL* portable `Hacl_Ed25519.c` via `csrc/hacl/bridge_ed25519.c`, which adds the small-order refusal of A and R (M23.4.1) (M36E.1, 2026-12-15; the Haskell reference until then) | third-party verified C, interim (ledger T10.9) |
| VRF | the **Haskell reference** (`UmbraVox.Crypto.VRF`, over the Haskell Ed25519 group code); the C behind its FFI module is only a link probe | not constant-time (GHC); unreachable from the MVP executables (T14, `./uv check mvp-reachability`) |

- **HACL*** (`csrc/hacl/`): interim runtime code for the rows above.
  Verified C from Low* via KaRaMeL by the HACL* team (functional correctness,
  memory safety, secret independence).  Moves to `contrib/hacl-oracle/` as a
  differential oracle primitive by primitive (TODO M36D).
- **`csrc/fiat/`**: genuine fiat-crypto since M36E.2a (owner decision
  2026-12-15): `curve25519_64.c` is upstream's file at tag v0.1.6 (commit
  9d068246), byte for byte, pinned in `csrc/fiat/SHA256SUMS` and checked by
  `./uv check provenance`; the field code of the test oracle
  `csrc/oracle/ladder_x25519.c` only. History: the file it replaced was not
  fiat-crypto (found 2026-12-15, M36E.2). `fiat_25519_64.c`
  was labelled fiat-crypto v0.0.9 output but its functions are named
  `fiat_25519_mul`/`square` where upstream's are `carry_mul`/`carry_square`, it
  has a hand-written `mul64` helper and a hand fix of its carry propagation
  (29a6af86), and no checksum or upstream copy was ever recorded; registry
  origin `unverified`. It was the field code of the runtime X25519 until
  M36E.2, which this table and the docs called "third-party verified field
  code": that claim was false. From M36E.1 it was compiled only into the test
  binary, under the ladder oracle; M36E.2a removed it.
  M36E.1 removed `bridge_ed25519.c`, a cswap Ed25519 ladder over it that
  nothing called (the Ed25519 binding computed in Haskell; the CVE-1
  regression test read that file and passed), and the unused `ffi_bridge.h`.
- **CryptoGen** (`csrc/generated/`): our generator's output from
  `app/codegen/Specs/*.spec`.  Eleven of its C files are compiled (twelve until
  T13 took `mlkem768.c` out), but only as
  link-probe stubs; no CryptoGen C computes anything at runtime.  The
  generated C of SHA-256, SHA-512, ChaCha20, Poly1305, Keccak, HMAC and HKDF is
  compiled nowhere today; the charter makes it the middle leg of the
  three-way differential (TODO M36D.PROV).
- **Haskell reference** (`src/UmbraVox/Crypto/*.hs`): hand-written, not
  constant-time.  A test oracle for the primitives above that run C, and the
  runtime code of the VRF (with the Haskell Ed25519 group code and SHA-512
  inside it), which no MVP executable reaches (T14).  It was Ed25519's runtime
  code until M36E.1; `./uv check mvp-reachability` now fails if a shipped
  executable imports the Ed25519, X25519, SHA-256, HMAC, HKDF or ML-KEM
  reference (Keccak and SHA-512 are reached only through those).  Until 2026-12-15 it
  was also called directly at runtime for public data (SHA-256 in the Noise
  handshake hash, HMAC/HKDF-SHA-256 in the safety numbers); those callers now
  use the generated bindings (TODO M36D.PROV).

### Target architecture (post-M36B)

- **`csrc/extracted/`** — OUR production C, KaRaMeL-extracted from UmbraVOX's
  own F* Low* code, proved functionally correct against our F* specifications.
  Not proved: constant time (our Low* uses plain machine integers, not
  secret integers; secret independence is by construction and review), the
  extraction, the C compiler and the adapters.  This is the long-term
  production code path; SHA-256 and AES-256-GCM are on it.

- **`contrib/hacl-oracle/`** — HACL* moves here as a differential oracle once
  `csrc/extracted/` covers its primitives.

- **`contrib/fiat-oracle/`** — fiat-crypto moves here as a differential oracle
  once `csrc/extracted/` covers field arithmetic.

- **`csrc/generated/`** — CryptoGen differential oracle (the charter's
  three-way differential: extracted C = CryptoGen C = HACL*/fiat oracle).

```
Current (2026-12-15):
  csrc/extracted/  → production for SHA-256 and AES-256-GCM (ours)
  csrc/hacl/       → production until our own extraction reaches parity after the MVP
                     (D06-C; HACL* verified by the HACL* team; portable Hacl_* only:
                     M36E.3 removed EverCrypt and the SIMD/AVX2 units)
  csrc/fiat/       → no runtime code since M36E.2 (X25519 is HACL* Hacl_Curve25519_51);
                     field code of unverified origin, compiled only into the test binary
                     (oracle csrc/oracle/ladder_x25519.c) since M36E.1
  csrc/mlkem-native/ → MVP production for ML-KEM-768 (T13), then an oracle only (M36E.BF.15)
  Haskell reference → production for the VRF only (not constant-time; unreachable in the MVP);
                     oracle for Ed25519 (since M36E.1), X25519 and ML-KEM
  csrc/generated/  → link-probe stubs; SHA-2 etc. oracle C compiled nowhere yet

Target (post-M36B):
  csrc/extracted/      → OUR production (KaRaMeL-extracted from our F* Low* specs)
  contrib/hacl-oracle/ → HACL* differential oracle
  contrib/fiat-oracle/ → fiat-crypto differential oracle
  csrc/generated/      → CryptoGen differential oracle
```

---

## 2. Trust Hierarchy

```
Coq proofs (test/evidence/formal-proofs/coq/)
    |
    | algebraic correctness: field laws, group law, scalar mult,
    |   primality of 2^255-19, DLEQ for VRF
    v
fiat-crypto  ──────────────────────────────────────────────────►  verified field arithmetic C
    (GF(2^255-19): mul, square, add, sub, serialize)                Ed25519 base field, X25519
    Coq proof → extracted C (no runtime F*/Coq dependency)          (INTERIM production)

F* specs (test/evidence/formal-proofs/fstar/)
    |
    | functional correctness + memory safety + constant-time,
    |   proved via refinement lemmas, discharged by Z3
    v
HACL* (Low* → KaRaMeL → C)  ────────────────────────────────►  verified hash/AEAD C
    SHA-256, SHA-512, ChaCha20, Poly1305, Keccak/SHA-3,             (INTERIM production)
    HMAC, HKDF

UmbraVOX F* Low* implementations (M36B; SHA-256 and AES-256-GCM done)
    |
    | functional correctness + memory safety proved in-tree by the F* gate;
    | constant time NOT proved (plain machine integers; TODO M36D.CT);
    | extracted via KaRaMeL
    v
csrc/extracted/  ────────────────────────────────────────────►  production C
    (our own verified C, replaces HACL* and fiat-crypto             (SHA-256, AES-256-GCM)
     primitive-by-primitive)

NIST / RFC standards
    |
    | manual encoding (two independent paths)
    |
    +──► .spec files (app/codegen/Specs/)
    |        |
    |        | CryptoGen.hs (mechanical, deterministic)
    |        v
    |    csrc/generated/*.c  ──────────────────────────────────►  differential oracle (charter);
    |        |                                                         primitives' C compiled nowhere
    |        |                                                         yet (TODO M36D.PROV)
    +──► F* specs            differential testing, charter target (3-way):
             |                   extracted C = CryptoGen C = HACL*/fiat oracle,
             | ./uv verify        plus the Haskell reference; current state: section 3
             v
         proofs of the Low* implementations against these specs
```

---

## 3. Oracle Coverage by Primitive

Charter requirement (`PROJECT-CHARTER.md`, "Three-Way Differential Testing"),
for every primitive: our extracted C = CryptoGen oracle C = third-party oracle
(HACL*, fiat-crypto, PQClean/pq-crystals), byte for byte, plus the Haskell
reference.  "Independent" below means a different implementation, not the same
code reached through another module.  State of 2026-12-15, read from the test
sources; every gap is an open TODO item (M36D.PROV, M36D.ORACLE):

| Primitive | Runtime | Independent comparisons that exist | Missing for the charter |
|-----------|---------|-----------------------------------|-------------------------|
| SHA-256 | extracted C | Haskell ref + HACL* (`extracted-sha256`), FIPS 180-4 vectors | CryptoGen C (compiled nowhere) |
| SHA-512 | HACL* | Monocypher `crypto_sha512` and PQClean `sha512` (`oracle-symmetric`), Haskell ref (`HaclVsCryptogen`) | extracted C, CryptoGen C |
| ChaCha20 | HACL* | Monocypher `crypto_chacha20_ietf` (`oracle-symmetric`), Haskell ref | extracted C, CryptoGen C |
| Poly1305 | HACL* | Monocypher `crypto_poly1305` (`oracle-symmetric`, also the AEAD against `crypto_aead_*`); the AEAD on upstream Wycheproof 032b56ab, 325 vectors (`wycheproof-upstream`); Haskell ref | extracted C, CryptoGen C |
| Keccak / SHA-3 | HACL* | PQClean `fips202.c` (`oracle-symmetric`), Haskell ref | extracted C, CryptoGen C |
| HMAC | HACL* | Monocypher `crypto_sha512_hmac`; HMAC-SHA-256 composed over PQClean `sha256` (`oracle-symmetric`); upstream Wycheproof 032b56ab, 2 x 174 vectors (`wycheproof-upstream`); Haskell ref, RFC 4231 vectors | extracted C, CryptoGen C |
| HKDF | HACL* | Monocypher `crypto_sha512_hkdf`; HKDF-SHA-256 composed over PQClean `sha256` (`oracle-symmetric`); upstream Wycheproof 032b56ab, 86 + 83 vectors (`wycheproof-upstream`); Haskell ref, RFC 5869 vectors | extracted C, CryptoGen C |
| X25519 | HACL* `Hacl_Curve25519_51` (M36E.2) | Monocypher `crypto_x25519` (077a010, compiled into the test suite only; third-party, no code shared with HACL*), the former runtime ladder `csrc/oracle/ladder_x25519.c` and the Haskell reference: `oracle-x25519` compares all four on RFC 7748 5.2/6.1 vectors, the 1- and 1000-iteration values, 300 random and 96 edge inputs, the low-order points and the base-point entry points; upstream Wycheproof 032b56ab, 518 vectors (`wycheproof-upstream`) | extracted C, CryptoGen C |
| Ed25519 | HACL* `Hacl_Ed25519` + the small-order refusal (M36E.1) | Monocypher `crypto_ed25519` (077a010, `src/optional`, compiled into the test suite only; third-party, no code shared with HACL*) and the Haskell reference: `oracle-ed25519` compares all three on RFC 8032 7.1 TEST 1-3 and 200 random seeds and messages (keys, signatures, verdicts, a flipped signature and message bit), S + L and S = L, and checks UmbraVOX's rules on the runtime and the reference (small-order A and R, the identity-key forgery that raw `Hacl_Ed25519_verify` accepts, x = 0 with the sign bit, y >= p); `wycheproof` runs its local Wycheproof-format EdDSA file (four RFC 8032 cases, not upstream Wycheproof, which is not vendored for Ed25519) on the runtime binding and on the reference; `differential-fiat-vs-cryptogen` compares the Haskell reference with `Hacl_Ed25519` (now the runtime code); upstream Wycheproof 032b56ab, 150 vectors (`wycheproof-upstream`) | extracted C, CryptoGen C |
| AES-256-GCM | extracted C | Haskell ref, NIST SP 800-38D + CAVP, a local Wycheproof-format file, upstream Wycheproof 032b56ab (66 AES-256/96-bit-IV vectors run, 39 other IV lengths refused: `wycheproof-upstream`) | CryptoGen C |
| ML-KEM-768 | mlkem-native (T13) | PQClean `ml-kem-768/clean` (202a8f96), compiled into the test suite only, and the Haskell reference: `oracle-mlkem-pqclean` compares runtime = PQClean = reference byte for byte (KeyGen, Encaps, Decaps from the same seeds, implicit rejection on a flipped bit and on a random ciphertext; fixed seeds and 100 random seed sets) and checks the runtime's boundary (wrong lengths, hash check, modulus check); `vectors-mlkem-kat` runs the Wycheproof corpus on the runtime binding and on the reference; pq-crystals traces (the trace files are missing: `differential-oracle` is red, M13); NIST ACVP c719d09b, 80 ML-KEM-768 vectors on runtime and reference (`vectors-mlkem-acvp`) | extracted C, CryptoGen C, working traces |
| VRF (ECVRF) | Haskell ref | RFC 9381 vectors only | extracted C, CryptoGen C, an independent implementation |

The AES-256 block-cipher "reference vs codegen" cross tests
(`Differential/Primitives.hs` `testAES256FFICross`, `Differential.hs`) compare
`FFI.AES256` with `UmbraVox.Crypto.AES`, which it calls (a self-comparison).
Since 2026-12-15 both also check the FIPS 197 C.3 ciphertext and compare the
Haskell block function with the extracted AES-256-GCM C: with a 96-bit IV, the
GCM ciphertext of a zero block is E_K(IV || 00000002), which the Haskell
function must reproduce and decrypt (3 fixed and 200 random keys and IVs).

---

## 4. Constant-Time Guarantees

| Source | CT guarantee | Mechanism |
|--------|-------------|-----------|
| fiat-crypto | By construction | Coq proof rules out data-dependent branches and variable-time memory access patterns in the field arithmetic |
| HACL* | By construction | Low* secret integer types encode CT as a type-level invariant; KaRaMeL preserves it on extraction; verified by the F* checker |
| Our extracted C | **Not proved** | Our Low* code uses plain machine integers (`FStar.UInt8/32/64`), not secret integers, so the F* gate proves functional correctness and memory safety but not secret independence.  The code is written without secret-dependent branches or indices, and the ISA gate excludes crypto-extension instructions, cpuid and recursion; that is construction and review, not a proof (TODO M36D.CT: secret integer types or a C-level constant-time check) |
| CryptoGen | By discipline | `csrc/ct_helpers.h` branchless helpers, `csrc/constant_time.c`; the codegen gate (`./uv check`) rejects data-dependent branches in generated files.  No CryptoGen C computes at runtime today |
| mlkem-native | Upstream, by design and tooling | Written without secret-dependent branches or indices; upstream checks this with its own constant-time tests (valgrind-style). Not proved, and not re-checked here |
| Haskell reference | **None** | Not constant-time (GHC).  It is the runtime code for the VRF (unreachable in the MVP) and the AES-256 block function: no constant-time claim holds for those.  Ed25519 left it in M36E.1 |

---

## 5. Bridge Integration

Every C implementation is reached through a thin adapter with the ABI that
the CryptoGen-generated FFI module imports (`<prim>_hash`, `<prim>_link_probe`,
...):

- **Extracted C**: `csrc/extracted/sha256.c` (`sha256_hash` over
  `Impl_SHA256_Api_sha256`) and `csrc/extracted/aesgcm.c` (over
  `Impl_AES256GCM_Api`).  The adapters are hand-written; the extracted files
  are generated (`scripts/fstar-extract.sh`, `./uv check extracted-drift`).
- **HACL***: `csrc/hacl/bridge_{sha512,chacha20,chacha20poly1305,poly1305,keccak,hmac,hkdf}.c`,
  `csrc/hacl/bridge_x25519.c` (`umbravox_x25519`, `umbravox_x25519_base`)
  over `Hacl_Curve25519_51` (M36E.2; the ladder over `csrc/fiat` before it),
  and `csrc/hacl/bridge_ed25519.c` (`umbravox_ed25519_{public_key,sign,verify}`)
  over `Hacl_Ed25519`, refusing the small-order encodings of A and R before
  HACL*'s RFC 8032 verification (M36E.1; the Haskell reference before it).
- **mlkem-native**: `csrc/mlkem-native/integration/umbravox/mlkem768.c`
  (`umbravox_mlkem768_{keypair,enc,dec}`, `mlkem768_link_probe`) over the
  deterministic `UMBRAVOX_MLKEM768_*_derand`/`dec` entry points.
- **Link-probe stubs**: eleven `csrc/generated/*.c` files are compiled only for
  their `<name>_link_probe` (`generated/mlkem768.c` is no longer compiled, T13);
  the FFI modules of AES-256 (block), VRF, the PQ wrapper and the
  protocol codecs compute in Haskell (Ed25519 until M36E.1).

---

## 6. Production Linkage Gaps (2026-12-15)

1. The VRF and the AES-256 block function run the Haskell reference
   behind a link probe (not constant-time).  Closed by M36B.11 and M36B.12
   (VRF unreachable in the MVP, T14).  Ed25519 ran it too until M36E.1
   (2026-12-15), which moved it to `Hacl_Ed25519`; M36B.9 replaces that with
   our own extraction after the MVP.  ML-KEM-768
   (audit finding M3) moved to mlkem-native under T13; that closes M3 once
   the VM build and the suites above pass on it (TODO M36E.8).
2. Two SHA-256 implementations run: direct `sha256_hash` callers (since
   2026-12-15 also the Noise handshake hash, which called the Haskell
   reference before) use the extracted C, and HMAC and HKDF (also in the
   safety numbers, which called the Haskell HMAC/HKDF before) use HACL*'s
   internal SHA-256.  Closed by M36B.6/M36B.7.
3. SHA-512, ChaCha20, Poly1305, Keccak, HMAC, HKDF, X25519 and Ed25519 run
   third-party HACL* C (X25519 since M36E.2; before it, field code of
   unverified origin labelled fiat-crypto; Ed25519 since M36E.1; before it,
   the Haskell reference). Under D06-C (2026-12-15) portable HACL* is their
   MVP runtime, and it still lacks what D06-C requires of it: the
   independent non-HACL* oracle suites are in place for all nine
   (`oracle-x25519`, `oracle-ed25519`, `oracle-symmetric`) and
   `./uv check provenance` requires them (M36E.4); upstream Wycheproof for
   them is not vendored (TODO); the T10 ledger entries (M36E.5) are
   recorded with their review open, and EverCrypt is out of
   ChaCha20-Poly1305 (M36E.3). Our own extraction
   of each replaces it after the MVP at parity (M36E.BF).
4. The charter's Stage 5 (independent expert review) precedes the `c-sources`
   switch; SHA-256 and AES-256-GCM were switched before it (MVP-11, owner).

---

## 7. Assurance Grade by Primitive

| Primitive | Current grade | Current limiter | Target grade (post-M36B) |
|-----------|--------------|-----------------|--------------------------|
| SHA-256 | ASSURANCE_PENDING | Own verified C, extracted and linked 2026-12-15; F* gate passed on `Impl.SHA256.*`; no CT proof; expert review open; CryptoGen leg missing | Formally verified extracted C, reviewed |
| SHA-512 | INTERIM | Third-party HACL* C; not extracted | Formally verified extracted C |
| ChaCha20 | INTERIM | Same as SHA-512 | Formally verified extracted C |
| Poly1305 | INTERIM | Same as SHA-512 | Formally verified extracted C |
| Keccak / SHA-3 | INTERIM | Same as SHA-512 | Formally verified extracted C |
| HMAC | INTERIM | Same as SHA-512 | Formally verified extracted C |
| HKDF | INTERIM | Same as SHA-512 | Formally verified extracted C |
| X25519 | INTERIM | Third-party HACL* `Hacl_Curve25519_51` (M36E.2); not extracted | Formally verified extracted C |
| Ed25519 | INTERIM | Third-party HACL* `Hacl_Ed25519` with our small-order refusal (M36E.1); not extracted | Formally verified extracted C |
| AES-256-GCM | ASSURANCE_PENDING | Own verified C, extracted and linked since M40.87; no CT proof; expert review open | Formally verified extracted C, reviewed |
| ML-KEM-768 | ASSURANCE_PENDING | mlkem-native portable C at runtime (T13; memory safety proved upstream, correctness tested; VM run pending); trace oracle red (M13) | Formally verified extracted C (M36E.BF.15) |
| VRF (ECVRF) | ASSURANCE_PENDING | Haskell reference at runtime; RFC vectors only | Formally verified extracted C |
| Protocol codecs | BEST_EFFORT | Protocol-specific; no upstream verified counterpart | Differential testing against Haskell |

---

## 8. Formal Proof Coverage

The Coq proofs in `test/evidence/formal-proofs/coq/` (25 files: 670 `Qed`,
0 `Admitted`, 9 `Axiom`/`Parameter` declarations recorded in the assumption
ledger; counted with comments excluded, 2026-12-15) verify algebraic
properties of the curve operations, the primality of 2^255 - 19 and the VRF
DLEQ.  fiat-crypto's Coq proofs apply to `csrc/fiat/curve25519_64.c` (genuine
v0.1.6 since M36E.2a), which only the X25519 test oracle uses; they apply to
no runtime code (see `csrc/fiat/` in section 1).

The F* gate (`./uv verify`) covers 56 modules in
`test/evidence/formal-proofs/fstar/`: the specifications, and the verified
Low* implementations of AES-256-GCM (nine modules) and SHA-256 (four), which
are the sources of `csrc/extracted/`.  The full gate run is not green
(in the last full run `Spec.ChaCha20`, `Spec.ChaChaPoly`, `Spec.Ed25519` and
`Spec.Ed25519Extended` failed; `Spec.Ed25519` and `Spec.StealthAddress` pass
run alone since 2026-12-16; the repairs of that day to the other modules
pass the F* survey, a diagnostic, not the gate, and the known-answer tests
split into `*KAT` modules that day have not yet been run through the gate).

---

## 9. Current State vs. Target State Summary

| Component | Current state | Target state |
|-----------|--------------|--------------|
| `csrc/extracted/` | SHA-256 and AES-256-GCM (runtime) | All twelve charter primitives (D11) |
| `csrc/hacl/` | Interim runtime for SHA-512, ChaCha20, Poly1305, Keccak, HMAC, HKDF, X25519, Ed25519; SHA-256 oracle in tests | Differential oracle in `contrib/hacl-oracle/`, test-suite only |
| `csrc/fiat/` | Genuine fiat-crypto v0.1.6 field code (M36E.2a), pinned; under the X25519 ladder oracle in the test binary only | Unchanged: an oracle |
| `csrc/generated/` | Link-probe stubs; the primitives' C is compiled nowhere | Compiled CryptoGen oracle in the three-way differential |
| FFI modules | Call extracted C, HACL*, mlkem-native (ML-KEM) or the Haskell reference (VRF, AES block) | Call extracted C for all twelve |
| Differential testing | 3 implementations for SHA-256; runtime + Monocypher + Haskell for X25519 and Ed25519; runtime + PQClean + Haskell for ML-KEM-768; 2 for the rest | 3-way + Haskell for every primitive |

Vendoring instructions are in `csrc/hacl/VENDORING.md` and
`csrc/fiat/VENDORING.md`.
