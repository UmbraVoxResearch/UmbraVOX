<!-- SPDX-License-Identifier: Apache-2.0 -->
# ML-KEM-768 for the MVP: third-party candidates (T13 evaluation)

**Decision (owner, 2026-12-15): mlkem-native for the MVP** (T13 in
`OWNER-DECISIONS.md`, against the agent recommendation below; our own
extraction replaces it after the MVP).

Prepared 2026-12-15 at the owner's request ("Evaluate, then decide. But in
the end I want to use our own after MVP"). Decision record: T13 in
`OWNER-DECISIONS.md`. Whatever is chosen for the MVP, ML-KEM-768 runs our own
extraction after it (M36B.12; under the D06-C rules, at parity).

## Why the question arises

ML-KEM-768 is the longest item before the MVP (our own five-stage chain,
estimated 15 to 30 working days). Its runtime today is the variable-time
Haskell reference (`UmbraVox.Crypto.MLKEM`), which is never production code.
D06-C lets verified third-party C run a primitive for the MVP when it meets
the bar HACL* meets: functional correctness and memory safety proved,
secret independence established, a portable variant without AVX or cpuid
dispatch (T09), and an independent oracle on the runtime path.

## Criteria

1. What is proved of the exact code we would link (portable C, x86-64, no
   assembly, no AVX).
2. Portable variant without dispatch (T09).
3. The FIPS 203 encapsulation-key check (D3).
4. Licence.
5. An independent oracle that is not the same code.
6. Soundness record of the proofs.

## Candidate 1: mlkem-native (PQ Code Package)

Already in the tree, inside the vendored liboqs:
`contrib/oracles/src/liboqs/src/kem/ml_kem/mlkem-native_ml-kem-768_ref`,
upstream commit `d2cae2be522a67bfae26100fdb520576f1b2ef90`
(`docs/algorithms/kem/ml_kem.yml`); it is what `./uv check
oracle-assurance` runs the Wycheproof ML-KEM vectors against.

1. **Proved of the portable C: memory safety, type safety and absence of
   undefined behaviour (CBMC), not functional correctness.** Upstream's own
   SOUNDNESS.md: the C-level proofs do not establish functional correctness,
   which is validated by tests (KAT, ACVP, Wycheproof, unit tests). Its
   HOL-Light proofs of functional correctness, memory safety and
   secret-independent timing cover the AArch64 and x86-64 **assembly**
   backends, which T09 excludes (they need AVX2 on x86-64). Secret
   independence of the C is by design and tested with valgrind, not proved.
   CBMC proofs run on 64-bit targets only; loop termination of rejection
   sampling is excluded.
2. Portable: yes, the `_ref` variant is C90 without assembly.
3. D3: yes, `mlk_kem_check_pk` implements the FIPS 203 section 7.2 modulus
   check (`mlkem/src/kem.c`, line 306 of the vendored copy).
4. Licence: Apache-2.0 OR ISC OR MIT.
5. Oracle: PQClean ml-kem-768/clean (in the test suite since 5174402e) and
   the Haskell reference. Both PQClean and mlkem-native descend from the
   pq-crystals reference implementation, so their independence is partial:
   a shared misreading of FIPS 203 inherited from that reference would not
   be caught by comparing them; the Haskell reference, written from the
   standard, is the independent leg.
6. No soundness incident found for its proofs.

**Below the HACL* bar:** the portable C we could use has no functional
correctness proof and no constant-time proof.

## Candidate 2: libcrux-ml-kem (Cryspen)

Not in the tree. Rust, verified with hax and F*; C produced from the Rust
by Eurydice and KaRaMeL. OpenSSH vendors the generated portable header
(`mlkem768.sh` pins a libcrux revision; `libcrux_mlkem768_portable.h`).

1. **Claimed: panic freedom, functional correctness against Cryspen's own
   F* specification, and secret independence (portable code on the
   `libcrux-secrets` integer types), for the portable and AVX2 Rust code.**
   The C we would link is a further translation (Eurydice) outside the
   proofs. Its documentation states that compiled executables are not
   verified to be side-channel resistant.
2. Portable: yes, a portable C variant exists (the one OpenSSH uses).
3. D3: to be confirmed in the pinned revision before any decision.
4. Licence: Apache-2.0 (to be confirmed for the generated C at the pin).
5. Oracle: PQClean and the Haskell reference, both independent of it.
6. **Soundness record: errors in the verified ML-KEM specification and
   proofs were published in 2026.** IACR ePrint 2026/192 ("Verification
   Theatre: False Assurance in Formally Verified Cryptographic Libraries")
   reports a wrong decompression constant, a missing inverse NTT in the
   encryption specification and a false serialization lemma, and an
   implementation module whose proof was admitted (so the mismatch was
   never checked). The reports say the bugs were fixed; whether and how
   they were disclosed is disputed, and which revisions contain the fixes
   must be established before any use.

**Below the HACL* bar for now:** stronger claims than mlkem-native, but its
specification was shown wrong this year, and the C sits behind a second,
unverified translation.

## Comparison with the options already decided

| | Our own extraction (D06-C now) | mlkem-native `_ref` | libcrux portable C |
|---|---|---|---|
| Functional correctness proved | yes (target; F* gate) | no (tests) | claimed; spec errors found 2026 |
| Memory safety proved | yes (target) | yes (CBMC) | claimed (Rust, before Eurydice) |
| Constant time proved | no (M36D.CT) | no (valgrind tests) | claimed for Rust, not for executables |
| Portable, no dispatch | yes | yes | yes |
| D3 key check | yes (carried, D3) | yes | to confirm |
| In the tree | Haskell spec, F* spec stubs | yes (via liboqs) | no |
| Time to an MVP runtime | 15 to 30 working days | days (vendoring, FFI, oracle, gates) | days, plus the soundness review |

## Assessment

Neither candidate meets the bar on which D06-C admits HACL*: for the
portable C we may link, mlkem-native proves memory safety but not
correctness, and libcrux's correctness proof rests on a specification
found wrong this year, reached through an unverified Rust-to-C step.
Taking one would save weeks before the MVP by accepting a weaker assurance
category for ML-KEM than for every other primitive, and would be recorded
as such (assumption ledger, threat model A25, assurance matrix).

Agent recommendation: keep ML-KEM-768 our own extraction before the MVP,
as D06-C states. If a third-party runtime is wanted for the MVP anyway,
mlkem-native `_ref` is the better of the two: smaller trust base (plain C,
no Rust toolchain or Eurydice), already exercised by the oracle gate, D3
check present, no soundness incident; with its correctness resting on tests
and on the PQClean and Haskell oracles, and recorded as an assumption.
Either way, after the MVP ML-KEM-768 runs our own extraction (owner
direction).

## Sources

- mlkem-native README and SOUNDNESS.md:
  https://github.com/pq-code-package/mlkem-native ,
  https://github.com/pq-code-package/mlkem-native/blob/main/SOUNDNESS.md
- mlkem-native v1 release note:
  https://pqca.org/blog/2025/first-stable-release-of-mlkem-native-v1-under-pq-code-package-project/
- libcrux-ml-kem: https://github.com/cryspen/libcrux/tree/main/libcrux-ml-kem ,
  https://cryspen.com/post/ml-kem-verification/
- OpenSSH libcrux import script:
  https://github.com/openssh/openssh-portable/blob/master/mlkem768.sh
- IACR ePrint 2026/192: https://eprint.iacr.org/2026/192
- Symbolic Software, 2026-02-12:
  https://www.symbolic.software/blog/2026-02-12-ce-labs-response/
- Cryspen, "The strengths and limits of formal verification":
  https://cryspen.com/post/strengths-and-limitations/

Read from web search results on 2026-12-15; claims marked "to confirm" are
checked against the pinned revision before any decision relies on them.
