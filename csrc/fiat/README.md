# csrc/fiat — field code of UNVERIFIED origin (labelled fiat-crypto; not its output)

## Status (2026-12-15, M36E.2)

**Finding.** `fiat_25519_64.c` is labelled fiat-crypto v0.0.9 output (its header
quotes a generator command line for `carry_mul carry_square ...`), but it is not
that output: its functions are named `fiat_25519_mul` and `fiat_25519_square`
where fiat-crypto's are `fiat_25519_carry_mul` and `fiat_25519_carry_square`; it
has a hand-written `mul64` helper; its carry propagation was fixed by hand in
29a6af86 ("fix(crypto): correct fiat_25519 carry propagation"); `fiat_25519_64.h`
introduces itself as "STUB — replace with vendored fiat-crypto distribution";
and no checksum file or upstream copy was ever recorded (the `SHA256SUMS` step of
`VENDORING.md` was never done).  **Consequence.** Until M36E.2, X25519 ran a ladder
over this code, and the documentation called it "third-party verified field
code" and "Coq-verified": that was false.  **Fix.** M36E.2 (owner decision D06-C)
moved the runtime X25519 to HACL*'s `Hacl_Curve25519_51` (`csrc/hacl/bridge_x25519.c`)
and the registry gives this file origin `unverified`; the SBOM lists it under its
own hash, not as fiat-crypto.  **Verified:** `./uv check provenance` and the ISA
gate (the X25519 adapter may not reference `fiat_*`).

What remains here (since M36E.1, 2026-12-15, nothing here is in the library):
- `fiat_25519_64.c`: role `test-oracle` in `csrc/PROVENANCE.tsv`, compiled only
  into the test binary as the field code of `csrc/oracle/ladder_x25519.c` (the
  former runtime ladder, a leg of suite `oracle-x25519` beside Monocypher and
  the Haskell reference). TODO M36E.2a settles its origin.
- M36E.1 removed `bridge_ed25519.c`, a cswap Ed25519 group law over this field
  code that nothing called (the Ed25519 binding computed in Haskell; the
  runtime Ed25519 is now HACL*'s `Hacl_Ed25519`), and `ffi_bridge.h`, a name
  shim no file included.

Genuine fiat-crypto, if vendored by `VENDORING.md` with its checksums, would be a
differential oracle (TODO M36E.4); it is not in the tree.

## Third-party provenance (as claimed, not shown)

fiat-crypto is developed by MIT PLV.
- Upstream: https://github.com/mit-plv/fiat-crypto
- C output directory: `fiat-c/src/`
- License: MIT
- Formal basis: field axioms proved in Coq, C extracted automatically

None of this applies to the code in this directory until it is replaced by
genuine fiat-crypto output (see the finding above).

## What fiat-crypto provides

fiat-crypto generates field arithmetic implementations from machine-checked
proofs in Coq. The extracted C output is standalone (no dependencies beyond
`<stdint.h>`) and has been formally verified to be:

- **Functionally correct** — field axioms proved in Coq
- **Constant-time** — no data-dependent branches or memory accesses
- **Portable** — pure C99, no intrinsics, no platform assumptions

## Files to vendor

| File | Description |
|------|-------------|
| `fiat_25519_64.c` | 64-bit GF(2^255-19) field arithmetic (Curve25519 / Ed25519 base field) |
| `fiat_25519_64.h` | Corresponding header |

Alternative name used in some fiat-crypto releases: `fiat_curve25519_64.c` /
`fiat_curve25519_64.h`. Check the upstream tag being vendored; both names refer
to the same field.

If targeting 32-bit platforms (illumos/SmartOS 32-bit, older BSDs), also vendor:

| File | Description |
|------|-------------|
| `fiat_25519_32.c` | 32-bit GF(2^255-19) field arithmetic |
| `fiat_25519_32.h` | Corresponding header |

## Operations provided

The vendored files expose the following field element operations over GF(2^255-19):

| C function | Description |
|------------|-------------|
| `fiat_25519_mul` | Field multiplication: `out = a * b mod p` |
| `fiat_25519_square` | Field squaring: `out = a^2 mod p` |
| `fiat_25519_add` | Field addition: `out = a + b mod p` |
| `fiat_25519_sub` | Field subtraction: `out = a - b mod p` |
| `fiat_25519_opp` | Field negation: `out = -a mod p` |
| `fiat_25519_to_bytes` | Canonical serialization to 32-byte little-endian |
| `fiat_25519_from_bytes` | Deserialization from 32-byte little-endian |
| `fiat_25519_carry` | Carry propagation (used internally after add/sub) |
| `fiat_25519_selectznz` | Constant-time conditional select |

These are sufficient to implement the full X25519 scalar multiplication and
Ed25519 sign/verify group law; only the X25519 ladder oracle uses them.

See `VENDORING.md` for exact fetch instructions.
