# Vendoring fiat-crypto field arithmetic

How `csrc/fiat/` was filled (M36E.2a, 2026-12-15) and how to move it to a
later tag. The vendored files are kept byte for byte as upstream:
`./uv check provenance` compares them with `SHA256SUMS`.

## Current pin

| | |
|---|---|
| Upstream | https://github.com/mit-plv/fiat-crypto |
| Tag | `v0.1.6` (the latest tag on 2026-12-15) |
| Commit | `9d0682462646bf645cba7409fa45794dee0418aa` |
| File | `fiat-c/src/curve25519_64.c` (64-bit GF(2^255-19), five 51-bit limbs) |
| Licence | MIT OR Apache-2.0 OR BSD-1-Clause (`COPYRIGHT`); recorded as MIT |

The file is `curve25519_64.c`. There is no `fiat-c/src/fiat_25519_64.c` at
v0.1.6 or at v0.0.9, the tag the replaced file claimed (fetched 2026-12-15).
Its functions are `static` and `inline` (`--inline --static`), so a user
includes the `.c` file.

## Steps (inside the project, never outside it)

Download into a fresh directory under `build/test-tmp/`, compare, then copy:

```sh
FIAT_TAG=v0.1.6
D=build/test-tmp/fiat-upstream/$FIAT_TAG; mkdir -p "$D"
B="https://raw.githubusercontent.com/mit-plv/fiat-crypto/$FIAT_TAG"
curl -fsSL "$B/fiat-c/src/curve25519_64.c" -o "$D/curve25519_64.c"
for f in LICENSE-MIT COPYRIGHT AUTHORS; do curl -fsSL "$B/$f" -o "$D/$f"; done
# record the commit the tag names
curl -fsSL "https://api.github.com/repos/mit-plv/fiat-crypto/git/refs/tags/$FIAT_TAG"
cp "$D"/curve25519_64.c "$D"/LICENSE-MIT "$D"/COPYRIGHT "$D"/AUTHORS csrc/fiat/
(cd csrc/fiat && sha256sum curve25519_64.c LICENSE-MIT COPYRIGHT AUTHORS > SHA256SUMS)
```

Then:

1. Update the tag and commit in this file, in `csrc/fiat/README.md`, in the
   `csrc/fiat/curve25519_64.c` row of `csrc/PROVENANCE.tsv`, and in the
   fiat-crypto component of `tools/cmd/umbravox-vm/cmd_sbom.go`.
2. If the API changed, adapt `csrc/oracle/ladder_x25519.c`. Never edit the
   vendored file.
3. Run `./uv check provenance`, `./uv check isa-baseline` and the X25519
   oracle suite: `oracle-x25519` must still agree with HACL* and Monocypher.
