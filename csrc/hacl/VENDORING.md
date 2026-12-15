# HACL* Vendoring Procedure

Corrected 2026-12-15.  This file described fetching a `cryspen/hacl-packages`
release archive with a different file layout and said nothing was vendored;
neither was true.  It now records how `csrc/hacl/` was actually populated and
how to refresh it.

## Current vendor state

| Field | Value |
|---|---|
| Upstream | https://github.com/hacl-star/hacl-star |
| Commit | 504c298 (short form; `contrib/oracles/THIRD_PARTY_LICENSES.md`) |
| Directory | `dist/gcc-compatible/` |
| Reference copy | `contrib/oracles/src/hacl-star/`, tracked in git since 7c13b48c (2026-06-06) |
| Archive / tree hash | not recorded (TODO M36D.PROV: record the full commit id and a hash of the reference copy) |
| License | MIT / Apache-2.0 |

`csrc/hacl/` holds a subset of `dist/gcc-compatible/`, each file at the same
relative path, plus UmbraVOX's own files (the `bridge_*.c` adapters,
`hacl_fsmath.c`, `config.h`, the AVX2 include headers).  What differs from
upstream, and why, is the local-modifications table in `README.md`.

`./uv check provenance` verifies this on every `./uv check`: each file must be
the upstream file with only inserted comments or the AVX2 include pair,
registered as origin `own` in `csrc/PROVENANCE.tsv`, or listed in that table.

## Refreshing to a new upstream commit

1. Replace `contrib/oracles/src/hacl-star/` with the new commit's tree and
   update `contrib/oracles/THIRD_PARTY_LICENSES.md` (commit, license).
2. Copy each file `csrc/hacl/` holds from the new `dist/gcc-compatible/`,
   keeping the inserted provenance comments, and re-apply every row of the
   local-modifications table in `README.md`.  A file the new release no
   longer has is a build change to make deliberately, not a copy error.
3. `./uv check provenance` must pass; then `./uv build`, `./uv test` (the
   differential suites compare HACL* with the extracted C and the Haskell
   references) and `./uv check isa-baseline`.
4. Update the commit in this file, `README.md`, the provenance comments of
   the vendored files and `csrc/PROVENANCE.tsv` notes, and commit the tree,
   the copies and the documents together.

The KaRaMeL runtime is not vendored here: the tree's one krmllib is
`csrc/krml/`, copied by `scripts/fstar-extract.sh` and listed with sha256 in
`csrc/krml/KRMLLIB.txt`.
