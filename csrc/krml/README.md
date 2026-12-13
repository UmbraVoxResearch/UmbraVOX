# csrc/krml — the krmllib runtime the extracted C needs

These 22 files are KaRaMeL's runtime library (krmllib) at commit 4697965,
the commit the dev VM builds `contrib/karamel` from: 18 headers and four C
sources. They are copied here by `scripts/fstar-extract.sh` from the KaRaMeL
home; `KRMLLIB.txt` gives the sha256 of each file and its path there, and the
drift gate (`./uv check extracted-drift`) compares every file with the home's.

Nobody edits these files. To change them, change the KaRaMeL pin or the
`KRMLLIB_FILES` list in `scripts/fstar-extract.sh` and regenerate.

Licenses: KaRaMeL is Apache-2.0 / MIT; both license texts are next to this
file (`LICENSE-APACHE`, `LICENSE-MIT`).

This is the only krmllib in the tree. The HACL* sources in `csrc/hacl/`
include `krml/...` and `krmllib.h` from here as well (until M40.87 they used
a second, older copy under `csrc/hacl/krml/`).
