# Developer preview (option C) — 2026-12-05

**This is a developer preview. It is not a release, not production, not the
MVP, and it has not been independently reviewed.** It exists so that
developers can build and run the current application from the repository.
It must not be relabelled as the MVP, and its cryptography must not be
called production. `./uv release` stays fail-closed (BLOCKED).

## Why it is not production

- **AES-256-GCM comes from third-party code.** The build still links the
  EverCrypt/Vale AES-256-GCM path (Vale assembly, selected at runtime by
   cpuid). That path is not an approved production primitive: decision
  D06-B requires the twelve charter primitives to be extracted from our
  own verified specifications, and decision T09 (owner, 2026-12-04) replaces
  this path with a fully portable, formally verified implementation of our
  own. That implementation is in progress (`Spec.UIntFacts` and
  `Spec.AES256` are verified; everything after them is not).
- **It needs specific CPU features.** Vale's AES-GCM requires AES-NI,
  PCLMULQDQ, AVX and MOVBE. On a CPU without them the primitive is
  unavailable at runtime and everything that needs it fails closed.
- **Release gates are not passed.** D06-B extraction (BLOCKED), AT-01–16 on
  installed artifacts, the independent review (MVP-11, cannot be done by an
  AI), the complexity gate (19 deferred functions), the assurance matrix and
  the SBOM are all open. See "Known open work" in
  `MVP-IMPLEMENTATION-STATUS.md`.

## What the application contains

Source of commit `a0776f6d` (main): decentralized DHT discovery with
authenticated records, optional private rendezvous service, LAN (mDNS)
discovery, persistent encrypted identities and contacts with fingerprints
and signed invitations, direct and group messaging (Double Ratchet, Sender
Keys), a Signal bridge plugin, and a terminal UI. The crypto is a mix of
our codegen output (`csrc/generated`), HACL* C, fiat-crypto bridges and
the Vale/EverCrypt AES-GCM named above. None of the twelve primitives has
completed the D06-B extraction chain.

## How to run it

Everything compiles and runs inside NixOS VMs; the host needs only QEMU
(with KVM), bash, Go 1.26, `qemu-img`, `genext2fs`, `tar` and `curl` (for
the one-time seed download). Nothing is installed outside the project
directory.

```bash
./uv build                     # dev VM: codegen + full build; bundle in build/runtime
./uv vm build-runtime-image    # refuses on the v0.5.0 seed (see below)
./uv run                       # TUI in the runtime VM; needs that image
./uv run gui                   # GUI window, if a display is available
./uv test core                 # core matrix in the dev VM
```

Expected on this machine: `./uv build` a few minutes warm (much longer on a
cold cache); `./uv test core` about five minutes; a dev image build
(`./uv vm build-image`) about an hour cold (59 minutes measured) and
82GB of free disk at the peak, which its preflight checks item by item;
the 576 MB verified seed is downloaded on first use. The image then
occupies 9.6GB on disk.

**Known limitation of the image build:** on the restricted network path the
builder currently fails (M40.72 in the status register: the published seed
`v0.5.0` predates the proxy routing). Until the seed is re-published, image
builds need the documented, logged bootstrap override:

```bash
UMBRAVOX_BUILDER_UNRESTRICTED=1 ./uv vm build-runtime-image
```

That override is for bootstrap repair only and must never be used for a
release or candidate image.

A second limitation (M40.73): the published seed only builds the dev
image, so `./uv vm build-runtime-image` refuses on it rather than
rebuilding the dev image under the wrong name. Until a seed with
build-target support is published there is no runtime image and `./uv run`
cannot start; the build commands below that need it are marked.

## What was verified for this preview

All in the dev VM on the build host (a nested QEMU guest with AES-NI and
PCLMULQDQ but no AVX/MOVBE), on the tree that became `a0776f6d`. The two
matrix runs were made before and after the harness fix described below,
from two independent builds; their results are identical.

| Check | Result |
|---|---|
| `cabal build all --enable-tests` | exit 0 each time. The build after the fixes (05:16 UTC) reported **zero compiler warnings** for every module it recompiled, the generator, the verification runner and the test harness included. The two builds before it are what exposed those warnings. Only an incremental build was done: a from-scratch build of the whole tree has not been run |
| codegen drift (`codegen --check`) | no drift (generated artifacts match the generator) |
| `./uv check lint`, `format`, `license` | pass (host) |
| Core matrix, two runs | **130 suites: 93 green, 37 red** |
| `tools-fstar-verify` | 34/34 |
| `./uv check complexity` | RED by record (19 deferred functions); not re-run on this tree |
| `./uv check isa-baseline`, `generated-headers` | last verified 2026-12-04; not re-run on this tree |

### The 37 red suites

Every one of them is the AES-256-GCM availability cascade on this host.
The test harness now names the exception, and 36 of the 37 end with
`aborted by exception: AES-256-GCM: AES-NI not available on this CPU`
(`identity-startup` reports the same exception in its own FAIL line):
`double-ratchet`, `ratchet-persist`, `security`, `fuzz`, `integration`,
`export`, `chat-session`, `pq-wrapper`, `sender-keys`, `sender-keys-edge`,
`signal-wire-compat`, `signal-compat`, `identity-startup`, `identity-store`,
`group-session`, `tui-actions`, `tui-paths`, `regression`, `regression-m7`,
`m11-keymgmt`, `m11-symmetric`, `m11-protocol`, `m11-high`, `m11-high-fs`,
`m11-high-proto`, `m11-high-keyimpl`, `m11-high-symhash`, `m11-medium`,
`m11-high-sc2`, `m11-high-as2`, `m11-high-remaining`, `m11-high-smfsia`,
`m11-high-crypto3`, `m11-high-km3`, `audit-negative`,
`audit-adversarial-proto`, `audit-key-lifecycle`.

Because a suite aborts at its first GCM call, the tests *after* that point
in each of these suites have **not run**. Passing them on a capable machine
would not by itself show that they pass; they have to be run there.

Since the previous matrix (2026-12-04, 90 green / 47 red over 129 suites),
ten suites turned green — `bridge-signal-registration`, `chat-contacts`,
`dht-service`, `differential`, `fuzz-inputs`, `mdns`, `protocol-group`,
`regression-net`, `rendezvous-client`, `tui-types` — confirming the
M40.48 and M40.52–M40.61 fixes. No suite turned red.

### Green without evidence

Three green suites execute **zero** tests on this host and only print a
skip. They are not evidence of anything:

- `socks5-live` — `microsocks` is not installed;
- `vectors-mlkem-kat` — `test/vectors/nist/mlkem768-kat.json` is missing
  (the NIST ML-KEM known-answer vectors have not been fetched);
- `wycheproof` — EverCrypt AES-NI is unavailable.

`differential` skips its AES-256-GCM leg (20 other checks pass).

### What this means in practice

- **On a CPU without AVX/MOVBE (this build host):** any journey that needs
  the encrypted identity store or the ratchet fails closed. The UI, the
  build, the discovery and transport code paths can be explored; messaging
  cannot be completed.
- **On a CPU that provides AES-NI, PCLMULQDQ, AVX and MOVBE (most x86-64
  server and desktop CPUs from about 2013 on):** the third-party AES-GCM
  path is expected to run and the cascade to clear. **This has not been
  demonstrated for this preview** — no such machine was available — so
  treat it as an expectation, not a result.

## How the evidence was produced

Per-suite runs of the `umbravox-test` binary (the binary `./uv test core`
uses) for every suite of the `core` group, one exit code and one log per
suite, twice, from two independent builds. The scripts are scratch files
and are not part of the tree; the results and their interpretation are in
`MVP-IMPLEMENTATION-STATUS.md` under M40.70–M40.72.

## Runtime image and bundle

**Not built.** The two attempts of 2026-12-05 (05:25 restricted, 05:30
with the override) produced no runtime image: the first failed on the
seed's missing proxy configuration (M40.72), the second filled the host
disk and was aborted (M40.73) — and it was not building the runtime image
at all, because the published seed ignores the build target and only ever
builds the dev image. `./uv vm build-runtime-image` therefore refuses on
that seed instead of spending about 40GB of scratch and most of an hour.
`./uv build` has not been run on this tree either, so there is no bundle
in `build/runtime`, and `./uv run` has no image to boot. A builder seed
with proxy routing and build-target support has to be published first
(owner action). What is exercised on this tree is the development-VM path:
`./uv build`, `./uv test`, `./uv exec` inside the dev VM.

## Not included

No release artifact, installer, AppImage, SBOM, signature or checksum
manifest. `./uv release` refuses to produce one.
