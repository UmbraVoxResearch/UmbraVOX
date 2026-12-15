# Developer preview (option C) — 2026-12-05

> Owner decision D06-C (2026-12-15) replaces D06-B for the production MVP:
> HACL*'s portable verified C runs the primitives it covers until our own
> extraction replaces it after the MVP; ML-KEM-768 runs mlkem-native (T13);
> AES-256-GCM and SHA-256 are our own chains before it; VRF and scrypt after it
> (`OWNER-DECISIONS.md`). References to D06-B below are as of the dates of
> this record.

**This is a developer preview. It is not a release, not production, not the
MVP, and it has not been independently reviewed.** It exists so that
developers can build and run the current application from the repository.
It must not be relabelled as the MVP, and its cryptography must not be
called production. `./uv release` stays fail-closed (BLOCKED).

## Update 2026-12-13 (M40.87)

**AES-256-GCM no longer comes from third-party code.** Since M40.87 the
runtime AES-256-GCM is UmbraVOX's own implementation: F*-verified Low*
extracted with KaRaMeL (`csrc/extracted/`), one code path for every
x86-64 CPU at the SSE4.2 baseline — no cpuid dispatch, no AES-NI, no
AVX. The EverCrypt/Vale AES-GCM files are removed from the tree, and
`./uv check isa-baseline` fails if an executable holds their code.
This preview is still not production, not a release, not the MVP, and
not independently reviewed.

Superseded by that change:

- The two bullets below ("AES-256-GCM comes from third-party code" and
  "It needs specific CPU features") describe the state before M40.87.
  They stay as the record of why the option existed.
- "The 37 red suites": the AES-256-GCM availability cascade is gone on
  the build host. In the default `required` group run of 2026-12-13 no
  suite reports `AES-NI not available`, and every one of the 37 that
  ran is green except `tui-actions` (one stale test expectation, since
  fixed) and `tui-paths` (eight open failures that predate M40.87).
- "Green without evidence": `wycheproof` and `differential` now pass
  with no skip line, and `extracted-gcm` runs the NIST, CAVP, negative
  and three-way differential tests against the extracted C.

Still open for AES-256-GCM itself (evidence in the status register,
entry M40.87): constant time is by construction and review, not a
theorem; throughput is about 0.10 MB/s in the 2-vCPU build VM; the
other eleven charter primitives are not extracted from our own
specifications (D06-B); nothing was independently reviewed. `./uv
release` stays fail-closed (BLOCKED).

**UVX-SEC-001 (2026-12-13, issue #1).** The vendored liboqs Wycheproof
harness under `contrib/oracles/` counts native crashes and unrelated
failures as expected rejections. UmbraVOX never built or ran it, so no
existing result depends on it, but it is an accepted P1 assurance defect:
production release is blocked until the remediation is complete and
independently reviewed (`doc/UVX-SEC-001-ORACLE-ASSURANCE.md`).

## Why it is not production

- *(Superseded 2026-12-13, M40.87; see the update above.)*
  **AES-256-GCM comes from third-party code.** The build still links the
  EverCrypt/Vale AES-256-GCM path (Vale assembly, selected at runtime by
   cpuid). That path is not an approved production primitive: decision
  D06-B requires the twelve charter primitives to be extracted from our
  own verified specifications, and decision T09 (owner, 2026-12-04) replaces
  this path with a fully portable, formally verified implementation of our
  own. That implementation is in progress (`Spec.UIntFacts` and
  `Spec.AES256` are verified; everything after them is not).
- *(Superseded 2026-12-13, M40.87; see the update above.)*
  **It needs specific CPU features.** Vale's AES-GCM requires AES-NI,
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

Expected on this machine: `./uv build` about two minutes warm (much
longer on a cold cache; zero compiler warnings, bundle of 15MB in
`build/runtime`); `./uv test core` about five minutes; a runtime image
build (`./uv vm build-runtime-image`) about 20 minutes, 1.6GB apparent
and 836MB on disk, with 29GB of free disk for a warm build (74GB cold),
which the preflight checks item by item; a dev image build
(`./uv vm build-image`) about an hour cold and 82GB at the peak. The
scratch disk the builder uses is a real cache: a second build of the same
image rebuilds one derivation and downloads nothing (measured, M40.74),
and it sits at about 5GB on disk between builds.

**The builder seed (M40.72/M40.73/M40.74, published M40.80).** Everything
above needs a builder seed. **`seed-2026.12.05` is the published default
(since 2026-12-11)**: self-hosted (built by `v0.5.0` inside a VM), with
the proxy routing and the build-target support, verified on the
restricted path. A fresh checkout downloads it as
`build/vm/builder-image/nixos.img` (553,775,117 bytes, SHA-256
`bdb114e8…fc2b2a`), so `./uv vm build-runtime-image` needs no override.

The seed before it, `v0.5.0`, predates the proxy routing and the
build-target support: on the restricted network path it cannot download
anything, it only ever builds the dev image, and its scratch is not a
cache. It stays readable with `UMBRAVOX_BUILDER_VERSION=v0.5.0`. A
checkout that has to start from it still needs the documented, logged
bootstrap override exactly once, to build the corrected seed from the
tree:

```bash
UMBRAVOX_BUILDER_UNRESTRICTED=1 ./uv vm build-seed   # about 30 min
./uv vm build-image                                  # restricted path, no override
./uv vm build-runtime-image                          # restricted path, no override
```

The seed is then recorded as local (`build/vm/builder-image/version`)
and every later image build in that checkout goes through the allowlist
proxy without the override. The override is for bootstrap repair only
and must never be used for a release or candidate image.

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

### Results of 2026-12-13 (M40.87), final tree

| Check | Result |
|---|---|
| `./uv build` | exit 0 (an up-to-date build; the full compile is recorded in the status register) |
| `./uv check` | lint, format, license, ISA baseline, generated headers, generated drift, extracted drift: pass. RED: complexity (376 files; the four deferred functions), assurance matrix (stale by commit date only), SBOM (not generated) |
| `./uv test` (default `required` group) | ran to its end: **149 suites, 3801 PASS, 10 FAIL, 2 SKIP**, no `AES-NI not available` line. FAIL: eight known `tui-paths` lines; `unicode` at the 600 s bound; `app-startup` "process boot restart preserves fingerprint" (not from M40.87: the default identity has been kept in memory only since M17; open) |
| `extracted-gcm` | NIST SP 800-38D 9/9; CAVP 376/376 and 377/377; negatives 151/151; three-way differential 351/351; 256 KiB message 4/4 |
| F* gate | `Impl.AES256GCM.GCM` cold 510/510 (3723 s); `Impl.AES256GCM.Api` 2/2 against the checked modules of that run; one cold run of all nine modules with the final `Api` file is still open |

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

**Built (2026-12-05, M40.74).** `./uv build` produced the runtime bundle
(`build/runtime`, 15MB: `bin/umbravox` with its dynamic loader and
libraries, patchelf'd to `/app/lib`) and `./uv vm build-runtime-image`
built `build/vm/runtime-qemu-image/nixos.img` on the restricted network
path, without the override. The two earlier attempts (05:25 and 05:30)
had failed: the seed's proxy configuration was never built (`unknown
setting 'proxy'` in the pinned nix), and the host-side allowlist proxy
corrupted every CONNECT tunnel. Both are fixed and under test; see
M40.74 in the status register.

`./uv run` boots that image with the bundle on a second disk and starts
the application: on the serial console for `./uv run` and `./uv run
headless`, in a VGA window for `./uv run gui` (the image used to wire the
application to the VGA console only, so the default serial mode showed
nothing of it). When the application exits, its exit status is reported
by `./uv run`.

**Smoke test (2026-12-05 18:26, this host, serial console):** the
runtime image boots in about 15 s, the service reports
`[RUNTIME] Starting /app/bin/umbravox on /dev/ttyS0`, and the application
prints its first screen and waits for input:

```
  Network: starting tcp listener on 7853 before storage selection
  UmbraVOX - Post-Quantum Encrypted Messaging
  Build profile: standard
  Enable persistent storage? (requires sqlite3 from nix-shell) [y/N]:
```

That is where this preview stops on this machine: the next step, enabling
storage, creates the encrypted identity store and needs AES-256-GCM,
which is unavailable on this CPU (see "Why it is not production"). The
run was ended by a timeout after 150 s. **Not exercised:** answering the
prompt, the TUI itself beyond its first screen, `./uv run gui` (no
display on this host), and any journey that needs the GCM primitive.

The first attempt (18:16) failed with exit 126 — "failed to execute
/app/bin/umbravox": the bundle's dynamic loader was published with mode
0600 and the app disk is mounted read-only, so the guest could not
repair it. `./uv build` now publishes both executables 0755 (M40.74).
Known cosmetic issue: the serial console is also the system console, so
systemd's boot-status lines interleave with the application's output for
the first seconds.

## Not included

No release artifact, installer, AppImage, SBOM, signature or checksum
manifest. `./uv release` refuses to produce one.
